//! Where the anonymous-declaration registry names come from.
//!
//! An anonymous declaration has no source name, so the parser mints one:
//! `__ANON_CLASS_N__`, `__ANON_ROLE_N__`, `__ANON_SUBSET_N__`, and the
//! `decl_id` ADR-0047 D1 mangles into every lexical class's registry key. All
//! four are drawn from **process-global** counters, and that is correct for
//! execution: two declaration sites in two different compilation units must
//! never collide in a process-global registry, and `next_anon_role_name` is
//! deliberately shared with the runtime's `but`-mixin path so a mixed-in
//! anonymous role and a parsed `role { }` cannot render the same `<anon|N>`.
//!
//! It is *not* correct for a resident analysis server. Interned strings are
//! leaked for the process lifetime by design (see [`crate::symbol`]), so every
//! re-parse of a document containing one anonymous declaration permanently
//! leaks one more name — measured at 1.00 interned symbol and ~0.5 KiB per
//! parse over 8000 re-parses (ADR-0065's S0 probe,
//! `tests/long_lived_parse.rs`). It was the only unbounded component that probe
//! found.
//!
//! An analysis-only parse never registers a type: nothing executes, no
//! `ClassDef` reaches the registry, and the names exist only to be printed back
//! as `documentSymbol` entries. So *for that mode only* the uniqueness
//! requirement drops from process-global to compilation-unit-local, and
//! [`with_unit_local_names`] switches the counters accordingly.
//!
//! Note what this is NOT: resetting the global counters per parse. That would
//! let two declaration sites in two different units collide in the shared
//! registry — the failure the counters exist to prevent. The unit-local mode is
//! safe precisely because nothing it names is ever registered.
//!
//! A module parse whose result can be cached uses a third mode,
//! `with_content_unit` (ADR-11756 §2.3). A cached AST, and the bytecode
//! compiled from it, carry these names into a later process, where a
//! process-global counter value would mean something else. In that mode every
//! name and id is minted as `(content session << 24) | ordinal`. The session is
//! a hash of the module's source identity and of how many times this process
//! has loaded it, so the values are the same in every process. Its high bit
//! keeps them above every value the global counters reach, so the two spaces
//! cannot collide.

use std::cell::RefCell;
use std::sync::atomic::{AtomicU64, Ordering};

/// The counters a single analysis parse draws from. One per *compilation
/// unit*, not per declaration site, so a nested sub-parse of the same document
/// keeps numbering upward rather than restarting.
struct UnitLocalCounters {
    class: u64,
    role: u64,
    subset: u64,
    decl_id: u64,
    begin_slot: u64,
}

impl UnitLocalCounters {
    /// `decl_id` starts at 1 because 0 is its "no stable site" sentinel (see
    /// `crate::ast::next_class_decl_id`); the rest start where their globals do.
    fn new() -> Self {
        Self {
            class: 0,
            role: 0,
            subset: 0,
            decl_id: 1,
            begin_slot: 0,
        }
    }
}

/// Which counter a mint is drawing from.
#[derive(Clone, Copy)]
pub enum AnonKind {
    Class,
    Role,
    Subset,
    DeclId,
    /// The value slots the BEGIN prologue declares (`__begin_value_N`).
    BeginSlot,
}

/// The content-addressed counters of the module parse in progress.
struct ContentUnit {
    session: u64,
    next: u64,
}

thread_local! {
    /// `Some` while a cacheable module parse runs on this thread.
    static CONTENT_UNIT: RefCell<Option<ContentUnit>> = const { RefCell::new(None) };
}

/// Run `f` (a module parse) minting from the content-addressed session
/// `session` (see the module docs). A nested call replaces the outer unit for
/// its duration, so a module parse is never numbered by an enclosing one.
pub fn with_content_unit<R>(session: u64, f: impl FnOnce() -> R) -> R {
    struct Restore(Option<ContentUnit>);
    impl Drop for Restore {
        fn drop(&mut self) {
            let outer = self.0.take();
            CONTENT_UNIT.with(|c| *c.borrow_mut() = outer);
        }
    }
    let outer = CONTENT_UNIT.with(|c| c.borrow_mut().replace(ContentUnit { session, next: 0 }));
    let _restore = Restore(outer);
    f()
}

/// Whether a cacheable module parse is running on this thread.
// Cost: O(1).
pub fn in_content_unit() -> bool {
    CONTENT_UNIT.with(|c| c.borrow().is_some())
}

/// Whether `id` was minted by a content-addressed unit (and so means the same
/// thing in every process).
// Cost: O(1).
pub fn is_content_id(id: u64) -> bool {
    id & (1 << 63) != 0
}

thread_local! {
    /// `Some` for the duration of an analysis-only parse on this thread. The
    /// parser's own state is thread-local too, so a server thread analysing one
    /// document cannot see another thread's counters.
    static UNIT_LOCAL: RefCell<Option<UnitLocalCounters>> = const { RefCell::new(None) };
}

/// Restores the previous mode even if the body panics — the analysis entry
/// points catch panics *inside* this scope, but a future caller might not.
struct UnitLocalGuard {
    outermost: bool,
}

impl Drop for UnitLocalGuard {
    fn drop(&mut self) {
        if self.outermost {
            UNIT_LOCAL.with(|c| *c.borrow_mut() = None);
        }
    }
}

/// Run `f` with unit-local anonymous-name counters instead of the process-global
/// ones. For an ANALYSIS-only parse: see the module docs for why that is sound
/// there and nowhere else.
///
/// Re-entrant on purpose: a nested call keeps the OUTER unit's counters, so a
/// sub-parse within the same document cannot restart the numbering and give two
/// of its declarations the same name.
pub fn with_unit_local_names<R>(f: impl FnOnce() -> R) -> R {
    let outermost = UNIT_LOCAL.with(|c| {
        let mut slot = c.borrow_mut();
        if slot.is_none() {
            *slot = Some(UnitLocalCounters::new());
            true
        } else {
            false
        }
    });
    let _guard = UnitLocalGuard { outermost };
    f()
}

/// The next id for `kind`: unit-local while an analysis parse is running,
/// otherwise `global`.
pub fn next_id(kind: AnonKind, global: &AtomicU64) -> u64 {
    let unit_local = UNIT_LOCAL.with(|c| {
        c.borrow_mut().as_mut().map(|u| {
            let slot = match kind {
                AnonKind::Class => &mut u.class,
                AnonKind::Role => &mut u.role,
                AnonKind::Subset => &mut u.subset,
                AnonKind::DeclId => &mut u.decl_id,
                AnonKind::BeginSlot => &mut u.begin_slot,
            };
            let id = *slot;
            *slot += 1;
            id
        })
    });
    if let Some(id) = unit_local {
        return id;
    }
    let content = CONTENT_UNIT.with(|c| {
        c.borrow_mut().as_mut().map(|u| {
            let id = (u.session << 24) | (u.next & 0xff_ffff);
            u.next += 1;
            id
        })
    });
    content.unwrap_or_else(|| global.fetch_add(1, Ordering::Relaxed))
}

static ANON_MODULE_COUNTER: AtomicU64 = AtomicU64::new(0);
static ANON_PACKAGE_COUNTER: AtomicU64 = AtomicU64::new(0);

/// Mint the internal registry name for a fresh anonymous `module { }`; it
/// renders as `<anon|N>` (see `value::display`).
// Cost: O(1).
pub fn next_anon_module_name() -> String {
    let id = next_id(AnonKind::Class, &ANON_MODULE_COUNTER);
    format!("__ANON_MODULE_{id}__")
}

/// Mint the internal registry name for a fresh anonymous `package { }`;
/// rakudo renders every anonymous package as plain `<anon>`.
// Cost: O(1).
pub fn next_anon_package_name() -> String {
    let id = next_id(AnonKind::Class, &ANON_PACKAGE_COUNTER);
    format!("__ANON_PACKAGE_{id}__")
}

/// Whether `name` is the marker of an unnamed class or grammar declaration
/// (`class :: { ... }`, `__ANON_CLASS_<n>__` / `__ANON_GRAMMAR_<n>__`).
// Cost: O(|name|).
pub fn is_anon_class_name(name: &str) -> bool {
    name.strip_suffix("__").is_some_and(|inner| {
        ["__ANON_CLASS_", "__ANON_GRAMMAR_"].iter().any(|prefix| {
            inner
                .strip_prefix(prefix)
                .is_some_and(|n| !n.is_empty() && n.bytes().all(|b| b.is_ascii_digit()))
        })
    })
}

/// What rakudo calls the anonymous package whose registry marker is `name`
/// (`__ANON_CLASS_0__` is `<anon|1>`); `None` for any other name.
// Cost: O(|name|).
pub fn anon_marker_display(name: &str) -> Option<String> {
    let inner = name.strip_suffix("__")?;
    // rakudo names every anonymous `package { }` plain `<anon>`.
    if inner
        .strip_prefix("__ANON_PACKAGE_")
        .is_some_and(|n| n.bytes().all(|b| b.is_ascii_digit()))
    {
        return Some("<anon>".to_string());
    }
    let n = [
        "__ANON_CLASS_",
        "__ANON_MODULE_",
        "__ANON_GRAMMAR_",
        "__ANON_ROLE_",
    ]
    .iter()
    .find_map(|prefix| inner.strip_prefix(prefix))?;
    let n: u64 = n.parse().ok()?;
    // A name minted by a content-addressed module parse packs its session into
    // the high bits (ADR-11756 §2.3); only the ordinal is meant for display.
    let n = if is_content_id(n) { n & 0xff_ffff } else { n };
    Some(format!("<anon|{}>", n + 1))
}

/// The name prefix of the value slots the BEGIN prologue declares
/// ([`AnonKind::BeginSlot`]): a lifted `BEGIN <expr>`'s value is stored in the
/// unit-level `my $__begin_value_<n>`, and the expression reads it there.
pub const BEGIN_VALUE_SLOT_PREFIX: &str = "__begin_value_";

/// Whether `name` is one of the BEGIN prologue's value slots
/// ([`BEGIN_VALUE_SLOT_PREFIX`]). Such a slot is assigned once, by the
/// prologue, before any routine of the unit runs, and never written after.
// Cost: O(|name|).
pub fn is_begin_value_slot(name: &str) -> bool {
    name.strip_prefix(BEGIN_VALUE_SLOT_PREFIX)
        .is_some_and(|n| !n.is_empty() && n.bytes().all(|b| b.is_ascii_digit()))
}

/// Whether `name` is a slot that holds the value of a phaser written as an
/// expression ([`is_begin_value_slot`], or one of `INIT`, `CHECK`, and of a
/// `BEGIN` of the unit's own statements).
// Cost: O(|name|).
pub fn is_phaser_value_slot(name: &str) -> bool {
    [BEGIN_VALUE_SLOT_PREFIX, "__init_value_", "__phaser_result_"]
        .iter()
        .any(|prefix| name.starts_with(prefix))
}

/// Whether `name` is an internal `__ANON_*__` marker the parser minted.
// Cost: O(1).
pub fn is_internal_anon_type_name(name: &str) -> bool {
    name.starts_with("__ANON_") && name.ends_with("__")
}
