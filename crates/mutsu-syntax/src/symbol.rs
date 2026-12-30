use rustc_hash::FxHashMap;
use serde::{Deserialize, Deserializer, Serialize, Serializer};
use std::cell::{Cell, RefCell};
use std::fmt;
use std::sync::atomic::{AtomicU16, AtomicU32, Ordering};
use std::sync::{OnceLock, RwLock};

/// An interned symbol — a lightweight handle that supports O(1) equality
/// comparison instead of byte-by-byte string comparison.
///
/// There is deliberately no `PartialEq<str>` / `PartialEq<&str>`: comparing a
/// symbol with text resolved the symbol back to its string and compared bytes
/// on every execution (#19232). Compare with a constant name through
/// [`sym!`](crate::sym) (one atomic load and an integer compare) or
/// [`sym_in!`](crate::sym_in) for several names. Use `sym.as_str()` only where
/// the text itself is the point: a prefix or substring test, a split, a
/// message, or a compare against text that exists only at run time.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct Symbol(u32);

/// A symbol serializes as its text, except inside a compiled-bytecode encode
/// (`precomp_codec::encode`), where it is an index into the entry's symbol
/// table: decoding it is then a table lookup, not an allocation and an intern
/// per occurrence (#11756). The two forms never mix, because a decode reads
/// the table form exactly while `precomp_codec::decode` runs, and only what an
/// encode wrote is ever decoded there.
impl Serialize for Symbol {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        if let Some(idx) = crate::symbol_serde::serde_symbol_index(*self) {
            return serializer.serialize_u32(idx);
        }
        self.as_str().serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for Symbol {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        if crate::symbol_serde::serde_symbols_active() {
            let idx = u32::deserialize(deserializer)?;
            return crate::symbol_serde::serde_symbol_at(idx)
                .ok_or_else(|| serde::de::Error::custom("symbol index out of range"));
        }
        let s = String::deserialize(deserializer)?;
        Ok(Symbol::intern(&s))
    }
}

/// The interned code-variable key `"&{name}"` for an interned `name`.
///
/// A call site's callee name is fixed at compile time, so its `&name` is too;
/// the probes on every `CallFunc` used to rebuild and re-intern it per call
/// (#10961). The answer is memoized per name id in a thread-local table
/// indexed by [`Symbol::raw`] — no string is built or hashed after a name's
/// first call. Symbols are global and append-only, so an entry never goes
/// stale.
// Cost: O(1) after a name's first call, which interns `&name` (O(len)).
pub fn amp_sym(name: Symbol) -> Symbol {
    thread_local! {
        /// `name id -> (&name id) + 1`; 0 means not computed yet.
        static AMP_SYMS: RefCell<Vec<u32>> = const { RefCell::new(Vec::new()) };
    }
    let idx = name.raw() as usize;
    let cached = AMP_SYMS.with(|c| c.borrow().get(idx).copied().unwrap_or(0));
    if cached != 0 {
        return Symbol::from_raw(cached - 1);
    }
    let sym = name.with_str(|n| Symbol::intern(&format!("&{n}")));
    AMP_SYMS.with(|c| {
        let mut table = c.borrow_mut();
        if table.len() <= idx {
            table.resize(idx + 1, 0);
        }
        table[idx] = sym.raw() + 1;
    });
    sym
}

/// The [`Symbol`] of a constant name, interned once per call site.
///
/// `sym!("Failure")` or `sym!(SOME_CONST)`: the argument must be a `&'static
/// str` constant expression (it initializes a `const`), so a run-time string
/// can never be cached here by mistake. After the first evaluation it costs
/// one atomic load, so `class_name == sym!("Failure")` is an integer
/// compare. Interned ids are global and append-only, so the cache is valid
/// for the process and across threads.
// Cost: O(1) after the first evaluation; O(n) once to intern n bytes.
#[macro_export]
macro_rules! sym {
    ($name:expr) => {{
        const SYM_TEXT: &str = $name;
        static SYM_CELL: $crate::symbol_set::SymbolCell = $crate::symbol_set::SymbolCell::new();
        SYM_CELL.get(SYM_TEXT)
    }};
}

/// Whether a [`Symbol`] is one of several constant names:
/// `sym_in!(class_name, "Instant" | "Duration")`. Once a site is warm it is
/// one integer compare per name ([`SymbolSet`](crate::symbol_set::SymbolSet)).
// Cost: O(k), k = names listed.
#[macro_export]
macro_rules! sym_in {
    ($sym:expr, $($name:literal)|+ $(,)?) => {{
        static SYM_IN_SET: $crate::symbol_set::SymbolSet<{ [$($name),+].len() }> =
            $crate::symbol_set::SymbolSet::new();
        SYM_IN_SET.contains($sym, concat!($($name, "\0"),+))
    }};
}

/// Interned strings are leaked (`Box::leak`) so a `Symbol` can hand out a
/// `&'static str` without holding the table lock. The table is append-only
/// and lives for the whole process, so the leak is exactly the table's own
/// lifetime — no unbounded growth beyond what `Vec<String>` storage had.
struct SymbolTable {
    str_to_id: FxHashMap<&'static str, Symbol>,
    id_to_str: Vec<&'static str>,
    /// The ids of the qualified symbols whose text holds a `/` (and a `::`),
    /// in id order: every arity-qualified routine registry key (`Pkg::name/2`)
    /// among them. Lets the routine-family index
    /// (`qualified_tail_index::names_in_family`) catch up without visiting
    /// every other symbol (#11761).
    /// Each with the byte offset of its first `/`.
    slash_ids: Vec<(u32, u32)>,
}

static GLOBAL_TABLE: OnceLock<RwLock<SymbolTable>> = OnceLock::new();

/// The two capture-variable name shapes the regex engine parks in the env.
///
/// `$0`, `$1`, ... are stored under all-digit keys and `$<name>` under
/// `<name>` (angle-wrapped), sigil-less like every other env key.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum CaptureShape {
    /// An all-digit name: a positional capture (`$0`).
    Numeric,
    /// An angle-wrapped name (`<foo>`): a named capture (`$<foo>`).
    Angle,
}

/// Classify a name by capture shape. Cheap enough to run once per *newly
/// interned* string; never on a repeat intern (the caches short-circuit those).
#[inline]
fn capture_shape_of(s: &str) -> Option<CaptureShape> {
    let bytes = s.as_bytes();
    match bytes.first() {
        Some(b'0'..=b'9') if bytes.iter().all(|b| b.is_ascii_digit()) => {
            Some(CaptureShape::Numeric)
        }
        Some(b'<') if bytes.len() > 2 && bytes[bytes.len() - 1] == b'>' => {
            Some(CaptureShape::Angle)
        }
        _ => None,
    }
}

/// Every capture-shaped symbol the process has ever interned, split by shape.
///
/// `reset_capture_env_vars` has to shadow *stale* capture variables before a
/// new match installs its own, and they may be inherited from a caller frame
/// rather than declared in the callee's own overlay. Scanning the whole visible
/// env for them is O(env) per match with a `String` allocation per key — it was
/// measured at 40% of `bench-string` (5000 matches x ~75k instructions).
///
/// The env cannot hold a key that was never interned, so this registry is a
/// superset of the capture keys any env can contain: iterating it and probing
/// `contains_key_sym` is O(capture names), which is a handful in any real
/// program, and costs no allocation per key. The table is append-only, so an
/// entry recorded here stays valid for the life of the process.
static CAPTURE_SHAPED: OnceLock<RwLock<(Vec<Symbol>, Vec<Symbol>)>> = OnceLock::new();

fn capture_shaped() -> &'static RwLock<(Vec<Symbol>, Vec<Symbol>)> {
    CAPTURE_SHAPED.get_or_init(|| RwLock::new((Vec::new(), Vec::new())))
}

/// Snapshot of the capture-shaped symbols interned so far, as
/// `(numeric, angle)`.
///
/// Returns owned vectors rather than lending the guard out on purpose: the
/// caller mutates the env while iterating, and any interning on that path takes
/// the symbol-table write lock. Cloning two short vectors keeps the lock scope
/// to this function and the lock order trivially acyclic.
/// Call `f` on every capture-shaped symbol interned so far, numeric first,
/// without copying the registry. `f` must not intern a symbol: the registry's
/// read lock is held while it runs, and interning a capture-shaped name takes
/// its write lock.
// Cost: O(c), c = capture-shaped symbols interned so far.
pub fn for_each_capture_shaped_symbol(mut f: impl FnMut(Symbol)) {
    let guard = capture_shaped()
        .read()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    for &sym in guard.0.iter().chain(guard.1.iter()) {
        f(sym);
    }
}

/// [`for_each_capture_shaped_symbol`] restricted to the numeric (`0`, `1`,
/// ...) symbols. The same rule holds: `f` must not intern a symbol.
// Cost: O(n), n = numeric capture symbols interned so far.
pub fn for_each_numeric_capture_symbol(mut f: impl FnMut(Symbol)) {
    let guard = capture_shaped()
        .read()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    for &sym in guard.0.iter() {
        f(sym);
    }
}

/// [`for_each_capture_shaped_symbol`] restricted to the `<name>`-shaped
/// symbols. The same rule holds: `f` must not intern a symbol.
// Cost: O(a), a = angle-shaped symbols interned so far.
pub fn for_each_angle_capture_symbol(mut f: impl FnMut(Symbol)) {
    let guard = capture_shaped()
        .read()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    for &sym in guard.1.iter() {
        f(sym);
    }
}

pub fn capture_shaped_symbols() -> (Vec<Symbol>, Vec<Symbol>) {
    let guard = capture_shaped().read().unwrap();
    guard.clone()
}

fn global_table() -> &'static RwLock<SymbolTable> {
    GLOBAL_TABLE.get_or_init(|| {
        RwLock::new(SymbolTable {
            str_to_id: FxHashMap::default(),
            id_to_str: Vec::new(),
            slash_ids: Vec::new(),
        })
    })
}

thread_local! {
    /// Per-thread `str -> Symbol` memo in front of `GLOBAL_TABLE`. Valid for the
    /// whole process because interned ids are append-only and never remapped.
    /// Removes the global-`RwLock` read contention on the intern hot path (see
    /// `Symbol::intern`).
    /// Built in a `const` block, like the two sibling caches below, so the
    /// access carries no lazy-initialization branch.
    /// `FxHashMap::with_hasher(FxBuildHasher)` is const-constructible and
    /// allocates nothing until the first insert, exactly like
    /// `FxHashMap::default()`. (Measured on the #7571 profile this made no
    /// difference on its own — the per-intern cost is the string hash and
    /// compare, not the TLS access. It is here for consistency with the
    /// siblings, not as a claimed win.)
    ///
    /// Keyed by the global table's own leaked `&'static str`, not an owned
    /// copy: a `String` key cost one allocation per distinct name on its first
    /// intern and one free per name at thread exit (#10961).
    static INTERN_CACHE: RefCell<FxHashMap<&'static str, Symbol>> =
        const { RefCell::new(FxHashMap::with_hasher(rustc_hash::FxBuildHasher)) };

    /// Per-thread memo for [`Symbol::intern_static`], keyed by the text's
    /// address and length. Sound because `'static` text is never freed or
    /// rewritten: an address and length name the same bytes for the life of
    /// the process.
    static STATIC_INTERN_CACHE: RefCell<FxHashMap<(usize, usize), Symbol>> =
        const { RefCell::new(FxHashMap::with_hasher(rustc_hash::FxBuildHasher)) };

    /// How many times this thread has called [`Symbol::intern`].
    ///
    /// Not a leak gauge (that is [`interned_count`], which counts *distinct*
    /// names): this counts the *calls*, including the ones the memo above
    /// serves. A repeat intern is not free — it hashes and compares the whole
    /// key string — so a fixed name re-interned once per operation is pure
    /// waste, and this is how a test pins that a hot path has stopped doing it
    /// (#8269). Per-thread and non-atomic so the counting itself cannot
    /// contend or perturb what it measures.
    static INTERN_CALLS: Cell<u64> = const { Cell::new(0) };

    /// A small direct-mapped memo in front of [`INTERN_CACHE`], keyed by a
    /// cheap hash of the asked text ([`text_memo_get`]).
    static TEXT_MEMO: [Cell<TextMemoEntry>; TEXT_MEMO_LEN] =
        const { [const { Cell::new(TextMemoEntry::EMPTY) }; TEXT_MEMO_LEN] };

}

/// Slots of [`TEXT_MEMO`]: `1 << TEXT_MEMO_BITS`.
const TEXT_MEMO_BITS: u32 = 10;
const TEXT_MEMO_LEN: usize = 1 << TEXT_MEMO_BITS;

/// One [`TEXT_MEMO`] slot: a symbol and the interner's own copy of its text.
#[derive(Clone, Copy)]
struct TextMemoEntry {
    len: usize,
    text: *const u8,
    sym: u32,
}

impl TextMemoEntry {
    const EMPTY: TextMemoEntry = TextMemoEntry {
        len: 0,
        text: std::ptr::null(),
        sym: u32::MAX,
    };
}

/// The slot of `bytes`: a hash of its length and at most 16 of its bytes
/// (the first and last eight, or all of a shorter text). Texts that share
/// those bytes and the length share a slot; the byte compare in
/// [`text_memo_get`] tells them apart.
// Cost: O(1).
#[inline]
fn text_memo_slot(bytes: &[u8]) -> usize {
    let n = bytes.len();
    let word = |at: usize| {
        let mut w = [0u8; 8];
        w.copy_from_slice(&bytes[at..at + 8]);
        u64::from_le_bytes(w)
    };
    let half = |at: usize| {
        let mut w = [0u8; 4];
        w.copy_from_slice(&bytes[at..at + 4]);
        u64::from(u32::from_le_bytes(w))
    };
    let mixed = if n >= 8 {
        word(0) ^ word(n - 8).rotate_left(29)
    } else if n >= 4 {
        half(0) | (half(n - 4) << 32)
    } else if n > 0 {
        u64::from(bytes[0]) | (u64::from(bytes[n / 2]) << 8) | (u64::from(bytes[n - 1]) << 16)
    } else {
        0
    };
    ((mixed ^ n as u64).wrapping_mul(0x9E37_79B9_7F4A_7C15) >> (64 - TEXT_MEMO_BITS)) as usize
}

/// The symbol of `s` when this thread last interned or looked up the same
/// text and no other text has taken its slot since.
///
/// A repeat intern of a name otherwise hashes the whole string and probes
/// [`INTERN_CACHE`]; most names repeat (a chunk's local names, a parameter's
/// name, a named argument's key built afresh per call), so a slot picked from
/// a few bytes, confirmed by comparing the bytes with the symbol's own text,
/// answers them. Text that is the interner's own copy (handed back by
/// [`Symbol::as_str`]) is confirmed by its address alone.
// Cost: O(1) when `s` is the interner's text; else O(n) for the byte
// compare, n = `s.len()`.
#[inline]
fn text_memo_get(s: &str) -> Option<Symbol> {
    let bytes = s.as_bytes();
    let entry = TEXT_MEMO.with(|memo| memo[text_memo_slot(bytes)].get());
    if entry.len != bytes.len() || entry.sym == u32::MAX {
        return None;
    }
    // SAFETY: `entry.text` is the start of the interner's leaked copy of the
    // symbol's text (`TextMemoEntry` is only ever filled by `text_memo_put`
    // from a `&'static str`), which is `entry.len` bytes long and never freed.
    let text = unsafe { std::slice::from_raw_parts(entry.text, entry.len) };
    (std::ptr::eq(entry.text, bytes.as_ptr()) || same_bytes(text, bytes))
        .then_some(Symbol(entry.sym))
}

/// `a == b` for two texts of the same length, without a `memcmp` call for
/// the short names most symbols are: up to 16 bytes compare as two
/// overlapping words.
// Cost: O(1) up to 16 bytes, else O(n).
#[inline]
fn same_bytes(a: &[u8], b: &[u8]) -> bool {
    debug_assert_eq!(a.len(), b.len());
    let n = a.len();
    let word = |x: &[u8], at: usize| {
        let mut w = [0u8; 8];
        w.copy_from_slice(&x[at..at + 8]);
        u64::from_le_bytes(w)
    };
    let half = |x: &[u8], at: usize| {
        let mut w = [0u8; 4];
        w.copy_from_slice(&x[at..at + 4]);
        u32::from_le_bytes(w)
    };
    match n {
        8..=16 => word(a, 0) == word(b, 0) && word(a, n - 8) == word(b, n - 8),
        4..=7 => half(a, 0) == half(b, 0) && half(a, n - 4) == half(b, n - 4),
        _ => a == b,
    }
}

/// Record that the text `text` (the interner's own copy) is the symbol `sym`.
#[inline]
fn text_memo_put(sym: Symbol, text: &'static str) {
    TEXT_MEMO.with(|memo| {
        memo[text_memo_slot(text.as_bytes())].set(TextMemoEntry {
            len: text.len(),
            text: text.as_ptr(),
            sym: sym.0,
        })
    });
}

/// Pure, string-derived properties of a symbol, computed once per symbol.
///
/// The scoped-overlay return merge (`call_compiled_function_named_inner`) asks
/// three of these about *every* env key it walks, and did so by resolving the
/// symbol to a `&str` and re-scanning the bytes each time — three
/// thread-local + `RefCell` round trips plus several `memcmp`s per key, per
/// call. A callgrind run of the vendored `Test`'s assertion loop put
/// `LocalKey::with` at 11.8% of the whole program with that merge as its
/// dominant caller (~556 accesses per named call). One memoized byte answers
/// all of them with a single lookup.
pub mod flags {
    /// `$!` / `$/` and the capture views that belong to `$/` (`0`, `1`, ...,
    /// `<name>`) — the names scoped per *routine*, which a return merge must
    /// never copy back into the caller, and which a lookup does not look for
    /// past the frame root of the routine that owns them. Mirrors
    /// `is_routine_scoped_implicit_var`.
    pub const ROUTINE_SCOPED_IMPLICIT: u32 = 1 << 0;
    /// A name a routine owns and a by-name lookup does not look for past the
    /// frame root of the routine that owns it (ADR-12529 phase 3,
    /// `env::routine_owned`): every [`ROUTINE_SCOPED_IMPLICIT`] name, and the
    /// topic `_`. The topic is kept out of that flag because its other
    /// consumers (the return merges, `CompiledCode::uses_routine_state`)
    /// treat it on their own terms.
    pub const ROUTINE_OWNED: u32 = 1 << 1;
    /// A *shadow metadata* key: `__mutsu_type::<name>` (a typed lexical's
    /// constraint). Nothing can observe one except
    /// through `<name>` itself, so every consumer decides it by that subject
    /// ([`super::Symbol::shadow_meta_subject`]).
    pub const SHADOW_META: u32 = 1 << 2;
    /// An `nqp::<op>` routine name: a compiler-known primitive in a reserved
    /// namespace no user routine can be declared in, so a call op carrying
    /// this name dispatches straight to the op table
    /// (`Interpreter::exec_nqp_call_op`).
    pub const NQP_OP: u32 = 1 << 3;
    /// A native atomic helper (`__mutsu_atomic_*` / `__mutsu_cas_*`, the names in
    /// [`super::NATIVE_ATOMIC_HELPER_NAMES`]): a compiler-emitted primitive in a
    /// reserved namespace no user routine is declared in, so a call op carrying
    /// this name dispatches straight to it (`Interpreter::exec_atomic_helper_call_op`).
    pub const NATIVE_ATOMIC_HELPER: u32 = 1 << 12;
    /// An atomic helper whose FIRST argument is the target binding, tagged with
    /// the frame slot the call site reaches (`is_atomic_var_helper_name`): the
    /// only argument of a call that keeps its `VarRef` wrapper.
    pub const ATOMIC_TARGET_HELPER: u32 = 1 << 13;
    /// A *plain user lexical* env key. Mirrors
    /// `crate::env_key_names::is_plain_user_lexical`.
    pub const PLAIN_USER_LEXICAL: u32 = 1 << 4;
    /// An attribute-twigil env key (`!x`, `@!x`, `%.x`). Mirrors
    /// `crate::env_key_names::is_attr_twigil_env_key`.
    ///
    /// This bit and the one above are the two questions the closure-capture
    /// filter asks about EVERY visible env key, and it asked them by resolving
    /// the symbol to a `&str` and re-scanning the bytes twice per key. Fusing
    /// them into the memoized byte makes the filter one thread-local lookup
    /// instead of two plus two string scans.
    pub const ATTR_TWIGIL_ENV_KEY: u32 = 1 << 5;
    /// A *dynamic* variable's env key (`*x`, `$*OUT`, `@*ARGS`, `%*ENV`).
    /// Mirrors `crate::env_key_names::is_dynamic_var_env_key`.
    ///
    /// The closure-call capture merge asks this about every entry of the
    /// captured env, and asked it by resolving the symbol and scanning its
    /// leading sigils. That capture is as wide as the *creating* scope — a
    /// program that `use`s a module with a broad export list, or one the
    /// reflective latch has widened to a whole-env snapshot, walks hundreds of
    /// keys here per closure call, which put this one scan at ~11% of the whole
    /// program (#7565).
    pub const DYNAMIC_VAR_ENV_KEY: u32 = 1 << 6;
    /// A `__mutsu_callable_id::<package>::<name>` routine-registration marker.
    ///
    /// One such key is installed per *named routine visible in the scope*, so a
    /// file that imported a module with a broad export list carries dozens of
    /// them — 55 of the 90 entries a closure captured after a bare `use Test`
    /// (#7565). Every consumer reads the marker from the LIVE env at call time
    /// (`sub_state_scope_id`, `registration_clone_id`, the call-eligibility
    /// probe), so the closure capture does not need to carry it; the one place
    /// that does — an escaping closure whose `use`-inside-`EVAL` scope has
    /// already been popped — is served precisely by `capture_bare_callees`.
    pub const CALLABLE_ID_META: u32 = 1 << 8;
    /// A *code env entry*: a `&`-sigil routine binding (`&foo`, `&?BLOCK`) or
    /// the `__mutsu_callable_id::` marker installed beside it. Together these
    /// are exactly the env keys a block scope has to save and restore, so that
    /// a block-local `sub`/`my &foo` does not leak into the caller
    /// (`crate::env::Env::code_env_keys`).
    ///
    /// A superset of [`CALLABLE_ID_META`], deliberately: the block-scope
    /// predicate asks the two questions together, and fusing them into one bit
    /// makes it a single memoized lookup instead of two `as_str()` round trips
    /// plus two `starts_with` scans per key.
    pub const CODE_ENV_ENTRY: u32 = 1 << 9;
    /// A `__mutsu_sigilless_alias::<var>` alias entry. The env tier asks this
    /// about every string-valued insert, to keep
    /// `crate::sigilless_alias_index` a superset of the live alias entries.
    pub const SIGILLESS_ALIAS_KEY: u32 = 1 << 10;
    /// A system name whose VALUE is rewritten in the ordinary course of
    /// execution: the topic family (`_`, `@_`, `%_`) and the per-routine
    /// implicits ([`ROUTINE_SCOPED_IMPLICIT`]: `$!`, `$/` and its capture
    /// views). A loop writes these on every iteration, so the per-tier
    /// closure-capture memo (`env_tier::Tier::capture_sys`) does not hold
    /// their values -- it records only that the key is present, and a
    /// capture reads the live value by name. Every other system name (types,
    /// constants, dynamics, `__mutsu_*` metadata) is written once and read by
    /// every capture.
    pub const CAPTURE_VOLATILE: u32 = 1 << 11;
    /// This symbol has been used as an env key **somewhere in this process**.
    ///
    /// Unlike every other bit here this is NOT a property of the symbol's
    /// string: it is a monotonic, one-way latch set by
    /// [`crate::symbol::mark_env_key`] at the (closed) set of sites that can put
    /// a key into an env tier. It answers the question every speculative
    /// metadata probe asks — "can this name be in any env at all?" — without
    /// walking a chain, and a clear bit is a *proof* of absence, so the walk can
    /// be skipped entirely. See [`crate::symbol::maybe_env_key`].
    pub const EVER_ENV_KEY: u32 = 1 << 7;
    /// Set once the flag word has been computed (so a symbol with no flags is
    /// not recomputed on every lookup).
    /// An env key spelled as an identifier that starts with an uppercase
    /// ASCII letter, optionally `::`-qualified: a type name (`Foo`,
    /// `NativeCall::T`), a package-qualified variable (`$GLOBAL::n` is the
    /// key `GLOBAL::n`) or an uppercase-named scalar (`my $F` is the key
    /// `F`). The return merges never copy one back to the caller
    /// (ADR-12529 §3, slice 38).
    pub const UPPER_IDENT_KEY: u32 = 1 << 14;
    pub const COMPUTED: u32 = 1 << 15;
    /// This symbol has been a key of an env **tier** (an overlay, a capture
    /// layer) or a tombstone somewhere in this process -- not merely of one of
    /// the two base tiers. Like [`EVER_ENV_KEY`] a monotonic runtime latch
    /// ([`crate::symbol::mark_tier_key`]), not a string property. A clear bit
    /// proves that every env lookup of the symbol answers exactly what its
    /// chain's base tier holds, or nothing: no tier can shadow, hide or supply
    /// it. See [`crate::symbol::ever_tier_key`].
    pub const EVER_TIER_KEY: u32 = 1 << 16;
    /// A name a frame's static link applies to
    /// ([`crate::env_key_names::lexically_scoped_name`]): a plain user
    /// lexical, an attribute, a type-shaped identifier, a sigil-less term, a
    /// record of a plain lexical, ... A function of the string alone, asked on
    /// every by-name lookup that misses a linked frame.
    pub const LEXICALLY_SCOPED: u32 = 1 << 17;
    /// A constant of the env's base tiers that is built on first lookup: a
    /// core enum's type name or one of its variants, bare or qualified
    /// ([`crate::builtin_enum_consts`]). A function of the string alone. Such
    /// a symbol is also born with [`EVER_ENV_KEY`] set: a base tier answers it
    /// without anything having put it there.
    pub const BUILTIN_ENUM_CONST: u32 = 1 << 18;
    /// Some env tier or base tier in this process has held this symbol as a
    /// key bound to a value other than `Package(<this symbol>)`, its own type
    /// object -- or handed out `&mut` access to such an entry. A monotonic
    /// runtime latch like [`EVER_ENV_KEY`] (ADR-19638), set by
    /// `crate::env_tier::note_entry` / [`crate::symbol::note_foreign_binding`].
    /// A clear bit proves every env lookup of the symbol answers nothing or
    /// the symbol's own type object. See [`crate::symbol::may_bind_foreign`].
    pub const FOREIGN_BINDING: u32 = 1 << 19;
    /// A *declaration metadata* key: `__mutsu_var_default::<name>` or
    /// `__mutsu_var_dynamic::<name>`, a record its declaration writes into the
    /// env tier it runs in. A routine's return merge drops one whose subject is
    /// a callee local, as it drops the local itself (#22154, #22155); see
    /// [`super::Symbol::decl_meta_subject`].
    pub const DECL_META: u32 = 1 << 20;
    /// A `__mutsu_predictive_seq_iter::<name>` record. With
    /// [`SIGILLESS_ALIAS_KEY`] it is what a closure's return merge
    /// (`merge_sigilless_alias_writes`) copies back, so that merge tests
    /// these two bits per env key instead of two string prefixes (#7565).
    pub const PREDICTIVE_SEQ_ITER_KEY: u32 = 1 << 21;
    /// Some symbol `<this symbol>\0...` has been interned in this process: a
    /// lexical type's NUL-mangled storage key whose bare spelling is this
    /// symbol (`my class Point` registers `Point\0<decl-id>`). A monotonic
    /// latch set at the intern choke point, where every such storage key
    /// passes first. A clear bit proves no lexical type of this spelling
    /// exists anywhere in the process, so a lookup of one can skip its env
    /// walk. See [`crate::symbol::may_have_lexical_storage`].
    pub const LEXICAL_STORAGE_HEAD: u32 = 1 << 22;
    /// Some metadata key a declaration of this NAME clears -- its `:=` alias,
    /// its sigilless-readonly marker or its `is default(...)`
    /// ([`super::DECL_CLEARED_META_PREFIXES`]) -- has been an env key
    /// somewhere in this process. A monotonic runtime latch like
    /// [`EVER_ENV_KEY`], set by [`crate::symbol::mark_env_key`]; read through
    /// [`crate::symbol::maybe_decl_cleared_meta`].
    pub const EVER_DECL_CLEARED_META: u32 = 1 << 23;
}

/// The `__mutsu_type::` prefix `flags::SHADOW_META` marks. Kept next to the flag
/// so the two cannot drift.
pub const TYPE_META_PREFIX: &str = "__mutsu_type::";

/// Every shadow-metadata prefix, for the consumers that build a subject's
/// shadow keys (the closure capture's probe and hidden sets). An object
/// hash's key type had one too until it moved onto the hash (#21148).
pub const SHADOW_META_PREFIXES: [&str; 1] = [TYPE_META_PREFIX];

/// The prefixes `flags::DECL_META` marks: `MetaNs::VarDefault` and
/// `MetaNs::VarDynamic` (`meta_ns` tests pin the two spellings together).
pub const DECL_META_PREFIXES: [&str; 3] = [
    "__mutsu_var_default::",
    "__mutsu_var_dynamic::",
    "__mutsu_var_complaint::",
];

/// The `nqp::` prefix `flags::NQP_OP` marks.
pub const NQP_OP_PREFIX: &str = "nqp::";

/// The native atomic helpers `flags::NATIVE_ATOMIC_HELPER` marks: exactly the
/// names `Interpreter::try_native_atomic_function` answers. A unit test beside
/// it pins that every name here is one it answers, so the flag can only ever
/// under-claim, which costs the shortcut and nothing else.
pub const NATIVE_ATOMIC_HELPER_NAMES: [&str; 19] = [
    "__mutsu_atomic_fetch_var",
    "__mutsu_atomic_store_var",
    "__mutsu_atomic_int_target",
    "__mutsu_atomic_narrow_target",
    "__mutsu_atomic_add_var",
    "__mutsu_cas_add_var",
    "__mutsu_atomic_fetch_add_var",
    "__mutsu_atomic_post_inc_var",
    "__mutsu_atomic_pre_inc_var",
    "__mutsu_atomic_post_dec_var",
    "__mutsu_atomic_pre_dec_var",
    "__mutsu_cas_var",
    "__mutsu_atomic_elem",
    "__mutsu_cas_array_elem",
    "__mutsu_cas_attr",
    "__mutsu_cas_array_elem_code",
    "__mutsu_cas_array_multidim_code",
    "__mutsu_cas_array_multidim",
    "__mutsu_cas_hash_elem",
];

/// Whether `name` is an atomic scalar helper that takes its target binding as
/// the first argument (`__mutsu_atomic_*_var`, `__mutsu_cas_var`,
/// `__mutsu_cas_add_var`). The compiler tags that argument with the frame slot
/// the call site reaches (`Compiler::emit_atomic_target`), which is how a helper
/// tells an inner `my atomicint $y` from the outer `$y` it shadows (#12006).
// Cost: O(|name|).
pub fn is_atomic_var_helper_name(name: &str) -> bool {
    name.ends_with("_var")
        && (name.starts_with("__mutsu_atomic_") || name.starts_with("__mutsu_cas_"))
}

/// The `__mutsu_callable_id::` prefix `flags::CALLABLE_ID_META` marks. Kept
/// next to the flag so the two cannot drift.
pub const CALLABLE_ID_META_PREFIX: &str = "__mutsu_callable_id::";

/// The `__mutsu_sigilless_alias::` prefix `flags::SIGILLESS_ALIAS_KEY` marks.
/// Must equal `MetaNs::SigillessAlias`'s prefix (pinned by a unit test there).
pub const SIGILLESS_ALIAS_KEY_PREFIX: &str = "__mutsu_sigilless_alias::";

/// The `__mutsu_sigilless_readonly::` prefix (`MetaNs::SigillessReadonly`).
pub const SIGILLESS_READONLY_KEY_PREFIX: &str = "__mutsu_sigilless_readonly::";

/// The `__mutsu_var_default::` prefix (`MetaNs::VarDefault`).
pub const VAR_DEFAULT_KEY_PREFIX: &str = "__mutsu_var_default::";

/// The per-name metadata keys a `my` declaration drops when an earlier
/// same-named declaration left one in scope
/// ([`flags::EVER_DECL_CLEARED_META`]).
const DECL_CLEARED_META_PREFIXES: [&str; 3] = [
    SIGILLESS_ALIAS_KEY_PREFIX,
    SIGILLESS_READONLY_KEY_PREFIX,
    VAR_DEFAULT_KEY_PREFIX,
];

/// The prefix [`flags::PREDICTIVE_SEQ_ITER_KEY`] marks.
pub const PREDICTIVE_SEQ_ITER_KEY_PREFIX: &str = "__mutsu_predictive_seq_iter::";

/// True for the env keys of `$!` and `$/`. Both are scoped **per routine** in
/// raku — every sub and method gets its own implicit `my $!` / `my $/` — so the
/// CALLER's value must survive the call, and the return-side env merge has to
/// treat them like the other per-routine magic names (`_`, `@_`, `%_`,
/// `__mutsu_callable_id`) and never copy the callee's back.
///
/// `$/` was missing here, which is why a routine that matched internally
/// clobbered its caller's match:
///
/// ```raku
/// sub inner() { "zz" ~~ /(z)/; 1 }
/// "abc" ~~ /(b)(c)/;   say ~$/;   # bc
/// inner();             say ~$/;   # was `z`, must stay `bc`
/// ```
///
/// The real `Test.rakumod` hits this on every FAILING assertion (its diagnostic
/// rendering matches internally), so the next statement in the test file read a
/// clobbered `$/` — invisible to the native Rust provider, which never runs
/// Raku-level code.
///
/// Deliberately NOT applied on the block/closure path: a bare block shares its
/// enclosing routine's `$!` and `$/` — a `CATCH` block *writes* `$!` there, and
/// `if $x ~~ /y/ { }` must leave `$/` visible to the enclosing scope — so
/// skipping the merge for blocks would break `try`/`CATCH` and ordinary
/// conditional matches.
pub fn is_routine_scoped_implicit_var(name: &str) -> bool {
    match name {
        "!" | "/" => true,
        // A call's recorded capture (`runtime::call_capture`): the caller's
        // own record, if it has one, must survive the callee's return.
        "__mutsu_call_capture" => true,
        // The capture variables are views into `$/` and mutsu stores them in
        // their own env slots (`0`, `1`, ... for `$0`/`$1`, `<name>` for
        // `$<name>`), so they have to be scoped exactly like the `$/` they
        // belong to or the caller keeps `$/` and loses `$0`.
        _ => {
            let digits = !name.is_empty() && name.bytes().all(|b| b.is_ascii_digit());
            digits || (name.starts_with('<') && name.ends_with('>'))
        }
    }
}

fn compute_flags(s: &str) -> u32 {
    let mut f = flags::COMPUTED;
    if is_routine_scoped_implicit_var(s) {
        f |= flags::ROUTINE_SCOPED_IMPLICIT | flags::ROUTINE_OWNED | flags::CAPTURE_VOLATILE;
    }
    if matches!(s, "_" | "@_" | "%_") {
        f |= flags::CAPTURE_VOLATILE;
    }
    // What a `$_` is bound to (`$_ := $x`) goes with that `$_`: a routine has
    // its own, so its writes do not follow the caller's binding (#23692).
    if s == "_" || s.strip_prefix(SIGILLESS_ALIAS_KEY_PREFIX) == Some("_") {
        f |= flags::ROUTINE_OWNED;
    }
    if s.starts_with(TYPE_META_PREFIX) {
        f |= flags::SHADOW_META;
    }
    if s.starts_with("__mutsu_var_") && DECL_META_PREFIXES.iter().any(|p| s.starts_with(p)) {
        f |= flags::DECL_META;
    }
    if s.starts_with(NQP_OP_PREFIX) {
        f |= flags::NQP_OP;
    }
    if s.starts_with("__mutsu_") {
        if NATIVE_ATOMIC_HELPER_NAMES.contains(&s) {
            f |= flags::NATIVE_ATOMIC_HELPER;
        }
        if is_atomic_var_helper_name(s) {
            f |= flags::ATOMIC_TARGET_HELPER;
        }
    }
    if s.starts_with(CALLABLE_ID_META_PREFIX) {
        f |= flags::CALLABLE_ID_META;
    }
    if s.starts_with('&') || s.starts_with(CALLABLE_ID_META_PREFIX) {
        f |= flags::CODE_ENV_ENTRY;
    }
    if s.starts_with(SIGILLESS_ALIAS_KEY_PREFIX) {
        f |= flags::SIGILLESS_ALIAS_KEY;
    }
    if s.starts_with(PREDICTIVE_SEQ_ITER_KEY_PREFIX) {
        f |= flags::PREDICTIVE_SEQ_ITER_KEY;
    }
    if crate::env_key_names::is_plain_user_lexical(s) {
        f |= flags::PLAIN_USER_LEXICAL;
    }
    if crate::env_key_names::is_attr_twigil_env_key(s) {
        f |= flags::ATTR_TWIGIL_ENV_KEY;
    }
    if crate::env_key_names::is_dynamic_var_env_key(s) {
        f |= flags::DYNAMIC_VAR_ENV_KEY;
    }
    if s.as_bytes().first().is_some_and(u8::is_ascii_uppercase)
        && s.chars()
            .all(|c| c.is_alphanumeric() || matches!(c, ':' | '-' | '_'))
    {
        f |= flags::UPPER_IDENT_KEY;
    }
    if crate::env_key_names::lexically_scoped_name(s) {
        f |= flags::LEXICALLY_SCOPED;
    }
    if crate::builtin_enum_consts::is_name(s) {
        f |= flags::BUILTIN_ENUM_CONST | flags::EVER_ENV_KEY;
    }
    f
}

/// log2 of [`FLAG_CHUNK_LEN`]: `idx >> FLAG_CHUNK_BITS` picks a symbol id's
/// chunk and the low bits index within it. See [`FLAG_TABLE`].
const FLAG_CHUNK_BITS: u32 = 9;
/// Ids per flag chunk. See [`FLAG_TABLE`]. A chunk is written whole when its
/// first id arrives, so a one-line program, which interns about a thousand
/// names, pays the page faults of the chunks it fills and not of one long
/// chunk per table (4,096 ids were 24 pages of [`STR_TABLE`] alone, #19197).
const FLAG_CHUNK_LEN: usize = 1 << FLAG_CHUNK_BITS;
/// How many flag chunks [`FLAG_TABLE`] can address — ids past
/// `FLAG_CHUNKS * FLAG_CHUNK_LEN` go unmemoized.
const FLAG_CHUNKS: usize = 4096;

/// Lock-free, process-global memo of [`compute_flags`], indexed by symbol id.
///
/// The flags word is a pure function of the symbol's string, and interned ids
/// are global and append-only (an id, once assigned, is never reused or
/// remapped) — the same invariant [`wk`] relies on to cache well-known symbols
/// in a `OnceLock` for the life of the process. So the memo does not have to be
/// per-thread, and it does not need a `RefCell`: each entry is written once,
/// with the same value whoever writes it, and a reader that races a writer
/// simply sees the not-yet-[`flags::COMPUTED`] zero and recomputes. Reads and
/// writes of one entry are atomic operations on the same location, so they are
/// coherent without any ordering stronger than `Relaxed`.
///
/// That matters because the read is hot: `capture_closure_env`'s filter asks
/// for the flags of every visible env key on every closure creation, and the
/// predecessor thread-local `RefCell<Vec<u16>>` charged 33 Ir for a *hit* — a
/// thread-local access, two writes to the borrow counter plus the guard's drop,
/// and a bounds-checked `Vec` index — where the answer is one 16-bit load
/// ([#7856](https://github.com/tokuhirom/mutsu/issues/7856)).
///
/// Storage is chunked so nothing is preallocated: the static costs one pointer
/// slot per chunk, and a chunk is allocated the first time an id lands in it.
/// Ids past the table's reach fall back to recomputing, which is correct, just
/// unmemoized.
static FLAG_TABLE: [OnceLock<Box<[AtomicU32; FLAG_CHUNK_LEN]>>; FLAG_CHUNKS] =
    [const { OnceLock::new() }; FLAG_CHUNKS];

/// [`FLAG_CHUNK_BITS`] of a [`SymbolMemo`] and a [`SymbolSymMemo`]. Their
/// chunks are 16 and 32 KiB, large enough for the allocator to map them fresh,
/// so a short program only takes the pages it uses; a longer chunk table would
/// cost every memo that is allocated on the heap.
const MEMO_CHUNK_BITS: u32 = 13;
/// Ids per memo chunk.
const MEMO_CHUNK_LEN: usize = 1 << MEMO_CHUNK_BITS;
/// How many chunks a memo can address: the ids [`FLAG_TABLE`] reaches.
const MEMO_CHUNKS: usize = (FLAG_CHUNKS * FLAG_CHUNK_LEN) >> MEMO_CHUNK_BITS;

/// An empty chunk of a [`SymbolMemo`]. Zeroed by the allocator, not written:
/// a chunk is large enough to be mapped fresh, and a short program then only
/// takes the pages of the ids it asks about (#19197).
// Cost: O(1) for fresh memory; O(MEMO_CHUNK_LEN) for reused memory.
#[cold]
fn zeroed_u16_chunk() -> Box<[AtomicU16; MEMO_CHUNK_LEN]> {
    // SAFETY: an array of atomic integers is valid when all its bytes are 0.
    unsafe { Box::new_zeroed().assume_init() }
}

/// [`zeroed_u16_chunk`] for a [`SymbolSymMemo`].
// Cost: as `zeroed_u16_chunk`.
#[cold]
fn zeroed_u32_chunk() -> Box<[AtomicU32; MEMO_CHUNK_LEN]> {
    // SAFETY: as in `zeroed_u16_chunk`.
    unsafe { Box::new_zeroed().assume_init() }
}

/// A lock-free, process-global memo of a pure function of a symbol's string,
/// indexed by symbol id: the [`FLAG_TABLE`] mechanism for a caller that needs
/// its own bits (a method-name classification, ADR-15737 D2). Ids are global
/// and append-only and the function is pure, so a racing writer stores the same
/// value; a reader that loses the race recomputes. Bit 15 is the table's own
/// "computed" marker, so a memoized value uses bits 0..=14.
pub struct SymbolMemo {
    chunks: [OnceLock<Box<[AtomicU16; MEMO_CHUNK_LEN]>>; MEMO_CHUNKS],
}

impl Default for SymbolMemo {
    fn default() -> Self {
        Self::new()
    }
}

impl SymbolMemo {
    const COMPUTED: u16 = 1 << 15;

    pub const fn new() -> Self {
        Self {
            chunks: [const { OnceLock::new() }; MEMO_CHUNKS],
        }
    }

    /// `compute(sym.as_str())`, computed once per symbol. An id past the
    /// table's reach recomputes every time (correct, unmemoized).
    // Cost: O(1) on a hit (one atomic load); O(compute) once per symbol.
    #[inline]
    pub fn get(&self, sym: Symbol, compute: fn(&str) -> u16) -> u16 {
        self.get_with(sym, compute)
    }

    /// The same memo for a function that also captures this memo's immutable
    /// owner metadata. Each memo must still map a symbol to one stable value.
    // Cost: O(1) on a hit; O(compute) once per symbol.
    #[inline]
    pub fn get_with(&self, sym: Symbol, compute: impl FnOnce(&str) -> u16) -> u16 {
        let idx = sym.0 as usize;
        let Some(cell) = self.chunks.get(idx >> MEMO_CHUNK_BITS) else {
            return compute(sym.as_str());
        };
        if let Some(chunk) = cell.get() {
            let v = chunk[idx & (MEMO_CHUNK_LEN - 1)].load(Ordering::Relaxed);
            if v & Self::COMPUTED != 0 {
                return v & !Self::COMPUTED;
            }
        }
        let v = compute(sym.as_str());
        debug_assert!(
            v & Self::COMPUTED == 0,
            "memo value must leave bit 15 clear"
        );
        let chunk = cell.get_or_init(zeroed_u16_chunk);
        chunk[idx & (MEMO_CHUNK_LEN - 1)].store(v | Self::COMPUTED, Ordering::Relaxed);
        v
    }
}

/// [`SymbolMemo`] for a pure function from a symbol's string to another
/// symbol (a name reduced to its base, say): lock-free and process-global,
/// one 32-bit load on a hit. Ids are global and append-only and the function
/// is pure, so a racing writer stores the same id.
pub struct SymbolSymMemo {
    chunks: [OnceLock<Box<[AtomicU32; MEMO_CHUNK_LEN]>>; MEMO_CHUNKS],
}

impl Default for SymbolSymMemo {
    fn default() -> Self {
        Self::new()
    }
}

impl SymbolSymMemo {
    /// An entry not computed yet. The others hold the answer plus one.
    const EMPTY: u32 = 0;

    pub const fn new() -> Self {
        Self {
            chunks: [const { OnceLock::new() }; MEMO_CHUNKS],
        }
    }

    /// Marks an entry whose memoized answer is "no symbol" ([`Self::get_opt`]).
    /// Ids are a `Vec`'s length, so neither this nor `u32::MAX`, which has no successor, is
    /// ever a real id.
    const NONE: u32 = u32::MAX - 1;

    /// `compute(sym.as_str())`, computed once per symbol. An id past the
    /// table's reach recomputes every time (correct, unmemoized).
    // Cost: O(1) on a hit (one atomic load); O(compute) once per symbol.
    #[inline]
    pub fn get(&self, sym: Symbol, compute: fn(&str) -> Symbol) -> Symbol {
        self.get_with(sym, compute)
    }

    /// [`Self::get`] for a `compute` that captures fixed context (a
    /// namespace's prefix, say). Each memo must still map a symbol to one
    /// stable answer, so the captured context is the memo's own, never a
    /// per-call value.
    // Cost: O(1) on a hit (one atomic load); O(compute) once per symbol.
    #[inline]
    pub fn get_with(&self, sym: Symbol, compute: impl FnOnce(&str) -> Symbol) -> Symbol {
        let raw = self.get_raw(sym, |text| compute(text).0);
        debug_assert!(raw != Self::NONE, "a SymbolSymMemo is used by get_opt too");
        Symbol(raw)
    }

    /// [`Self::get`] for a pure function that may answer "no symbol" (a
    /// package's parent, which a top-level package has none of). A memo is
    /// used through `get`/`get_with` or through this, never both.
    // Cost: O(1) on a hit (one atomic load); O(compute) once per symbol.
    #[inline]
    pub fn get_opt(&self, sym: Symbol, compute: fn(&str) -> Option<Symbol>) -> Option<Symbol> {
        let raw = self.get_raw(sym, |text| compute(text).map_or(Self::NONE, |s| s.0));
        (raw != Self::NONE).then_some(Symbol(raw))
    }

    #[inline]
    fn get_raw(&self, sym: Symbol, compute: impl FnOnce(&str) -> u32) -> u32 {
        let idx = sym.0 as usize;
        let Some(cell) = self.chunks.get(idx >> MEMO_CHUNK_BITS) else {
            return compute(sym.as_str());
        };
        if let Some(chunk) = cell.get() {
            let v = chunk[idx & (MEMO_CHUNK_LEN - 1)].load(Ordering::Relaxed);
            if v != Self::EMPTY {
                return v - 1;
            }
        }
        let v = compute(sym.as_str());
        let chunk = cell.get_or_init(zeroed_u32_chunk);
        chunk[idx & (MEMO_CHUNK_LEN - 1)].store(v + 1, Ordering::Relaxed);
        v
    }
}

/// The already-allocated flag slot for `idx`, if any. `None` means "not
/// memoized yet" (or an id beyond the table), never "no such symbol".
#[inline]
fn flag_slot(idx: usize) -> Option<&'static AtomicU32> {
    let chunk = FLAG_TABLE.get(idx >> FLAG_CHUNK_BITS)?.get()?;
    Some(&chunk[idx & (FLAG_CHUNK_LEN - 1)])
}

/// Memoize `f` as the flags word of symbol id `idx`, allocating the chunk if
/// this is the first id to land in it. Idempotent: every writer for a given id
/// computes the same value from the same (immutable) string, so a lost race
/// stores the identical word.
fn store_flags(idx: usize, f: u32) {
    let Some(cell) = FLAG_TABLE.get(idx >> FLAG_CHUNK_BITS) else {
        return;
    };
    let chunk = cell.get_or_init(|| Box::new([const { AtomicU32::new(0) }; FLAG_CHUNK_LEN]));
    chunk[idx & (FLAG_CHUNK_LEN - 1)].store(f, Ordering::Relaxed);
}

/// The `id -> &'static str` direction of the symbol table, readable without a
/// lock, a thread-local or a `RefCell`.
///
/// Same shape and the same argument as [`FLAG_TABLE`]: ids are global and
/// append-only, each slot is written exactly once (by `intern_global`, under
/// the table's write lock and before the id escapes), and a `OnceLock` publishes
/// the leaked string with acquire/release ordering, so a reader that sees the
/// slot filled sees the whole string. It replaces a per-thread
/// `RefCell<Vec<Option<&'static str>>>` memo that charged a thread-local access,
/// a borrow-flag write pair and a bounds-checked index on every `as_str` -- the
/// single hottest symbol operation, ~3.5% of a plain method-call loop.
/// Ids past the table's reach read the global table under its lock.
static STR_TABLE: [OnceLock<Box<[OnceLock<&'static str>]>>; FLAG_CHUNKS] =
    [const { OnceLock::new() }; FLAG_CHUNKS];

/// The string of symbol id `idx` if its slot is filled and in the table's reach.
#[inline]
fn str_slot(idx: usize) -> Option<&'static str> {
    let chunk = STR_TABLE.get(idx >> FLAG_CHUNK_BITS)?.get()?;
    chunk[idx & (FLAG_CHUNK_LEN - 1)].get().copied()
}

/// Fill the string slot of symbol id `idx`, allocating its chunk on first use.
/// Called once per id, from `intern_global`, under the table's write lock.
fn store_str(idx: usize, s: &'static str) {
    let Some(cell) = STR_TABLE.get(idx >> FLAG_CHUNK_BITS) else {
        return;
    };
    let chunk = cell.get_or_init(|| (0..FLAG_CHUNK_LEN).map(|_| OnceLock::new()).collect());
    let _ = chunk[idx & (FLAG_CHUNK_LEN - 1)].set(s);
}

/// Record that `sym` has been used as an env key.
///
/// Call this from every site that can put a key into an env tier — the set is
/// closed and small precisely because `crate::env_tier::Tier` keeps its map
/// private (see that module's doc comment), and the two base tiers are
/// installed once each. Over-marking is free; under-marking is not, so a new
/// key-adding path must come through here.
///
/// The latch is monotonic and never cleared. A key that is removed from the
/// only env that held it keeps its bit, which only means the (correct) walk
/// still runs for it.
///
/// `flags()` is called first, deliberately: it guarantees the slot is stored
/// and [`flags::COMPUTED`], so the later plain `store` in
/// [`Symbol::compute_and_store_flags`] — the one path that would clobber this
/// bit — can no longer be reached for this id.
pub fn mark_env_key(sym: Symbol) {
    let f = sym.flags();
    if f & flags::EVER_ENV_KEY != 0 {
        return;
    }
    // Before the key's own bit, so that a key seen as possible is never one
    // whose name still answers "no metadata".
    note_decl_cleared_meta(sym);
    // A slot beyond the table's reach has nothing to record, and needs none:
    // `maybe_env_key` answers `true` for such an id anyway.
    match flag_slot(sym.0 as usize) {
        Some(slot) => {
            let before = slot.fetch_or(flags::EVER_ENV_KEY, Ordering::Relaxed);
            // The thread that set the bit logs the key, so each key once.
            if f & flags::SIGILLESS_ALIAS_KEY != 0 && before & flags::EVER_ENV_KEY == 0 {
                crate::alias_key_log::note(sym, true);
            }
        }
        None if f & flags::SIGILLESS_ALIAS_KEY != 0 => crate::alias_key_log::note(sym, false),
        None => {}
    }
}

/// Record on the NAME a metadata key describes that such a key exists, when
/// `key` is one of [`DECL_CLEARED_META_PREFIXES`].
// Cost: O(|key|), once per key (the caller returns early for a marked one).
fn note_decl_cleared_meta(key: Symbol) {
    let text = key.as_str();
    let Some(name) = DECL_CLEARED_META_PREFIXES
        .iter()
        .find_map(|prefix| text.strip_prefix(prefix))
    else {
        return;
    };
    let name = Symbol::intern(name);
    // `flags()` first, for the reason `mark_env_key` gives. A name out of the
    // table's reach needs no record: its reader answers `true`.
    name.flags();
    if let Some(slot) = flag_slot(name.0 as usize) {
        slot.fetch_or(flags::EVER_DECL_CLEARED_META, Ordering::Relaxed);
    }
}

/// Whether an alias, sigilless-readonly or `is default(...)` key of the
/// variable `name` *may* be in some env. `false` is a proof of absence, as
/// for [`maybe_env_key`], and one load answers it for all three keys: a
/// declaration of a name nobody bound that way has nothing to clear.
// Cost: O(1).
#[inline]
pub fn maybe_decl_cleared_meta(name: Symbol) -> bool {
    match flag_slot(name.0 as usize) {
        Some(slot) => slot.load(Ordering::Relaxed) & flags::EVER_DECL_CLEARED_META != 0,
        None => true,
    }
}

/// Set the first time a *dynamic variable's* key (`*x`, `$*OUT`) is written
/// into an env **tier** (an overlay or a capture layer; the two base tiers of
/// built-in dynamics do not count). Monotonic and process-wide: a clear flag
/// proves no env tier anywhere holds a dynamic variable, so a scan for them can
/// be skipped (`Interpreter::inherit_puller_dynamics`).
static DYNAMIC_TIER_KEY_SEEN: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// [`mark_env_key`] for a key written into an env tier: also latches
/// [`dynamic_tier_key_seen`] when the key names a dynamic variable. Every site
/// that puts a key into a `crate::env_tier::Tier` calls this one.
// Cost: O(1).
#[inline]
pub fn mark_tier_key(sym: Symbol) {
    mark_env_key(sym);
    let f = sym.flags();
    if f & flags::DYNAMIC_VAR_ENV_KEY != 0 {
        DYNAMIC_TIER_KEY_SEEN.store(true, Ordering::Relaxed);
    }
    // `flags()` above already stored the computed word, so this bit cannot be
    // clobbered by a later recompute (see `mark_env_key`).
    if f & flags::EVER_TIER_KEY == 0
        && let Some(slot) = flag_slot(sym.0 as usize)
    {
        slot.fetch_or(flags::EVER_TIER_KEY, Ordering::Relaxed);
    }
}

/// Latch [`flags::FOREIGN_BINDING`] for `sym` (ADR-19638): an env tier or a
/// base tier is about to hold, or hand out `&mut` access to, a value under
/// `sym` that may not be its own type object. Called *before* the write, so a
/// thread that sees the binding (through whatever published the env) sees the
/// bit too.
// Cost: O(1), one atomic load; the first latch per symbol adds a `fetch_or`.
#[inline]
pub fn note_foreign_binding(sym: Symbol) {
    // `flags()` first: its cold path plain-stores the computed word, which
    // must not clobber the bit (as in `mark_env_key`).
    if sym.flags() & flags::FOREIGN_BINDING == 0 {
        latch_foreign_binding(sym);
    }
}

/// The latching half of [`note_foreign_binding`], for a caller that has
/// already seen the bit clear in a flag word it loaded.
#[cold]
pub fn latch_foreign_binding(sym: Symbol) {
    if let Some(slot) = flag_slot(sym.0 as usize) {
        slot.fetch_or(flags::FOREIGN_BINDING, Ordering::Relaxed);
    }
}

/// Whether a lexical type storage key `<sym>\0...` may exist
/// ([`flags::LEXICAL_STORAGE_HEAD`]). `false` is a proof of absence.
// Cost: O(1) (one relaxed load).
#[inline]
pub fn may_have_lexical_storage(sym: Symbol) -> bool {
    match flag_slot(sym.0 as usize) {
        Some(slot) => {
            let f = slot.load(Ordering::Relaxed);
            f & flags::COMPUTED == 0 || f & flags::LEXICAL_STORAGE_HEAD != 0
        }
        None => true,
    }
}

/// Whether some env may bind `sym` to anything other than its own type object
/// (ADR-19638). `false` proves every env lookup of `sym`, on any chain, answers
/// `None` or `Package(sym)`. `true` for an id beyond [`FLAG_TABLE`]'s reach, a
/// routine-owned name (whose unset value a frame root synthesizes) and a core
/// enum constant the base tiers build on first lookup.
// Cost: O(1), one atomic load.
#[inline]
pub fn may_bind_foreign(sym: Symbol) -> bool {
    match flag_slot(sym.0 as usize) {
        Some(slot) => {
            let f = slot.load(Ordering::Relaxed);
            f & flags::COMPUTED == 0
                || f & (flags::FOREIGN_BINDING | flags::ROUTINE_OWNED | flags::BUILTIN_ENUM_CONST)
                    != 0
        }
        None => true,
    }
}

/// Whether `sym` may be held by an env tier or a tombstone anywhere in the
/// process. `false` proves that an env lookup of `sym` answers what the
/// chain's base tier holds (or nothing, where a static link hides the base
/// name from the running code), so a caller that only needs to compare that
/// answer with a known base value can skip the chain walk. `true` for an id
/// beyond [`FLAG_TABLE`]'s reach.
// Cost: O(1), one atomic load.
#[inline]
pub fn ever_tier_key(sym: Symbol) -> bool {
    match flag_slot(sym.0 as usize) {
        Some(slot) => slot.load(Ordering::Relaxed) & flags::EVER_TIER_KEY != 0,
        None => true,
    }
}

/// Whether any env tier has ever held a dynamic variable's key. `false` is a
/// proof that none does now.
// Cost: O(1).
#[inline]
pub fn dynamic_tier_key_seen() -> bool {
    DYNAMIC_TIER_KEY_SEEN.load(Ordering::Relaxed)
}

/// [`maybe_env_key`] and [`Symbol::is_routine_owned`] in one read of the flag
/// word, for the env lookup's miss path, which asks both.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum EnvKeyProbe {
    /// Never an env key anywhere: a lookup cannot find it.
    Absent,
    /// May be an env key; not routine-owned.
    Plain,
    /// May be an env key, and routine-owned (`_`, `!`, `/`, `0`, `<name>`).
    RoutineOwned,
}

// Cost: O(1).
#[inline]
pub fn env_key_probe(sym: Symbol) -> EnvKeyProbe {
    let Some(slot) = flag_slot(sym.0 as usize) else {
        // Beyond the table's reach: may be an env key, as `maybe_env_key`
        // answers.
        return if sym.is_routine_owned() {
            EnvKeyProbe::RoutineOwned
        } else {
            EnvKeyProbe::Plain
        };
    };
    let f = slot.load(Ordering::Relaxed);
    if f & flags::EVER_ENV_KEY == 0 {
        EnvKeyProbe::Absent
    } else if f & flags::ROUTINE_OWNED != 0 {
        EnvKeyProbe::RoutineOwned
    } else {
        EnvKeyProbe::Plain
    }
}

/// Whether `sym` *may* be a key in some env.
///
/// `false` is a proof of absence: no env in the process has ever held this
/// symbol as a key, so a chain walk for it cannot find anything. `true` means
/// only "look properly" — a symbol whose id is beyond [`FLAG_TABLE`]'s reach,
/// or one whose sole holder has since dropped it, both answer `true`.
#[inline]
pub fn maybe_env_key(sym: Symbol) -> bool {
    match flag_slot(sym.0 as usize) {
        Some(slot) => slot.load(Ordering::Relaxed) & flags::EVER_ENV_KEY != 0,
        None => true,
    }
}

/// The "not computed yet" sentinel of [`SHADOW_META_SUBJECT_TABLE`]. Symbol id 0
/// is a real symbol, so the empty state cannot be zero; no symbol can ever have
/// id `u32::MAX` (ids are assigned from a `Vec`'s length).
const NO_SUBJECT: u32 = u32::MAX;

/// Lock-free, process-global memo of the `__mutsu_type::<name>` -> `<name>`
/// unwrapping, indexed by the METADATA symbol's id — the same structure as
/// [`FLAG_TABLE`], for the same reasons (the mapping is a pure function of an
/// immutable string, ids are append-only, and a racing writer stores the
/// identical value).
///
/// The thread-local `RefCell<FxHashMap>` this replaced charged ~41 Ir per hit
/// where the answer is one 32-bit load, and the hit rate is 100% after the
/// first ask: the closure-capture filter asks it once per visible metadata key
/// per closure creation (#7565).
///
/// Only ids that are actually `__mutsu_type::` keys ever reach the store, so a
/// program with no typed lexical allocates no chunk at all.
static SHADOW_META_SUBJECT_TABLE: [OnceLock<Box<[AtomicU32; FLAG_CHUNK_LEN]>>; FLAG_CHUNKS] =
    [const { OnceLock::new() }; FLAG_CHUNKS];

/// The already-allocated subject slot for `idx`, if any.
#[inline]
fn subject_slot(idx: usize) -> Option<&'static AtomicU32> {
    let chunk = SHADOW_META_SUBJECT_TABLE
        .get(idx >> FLAG_CHUNK_BITS)?
        .get()?;
    Some(&chunk[idx & (FLAG_CHUNK_LEN - 1)])
}

/// Memoize `subject` as the type-metadata subject of symbol id `idx`.
fn store_subject(idx: usize, subject: Symbol) {
    let Some(cell) = SHADOW_META_SUBJECT_TABLE.get(idx >> FLAG_CHUNK_BITS) else {
        return;
    };
    let chunk =
        cell.get_or_init(|| Box::new([const { AtomicU32::new(NO_SUBJECT) }; FLAG_CHUNK_LEN]));
    chunk[idx & (FLAG_CHUNK_LEN - 1)].store(subject.raw(), Ordering::Relaxed);
}

/// Pre-interned symbols for names the VM resolves on hot paths.
///
/// [`Symbol::intern`] hashes the whole string and takes a thread-local borrow,
/// so re-interning a fixed name inside a per-call code path is pure overhead —
/// it showed up as `Symbol::intern` + `LocalKey::with` in a `bench-fib`
/// profile. Each accessor resolves once per process and is a plain load
/// afterwards. Interned ids are global and append-only, so caching them in a
/// `OnceLock` is valid for the life of the process and across threads.
/// Whether `name` (a local's name) is the hidden slot a slot-closed topicalizer reads `$_`
/// through (ADR-19613): a `given`/`with` body's or an implicit-topic `for`
/// body's.
// Cost: O(1).
pub fn is_topic_slot_name(name: &str) -> bool {
    name == "__mutsu_given_topic" || name == "__mutsu_for_topic"
}

pub mod wk {
    use super::Symbol;

    macro_rules! well_known {
        ($($(#[$m:meta])* $f:ident => $s:literal;)*) => {$(
            $(#[$m])*
            #[inline(always)]
            pub fn $f() -> Symbol {
                static CELL: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
                *CELL.get_or_init(|| Symbol::intern($s))
            }
        )*};
    }

    /// [`super::is_topic_slot_name`] by symbol: two symbol compares.
    // Cost: O(1).
    #[inline]
    pub fn is_topic_slot_sym(sym: Symbol) -> bool {
        sym == given_topic() || sym == for_topic()
    }

    well_known! {
        /// The topic `$_`. Env keys are stored sigil-less, so this is `"_"`.
        topic => "_";
        /// The BOOT scalar type objects, asked of every type object a binder
        /// sees (`Value::boot_scalar_type_object`): a symbol compare, not an
        /// `as_str` plus three string compares per bind.
        boot_int => "BOOTInt";
        boot_num => "BOOTNum";
        boot_str => "BOOTStr";
        /// The backing attributes of an Array-, Hash- or Baggy-subclass
        /// instance. Asked of every `Instance` that is itemized, passed or
        /// stored, so the probe must not hash the literal each time
        /// (`Symbol::lookup` on a `&str` key is ~120 Ir).
        array_storage => "__mutsu_array_storage";
        hash_storage => "__mutsu_hash_storage";
        baggy_data => "__baggy_data__";
        /// The reserved attributes an instance of a user subclass of a
        /// built-in value type carries its payload in
        /// (`value::numeric_payload`, `builtins::native_base`), and the state
        /// keys `method_table::carried_state` recognizes an instance by. Asked
        /// of every instance a native method probe meets, so they are read by
        /// symbol rather than re-hashed as strings (#17530). Each must equal
        /// its string constant (`wk_payload_keys_match_their_constants`).
        int_payload => "__mutsu_int_value";
        num_payload => "__mutsu_num_value";
        rat_payload => "__mutsu_rat_value";
        complex_payload => "__mutsu_complex_value";
        str_payload => "__mutsu_str_value";
        native_backing => "__mutsu_native_backing";
        pair_payload => "__mutsu_pair_value";
        range_payload => "__mutsu_range_value";
        seq_payload => "__mutsu_seq_value";
        /// The attributes a built-in `Iterator` instance's dispatch shape is
        /// read from (`value::dispatch_shape::iterator_kind::shape_of`), asked on
        /// every method call on an iterator. Each must equal its string
        /// constant there.
        iter_items => "items";
        iter_map_grep_stream => "map_grep_stream";
        iter_squish_source => "squish_source";
        iter_not_predictive => "not_predictive";
        iter_known_count => "known_count";
        iter_lazy_source => "lazy_source";
        /// The read position of an array-backed iterator
        /// (`builtin_iterator_call`).
        iter_index => "index";
        /// The `SharedChannel` a `ConcBlockingQueue`-repr instance carries
        /// (`nqp_ops_async::queue_of`), read on every `nqp::push`/`shift`.
        nqp_queue => "queue";
        version_payload => "__mutsu_version_value";
        depspec_payload => "__mutsu_depspec_value";
        capture_payload => "__mutsu_capture_value";
        capture_hash => "__mutsu_capture_hash";
        proc_async_state => "__mutsu_proc_async_state";
        repo_subclass => "__mutsu_repo_subclass";
        supplier_subclass => "__mutsu_supplier_subclass";
        /// The marker an `Attribute` meta-object's instance carries; asked of every
        /// `Instance` a type check sees (`attribute_identity::is_bootstrapattr`).
        bootstrapattr_marker => "__mutsu_is_bootstrapattr";
        /// The dispatcher builtins `callsame` / `nextsame` and the `&`-sigiled
        /// env keys a lexical override of them binds under
        /// (`vm_call_dispatcher_builtin`).
        callsame => "callsame";
        /// The `Order` enum and its members, built by every `cmp`/`<=>`/`leg`
        /// result (`runtime::utils::make_order`).
        order => "Order";
        order_less => "Less";
        order_same => "Same";
        /// The `WHICH` method name, probed on every `===` operand that is an
        /// instance (`runtime/which_identity.rs`).
        which_method => "WHICH";
        order_more => "More";
        /// The OS handle type (`nqp_ops_proc::OS_HANDLE_CLASS`), asked with
        /// the BOOT scalar types of every instance receiver of a method call
        /// (`boot_collection::is_boot_collection_invocant`).
        boot_io => "BOOTIO";
        /// The built-in `Iterator` class, whose instances' dispatch shape is
        /// decoded from their attributes; asked of every instance receiver
        /// (`DispatchShape` of an `Instance`).
        iterator_class => "Iterator";
        /// The builtin a subscript's value adverbs (`:k`/`:v`/`:kv`/`:p`) lower to
        /// (`ast::SUBSCRIPT_ADVERB_FN`).
        subscript_adverb => "__mutsu_subscript_adverb";
        nextsame => "nextsame";
        amp_callsame => "&callsame";
        amp_nextsame => "&nextsame";
        /// The `make` routine and the `&make` key a lexical override of it
        /// binds under (`vm_make_ops`).
        make => "make";
        amp_make => "&make";
        /// The `$self` lexical a `self`-declaring invocant parameter binds
        /// (`crate::env_key_names::LEX_SELF`).
        lex_self => "$self";
        /// The hidden variable a multi-parameter `for` loop hands each batch of
        /// source elements to its parameter binds through, so `$_` stays the
        /// enclosing topic (`for @a -> $x, $y { $_ }`).
        for_chunk => "__mutsu_for_chunk";
        /// The hidden local an inline map/grep body reads its topic `$_`
        /// through when the loop seeds it per element (#19323,
        /// `Compiler::seed_topic_local`). Not `_`: the env's `_` keeps the
        /// caller's topic, and the slot does not mirror it.
        loop_topic => "__mutsu_loop_topic";
        /// The hidden locals an inline map/grep body reads its plain `$name`
        /// parameters through when the loop seeds them per element (#22907,
        /// `Compiler::seed_param_locals`), one per parameter in order. Not the
        /// parameters' own names: the env keeps whatever those name around the
        /// loop, and by-name resolvers must not pair them with these slots.
        loop_param => "__mutsu_loop_param";
        /// The hidden local a slot-closed `given`/`with` body reads its topic
        /// `$_` through (ADR-19613, `compiler::given_topic_slot`). Not `_`:
        /// the env's `_` keeps the enclosing topic, and by-name resolvers of
        /// `_` must not find this slot.
        given_topic => "__mutsu_given_topic";
        /// The hidden local a slot-closed implicit-topic `for` body reads its
        /// topic `$_` through (ADR-19613 D1, `ForLoopSpec::topic_slot_alias`).
        /// It holds the element's own cell when the element has one, so the
        /// alias stays observable; the env's `_` keeps the enclosing topic.
        for_topic => "__mutsu_for_topic";
        /// The method name `new`, which the constructor lane gates every
        /// `CallMethodMut` on (see `vm_ctor_lane`).
        new_method => "new";
        /// The method name `bless`, which the bless lane gates on (see
        /// `vm_bless_lane`).
        bless_method => "bless";
        /// The attribute keys of a materialized `Match`
        /// (`MatchNode::materialize_map`). A grammar parse with actions
        /// materializes every node the action walk visits, and each key was
        /// re-interned per node (a thread-local hash of the literal).
        match_str => "str";
        match_from => "from";
        match_to => "to";
        match_pos => "pos";
        match_list => "list";
        match_named => "named";
        match_silent_caps => "silent_caps";
        match_orig => "orig";
        match_sym_variant => "sym_variant";
        match_action_name => "action_name";
        match_ast => "ast";
        match_reduce_time_vars => "reduce_time_vars";
        /// The method names `Bool` and `Str`, which the truth test and the
        /// string coercions ask a composed role about
        /// (`method_table::composed_roles::role_declares`).
        bool_method => "Bool";
        str_method => "Str";
        /// The method name `Stringy`, asked of every `~$match` alongside
        /// `Str` (`exec_str_coerce_op`'s Match fast path).
        stringy_method => "Stringy";
        /// The operator `prefix:<~>`: every `~$x` first asks whether the
        /// program declared a candidate for it (`exec_str_coerce_op`).
        prefix_tilde => "prefix:<~>";
        /// The method names `perl` and `raku`: `Mu.perl` is `self.raku`, and
        /// the call entries resolve the one to the other
        /// (`Interpreter::perl_as_raku`).
        perl => "perl";
        raku => "raku";
        /// The match variable `$/`, stored sigil-less. Written by every
        /// successful `~~` and by every failed one (`clear_match_state`), so
        /// it is on the per-match path twice over (#8269).
        match_var => "/";
        /// The pending `make` payload a regex code block leaves behind.
        /// Removed before, and read after, every single-regex smartmatch.
        made => "made";
        /// The `Any` type object, the value a routine's fresh topic is seeded with.
        any => "Any";
        /// The `Mu` type object, asked of every nominal conformance check
        /// (`nominal_type_conforms_general`).
        mu => "Mu";
        /// The numeric role names whose core ancestors `builtin_role_ancestors`
        /// answers; every other name has none.
        rational_role => "Rational";
        real_role => "Real";
        numeric_role => "Numeric";
        /// The class of a `Signature` value, whose `SigInfo` lives in a
        /// registry keyed by instance id until its last holder dies
        /// (`value::signature::sig_instance_born`).
        signature => "Signature";
        /// The program's `MAIN` registry key, checked on every import scope's
        /// exit (`drop_foreign_global_main_candidates`).
        global_main => "GLOBAL::MAIN";
        /// The dynamic `$?FILE`, stored sigil-less with its twigil.
        file => "?FILE";
        /// A lexically rebound `&return`. Probed on EVERY routine return (both
        /// the interpreter's `OpCode::Return` and the JIT's `ret` shim), so it
        /// must never be re-interned there -- the thread-local intern cache is
        /// a string-keyed hash lookup, which showed up as 5.3% of `bench-fib`.
        rebound_return => "&return";
        /// The invocant, `self`. One of the fixed env keys every compiled
        /// method call writes on entry (see the family below).
        self_ => "self";
        /// The group of the methods hoisted out of one nested block of a
        /// package body, kept in their captures
        /// (`Interpreter::persist_nested_capture_writes`).
        nested_capture_group => "__mutsu_nested_capture_group";
        /// The capture of a call whose code reads it (`nqp::usecapture`),
        /// bound in the callee env for the return writeback of its cells
        /// (`runtime::call_capture`).
        call_capture => "__mutsu_call_capture";
        /// `::?CLASS`, written on every compiled method entry.
        class_decl => "?CLASS";
        /// `::?ROLE`: written when the method came from a role, removed
        /// otherwise — so a method call touches this key either way.
        role_decl => "?ROLE";
        /// The per-routine `$!`, reset to Nil on entry.
        error_var => "!";
        /// The implicit `*%_` named slurpy every method carries.
        named_slurpy => "%_";
        /// The legacy `@_` positional slurpy every call binds.
        positional_slurpy => "@_";
        /// The routine-frame name a nameless compiled routine is pushed under
        /// (so `&?ROUTINE` works inside an anonymous sub).
        anon_routine => "<anon>";
        /// The self-reference `&?BLOCK` every closure call installs on entry.
        block_var => "&?BLOCK";
        /// The routine-frame name a pointy/bare block is pushed under, so
        /// `&?ROUTINE` skips it and finds the enclosing sub.
        pointy_block => "<pointy-block>";
        /// The sigil-carrying spelling of the topic, written next to the
        /// sigil-less `_` on the explicit-topic override path.
        topic_sigiled => "$_";
        /// The empty package name, i.e. "no package set".
        empty_package => "";
        /// The default top-level package every unqualified declaration lands in.
        global_package => "GLOBAL";
        /// The `Main` package a sigiled free variable is also looked up under
        /// (`$x` -> `$Main::x`, `get_env_with_main_alias`).
        main_package => "Main";
        /// `.map`, probed by name on every map/grep reification to ask whether
        /// an `augment class Array { method map {...} }` shadows the native
        /// loop (`native_lever_a_user_override`).
        map => "map";
        /// `.gist`, probed by the same gate before the native stringification
        /// of a value reaches `note`/`say`.
        gist => "gist";
        /// The "we are inside a re-entrant source `EVAL`" marker, probed on
        /// EVERY closure creation by `capture_bare_callees` to decide whether
        /// the import-alias escape gate applies. The common program never sets
        /// it, so the probe is a pure miss -- and interning the literal for it
        /// per creation cost a thread-local string-keyed hash lookup each time
        /// (0.25% of a closure-creation loop, #7557).
        in_eval => "__mutsu_in_eval";
        /// The four markers that make a Sub a call carrier
        /// (`resolution_map_grep::sub_is_call_carrier`), probed on every
        /// map/grep loop -- including once per element of a streamed
        /// `for @a.map(...)` (#10187).
        routine_name_marker => "__mutsu_routine_name";
        compose_left_marker => "__mutsu_compose_left";
        identity_callable_marker => "__mutsu_identity_callable";
        multi_dispatch_candidates => "__mutsu_multi_dispatch_candidates";
        /// On a captured-candidate dispatcher (`multi_dispatch_candidates`):
        /// the family's proto as a code object, when it does more than
        /// dispatch. A call through the dispatcher runs it, and its `{*}`
        /// redispatches to the captured candidates (ADR-8751 stage 2).
        multi_dispatch_proto => "__mutsu_multi_dispatch_proto";
        /// On a captured-candidate dispatcher: the family's only-star proto
        /// as a code object, kept for introspection (`.signature`) once the
        /// proto's own scope is gone. A call does not run it.
        multi_dispatch_declared_proto => "__mutsu_multi_dispatch_declared_proto";
        /// On a captured-candidate dispatcher of a built-in operator's user
        /// candidates (`multi infix:<+>` a block-scoped `use` imported): a
        /// call no captured candidate accepts goes to the built-in operator
        /// instead of failing (ADR-8751 stage 2).
        multi_dispatch_builtin_fallback => "__mutsu_multi_dispatch_builtin_fallback";
        /// On the same dispatcher when the imported family carries its own
        /// `proto sub infix:<op>`: the proto shadows the built-in operator
        /// (rakudo: only its candidates exist), so a call none of them accepts
        /// is `X::Multi::NoMatch` rather than the built-in's answer.
        multi_dispatch_proto_shadows_core => "__mutsu_multi_dispatch_proto_shadows_core";
        /// On the dispatcher a block-scoped `use` bound for an imported multi
        /// family (ADR-8751 stage 2): its captured candidates are the whole
        /// family in that scope, so `.candidates` lists them and not the
        /// registry's candidates of the name, an outer family included (#19950).
        multi_dispatch_lexical_family => "__mutsu_multi_dispatch_lexical_family";
        /// The routine a lazy `gather` body's `samewith` redispatches, captured
        /// into the gather's env (`capture_samewith_context_into`).
        samewith_lexical_name => "__mutsu_samewith_lexical_name";
        /// Companion of `samewith_lexical_name`: that routine's invocant.
        samewith_lexical_invocant => "__mutsu_samewith_lexical_invocant";
        /// Companion of `samewith_lexical_name` for an explicit proto method body.
        samewith_lexical_proto_owner => "__mutsu_samewith_lexical_proto_owner";
        /// The `Method` object a `.assuming`-primed method callable invokes
        /// (`$type.^lookup('m').assuming($obj)`), so the call binds its
        /// invocant the way the object's own `CALL-ME` does.
        assuming_callee_marker => "__mutsu_assuming_callee";
        /// A callable's kind tag (`"WhateverCode"`, ...), probed by the map
        /// loops' routine-callback gate.
        callable_type => "__mutsu_callable_type";
        /// A WhateverCode's source text (`*.not`), read by its `.raku` / `.gist`.
        whatever_source => "__mutsu_whatever_source";
        /// Set on a captured `multi` candidate declared `is default`, so the
        /// dispatchee row built from the code object keeps the tie-break.
        multi_is_default => "__mutsu_multi_is_default";
        /// The rw map loop's `$_`-write mirror (`eval_map_over_items_rw_into`).
        rw_map_topic => "__mutsu_rw_map_topic__";
        /// The grep loop's per-element topic source key.
        grep_topic_source => "__mutsu_grep_topic_source";
        /// The `FatRat` type object, compared against a resolved
        /// `$*RAT-OVERFLOW` on every Rat-family arithmetic op
        /// (`Interpreter::rat_overflow_scope_for`).
        fat_rat => "FatRat";
        /// The built-in scalar types, the receiver key of the smartmatch type
        /// memo (`builtin_scalar_kind`).
        int_type => "Int";
        num_type => "Num";
        str_type => "Str";
        bool_type => "Bool";
        rat_type => "Rat";
        complex_type => "Complex";
        /// The smartmatch protocol's method, probed on every type-object
        /// matcher (`smart_match_inner`).
        accepts_method => "ACCEPTS";
        /// The built-in classes a user subclass needs a native payload for,
        /// looked for in the class's MRO on every `bless`
        /// (`seed_native_subclass_payloads`, `seed_concurrency_payload`,
        /// `seed_repository_state`, `seed_iteration_buffer_storage`): a symbol
        /// compare per MRO entry, not an `as_str` plus a `memcmp`.
        attribute_class => "Attribute";
        depspec_class => "CompUnit::DependencySpecification";
        capture_class => "Capture";
        match_class => "Match";
        grammar_class => "Grammar";
        promise_class => "Promise";
        channel_class => "Channel";
        supplier_class => "Supplier";
        supplier_preserving_class => "Supplier::Preserving";
        repo_installation_class => "CompUnit::Repository::Installation";
        repo_filesystem_class => "CompUnit::Repository::FileSystem";
        iteration_buffer_class => "IterationBuffer";
        /// The construction-phase submethods, called by name once per class
        /// level on every construction (`run_construction_phase_steps`).
        tweak_method => "TWEAK";
        build_method => "BUILD";
    }

    /// How many positional-capture index names ([`capture_index`]) are served
    /// from the pre-interned table. `$0`..`$15` covers essentially every real
    /// pattern; a wider one falls back to the allocating path.
    const CAPTURE_INDEX_CACHED: usize = 16;

    /// The env key for positional capture `$i`, i.e. the decimal spelling of
    /// `i`. Capture vars are stored sigil-less, so `$0`'s key is `"0"`.
    ///
    /// The by-name spelling of this is `env.insert(i.to_string(), ...)`, which
    /// allocates a `String` and then re-interns it — per capture, per match.
    /// Interning a fixed name is exactly what this module exists to avoid
    /// (#8269).
    ///
    /// Each index is interned **lazily**, on first use, rather than the whole
    /// table at once: interning a numeric name registers it in the symbol
    /// table's capture-shape registry, which `reset_capture_env_vars` probes
    /// per match. Priming all sixteen up front would make a program that only
    /// ever uses `$0` pay fifteen extra probes per match forever.
    #[inline]
    pub fn capture_index(i: usize) -> Symbol {
        static CELLS: [std::sync::OnceLock<Symbol>; CAPTURE_INDEX_CACHED] =
            [const { std::sync::OnceLock::new() }; CAPTURE_INDEX_CACHED];
        match CELLS.get(i) {
            Some(cell) => *cell.get_or_init(|| Symbol::intern(&i.to_string())),
            None => Symbol::intern(&i.to_string()),
        }
    }

    /// Whether `key` is one of the fixed per-call env keys the well-known
    /// method-entry family above covers. Only used by debug assertions and
    /// tests that check the string-keyed and symbol-keyed spellings agree.
    #[cfg(test)]
    pub fn method_entry_keys() -> [(Symbol, &'static str); 5] {
        [
            (self_(), "self"),
            (class_decl(), "?CLASS"),
            (role_decl(), "?ROLE"),
            (error_var(), "!"),
            (named_slurpy(), "%_"),
        ]
    }
}

impl Symbol {
    /// The raw interned id. Only for storing a `Symbol` where a plain integer is
    /// needed (an `AtomicU32` slot); pair with [`Symbol::from_raw`].
    pub fn raw(self) -> u32 {
        self.0
    }

    /// Rebuild a `Symbol` from an id produced by [`Symbol::raw`]. Ids are
    /// append-only and never remapped, so a round trip is always valid.
    pub fn from_raw(id: u32) -> Symbol {
        Symbol(id)
    }

    /// Whether this is one of the three names a method frame's record owns
    /// (`self`, `?CLASS`, `?ROLE`): no `Env` key stores them (ADR-14843).
    // Cost: O(1).
    #[inline]
    pub fn is_frame_fixture(self) -> bool {
        self == wk::self_() || self == wk::class_decl() || self == wk::role_decl()
    }

    /// Intern a string and return its `Symbol`.  If the string has already been
    /// interned, the existing symbol is returned (idempotent).
    pub fn intern(s: &str) -> Symbol {
        INTERN_CALLS.with(|c| c.set(c.get().wrapping_add(1)));
        // Thread-local memo first: interned symbols are global and append-only
        // (an id, once assigned to a string, is never reused or remapped), so a
        // cached `str -> Symbol` mapping is valid for the life of the process
        // and can never go stale. Serving repeat interns from here keeps the hot
        // path (re-interning the same variable/package names every loop
        // iteration) entirely off the globally-shared `RwLock`, which otherwise
        // read-contends across worker threads and serializes CPU-bound `start`
        // blocks (profiled: `Symbol::intern` was 90% of an 8-thread run, 43% of
        // it in `RwLock::read_contended`).
        if let Some(sym) = text_memo_get(s) {
            return sym;
        }
        Self::intern_past_memo(s)
    }

    /// [`Symbol::intern`] past a [`TEXT_MEMO`] miss. Out of line so the memo
    /// hit, the common case, is a small leaf that saves no registers.
    // Cost: O(n) to hash `s`, n = `s.len()`, plus the global table on a miss.
    #[cold]
    #[inline(never)]
    fn intern_past_memo(s: &str) -> Symbol {
        if let Some((key, sym)) =
            INTERN_CACHE.with(|c| c.borrow().get_key_value(s).map(|(k, v)| (*k, *v)))
        {
            text_memo_put(sym, key);
            return sym;
        }
        let (sym, key) = Self::intern_global(s);
        INTERN_CACHE.with(|c| {
            c.borrow_mut().insert(key, sym);
        });
        text_memo_put(sym, key);
        sym
    }

    /// [`Symbol::intern`] for text that lives for the whole process (a string
    /// literal a table returns, such as a built-in type name): memoized by
    /// the text's address, so a repeat costs one integer hash instead of
    /// hashing and comparing the bytes (#22593).
    // Cost: O(1) on a memo hit; O(n) once per distinct address, n = text length.
    #[inline]
    pub fn intern_static(s: &'static str) -> Symbol {
        let key = (s.as_ptr() as usize, s.len());
        if let Some(sym) = STATIC_INTERN_CACHE.with(|c| c.borrow().get(&key).copied()) {
            return sym;
        }
        let sym = Symbol::intern(s);
        STATIC_INTERN_CACHE.with(|c| {
            c.borrow_mut().insert(key, sym);
        });
        sym
    }

    /// Look a string up *without* interning it: `Some` only if the string has
    /// already been interned by someone. Used by `crate::value::AttrMap`'s
    /// string-keyed convenience lookups (`attrs.get("name")`), where a name that
    /// was never interned cannot possibly be a key in the map — so a miss must
    /// not grow the (append-only, leaked) symbol table with a name nothing else
    /// uses.
    pub fn lookup(s: &str) -> Option<Symbol> {
        if let Some(sym) = text_memo_get(s) {
            return Some(sym);
        }
        Self::lookup_past_memo(s)
    }

    /// [`Symbol::lookup`] past a [`TEXT_MEMO`] miss, out of line as
    /// [`Symbol::intern_past_memo`] is.
    // Cost: O(n) to hash `s`, n = `s.len()`, plus the global table on a miss.
    #[cold]
    #[inline(never)]
    fn lookup_past_memo(s: &str) -> Option<Symbol> {
        if let Some((key, sym)) =
            INTERN_CACHE.with(|c| c.borrow().get_key_value(s).map(|(k, v)| (*k, *v)))
        {
            text_memo_put(sym, key);
            return Some(sym);
        }
        let (key, sym) = {
            let table = global_table().read().unwrap();
            table.str_to_id.get_key_value(s).map(|(k, v)| (*k, *v))
        }?;
        INTERN_CACHE.with(|c| {
            c.borrow_mut().insert(key, sym);
        });
        text_memo_put(sym, key);
        Some(sym)
    }

    /// Intern via the globally-shared table (the source of truth for id
    /// assignment). Only reached on a thread-local cache miss. Also returns
    /// the table's leaked copy of the text, which the thread-local memo keys
    /// on.
    fn intern_global(s: &str) -> (Symbol, &'static str) {
        // Fast path: read lock only.
        {
            let table = global_table().read().unwrap();
            if let Some((&key, &sym)) = table.str_to_id.get_key_value(s) {
                return (sym, key);
            }
        }
        // Slow path: acquire write lock and insert.
        let mut table = global_table().write().unwrap();
        // Double-check after acquiring write lock.
        if let Some((&key, &sym)) = table.str_to_id.get_key_value(s) {
            return (sym, key);
        }
        // A lexical type's storage key latches its bare spelling first, so
        // the head is interned (and its flags primed) before the latch is
        // set on it.
        let storage_head = match s.find('\0') {
            Some(nul) if nul > 0 => Some(match table.str_to_id.get(&s[..nul]) {
                Some(&head) => head,
                None => Self::insert_new_locked(&mut table, &s[..nul]),
            }),
            _ => None,
        };
        let sym = Self::insert_new_locked(&mut table, s);
        if let Some(head) = storage_head
            && let Some(slot) = flag_slot(head.0 as usize)
        {
            slot.fetch_or(flags::LEXICAL_STORAGE_HEAD, Ordering::Relaxed);
        }
        (sym, table.id_to_str[sym.0 as usize])
    }

    /// Assign the next id to `s`, which the table (write-locked by the
    /// caller) does not hold yet: the one place an id is ever assigned.
    fn insert_new_locked(table: &mut SymbolTable, s: &str) -> Symbol {
        let id = table.id_to_str.len() as u32;
        let sym = Symbol(id);
        let leaked: &'static str = Box::leak(s.to_owned().into_boxed_str());
        table.id_to_str.push(leaked);
        store_str(id as usize, leaked);
        if let Some(slash) = leaked.find('/')
            && crate::str_scan::has_double_colon(leaked)
        {
            table.slash_ids.push((id, slash as u32));
        }
        table.str_to_id.insert(leaked, sym);
        // Prime the flags memo here, the one place an id is ever assigned, so
        // `Symbol::flags` is a pure read for every id that exists. `compute_flags`
        // is pure string arithmetic — it interns nothing — so calling it under the
        // table's write lock cannot re-enter.
        store_flags(id as usize, compute_flags(leaked));
        // The qualified-member indexes (#9171, #9845) are not fed from here:
        // they fold this append-only id sequence in lazily on their first
        // read, which keeps them a superset at no startup cost.
        // Record the capture shape once, here, where a name becomes a symbol
        // for the first time. Doing it at the intern choke point rather than at
        // the (many) sites that insert a capture into the env is what makes the
        // registry a guaranteed superset: no key can reach an env without
        // passing through here first.
        if let Some(shape) = capture_shape_of(leaked) {
            // Push while the symbol-table write lock is STILL held, so no other
            // thread can observe the name as interned before it is registered:
            // a racing thread that saw the table entry first would use the
            // symbol as an env key that `reset_capture_env_vars` then missed.
            // Lock order is one-way (table write -> registry write; the reader
            // takes the registry lock alone and releases it before touching an
            // env), so there is no cycle to deadlock on.
            let mut shaped = capture_shaped().write().unwrap();
            match shape {
                CaptureShape::Numeric => shaped.0.push(sym),
                CaptureShape::Angle => shaped.1.push(sym),
            }
        }
        sym
    }

    /// Borrow the symbol's string without allocating. The returned `&'static
    /// str` is valid for the whole process (interned strings are never freed),
    /// and no lock is held after this returns — safe to keep across arbitrary
    /// downstream calls, unlike `with_str`'s old lock-scoped borrow.
    // Cost: O(1), two atomic loads; no thread-local, no lock for any id below the table's reach.
    #[inline]
    pub fn as_str(&self) -> &'static str {
        let idx = self.0 as usize;
        if let Some(s) = str_slot(idx) {
            return s;
        }
        Self::as_str_from_table(idx)
    }

    /// [`Symbol::as_str`]'s fallback for an id past the slot table's reach:
    /// out of line, so the slot read inlines into callers on its own.
    #[cold]
    #[inline(never)]
    fn as_str_from_table(idx: usize) -> &'static str {
        global_table().read().unwrap().id_to_str[idx]
    }

    /// This symbol's memoized [`flags`] word — see that module for what the
    /// bits mean and why the merge path needs them fused into one lookup.
    ///
    /// Computed on first ask and cached per thread. Test the result with the
    /// `flags::*` constants, e.g.
    /// `sym.flags() & flags::ROUTINE_SCOPED_IMPLICIT != 0`.
    /// The interned id: dense and process-unique, for the lock-free bit sets
    /// that are keyed by symbol (`raw_invocant::raw_invocant_method_possible_for`).
    // Cost: O(1).
    #[inline]
    pub fn raw_id(self) -> u32 {
        self.0
    }

    pub fn flags(self) -> u32 {
        let idx = self.0 as usize;
        if let Some(slot) = flag_slot(idx) {
            let f = slot.load(Ordering::Relaxed);
            if f & flags::COMPUTED != 0 {
                return f;
            }
        }
        self.compute_and_store_flags(idx)
    }

    /// The miss half of [`Symbol::flags`]. Reached once per symbol in the
    /// ordinary case (`intern_global` primes the memo as it assigns the id), and
    /// on the losing side of a race between a thread that interns a name and one
    /// that asks about it before the store lands.
    #[cold]
    #[inline(never)]
    fn compute_and_store_flags(self, idx: usize) -> u32 {
        let f = compute_flags(self.as_str());
        store_flags(idx, f);
        f
    }

    /// Whether this symbol names a routine-owned implicit (`$_`, `$!`, `$/`
    /// and its capture views `0`, `<name>`), which a by-name lookup does not
    /// look for past the routine's frame root (ADR-12529 phase 3,
    /// `env::routine_owned`); see [`flags::ROUTINE_OWNED`].
    #[inline]
    pub fn is_routine_owned(self) -> bool {
        self.flags() & flags::ROUTINE_OWNED != 0
    }

    /// Memoized [`crate::env_key_names::is_plain_user_lexical`] for this symbol's string.
    #[inline]
    pub fn is_plain_user_lexical(self) -> bool {
        self.flags() & flags::PLAIN_USER_LEXICAL != 0
    }

    /// Memoized [`crate::env_key_names::lexically_scoped_name`] for this symbol's string.
    // Cost: O(1).
    #[inline]
    pub fn is_lexically_scoped(self) -> bool {
        self.flags() & flags::LEXICALLY_SCOPED != 0
    }

    /// Memoized [`crate::env_key_names::is_attr_twigil_env_key`] for this symbol's string.
    #[inline]
    pub fn is_attr_twigil_env_key(self) -> bool {
        self.flags() & flags::ATTR_TWIGIL_ENV_KEY != 0
    }

    /// Memoized [`crate::env_key_names::is_dynamic_var_env_key`] for this symbol's string.
    #[inline]
    pub fn is_dynamic_var_env_key(self) -> bool {
        self.flags() & flags::DYNAMIC_VAR_ENV_KEY != 0
    }

    /// Whether this is a `__mutsu_sigilless_alias::` or
    /// `__mutsu_predictive_seq_iter::` key: the only keys
    /// `merge_sigilless_alias_writes` acts on.
    // Cost: O(1).
    #[inline]
    pub fn is_alias_merge_key(self) -> bool {
        self.flags() & (flags::SIGILLESS_ALIAS_KEY | flags::PREDICTIVE_SEQ_ITER_KEY) != 0
    }

    /// Memoized "is this a `&`-routine binding or its `__mutsu_callable_id::`
    /// marker" — the block-scope save/restore predicate. See
    /// [`flags::CODE_ENV_ENTRY`].
    #[inline]
    pub fn is_code_env_entry(self) -> bool {
        self.flags() & flags::CODE_ENV_ENTRY != 0
    }

    /// The *subject* of a `__mutsu_type::<name>` metadata key: the symbol of
    /// `<name>`, which is the env key the constraint belongs to. `None` for
    /// any symbol that is not such a key.
    ///
    /// This is the inverse of
    /// `Interpreter::type_meta_key_for_sym`,
    /// and it is memoized for the same reason that one is: both directions of
    /// the mapping are fixed for the life of the process (symbols are
    /// append-only), and both are asked on hot paths — the closure-capture
    /// filter asks it once per visible metadata key per closure creation, and
    /// the scoped-overlay return merge (`CompiledCode::is_callee_local_sym`)
    /// asks it once per metadata key per named call. Computing it meant
    /// resolving the symbol, re-scanning the prefix, and re-interning the
    /// suffix — a string hash — every single time.
    #[inline]
    pub fn shadow_meta_subject(self) -> Option<Symbol> {
        if self.flags() & flags::SHADOW_META == 0 {
            return None;
        }
        let idx = self.0 as usize;
        if let Some(slot) = subject_slot(idx) {
            let raw = slot.load(Ordering::Relaxed);
            if raw != NO_SUBJECT {
                return Some(Symbol(raw));
            }
        }
        self.compute_and_store_shadow_meta_subject(idx)
    }

    /// The miss half of [`Symbol::shadow_meta_subject`]: reached once per
    /// metadata symbol (plus the losing side of a race), and it interns, so it
    /// must not be inlined into the capture filter.
    #[cold]
    #[inline(never)]
    fn compute_and_store_shadow_meta_subject(self, idx: usize) -> Option<Symbol> {
        let text = self.as_str();
        let subject = Symbol::intern(text.strip_prefix(TYPE_META_PREFIX)?);
        store_subject(idx, subject);
        Some(subject)
    }

    /// The variable a declaration-metadata key (`flags::DECL_META`:
    /// `__mutsu_var_default::<name>`, `__mutsu_var_dynamic::<name>`) records,
    /// or `None` for any other symbol. Memoized in the same per-id table as
    /// [`Symbol::shadow_meta_subject`]: the two flags never meet on one id.
    // Cost: O(1) after the first ask per symbol.
    #[inline]
    pub fn decl_meta_subject(self) -> Option<Symbol> {
        if self.flags() & flags::DECL_META == 0 {
            return None;
        }
        let idx = self.0 as usize;
        if let Some(slot) = subject_slot(idx) {
            let raw = slot.load(Ordering::Relaxed);
            if raw != NO_SUBJECT {
                return Some(Symbol(raw));
            }
        }
        self.compute_and_store_decl_meta_subject(idx)
    }

    /// The miss half of [`Symbol::decl_meta_subject`].
    #[cold]
    #[inline(never)]
    fn compute_and_store_decl_meta_subject(self, idx: usize) -> Option<Symbol> {
        let text = self.as_str();
        let rest = DECL_META_PREFIXES
            .iter()
            .find_map(|p| text.strip_prefix(p))?;
        let subject = Symbol::intern(rest);
        store_subject(idx, subject);
        Some(subject)
    }

    /// Resolve the symbol back to its string representation.
    /// Prefer `as_str()` on hot paths — this allocates a fresh `String`.
    pub fn resolve(&self) -> String {
        self.as_str().to_owned()
    }

    /// Return the internal numeric ID of this symbol (unique per interned string).
    pub fn id(&self) -> u32 {
        self.0
    }

    /// Rebuild a `Symbol` from an ID previously obtained via [`Symbol::id`].
    /// For the NaN-boxed `Value` payload round-trip (layer 3b-1) only: the ID
    /// must come from a real interned symbol, or later resolution will index
    /// out of bounds.
    pub fn from_id(id: u32) -> Symbol {
        Symbol(id)
    }

    /// Execute a closure with a borrowed reference to the underlying string.
    /// The lock is released before the closure runs (see `as_str`).
    pub fn with_str<F, R>(&self, f: F) -> R
    where
        F: FnOnce(&str) -> R,
    {
        f(self.as_str())
    }

    pub fn starts_with(&self, prefix: &str) -> bool {
        self.as_str().starts_with(prefix)
    }

    pub fn ends_with(&self, suffix: &str) -> bool {
        self.as_str().ends_with(suffix)
    }

    pub fn contains_str(&self, needle: &str) -> bool {
        self.as_str().contains(needle)
    }

    pub fn strip_prefix_str(&self, prefix: &str) -> Option<String> {
        self.as_str().strip_prefix(prefix).map(|r| r.to_owned())
    }

    pub fn strip_prefix_char(&self, prefix: char) -> Option<String> {
        self.as_str().strip_prefix(prefix).map(|r| r.to_owned())
    }

    pub fn rsplit_once_str(&self, delimiter: &str) -> Option<(String, String)> {
        self.as_str()
            .rsplit_once(delimiter)
            .map(|(a, b)| (a.to_owned(), b.to_owned()))
    }

    pub fn len(&self) -> usize {
        self.as_str().len()
    }

    pub fn is_empty(&self) -> bool {
        self.as_str().is_empty()
    }
}

/// How many times **this thread** has called [`Symbol::intern`], memo hits
/// included.
///
/// Distinct from [`interned_count`]: that one counts the names that exist, this
/// one counts the asks. A repeat intern still hashes and compares the whole key
/// string, so a fixed name re-interned once per operation is measurable waste —
/// and because this counter is exact and load-independent, a test can pin that a
/// hot path has stopped doing it without timing anything (#8269). Pinned by
/// `tests/regex_match_intern_budget.rs`.
pub fn intern_calls() -> u64 {
    INTERN_CALLS.with(|c| c.get())
}

/// How many distinct strings the process has interned so far.
///
/// The table is append-only and its entries are leaked for the process
/// lifetime, so this doubles as a leak gauge: in a long-lived process (the
/// language server of ADR-0065) a workload that keeps growing this number while
/// re-analysing the *same* document is manufacturing fresh names, and every one
/// of them costs permanent memory. Pinned by `tests/long_lived_parse.rs`.
pub fn interned_count() -> usize {
    global_table().read().unwrap().id_to_str.len()
}

/// Call `f` on every symbol whose id is `from` or later, in id order, and
/// return the id one past the last one visited: the `from` to pass next time.
/// Ids are append-only, so repeated calls visit every symbol exactly once --
/// how a lazily built index catches up (#10228).
///
/// The table read lock is held while `f` runs, so `f` must not intern.
// Cost: O(m), m = symbols interned at or after `from`.
pub fn for_each_interned_since(from: usize, mut f: impl FnMut(Symbol, &'static str)) -> usize {
    let table = global_table().read().unwrap();
    let names = &table.id_to_str;
    for (id, &text) in names.iter().enumerate().skip(from) {
        f(Symbol(id as u32), text);
    }
    names.len()
}

/// The number of interned qualified symbols whose text holds a `/`.
pub fn interned_slash_count() -> usize {
    global_table()
        .read()
        .unwrap_or_else(|e| e.into_inner())
        .slash_ids
        .len()
}

/// [`for_each_interned_since`] over only the qualified symbols whose text holds
/// a `/`, each with the byte offset of its first `/`: `from` and the returned
/// position count those symbols, not ids.
// Cost: O(m), m = such symbols interned since position `from`.
pub fn for_each_slash_interned_since(
    from: usize,
    mut f: impl FnMut(Symbol, &'static str, usize),
) -> usize {
    let table = global_table().read().unwrap_or_else(|e| e.into_inner());
    for &(id, slash) in table.slash_ids.iter().skip(from) {
        f(Symbol(id), table.id_to_str[id as usize], slash as usize);
    }
    table.slash_ids.len()
}

impl fmt::Debug for Symbol {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Symbol({}: {:?})", self.0, self.as_str())
    }
}

impl fmt::Display for Symbol {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

/// Fixed names the runtime interns over and over on hot paths.
///
/// `Symbol::intern` is already memoized per thread, but the memo is a
/// `FxHashMap<String, Symbol>` — a repeat intern still hashes the whole string
/// and compares it. For a literal that is re-interned on *every* closure
/// creation or method dispatch, that is pure waste: symbol ids are process-global
/// and append-only, so the id can be computed once and copied thereafter.
///
/// Add a name here only when a profile shows the intern on a per-operation hot
/// path; a `LazyLock` read is cheap but not free.
pub mod well_known {
    use super::Symbol;
    use std::sync::LazyLock;

    /// The empty name every anonymous closure value carries.
    #[inline]
    pub fn anon() -> Symbol {
        static SYM: LazyLock<Symbol> = LazyLock::new(|| Symbol::intern(""));
        *SYM
    }

    /// Closure-identity metadata: the `WhateverCode` marker.
    #[inline]
    pub fn callable_type() -> Symbol {
        static SYM: LazyLock<Symbol> = LazyLock::new(|| Symbol::intern("__mutsu_callable_type"));
        *SYM
    }

    /// Marks an env as a declared method's capture (`1`: the declaration
    /// frame's, `2`: a class-how added method's); asked on every closure
    /// creation inside a method (`box_captured_lexicals`).
    #[inline]
    pub fn declared_method_capture() -> Symbol {
        static SYM: LazyLock<Symbol> =
            LazyLock::new(|| Symbol::intern("__mutsu_declared_method_capture"));
        *SYM
    }

    /// The declared return type a routine's env carries for its own body.
    #[inline]
    pub fn return_type() -> Symbol {
        static SYM: LazyLock<Symbol> = LazyLock::new(|| Symbol::intern("__mutsu_return_type"));
        *SYM
    }

    /// The captured candidate list a materialized proto/multi dispatcher Sub
    /// carries. Probed on EVERY indirect call (`$code(...)`, `.&meth`) by
    /// `vm_call_on_value` before it can reach the compiled closure path, so a
    /// per-call intern of the literal is pure waste (#8302).
    #[inline]
    pub fn multi_dispatch_candidates() -> Symbol {
        static SYM: LazyLock<Symbol> =
            LazyLock::new(|| Symbol::intern("__mutsu_multi_dispatch_candidates"));
        *SYM
    }

    /// The dispatcher name that goes with [`multi_dispatch_candidates`].
    #[inline]
    pub fn multi_dispatch_name() -> Symbol {
        static SYM: LazyLock<Symbol> =
            LazyLock::new(|| Symbol::intern("__mutsu_multi_dispatch_name"));
        *SYM
    }

    /// `^find_method`/`.can` dispatcher metadata: the candidate index. Probed
    /// first by `sub_multi_method_dispatcher_name`, which runs on every
    /// indirect call (#8302).
    #[inline]
    pub fn lookup_candidate_idx() -> Symbol {
        static SYM: LazyLock<Symbol> =
            LazyLock::new(|| Symbol::intern("__mutsu_lookup_candidate_idx"));
        *SYM
    }

    /// `^find_method`/`.can` dispatcher metadata: the class looked up in.
    #[inline]
    pub fn lookup_class() -> Symbol {
        static SYM: LazyLock<Symbol> = LazyLock::new(|| Symbol::intern("__mutsu_lookup_class"));
        *SYM
    }

    /// `^find_method`/`.can` dispatcher metadata: the method name to redispatch.
    #[inline]
    pub fn lookup_method() -> Symbol {
        static SYM: LazyLock<Symbol> = LazyLock::new(|| Symbol::intern("__mutsu_lookup_method"));
        *SYM
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn same_bytes_sees_every_byte() {
        for n in 0..24usize {
            let a: Vec<u8> = (0..n as u8).collect();
            assert!(same_bytes(&a, &a.clone()));
            for at in 0..n {
                let mut b = a.clone();
                b[at] ^= 0x80;
                assert!(!same_bytes(&a, &b), "len {n}, byte {at}");
            }
        }
    }

    #[test]
    fn text_memo_rechecks_reused_heap_text() {
        // The same buffer, rewritten in place, must not answer with the
        // symbol its old bytes named.
        let mut buf = String::from("addr_memo_probe_aaaa");
        let first = Symbol::intern(&buf);
        assert_eq!(Symbol::intern(&buf), first);
        buf.replace_range(16.., "bbbb");
        let second = Symbol::intern(&buf);
        assert_ne!(first, second);
        assert_eq!(second.as_str(), "addr_memo_probe_bbbb");
        assert_eq!(Symbol::lookup(&buf), Some(second));
        // The interner's own text is answered by address.
        assert_eq!(Symbol::intern(first.as_str()), first);
        assert_eq!(Symbol::lookup(first.as_str()), Some(first));
        // A lookup of text never interned stays a miss.
        buf.replace_range(16.., "cccc");
        assert_eq!(Symbol::lookup(&buf), None);
    }

    /// `SymbolSymMemo::get_opt` keeps "no symbol" apart from "not computed"
    /// and from every real id, and answers the memoized value afterwards
    /// without calling `compute` again.
    #[test]
    fn symbol_sym_memo_get_opt_memoizes_none_and_some() {
        static MEMO: SymbolSymMemo = SymbolSymMemo::new();
        let some = Symbol::intern("sym_memo_opt::Parent::Child");
        let none = Symbol::intern("sym_memo_opt_top");
        let parent = |t: &str| t.rfind("::").map(|at| Symbol::intern(&t[..at]));
        assert_eq!(
            MEMO.get_opt(some, parent).map(|s| s.as_str()),
            Some("sym_memo_opt::Parent")
        );
        assert_eq!(MEMO.get_opt(none, parent), None);
        // Memoized: a compute that would answer differently is not consulted.
        let never = |_: &str| -> Option<Symbol> { panic!("recomputed a memoized entry") };
        assert_eq!(
            MEMO.get_opt(some, never).map(|s| s.as_str()),
            Some("sym_memo_opt::Parent")
        );
        assert_eq!(MEMO.get_opt(none, never), None);
    }
    use std::collections::HashMap;

    /// `is_alias_merge_key` answers exactly the two prefixes the closure
    /// return merge used to test by string.
    #[test]
    fn alias_merge_key_flag_matches_the_prefixes() {
        for (name, want) in [
            ("__mutsu_sigilless_alias::x", true),
            ("__mutsu_sigilless_alias::!x", true),
            ("__mutsu_predictive_seq_iter::s", true),
            ("__mutsu_sigilless_readonly::x", false),
            ("$x", false),
            ("x", false),
        ] {
            assert_eq!(Symbol::intern(name).is_alias_merge_key(), want, "{name}");
        }
    }

    #[test]
    fn intern_is_idempotent() {
        let a = Symbol::intern("hello");
        let b = Symbol::intern("hello");
        assert_eq!(a, b);
    }

    #[test]
    fn intern_cache_keys_on_the_tables_leaked_text() {
        // The thread-local memo borrows the global table's own copy rather
        // than owning one (#10961).
        let sym = Symbol::intern("intern_cache_key_test");
        let key_ptr = INTERN_CACHE.with(|c| {
            c.borrow()
                .get_key_value("intern_cache_key_test")
                .map(|(k, _)| k.as_ptr())
        });
        assert_eq!(key_ptr, Some(sym.as_str().as_ptr()));
        // A fresh thread's memo is filled from the table by both entry points
        // and agrees with this thread.
        std::thread::spawn(move || {
            assert_eq!(Symbol::lookup("intern_cache_key_test"), Some(sym));
            assert_eq!(Symbol::intern("intern_cache_key_test"), sym);
            assert_eq!(Symbol::lookup("intern_cache_key_test_absent"), None);
        })
        .join()
        .unwrap();
    }

    #[test]
    fn different_strings_produce_different_symbols() {
        let a = Symbol::intern("foo_test");
        let b = Symbol::intern("bar_test");
        assert_ne!(a, b);
    }

    #[test]
    fn resolve_roundtrip() {
        let sym = Symbol::intern("roundtrip_test");
        assert_eq!(sym.resolve(), "roundtrip_test");
    }

    #[test]
    fn sym_macro_names_the_interned_symbol() {
        const NAME: &str = "sym_macro_test_const";
        assert_eq!(
            crate::sym!("sym_macro_test_lit"),
            Symbol::intern("sym_macro_test_lit")
        );
        assert_eq!(crate::sym!(NAME), Symbol::intern(NAME));
        // One call site keeps answering the same symbol.
        assert!(
            (0..3)
                .all(|_| crate::sym!("sym_macro_test_lit") == Symbol::intern("sym_macro_test_lit"))
        );
        // Across threads too: interned ids are global.
        let other = std::thread::spawn(|| crate::sym!("sym_macro_test_lit"))
            .join()
            .unwrap();
        assert_eq!(other, Symbol::intern("sym_macro_test_lit"));
    }

    #[test]
    fn sym_in_macro_tests_membership() {
        let s = Symbol::intern("Duration");
        assert!(crate::sym_in!(s, "Instant" | "Duration"));
        assert!(!crate::sym_in!(s, "Instant" | "Date"));
        assert!(crate::sym_in!(s, "Duration"));
        let r = &s;
        assert!(crate::sym_in!(*r, "Duration" | "Instant",));
    }

    #[test]
    fn as_str_resolves_across_threads_and_chunks() {
        // Symbols interned on one thread resolve on another through the global
        // slot table, including ids that land in a later chunk than the first.
        let syms: Vec<(Symbol, String)> = (0..FLAG_CHUNK_LEN + 8)
            .map(|i| {
                let name = format!("as_str_chunk_test_{i}");
                (Symbol::intern(&name), name)
            })
            .collect();
        std::thread::spawn(move || {
            for (sym, name) in &syms {
                assert_eq!(sym.as_str(), name.as_str());
            }
        })
        .join()
        .unwrap();
    }

    #[test]
    fn as_str_borrows_without_alloc() {
        let sym = Symbol::intern("as_str_test");
        let a: &'static str = sym.as_str();
        let b: &'static str = sym.as_str();
        assert_eq!(a, "as_str_test");
        // Same interned symbol hands out the same leaked storage.
        assert!(std::ptr::eq(a, b));
    }

    #[test]
    fn display_shows_string() {
        let sym = Symbol::intern("display_test");
        assert_eq!(format!("{}", sym), "display_test");
    }

    #[test]
    fn debug_shows_id_and_string() {
        let sym = Symbol::intern("debug_test");
        let dbg = format!("{:?}", sym);
        assert!(dbg.contains("debug_test"), "debug output: {}", dbg);
        assert!(dbg.starts_with("Symbol("), "debug output: {}", dbg);
    }

    #[test]
    fn symbol_is_copy() {
        let a = Symbol::intern("copy_test");
        let b = a; // Copy
        let _c = a; // still usable
        assert_eq!(a, b);
    }

    #[test]
    fn symbol_can_be_hash_key() {
        let mut map = HashMap::new();
        let sym = Symbol::intern("hashkey_test");
        map.insert(sym, 42);
        assert_eq!(map.get(&sym), Some(&42));
    }

    #[test]
    fn capture_shape_matches_the_old_env_scan_predicates() {
        // These two must stay exactly equivalent to the predicates
        // `reset_capture_env_vars` used to hand `Env::visible_keys_where`,
        // since the registry replaced that scan.
        let numeric = |s: &str| !s.is_empty() && s.chars().all(|ch| ch.is_ascii_digit());
        let angle = |s: &str| s.len() > 2 && s.starts_with('<') && s.ends_with('>');
        for s in [
            "",
            "0",
            "1",
            "42",
            "007",
            "a",
            "0a",
            "a0",
            "<>",
            "<a>",
            "<ab>",
            "<",
            ">",
            "<a",
            "a>",
            "_",
            "$/",
            "<0>",
            "1<2>",
            "\u{3042}",
            "<\u{3042}>",
            "x<y>",
        ] {
            let shape = capture_shape_of(s);
            assert_eq!(
                matches!(shape, Some(CaptureShape::Numeric)),
                numeric(s),
                "numeric shape disagrees for {s:?}"
            );
            assert_eq!(
                matches!(shape, Some(CaptureShape::Angle)),
                angle(s),
                "angle shape disagrees for {s:?}"
            );
        }
    }

    #[test]
    fn interning_a_capture_shaped_name_registers_it() {
        // The registry is a superset of the capture keys an env can hold, and
        // that only holds if `intern` records every capture-shaped name.
        let num = Symbol::intern("31337");
        let named = Symbol::intern("<capture_shape_registry_probe>");
        let plain = Symbol::intern("capture_shape_registry_plain");
        let (numeric, angle) = capture_shaped_symbols();
        assert!(numeric.contains(&num), "all-digit name was not registered");
        assert!(angle.contains(&named), "angle name was not registered");
        assert!(!numeric.contains(&plain) && !angle.contains(&plain));
        // Re-interning must not duplicate the entry.
        let before = capture_shaped_symbols().0.len();
        let _ = Symbol::intern("31337");
        assert_eq!(capture_shaped_symbols().0.len(), before);
    }

    #[test]
    fn flags_agree_with_a_fresh_computation() {
        // The memo is the only reader of `compute_flags` on the hot paths, so
        // it must answer exactly what a fresh scan of the string would.
        for name in [
            "flags_probe_plain",
            "$!",
            "!x",
            "@!attr",
            "%.attr",
            "*dyn_flag_probe",
            "__mutsu_type::flags_probe",
            "__mutsu_callable_id::flags_probe",
            "nqp::flags_probe",
            "&flags_probe_code",
            "0",
            "<flags_probe_named>",
        ] {
            let sym = Symbol::intern(name);
            // `EVER_ENV_KEY` and `EVER_TIER_KEY` are the bits in the word that
            // are NOT a property of the string -- they are runtime latches
            // (`mark_env_key`, `mark_tier_key`) -- so they are masked out here
            // rather than expected from `compute_flags`.
            // A name this test uses may well have been stored in an env by an
            // earlier test in the same process.
            let derived = |f: u32| f & !RUNTIME_LATCHES;
            assert_eq!(
                derived(sym.flags()),
                compute_flags(name),
                "memoized flags disagree for {name:?}"
            );
            // A second ask must serve the memo, not recompute a different word.
            assert_eq!(
                derived(sym.flags()),
                compute_flags(name),
                "flags for {name:?} drifted"
            );
        }
    }

    /// The bits of the word that record what the process did, not the string.
    const RUNTIME_LATCHES: u32 = flags::EVER_ENV_KEY
        | flags::EVER_TIER_KEY
        | flags::FOREIGN_BINDING
        | flags::EVER_DECL_CLEARED_META;

    #[test]
    fn a_metadata_key_marks_the_name_it_describes_and_no_other() {
        for prefix in DECL_CLEARED_META_PREFIXES {
            let name = format!("$decl_cleared_meta_{}", prefix.len());
            let sym = Symbol::intern(&name);
            mark_env_key(sym);
            assert!(!maybe_decl_cleared_meta(sym), "{name}: only an env key");
            mark_env_key(Symbol::intern(&format!("{prefix}{name}")));
            assert!(maybe_decl_cleared_meta(sym), "{prefix}{name}");
        }
        let typed = Symbol::intern("$decl_cleared_meta_typed");
        mark_env_key(Symbol::intern("__mutsu_type::$decl_cleared_meta_typed"));
        assert!(!maybe_decl_cleared_meta(typed));
    }

    /// The latch must survive a `flags()` call, including the cold path that
    /// recomputes and plain-`store`s the word -- the one write that could
    /// clobber it. `mark_env_key` forecloses that by asking for `flags()`
    /// first, and this pins the result.
    #[test]
    fn the_env_key_latch_survives_a_later_flags_computation() {
        let sym = Symbol::intern("$env_key_latch_survives_flags");
        assert!(!maybe_env_key(sym));
        mark_env_key(sym);
        assert!(maybe_env_key(sym));
        // Every string-derived bit still answers what a fresh scan would.
        assert_eq!(
            sym.flags() & !RUNTIME_LATCHES,
            compute_flags("$env_key_latch_survives_flags")
        );
        assert!(maybe_env_key(sym), "asking for flags must not clear it");
    }

    #[test]
    fn lexically_scoped_flag_matches_the_string_rule() {
        // The flag memoizes `lexically_scoped_name`; both must agree on every
        // kind of name the static link is asked about (#18274).
        let cases = [
            ("plain_lex_probe", true),
            ("@plain_arr_probe", true),
            ("!attr_probe", true),
            ("TypeNameProbe", true),
            ("Kebab-Type-Probe", true),
            ("__mutsu_type::typed_lex_probe", true),
            ("__mutsu_type::*dyn_probe", false),
            ("__mutsu_sigilless_alias::bound_lex_probe", true),
            ("__mutsu_sigilless_alias::@bound_arr_probe", true),
            ("__mutsu_sigilless_alias::!attr_probe", false),
            ("*dyn_probe", false),
            ("_", false),
            ("Qualified::Probe", false),
            ("?LINE", false),
        ];
        for (name, expected) in cases {
            assert_eq!(
                crate::env_key_names::lexically_scoped_name(name),
                expected,
                "{name}"
            );
            assert_eq!(
                Symbol::intern(name).is_lexically_scoped(),
                expected,
                "{name}"
            );
        }
    }

    #[test]
    fn shadow_meta_subject_round_trips_and_is_stable() {
        // The capture filter decides a `__mutsu_type::<name>` key by running
        // its predicate on `<name>`, so the unwrapping has to be exact -- and
        // the memo must answer the same thing on the second ask as the first.
        for name in [
            "subject_probe",
            "@subject_probe_arr",
            "%subject_probe_hash",
            "*subject_probe_dyn",
            "self",
        ] {
            let subject = Symbol::intern(name);
            let meta = Symbol::intern(&format!("{TYPE_META_PREFIX}{name}"));
            assert_eq!(meta.flags() & flags::SHADOW_META, flags::SHADOW_META);
            assert_eq!(meta.shadow_meta_subject(), Some(subject));
            assert_eq!(meta.shadow_meta_subject(), Some(subject));
            // A name that is not a metadata key has no subject, and asking does
            // not invent one.
            assert_eq!(subject.shadow_meta_subject(), None);
        }
    }

    #[test]
    fn shadow_meta_subject_is_visible_across_threads() {
        // The memo is process-global (an `AtomicU32` table indexed by symbol
        // id), so a subject resolved on one thread is already answered on
        // another -- closures are captured on every thread.
        let meta = Symbol::intern("__mutsu_type::cross_thread_subject_probe");
        let expected = Symbol::intern("cross_thread_subject_probe");
        assert_eq!(meta.shadow_meta_subject(), Some(expected));
        let handle = std::thread::spawn(move || meta.shadow_meta_subject());
        assert_eq!(handle.join().unwrap(), Some(expected));
    }

    #[test]
    fn flags_are_visible_across_threads() {
        // The memo is process-global precisely so a name interned on one thread
        // is already answered on another -- the old thread-local table made every
        // thread recompute, and a per-thread `RefCell` was what made the read
        // cost 33 Ir (#7856).
        let name = "flags_cross_thread_probe";
        let sym = Symbol::intern(name);
        let expected = sym.flags();
        assert_eq!(expected, compute_flags(name));
        let observed = std::thread::spawn(move || (sym.flags(), Symbol::intern(name).flags()))
            .join()
            .unwrap();
        assert_eq!(observed, (expected, expected));
    }

    #[test]
    fn flag_slots_are_primed_at_intern_time() {
        // `intern_global` writes the memo as it assigns the id, so the very
        // first `flags()` for a brand-new name is already a pure read.
        let sym = Symbol::intern("flags_primed_at_intern_probe");
        let slot = flag_slot(sym.raw() as usize).expect("no flag chunk for a freshly interned id");
        assert_ne!(slot.load(Ordering::Relaxed) & flags::COMPUTED, 0);
    }

    #[test]
    fn ids_beyond_the_table_fall_back_instead_of_panicking() {
        // The chunk array is finite; an id past its reach must degrade to an
        // unmemoized recompute, not an out-of-bounds index.
        let beyond = FLAG_CHUNKS * FLAG_CHUNK_LEN;
        assert!(flag_slot(beyond).is_none());
        store_flags(beyond, flags::COMPUTED);
        assert!(flag_slot(beyond).is_none());
    }

    #[test]
    fn method_entry_well_known_symbols_match_their_strings() {
        // The compiled method-call paths write these env keys symbol-keyed
        // (`insert_sym`) instead of allocating a `String` per call. A typo in
        // one of the literals would not fail to compile -- it would silently
        // write a DIFFERENT env key, so `self` / `?CLASS` / `%_` would read as
        // undefined inside every method body. Pin each against the string
        // spelling the interpreter's other (string-keyed) readers use.
        for (sym, text) in wk::method_entry_keys() {
            assert_eq!(sym, Symbol::intern(text), "well-known symbol {text:?}");
            assert!(
                sym.with_str(|s| s == text),
                "well-known symbol {text:?} resolves to a different string"
            );
        }
    }
}
