//! Display names of package-scoped enum types.
//!
//! An enum declared inside a package (`module A { our enum pn <x y> }`) is a
//! type distinct from a same-named enum in another package, so its registry
//! identity is the package-qualified name `A::pn` -- the same key a nested
//! class gets (#9654). Rakudo nevertheless reports such an enum under the
//! name it was *declared* with: `A::pn.^name` is `pn`, `A::pn::x.raku` is
//! `pn::x` and the type object gists as `(pn)`. (A nested class keeps its
//! qualified name: `module A { class K { } }; A::K.^name` is `A::K`.)
//!
//! This table maps each such qualified identity to its declared name so the
//! display layer ([`super::user_facing_type_name`], which has no interpreter
//! context) can render it. It is process-global for the same reason the
//! NativeCall display table in `display.rs` is. Identity comparisons must keep
//! reading the qualified key; only a *human-facing* rendering goes through here.

use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{OnceLock, RwLock};

/// Set once the first entry is recorded, so a program that declares no
/// package-scoped enum pays one relaxed load per rendered type name.
static ANY_ENTRY: AtomicBool = AtomicBool::new(false);

/// The declared names themselves, so a lookup by a source spelling can ask
/// "is any package-scoped enum declared under this name?" without interning
/// anything (see `Interpreter::resolve_enum_type_key`).
fn declared_names() -> &'static RwLock<std::collections::HashSet<String>> {
    static NAMES: OnceLock<RwLock<std::collections::HashSet<String>>> = OnceLock::new();
    NAMES.get_or_init(|| RwLock::new(std::collections::HashSet::new()))
}

/// Each declared name's qualified key, or `None` once two packages declared
/// an enum under the same name.
fn keys_by_declared_name() -> &'static RwLock<HashMap<String, Option<String>>> {
    static KEYS: OnceLock<RwLock<HashMap<String, Option<String>>>> = OnceLock::new();
    KEYS.get_or_init(|| RwLock::new(HashMap::new()))
}

/// The qualified key of the one package-scoped enum declared as `name`, for
/// a type argument read back out of a parameterized name (`Hash[Str,E].keyof`):
/// [`type_arg_display_name`] wrote the declared name there, and the type
/// object must be the enum itself, not a stub named after it. `None` when no
/// such enum exists or the name is ambiguous.
// Cost: O(1) -- a relaxed flag load, then one hash probe once any entry exists.
pub fn unique_enum_key_for_declared_name(name: &str) -> Option<String> {
    if !ANY_ENTRY.load(Ordering::Acquire) {
        return None;
    }
    keys_by_declared_name()
        .read()
        .ok()?
        .get(name)
        .cloned()
        .flatten()
}

/// What the registry key of the role an enum composes as (`class C does Day`)
/// has behind the enum's own key. It has the form of a declaration-site id,
/// and no declaration has the id 0.
pub const ENUM_ROLE_SITE: &str = "\u{0}0";

fn table() -> &'static RwLock<HashMap<String, String>> {
    static TABLE: OnceLock<RwLock<HashMap<String, String>>> = OnceLock::new();
    TABLE.get_or_init(|| RwLock::new(HashMap::new()))
}

/// Record that the enum registered under `key` was declared as `declared`.
// Cost: O(1) amortized hash insert (plus the key/name copies).
pub fn note_enum_display_name(key: &str, declared: &str) {
    if key == declared {
        return;
    }
    if let Ok(mut map) = table().write() {
        map.insert(key.to_string(), declared.to_string());
        if let Ok(mut names) = declared_names().write() {
            names.insert(declared.to_string());
        }
        if let Ok(mut keys) = keys_by_declared_name().write() {
            match keys.get(declared) {
                // A site-specific key stands beside another type of the name.
                _ if key.contains('\u{0}') => {
                    keys.insert(declared.to_string(), None);
                }
                Some(Some(prev)) if prev != key => {
                    keys.insert(declared.to_string(), None);
                }
                Some(_) => {}
                None => {
                    keys.insert(declared.to_string(), Some(key.to_string()));
                }
            }
        }
        ANY_ENTRY.store(true, Ordering::Release);
    }
}

/// Whether some package-scoped enum was declared under the short name `name`.
// Cost: O(1) -- a relaxed flag load, then one hash probe once any entry exists.
pub fn is_package_enum_declared_name(name: &str) -> bool {
    ANY_ENTRY.load(Ordering::Acquire)
        && declared_names()
            .read()
            .is_ok_and(|names| names.contains(name))
}

/// The declared name of the package-scoped enum registered under `key`, or
/// `None` when `key` is not such an enum (every other type displays as its key).
// Cost: O(1) -- a relaxed flag load, then one hash probe once any entry exists.
pub fn enum_display_name(key: &str) -> Option<String> {
    if !ANY_ENTRY.load(Ordering::Acquire) {
        return None;
    }
    table().read().ok()?.get(key).cloned()
}

/// `key` as a type argument of a parameterized container name
/// (`Array[E]`, `Hash[E,Str]`) or as the expected type of a type-check
/// message: a package-scoped enum answers to its declared name there, as its
/// own `.^name` does (#9654), a lexical (`my`) type or subset to its source
/// spelling rather than its storage name with the declaration-site id
/// (ADR-0047, #20990, #21034), a type pinned to the outer scope (`CORE::C`,
/// #23111) to its own name, every other type to its key.
// Cost: O(n), n = length of `key` (O(1) past the enum probe for a key with no
// site suffix); borrows when nothing needs renaming.
pub fn type_arg_display_name(key: &str) -> std::borrow::Cow<'_, str> {
    if let Some(declared) = enum_display_name(key) {
        return std::borrow::Cow::Owned(declared);
    }
    if key.contains('\u{0}') || key.starts_with("__mutsu_anon_subset_") {
        return super::user_facing_type_name(key);
    }
    if let Some(own) = key.strip_prefix("CORE::")
        && !own.starts_with("v6")
    {
        return std::borrow::Cow::Borrowed(own);
    }
    if key.contains("[CORE::") {
        return std::borrow::Cow::Owned(key.replace("[CORE::", "["));
    }
    std::borrow::Cow::Borrowed(key)
}

/// The type's name in the `.WHICH` of one of its values: Rakudo writes the
/// enum's name, so the values of two same-named `my enum`s share it, and a
/// key of the declaration's own site (`E\u{0}<id>`) is not shown.
// Cost: O(n), n = length of the key.
pub fn enum_which_name(enum_type: super::Symbol) -> String {
    let key = enum_type.resolve();
    match key.split_once('\u{0}') {
        Some((name, _)) => name.to_string(),
        None => key,
    }
}
