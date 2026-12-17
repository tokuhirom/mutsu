//! ADR-18012 S2 (amendment 2): the one trait a warm load may defer, the
//! shipped NativeCall's `multi trait_mod:<is>(Routine $r, :$native!)`.
//!
//! Deferring a trait to its declaration's first use is sound only when the
//! trait's effects stay on the declaration `D`. That is not checked at run
//! time: it was reviewed for one candidate, in one file, and the file is
//! pinned by its content hash. An edit to `NativeCall.rakumod` changes the
//! hash, so [`is_pinned_nativecall_source`] answers false and nothing is
//! deferred until the review is redone and [`PINNED_NATIVECALL_HASH`] updated
//! (the `the_pin_matches_the_shipped_nativecall` test fails until then).
//!
//! The reviewed confinement argument for the pinned candidate (the trait in
//! `sub EXPORT`, `modules/Rakudo-Core/lib/NativeCall.rakumod`):
//! - `check_routine_sanity($r)` only reads `$r`'s signature; it throws or
//!   returns, and its nested `my sub validnctype` is frame-local;
//! - `$r does NativeCall::Native[$r, $lib]` composes onto `D`; the pun class
//!   it registers is keyed by `D`'s identity, and the role body's
//!   `INIT my Lock $setup-lock` is an object only `D`'s mixin reaches;
//! - `$r.setup-nativecall` writes `D`'s `$!name`, binds `D`'s `$!do` to a
//!   closure over `self` (= `D`) and names that closure's code; it reads the
//!   module constant `$use-dispatcher` and the dynamic `$*W` (unset here);
//! - every environment-dependent write (`$mangler-for-lib`, the library
//!   lookup) is in `!setup`, which runs at the first *call* in any case.
//!
//! So nothing outside `D` can tell whether the trait ran at load or at the
//! first use of `D`.

use std::collections::HashMap;
use std::sync::{Mutex, OnceLock};

use crate::symbol::Symbol;
use crate::value::{Value, ValueView};

/// FNV-1a (64-bit) of the reviewed `modules/Rakudo-Core/lib/NativeCall.rakumod`.
/// Update it only together with a review of the candidate described in the
/// module doc.
pub(crate) const PINNED_NATIVECALL_HASH: u64 = 0x6079_2954_e9f4_7add;

/// FNV-1a (64-bit): stable across builds and platforms, unlike the std hasher.
// Cost: O(n), n = bytes.
pub(crate) fn fnv1a64(bytes: &[u8]) -> u64 {
    let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
    for &byte in bytes {
        hash ^= u64::from(byte);
        hash = hash.wrapping_mul(0x0100_0000_01b3);
    }
    hash
}

/// Whether the source file `path` is the pinned NativeCall. The answer is
/// cached per path for the process: a load reads the file once.
// Cost: O(n) for the first query of a path (n = file size), O(1) after.
pub(crate) fn is_pinned_nativecall_source(path: Symbol) -> bool {
    static SEEN: OnceLock<Mutex<HashMap<Symbol, bool>>> = OnceLock::new();
    let seen = SEEN.get_or_init(|| Mutex::new(HashMap::new()));
    let mut seen = seen
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    *seen.entry(path).or_insert_with(|| {
        std::fs::read(path.as_str()).is_ok_and(|bytes| fnv1a64(&bytes) == PINNED_NATIVECALL_HASH)
    })
}

/// The source file a code value was compiled from.
// Cost: O(1).
pub(crate) fn code_source_file(value: &Value) -> Option<Symbol> {
    let inner = match value.view() {
        ValueView::Mixin(inner, _) => inner.as_ref().clone(),
        _ => value.clone(),
    };
    let ValueView::Sub(data) = inner.view() else {
        return None;
    };
    if let Some(routine) = &data.compiled_routine
        && let Some(file) = &routine.source_file
    {
        return Some(Symbol::intern(file));
    }
    data.compiled_code.as_ref().and_then(|code| code.source_file)
}

/// Whether every candidate of the trait dispatcher `dispatcher` was compiled
/// from the pinned NativeCall.
// Cost: O(c), c = the dispatcher's candidates (plus a file read per new path).
pub(crate) fn dispatcher_is_pinned_nativecall(dispatcher: &Value) -> bool {
    let ValueView::Sub(data) = dispatcher.view() else {
        return false;
    };
    let Some(candidates) = crate::runtime::Interpreter::captured_dispatch_candidates(&data) else {
        return false;
    };
    !candidates.is_empty()
        && candidates
            .iter()
            .all(|c| code_source_file(c).is_some_and(is_pinned_nativecall_source))
}

#[cfg(test)]
mod tests {
    use super::{PINNED_NATIVECALL_HASH, fnv1a64};

    /// The pin is a review, not a computation: when this fails, re-read the
    /// candidate against the module doc's argument before updating it.
    #[test]
    fn the_pin_matches_the_shipped_nativecall() {
        let shipped = include_bytes!("../../../modules/Rakudo-Core/lib/NativeCall.rakumod");
        assert_eq!(
            fnv1a64(shipped),
            PINNED_NATIVECALL_HASH,
            "NativeCall.rakumod changed: review its `is native` trait (ADR-18012 \
             amendment 2) and update PINNED_NATIVECALL_HASH"
        );
    }

    #[test]
    fn an_edited_copy_does_not_match() {
        let mut edited =
            include_bytes!("../../../modules/Rakudo-Core/lib/NativeCall.rakumod").to_vec();
        edited.push(b'\n');
        assert_ne!(fnv1a64(&edited), PINNED_NATIVECALL_HASH);
    }
}
