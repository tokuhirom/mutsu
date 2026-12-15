//! The scope in which a literal's live-object hash is bounded (#17530).
//!
//! `impl Hash for Value` (`value/identity_hash.rs`) hashes a live object
//! (`Instance`, `Sub`, ...) by streaming its `Debug` rendering, and a `Sub`
//! renders its whole body. Several callers compare those hashes *as* equality
//! (a candidate's `ParamDef`s, a phaser body, a `where` clause), so the full
//! rendering stays the default. The origin fingerprints (term origins,
//! expression origins, regex-call origins) only pair a term with the range it
//! was read from, so a collision there costs at most a term's range. They run
//! their hashing inside [`with_bounded_debug_fallback`], and the `Value` hash
//! then renders at most [`DEBUG_FALLBACK_BUDGET`] bytes.

use std::cell::Cell;

/// How many bytes of a live object's `Debug` rendering a bounded hash takes.
pub(crate) const DEBUG_FALLBACK_BUDGET: usize = 512;

thread_local! {
    static BOUNDED: Cell<bool> = const { Cell::new(false) };
}

/// The byte budget of a live object's `Debug` hash right now: the whole
/// rendering, or [`DEBUG_FALLBACK_BUDGET`] inside
/// [`with_bounded_debug_fallback`].
// Cost: O(1).
pub(crate) fn debug_fallback_budget() -> usize {
    if BOUNDED.with(Cell::get) {
        DEBUG_FALLBACK_BUDGET
    } else {
        usize::MAX
    }
}

/// Run `f` with a live object's `Debug` hash bounded. Only for a hash whose
/// collisions are harmless: it must never decide that two declarations are
/// the same one.
// Cost: O(1) plus `f`.
pub(crate) fn with_bounded_debug_fallback<R>(f: impl FnOnce() -> R) -> R {
    struct Restore(bool);
    impl Drop for Restore {
        fn drop(&mut self) {
            BOUNDED.with(|b| b.set(self.0));
        }
    }
    let _restore = Restore(BOUNDED.with(|b| b.replace(true)));
    f()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The bound applies only inside the scope, and is restored on the way out.
    #[test]
    fn bounded_fallback_is_scoped() {
        assert_eq!(debug_fallback_budget(), usize::MAX);
        with_bounded_debug_fallback(|| {
            assert_eq!(debug_fallback_budget(), DEBUG_FALLBACK_BUDGET);
            with_bounded_debug_fallback(|| {
                assert_eq!(debug_fallback_budget(), DEBUG_FALLBACK_BUDGET)
            });
            assert_eq!(debug_fallback_budget(), DEBUG_FALLBACK_BUDGET);
        });
        assert_eq!(debug_fallback_budget(), usize::MAX);
    }
}
