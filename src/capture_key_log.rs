//! The capture-shaped keys (`0`, `1`, ... and `<name>`) that have ever been an
//! env key in this process, split by shape.
//!
//! Before a match publishes its captures, `reset_capture_env_vars` shadows any
//! stale capture variable an env can still show, its own or a caller's. It
//! asked every capture-shaped symbol ever *interned* whether the env holds it
//! (the symbol table's capture-shape registry), on every match: a
//! name merely spelled in the source (`$<name>` in a pattern, a `$0` in a
//! closure) cost a probe per match from then on, and a program that never
//! published a capture paid two registry locks per match to find nothing
//! (#19865). The keys that can answer yes are exactly the ones logged here.
//!
//! The log is appended by [`crate::symbol::mark_env_key`], the closed set of
//! sites that can put a key into an env tier, before it sets the key's
//! env-key latch, so a key that is in any env has been logged. Like that latch
//! the log is monotonic and never shrinks.

use crate::symbol::Symbol;
use std::sync::RwLock;
use std::sync::atomic::{AtomicUsize, Ordering};

/// `(numeric, angle)` capture keys, in the order they first became env keys.
static LOG: RwLock<(Vec<Symbol>, Vec<Symbol>)> = RwLock::new((Vec::new(), Vec::new()));
/// The number of keys logged, readable without the lock: zero is the answer
/// of a program that has never published a capture.
static LEN: AtomicUsize = AtomicUsize::new(0);

/// Log `sym`, a capture-shaped key (`numeric` or `<name>`-shaped) that is
/// becoming an env key, unless it already is.
// Cost: O(c) under the write lock, c = keys of its shape logged so far; the
// caller asks once per key (before its env-key latch is set).
pub(crate) fn note(sym: Symbol, numeric: bool) {
    let mut log = LOG.write().unwrap_or_else(|e| e.into_inner());
    let list = if numeric { &mut log.0 } else { &mut log.1 };
    if list.contains(&sym) {
        return;
    }
    list.push(sym);
    let len = log.0.len() + log.1.len();
    LEN.store(len, Ordering::Release);
}

/// Call `numeric` with every logged numeric capture key, then `angle` with
/// every logged `<name>` one. Neither may put a key into an env (that would
/// log under the lock held here).
// Cost: O(c), c = capture keys ever logged; O(1) when none has been.
pub(crate) fn for_each(mut numeric: impl FnMut(Symbol), mut angle: impl FnMut(Symbol)) {
    if LEN.load(Ordering::Acquire) == 0 {
        return;
    }
    let log = LOG.read().unwrap_or_else(|e| e.into_inner());
    log.0.iter().for_each(|&s| numeric(s));
    log.1.iter().for_each(|&s| angle(s));
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_marked_capture_key_is_logged_once_by_shape() {
        let num = Symbol::intern("98765");
        let named = Symbol::intern("<capture_key_log_test>");
        crate::symbol::mark_env_key(num);
        crate::symbol::mark_env_key(num);
        crate::symbol::mark_env_key(named);
        let (mut n, mut a) = (0, 0);
        for_each(
            |s| n += usize::from(s == num),
            |s| a += usize::from(s == named),
        );
        assert_eq!((n, a), (1, 1));

        let plain = Symbol::intern("$capture_key_log_plain");
        crate::symbol::mark_env_key(plain);
        let mut logged = false;
        for_each(|s| logged |= s == plain, |s| logged |= s == plain);
        assert!(!logged, "only capture-shaped keys are logged");
    }
}
