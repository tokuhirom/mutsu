//! The core `Awaiter` role and the two awaiters rakudo binds `$*AWAITER` to,
//! as real Raku source.
//!
//! Rakudo's `await` is `$*AWAITER.await($awaitable)` (one awaitable) or
//! `$*AWAITER.await-all(@awaitables)` (src/core.d/await.rakumod). The process
//! binding is the type object `Awaiter::Blocking`; a pool worker binds an
//! instance of `ThreadPoolScheduler::ThreadPoolAwaiter` for the tasks it runs
//! (src/core.c/Awaiter.rakumod, ThreadPoolScheduler.rakumod). A program can
//! bind its own, and `await` then asks that object
//! ([`crate::runtime::Interpreter::user_awaiter`]).
//!
//! The two built-in awaiters wait the native way: their methods bind the
//! built-in awaiter and call `await`, which then takes its own path.

use super::source_code_text::CodeText;
use super::*;

/// Measured on rakudo 2026.12: `Awaiter.^methods` is `await await-all`, both
/// required of a composing class; `Awaiter::Blocking ~~ Awaiter`; a `start`
/// block's `$*AWAITER` is a defined `ThreadPoolScheduler::ThreadPoolAwaiter`.
const AWAITER_PRELUDE: &str = r#"
role GLOBAL::Awaiter {
    method await(Awaitable:D $a) {...}
    method await-all(Iterable:D $i) {...}
}
class GLOBAL::Awaiter::Blocking does Awaiter {
    method await(Awaitable:D $a) {
        my $*AWAITER := Awaiter::Blocking;
        await $a
    }
    method await-all(Iterable:D \i) {
        my $*AWAITER := Awaiter::Blocking;
        await i.List
    }
}
class GLOBAL::ThreadPoolScheduler::ThreadPoolAwaiter does Awaiter {
    method await(Awaitable:D $a) {
        my $*AWAITER := Awaiter::Blocking;
        await $a
    }
    method await-all(Iterable:D \i) {
        my $*AWAITER := Awaiter::Blocking;
        await i.List
    }
}
"#;

/// Prepend [`AWAITER_PRELUDE`] to a unit that names `$*AWAITER` or the
/// `Awaiter` role, unless it declares its own role. Injected for modules too:
/// the unit that binds an awaiter is usually a module the program only loads.
// Cost: O(n), n = source bytes (two substring searches when absent).
pub(super) fn inject_awaiter_prelude(source: &CodeText<'_>, stmts: &mut Vec<Stmt>) {
    if !(source.contains("AWAITER") || source.contains("Awaiter")) || source.contains("role Awaiter") {
        return;
    }
    use std::sync::OnceLock;
    static AWAITER_STMTS: OnceLock<Vec<Stmt>> = OnceLock::new();
    let prelude = AWAITER_STMTS.get_or_init(|| {
        crate::runtime::prelude_source::parse_prelude_source(AWAITER_PRELUDE)
            .map(|(s, _)| s)
            .unwrap_or_default()
    });
    if prelude.is_empty() {
        return;
    }
    let mut combined = prelude.clone();
    combined.append(stmts);
    *stmts = combined;
}
