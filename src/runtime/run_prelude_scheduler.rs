//! The core `Scheduler` role, as real Raku source.
//!
//! Rakudo's schedulers are built on `my role Scheduler`
//! (src/core.c/Scheduler.rakumod): a class that `does Scheduler` writes `cue`
//! and `loads` itself and inherits `uncaught_handler` and `handle_uncaught`.
//! The stubs below are required methods, exactly as in rakudo: a composing
//! class that omits one fails to compile with "Method 'loads' must be
//! implemented by S because it is required by roles: Scheduler". The built-in
//! schedulers keep their native implementation.

use super::source_code_text::CodeText;
use super::*;

const SCHEDULER_ROLE_PRELUDE: &str = r#"
role GLOBAL::Scheduler {
    has &.uncaught_handler is rw;
    method handle_uncaught($exception) {
        my $ch = &!uncaught_handler;
        $ch ?? $ch($exception) !! $exception.throw
    }
    method cue {...}
    method loads() {...}
}
"#;

/// Prepend [`SCHEDULER_ROLE_PRELUDE`] to a unit that composes or puns `Scheduler`,
/// unless it declares its own `role Scheduler`. Injected for modules too: the
/// unit that composes the role is usually a module the program only loads.
// Cost: O(n), n = source bytes (one substring search when absent).
pub(super) fn inject_scheduler_prelude(source: &CodeText<'_>, stmts: &mut Vec<Stmt>) {
    // `Scheduler.new` puns the role, which the required methods refuse.
    if !(source.contains("does Scheduler") || source.contains("is Scheduler") || source.names("Scheduler.new"))
        || source.contains("role Scheduler")
    {
        return;
    }
    use std::sync::OnceLock;
    static SCHEDULER_STMTS: OnceLock<Vec<Stmt>> = OnceLock::new();
    let prelude = SCHEDULER_STMTS.get_or_init(|| {
        crate::runtime::prelude_source::parse_prelude_source(SCHEDULER_ROLE_PRELUDE)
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
