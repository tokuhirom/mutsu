//! The runtime services the parser calls when there is a runtime (ADR-21905
//! D6): validating a regex literal with the regex engine, profiling the
//! parse, noting what the source mentions, and queueing a recoverable parse
//! error as a sorry of the unit. With none installed (a tool that only
//! parses) each is a no-op: the regex is not validated and the first error
//! ends the parse.

use crate::ast::compile_error::CompileError;
use crate::ast::parse_failure::ParseFailure;

/// The runtime's answers.
pub(crate) struct ParseHooks {
    /// Validate a regex literal's pattern as the regex engine parses it.
    pub(crate) validate_regex: fn(&str) -> Result<(), ParseFailure>,
    /// Note the source text a parse reads (the deferral builtins it mentions).
    pub(crate) note_source: fn(&str),
    /// Enter the profiler's parse region; the guard leaves it when dropped.
    pub(crate) enter_parse_region: fn() -> Box<dyn std::any::Any>,
    /// Queue `error`, found at byte `at` of `source`, as a sorry of the unit
    /// being compiled; `false` when it cannot be (the parse then fails).
    pub(crate) queue_parse_sorry: fn(&CompileError, &str, usize) -> bool,
}

static HOOKS: std::sync::OnceLock<&'static ParseHooks> = std::sync::OnceLock::new();

/// Install the runtime's answers. The first install wins.
// Cost: O(1).
pub(crate) fn install(hooks: &'static ParseHooks) {
    let _ = HOOKS.set(hooks);
}

/// [`ParseHooks::validate_regex`]; `Ok` with no runtime.
// Cost: the regex engine's parse of `pattern`.
pub(crate) fn validate_regex(pattern: &str) -> Result<(), ParseFailure> {
    match HOOKS.get() {
        Some(h) => (h.validate_regex)(pattern),
        None => Ok(()),
    }
}

/// [`ParseHooks::note_source`].
// Cost: the runtime's scan of `source`.
pub(crate) fn note_source(source: &str) {
    if let Some(h) = HOOKS.get() {
        (h.note_source)(source);
    }
}

/// [`ParseHooks::enter_parse_region`].
// Cost: O(1).
pub(crate) fn enter_parse_region() -> Option<Box<dyn std::any::Any>> {
    HOOKS.get().map(|h| (h.enter_parse_region)())
}

/// [`ParseHooks::queue_parse_sorry`]; `false` with no runtime.
// Cost: the runtime's queueing.
pub(crate) fn queue_parse_sorry(error: &CompileError, source: &str, at: usize) -> bool {
    HOOKS.get().is_some_and(|h| (h.queue_parse_sorry)(error, source, at))
}
