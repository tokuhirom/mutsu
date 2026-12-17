//! The runtime services the parser calls when there is a runtime (ADR-21905
//! D6): validating a regex literal with the regex engine, profiling the
//! parse, noting what the source mentions, and queueing a recoverable parse
//! error as a sorry of the unit. With none installed (a tool that only
//! parses) each is a no-op: the regex is not validated and the first error
//! ends the parse.

use crate::ast::HostValue;
use crate::ast::ParamDef;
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
    /// The `Signature` object of a signature literal (`:(Int $x)`) whose
    /// parameters carry no code, built once at parse time.
    pub(crate) make_signature: fn(&[ParamDef], Option<String>) -> HostValue,
    /// A `Signature` object that only renders as `text` (the permissive
    /// fallback of a signature literal the parameter parser rejects).
    pub(crate) make_text_signature: fn(&str) -> HostValue,
    /// The `Label` object of a loop label declared at `site`.
    pub(crate) make_label: fn(&LabelSite<'_>) -> HostValue,
    /// The exception object of `error`, to be thrown when its expression runs.
    pub(crate) compile_error_value: fn(&CompileError) -> HostValue,
    /// The interpreter's version stamp, which keys the parser's on-disk
    /// module scan cache as it keys the precompilation cache.
    pub(crate) cache_version: fn() -> String,
    /// The parameters of a signature literal as a signature bind
    /// (`:($a, :$b) := ...`) declares them.
    pub(crate) signature_params: fn(SignatureSource<'_>) -> Option<Vec<SignatureParam>>,
    /// What an unsupplied optional parameter binds (its type object, or an
    /// empty `@`/`%` container).
    pub(crate) missing_param_value: fn(&ParamDef) -> HostValue,
}

/// A signature literal: its parameters, or the `Signature` object the
/// runtime built for it.
pub(crate) enum SignatureSource<'a> {
    Params(&'a [ParamDef], Option<&'a String>),
    Host(&'a HostValue),
}

/// One parameter of a signature, as a signature bind reads it.
#[derive(Debug)]
pub(crate) struct SignatureParam {
    /// `.name` of the parameter (`$a`), empty when it binds no variable.
    pub(crate) sigiled_name: String,
    pub(crate) is_named: bool,
    /// The names a named argument may be passed by.
    pub(crate) named_keys: Vec<String>,
}

/// Where a loop label is declared: what its `Label` object reports.
pub(crate) struct LabelSite<'a> {
    pub(crate) name: &'a str,
    pub(crate) file: &'a str,
    pub(crate) line: i64,
    pub(crate) prematch: &'a str,
    pub(crate) postmatch: &'a str,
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
    HOOKS
        .get()
        .is_some_and(|h| (h.queue_parse_sorry)(error, source, at))
}

/// [`ParseHooks::make_signature`]; `None` with no runtime.
// Cost: the runtime's signature build, O(p) in the parameters.
pub(crate) fn make_signature(
    params: &[ParamDef],
    return_type: Option<String>,
) -> Option<HostValue> {
    HOOKS.get().map(|h| (h.make_signature)(params, return_type))
}

/// [`ParseHooks::make_text_signature`]; `None` with no runtime.
// Cost: O(|text|).
pub(crate) fn make_text_signature(text: &str) -> Option<HostValue> {
    HOOKS.get().map(|h| (h.make_text_signature)(text))
}

/// [`ParseHooks::make_label`]; `None` with no runtime.
// Cost: O(1) plus the label's strings.
pub(crate) fn make_label(site: &LabelSite<'_>) -> Option<HostValue> {
    HOOKS.get().map(|h| (h.make_label)(site))
}

/// [`ParseHooks::compile_error_value`]; `None` with no runtime.
// Cost: the runtime's exception build.
pub(crate) fn compile_error_value(error: &CompileError) -> Option<HostValue> {
    HOOKS.get().map(|h| (h.compile_error_value)(error))
}

/// [`ParseHooks::cache_version`]; `None` with no runtime (nothing is cached).
// Cost: O(|version|) (the runtime computes it once per process).
pub(crate) fn cache_version() -> Option<String> {
    HOOKS.get().map(|h| (h.cache_version)())
}

/// [`ParseHooks::signature_params`]; `None` with no runtime.
// Cost: O(p), p = the parameters.
pub(crate) fn signature_params(source: SignatureSource<'_>) -> Option<Vec<SignatureParam>> {
    (HOOKS.get()?.signature_params)(source)
}

/// [`ParseHooks::missing_param_value`]; `None` with no runtime.
// Cost: O(1) besides the runtime's work.
pub(crate) fn missing_param_value(param: &ParamDef) -> Option<HostValue> {
    HOOKS.get().map(|h| (h.missing_param_value)(param))
}
