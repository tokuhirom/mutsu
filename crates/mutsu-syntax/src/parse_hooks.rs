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
pub struct ParseHooks {
    /// Validate a regex literal's pattern as the regex engine parses it.
    pub validate_regex: fn(&str) -> Result<(), ParseFailure>,
    /// Validate the body of a `token` / `rule` / `regex` declaration; the flag
    /// says whether it is a `:sym<...>` candidate, which may use `<sym>`.
    pub validate_regex_declaration: fn(&str, bool) -> Result<(), ParseFailure>,
    /// Note the source text a parse reads (the deferral builtins it mentions).
    pub note_source: fn(&str),
    /// Enter the profiler's parse region; the guard leaves it when dropped.
    pub enter_parse_region: fn() -> Box<dyn std::any::Any>,
    /// Queue `error`, found at byte `at` of `source`, as a sorry of the unit
    /// being compiled; `false` when it cannot be (the parse then fails).
    pub queue_parse_sorry: fn(&CompileError, &str, usize) -> bool,
    /// The `Signature` object of a signature literal (`:(Int $x)`) whose
    /// parameters carry no code, built once at parse time.
    pub make_signature: fn(&[ParamDef], Option<String>) -> HostValue,
    /// A `Signature` object that only renders as `text` (the permissive
    /// fallback of a signature literal the parameter parser rejects).
    pub make_text_signature: fn(&str) -> HostValue,
    /// The `Label` object of a loop label declared at `site`.
    pub make_label: fn(&LabelSite<'_>) -> HostValue,
    /// The exception object of `error`, to be thrown when its expression runs.
    pub compile_error_value: fn(&CompileError) -> HostValue,
    /// The interpreter's version stamp, which keys the parser's on-disk
    /// module scan cache as it keys the precompilation cache.
    pub cache_version: fn() -> String,
    /// The parameters of a signature literal as a signature bind
    /// (`:($a, :$b) := ...`) declares them.
    pub signature_params: fn(SignatureSource<'_>) -> Option<Vec<SignatureParam>>,
    /// What an unsupplied optional parameter binds (its type object, or an
    /// empty `@`/`%` container).
    pub missing_param_value: fn(&ParamDef) -> HostValue,
}

/// A signature literal: its parameters, or the `Signature` object the
/// runtime built for it.
pub enum SignatureSource<'a> {
    Params(&'a [ParamDef], Option<&'a String>),
    Host(&'a HostValue),
}

/// One parameter of a signature, as a signature bind reads it.
#[derive(Debug)]
pub struct SignatureParam {
    /// `.name` of the parameter (`$a`), empty when it binds no variable.
    pub sigiled_name: String,
    pub is_named: bool,
    /// The names a named argument may be passed by.
    pub named_keys: Vec<String>,
}

/// Where a loop label is declared: what its `Label` object reports.
pub struct LabelSite<'a> {
    pub name: &'a str,
    pub file: &'a str,
    pub line: i64,
    pub prematch: &'a str,
    pub postmatch: &'a str,
}

static HOOKS: std::sync::OnceLock<&'static ParseHooks> = std::sync::OnceLock::new();

/// Install the runtime's answers. The first install wins.
// Cost: O(1).
pub fn install(hooks: &'static ParseHooks) {
    let _ = HOOKS.set(hooks);
}

/// Whether a runtime is there to answer.
// Cost: O(1).
pub fn installed() -> bool {
    HOOKS.get().is_some()
}

/// [`ParseHooks::validate_regex`]; `Ok` with no runtime.
// Cost: the regex engine's parse of `pattern`.
pub fn validate_regex(pattern: &str) -> Result<(), ParseFailure> {
    crate::regex_tree::boundary::refuse_unrecognized(pattern)?;
    match HOOKS.get() {
        Some(h) => (h.validate_regex)(pattern),
        None => Ok(()),
    }
}

/// [`ParseHooks::validate_regex_declaration`]; `Ok` with no runtime.
// Cost: the regex engine's parse of `pattern`.
pub fn validate_regex_declaration(pattern: &str, has_sym: bool) -> Result<(), ParseFailure> {
    crate::regex_tree::boundary::refuse_unrecognized(pattern)?;
    match HOOKS.get() {
        Some(h) => (h.validate_regex_declaration)(pattern, has_sym),
        None => Ok(()),
    }
}

/// [`ParseHooks::note_source`].
// Cost: the runtime's scan of `source`.
pub fn note_source(source: &str) {
    if let Some(h) = HOOKS.get() {
        (h.note_source)(source);
    }
}

/// [`ParseHooks::enter_parse_region`].
// Cost: O(1).
pub fn enter_parse_region() -> Option<Box<dyn std::any::Any>> {
    HOOKS.get().map(|h| (h.enter_parse_region)())
}

/// [`ParseHooks::queue_parse_sorry`]; `false` with no runtime.
// Cost: the runtime's queueing.
pub fn queue_parse_sorry(error: &CompileError, source: &str, at: usize) -> bool {
    HOOKS
        .get()
        .is_some_and(|h| (h.queue_parse_sorry)(error, source, at))
}

/// [`ParseHooks::make_signature`]; `None` with no runtime.
// Cost: the runtime's signature build, O(p) in the parameters.
pub fn make_signature(params: &[ParamDef], return_type: Option<String>) -> Option<HostValue> {
    HOOKS.get().map(|h| (h.make_signature)(params, return_type))
}

/// [`ParseHooks::make_text_signature`]; `None` with no runtime.
// Cost: O(|text|).
pub fn make_text_signature(text: &str) -> Option<HostValue> {
    HOOKS.get().map(|h| (h.make_text_signature)(text))
}

/// [`ParseHooks::make_label`]; `None` with no runtime.
// Cost: O(1) plus the label's strings.
pub fn make_label(site: &LabelSite<'_>) -> Option<HostValue> {
    HOOKS.get().map(|h| (h.make_label)(site))
}

/// [`ParseHooks::compile_error_value`]; `None` with no runtime.
// Cost: the runtime's exception build.
pub fn compile_error_value(error: &CompileError) -> Option<HostValue> {
    HOOKS.get().map(|h| (h.compile_error_value)(error))
}

/// [`ParseHooks::cache_version`]; `None` with no runtime (nothing is cached).
// Cost: O(|version|) (the runtime computes it once per process).
pub fn cache_version() -> Option<String> {
    HOOKS.get().map(|h| (h.cache_version)())
}

/// [`ParseHooks::signature_params`]; `None` with no runtime.
// Cost: O(p), p = the parameters.
pub fn signature_params(source: SignatureSource<'_>) -> Option<Vec<SignatureParam>> {
    (HOOKS.get()?.signature_params)(source)
}

/// [`ParseHooks::missing_param_value`]; `None` with no runtime.
// Cost: O(1) besides the runtime's work.
pub fn missing_param_value(param: &ParamDef) -> Option<HostValue> {
    HOOKS.get().map(|h| (h.missing_param_value)(param))
}

/// The message of `X::Method::NotFound` for the private method `method` that a
/// class named `typename` does not have, given its private methods and its
/// public ones, each with the class that declares it.
pub type PrivateMissMessage = fn(&str, &str, &[String], &[(String, String)]) -> String;

static PRIVATE_MISS_MESSAGE: std::sync::OnceLock<PrivateMissMessage> = std::sync::OnceLock::new();

/// Install the runtime's wording, which knows the built-in methods. The first
/// install wins.
// Cost: O(1).
pub fn install_private_miss_message(message: PrivateMissMessage) {
    let _ = PRIVATE_MISS_MESSAGE.set(message);
}

/// [`PrivateMissMessage`]; `None` with no runtime.
// Cost: the runtime's search for similar names.
pub fn private_miss_message(
    method: &str,
    typename: &str,
    private: &[String],
    public: &[(String, String)],
) -> Option<String> {
    PRIVATE_MISS_MESSAGE
        .get()
        .map(|message| message(method, typename, private, public))
}
