//! [`RegexParseHost`]: the runtime questions a `Match` parse asks, as a
//! trait, so the structural regex parser names no `Interpreter` (#20250).
//!
//! The parser holds an `Option<&dyn RegexParseHost>`: `Some` for a `Match`
//! parse (the runtime implements the trait), `None` for a parse-time
//! `Validate`, where there is no runtime to ask. Nothing registers a host, so
//! the unit tests, the LSP, `--dump-*` and wasm parse with `None` as before.
//! Each method answers what the like-named `Interpreter` method does.

use super::types::RegexAtom;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value};
use std::borrow::Cow;

/// A token pattern found for a name, as `resolve_token_patterns_static_in_pkg`
/// returns it: (source, package, owner, symbol).
pub type StaticTokenPattern = (String, Symbol, Symbol, Option<String>);

pub trait RegexParseHost {
    /// The current package's symbol.
    fn current_package_sym(&self) -> Symbol;
    /// The current package's name (empty at the top level).
    fn current_package(&self) -> String;
    /// Whether a token/rule/regex `name` resolves from the current package, or
    /// the package is a grammar with a method of that name.
    fn defines_token(&self, name: &str) -> bool;
    /// Whether the cursor of the current package has a rule `name` as a
    /// method, which is what an item of a character class (`<+name>`) calls.
    fn has_rule_method(&self, name: &str) -> bool;
    /// The statically known patterns of the rule method `name`.
    fn rule_method_patterns_in_pkg(&self, name: &str, pkg: Symbol) -> Vec<StaticTokenPattern>;
    /// Whether `pkg` has a `proto` token `name`.
    fn has_proto_token_in_pkg(&self, name: &str, pkg: Symbol) -> bool;
    /// The statically known patterns of token `name` as seen from `pkg`.
    fn resolve_token_patterns_static_in_pkg(
        &self,
        name: &str,
        pkg: Symbol,
    ) -> Vec<StaticTokenPattern>;
    /// The current environment's binding of `name` (sigil included).
    fn env_var(&self, name: &str) -> Option<Value>;
    /// A package-scoped variable the lexical lookup missed.
    fn regex_package_chain_var_fallback(&self, name: &str) -> Option<Value>;
    /// `name`, also as its `MAIN`-package alias.
    fn get_env_with_main_alias(&self, name: &str) -> Option<Value>;
    /// `pattern` with its match-time scalars (and `names`) hoisted.
    fn with_match_time_scalars<'p>(&self, pattern: &'p str, names: Vec<String>) -> Cow<'p, str>;
    /// `pattern` with its `$`/`@`/`%` variables interpolated.
    fn interpolate_regex_scalars(&self, pattern: &str) -> Result<String, RuntimeError>;
    /// The atom a `<"…">` / `<“…”>` interpolation of `body` stands for.
    fn regex_qq_interp_atom(
        &self,
        opener: char,
        body: &str,
        ignore_case: bool,
    ) -> Option<RegexAtom>;
    /// The value a `<$var>` assertion reads.
    fn regex_value_var(&self, var_name: &str) -> Option<Value>;
    /// A named regex routine as a regex value; anything else as it is.
    fn regex_routine_as_regex_value(&self, value: Value) -> Value;
    /// [`Self::regex_routine_as_regex_value`] of an element of an interpolated
    /// array.
    fn listed_regex_value(&self, value: Value) -> Value;
    /// Whether `use MONKEY-SEE-NO-EVAL` is in effect.
    fn monkey_see_no_eval(&self) -> bool;
    /// The error a `<$var>` assertion over an undefined `value` dies with
    /// (no `INTERPOLATE_ASSERTION` candidate); `None` for a defined one.
    fn interpolate_assertion_undefined_error(&self, value: &Value) -> Option<RuntimeError>;
    /// The refusal of the string `text` as regex source: it holds code.
    fn regex_source_refusal(&self, text: &str) -> RuntimeError;
    /// The error for an undeclared variable `pattern` names, if any, or for
    /// the syntax of a pattern that is a string's text.
    fn check_undeclared_vars_in_pattern(
        &self,
        pattern: &str,
        is_text: bool,
    ) -> Option<RuntimeError>;
}
