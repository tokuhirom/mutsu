//! The running interpreter as the regex parser's [`RegexParseHost`] (#20250).

use super::Interpreter;
use crate::regex_syntax::host::{RegexParseHost, StaticTokenPattern};
use crate::runtime::RegexAtom;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value};
use std::borrow::Cow;

impl Interpreter {
    /// Whether the current package is a grammar with a method `name` of its
    /// own or an inherited one, which `<name>` calls instead of the built-in
    /// rule of that name.
    // Cost: O(d), d = MRO depth.
    fn grammar_method_replaces_rule(&self, name: &str) -> bool {
        let name = Symbol::intern(name);
        let grammar = Interpreter::current_package(self);
        let mro = self.types.mro_readonly(&grammar);
        mro.iter().any(|scope| scope.as_str() == "Grammar")
            && mro
                .iter()
                .any(|scope| {
                    let is_ancestor = scope.as_str() != grammar;
                    self.types
                        .scope_has_public_method(Symbol::intern(scope), name, is_ancestor)
                })
    }
}

impl RegexParseHost for Interpreter {
    fn current_package_sym(&self) -> Symbol {
        Interpreter::current_package_sym(self)
    }

    fn current_package(&self) -> String {
        Interpreter::current_package(self)
    }

    fn defines_token(&self, name: &str) -> bool {
        self.resolve_token_defs(name).is_some() || self.grammar_method_replaces_rule(name)
    }

    // Cost: `defines_token`'s without lexical rules, else one registry walk.
    fn has_rule_method(&self, name: &str) -> bool {
        if !crate::runtime::lexical_tokens::lexical_tokens_exist() {
            return self.resolve_token_defs(name).is_some();
        }
        let _hidden = crate::runtime::lexical_tokens::hide_lexical_tokens(true);
        !self
            .resolve_token_defs_in_pkg(name, Interpreter::current_package_sym(self))
            .is_empty()
    }

    // Cost: O(c), c = the candidates' total pattern length.
    fn rule_method_patterns_in_pkg(&self, name: &str, pkg: Symbol) -> Vec<StaticTokenPattern> {
        let _hidden = crate::runtime::lexical_tokens::hide_lexical_tokens(true);
        Interpreter::resolve_token_patterns_static_in_pkg(self, name, pkg)
    }

    fn has_proto_token_in_pkg(&self, name: &str, pkg: Symbol) -> bool {
        Interpreter::has_proto_token_in_pkg(self, name, pkg)
    }

    fn resolve_token_patterns_static_in_pkg(
        &self,
        name: &str,
        pkg: Symbol,
    ) -> Vec<StaticTokenPattern> {
        Interpreter::resolve_token_patterns_static_in_pkg(self, name, pkg)
    }

    fn env_var(&self, name: &str) -> Option<Value> {
        self.env.get(name).cloned()
    }

    fn regex_package_chain_var_fallback(&self, name: &str) -> Option<Value> {
        Interpreter::regex_package_chain_var_fallback(self, name)
    }

    fn get_env_with_main_alias(&self, name: &str) -> Option<Value> {
        Interpreter::get_env_with_main_alias(self, name)
    }

    fn with_match_time_scalars<'p>(&self, pattern: &'p str, names: Vec<String>) -> Cow<'p, str> {
        Interpreter::with_match_time_scalars(self, pattern, names)
    }

    fn interpolate_regex_scalars(&self, pattern: &str) -> Result<String, RuntimeError> {
        Interpreter::interpolate_regex_scalars(self, pattern)
    }

    fn regex_qq_interp_atom(
        &self,
        opener: char,
        body: &str,
        ignore_case: bool,
    ) -> Option<RegexAtom> {
        Interpreter::regex_qq_interp_atom(self, opener, body, ignore_case)
    }

    fn regex_value_var(&self, var_name: &str) -> Option<Value> {
        Interpreter::regex_value_var(self, var_name)
    }

    fn regex_routine_as_regex_value(&self, value: Value) -> Value {
        Interpreter::asserted_regex_value(self, value)
    }

    fn listed_regex_value(&self, value: Value) -> Value {
        Interpreter::listed_regex_value(self, value)
    }

    fn monkey_see_no_eval(&self) -> bool {
        Interpreter::monkey_see_no_eval(self)
    }

    fn interpolate_assertion_undefined_error(&self, value: &Value) -> Option<RuntimeError> {
        Interpreter::interpolate_assertion_undefined_error(value, "Any")
    }

    fn regex_source_refusal(&self, text: &str) -> RuntimeError {
        Interpreter::regex_source_refusal(self, text)
    }

    fn check_undeclared_vars_in_pattern(
        &self,
        pattern: &str,
        is_text: bool,
    ) -> Option<RuntimeError> {
        Interpreter::check_undeclared_vars_in_pattern(self, pattern, is_text)
    }
}

/// The structural parse's entry points, as the running interpreter reaches
/// them: each parses with this interpreter as the runtime.
impl Interpreter {
    // Cost: as `RegexParser::parse_regex_uncached`.
    pub(super) fn parse_regex_uncached(
        &self,
        pattern: &str,
        mode: super::regex_parse::RegexParseMode,
    ) -> Option<crate::runtime::RegexPattern> {
        crate::runtime::regex_parser::RegexParser::new(Some(self)).parse_regex_uncached(pattern, mode)
    }

    // Cost: as `RegexParser::parse_regex_uncached_interpolated`.
    pub(super) fn parse_regex_uncached_interpolated(
        &self,
        interpolated: &str,
        mode: super::regex_parse::RegexParseMode,
    ) -> Option<crate::runtime::RegexPattern> {
        crate::runtime::regex_parser::RegexParser::new(Some(self)).parse_regex_uncached_interpolated(interpolated, mode)
    }
}
