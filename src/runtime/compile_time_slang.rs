//! A slang module activates its slang in the program interpreter when the
//! parser reaches its `use` (ADR-17558 slice 4).
//!
//! The load runs with the parse's `$*LANG` bound, so the module's `EXPORT`
//! hook (Slangify's, or one that calls `$*LANG.define_slang` itself) registers
//! its slang exactly once, in the interpreter that will run the unit. What the
//! registration recorded — the grammar-rule overrides, the package declarators
//! and the `EXPORTHOW` declarators the hook bound — is kept per `use`
//! ([`ParseTimeSlangActivation`]) for the parser to read.
//!
//! A slang whose productions run on a slang host (ADR-15762) is hosted by this
//! interpreter too (slice 4b, `slang_host_inline.rs`): its hooks run here
//! through the compile-time loader.

use crate::value::SlangUseArgExt;
use super::regex_grammar_state::ParseTimeSlangActivation;
use super::*;
use crate::slang_link::{SlangActivation, SlangUseArg};

impl Interpreter {
    /// Run `load`, the parse-time load of the slang module `module` for a `use`
    /// whose arguments have the activation key `args_key` ([`slang_use_args_key`]),
    /// with `$*LANG` bound, and record what the slang registered for the parse.
    // Cost: the load, plus O(r + d + s) to read the registration, r = slang
    // rules, d = slang declarators, s = `EXPORTHOW` stash entries.
    pub(super) fn load_activating_slang(
        &mut self,
        module: &str,
        args_key: Option<Option<Vec<SlangUseArg>>>,
        load: impl FnOnce(&mut Self) -> Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        // A `use` of the program's own parse, of a module's own compile, of
        // an `EVAL`'s code or of a `Str.AST` unit, whose packages compose
        // when the parser closes them (ADR-19959 slices 2 and 4).
        let composes_at_parse = match crate::runtime::compile_time_begin::parse_kind() {
            Some(crate::runtime::compile_time_begin::ParseKind::Program) => {
                self.module.module_load_stack.is_empty()
            }
            Some(_) => true,
            None => false,
        };
        let rules_before = self.regex_state.defined_slang_rules.len();
        let grammar_roles_before = self.regex_state.slang_grammar_roles.len();
        let action_roles_before = self.regex_state.slang_action_roles.len();
        let declarators_before = self.regex_state.defined_slang_declarators.clone();
        let declares_before = self.exporthow_stash_keywords("DECLARE");
        let supersedes_before = self.exporthow_stash_keywords("SUPERSEDE");
        let lang = Symbol::intern("*LANG");
        let saved_lang = self.env.get_sym(lang).cloned();
        self.env
            .insert_sym(lang, super::slang_activation::comp_lang_instance());
        let saved_depth = self
            .regex_state
            .slang_activation_depth
            .replace(self.module.module_load_stack.len() + 1);
        let result = load(self);
        self.regex_state.slang_activation_depth = saved_depth;
        match saved_lang {
            Some(value) => {
                self.env.insert_sym(lang, value);
            }
            None => {
                self.env.remove_sym(lang);
            }
        }
        result?;
        // What this load registered is this `use`'s alone: taken out, so an
        // enclosing load (a module whose own compile `use`s this slang) does
        // not count it as its own (#17267).
        let rules = self.regex_state.defined_slang_rules.split_off(rules_before);
        let grammar_roles = self.regex_state.slang_grammar_roles.split_off(grammar_roles_before);
        let action_roles = self.regex_state.slang_action_roles.split_off(action_roles_before);
        // A production a slang host has to run runs here, in this interpreter.
        let hosted = rules.iter().any(|rule| {
            crate::parser::slang_hook_rule(&rule.name).is_some()
                || crate::parser::slang_action_rule(&rule.name)
                || crate::parser::slang_wrapper_rule(&rule.name)
        });
        // A declarator production's action works on the code object or
        // package it declares (`$method.meta-object does Tallied`, EEL's
        // `pattern`, a `FOREIGN-LANG` package), whose meta-object is minted at
        // parse time and adopted by the unit (ADR-19903). Its effects on state
        // the enclosing package's `compose` reads interleave with that compose
        // as on rakudo: a package whose body ran one composes when the parser
        // closes it (ADR-19959 slice 2), and what the action compiles sees the
        // unit's imports, which a parse-time `use` performs at parse time
        // (ADR-17558 §7.19).
        // The program's parse, a module's compile, an `EVAL`'s parse and a
        // `Str.AST` unit's compose such a package (`compose_parse_time_package`,
        // ADR-19959 slices 2 and 4). A parse that composes none records no
        // activation, and the parser refuses the slang.
        if !composes_at_parse
            && hosted
            && rules.iter().any(|rule| declares_through_host(&rule.name))
        {
            return Ok(());
        }
        let mut declarators: Vec<_> = self
            .regex_state
            .defined_slang_declarators
            .iter()
            .filter(|decl| !declarators_before.contains(decl))
            .cloned()
            .collect();
        // What the hook bound into `LEXICAL::<EXPORTHOW>` for the importer.
        for keyword in self.exporthow_stash_keywords("DECLARE") {
            if !declares_before.contains(&keyword)
                && !declarators.iter().any(|d| d.keyword == keyword)
            {
                declarators.push(crate::slang_link::SlangDeclarator {
                    keyword,
                    kind: "class".to_string(),
                    how_type: String::new(),
                });
            }
        }
        let supersede_keywords = self
            .exporthow_stash_keywords("SUPERSEDE")
            .into_iter()
            .filter(|keyword| !supersedes_before.contains(keyword))
            .collect();
        // An argument the activation key cannot spell: the parser finds no
        // activation and refuses the slang.
        let Some(args) = args_key else {
            return Ok(());
        };
        self.regex_state
            .parse_time_slang_activations
            .push(ParseTimeSlangActivation {
                module: module.to_string(),
                args,
                rules,
                declarators,
                supersede_keywords,
                hosted,
                grammar_roles,
                action_roles,
            });
        Ok(())
    }

    /// The slang a parse-time load of `module` activated for a `use` with the
    /// literal arguments `args`.
    // Cost: O(a), a = slangs activated at parse time so far.
    pub(super) fn parse_time_slang_activation(
        &self,
        module: &str,
        args: Option<&[SlangUseArg]>,
    ) -> Option<SlangActivation> {
        let (bare, _) = Self::split_dist_selectors(module);
        let found = self
            .regex_state
            .parse_time_slang_activations
            .iter()
            .find(|a| a.module == bare && a.args.as_deref() == args)?;
        Some(SlangActivation {
            rules: found.rules.clone(),
            declarators: found.declarators.clone(),
            supersede_keywords: found.supersede_keywords.clone(),
            host: found.hosted.then(|| {
                use crate::value::HostValueExt;
                let hosts = |roles: &[Value]| roles.iter().cloned().map(crate::ast::HostValue::new).collect();
                crate::slang_link::in_process(hosts(&found.grammar_roles), hosts(&found.action_roles))
            }),
            exports: Vec::new(),
        })
    }
}

/// The activation key of a `use` argument value: a literal's own, or for a
/// routine the unit installed at parse time (`use M &handler`, ADR-19959
/// slice 1) the `&name` the parser recorded with its declaration's text, so
/// the parser's lookup by the same argument finds the activation.
// Cost: O(d + n) for a routine, d = parser scope depth, n = length of its
// declaration's text; O(1) otherwise.
fn slang_use_arg_of(value: &Value) -> Option<SlangUseArg> {
    if let ValueView::Sub(def) = value.view() {
        let name = def.name.resolve();
        let source = crate::parser::unit_sub_source(&name)?;
        return Some(SlangUseArg::Routine {
            name: name.to_string(),
            source,
        });
    }
    SlangUseArg::from_value(value)
}

/// The activation key of a `use`'s literal argument list (`None`: no
/// arguments), or `None` when an argument cannot be spelled as a key. Read
/// while the importer's parser state is in place: a routine argument's key is
/// the declaration text that parse recorded.
// Cost: O(a * (d + n)), a = arguments, d = parser scope depth, n = length of
// a routine argument's declaration text.
pub(super) fn slang_use_args_key(args: Option<&[Value]>) -> Option<Option<Vec<SlangUseArg>>> {
    match args {
        Some(values) => values.iter().map(slang_use_arg_of).collect::<Option<Vec<_>>>().map(Some),
        None => Some(None),
    }
}

/// Whether `rule`, a production a slang overrides, is a declarator whose action
/// works on the object it declares (`routine-declarator`, `scope-declarator`,
/// `package-declarator`): see `load_activating_slang`.
// Cost: O(n), n = length of `rule`.
fn declares_through_host(rule: &str) -> bool {
    let category = rule.split(':').next().unwrap_or(rule);
    matches!(
        category,
        "routine-declarator" | "scope-declarator" | "package-declarator" | "package_declarator"
    )
}
