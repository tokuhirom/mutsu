//! The computed defaults of a rule's parameters (#24896).
//!
//! A rule call binds its signature more than once: the pattern is rendered
//! over a scratch env, and the match window binds what the pattern's code
//! reads. A default that is no constant (`token t($x = $n++)`) must still run
//! once for the call, and its writes are the caller's. So a call that omits
//! such a parameter computes the default first, in the live env, and goes on
//! as if the caller had passed the value.

use std::sync::atomic::{AtomicBool, Ordering};

use super::super::*;
use crate::runtime::resolution_eval::ReportedWrites;
use super::regex_dynparams::SavedDynParams;
use super::regex_grammar_cursor::RuleSelf;
use super::regex_helpers::NamedRegexLookupSpec;
use crate::ast::ParamDef;
use crate::opcode::CompiledFunction;

/// Set the first time a rule with a computed default is registered, so that
/// other programs pay one relaxed load per call.
static ANY_COMPUTED_DEFAULT: AtomicBool = AtomicBool::new(false);

/// Note the signature of a freshly registered rule.
// Cost: O(p), p = the parameters.
pub(super) fn note_computed_defaults(param_defs: &[ParamDef]) {
    let window = has_written_param(param_defs);
    if param_defs.iter().any(|pd| passes_default(pd, window)) {
        ANY_COMPUTED_DEFAULT.store(true, Ordering::Relaxed);
    }
}

/// Whether the rule's code may write one of its parameters (`is copy`,
/// `is rw`), which makes them variables of the match window.
// Cost: O(p), p = the parameters.
pub(super) fn has_written_param(params: &[ParamDef]) -> bool {
    use super::regex_rule_params::{is_copy_param, is_rw_param};
    params
        .iter()
        .any(|pd| !pd.named && (is_copy_param(pd) || is_rw_param(pd)))
}

/// Whether the call passes `pd`'s default itself: one that runs code, or one
/// of a rule whose parameters are variables of the match `window`
/// ([`has_written_param`]), which binds an argument for each of them.
// Cost: O(1).
fn passes_default(pd: &ParamDef, window: bool) -> bool {
    !pd.slurpy
        && pd.default.as_ref().is_some_and(|default| {
            window && !pd.named || CompiledFunction::constant_default_value(default).is_none()
        })
}

/// Whether what `pd` binds is something else than its argument, so that a
/// later default cannot read the argument in its place.
// Cost: O(t), t = the length of the type's name.
fn converts_argument(pd: &ParamDef) -> bool {
    pd.sub_signature.is_some()
        || pd
            .type_constraint
            .as_deref()
            .is_some_and(|constraint| constraint.contains('('))
}

impl Interpreter {
    /// The arguments of the rule call `spec` made from `pkg`, completed with
    /// the computed defaults of the parameters `args` leaves out, or `None`
    /// when there is nothing to add. An error of a default is parked, and ends
    /// the match. `at` is the subject and the position the rule starts at,
    /// for a default that reads `self`.
    // Cost: one relaxed load when no rule has a computed default; else the
    // (memoized) candidate lookup, O(p * a) for p parameters and a arguments,
    // and the defaults.
    pub(super) fn rule_args_with_defaults(
        &mut self,
        spec: &NamedRegexLookupSpec,
        pkg: Symbol,
        args: &[Value],
        at: (&[char], usize),
    ) -> Option<Vec<Value>> {
        let lexical = super::regex_lexical_ref::may_name_lexical_regex(spec);
        // Asked before the key below is made: a grammar makes most of its
        // calls at a character no candidate begins with.
        if !lexical && !ANY_COMPUTED_DEFAULT.load(Ordering::Relaxed) {
            return None;
        }
        if lexical
            && let Some(value) = self.resolve_lexical_regex(spec, pkg)
        {
            let signature = value.regex_signature()?;
            let window = has_written_param(&signature);
            if !signature.iter().any(|pd| passes_default(pd, window)) {
                return None;
            }
            let scope = value
                .regex_closure_scope()
                .and_then(|scope| self.install_regex_closure_scope_map(&scope));
            let completed = self.args_with_defaults(&signature, args, None);
            self.restore_subrule_dynamic_params(scope.unwrap_or_default());
            return completed;
        }
        let _hidden = crate::runtime::lexical_tokens::hide_lexical_tokens(
            super::regex_token_resolve::spec_resolution_key(spec).1,
        );
        self.named_rule_args_with_defaults(&spec.lookup_name, pkg, args, Some(at))
    }

    /// [`Self::rule_args_with_defaults`] of the rule `name`, which must have
    /// one candidate: a proto and a multi bind the signature of the candidate
    /// their dispatch picks.
    // Cost: as `rule_args_with_defaults`.
    pub(in crate::runtime) fn named_rule_args_with_defaults(
        &mut self,
        name: &str,
        pkg: Symbol,
        args: &[Value],
        at: Option<(&[char], usize)>,
    ) -> Option<Vec<Value>> {
        if !ANY_COMPUTED_DEFAULT.load(Ordering::Relaxed) || self.has_proto_token_in_pkg(name, pkg) {
            return None;
        }
        let defs = self.resolve_token_defs_in_pkg(name, pkg);
        let [def] = defs.as_slice() else {
            return None;
        };
        let window = has_written_param(&def.param_defs);
        if !def.param_defs.iter().any(|pd| passes_default(pd, window)) {
            return None;
        }
        let def = std::sync::Arc::clone(def);
        let scope = self.install_subrule_token_capture(name, pkg, None);
        // A default means what is around the rule's declaration.
        let code_package = self.types.rule_code_package(&def);
        let completed = self.in_rule_package(Some(code_package), pkg, |interp| {
            interp.args_with_defaults(&def.param_defs, args, at.map(|at| (at, pkg)))
        });
        self.restore_subrule_dynamic_params(scope.unwrap_or_default());
        completed
    }

    /// `args` with the computed defaults of the `params` that they leave out.
    // Cost: O(p * a), p = the parameters, a = the arguments, plus the defaults.
    fn args_with_defaults(
        &mut self,
        params: &[ParamDef],
        args: &[Value],
        entered: Option<((&[char], usize), Symbol)>,
    ) -> Option<Vec<Value>> {
        // A match that is only measured runs no code of the program.
        if super::regex_helpers::LTM_DECLARATIVE_MODE.with(std::cell::Cell::get) {
            return None;
        }
        let window = has_written_param(params);
        let mut given = args
            .iter()
            .filter(|arg| !arg.unwrap_varref().is_string_pair_value());
        let mut completed: Vec<Value> = args.to_vec();
        let mut added = false;
        // Earlier parameters are in scope in a default.
        let mut bound: SavedDynParams = Vec::new();
        // An omitted positional without a value ends the positionals that can
        // be passed on.
        let mut positionals_end = false;
        let mut writes = ReportedWrites::default();
        for pd in params.iter().filter(|pd| !pd.is_invocant && !pd.slurpy) {
            let argument = if pd.named {
                args.iter().rev().find_map(|arg| match arg.view() {
                    ValueView::Pair(key, value) => pd
                        .named_external_keys()
                        .iter()
                        .any(|candidate| candidate == key.as_str())
                        .then(|| value.clone()),
                    _ => None,
                })
            } else {
                given.next().map(|arg| arg.unwrap_varref().clone())
            };
            let value = match (argument, pd.default.as_ref()) {
                (Some(_), _) if converts_argument(pd) => break,
                (Some(value), _) => value,
                (None, Some(default)) if pd.named || !positionals_end => {
                    let rule_self = entered.and_then(|((chars, pos), pkg)| {
                        let computed = passes_default(pd, window);
                        let entered_at = RuleSelf::EnteredAt { from: pos, pos };
                        self.enter_rule_self(computed, entered_at, chars, pkg)
                    });
                    let value = self.eval_param_default(pd, default);
                    if let Some(mark) = rule_self {
                        self.end_scoped_fixtures(mark);
                    }
                    let Ok(value) = value else {
                        // The binding below runs it again and reports it.
                        break;
                    };
                    if let Some(chunk) = self.param_chunks(pd).and_then(|c| c.default_chunk.as_ref())
                    {
                        writes.names.extend(chunk.code.free_var_writes.iter().map(|name| name.resolve()));
                        writes.rebound.extend(chunk.code.free_var_rebinds.iter().map(|name| name.resolve()));
                    }
                    // A Nil argument would ask for the default again.
                    if value.is_nil() {
                        break;
                    }
                    completed.push(match (pd.named, value.view()) {
                        (true, _) => match pd.named_external_keys().first() {
                            Some(key) => Value::pair(key.to_string(), value.clone()),
                            None => break,
                        },
                        // A Pair is passed by position.
                        (false, ValueView::Pair(key, held)) => {
                            Value::value_pair(Value::str(key.to_string()), held.clone())
                        }
                        (false, _) => value.clone(),
                    });
                    added = true;
                    value
                }
                (None, _) => {
                    positionals_end |= !pd.named;
                    continue;
                }
            };
            let key = pd.storage_name().to_string();
            bound.push((key.clone(), self.env.get(&key).cloned()));
            self.env.insert(key, value);
        }
        self.restore_subrule_dynamic_params(bound);
        self.writeback_assertion_free_var_writes(&writes, &[]);
        added.then_some(completed)
    }
}
