//! The rules a regex literal closed over, during its match.
//!
//! `my regex g { ... }` is the lexical `&g` of its scope, and a regex literal
//! in that scope calls it as `<g>`. A `<name>` call resolves by name through
//! `Registry::token_defs`, which holds the rule only while its scope runs. So
//! the literal keeps the `&g` it was written beside
//! (`Compiler::regex_code_routine_captures`), and a match that runs after the
//! scope, or under another `g`, puts those rules into the registry for as
//! long as it takes (#24241).

use super::super::*;
use crate::ast::HostValue;
use crate::symbol::Symbol;
use crate::value::{HostValueExt, StmtConstantExt, ValueMap};
use std::sync::Arc;

/// A registry entry a match replaced, with what it held before.
pub(crate) struct ReplacedRule {
    key: Symbol,
    defs: Option<Vec<Arc<FunctionDef>>>,
    captures: Option<Arc<Vec<(String, Value)>>>,
}

/// The registry entries a match replaced.
pub(crate) type ReplacedRules = Vec<ReplacedRule>;

/// The regex a `&name` value of a captured scope points at.
// Cost: O(1).
fn rule_regex(value: &Value) -> Option<Value> {
    match value.clone().into_deref().without_regex_roles().view() {
        ValueView::Routine {
            is_regex: true,
            captured_regex: Some(regex),
            ..
        } => Some((**regex).clone()),
        _ => None,
    }
}

/// Whether `defs` is the one declaration whose regex is `regex`.
// Cost: O(p), p = the pattern's length.
fn declares(defs: &[Arc<FunctionDef>], regex: &Value) -> bool {
    let [def] = defs else {
        return false;
    };
    let Some(own) = def.body.iter().find_map(|stmt| stmt.expr_constant()) else {
        return false;
    };
    let same_scope = match (own.regex_closure_scope(), regex.regex_closure_scope()) {
        (Some(a), Some(b)) => Arc::ptr_eq(&a, &b),
        (None, None) => true,
        _ => false,
    };
    let same_pattern = match (own.view(), regex.view()) {
        (ValueView::Regex(a), ValueView::Regex(b)) => **a == **b,
        _ => false,
    };
    same_scope && same_pattern
}

impl Interpreter {
    /// Make the rules among the captured lexicals `scope`, and those they
    /// closed over themselves, the ones a `<name>` call reaches. `None` when
    /// they are already, as in the scope that declares them.
    // Cost: O(s) for a scope of s lexicals without a rule; else a registry
    // probe for each rule, plus the invalidations of a rule-table change when
    // one is replaced.
    pub(crate) fn install_scope_rules(&mut self, scope: &ValueMap) -> Option<ReplacedRules> {
        let mut rules: Vec<(Symbol, Value)> = Vec::new();
        let mut scopes: Vec<Arc<ValueMap>> = Vec::new();
        collect_rules(scope, &mut rules, &mut scopes);
        while let Some(scope) = scopes.pop() {
            collect_rules(&scope, &mut rules, &mut scopes);
        }
        let mut replaced = ReplacedRules::new();
        for (name, regex) in rules {
            for key in self.rule_keys_reached(name) {
                let previous = self.types.routines().token_defs.get(&key).cloned();
                if previous.as_deref().is_some_and(|defs| declares(defs, &regex)) {
                    continue;
                }
                let params = regex.regex_signature();
                let params: &[crate::ast::ParamDef] =
                    params.as_deref().map(Vec::as_slice).unwrap_or(&[]);
                let names: Vec<String> = params.iter().map(|p| p.name.clone()).collect();
                let body = [Stmt::Expr(crate::ast::Expr::Host(HostValue::new(regex.clone())))];
                let package = crate::qualified::package_parent(key)
                    .unwrap_or_else(crate::symbol::wk::global_package);
                let def = self.token_function_def(package.as_str(), name.as_str(), &names, params, &body, None);
                let captured: Vec<(String, Value)> = regex
                    .regex_closure_scope()
                    .iter()
                    .flat_map(|scope| scope.iter())
                    .map(|(name, value)| (name.clone(), value.clone()))
                    .collect();
                let mut routines = self.types.routines_mut();
                Arc::make_mut(&mut routines.token_defs).insert(key, vec![Arc::new(def)]);
                let captures = if captured.is_empty() {
                    routines.token_captures.remove(&key)
                } else {
                    routines.token_captures.insert(key, Arc::new(captured))
                };
                replaced.push(ReplacedRule {
                    key,
                    defs: previous,
                    captures,
                });
            }
        }
        if replaced.is_empty() {
            return None;
        }
        self.note_scope_rules_changed();
        Some(replaced)
    }

    /// Undo [`Self::install_scope_rules`].
    // Cost: O(r), r = the replaced entries, plus the invalidations.
    pub(crate) fn restore_scope_rules(&mut self, replaced: ReplacedRules) {
        {
            let mut routines = self.types.routines_mut();
            for rule in replaced.into_iter().rev() {
                let token_defs = Arc::make_mut(&mut routines.token_defs);
                match rule.defs {
                    Some(defs) => token_defs.insert(rule.key, defs),
                    None => token_defs.remove(&rule.key),
                };
                match rule.captures {
                    Some(captures) => routines.token_captures.insert(rule.key, captures),
                    None => routines.token_captures.remove(&rule.key),
                };
            }
        }
        self.note_scope_rules_changed();
    }

    /// The registry keys an unqualified `<name>` reads here: `GLOBAL`'s, and
    /// the running package's when it holds a rule of the name.
    // Cost: O(1), one probe.
    fn rule_keys_reached(&self, name: Symbol) -> Vec<Symbol> {
        let global = crate::symbol::wk::global_package();
        let mut keys = vec![crate::qualified::qualified(global, name)];
        let package = self.current_package_sym();
        if package != global {
            let own = crate::qualified::qualified(package, name);
            if self.types.routines().token_defs.contains_key(&own) {
                keys.push(own);
            }
        }
        keys
    }

    // Cost: O(1).
    fn note_scope_rules_changed(&mut self) {
        super::regex_token_closure::note_token_capture();
        crate::runtime::regex_parse::TOKEN_DEFS_GEN
            .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        crate::runtime::token_scope_stamps::note_unscoped_change();
    }
}

/// Add the rules among the lexicals `scope` to `rules`, unless one of the
/// name is there, and the scopes they closed over to `scopes`.
// Cost: O(s * r), s = `scope`, r = `rules`.
fn collect_rules(
    scope: &ValueMap,
    rules: &mut Vec<(Symbol, Value)>,
    scopes: &mut Vec<Arc<ValueMap>>,
) {
    for (key, value) in scope.iter() {
        let Some(name) = key.strip_prefix('&') else {
            continue;
        };
        let Some(regex) = rule_regex(value) else {
            continue;
        };
        let name = Symbol::intern(name);
        if rules.iter().any(|(known, _)| *known == name) {
            continue;
        }
        scopes.extend(regex.regex_closure_scope());
        rules.push((name, regex));
    }
}
