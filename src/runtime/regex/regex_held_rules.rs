//! The rule a `<name>` calls when `name` is a `my regex` of a block or routine
//! (#24596).
//!
//! In rakudo `my regex g { ... }` is a lexical `&g`, and the `<g>` of a regex
//! written in its scope is decided when that regex is compiled: the regex keeps
//! calling that very `g` wherever it is matched, after the block has ended and
//! where another `g` is in scope.
//!
//! mutsu finds a rule by name in the `token_defs` registry when the cursor
//! reaches the call, and a block's `my regex` leaves the registry with its
//! block. So such a declaration is also registered under a name of its own,
//! `Package::&g__h<hash of the declaration>`, which the end of the block keeps
//! ([`is_held_rule_key`]), and a regex that is evaluated in its scope is bound to
//! that name: `<g>` becomes `<g=.Package::&g__h...>`, the form a class body's
//! lexical rules use (`crate::runtime::lexical_tokens`).
//!
//! Under its plain name such a rule is not registered at all, or a `<g>` of a
//! routine called from the scope would find it: the running scope's rule is
//! `Package::&g__s` ([`scoped_rule_key`]), which `&g` reads and no `<g>` does.
//! A regex that is evaluated ahead of a declaration of its own scope does not
//! find that rule, as in rakudo.
//!
//! Two activations of the scope declare the same text, so they share the
//! registration. What sets them apart, the variables the rule closes over, rides
//! in the scope of the regex that calls it ([`held_rule_scope_key`]) and is
//! installed for the call ([`Interpreter::install_held_rule_scope`]).

use super::super::*;
use super::regex_dynparams::SavedDynParams;
use crate::opcode::{CompiledCode, CompiledTokenDeclPlan};
use crate::regex_syntax::rule_call_sites::{bind_rule_calls, calls_rule};
use crate::symbol::Symbol;
use crate::value::{HostValueExt, StmtConstantExt};
use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{LazyLock, RwLock};

/// What separates the rule's name from the hash in a held rule's name.
const HELD_MARK: &str = "__h";

/// What the name of the running scope's own rule ends in.
const SCOPED_MARK: &str = "__s";

/// Set once a block or routine declared a rule of its own.
static ANY_SCOPED: AtomicBool = AtomicBool::new(false);

/// (rule name, hash of the declaration) -> the qualified name it is held under.
static HELD: LazyLock<RwLock<HashMap<(Symbol, u64), Symbol>>> =
    LazyLock::new(Default::default);

/// The rule calls of one regex bound so far: the name called, the held rule.
pub(crate) type HeldRules = Vec<(Symbol, Symbol)>;

/// Whether the registry key `key` names a held rule.
// Cost: O(n), n = the key's length.
pub(crate) fn is_held_rule_key(key: &str) -> bool {
    key.rsplit_once("::&")
        .is_some_and(|(_, name)| name.contains(HELD_MARK))
}

/// The package and the plain name of the rule held under `key`.
// Cost: O(n), n = the key's length.
pub(super) fn rule_of_held_key(key: &str) -> Option<(&str, &str)> {
    let (package, held) = key.rsplit_once("::&")?;
    let (rule, _) = held.rsplit_once(HELD_MARK)?;
    Some((package, rule))
}

/// The name a running scope's own `my regex name` is registered under.
// Cost: O(n), n = the name's length.
pub(crate) fn scoped_rule_name(name: &str) -> String {
    ANY_SCOPED.store(true, Ordering::Relaxed);
    format!("&{name}{SCOPED_MARK}")
}

/// The registry key of the running scope's own rule `name`, declared in
/// `package`; `None` when no scope can have one.
// Cost: O(n), n = the name's length; one relaxed load while no scope declared
// a rule.
pub(crate) fn scoped_rule_key(package: Symbol, name: &str) -> Option<Symbol> {
    if !ANY_SCOPED.load(Ordering::Relaxed) {
        return None;
    }
    let scoped = Symbol::lookup(&format!("&{name}{SCOPED_MARK}"))?;
    Some(crate::qualified::qualified(package, scoped))
}

/// The key under which a regex's captured scope holds the Regex value of the
/// held rule `rule`, when that closes over variables.
// Cost: O(n), n = the name's length.
fn held_rule_scope_key(rule: &str) -> String {
    crate::meta_ns::MetaNs::Pragma
        .key_for_str(&format!("held-rule {rule}"))
        .resolve()
}

/// The regex a `&name` binding holds.
// Cost: O(1).
fn regex_of_binding(value: &Value) -> Option<Value> {
    let value = value.clone().into_deref().without_regex_roles();
    match value.view() {
        ValueView::Regex(_) => Some(value),
        ValueView::Routine {
            is_regex: true,
            captured_regex: Some(regex),
            ..
        } => matches!(regex.view(), ValueView::Regex(_)).then(|| (**regex).clone()),
        _ => None,
    }
}

/// The hash that tells the declarations of one rule name apart.
// Cost: O(n), n = the declaration's length.
fn declaration_hash(regex: &Value) -> Option<u64> {
    use std::hash::{Hash, Hasher};
    let ValueView::Regex(pattern) = regex.view() else {
        return None;
    };
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    pattern.as_str().hash(&mut hasher);
    regex.regex_declared_source().hash(&mut hasher);
    Some(hasher.finish())
}

/// `pattern` with its plain calls of `held` rules bound to them.
// Cost: O(n * h), n = the pattern's length, h = `held`'s length.
pub(crate) fn bind_held_rules(pattern: &str, held: &HeldRules) -> Option<String> {
    if held.is_empty() {
        return None;
    }
    bind_rule_calls(pattern, |name| {
        held.iter()
            .find(|(called, _)| called.as_str() == name)
            .map(|(_, rule)| rule.as_str().to_string())
    })
}

impl Interpreter {
    /// The rule `name` of the scope that is running, if it declared one.
    // Cost: one relaxed load while no scope declared a rule; else a probe each
    // for the current package and the running routine's.
    pub(crate) fn scoped_rule_defs(&self, name: &str) -> Option<Vec<std::sync::Arc<FunctionDef>>> {
        let probe = |package: Symbol| {
            let key = scoped_rule_key(package, name)?;
            self.types.routines().token_defs.get(&key).cloned()
        };
        let current = self.current_package_sym();
        probe(current).or_else(|| {
            let written_in = self.routine_stack_top()?.package;
            (written_in != current).then(|| probe(written_in)).flatten()
        })
    }

    /// The regex the running scope declares as `name`: what `<&name>` calls
    /// ahead of, or beside, a declaration no binding holds yet.
    // Cost: as `scoped_rule_defs`, plus the regex's copy.
    pub(crate) fn scoped_rule_value(&self, name: &str) -> Option<Value> {
        self.scoped_rule_defs(name)?;
        self.extract_token_regex_value(name)
    }

    /// Hold the `my regex` of `plan` just registered in the current package:
    /// under its own name it stays callable for the regexes of its scope.
    // Cost: O(n), n = the declaration's length; plus one table copy when it is
    // new.
    pub(crate) fn hold_declared_rule(&mut self, plan: &CompiledTokenDeclPlan) {
        let name = plan.name.as_str();
        let (params, param_defs) = (&plan.params, &plan.param_defs);
        let source_line = plan.source_line;
        let Some(regex) = self.extract_token_regex_value(name) else {
            return;
        };
        let (Some(hash), ValueView::Regex(pattern)) = (declaration_hash(&regex), regex.view())
        else {
            return;
        };
        let package = self.current_package();
        let held = format!("&{name}{HELD_MARK}{hash:x}");
        let key = crate::qualified::qualified(Symbol::intern(&package), Symbol::intern(&held));
        if !self.types.routines().token_defs.contains_key(&key) {
            // A recursive rule calls itself.
            let own = bind_rule_calls(&pattern, |called| {
                (called == name).then(|| key.as_str().to_string())
            });
            let body = Value::regex_closure(
                own.map_or_else(|| std::sync::Arc::clone(&pattern), std::sync::Arc::new),
                None,
                regex.regex_signature(),
                None,
                None,
                regex.regex_declared_source_arc(),
            );
            let body = [Stmt::Expr(crate::ast::Expr::Host(
                crate::ast::HostValue::new(body),
            ))];
            let def =
                self.token_function_def(&package, &held, params, param_defs, &body, source_line);
            self.insert_token_def_in(&package, &held, def, false);
        }
        if let Ok(mut table) = HELD.write() {
            table.insert((plan.name, hash), key);
        }
    }

    /// Bind the calls of `name` in a regex to the rule its binding `value`
    /// holds: noted in `held`, and in `scope` when the rule closes over
    /// variables. Nothing for a binding that holds no declared rule.
    // Cost: O(n), n = the rule's length.
    pub(crate) fn hold_rule_binding(
        name: Symbol,
        value: &Value,
        held: &mut HeldRules,
        scope: &mut Vec<(String, Value)>,
    ) {
        let Some(regex) = regex_of_binding(value) else {
            return;
        };
        let Some(hash) = declaration_hash(&regex) else {
            return;
        };
        let rule = HELD
            .read()
            .ok()
            .and_then(|table| table.get(&(name, hash)).copied());
        if let Some(rule) = rule {
            held.push((name, rule));
            if regex.regex_closure_scope().is_some() {
                scope.push((held_rule_scope_key(rule.as_str()), regex));
            }
        }
    }

    /// Install the variables the held rule `rule` closes over, as the regex that
    /// calls it holds them, appending the shadowed bindings to `prior`. `Err`
    /// gives `prior` back for a rule that is not held or closes over nothing.
    // Cost: O(n) for the rule's name, plus the closed-over variables.
    pub(super) fn install_held_rule_scope(
        &mut self,
        rule: &str,
        prior: Option<SavedDynParams>,
    ) -> Result<Option<SavedDynParams>, Option<SavedDynParams>> {
        let Some(scope) = self.held_rule_scope(rule) else {
            return Err(prior);
        };
        let installed = self.install_regex_closure_scope_map(&scope);
        Ok(match (prior, installed) {
            (Some(mut prior), Some(installed)) => {
                prior.extend(installed);
                Some(prior)
            }
            (prior, installed) => prior.or(installed),
        })
    }

    /// The scope [`Self::install_held_rule_scope`] installs for `rule`.
    // Cost: O(n), n = the name's length, and one env probe for a held rule.
    pub(super) fn held_rule_scope(
        &self,
        rule: &str,
    ) -> Option<std::sync::Arc<crate::value::ValueMap>> {
        if !is_held_rule_key(rule) {
            return None;
        }
        self.env
            .get(&held_rule_scope_key(rule))?
            .regex_closure_scope()
    }

    /// Bind the calls that the rule `key` of a type makes to the `my regex`es
    /// of the running `code` around the type, and return what they close over
    /// for the rule's captured scope.
    // Cost: O(r * p), r = the regexes `code` declares or holds, p = the
    // `patterns`' length; plus one table copy when a call is bound.
    pub(crate) fn hold_rules_around_type(
        &mut self,
        code: &CompiledCode,
        key: Symbol,
        patterns: &[String],
    ) -> Vec<(String, Value)> {
        let mut scope = Vec::new();
        let mut held = HeldRules::new();
        let Some((package, _)) = crate::qualified::split_qualified(key) else {
            return scope;
        };
        let declared = code.token_decl_plans.iter().filter(|plan| plan.is_my);
        let names: Vec<Symbol> = declared
            .map(|plan| plan.name)
            .chain(code.lexsub_refs.iter().copied())
            .collect();
        for name in names {
            // The body's own `my regex name` is nearer
            // (`bind_lexical_subrule_refs`).
            if held.iter().any(|(called, _)| *called == name)
                || !patterns.iter().any(|p| calls_rule(p, name.as_str()))
                || crate::runtime::lexical_tokens::lexical_scope(package, name).is_some()
            {
                continue;
            }
            let amp = crate::runtime::dispatch_key::amp_sym(name);
            if let Some(value) = self.regex_lexsub_binding(code, amp) {
                Self::hold_rule_binding(name, &value, &mut held, &mut scope);
            }
        }
        if held.is_empty() {
            return scope;
        }
        let Some(defs) = self.types.routines().token_defs.get(&key).cloned() else {
            return scope;
        };
        let defs = defs
            .into_iter()
            .map(|def| match bind_rule_body(&def.body, &held) {
                Some(body) => std::sync::Arc::new(FunctionDef {
                    body,
                    ..(*def).clone()
                }),
                None => def,
            })
            .collect();
        std::sync::Arc::make_mut(&mut self.types.routines_mut().token_defs).insert(key, defs);
        crate::runtime::regex_parse::TOKEN_DEFS_GEN
            .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        crate::runtime::token_scope_stamps::note_scope_changed(package);
        scope
    }
}

/// The rule body `body` with its calls of `held` rules bound; `None` when it
/// makes none.
// Cost: as `bind_held_rules`, plus the copy.
fn bind_rule_body(body: &[Stmt], held: &HeldRules) -> Option<Vec<Stmt>> {
    let mut bound = None;
    for (at, stmt) in body.iter().enumerate() {
        let Some(literal) = stmt.expr_constant() else {
            continue;
        };
        let ValueView::Regex(pattern) = literal.view() else {
            continue;
        };
        let Some(pattern) = bind_held_rules(&pattern, held) else {
            continue;
        };
        let value = Value::regex_closure(
            std::sync::Arc::new(pattern),
            literal.regex_closure_scope(),
            literal.regex_signature(),
            None,
            literal.regex_captured_topic(),
            literal.regex_declared_source_arc(),
        );
        bound.get_or_insert_with(|| body.to_vec())[at] = Stmt::Expr(crate::ast::Expr::Host(
            crate::ast::HostValue::new(value),
        ));
    }
    bound
}
