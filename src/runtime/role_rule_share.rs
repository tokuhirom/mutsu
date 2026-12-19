//! A role's rules registered once, under the role that declares them
//! (ADR-22738).
//!
//! Composing a role that does another role runs the parent role's body again
//! for each composer, and a `token`/`rule`/`regex` in that body used to be
//! registered under the composer, so every composer held its own copy of every
//! inherited rule. A rule that cannot tell its composers apart (D1) is now
//! registered once, under the role that declares it, and each composer records
//! the roles whose rules it reaches this way ([`composed_rule_roles`], D2).
//! Rule resolution walks a composer's own scope, then those roles, then the
//! rest of its MRO ([`expand_rule_scopes`], D3), so a role's own rule wins over
//! the same-named rule of a role it does (#22773).
//!
//! `MUTSU_ROLE_RULE_SHARE=off` copies every rule as before (D7).

use std::collections::HashSet;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, LazyLock, RwLock};

use crate::ast::Stmt;
use crate::opcode::{DeferredBodyOp, DeferredBodyOpKind};
use crate::runtime::{Interpreter, RuntimeError};
use crate::symbol::Symbol;
use crate::value::{ExprConstantExt, ValueView};

/// Composer -> the roles whose shared rules it reaches, nearest first.
type ComposedRoles = rustc_hash::FxHashMap<Symbol, Arc<[Symbol]>>;

static COMPOSED: LazyLock<RwLock<ComposedRoles>> = LazyLock::new(Default::default);

/// Whether any composer recorded a role: the resolution walks skip the
/// expansion until then.
static ANY: AtomicBool = AtomicBool::new(false);

/// Whether rules are shared (`MUTSU_ROLE_RULE_SHARE=off` says no; D7).
// Cost: O(1).
pub(crate) fn role_rule_share_enabled() -> bool {
    static ENABLED: LazyLock<bool> =
        LazyLock::new(|| std::env::var_os("MUTSU_ROLE_RULE_SHARE").is_none_or(|v| v != "off"));
    *ENABLED
}

/// The roles whose shared rules `composer` reaches, nearest first.
// Cost: O(1) expected.
pub(crate) fn composed_rule_roles(composer: Symbol) -> Option<Arc<[Symbol]>> {
    if !ANY.load(Ordering::Relaxed) {
        return None;
    }
    COMPOSED.read().ok()?.get(&composer).cloned()
}

/// Record that `composer` reaches `role`'s shared rules. Returns whether the
/// list changed.
// Cost: O(r), r = the roles already recorded for `composer`.
fn note_composed_rule_role(composer: Symbol, role: Symbol) -> bool {
    let Ok(mut map) = COMPOSED.write() else {
        return false;
    };
    let entry = map.entry(composer).or_insert_with(|| Arc::from(Vec::new()));
    if entry.contains(&role) {
        return false;
    }
    let mut roles = entry.to_vec();
    roles.push(role);
    *entry = Arc::from(roles);
    ANY.store(true, Ordering::Relaxed);
    true
}

/// `scopes` (an MRO) with each scope followed by the roles whose shared rules
/// it reaches, each scope once, at its first place (D3).
// Cost: O(s * r), s = scopes, r = roles per scope; O(s) clone when no
// composer recorded a role.
pub(crate) fn expand_rule_scopes(scopes: &[Symbol]) -> Vec<Symbol> {
    if !ANY.load(Ordering::Relaxed) {
        return scopes.to_vec();
    }
    let Ok(map) = COMPOSED.read() else {
        return scopes.to_vec();
    };
    let mut out: Vec<Symbol> = Vec::with_capacity(scopes.len() + 2);
    for &scope in scopes {
        if !out.contains(&scope) {
            out.push(scope);
        }
        if let Some(roles) = map.get(&scope) {
            for &role in roles.iter() {
                if !out.contains(&role) {
                    out.push(role);
                }
            }
        }
    }
    out
}

/// [`expand_rule_scopes`] over scope names.
// Cost: as `expand_rule_scopes`, plus one intern per scope.
pub(crate) fn expand_rule_scope_names(scopes: Vec<String>) -> Vec<String> {
    if !ANY.load(Ordering::Relaxed) {
        return scopes;
    }
    let syms: Vec<Symbol> = scopes.iter().map(|s| Symbol::intern(s)).collect();
    expand_rule_scopes(&syms)
        .into_iter()
        .map(|s| s.resolve())
        .collect()
}

/// The pattern text of a `token`/`rule`/`regex` declaration whose body is a
/// constant regex, as `token_pattern_from_def` reads a registered one.
// Cost: O(1) plus the constant's text clone.
fn constant_rule_pattern(body: &[Stmt]) -> Option<String> {
    let expr = match body.last() {
        Some(Stmt::Expr(e)) | Some(Stmt::Return(e)) => e,
        _ => return None,
    };
    let value = expr.constant_value()?;
    match value.view() {
        ValueView::Regex(p) => Some(p.to_string()),
        ValueView::Str(s) => Some(s.to_string()),
        _ => None,
    }
}

/// Compile-time names whose value is the composer, the role or the routine
/// in a role body (D1).
const COMPOSER_NAMES: [&str; 5] = ["?ROLE", "?CLASS", "?PACKAGE", "?MODULE", "?ROUTINE"];

/// Whether the rule op `op` registers the same rule for every composer (D1):
/// a plain (non-`my`) rule with a constant pattern and plain parameters that
/// names none of the role body's lexicals and nothing that names the
/// composer. The check is textual over the pattern, so it errs towards
/// copying.
// Cost: O(p * l), p = the pattern's length, l = the body's lexicals.
fn shareable_rule_op(op: &DeferredBodyOp, lexicals: &HashSet<String>) -> bool {
    let (body, param_defs, is_my) = match &op.raw {
        Stmt::TokenDecl {
            body,
            param_defs,
            is_my,
            ..
        }
        | Stmt::RuleDecl {
            body,
            param_defs,
            is_my,
            ..
        } => (body, param_defs, *is_my),
        _ => return false,
    };
    if is_my
        || param_defs
            .iter()
            .any(|p| p.default.is_some() || p.where_constraint.is_some())
    {
        return false;
    }
    let Some(pattern) = constant_rule_pattern(body) else {
        return false;
    };
    if COMPOSER_NAMES.iter().any(|name| pattern.contains(name)) {
        return false;
    }
    !lexicals.iter().any(|name| {
        let bare = name.trim_start_matches(['$', '@', '%', '&']);
        !bare.is_empty() && pattern.contains(bare)
    })
}

impl Interpreter {
    /// Whether `role`'s rules may be shared at all: it has no parametric
    /// candidate, and its body declares no lexical rule (`my token`), which
    /// its other rules would reach through the composer's scope.
    // Cost: O(c + o), c = the role's candidates, o = its body ops.
    fn role_rules_shareable(&self, role: &str, ops: &[DeferredBodyOp]) -> bool {
        let parametric = self
            .types
            .registry()
            .role_candidates
            .get(role)
            .is_some_and(|cands| cands.iter().any(|c| !c.type_params.is_empty()));
        !parametric
            && !ops.iter().any(|op| {
                matches!(
                    &op.raw,
                    Stmt::TokenDecl { is_my: true, .. } | Stmt::RuleDecl { is_my: true, .. }
                )
            })
    }

    /// Register `ancestor`'s shared rules once, under `ancestor`, and record
    /// that `composer` reaches them (D2). Returns the ops `composer`'s
    /// composition still runs (everything else of the body, copied rules
    /// included), or `None` when that is all of `ops`. On an error the composition's memo key `compose_key` is
    /// taken back, so the composition stays retryable.
    // Cost: O(o * p), o = the body's ops, p = a pattern's length (D1's check);
    // the first composition also registers the shared rules.
    pub(crate) fn share_ancestor_role_rules(
        &mut self,
        ancestor: &str,
        composer: &str,
        ops: &[DeferredBodyOp],
        decl_file: Option<&str>,
        compose_key: &str,
    ) -> Result<Option<Vec<DeferredBodyOp>>, RuntimeError> {
        if !role_rule_share_enabled()
            || ancestor == composer
            || !ops
                .iter()
                .any(|op| op.kind == DeferredBodyOpKind::TokenRule)
            || !self.role_rules_shareable(ancestor, ops)
        {
            return Ok(None);
        }
        let mut lexicals: HashSet<String> = HashSet::new();
        crate::runtime::registration_class_augment::collect_role_body_declared_names(
            ops,
            &mut lexicals,
        );
        let (shared, rest): (Vec<DeferredBodyOp>, Vec<DeferredBodyOp>) =
            ops.iter().cloned().partition(|op| {
                op.kind == DeferredBodyOpKind::TokenRule && shareable_rule_op(op, &lexicals)
            });
        if shared.is_empty() {
            return Ok(None);
        }
        let key = format!("shared-rules:{ancestor}");
        if !self.types.registry().composed_role_bodies.contains(&key)
            && self
                .types
                .registry_mut()
                .composed_role_bodies
                .insert(key.clone())
        {
            let saved_constants = self.save_role_body_constant_bindings(&shared);
            let result = self.run_role_body_for_composition(ancestor, ancestor, &shared, decl_file);
            self.restore_role_body_constant_bindings(saved_constants);
            if let Err(err) = result {
                let mut registry = self.types.registry_mut();
                registry.composed_role_bodies.remove(&key);
                registry.composed_role_bodies.remove(compose_key);
                return Err(err);
            }
        }
        let composer_sym = Symbol::intern(composer);
        if note_composed_rule_role(composer_sym, Symbol::intern(ancestor)) {
            // The composer's resolution reaches new rules: drop what was
            // memoized about it, as registering copies did.
            crate::runtime::regex_parse::TOKEN_DEFS_GEN.fetch_add(1, Ordering::Relaxed);
            crate::runtime::token_scope_stamps::note_scope_changed(composer_sym);
        }
        Ok(Some(rest))
    }
}

impl crate::runtime::type_state::TypeState {
    /// The scopes a rule lookup from `pkg` walks: its MRO, each scope followed
    /// by the roles whose shared rules it reaches (D3).
    // Cost: O(m * r), m = the MRO's length, r = roles per scope.
    pub(crate) fn rule_scopes(&self, pkg: &str) -> Vec<String> {
        expand_rule_scope_names(self.mro_readonly(pkg))
    }
}
