//! The routines of the scopes around a nested parse-time `BEGIN`: the `sub`s
//! and `token`s it installs for its run (#20166).

use super::begin_scope_vars::BeginScopeVars;
use super::*;

/// Note the `token`, `rule` or `regex` `stmt` declares, a finished statement
/// of the scope `vars` belongs to.
// Cost: O(1).
pub(super) fn note_scope_token(vars: &mut BeginScopeVars, stmt: &Stmt) {
    if let Stmt::TokenDecl { name, .. } | Stmt::RuleDecl { name, .. } = stmt {
        vars.tokens.push((name.resolve().to_string(), stmt.clone()));
    }
}

/// The `token`s, `rule`s and `regex`es the scopes inside the unit's top
/// level declared before the parse position, outermost scope first, each
/// with its declaration: a nested `BEGIN`'s regex may call one as a
/// subrule, which the loader installs for its run.
// Cost: O(t), t = the token declarations of the open nested scopes.
pub(super) fn scope_tokens() -> Vec<(String, Stmt)> {
    SCOPES.with(|scopes| {
        scopes
            .borrow()
            .iter()
            .skip(1)
            .flat_map(|scope| scope.begin_scope_vars.tokens.iter().cloned())
            .collect()
    })
}

/// The `sub`s the scopes inside the unit's top level declared before the
/// parse position, each the innermost binding of its name: a name a nearer
/// scope binds otherwise (a `multi`, a type, a term) is left out. A nested
/// parse-time `BEGIN` that calls one installs it for its run (#20166).
// Cost: O(n), n = names the open nested scopes bind.
pub(in crate::parser) fn scope_subs_snapshot() -> Vec<(String, Stmt, Vec<String>)> {
    SCOPES.with(|scopes| {
        let scopes = scopes.borrow();
        let mut seen = rustc_hash::FxHashSet::default();
        let mut out = Vec::new();
        let bound = super::begin_scope_vars::bound_vars(&scopes);
        for (depth, scope) in scopes.iter().enumerate().skip(1).rev() {
            for (name, decl) in scope.begin_scope_vars.subs.iter().rev() {
                if seen.insert(name.clone()) {
                    out.push((name.clone(), decl.clone(), visible_at(&bound, depth)));
                }
            }
            for name in scope.bound_names() {
                seen.insert(name.clone());
            }
            for (name, _) in &scope.begin_scope_vars.types {
                seen.insert(name.clone());
            }
        }
        out
    })
}

/// The variables of the scopes inside the unit's top level a routine of the
/// scope at `depth` sees as the innermost open scope (the `BEGIN`'s) does:
/// bound at or outside its scope, and by no scope between it and the `BEGIN`.
// Cost: O(v^2), v = variables and parameters of the open scopes.
pub(super) fn visible_at(bound: &[Vec<&String>], depth: usize) -> Vec<String> {
    bound[1..=depth]
        .iter()
        .flatten()
        .filter(|var| {
            !bound[depth + 1..]
                .iter()
                .flatten()
                .any(|inner| inner == *var)
        })
        .map(|var| (*var).clone())
        .collect()
}
