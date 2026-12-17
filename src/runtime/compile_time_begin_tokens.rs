//! The `token`s, `rule`s and `regex`es of the scopes around a program's
//! nested parse-time `BEGIN` (#20166): a regex in its body may call one as a
//! subrule, so the loader declares each again at the head of the body, and
//! takes what the run registered out of the routine tables after it, as it
//! takes the scope's `sub`s out (`restore_scope_routines`).

use super::*;
use crate::ast::Stmt;

/// The rule-table entries of the tokens a run declares, as they were ahead
/// of it, to put back with [`crate::runtime::type_state::TypeState::restore_begin_tokens`].
pub(super) struct BeginTokensSnapshot(Vec<(Symbol, Option<Vec<std::sync::Arc<FunctionDef>>>)>);

impl Interpreter {
    /// `begin` with the lexical `pragmas` of its scopes repeated at the head
    /// of its body, then the scope tokens the loader can declare again (what
    /// their patterns read of the scope, the closed analysis binds as the
    /// body's own reads), each outermost scope first, so the innermost
    /// declaration of a name is the one the run sees. The body's block
    /// restores what a pragma switched on when it exits, as the prologue's
    /// lifted block does. `None` when there is nothing to put ahead of the
    /// body, or `begin` is not a statement-form phaser.
    // Cost: O(t * p + n + g), t = `tokens`, p = the length of a pattern, n =
    // the body's statements, g = `pragmas`.
    pub(super) fn begin_with_scope_tokens(begin: &Stmt, pragmas: &[Stmt], tokens: &[(String, Stmt)]) -> Option<Stmt> {
        let decls: Vec<Stmt> = pragmas
            .iter()
            .cloned()
            .chain(
                tokens
                    .iter()
                    .filter_map(|(_, decl)| crate::runtime::begin_prologue::closed_scope_token(decl)),
            )
            .collect();
        if decls.is_empty() {
            return None;
        }
        let mut begin = begin.clone();
        let Stmt::Phaser { body, bare, .. } = &mut begin else {
            return None;
        };
        // A pragma needs the block that restores it: a bare one's body gets
        // its own (the caller keeps one that declares into its scope).
        if !pragmas.is_empty() {
            *bare = false;
        }
        body.splice(0..0, decls);
        Some(begin)
    }

    /// The names of the scope tokens [`Self::begin_with_scope_tokens`]
    /// declares again.
    // Cost: O(t * p), as above.
    pub(super) fn redeclared_scope_tokens(tokens: &[(String, Stmt)]) -> Vec<String> {
        tokens
            .iter()
            .filter(|(_, decl)| crate::runtime::begin_prologue::closed_scope_token(decl).is_some())
            .map(|(name, _)| name.clone())
            .collect()
    }

    /// The rule-table entries of the `token`s, `rule`s and `regex`es the
    /// statements of `body` declare in the current package, ahead of the run
    /// that registers them; `None` when it declares none.
    // Cost: O(n), n = the body's statements.
    pub(super) fn snapshot_begin_tokens(&self, body: &[Stmt]) -> Option<BeginTokensSnapshot> {
        let package = self.current_package();
        let entries: Vec<_> = body
            .iter()
            .filter_map(|stmt| match stmt {
                Stmt::TokenDecl { name, .. } | Stmt::RuleDecl { name, .. } => {
                    let key = super::dispatch_key::qualified_intern(&package, &name.resolve());
                    Some((key, self.types.routines().token_defs.get(&key).cloned()))
                }
                _ => None,
            })
            .collect();
        (!entries.is_empty()).then_some(BeginTokensSnapshot(entries))
    }

}

impl crate::runtime::type_state::TypeState {
    /// Put back the rule-table entries `snapshot` holds: what the run's
    /// `token` declarations registered is lexical to the `BEGIN`'s block and
    /// the scopes around it, and the unit does not see it. Only a
    /// declaration in an unpublished package (`GLOBAL`) is taken
    /// (`publish_world_token`), so the tables are all there is to undo.
    // Cost: O(k) plus the cache invalidations of a rule-table change,
    // k = the entries.
    pub(super) fn restore_begin_tokens(&mut self, snapshot: BeginTokensSnapshot) {
        {
            let mut routines = self.routines_mut();
            let token_defs = std::sync::Arc::make_mut(&mut routines.deref_mut_tables().token_defs);
            for (key, previous) in snapshot.0 {
                match previous {
                    Some(previous) => {
                        token_defs.insert(key, previous);
                    }
                    None => {
                        token_defs.remove(&key);
                    }
                }
            }
        }
        crate::runtime::regex_parse::TOKEN_DEFS_GEN.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        self.registry_mut().bump_method_generation();
    }
}
