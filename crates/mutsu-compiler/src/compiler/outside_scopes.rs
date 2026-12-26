//! The scopes around the unit of an `EVAL`, which is compiled apart from them,
//! at run time (#23597).
//!
//! `OUTER::` in such code counts those scopes too. The chunk around it carries
//! their names ([`OutsideScope`]), and the compiler of the code puts them back
//! in front of its own chain.

use super::{Compiler, lex_scope};
use crate::ast::{Expr, Stmt};
use crate::opcode::OutsideScope;
use std::rc::Rc;

impl Compiler {
    /// The scopes around this point, outermost first.
    // Cost: O(n log n + n * s), n = names they declare, s = scopes.
    pub(super) fn outside_scopes_here(&self) -> Vec<OutsideScope> {
        let chain = self.full_scope_chain();
        let own = self.enclosing_scopes.len();
        let slot = |scope: usize, name: &str| {
            (scope >= own)
                .then(|| lex_scope::slot_at_index(&chain, &self.local_map, name, scope))
                .flatten()
        };
        chain
            .iter()
            .enumerate()
            .map(|(scope, frame)| {
                let mut names: Vec<_> = frame
                    .keys()
                    .map(|name| (name.clone(), slot(scope, name)))
                    .collect();
                // The names come out of a hash map, and a precompiled unit must
                // be the same in every process.
                names.sort_unstable();
                OutsideScope {
                    names,
                    no_block: frame.no_block,
                    type_body: frame.type_body.clone(),
                }
            })
            .collect()
    }

    /// Capture each variable of a frame around this one that a nearer scope
    /// hides here: an `EVAL` may name any of them.
    // Cost: O(n * s), n = names declared around this point, s = scopes.
    pub(super) fn capture_hidden_names(&mut self) {
        let chain = self.full_scope_chain();
        let mut hidden: Vec<(usize, String)> = Vec::new();
        for (scope, frame) in self.enclosing_scopes.iter().enumerate() {
            for name in frame.keys() {
                if !name.starts_with('&')
                    && crate::env::is_plain_user_lexical(name)
                    && chain[scope + 1..]
                        .iter()
                        .any(|nearer| nearer.contains_key(name))
                {
                    hidden.push((scope, name.clone()));
                }
            }
        }
        hidden.sort_unstable();
        for (scope, name) in hidden {
            self.capture_outer_name(&name, scope);
        }
    }

    /// Whether `stmts` name a scope around them (`OUTER::` and the like).
    // Cost: O(n), n = size of the tree.
    pub fn names_outer_scope(stmts: &[Stmt]) -> bool {
        super::outer_ref::names_outer_scope(stmts)
    }

    /// Compile what follows as code written in `scopes`. The compiler's own
    /// base scope is no block when `wrapped`.
    // Cost: O(n), n = names they declare.
    pub fn seed_outside_scopes(&mut self, scopes: &[OutsideScope], wrapped: bool) {
        if scopes.is_empty() {
            return;
        }
        self.enclosing_scopes = scopes
            .iter()
            .map(|scope| {
                let mut frame: lex_scope::ScopeFrame = scope
                    .names
                    .iter()
                    .map(|(name, _)| (name.clone(), None))
                    .collect();
                frame.no_block = scope.no_block;
                frame.type_body.clone_from(&scope.type_body);
                Rc::new(frame)
            })
            .collect();
        self.enclosing_unit_root = self.enclosing_scopes.len() + self.unit_root_scope;
        if wrapped && let Some(base) = self.local_scopes.first_mut() {
            Rc::make_mut(base).no_block = true;
        }
    }

    /// Read the plain variable `name` when `OUTER::` at `depth` names it and
    /// it is declared around this unit, an `EVAL`'s. Returns `false` (nothing
    /// emitted) otherwise.
    // Cost: O(s), s = scopes in the chain.
    pub(super) fn try_emit_visible_outer_read(&mut self, name: &str, depth: usize) -> bool {
        let chain = self.full_scope_chain();
        if name.starts_with('&')
            || !crate::env::is_plain_user_lexical(name)
            || chain
                .len()
                .checked_sub(depth + 1)
                .is_none_or(|scope| scope >= self.enclosing_unit_root)
            || !lex_scope::outer_is_visible_binding(&chain, name, depth)
        {
            return false;
        }
        let read = match name.as_bytes().first() {
            Some(b'@') => Expr::ArrayVar(name[1..].to_string()),
            Some(b'%') => Expr::HashVar(name[1..].to_string()),
            _ => Expr::Var(name.to_string()),
        };
        self.compile_expr(&read);
        true
    }
}
