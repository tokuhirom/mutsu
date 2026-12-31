//! How long a `state` variable of a phaser's own block lives (#24982).
//!
//! A block's `state` starts afresh with each clone of the block. rakudo clones
//! the block of a `LEAVE`, `KEEP`, `UNDO`, `PRE` or `POST` each time it runs,
//! that of a loop's `NEXT` once per loop, and that of an `ENTER` never. The
//! first are compiled as any nested block, which resets its variables on entry.
//! The variables of the other two carry a [`StateSite`]: their block does not
//! reset them, and all copies of one `NEXT` body share them.
//!
//! A phaser written over a bare statement has no block: its `state` variables
//! belong to the scope around it.

use super::*;
use crate::ast::DoBlockOrigin;
use crate::ast::var_marks::{StateSite, VarMarks};
use crate::ast_visit::{VisitMut, walk_expr_mut, walk_stmt_mut};

impl Compiler {
    /// Where the block of a phaser starts in its source, `u32::MAX` for one
    /// nobody wrote.
    // Cost: O(1).
    pub(super) fn phaser_block_start(spans: Option<&crate::ast::parsed::BlockSpans>) -> u32 {
        spans.map_or(u32::MAX, |spans| spans.span.from)
    }

    /// The statements of `body`, the body of an `ENTER` (`per_loop` unset) or
    /// of a loop's `NEXT` (`per_loop` set). Its block's own `state` variables
    /// are marked, and a `once` in it becomes one. `at` is where the block starts
    /// ([`Self::phaser_block_start`]).
    // Cost: O(n), n = size of `body`.
    pub(super) fn mark_phaser_state(
        &mut self,
        body: &[Stmt],
        bare: bool,
        per_loop: bool,
        at: u32,
    ) -> Vec<Stmt> {
        let mut body = body.to_vec();
        if bare {
            return body;
        }
        // An `ENTER` written as a term assigns its block's value to a slot
        // (`prefix_phaser_decls::enter_ahead`).
        let (own, is_term) = match body.as_mut_slice() {
            [
                Stmt::Assign {
                    expr:
                        Expr::DoBlock {
                            body,
                            origin: DoBlockOrigin::SourceBlock,
                            ..
                        },
                    op: AssignOp::Bind,
                    ..
                },
            ] => (body, true),
            _ => (&mut body, false),
        };
        if Self::stmts_declare_state(own) {
            // The phaser of a term was not written as a statement, but the first
            // statement of its block says where it is.
            let at = if at == u32::MAX {
                own.iter()
                    .find_map(|stmt| match stmt {
                        Stmt::SetLine(_, span) => Some(span.from),
                        _ => None,
                    })
                    .unwrap_or(at)
            } else {
                at
            };
            let mut marker = MarkSites {
                next: &mut self.tmp_counter,
                per_loop,
                guarded: false,
                at,
                renamed: Vec::new(),
            };
            for stmt in own.iter_mut() {
                marker.visit_stmt_mut(stmt);
            }
            let renamed = marker.renamed;
            if !renamed.is_empty() {
                RenameAnonymous(&renamed).visit_stmts_mut(own);
            }
        }
        // An `ENTER` runs before the statements around it: a variable of its
        // block that shares its name with one of theirs is gone when it ends,
        // as that of a `do` block is.
        if !per_loop && !is_term && Self::declares_own_variable(&body) {
            return vec![Stmt::Expr(Expr::DoBlock {
                body,
                label: None,
                origin: DoBlockOrigin::SourceBlock,
            })];
        }
        body
    }

    /// Whether a block with the statements `body` declares a `my` or `state`
    /// variable at its own level.
    // Cost: O(s), s = statements of `body`.
    // ast-walkers: allow -- asks about one scope level: only the wrappers that
    // open no scope are entered, never an expression or a nested block.
    fn declares_own_variable(body: &[Stmt]) -> bool {
        body.iter().any(|stmt| match stmt {
            Stmt::VarDecl { is_our, .. } => !is_our,
            Stmt::SyntheticBlock(inner)
            | Stmt::GroupDecl(inner)
            | Stmt::DestructureGroup(inner) => Self::declares_own_variable(inner),
            _ => false,
        })
    }

    /// Start the `state` variables of a phaser's block afresh each time it
    /// runs; the marked ones are left alone.
    // Cost: O(n), n = size of `body`.
    pub(super) fn emit_phaser_state_reset(&mut self, body: &[Stmt], bare: bool) -> Option<usize> {
        (!bare)
            .then(|| self.emit_nested_block_state_reset(body))
            .flatten()
    }

    /// The slot of the variable `name` declared here. That of a marked `state`
    /// variable is its own: a phaser that runs again finds the variable in it,
    /// where a variable of the same name around it must not have been.
    /// One that a statement modifier guards outlives the modifier's scope and
    /// takes its slot as any other declaration does.
    // Cost: O(d), d = enclosing scopes.
    pub(super) fn declare_marked_local(&mut self, name: &str, marks: &VarMarks) -> u32 {
        if marks.state_site.is_none_or(|site| site.guarded)
            || self
                .local_scopes
                .iter()
                .any(|scope| scope.contains_key(name))
        {
            return self.declare_local(name);
        }
        let sibling = self.local_map.remove(name);
        let slot = self.declare_local(name);
        if let Some(scope) = self.local_scopes.last_mut().map(std::rc::Rc::make_mut) {
            // `u32::MAX`: the name has no slot after this scope.
            scope.insert(name.to_string(), Some(sibling.unwrap_or(u32::MAX)));
        }
        slot
    }

    /// The slot of the `state` variable `name` declared here: never that of a
    /// variable of an ended sibling block, whose stores would reach the state
    /// store.
    // Cost: O(d), d = enclosing scopes.
    pub(super) fn declare_state_local(&mut self, name: &str, marks: &VarMarks) -> u32 {
        let in_scope = self
            .local_scopes
            .iter()
            .any(|scope| scope.contains_key(name));
        if !in_scope && let Some(sibling) = self.local_map.remove(name) {
            // A later `my` of a sibling block goes on in that slot.
            self.slots_before_state
                .entry(name.to_string())
                .or_insert(sibling);
        }
        self.declare_marked_local(name, marks)
    }

    /// Compile a body again that `origin` was compiled from: its `state` variables
    /// keep their keys, so a block that `.map` runs and a call of the same block
    /// have them in common.
    // Cost: O(s), s = `state` variables of `origin`.
    pub fn seed_state_keys_from(&mut self, origin: &CompiledCode) {
        self.origin_state_keys = origin
            .state_locals
            .iter()
            .map(|(slot, key)| (origin.locals[*slot].clone(), *key))
            .collect();
    }

    /// The key of the `state` variable `name` declared at op `offset`.
    // Cost: O(p + n + s), p = length of the package's name, n = that of `name`,
    // s = the variables of `seed_state_keys_from`.
    pub(super) fn state_var_key(&mut self, name: &str, marks: &VarMarks, offset: usize) -> Symbol {
        if let Some(at) = self.origin_state_keys.iter().position(|(n, _)| n == name) {
            return self.origin_state_keys.remove(at).1;
        }
        match marks.state_site {
            None => super::compile_session::state_key(
                &self.current_package,
                name,
                offset,
                marks.declared_at,
            ),
            Some(site) => {
                super::compile_session::phaser_state_key(&self.current_package, name, site)
            }
        }
    }
}

/// Marks the `state` variables at the walked block's own level.
struct MarkSites<'a> {
    next: &'a mut usize,
    per_loop: bool,
    /// Whether the walk is under a statement modifier.
    guarded: bool,
    /// Where the phaser's block starts.
    at: u32,
    /// The bare `$` of an `ENTER` that the parser named as one that starts
    /// afresh with each call, and the name of one that does not.
    renamed: Vec<(String, String)>,
}

/// Gives anonymous scalars the names of `MarkSites::renamed`.
struct RenameAnonymous<'a>(&'a [(String, String)]);

impl RenameAnonymous<'_> {
    // Cost: O(r), r = renamed variables.
    fn rename(&self, name: &mut String) {
        if let Some((_, new)) = self.0.iter().find(|(old, _)| old == name) {
            name.clone_from(new);
        }
    }
}

impl VisitMut for RenameAnonymous<'_> {
    // ast-walkers: allow -- a visitor hook that leaves the walk to
    // `walk_stmt_mut`; it shares its name with the walker of `MarkSites`.
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if let Stmt::VarDecl { name, .. } | Stmt::Assign { name, .. } = stmt {
            self.rename(name);
        }
        walk_stmt_mut(self, stmt);
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if let Expr::Var(name) | Expr::AssignExpr { name, .. } = expr {
            self.rename(name);
        }
        walk_expr_mut(self, expr);
    }
}

impl MarkSites<'_> {
    // Cost: O(1).
    fn site(&mut self) -> StateSite {
        let id = *self.next as u32;
        *self.next += 1;
        StateSite {
            id,
            per_loop: self.per_loop,
            guarded: self.guarded,
            at: self.at,
        }
    }
}

impl VisitMut for MarkSites<'_> {
    // A nested statement list is a block with `state` variables of its own.
    fn visit_stmts_mut(&mut self, _: &mut Vec<Stmt>) {}

    // ast-walkers: allow -- `visit_stmts_mut` stops the walk at nested statement
    // lists, so the wrappers that open no scope are entered here.
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        match stmt {
            Stmt::VarDecl {
                name,
                is_state: true,
                marks,
                ..
            } => {
                marks.state_site = Some(self.site());
                if !self.per_loop
                    && let Some(new) = crate::ast::anon_state::across_calls(name)
                {
                    self.renamed.push((name.clone(), new));
                }
            }
            // Neither opens a scope.
            Stmt::SyntheticBlock(body) | Stmt::GroupDecl(body) | Stmt::DestructureGroup(body) => {
                for stmt in body {
                    self.visit_stmt_mut(stmt);
                }
            }
            Stmt::If {
                then_branch: body,
                is_statement_modifier: true,
                ..
            } => {
                let outer = std::mem::replace(&mut self.guarded, true);
                for stmt in body {
                    self.visit_stmt_mut(stmt);
                }
                self.guarded = outer;
            }
            _ => {}
        }
        walk_stmt_mut(self, stmt);
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        let Expr::Once { body } = expr else {
            return walk_expr_mut(self, expr);
        };
        // `once EXPR` is `state $once = do EXPR` under a name of its own.
        let site = self.site();
        let value = Expr::DoBlock {
            body: super::sunk_tail::valued_loop(body).unwrap_or_else(|| std::mem::take(body)),
            label: None,
            origin: DoBlockOrigin::Desugar,
        };
        *expr = Expr::DoStmt(Box::new(Stmt::VarDecl {
            name: format!("__mutsu_once_{}", site.id),
            anonymous: true,
            expr: value,
            type_constraint: None,
            is_state: true,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: true,
            constant: None,
            bind: None,
            marks: VarMarks {
                state_site: Some(site),
                ..Default::default()
            },
            where_constraint: None,
        }));
    }
}
