//! The `ENTER`-expression hoist of phaser lowering, on the AST visitors
//! (ADR-10499): a probe for an `ENTER` expression embedded in a body's
//! statements, and the extraction of each one to a temp. Both stop at the
//! same frame boundary: an `ENTER` in a closure, a loop body, a phaser body or
//! a nested routine runs on entry to *that*.

use crate::ast::{Expr, PhaserKind, Stmt};
use crate::ast_visit::{Visit, VisitMut, walk_expr, walk_expr_mut, walk_stmt, walk_stmt_mut};

/// True when a statement of `stmts` embeds an `ENTER` expression.
// Cost: O(n), n = size of `stmts`' subtree.
pub(super) fn stmts_have_enter_expr(stmts: &[Stmt]) -> bool {
    let mut probe = EnterProbe(false);
    for s in stmts {
        probe.visit_stmt(s);
    }
    probe.0
}

/// Finds an `ENTER` expression that runs on entry to the block being
/// compiled: one in a closure or a nested routine runs on entry to *that*.
struct EnterProbe(bool);

impl<'ast> Visit<'ast> for EnterProbe {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.0 && !is_own_frame_stmt(stmt) {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.0 {
            return;
        }
        match expr {
            Expr::PhaserExpr {
                kind: PhaserKind::Enter,
                ..
            } => self.0 = true,
            e if is_own_frame_expr(e) => {}
            _ => walk_expr(self, expr),
        }
    }
}

/// Take every `ENTER` expression embedded in the statements of `stmts` that
/// `pick` selects out to a temp, returning `[(temp name, phaser body)]`. The
/// temps are `__mutsu_enter_expr_N` in walk order.
// Cost: O(n), n = size of `stmts`' subtree.
pub(super) fn extract_enter_exprs(
    stmts: &mut [Stmt],
    pick: impl Fn(&Stmt) -> bool,
) -> Vec<(String, Vec<Stmt>)> {
    let mut x = EnterExtract {
        extracted: Vec::new(),
    };
    for s in stmts.iter_mut().filter(|s| pick(s)) {
        x.visit_stmt_mut(s);
    }
    x.extracted
}

struct EnterExtract {
    extracted: Vec<(String, Vec<Stmt>)>,
}

impl VisitMut for EnterExtract {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if !is_own_frame_stmt(stmt) {
            walk_stmt_mut(self, stmt);
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        match expr {
            Expr::PhaserExpr {
                kind: PhaserKind::Enter,
                body,
            } => {
                let tmp = format!("__mutsu_enter_expr_{}", self.extracted.len());
                self.extracted.push((tmp.clone(), std::mem::take(body)));
                *expr = Expr::Var(tmp);
            }
            e if is_own_frame_expr(e) => {}
            _ => walk_expr_mut(self, expr),
        }
    }
}

/// True when a statement of `stmts` embeds a `FIRST` phaser written as a
/// term (`@r.push: (FIRST { 1 })`), outside any nested frame.
// Cost: O(n), n = size of `stmts`' subtree.
pub(super) fn stmts_have_first_expr(stmts: &[Stmt]) -> bool {
    let mut probe = FirstProbe(false);
    for s in stmts {
        probe.visit_stmt(s);
    }
    probe.0
}

struct FirstProbe(bool);

impl<'ast> Visit<'ast> for FirstProbe {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.0 || is_own_frame_stmt(stmt) {
            return;
        }
        match same_block_stmts(stmt) {
            Some(stmts) => stmts.into_iter().for_each(|s| self.visit_stmt(s)),
            None => walk_stmt(self, stmt),
        }
    }

    // A nested statement list is a block of its own, whose `FIRST` runs on
    // every entry to it.
    fn visit_stmts(&mut self, _: &'ast [Stmt]) {}

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.0 {
            return;
        }
        match expr {
            e if first_term_body(e).is_some() => self.0 = true,
            e if is_own_frame_expr(e) || is_do_block(e) => {}
            _ => walk_expr(self, expr),
        }
    }
}

/// Take every `FIRST` term embedded in `stmts` out to a temp named
/// `<prefix><N>`, returning `[(temp name, phaser body)]`. Rakudo runs the
/// phaser once, on the loop's first iteration, and the term reads the value
/// it produced on every iteration (#22971).
// Cost: O(n), n = size of `stmts`' subtree.
pub(super) fn extract_first_exprs(stmts: &mut [Stmt], prefix: &str) -> Vec<(String, Vec<Stmt>)> {
    let mut x = FirstExtract {
        prefix: prefix.to_string(),
        extracted: Vec::new(),
    };
    for s in stmts.iter_mut() {
        x.visit_stmt_mut(s);
    }
    x.extracted
}

struct FirstExtract {
    prefix: String,
    extracted: Vec<(String, Vec<Stmt>)>,
}

impl VisitMut for FirstExtract {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if is_own_frame_stmt(stmt) {
            return;
        }
        match same_block_stmts_mut(stmt) {
            Some(stmts) => stmts.into_iter().for_each(|s| self.visit_stmt_mut(s)),
            None => walk_stmt_mut(self, stmt),
        }
    }

    fn visit_stmts_mut(&mut self, _: &mut Vec<Stmt>) {}

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if let Some(body) = first_term_body_mut(expr) {
            let tmp = format!("{}{}", self.prefix, self.extracted.len());
            let body = std::mem::take(body);
            self.extracted.push((tmp.clone(), body));
            *expr = Expr::Var(tmp);
            return;
        }
        if is_own_frame_expr(expr) || is_do_block(expr) {
            return;
        }
        walk_expr_mut(self, expr);
    }
}

/// The statements of a statement that opens no block: a parser desugaring
/// or a statement modifier's `if`.
fn same_block_stmts(stmt: &Stmt) -> Option<Vec<&Stmt>> {
    match stmt {
        crate::ast::sequence!(body) => Some(body.iter().collect()),
        Stmt::If {
            then_branch,
            else_branch,
            is_statement_modifier: true,
            ..
        } => Some(then_branch.iter().chain(else_branch).collect()),
        _ => None,
    }
}

fn same_block_stmts_mut(stmt: &mut Stmt) -> Option<Vec<&mut Stmt>> {
    match stmt {
        crate::ast::sequence!(body) => Some(body.iter_mut().collect()),
        Stmt::If {
            then_branch,
            else_branch,
            is_statement_modifier: true,
            ..
        } => Some(
            then_branch
                .iter_mut()
                .chain(else_branch.iter_mut())
                .collect(),
        ),
        _ => None,
    }
}

/// The body of a `FIRST` phaser written as a term: the parser keeps the
/// phaser statement itself (`Expr::DoStmt(Stmt::Phaser { .. })`).
fn first_term_body(expr: &Expr) -> Option<&Vec<Stmt>> {
    match expr {
        Expr::DoStmt(stmt) => match stmt.as_ref() {
            Stmt::Phaser {
                kind: PhaserKind::First,
                body,
                ..
            } => Some(body),
            _ => None,
        },
        _ => None,
    }
}

fn first_term_body_mut(expr: &mut Expr) -> Option<&mut Vec<Stmt>> {
    match expr {
        Expr::DoStmt(stmt) => match stmt.as_mut() {
            Stmt::Phaser {
                kind: PhaserKind::First,
                body,
                ..
            } => Some(body),
            _ => None,
        },
        _ => None,
    }
}

/// A `do { }` with real braces is a block of its own, whose `FIRST` runs on
/// every entry.
fn is_do_block(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::DoBlock {
            origin: crate::ast::DoBlockOrigin::SourceBlock,
            ..
        }
    )
}

/// A statement whose body runs on entry to its own frame, not this one's.
///
/// An exit phaser (`LEAVE`/`KEEP`/`UNDO`) is not one: rakudo runs an `ENTER`
/// written inside it on entry to the enclosing block, which is what makes
/// `LEAVE take now - ENTER now` measure the block (Benchmark's timer). Its
/// `ENTER` is hoisted to the block's entry like any other.
fn is_own_frame_stmt(stmt: &Stmt) -> bool {
    if let Stmt::Phaser { kind, .. } = stmt {
        return !matches!(
            kind,
            PhaserKind::Leave | PhaserKind::Keep | PhaserKind::Undo
        );
    }
    matches!(
        stmt,
        Stmt::SubDecl { .. }
            | Stmt::MethodDecl { .. }
            | Stmt::ProtoDecl { .. }
            | Stmt::TokenDecl { .. }
            | Stmt::RuleDecl { .. }
            | Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::Package { .. }
            | Stmt::AugmentClass { .. }
            | Stmt::For { .. }
            | Stmt::While { .. }
            | Stmt::Loop { .. }
            | Stmt::Whenever { .. }
    )
}

/// An expression whose body runs on entry to its own frame.
fn is_own_frame_expr(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. }
            | Expr::Gather(_)
            | Expr::Block(_)
            | Expr::PhaserExpr { .. }
    )
}

impl super::Compiler {
    /// `state $name = <the phaser body's value>`: what a `FIRST` term outside
    /// a loop lowers to (#22971).
    // Cost: O(n), n = size of the phaser body.
    pub(super) fn first_term_state_decl(name: String, body: &[Stmt]) -> Stmt {
        Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name,
            expr: first_body_value(body),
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
            where_constraint: None,
        }
    }
}

/// The value of a `FIRST` phaser's body, as one expression.
// Cost: O(n), n = size of the body.
pub(super) fn first_body_value(body: &[Stmt]) -> Expr {
    let body: Vec<Stmt> = body
        .iter()
        .filter(|s| !matches!(s, Stmt::SetLine(..)))
        .cloned()
        .collect();
    match body.as_slice() {
        [Stmt::Expr(e)] => e.clone(),
        // A declaration stays in the enclosing scope (`FIRST my $x = 5`);
        // any other statement is run as a block for its value (`FIRST say 1`
        // is `True`).
        [stmt @ Stmt::VarDecl { .. }] => Expr::DoStmt(Box::new(stmt.clone())),
        _ => Expr::DoBlock {
            body,
            label: None,
            origin: crate::ast::DoBlockOrigin::SourceBlock,
        },
    }
}
