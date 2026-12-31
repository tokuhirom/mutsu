//! The last statement of a block whose value nobody takes is sunk like every
//! other statement: a lazy `Seq` runs, an unhandled `Failure` throws and a
//! user's `sink` method is called (#24766).
//!
//! A `given`/`when`/`default` nets its clause's value on the stack (ADR-0052),
//! and the body of a `gather` or of a `whenever`'s `LAST` is a closure that
//! answers one. Where that value is dropped, the block gets a `Nil` after a
//! last statement whose value sinking can show, so that the statement is
//! compiled as one in sink context.

use super::Compiler;
use crate::ast::{
    AssignOp, DoBlockOrigin, Expr, Literal, PhaserKind, Stmt, TailSkip, last_value_stmt,
    last_value_stmt_index,
};
use crate::token_kind::TokenKind;

/// `body` with its value sunk, or `None` when it is as it should be: it ends in
/// a statement whose value has nothing to sink.
// Cost: O(n), n = size of `body` when it changes, else its clauses.
// ast-walkers: allow -- a rewrite of the statements that answer the block's value
pub fn sunk_body(body: &[Stmt]) -> Option<Vec<Stmt>> {
    if phasers_read_value(body) {
        return None;
    }
    let clauses: Vec<Option<Stmt>> = body.iter().map(sunk_clause).collect();
    let sinks_tail = last_value_stmt(body, TailSkip::Markers).is_some_and(value_may_sink);
    if !sinks_tail && clauses.iter().all(Option::is_none) {
        return None;
    }
    let mut sunk: Vec<Stmt> = body
        .iter()
        .zip(clauses)
        .map(|(stmt, clause)| clause.unwrap_or_else(|| stmt.clone()))
        .collect();
    if sinks_tail {
        // The block of a `with` modifier holds a `do if`: as a statement, that
        // `if` sinks what its branch ends in (`/a/ with $x`).
        for stmt in &mut sunk {
            if let Stmt::Expr(Expr::DoStmt(inner)) = stmt
                && matches!(**inner, Stmt::If { .. })
            {
                *stmt = (**inner).clone();
            }
        }
        sunk.push(Stmt::Expr(Expr::Literal(Literal::NIL)));
    }
    Some(sunk)
}

/// `body` with a loop it ends in answering `Nil`, as it does for the `let` of a
/// `gather`'s body, whose value nobody else takes; `None` when it ends in
/// something else.
// Cost: O(n) when it changes, n = size of `body`, else O(s), s = its statements.
pub fn body_after_loop(body: &[Stmt]) -> Option<Vec<Stmt>> {
    let last = last_value_stmt(body, TailSkip::Markers)?;
    if !matches!(
        last,
        Stmt::For { .. } | Stmt::While { .. } | Stmt::Loop { .. }
    ) {
        return None;
    }
    let mut body = body.to_vec();
    body.push(Stmt::Expr(Expr::Literal(Literal::NIL)));
    Some(body)
}

/// Whether a `KEEP`, `UNDO` or `POST` of `body` asks for its value: the block
/// keeps it, and rakudo then drops it unsunk.
// Cost: O(n), n = top-level statements of `body`.
fn phasers_read_value(body: &[Stmt]) -> bool {
    body.iter().any(|stmt| {
        matches!(
            stmt,
            Stmt::Phaser {
                kind: PhaserKind::Keep | PhaserKind::Undo | PhaserKind::Post,
                ..
            }
        )
    })
}

/// The `given` `stmt`, whose value is dropped, with its block sunk; `None` for
/// one that needs no change and for any other statement. The `with` modifier is
/// written as `do given`.
// Cost: as `sunk_body`.
fn sunk_given(stmt: &Stmt) -> Option<Stmt> {
    let stmt = match stmt {
        Stmt::Expr(Expr::DoStmt(inner)) => inner,
        _ => stmt,
    };
    let Stmt::Given { body, .. } = stmt else {
        return None;
    };
    let sunk = sunk_body(body)?;
    let mut stmt = stmt.clone();
    if let Stmt::Given { body, .. } = &mut stmt {
        *body = sunk;
    }
    Some(stmt)
}

/// A `when`/`default` of a block whose value is dropped, wherever it stands: it
/// ends that block with its own value.
// Cost: as `sunk_body`.
// ast-walkers: allow -- a rewrite of the statements that answer the block's value
fn sunk_clause(stmt: &Stmt) -> Option<Stmt> {
    match stmt {
        Stmt::When { body, .. } | Stmt::Default(body) => {
            let sunk = sunk_body(body)?;
            let mut stmt = stmt.clone();
            if let Stmt::When { body, .. } | Stmt::Default(body) = &mut stmt {
                *body = sunk;
            }
            Some(stmt)
        }
        _ => None,
    }
}

/// Whether sinking the value of `stmt` can show: it may be a lazy `Seq`, a
/// `Failure`, an object with a `sink` method or a regex literal, which is
/// matched against `$_` in sink context (`/(\d+)/ given $line; say $0`).
// ast-walkers: allow -- a spine: follows the statement that makes the value
fn value_may_sink(stmt: &Stmt) -> bool {
    let tail_may_sink =
        |body: &[Stmt]| last_value_stmt(body, TailSkip::Markers).is_some_and(value_may_sink);
    match stmt {
        Stmt::Expr(expr) => expr_may_sink(expr),
        // `fail` leaves the routine or the `start` block instead of answering.
        Stmt::Call { name, .. } => *name != crate::sym!("fail"),
        Stmt::If {
            then_branch,
            else_branch,
            ..
        } => tail_may_sink(then_branch) || tail_may_sink(else_branch),
        Stmt::Given { body, .. } => {
            tail_may_sink(body) || body.iter().any(|stmt| sunk_clause(stmt).is_some())
        }
        Stmt::Block(body) => tail_may_sink(body),
        // A loop that ends a block drops what its body answers.
        Stmt::For { body, .. } | Stmt::While { body, .. } | Stmt::Loop { body, .. } => {
            tail_may_sink(body) || body.iter().any(|stmt| sunk_clause(stmt).is_some())
        }
        Stmt::Label { stmt, .. } => value_may_sink(stmt),
        _ => false,
    }
}

// ast-walkers: allow -- a spine: follows the expression that makes the value
fn expr_may_sink(expr: &Expr) -> bool {
    match expr {
        Expr::Grouped(inner) => expr_may_sink(inner),
        Expr::Literal(lit) => lit.as_regex().is_some(),
        Expr::Call { name, .. } => *name != crate::sym!("fail"),
        Expr::PostfixOp { .. } => false,
        // A numeric prefix answers a `Failure` for a text without a number.
        Expr::Unary { op, .. } => matches!(op, TokenKind::Plus | TokenKind::Minus),
        _ => {
            !answers_container(expr)
                && !Compiler::stmt_value_is_bare_container_read(expr)
                && !Compiler::stmt_value_is_assignment(expr)
        }
    }
}

/// The index of the last statement written in a loop body: the phasers laid out
/// after it follow the end of its guard.
// Cost: O(n), n = top-level statements of `body`.
pub(super) fn written_last(body: &[Stmt]) -> Option<usize> {
    let end = body
        .iter()
        .position(|stmt| matches!(stmt, Stmt::LoopExitGuardEnd))
        .unwrap_or(body.len());
    last_value_stmt_index(&body[..end], TailSkip::Markers)
}

/// Whether a phaser stands last in the loop body `body`: the statement before
/// it is sunk, also where the loop ends a routine.
// Cost: O(k), k = trailing markers.
pub(super) fn ends_in_phaser(body: &[Stmt]) -> bool {
    matches!(
        last_value_stmt(body, TailSkip::Markers),
        Some(Stmt::Phaser { .. })
    )
}

/// The `do { ... }` or `start { ... }` `expr`, written as a statement, with the
/// value of its block sunk: nobody takes it, nor holds the promise that would
/// keep it. `None` when the block needs no change and for any other expression.
// Cost: as `sunk_body`.
pub(super) fn sunk_block_term(expr: &Expr) -> Option<Expr> {
    // `try say $_ for @a;`: a `SyntheticBlock` opens no scope, and keeps the
    // loop from being read as the value (`modified_loop`).
    if let Expr::Try { body, catch } = expr
        && let Some(stmt) = modified_loop(body)
    {
        return Some(Expr::Try {
            body: vec![Stmt::SyntheticBlock(vec![stmt.clone()])],
            catch: catch.clone(),
        });
    }
    if let Expr::DoBlock {
        body,
        label,
        origin: origin @ DoBlockOrigin::SourceBlock,
    } = expr
    {
        // A `let` asks for the value the block answers.
        if Compiler::has_let_deep(body) {
            return None;
        }
        return Some(Expr::DoBlock {
            body: sunk_body(body)?,
            label: label.clone(),
            origin: *origin,
        });
    }
    if !Compiler::is_start_call(expr) {
        return None;
    }
    let mut start = expr.clone();
    let Expr::Call { args, .. } = &mut start else {
        return None;
    };
    let [arg] = args.as_mut_slice() else {
        return None;
    };
    let sunk = sunk_body(crate::ast::start_block_body(arg)?.0)?;
    if let Expr::AnonSub { body, .. } | Expr::AnonSubParams { body, .. } = arg {
        *body = sunk;
    }
    Some(start)
}

/// The loop that is the whole operand of a blockless statement prefix
/// (`try 5 for 1..3`, `once 5 while $c`). Its value is the list of what the
/// passes gave, as that of `do 5 for 1..3`.
// Cost: O(1).
pub(super) fn modified_loop(body: &[Stmt]) -> Option<&Stmt> {
    match body {
        [
            stmt @ (Stmt::For {
                is_statement_modifier: true,
                ..
            }
            | Stmt::While {
                is_statement_modifier: true,
                ..
            }),
        ] => Some(stmt),
        _ => None,
    }
}

/// [`modified_loop`] as the body of the prefix, with its value.
// Cost: O(1), O(n) for such a loop, n = its size.
pub(super) fn valued_loop(body: &[Stmt]) -> Option<Vec<Stmt>> {
    let stmt = modified_loop(body)?.clone();
    Some(vec![Stmt::Expr(Expr::DoStmt(Box::new(stmt)))])
}

/// Whether `left OP right` hands on a fresh value of an operand, whose user
/// `sink` method then runs, or composes one (`$x but R`).
// Cost: O(d), d = nesting depth of the operands.
pub(super) fn binary_value_may_user_sink(left: &Expr, op: &TokenKind, right: &Expr) -> bool {
    match op {
        TokenKind::Ident(name) => name == "but",
        // The left operand is the value only where it is false or undefined.
        TokenKind::AndAnd | TokenKind::AndWord | TokenKind::AndThen => {
            Compiler::stmt_value_may_user_sink(right)
        }
        TokenKind::OrOr | TokenKind::OrWord | TokenKind::SlashSlash | TokenKind::OrElse => {
            one_of_may_user_sink(left, right)
        }
        _ => false,
    }
}

/// The code object whose call makes the value of the statement `expr`: that of
/// `$c()`, also behind `do` and as the right operand of a short-circuiting
/// operator.
// Cost: O(d), d = nesting depth of `expr`.
// ast-walkers: allow -- a spine: follows the expression that makes the value
pub(super) fn called_code_object(expr: &Expr) -> Option<&Expr> {
    match expr {
        Expr::CallOn { target, .. } => Some(target),
        Expr::DoStmt(inner) => match inner.as_ref() {
            Stmt::Expr(inner) => called_code_object(inner),
            _ => None,
        },
        Expr::Binary {
            op: TokenKind::AndAnd | TokenKind::AndWord | TokenKind::AndThen,
            right,
            ..
        } => called_code_object(right),
        Expr::Binary {
            left,
            op: TokenKind::OrOr | TokenKind::OrWord | TokenKind::SlashSlash | TokenKind::OrElse,
            right,
            ..
        } if matches!(left.as_ref(), Expr::Literal(_)) => called_code_object(right),
        _ => None,
    }
}

/// Whether an operator that answers `a` or `b` answers a value whose user
/// `sink` method runs. Not where one of the two may be a container (`$x`),
/// which is not sunk: the answer does not say which it was.
// Cost: O(d), d = nesting depth of `a` and `b`.
fn one_of_may_user_sink(a: &Expr, b: &Expr) -> bool {
    let (a_sinks, b_sinks) = (
        Compiler::stmt_value_may_user_sink(a),
        Compiler::stmt_value_may_user_sink(b),
    );
    (a_sinks || matches!(a, Expr::Literal(_)))
        && (b_sinks || matches!(b, Expr::Literal(_)))
        && (a_sinks || b_sinks)
}

/// Whether an operator or a block hands on a variable, or an element of one, as
/// its value (`1 && ($v = f())`, `do { $v = f }`). `andthen` and `orelse` hand
/// on what the container holds.
// Cost: O(d), d = nesting depth of `expr`.
// ast-walkers: allow -- a spine: follows the expression that makes the value
fn hands_on_container(expr: &Expr) -> bool {
    match expr {
        Expr::Grouped(inner) => answers_container(inner),
        Expr::Binary {
            op: TokenKind::AndAnd | TokenKind::AndWord,
            right,
            ..
        } => answers_container(right),
        // The left operand is the value where it is true or defined.
        Expr::Binary {
            left,
            op: TokenKind::OrOr | TokenKind::OrWord | TokenKind::SlashSlash,
            right,
            ..
        } => {
            answers_container(right)
                && (matches!(left.as_ref(), Expr::Literal(_)) || answers_container(left))
        }
        Expr::Ternary {
            then_expr,
            else_expr,
            ..
        } => {
            let branch = |expr: &Expr| matches!(expr, Expr::Literal(_)) || answers_container(expr);
            branch(then_expr) && branch(else_expr)
        }
        Expr::DoBlock {
            body,
            origin: DoBlockOrigin::SourceBlock,
            ..
        } => last_value_stmt(body, TailSkip::Markers).is_some_and(|stmt| match stmt {
            Stmt::Assign { name, op, .. } => matches!(op, AssignOp::Assign) && is_scalar_name(name),
            Stmt::Expr(expr) => answers_container(expr),
            _ => false,
        }),
        _ => false,
    }
}

/// Whether the value of `expr` is a variable or an element of one: read,
/// assigned, declared or handed on. Rakudo does not sink what a container holds:
/// a `Failure` stays unthrown and a lazy `Seq` unread.
// Cost: O(d), d = nesting depth of `expr`.
// ast-walkers: allow -- a spine: follows the expression that makes the value
pub(super) fn answers_container(expr: &Expr) -> bool {
    match expr {
        Expr::Var(name) => is_scalar_name(name),
        Expr::AssignExpr { name, is_bind, .. } => !is_bind && is_scalar_name(name),
        Expr::Index { target, .. } => {
            matches!(target.as_ref(), Expr::ArrayVar(_) | Expr::HashVar(_))
        }
        Expr::DoStmt(inner) => match inner.as_ref() {
            Stmt::VarDecl { name, .. } => is_scalar_name(name),
            _ => Compiler::stmt_value_is_assignment(expr),
        },
        _ => Compiler::stmt_value_is_assignment(expr) || hands_on_container(expr),
    }
}

/// Whether `name` is that of a `$` variable, not of a container or a code
/// variable.
// Cost: O(1).
fn is_scalar_name(name: &str) -> bool {
    !name.starts_with(['@', '%', '&'])
}

/// Whether `expr` is a `COND ?? A !! B` whose value rakudo drops without
/// sinking it: one it cannot decide at compile time, written without
/// parentheses (measured on rakudo 2026.11). A choice between `nqp::while`
/// loops is one in sink context: such a loop runs where it stands.
// Cost: O(n), n = nesting depth of the choices in `expr`.
pub(super) fn is_unsunk_choice(expr: &Expr) -> bool {
    matches!(expr, Expr::Ternary { cond, .. } if !matches!(cond.as_ref(), Expr::Literal(_)))
        && !may_answer_nqp_loop(expr)
}

/// Whether the value of `expr` may be that of an nqp loop.
// Cost: O(n), n = nesting depth of the choices in `expr`.
// ast-walkers: allow -- a spine: follows the expression that makes the value
fn may_answer_nqp_loop(expr: &Expr) -> bool {
    match expr {
        Expr::Grouped(inner) => may_answer_nqp_loop(inner),
        Expr::Ternary {
            then_expr,
            else_expr,
            ..
        } => may_answer_nqp_loop(then_expr) || may_answer_nqp_loop(else_expr),
        Expr::Call { name, args, .. } if crate::sym_in!(*name, "nqp::if" | "nqp::unless") => {
            args.iter().skip(1).any(may_answer_nqp_loop)
        }
        _ => Compiler::is_nqp_loop_call(expr),
    }
}

impl Compiler {
    /// Compile `stmt` as one whose value nobody reads: sink it, and pop the
    /// value of a statement that nets one (see
    /// [`Compiler::stmt_nets_a_stack_value`]), or it parks at the frame's stack
    /// base and wins over the real tail value of the enclosing unit
    /// (`EVAL 'package P { enum E <A B> }; 42'` answered the enum's `Map`).
    ///
    /// The value of a `when`/`default` is not sunk: it ends the enclosing block
    /// with that value, which somebody may take
    /// ([`Compiler::compile_stmt_of_sunk_block`] is for a block nobody does).
    // Cost: O(n), n = size of `stmt`.
    pub(super) fn compile_stmt_discarding_value(&mut self, stmt: &Stmt) {
        self.compile_sunk_or(stmt, sunk_given(stmt));
    }

    /// As [`Compiler::compile_stmt_discarding_value`], for a statement of a
    /// block whose own value nobody takes.
    // Cost: O(n), n = size of `stmt`.
    pub(super) fn compile_stmt_of_sunk_block(&mut self, stmt: &Stmt) {
        self.compile_sunk_or(stmt, sunk_given(stmt).or_else(|| sunk_clause(stmt)));
    }

    /// Compile `stmt` of a block that leaves no value. The block sinks what its
    /// last statement (`is_last`) and its `when` clauses answer, unless it is
    /// the body of a loop that ends a routine (`unsunk`): Rakudo drops it there
    /// (`sub f { for ^3 { fails() } }`, #24815).
    // Cost: O(n), n = size of `stmt`.
    pub(super) fn compile_stmt_of_dropped_block(
        &mut self,
        stmt: &Stmt,
        unsunk: bool,
        is_last: bool,
    ) {
        if !unsunk {
            return self.compile_stmt_of_sunk_block(stmt);
        }
        if is_last || matches!(stmt, Stmt::When { .. } | Stmt::Default(_)) {
            self.unsunk_tail = true;
            self.compile_sunk_or(stmt, None);
        } else {
            self.compile_stmt_of_sunk_block(stmt);
        }
    }

    /// Compile `stmt`, which is not the last statement of a block that answers
    /// a value. A `when`/`default` keeps its value on the stack: it may be the
    /// one the block answers.
    // Cost: O(n), n = size of `stmt`.
    pub(super) fn compile_stmt_before_value(&mut self, stmt: &Stmt) {
        if matches!(stmt, Stmt::When { .. } | Stmt::Default(_)) {
            self.compile_stmt(stmt);
        } else {
            self.compile_stmt_discarding_value(stmt);
        }
    }

    // Cost: O(n), n = size of `stmt`.
    fn compile_sunk_or(&mut self, stmt: &Stmt, sunk: Option<Stmt>) {
        let stmt = sunk.as_ref().unwrap_or(stmt);
        self.compile_stmt(stmt);
        if Self::stmt_nets_a_stack_value(stmt) {
            self.code.emit(crate::opcode::OpCode::Pop);
        }
    }
}
