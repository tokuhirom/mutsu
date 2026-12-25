//! The sink-context analysis of the bodies nested in a unit: routines,
//! packages, closures, phasers and value-yielding blocks.
//!
//! `sink_warn` walks a statement list whose every statement is sunk. In most
//! bodies the last statement is the body's value instead, so only the
//! statements before it are sunk, and the same holds in the blocks of an `if`
//! or a loop that stands last ([`walk_value_body`]). A few bodies have no
//! value: a role's, a routine's that returns a literal (`--> Nil`), a
//! `CATCH`'s, a `LEAVE`'s, a `gather`'s.
//!
//! [`BodyScan`] finds the bodies, one top-level statement at a time.

use std::cell::{Cell, RefCell};

use super::sink_warn::{sunk_prefix, walk_stmt, walk_stmts};
use crate::ast::parsed::{ParsedExpr, ParsedStmt};
use crate::ast::{Expr, PhaserKind, RoutineDeclarator, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_regex_node, walk_stmt as walk_ast_stmt};
use crate::regex_tree::RegexNode;

/// Where a sink warning points: its line, then its unit offset.
pub(super) type Position = (i64, u32);

thread_local! {
    /// The positions of the sink warnings emitted since the last [`capture`].
    static POSITIONS: RefCell<Vec<Position>> = const { RefCell::new(Vec::new()) };
    /// The last statements of blocks whose value the statement around them
    /// sinks (`do { 3; 4 }` on its own), already reported as sunk.
    static SUNK_VALUES: RefCell<Vec<*const Stmt>> = const { RefCell::new(Vec::new()) };
    /// The bodies the statement around them walked (`$(3; 4)` on its own),
    /// which [`BodyScan`] passes over.
    static WALKED_BODIES: RefCell<Vec<*const Stmt>> = const { RefCell::new(Vec::new()) };
    /// Where the statement being walked starts.
    static STATEMENT_START: Cell<u32> = const { Cell::new(0) };
}

/// Record where the statement being walked starts: a warning without a place of
/// its own is sorted there.
// Cost: O(1).
pub(super) fn note_statement_start(at: u32) {
    STATEMENT_START.with(|s| s.set(at));
}

/// Record where the warning about to be added points.
// Cost: O(1) amortized.
pub(super) fn note_position(line: i64, at: Option<u32>) {
    let at = at
        .filter(|at| *at != u32::MAX)
        .unwrap_or_else(|| STATEMENT_START.with(Cell::get));
    POSITIONS.with(|p| p.borrow_mut().push((line, at)));
}

/// The sink warnings `f` emits, each with its position, taken back out of the
/// unit's list.
// Cost: O(w) plus `f`, w = warnings `f` emits.
pub(super) fn capture(f: impl FnOnce()) -> Vec<(Position, (Option<String>, String))> {
    POSITIONS.with(|p| p.borrow_mut().clear());
    let warnings = super::capture_parse_warnings(f);
    let positions = POSITIONS.with(|p| std::mem::take(&mut *p.borrow_mut()));
    positions.into_iter().zip(warnings).collect()
}

/// Note that `stmt`, the last statement of its block, was walked as sunk.
// Cost: O(1) amortized.
pub(super) fn note_sunk_value(stmt: &Stmt) {
    SUNK_VALUES.with(|s| s.borrow_mut().push(stmt));
}

/// Forget the sunk values of the statement committed before.
// Cost: O(v), v = values noted.
pub(super) fn forget_sunk_values() {
    SUNK_VALUES.with(|s| s.borrow_mut().clear());
    WALKED_BODIES.with(|s| s.borrow_mut().clear());
}

/// Walk `body`, whose last statement is a value, ahead of [`BodyScan`]: the
/// warnings in it come before that of the statement which holds it.
// Cost: O(n), n = size of the body.
pub(super) fn walk_value_body_first(body: &[Stmt], line: i64) {
    let holder = STATEMENT_START.with(Cell::get);
    let before = POSITIONS.with(|p| p.borrow().len());
    walk_value_body(body, &Cell::new(line));
    // The warnings are sorted by position: these stand where the statement
    // starts, not behind it.
    POSITIONS.with(|p| {
        for position in p.borrow_mut().iter_mut().skip(before) {
            *position = (line, holder);
        }
    });
    note_statement_start(holder);
    WALKED_BODIES.with(|s| s.borrow_mut().push(body.as_ptr()));
}

/// Walk the last statement of `body` as sunk; [`BodyScan`] reports the ones
/// before it.
// Cost: O(n), n = size of the body.
pub(super) fn walk_sunk_value(body: &[Stmt], nil_hint: bool, line: i64) {
    let prefix = sunk_prefix(body);
    if let Some(last) = body.get(prefix.len())
        && !reads_own_value(body)
    {
        let line = Cell::new(line);
        // The marker that places the last statement stands before it.
        if let Some(marker) = prefix.last() {
            follow_marker(marker, &line);
        }
        note_sunk_value(last);
        walk_stmt(last, nil_hint, &line);
    }
}

/// Take the line and span of `stmt` when it is a `SetLine` marker.
// Cost: O(1).
fn follow_marker(stmt: &Stmt, line: &Cell<i64>) {
    if matches!(stmt, Stmt::SetLine(..)) {
        walk_stmt(stmt, false, line);
    }
}

/// Walk a body whose last statement is its value: the statements before it are
/// sunk, and so are those before the value in its own blocks.
// Cost: O(n), n = size of the body.
pub(super) fn walk_value_body(body: &[Stmt], line: &Cell<i64>) {
    let prefix = sunk_prefix(body);
    // A `when` that is not last still leaves the body with its value.
    let mut from = 0;
    for (i, stmt) in prefix.iter().enumerate() {
        if let Some(clause) = when_clause(stmt) {
            walk_stmts(&prefix[from..i], false, line);
            walk_value_body(clause, line);
            from = i + 1;
        }
    }
    walk_stmts(&prefix[from..], false, line);
    if let Some(last) = body.get(prefix.len())
        && !SUNK_VALUES.with(|s| s.borrow().contains(&std::ptr::from_ref(last)))
    {
        super::sink_warn::skip_statement();
        walk_value_stmt(last, line);
    }
}

/// Walk the statement that is its body's value: each block it runs yields the
/// value with its own last statement.
// Cost: O(n), n = size of the statement.
pub(super) fn walk_value_stmt(stmt: &Stmt, line: &Cell<i64>) {
    for body in value_blocks(stmt) {
        walk_value_body(body, line);
    }
}

/// The blocks a control statement may take its value from.
// Cost: O(b), b = blocks of the statement.
fn value_blocks(stmt: &Stmt) -> Vec<&[Stmt]> {
    match unwrapped(stmt) {
        Stmt::Block(body)
        | Stmt::For { body, .. }
        | Stmt::Given { body, .. }
        | Stmt::While { body, .. }
        | Stmt::Loop { body, .. }
        | Stmt::When { body, .. }
        | Stmt::Default(body) => vec![body],
        Stmt::If {
            then_branch,
            else_branch,
            ..
        } => vec![then_branch, else_branch],
        Stmt::Ast(node) => node
            .blocks()
            .into_iter()
            .map(|b| b.body.as_slice())
            .collect(),
        _ => Vec::new(),
    }
}

/// The statement a source-shaped node modifies or wraps, or `stmt` itself.
// Cost: O(w), w = wrappers around the statement.
fn unwrapped(mut stmt: &Stmt) -> &Stmt {
    while let Stmt::Ast(node) = stmt {
        stmt = match node.as_ref() {
            ParsedStmt::Modified(m) => &m.stmt,
            other => match other.inner_stmt() {
                Some(inner) => inner,
                None => break,
            },
        };
    }
    stmt
}

/// Whether a block looks at its own value when it ends: a `KEEP`, `UNDO` or
/// `POST` phaser does, and so does a `let`, which is undone on failure.
// Cost: O(n), n = size of the body's own statements.
pub(super) fn reads_own_value(body: &[Stmt]) -> bool {
    let mut finder = LetFinder(false);
    body.iter().any(|stmt| {
        reads_block_value(stmt) || {
            finder.visit_stmt(stmt);
            finder.0
        }
    })
}

/// Whether `stmt` is a phaser that reads the block's value.
// Cost: O(1).
fn reads_block_value(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::Phaser {
            kind: PhaserKind::Keep | PhaserKind::Undo | PhaserKind::Post,
            ..
        }
    )
}

/// Finds a `let` that belongs to the block being searched, not to one in it.
struct LetFinder(bool);

impl<'ast> Visit<'ast> for LetFinder {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        self.0 |= undoes_on_failure(stmt);
        if !self.0 && stmt_body(stmt).is_none() && !opens_block(stmt) {
            walk_ast_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.0 && (matches!(expr, Expr::DoStmt(_)) || expr_body(expr).is_none()) {
            walk_expr(self, expr);
        }
    }
}

/// Whether `stmt` is a `let`, undone when its block fails.
// Cost: O(1).
fn undoes_on_failure(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::Let { is_temp, .. } => !is_temp,
        Stmt::TempMethodAssign { is_let, .. } => *is_let,
        Stmt::Ast(node) => {
            matches!(node.as_ref(), ParsedStmt::Temporize(t) if !t.is_temp)
        }
        _ => false,
    }
}

/// Whether `stmt` runs a block of its own (a statement modifier does not).
// Cost: O(1) for a plain statement.
fn opens_block(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::If {
            is_statement_modifier,
            ..
        }
        | Stmt::For {
            is_statement_modifier,
            ..
        }
        | Stmt::While {
            is_statement_modifier,
            ..
        }
        | Stmt::Given {
            is_statement_modifier,
            ..
        } => !is_statement_modifier,
        Stmt::Ast(node) => !node.blocks().is_empty(),
        _ => !value_blocks(stmt).is_empty(),
    }
}

/// The block of a `when` / `default` statement.
// Cost: O(1).
fn when_clause(stmt: &Stmt) -> Option<&[Stmt]> {
    match stmt {
        Stmt::When { body, .. } | Stmt::Default(body) => Some(body),
        Stmt::Ast(node) => match node.as_ref() {
            ParsedStmt::When { block, .. } | ParsedStmt::Default(block) => Some(&block.body),
            _ => None,
        },
        _ => None,
    }
}

/// What a nested body does with its last statement.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Tail {
    Value,
    Sunk,
}

/// Whether a routine declared to return `spec` returns that literal, whatever
/// its body's last statement is.
// Cost: O(l), l = length of the type's text.
fn returns_literal(spec: Option<&str>) -> bool {
    spec.is_some_and(|s| {
        matches!(s, "Nil" | "Empty" | "True" | "False" | "pi" | "e" | "tau")
            || s.starts_with(|c: char| c.is_ascii_digit() || matches!(c, '"' | '\'' | '-' | '$'))
    })
}

/// Whether the body of `kind` has no value.
// Cost: O(1).
fn phaser_tail(kind: &PhaserKind) -> Tail {
    match kind {
        PhaserKind::End
        | PhaserKind::Leave
        | PhaserKind::Keep
        | PhaserKind::Undo
        | PhaserKind::Next
        | PhaserKind::Last
        | PhaserKind::Close => Tail::Sunk,
        _ => Tail::Value,
    }
}

/// The body a statement declares, unless the sink walk of the list around it
/// already covers it.
// Cost: O(1).
fn stmt_body(stmt: &Stmt) -> Option<(&[Stmt], Tail)> {
    let routine = |spec: &Option<String>| {
        if returns_literal(spec.as_deref()) {
            Tail::Sunk
        } else {
            Tail::Value
        }
    };
    match stmt {
        Stmt::SubDecl {
            body, return_type, ..
        }
        | Stmt::MethodDecl {
            body, return_type, ..
        }
        | Stmt::ProtoDecl {
            body, return_type, ..
        } => Some((body, routine(return_type))),
        Stmt::ClassDecl { body, .. }
        | Stmt::AugmentClass { body, .. }
        | Stmt::Package { body, .. }
        | Stmt::React { body, .. }
        | Stmt::Whenever { body, .. } => Some((body, Tail::Value)),
        Stmt::RoleDecl { body, .. } => Some((body, Tail::Sunk)),
        Stmt::Catch(body) | Stmt::Control(body) => Some((body, Tail::Sunk)),
        Stmt::Phaser { kind, body, .. } => Some((body, phaser_tail(kind))),
        _ => None,
    }
}

/// The body an expression runs.
// Cost: O(1).
fn expr_body(expr: &Expr) -> Option<(&[Stmt], Tail)> {
    match expr {
        Expr::AnonSubParams {
            is_whatever_code: true,
            ..
        }
        | Expr::Lambda {
            is_whatever_code: true,
            ..
        } => None,
        Expr::AnonSubParams {
            body,
            return_type,
            declarator,
            ..
        } => {
            let sunk = !matches!(
                declarator,
                RoutineDeclarator::Block | RoutineDeclarator::PointyBlock
            ) && returns_literal(return_type.as_deref());
            Some((body, if sunk { Tail::Sunk } else { Tail::Value }))
        }
        Expr::AnonSub { body, .. }
        | Expr::Lambda { body, .. }
        | Expr::Block(body)
        | Expr::Once { body }
        | Expr::DoBlock {
            body,
            origin: crate::ast::DoBlockOrigin::SourceBlock,
            ..
        }
        | Expr::Try { body, .. } => Some((body, Tail::Value)),
        Expr::DoStmt(stmt) => Some((std::slice::from_ref(stmt.as_ref()), Tail::Value)),
        Expr::PhaserExpr { kind, body } => Some((body, phaser_tail(kind))),
        Expr::Gather(body) => Some((body, Tail::Sunk)),
        // `$(3; 4)`, `@(3; 4)`: the statements before the value are sunk.
        Expr::Contextualizer { inner, .. } => match inner.as_ref() {
            Expr::DoBlock {
                body,
                origin: crate::ast::DoBlockOrigin::Desugar,
                ..
            } => Some((body, Tail::Value)),
            _ => None,
        },
        Expr::MethodCall { .. } => {
            crate::parser::item_statements_parts(expr).map(|body| (body, Tail::Value))
        }
        Expr::Ast(node) => match node.as_ref() {
            ParsedExpr::Supply(body) => Some((body, Tail::Value)),
            _ => None,
        },
        _ => None,
    }
}

/// Finds the nested bodies of a unit's top-level statements, keeping its line
/// across them, and reports what each sinks.
pub(super) struct BodyScan {
    line: Cell<i64>,
}

impl BodyScan {
    // Cost: O(1).
    pub(super) fn new() -> Self {
        BodyScan { line: Cell::new(1) }
    }

    // Cost: O(n), n = size of the body.
    fn body(&self, body: &[Stmt], tail: Tail) {
        if WALKED_BODIES.with(|s| s.borrow().contains(&body.as_ptr())) {
            return;
        }
        let line = Cell::new(self.line.get());
        match tail {
            Tail::Value => walk_value_body(body, &line),
            Tail::Sunk => walk_stmts(body, false, &line),
        }
        super::sink_warn::skip_statement();
    }
}

// Cost of a scan: O(n·d), n = size of the AST, d = the nesting depth of its
// bodies (a body's walk passes over the control blocks in it).
impl<'ast> Visit<'ast> for BodyScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::SetLine(line, span) = stmt {
            self.line.set(*line);
            note_statement_start(span.from);
        }
        if let Some((body, tail)) = stmt_body(stmt) {
            self.body(body, tail);
        }
        walk_ast_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Some((body, tail)) = expr_body(expr) {
            self.body(body, tail);
        }
        walk_expr(self, expr);
    }

    fn visit_regex_node(&mut self, node: &'ast RegexNode) {
        if let RegexNode::CodeAssertion { body, .. }
        | RegexNode::CodeBlock { body, .. }
        | RegexNode::InterpolatedBlock { body, .. } = node
        {
            self.body(body, Tail::Value);
        }
        walk_regex_node(self, node);
    }

    // Rakudo does not sink-check code inside a signature (a parameter default
    // or a `where` clause): `sub f($x = { 42; 1 }) { }` warns nothing.
    fn visit_param(&mut self, _param: &'ast crate::ast::ParamDef) {}
}
