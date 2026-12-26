//! The bare regex that ends a sunk `given` / `when` / `default`.
//!
//! A regex literal in sink context is matched against `$_`; as a value it is
//! the regex itself. A `given` statement compiles one way for both uses and
//! leaves its value on the stack (ADR-0052), so its last statement does not
//! know that nobody reads the value. Where the caller knows it, the clause is
//! compiled with a `Nil` behind that regex, which makes the regex a statement
//! like any other: `/(\d+)/ given $line; say $0`.

use super::*;

impl Compiler {
    /// Compile `stmt` as one whose value nobody reads, but leave on the stack
    /// what [`Self::stmt_nets_a_stack_value`] says it leaves.
    // Cost: O(n), n = size of `stmt`.
    pub(super) fn compile_stmt_sunk(&mut self, stmt: &Stmt) {
        // The `with` modifier is written as `do given`.
        if let Stmt::Expr(Expr::DoStmt(inner)) = stmt
            && evaluates_to_regex(inner)
        {
            self.compile_stmt_discarding_value(inner);
            return;
        }
        match with_regex_tails_sunk(stmt) {
            Some(sunk) => self.compile_stmt(&sunk),
            None => self.compile_stmt(stmt),
        }
    }
}

/// Whether `stmt` can evaluate to a bare regex literal.
// Cost: O(s), s = the statements that can end `stmt`.
// ast-walkers: allow -- only the statements in tail position count, and each kind passes the position on in its own way
pub(super) fn evaluates_to_regex(stmt: &Stmt) -> bool {
    ends_in_regex(stmt) || with_regex_tails_sunk(stmt).is_some()
}

/// `stmt` with a `Nil` behind every regex that ends one of its clauses, or
/// `None` for a statement that has no such clause.
// Cost: O(s) where no clause ends in a regex, s = the statements that can end
// `stmt`; O(n) otherwise, n = size of `stmt`.
// ast-walkers: allow -- only the statements in tail position count, and each kind passes the position on in its own way
fn with_regex_tails_sunk(stmt: &Stmt) -> Option<Stmt> {
    let (Stmt::Given { body, .. } | Stmt::When { body, .. } | Stmt::Default(body)) = stmt else {
        return None;
    };
    let last = crate::ast::last_value_stmt_index(body, crate::ast::TailSkip::Markers)?;
    let mut sunk: Option<Vec<Stmt>> = None;
    for (i, inner) in body.iter().enumerate() {
        // A `when` that matches ends the whole `given`, wherever it stands.
        let ends = i == last || matches!(inner, Stmt::When { .. } | Stmt::Default(_));
        if ends && let Some(inner) = with_regex_tails_sunk(inner) {
            sunk.get_or_insert_with(|| body.clone())[i] = inner;
        }
    }
    if ends_in_regex(&body[last]) {
        sunk.get_or_insert_with(|| body.clone())
            .push(Stmt::Expr(Expr::Literal(crate::ast::Literal::NIL)));
    }
    let sunk = sunk?;
    let mut stmt = stmt.clone();
    if let Stmt::Given { body, .. } | Stmt::When { body, .. } | Stmt::Default(body) = &mut stmt {
        *body = sunk;
    }
    Some(stmt)
}

/// Whether `stmt`, an ordinary statement, evaluates to a bare regex literal.
// Cost: O(s), s = the statements that can end `stmt`.
// ast-walkers: allow -- only the statements in tail position count, and each kind passes the position on in its own way
fn ends_in_regex(stmt: &Stmt) -> bool {
    let tail = |body: &[Stmt]| {
        crate::ast::last_value_stmt_index(body, crate::ast::TailSkip::Markers)
            .is_some_and(|last| evaluates_to_regex(&body[last]))
    };
    match stmt {
        Stmt::Expr(Expr::RegexLiteral { tree, .. }) => tree.declaration_kind.is_none(),
        Stmt::Expr(Expr::Literal(lit)) => lit.as_regex().is_some_and(|regex| {
            regex
                .source_tree()
                .is_none_or(|tree| tree.declaration_kind.is_none())
        }),
        Stmt::Expr(Expr::DoStmt(inner)) => evaluates_to_regex(inner),
        Stmt::Block(body) => tail(body),
        Stmt::If {
            then_branch,
            else_branch,
            ..
        } => tail(then_branch) || tail(else_branch),
        _ => false,
    }
}
