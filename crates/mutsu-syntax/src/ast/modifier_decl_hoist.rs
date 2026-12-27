//! `my $x OP= EXPR for LIST`: a declaration under a `for` statement modifier.
//!
//! The declaration belongs outside the loop while the rest of the statement
//! runs once per item; otherwise the loop body would redeclare and reset the
//! variable on every iteration (`my $product *= $_ for @values`). Rakudo's
//! tree keeps the declaration inside the modified statement; the hoist is
//! mutsu's lowering, and [`split`] is its one reader of the lowered
//! statement's layout.
//!
//! The split is structural, not per desugaring: every lowering that declares
//! in the enclosing scope puts the declaration first (`decl_compound_assign`,
//! `decl_tail`, `var_does`, the statement-modifier split, `temp my`, the bind
//! and destructuring groups, ...), and what follows it is the run-time part
//! (ADR-21128 §6.9).

use super::{Expr, Stmt};

/// Split `stmt`, the statement under a `for` modifier, into the declaration
/// to run once before the loop, if any, and the loop body.
// Cost: O(s), s = statements of the sequence.
pub fn split(stmt: Stmt) -> (Option<Stmt>, Stmt) {
    let mut stmts = match stmt {
        // `my $x += $_, 7 for ...`: the compound declaration heads a tail. Its
        // assignment stays in the loop.
        Stmt::SyntheticBlock(mut stmts)
            if stmts.len() >= 2
                && stmts
                    .first()
                    .is_some_and(|head| super::decl_compound_assign::declared(head).is_some()) =>
        {
            if let Stmt::DeclCompoundGroup(mut parts) = stmts.remove(0) {
                let declaration = parts.remove(0);
                parts.append(&mut stmts);
                return (Some(declaration), Stmt::SyntheticBlock(parts));
            }
            stmts
        }
        // A bind group (`my @a := @b for ...`) splits the same way: its bound
        // declaration is hoisted, its re-read stays in the loop.
        Stmt::SyntheticBlock(stmts)
        | Stmt::BindGroup(stmts)
        | Stmt::DestructureGroup(stmts)
        | Stmt::MethodAssignGroup(stmts)
        | Stmt::LoopCondDeclGroup(stmts)
        | Stmt::DeclCompoundGroup(stmts)
            if stmts.len() >= 2 && matches!(stmts.first(), Some(Stmt::VarDecl { .. })) =>
        {
            stmts
        }
        // `my ($a, $b) for ...` declares the whole group once, outside the
        // loop; the body is left with nothing to run.
        group @ Stmt::GroupDecl(_) => return (Some(group), Stmt::SyntheticBlock(Vec::new())),
        other => return (None, other),
    };
    let declaration = stmts.remove(0);
    // `my $x = 1, $y for ...`: the trailing items' value list is headed by the
    // declared scalar (see `consume_scalar_decl_trailing_comma`). Hoisted out
    // of the loop body, that head would read as a user-written `$x` sunk per
    // iteration, so leave only the trailing items in the body.
    if let Stmt::VarDecl { name, .. } = &declaration {
        stmts = stmts
            .into_iter()
            .flat_map(|s| match s {
                Stmt::Expr(Expr::ArrayLiteral(items))
                    if items
                        .first()
                        .is_some_and(|item| super::signature_decl::reads_declared(item, name)) =>
                {
                    items.into_iter().skip(1).map(Stmt::Expr).collect()
                }
                other => vec![other],
            })
            .collect();
    }
    (Some(declaration), Stmt::SyntheticBlock(stmts))
}

/// The hoisted declarations, then the loop.
// Cost: O(d), d = declarations.
pub fn around_loop(declarations: impl IntoIterator<Item = Stmt>, loop_stmt: Stmt) -> Stmt {
    let mut stmts: Vec<Stmt> = declarations.into_iter().collect();
    if stmts.is_empty() {
        return loop_stmt;
    }
    stmts.push(loop_stmt);
    Stmt::SyntheticBlock(stmts)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::AssignOp;

    fn decl(name: &str) -> Stmt {
        Stmt::VarDecl {
            name: name.to_string(),
            anonymous: false,
            expr: Expr::Literal(crate::ast::Literal::NIL),
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: false,
            constant: None,
            bind: None,
            marks: Default::default(),
            where_constraint: None,
        }
    }

    fn assign(name: &str) -> Stmt {
        Stmt::Assign {
            name: name.to_string(),
            expr: Expr::Var(name.to_string()),
            op: AssignOp::Assign,
            target_is_sigilless: false,
        }
    }

    #[test]
    fn a_declaration_led_sequence_hoists_its_declaration() {
        let (hoisted, body) = split(Stmt::SyntheticBlock(vec![decl("x"), assign("x")]));
        assert!(matches!(hoisted, Some(Stmt::VarDecl { .. })));
        assert!(
            matches!(&body, Stmt::SyntheticBlock(rest) if matches!(rest.as_slice(), [Stmt::Assign { .. }]))
        );
    }

    #[test]
    fn anything_else_stays_in_the_loop() {
        let (hoisted, _) = split(Stmt::SyntheticBlock(vec![assign("x"), decl("x")]));
        assert!(hoisted.is_none());
        let (hoisted, _) = split(Stmt::SyntheticBlock(vec![decl("x")]));
        assert!(hoisted.is_none());
        let (hoisted, _) = split(Stmt::WillGroup(vec![decl("x"), assign("x")]));
        assert!(hoisted.is_none());
    }
}
