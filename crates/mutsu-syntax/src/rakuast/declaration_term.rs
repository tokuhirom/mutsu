//! Which declarations in expression position (`class { }`, `my $x`,
//! `my token a { }`) the RakuAST view renders as the declaration node itself:
//! the parser wraps each in an `Expr::DoStmt`, rakudo has the node.

use crate::ast::Stmt;
use crate::ast::parsed::ParsedStmt;

/// Whether `stmt`, wrapped in an `Expr::DoStmt`, is a declaration term.
// Cost: O(1).
pub(super) fn is_declaration_term(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::ClassDecl { .. }
        | Stmt::Package { .. }
        | Stmt::RoleDecl { .. }
        | Stmt::VarDecl { .. }
        | Stmt::SubDecl { .. }
        | Stmt::ProtoDecl { .. }
        | Stmt::MethodDecl { .. }
        | Stmt::EnumDecl { .. }
        // `my $r = my token a { a }` (#22962).
        | Stmt::TokenDecl { .. }
        | Stmt::RuleDecl { .. }
        // `my $a = DOC BEGIN { 1 }`: `Nil` without `--doc`.
        | Stmt::DocPhaser(_) => true,
        Stmt::Ast(node) => matches!(
            node.as_ref(),
            ParsedStmt::BindDecl(_)
                | ParsedStmt::SigillessDecl(_)
                | ParsedStmt::AttributeGroup { .. }
                | ParsedStmt::AttributeColonArglist(_)
                | ParsedStmt::MethodAssignDecl(_)
                | ParsedStmt::SignatureBind { .. }
                | ParsedStmt::SignatureDecl(_)
                | ParsedStmt::Temporize(_)
        ),
        _ => false,
    }
}
