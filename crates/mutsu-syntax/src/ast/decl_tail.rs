//! A declaration or variable assignment with a loose tail: `my $x = 1 and 2`,
//! `my ($a, $b) andthen 2`, `my $x = 1, 2, 3`, or `$x += 1 andthen 2`.
//!
//! The parser parses the declaration first and re-attaches what follows it at
//! its own, looser precedence, as a scopeless
//! `SyntheticBlock([declaration, Expr(tail)])` whose tail re-reads the declared
//! variable as its leftmost operand. RakuAST has no such split: the whole
//! statement is one expression with the declaration itself as the leftmost
//! operand (`ApplyInfix(and, VarDeclaration, 2)`).
//!
//! The parser keeps the head and the tail (`ParsedStmt::DeclTail`); [`expand`]
//! builds the compiler's shape from them.

use super::{Expr, Stmt};

/// What an attribute declaration evaluates to as the leading operand of its
/// tail (`has $.v but True`): the class body has no instance to read it from.
// Cost: O(1).
pub fn attribute_seed() -> Expr {
    Expr::Literal(super::Literal::NIL)
}

/// Whether `head` declares an attribute.
// Cost: O(1).
pub fn is_attribute(head: &Stmt) -> bool {
    matches!(head, Stmt::HasDecl { .. })
}

/// `SyntheticBlock([head, Expr(tail)])`. After a `will` declaration the tail
/// joins its group instead: the readers that move the exit phasers to the scope
/// look for the group in the scope's own statements.
// Cost: O(1).
pub fn expand(head: Stmt, tail: Expr) -> Stmt {
    match head {
        Stmt::WillGroup(mut parts) => {
            parts.push(Stmt::Expr(tail));
            Stmt::WillGroup(parts)
        }
        head => Stmt::SyntheticBlock(vec![head, Stmt::Expr(tail)]),
    }
}

/// Whether `head` is a declaration or assignment RakuAST can take as the
/// leftmost operand of a loose tail: a variable declaration or assignment, a
/// compound assignment of a variable, an attribute, or a grouped declaration.
// Cost: O(1).
pub fn is_head(head: &Stmt) -> bool {
    // `my Int $c .= new(), 5` is a different split (`view_call_assign_list`).
    if matches!(head, Stmt::VarDecl { expr: Expr::CompoundAssign { op, .. }, .. }
        if op == super::method_assign_decl::DECL_INITIALIZER_OP)
    {
        return false;
    }
    matches!(
        head,
        Stmt::VarDecl { .. } | Stmt::Assign { .. } | Stmt::HasDecl { .. }
    ) || head_name(head).is_some()
        || signature_declaration(head).is_some()
}

/// The name an [`is_head`] head declares or assigns.
// Cost: O(1).
pub fn head_name(head: &Stmt) -> Option<&str> {
    match head {
        Stmt::VarDecl { name, .. } | Stmt::Assign { name, .. } => Some(name),
        // `my $x := 1 orelse 2`: the binding declaration as written.
        Stmt::Ast(node) if let super::parsed::ParsedStmt::BindDecl(decl) = node.as_ref() => {
            match decl.as_ref() {
                Stmt::VarDecl { name, .. } => Some(name),
                _ => None,
            }
        }
        // `my $x will leave { ... } = 1 and 2`.
        Stmt::Ast(node) if let super::parsed::ParsedStmt::WillDecl { decl, .. } = node.as_ref() => {
            match decl.as_ref() {
                Stmt::VarDecl { name, .. } => Some(name),
                _ => None,
            }
        }
        // The same declaration as lowered.
        Stmt::WillGroup(parts) => match parts.first()? {
            Stmt::VarDecl { name, .. } => Some(name),
            _ => None,
        },
        // `my $x += 1 or 2`, as written and as lowered.
        Stmt::Ast(node)
            if let super::parsed::ParsedStmt::DeclCompound { decl, .. } = node.as_ref() =>
        {
            super::decl_compound_assign::declared_name(decl)
        }
        Stmt::DeclCompoundGroup(_) => {
            super::decl_compound_assign::declared_name(super::decl_compound_assign::declared(head)?)
        }
        Stmt::Expr(Expr::CompoundAssign { target, .. }) => variable_name(target),
        // The same compound assignment as a `.AST` parse keeps it.
        Stmt::Expr(Expr::Ast(node)) => match node.as_ref() {
            super::parsed::ParsedExpr::CompoundAssign(a) => variable_name(&a.target),
            _ => None,
        },
        _ => None,
    }
}

/// The bare grouped declaration a head holds as written.
// Cost: O(1).
pub fn signature_declaration(head: &Stmt) -> Option<&super::SignatureDecl> {
    match head {
        Stmt::Ast(node) => match node.as_ref() {
            super::parsed::ParsedStmt::SignatureDecl(decl) if decl.init.is_none() => Some(decl),
            _ => None,
        },
        _ => None,
    }
}

// Cost: O(1).
fn variable_name(target: &Expr) -> Option<&str> {
    match target {
        Expr::Var(name) => Some(name),
        _ => None,
    }
}
