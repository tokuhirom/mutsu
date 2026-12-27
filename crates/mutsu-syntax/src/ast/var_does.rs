//! `my %h does Role`, `my @a does Role = 1, 2`: a declaration whose container
//! is mixed with a role.
//!
//! The parser expands it into the declaration, the in-place mixin on the fresh
//! variable and, last, the initializer: mixing in first would lose the mixin
//! when the assignment replaces the value (`SyntheticBlock([VarDecl, Expr(var
//! does Role), Assign])`). RakuAST keeps one `VarDeclaration` with a
//! `Trait::Does` and the initializer. [`expand`] builds that shape from the
//! parser's `ParsedStmt::DoesDecl`.

use super::{Expr, Stmt};
use crate::token_kind::TokenKind;

/// The routine a program declares to take a `does TYPE` itself.
pub const HANDLER: &str = "trait_mod:<does>";

/// `decl` with `does ROLE` as a trait of its own, for a unit whose own
/// [`HANDLER`] takes it (#25008). `written` is the role's spelling and `init`
/// the initializer, when `decl` does not hold it already.
// Cost: O(|written|).
pub fn as_trait(mut decl: Stmt, written: &str, role: Expr, init: Option<Expr>) -> Stmt {
    if let Stmt::VarDecl {
        expr,
        has_initializer,
        custom_traits,
        ..
    } = &mut decl
    {
        if let Some(init) = init {
            *expr = init;
            *has_initializer = true;
        }
        custom_traits.push(super::routine_trait::does_entry(written, role));
    }
    decl
}

/// `SyntheticBlock([decl, Expr(VAR OP ROLE), init?])`, with `OP` `does` or `but`;
/// `name` is the declared variable as the parser spells it (`x`, `@a`, `%h`).
// Cost: O(1).
pub fn expand(name: &str, decl: Stmt, op: &str, role: Expr, init: Option<Stmt>) -> Stmt {
    // A container's initializer is its `STORE` with `:INITIALIZE`; the mark
    // tells the compiler that the assignment after this `does` is that one.
    let form = if op == "does" && init.is_some() && name.starts_with(['@', '%']) {
        crate::ast::BinaryForm::DoesDeclInit
    } else {
        Default::default()
    };
    let mixin = Expr::Binary {
        left: Box::new(Expr::Var(name.to_string())),
        op: TokenKind::Ident(op.to_string()),
        right: Box::new(role),
        form,
    };
    let mut stmts = vec![decl, Stmt::Expr(mixin)];
    stmts.extend(init);
    Stmt::SyntheticBlock(stmts)
}
