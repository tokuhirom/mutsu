//! A package declared as a type argument of a declaration's type
//! (`my Positional[my class X1 { }] $t`) runs ahead of the declaration.

use super::Stmt;

/// The package declarations, then the declaration that names them in its type.
// Cost: O(p), p = package declarations.
pub fn declare_ahead(packages: impl IntoIterator<Item = Stmt>, decl: Stmt) -> Stmt {
    let mut stmts: Vec<Stmt> = packages.into_iter().collect();
    stmts.push(decl);
    Stmt::SyntheticBlock(stmts)
}
