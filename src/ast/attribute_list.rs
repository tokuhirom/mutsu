//! Attribute declarations written as one statement: the grouped
//! `has ($.a, $.b)`, the nested colon arglist `has Int $.a: has Str $.b`, and
//! one attribute with its compound initializer `has $!g //= 5`.
//!
//! Each lowers to a flat [`Stmt::AttributeDeclGroup`]: the class-body
//! attribute discovery flattens one level only, and a statement modifier on
//! the declaration (`rakuast::modifier_lower`) must know it is one.

use super::Stmt;

/// `has ($.a, $.b)` / `has Int $.a: has Str $.b`: the attribute
/// declarations, in the order the parser keeps them
/// (`ParsedStmt::AttributeGroup` / `ParsedStmt::AttributeColonArglist`).
// Cost: O(1).
pub(crate) fn expand(attributes: Vec<Stmt>) -> Stmt {
    Stmt::AttributeDeclGroup(attributes)
}

/// `has $!g OP= EXPR`: the attribute declaration `decl`, then `assign`, the
/// attribute's own compound-initializer expansion.
// Cost: O(1).
pub(crate) fn compound(decl: Stmt, assign: Stmt) -> Stmt {
    Stmt::AttributeDeclGroup(vec![decl, assign])
}
