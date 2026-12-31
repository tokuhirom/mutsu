//! A type and a `$`-scalar one package body declares under the same name
//! (`class A { my $Local = 1; my class Local { } }`).
//!
//! The declaration of a type binds its short name in the env, under the very
//! key the scalar is read by. The body's routines read the scalar through that
//! key, so the compiler puts the scalar's entry back after the type is
//! declared. The type is found by the ways that do not use the key
//! (`OpCode::GetBareWordOverScalar`).

use super::Compiler;
use crate::ast::Stmt;
use crate::opcode::OpCode;
use crate::value::{Value, ValueView};
use std::collections::HashSet;

/// The short name of the type `stmt` declares.
// Cost: O(1), plus the text of the name.
fn declared_type(stmt: &Stmt) -> Option<String> {
    match stmt {
        Stmt::ClassDecl { name, .. }
        | Stmt::RoleDecl { name, .. }
        | Stmt::EnumDecl { name, .. }
        | Stmt::SubsetDecl { name, .. } => Some(name.resolve()),
        _ => None,
    }
}

/// The names of the types `body` declares at its own level.
// Cost: O(n), n = statements at the body's own level.
pub(super) fn body_types(body: &[Stmt]) -> HashSet<String> {
    crate::ast::scope_members(body)
        .filter_map(declared_type)
        .collect()
}

/// The names `body` declares at its own level both as a type and as a scalar.
// Cost: O(n), n = statements at the body's own level.
pub(super) fn types_beside_scalars(body: &[Stmt]) -> HashSet<String> {
    let types = body_types(body);
    if types.is_empty() {
        return types;
    }
    crate::ast::scope_members(body)
        .filter_map(|stmt| match stmt {
            Stmt::VarDecl { name, .. } if types.contains(name) => Some(name.clone()),
            _ => None,
        })
        .collect()
}

impl Compiler {
    /// Before the declaration `stmt`: push the entry of a scalar the same
    /// package body declared earlier under the type's name. The answer goes to
    /// [`Self::pop_scalar_beside_type`].
    // Cost: O(1).
    pub(super) fn push_scalar_beside_type(&mut self, stmt: &Stmt) -> Option<u32> {
        let name = declared_type(stmt).filter(|name| self.scalar_beside_type(name))?;
        let name_idx = self.code.add_constant(Value::str(name));
        self.code.emit(OpCode::PushScalarBesideType(name_idx));
        Some(name_idx)
    }

    /// After that declaration: put the entry back. `under_value` says that the
    /// declaration left a value on the stack.
    // Cost: O(1).
    pub(super) fn pop_scalar_beside_type(&mut self, kept: Option<u32>, under_value: bool) {
        if let Some(name_idx) = kept {
            let outer = !self.body_statement_unit
                && match self.code.constants[name_idx as usize].view() {
                    ValueView::Str(name) => !self
                        .local_scopes
                        .last()
                        .is_some_and(|scope| scope.declares(&name)),
                    _ => false,
                };
            self.code.emit(OpCode::PopScalarBesideType {
                name_idx,
                under_value,
                outer,
            });
        }
    }

    /// Whether the declaration statement `stmt` leaves a value on the stack.
    // Cost: O(1).
    pub(super) fn declaration_leaves_value(stmt: &Stmt) -> bool {
        matches!(stmt, Stmt::EnumDecl { .. })
    }

    /// Whether the package body whose own level this is declares a scalar
    /// `name`.
    // Cost: O(s + log n), s = open scopes, n = names around an `EVAL`.
    fn scalar_beside_type(&self, name: &str) -> bool {
        if self.body_statement_unit {
            return self.types_beside_scalars.contains(name);
        }
        // A name read at run time (`EVAL '$Dir'`, `::('$Dir')`) finds the
        // scalar of an outer block by the key, too (#25252).
        !self.names_sigilless_binding(name)
            && (self.local_scopes.iter().any(|scope| scope.declares(name))
                || self.outside_eval_scope_declares(name))
    }
}
