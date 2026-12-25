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
use crate::value::Value;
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

/// The names `body` declares at its own level both as a type and as a scalar.
// Cost: O(n), n = statements at the body's own level.
pub(super) fn types_beside_scalars(body: &[Stmt]) -> HashSet<String> {
    let types: HashSet<String> = crate::ast::scope_members(body)
        .filter_map(declared_type)
        .collect();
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
    /// Compile the declaration `stmt` with `f`, keeping the entry of a scalar
    /// the same package body declared earlier under the type's name.
    // Cost: O(1) plus `f`.
    ///
    /// `under_value` says that the declaration leaves a value on the stack.
    pub(super) fn keep_scalar_beside_type(
        &mut self,
        stmt: &Stmt,
        under_value: bool,
        f: impl FnOnce(&mut Self),
    ) {
        let name = declared_type(stmt).filter(|name| self.scalar_beside_type(name));
        let Some(name) = name else {
            return f(self);
        };
        let name_idx = self.code.add_constant(Value::str(name));
        self.code.emit(OpCode::PushScalarBesideType(name_idx));
        f(self);
        self.code.emit(OpCode::PopScalarBesideType {
            name_idx,
            under_value,
        });
    }

    /// Whether the package body whose own level this is declares a scalar
    /// `name`.
    // Cost: O(1).
    fn scalar_beside_type(&self, name: &str) -> bool {
        if self.body_statement_unit {
            return self.types_beside_scalars.contains(name);
        }
        self.runtime_current_package() != "GLOBAL"
            && self
                .local_scopes
                .last()
                .is_some_and(|scope| scope.declares(name))
    }
}
