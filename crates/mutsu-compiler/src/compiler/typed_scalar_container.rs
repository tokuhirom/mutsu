//! `my $x is T`: the variable's container is `T.new`, as for `my @a is T`. A
//! scalar has no `STORE` to hand an initializer to, so rakudo binds the object
//! in place of the `Scalar` and refuses every assignment, the declaration's own
//! included. That is the declaration `my $x := T.new`.

use super::Compiler;
use crate::ast::bind_decl::{BindKind, is_scalar_bind_name};
use crate::ast::{Expr, Stmt};
use crate::opcode::OpCode;

impl Compiler {
    /// Compile `decl` as a binding of its container when it names one with an
    /// `is` trait. `false` leaves the declaration to the ordinary path.
    // Cost: O(1) for a declaration without such a trait.
    pub(super) fn compile_typed_scalar_container(
        &mut self,
        decl: &Stmt,
        wants_value: bool,
    ) -> bool {
        let Some((bound, name, initializer)) = self.container_binding(decl) else {
            return false;
        };
        if wants_value {
            self.compile_expr(&Expr::DoStmt(Box::new(bound)));
        } else {
            self.compile_stmt(&bound);
        }
        if let Some(expr) = initializer {
            if wants_value {
                self.code.emit(OpCode::Pop);
            }
            let store = Expr::AssignExpr {
                name,
                expr: Box::new(expr),
                is_bind: false,
            };
            if wants_value {
                self.compile_expr(&store);
            } else {
                self.compile_stmt(&Stmt::Expr(store));
            }
        }
        true
    }

    /// `my $x is T = EXPR` as (`my $x := T.new`, `x`, `EXPR`).
    // Cost: O(n), n = length of the type's spelling, once per such declaration.
    fn container_binding(&self, decl: &Stmt) -> Option<(Stmt, String, Option<Expr>)> {
        let Stmt::VarDecl {
            name,
            expr,
            type_constraint: None,
            custom_traits,
            has_initializer,
            constant: None,
            bind: None,
            ..
        } = decl
        else {
            return None;
        };
        let [(container, None)] = custom_traits.as_slice() else {
            return None;
        };
        if !is_scalar_bind_name(name) || !self.trait_names_a_type(container) {
            return None;
        }
        let (stmts, _) = crate::parse_dispatch::parse_fragment(&format!("{container}.new")).ok()?;
        let object = stmts.into_iter().find_map(|stmt| match stmt {
            Stmt::Expr(object) => Some(object),
            _ => None,
        })?;
        let initializer = has_initializer.then(|| expr.clone());
        let mut bound = decl.clone();
        if let Stmt::VarDecl {
            expr,
            custom_traits,
            has_initializer,
            bind,
            ..
        } = &mut bound
        {
            *expr = object;
            custom_traits.clear();
            *has_initializer = false;
            *bind = Some(BindKind::Scalar);
        }
        Some((bound, name.clone(), initializer))
    }

    /// Whether the `is` trait `container` of a variable names a type: every trait
    /// of its own that a variable takes begins with a lower-case letter, and a
    /// type declared above the variable may as well.
    // Cost: O(s), s = lexical scopes around the declaration.
    fn trait_names_a_type(&self, container: &str) -> bool {
        if container.starts_with(char::is_uppercase) {
            return container != "DEPRECATED";
        }
        let key = (self.current_package.clone(), container.to_string());
        self.type_names_current_scope.contains_key(&key)
            || self
                .local_scopes
                .iter()
                .chain(&self.enclosing_scopes)
                .any(|frame| frame.declared_type(container).is_some())
    }
}
