//! The compile-time refusal of a `self` that stands where no object is
//! (`class A { say self }`), `X::Syntax::Self::WithoutObject` (#24281).
//!
//! Rakudo resolves `self` while it parses, so the program never starts. A
//! method, a regex and an attribute's initializer have a `self`, and so has
//! everything nested in them; a class body, a routine and the mainline have
//! none of their own.

use super::*;
use crate::ast::{ParamDef, RoutineDeclarator, attr_twigils};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_param, walk_stmt};

/// Finds the first `self` without an object.
#[derive(Default)]
struct ObjectlessSelf {
    line: i64,
    /// The line of the `self`.
    found: Option<i64>,
}

impl<'ast> Visit<'ast> for ObjectlessSelf {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found.is_some() {
            return;
        }
        match stmt {
            Stmt::SetLine(line, _) => self.line = *line,
            // `self = 3`; the name of `$self = 3` is spelled the same.
            Stmt::Assign {
                name,
                target_is_sigilless: true,
                ..
            } if name == "self" => {
                self.found = Some(self.line);
                return;
            }
            _ if crate::ast::method_sub_form::is_sub_form(stmt) => return,
            Stmt::MethodDecl { .. }
            | Stmt::TokenDecl { .. }
            | Stmt::RuleDecl { .. }
            | Stmt::ProtoDecl {
                is_method: true, ..
            } => return,
            // An attribute's initializer has a `self`; `my $.a = self` and
            // `our $.a = self` declare no attribute of an object.
            // Its `where` and `is default` are evaluated with the class.
            Stmt::HasDecl {
                is_our: false,
                is_my: false,
                where_constraint,
                is_default,
                ..
            } => {
                for expr in where_constraint.as_deref().into_iter().chain(is_default) {
                    self.visit_expr(expr);
                }
                return;
            }
            _ => {}
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found.is_some() {
            return;
        }
        if let Expr::AnonSubParams {
            declarator: RoutineDeclarator::Method | RoutineDeclarator::Submethod,
            ..
        } = expr
        {
            return;
        }
        walk_expr(self, expr);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        let names_self = match kind {
            NameKind::Term => name == "self",
            NameKind::AssignTarget => name == "\\self",
            _ => false,
        };
        if names_self && self.found.is_none() {
            self.found = Some(self.line);
        }
    }
}

/// Whether a unit declares a term `self` (`my \self`, `-> \self { }`). A `sub
/// self` is none: only `self()` calls it.
#[derive(Default)]
struct DeclaresSelf(bool);

impl<'ast> Visit<'ast> for DeclaresSelf {
    fn visit_param(&mut self, param: &'ast ParamDef) {
        self.0 |= param.name == "self" && !param.is_implicit_invocant();
        walk_param(self, param);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        self.0 |= matches!(
            kind,
            NameKind::VarDecl | NameKind::Decl | NameKind::BlockParam
        ) && name.trim_start_matches('\\') == "self";
    }
}

/// Refuses a unit that uses `self`, or an attribute through its twigil, where
/// no object is.
// Cost: O(n), n = size of the unit's AST.
pub(crate) fn check_objectless_self(stmts: &[Stmt]) -> Result<(), RuntimeError> {
    // `$.x` is a call on `self`, but named by the variable.
    if let Some((variable, line)) = attr_twigils::mainline_attr_twigil(stmts) {
        return Err(super::system_eval_vars::no_self_error_at(variable, line));
    }
    let mut scan = ObjectlessSelf::default();
    scan.visit_stmts(stmts);
    let Some(line) = scan.found else {
        return Ok(());
    };
    let mut declares = DeclaresSelf::default();
    declares.visit_stmts(stmts);
    if declares.0 {
        return Ok(());
    }
    let message = Value::str("'self' used where no object is available".to_string());
    let mut attrs = ValueMap::default();
    attrs.insert("message".to_string(), message);
    let mut error = RuntimeError::typed("X::Syntax::Self::WithoutObject", attrs);
    error.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
    if line > 0 {
        error.set_line(Some(line as usize));
    }
    Err(error)
}
