//! `role R { our $x }`: a declaration that would install a package symbol from
//! a role's body, refused before the program runs, wherever the role is
//! written. The registration of a role repeats the check for a role no such
//! pass saw (a module's).

use crate::ast::Stmt;
use crate::ast_visit::{Visit, walk_stmt, walk_stmts};
use crate::value::{RuntimeError, RuntimeErrorCode, Value, ValueMap};

/// Refuses the first role of the unit that declares an `our` symbol.
// Cost: O(n * d), n = size of the unit's AST, d = roles nested in each other.
pub(crate) fn check_roles_declare_no_our(stmts: &[Stmt]) -> Result<(), RuntimeError> {
    let mut check = OurInRoles {
        line: 0,
        found: None,
    };
    walk_stmts(&mut check, stmts);
    check.found.map_or(Ok(()), Err)
}

/// `X::Declaration::OurScopeInRole` for a declaration of the kind `declaration`.
// Cost: O(1).
pub(crate) fn our_scope_in_role(declaration: &str) -> RuntimeError {
    let mut attrs = ValueMap::default();
    attrs.insert("declaration".to_string(), Value::str_from(declaration));
    attrs.insert(
        "message".to_string(),
        Value::str(format!(
            "Cannot declare our-scoped {declaration} inside of a role\n\
             (the scope inside of a role is generic, so there is no unambiguous\n\
             package to install the symbol in)"
        )),
    );
    RuntimeError::typed("X::Declaration::OurScopeInRole", attrs)
}

struct OurInRoles {
    line: i64,
    found: Option<RuntimeError>,
}

impl<'ast> Visit<'ast> for OurInRoles {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found.is_some() {
            return;
        }
        match stmt {
            Stmt::SetLine(line, _) => self.line = *line,
            Stmt::RoleDecl { body, .. } => {
                if let Some(kind) = crate::ast::role_our_scope::first_our_scoped_in_role(body) {
                    let mut error = our_scope_in_role(kind);
                    error.set_code(Some(RuntimeErrorCode::ParseGeneric));
                    error.set_line(usize::try_from(self.line).ok().filter(|&line| line > 0));
                    self.found = Some(error);
                    return;
                }
            }
            _ => {}
        }
        walk_stmt(self, stmt);
    }
}
