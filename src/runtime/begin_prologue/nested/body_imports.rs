//! What the `use` and `require` statements of a `BEGIN` body bring into it:
//! the body's own names, not its unit's.

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};

/// The routine names the `use` statements of a `BEGIN` body import, and the
/// packages its `require`s load.
#[derive(Default)]
pub(super) struct BodyImports {
    pub(super) names: Vec<String>,
    /// The packages a `require` of the body names literally, and the routines
    /// it imports (`require M <&f>`), by name without the sigil.
    pub(super) required: Vec<String>,
}

impl<'ast> Visit<'ast> for BodyImports {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::Use { imports, .. } = stmt {
            self.names.extend(imports.iter().cloned());
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Expr::Call { name, args, .. } = expr
            && crate::sym_in!(*name, "require")
        {
            for arg in args {
                let Expr::Literal(value) = arg else { continue };
                match value.view() {
                    crate::value::ValueView::Package(module) => {
                        self.required.push(module.resolve());
                    }
                    crate::value::ValueView::Str(symbol) => {
                        let name = symbol.strip_prefix('&').unwrap_or(&symbol);
                        self.required.push(name.to_string());
                    }
                    _ => {}
                }
            }
        }
        walk_expr(self, expr);
    }
}
