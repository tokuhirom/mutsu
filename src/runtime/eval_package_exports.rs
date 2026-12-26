//! The variables a package the `EVAL`'d unit itself declares exports, for the
//! undeclared-variable check: `module N { our $v is export(:t) = 3 }; import
//! N :t; $v` declares `$v` at the `import`, before anything runs.

use std::collections::{HashMap, HashSet};

use crate::ast::Stmt;
use crate::ast_visit::{Visit, walk_stmt, walk_stmts};
use crate::symbol::Symbol;

/// Each unit-declared package's exported variable names (in the form a
/// `VarDecl` carries them), keyed by the package's name as written and by its
/// full path. A declaration is exported out of every package around it. Tags
/// are not consulted: a name some `import` might bring in is declared, the
/// safe direction for an undeclared-variable check.
// Cost: O(n + v * d), n = size of the unit's AST, v = its exported variables,
// d = the packages around one.
pub(super) fn package_exported_vars(stmts: &[Stmt]) -> HashMap<String, Vec<String>> {
    let mut scan = PackageExports::default();
    walk_stmts(&mut scan, stmts);
    scan.exports
        .into_iter()
        .map(|(package, names)| (package, names.into_iter().collect()))
        .collect()
}

#[derive(Default)]
struct PackageExports {
    exports: HashMap<String, HashSet<String>>,
    /// The packages the walk is in, innermost last: the name as written and
    /// the full path.
    open: Vec<(Symbol, Symbol)>,
}

impl<'ast> Visit<'ast> for PackageExports {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::Package { name, .. } | Stmt::ClassDecl { name, .. } => {
                let path = match self.open.last() {
                    Some((_, outer)) => crate::qualified::qualified(*outer, *name),
                    None => *name,
                };
                self.open.push((*name, path));
                walk_stmt(self, stmt);
                self.open.pop();
                return;
            }
            Stmt::VarDecl {
                name,
                is_export: true,
                ..
            } => {
                for (written, path) in &self.open {
                    for package in [written, path] {
                        self.exports
                            .entry(package.resolve())
                            .or_default()
                            .insert(name.clone());
                    }
                }
            }
            _ => {}
        }
        walk_stmt(self, stmt);
    }
}
