//! `import M` of the constants a package of the same file exports.
//!
//! An imported constant is a term of the importer, ahead of a core term of its
//! name: `module M { constant e is export = 5 }; import M; say e`.

use std::cell::RefCell;
use std::collections::HashMap;

use super::enum_values::{exported_by_default, import_admits};
use super::register_imported_value_term;
use crate::ast::Stmt;
use crate::ast_visit::{Visit, walk_stmt, walk_stmts};

/// A constant and the tags it is exported under.
type ExportedTerm = (String, Vec<String>);

thread_local! {
    /// The exported constants of each package parsed in this file.
    static INLINE_MODULE_TERMS: RefCell<HashMap<String, Vec<ExportedTerm>>> =
        RefCell::new(HashMap::new());
}

struct ExportedTerms(Vec<ExportedTerm>);

impl<'ast> Visit<'ast> for ExportedTerms {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::VarDecl {
            name,
            constant,
            is_export: true,
            export_tags,
            ..
        } = stmt
            && crate::term_names::is_term_constant_decl(name, *constant)
        {
            self.0.push((name.clone(), export_tags.clone()));
        }
        walk_stmt(self, stmt);
    }
}

/// Record the constants that the package `module` with the statements `body`
/// exports.
// Cost: O(n), n = size of the AST of `body`.
pub fn register_inline_module_terms(module: &str, body: &[Stmt]) {
    let mut found = ExportedTerms(Vec::new());
    walk_stmts(&mut found, body);
    if !found.0.is_empty() {
        INLINE_MODULE_TERMS.with(|m| {
            m.borrow_mut()
                .entry(module.to_string())
                .or_default()
                .extend(found.0);
        });
    }
}

/// `import module :TAGS`: the constants it brings in are terms of this scope.
// Cost: O(t), t = the exported constants of `module`.
pub fn import_inline_module_terms(module: &str, tags: &[String]) {
    let terms = INLINE_MODULE_TERMS.with(|m| m.borrow().get(module).cloned());
    for (name, exported_under) in terms.into_iter().flatten() {
        if exported_by_default(&exported_under) || import_admits(&exported_under, tags) {
            register_imported_value_term(&name);
        }
    }
}
