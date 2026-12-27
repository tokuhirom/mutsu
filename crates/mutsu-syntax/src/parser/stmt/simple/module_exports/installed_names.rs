//! The names a `use` of a module puts in the scope it stands in, which a
//! declaration of that scope cannot take (#25116): the types and terms the
//! module declares outside every package, and those it exports.

use crate::ast::parsed::ParsedStmt;
use crate::ast::{ConstantSigil, PackageKind, Stmt};
use crate::ast_visit::{Visit, walk_stmt, walk_stmts};
use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

/// One such name.
#[derive(Clone, Debug, PartialEq, serde::Serialize, serde::Deserialize)]
pub struct InstalledName {
    pub name: String,
    /// A role, which the importer can declare more variants of.
    pub role: bool,
    /// Declared in no package, so that a `need` brings it too.
    pub global: bool,
    /// The tags it is exported under.
    pub tags: Vec<String>,
}

thread_local! {
    /// The names of each module a `use` in the unit being parsed named.
    static INSTALLED: RefCell<HashMap<String, Rc<[InstalledName]>>> = RefCell::new(HashMap::new());
}

/// Records the names `module` installs. A parse that cannot find the module's
/// source, or is inside its scan, records nothing: what an earlier one found
/// stays.
// Cost: O(n), n = length of `module`.
pub(super) fn record(module: &str, names: Rc<[InstalledName]>) {
    INSTALLED.with(|m| m.borrow_mut().insert(module.to_string(), names));
}

/// Records those of `module` when it is `Test`, whose source no `use` scans,
/// and answers whether it is.
// Cost: O(1).
pub(super) fn record_test_module(module: &str) -> bool {
    if module != "Test" {
        return false;
    }
    let name = InstalledName {
        name: module.to_string(),
        role: false,
        global: true,
        tags: Vec::new(),
    };
    record(module, Rc::from([name]));
    super::register_imported_type(module);
    true
}

/// The names that a `use` of `module` with `tags`, or a `need` of it (`None`),
/// installs.
// Cost: O(n * t), n = names of the module, t = tags.
pub fn installed_by(module: &str, tags: Option<&[String]>) -> Vec<InstalledName> {
    let names = INSTALLED.with(|m| m.borrow().get(module).cloned());
    let mut names = names.map(|names| names.to_vec()).unwrap_or_default();
    names.retain(|name| {
        let exported = !name.tags.is_empty();
        name.global
            || exported && tags.is_some_and(|t| super::exported_types::imports(&name.tags, t))
    });
    names
}

/// The names the module with the statements `stmts` installs.
// Cost: O(n), n = size of the module.
pub(super) fn of_module(stmts: &[Stmt]) -> Vec<InstalledName> {
    let mut scan = Names::default();
    walk_stmts(&mut scan, stmts);
    scan.out
}

#[derive(Default)]
struct Names {
    out: Vec<InstalledName>,
    /// Inside a package.
    packaged: bool,
}

impl Names {
    /// Notes the declaration of `name`: `lexical` when it is one of its block
    /// only, `tags` those of its `is export`.
    // Cost: O(l + t), l = length of the name, t = tags.
    fn note(&mut self, name: &str, role: bool, lexical: bool, tags: Option<&[String]>) {
        if name.is_empty() || name.starts_with("__") {
            return;
        }
        let global = !lexical && !self.packaged && !name.contains("::");
        if !global && tags.is_none() {
            return;
        }
        let tags = match tags {
            Some([]) => vec!["DEFAULT".to_string()],
            Some(tags) => tags.to_vec(),
            None => Vec::new(),
        };
        self.out.push(InstalledName {
            name: name.rsplit("::").next().unwrap_or(name).to_string(),
            role,
            global,
            tags,
        });
    }

    /// Notes the package-like declaration `stmt`, exported under `tags`.
    // Cost: as `note`.
    fn note_package(&mut self, stmt: &Stmt, tags: Option<&[String]>) {
        match stmt {
            Stmt::ClassDecl {
                name,
                name_expr: None,
                is_lexical,
                export_tags,
                marks,
                ..
            } if !marks.anon => {
                let tags = tags.or(export_tags.as_deref());
                self.note(name.as_str(), false, *is_lexical, tags);
            }
            Stmt::RoleDecl {
                name,
                is_lexical,
                is_export,
                export_tags,
                marks,
                ..
            } if !marks.anon => {
                let tags = tags.or(is_export.then_some(export_tags));
                self.note(name.as_str(), true, *is_lexical, tags);
            }
            // The importer can open a plain package again.
            Stmt::Package {
                name, kind, is_my, ..
            } if *kind != PackageKind::Package => {
                self.note(name.as_str(), false, *is_my, tags);
            }
            _ => {}
        }
    }
}

impl<'ast> Visit<'ast> for Names {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::ClassDecl { is_unit, .. } | Stmt::Package { is_unit, .. } => {
                self.note_package(stmt, None);
                let outside = std::mem::replace(&mut self.packaged, true);
                walk_stmt(self, stmt);
                self.packaged = outside || *is_unit;
                return;
            }
            Stmt::RoleDecl { .. } => {
                self.note_package(stmt, None);
                let outside = std::mem::replace(&mut self.packaged, true);
                walk_stmt(self, stmt);
                self.packaged = outside;
                return;
            }
            Stmt::PackageHeaderGroup(_) => {
                if let Some((declaration, header)) = crate::ast::package_header::unwrap(stmt)
                    && let Some(tags) = &header.export_tags
                {
                    self.note_package(declaration, Some(tags));
                }
            }
            // The same declaration as a scan's parse keeps it.
            Stmt::Ast(node) => {
                if let ParsedStmt::PackageHeader { decl, header, .. } = node.as_ref()
                    && let Some(tags) = &header.export_tags
                {
                    self.note_package(decl, Some(tags));
                }
            }
            Stmt::SubsetDecl {
                name,
                is_my,
                is_export,
                export_tags,
                ..
            } => {
                let tags = is_export.then_some(export_tags.as_slice());
                self.note(name.as_str(), false, *is_my, tags);
            }
            Stmt::EnumDecl {
                name,
                variants,
                is_my,
                is_export,
                export_tags,
                ..
            } => {
                let tags = is_export.then_some(export_tags.as_slice());
                self.note(name.as_str(), false, *is_my, tags);
                for value in crate::parser::enum_value_names(variants) {
                    self.note(&value, false, *is_my, tags);
                }
            }
            Stmt::VarDecl {
                name,
                constant: Some(ConstantSigil::Term),
                is_our,
                is_export,
                export_tags,
                ..
            } => {
                let tags = is_export.then_some(export_tags.as_slice());
                self.note(name, false, !*is_our, tags);
            }
            _ => {}
        }
        walk_stmt(self, stmt);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn names(source: &str) -> Vec<String> {
        let (stmts, _) = crate::parser::parse_program_partial_unfinalized(source);
        of_module(&stmts).into_iter().map(|n| n.name).collect()
    }

    #[test]
    fn global_and_exported_names_are_installed() {
        assert_eq!(names("class A { class B { } }; my class C { }"), ["A"]);
        assert_eq!(names("my class C is export { }"), ["C"]);
        assert_eq!(names("class Q::R is export { }"), ["R"]);
        assert_eq!(
            names("unit module M; class A { }; class B is export { }"),
            ["M", "B"]
        );
        assert_eq!(names("enum E <a b>; package P { }"), ["E", "a", "b"]);
    }
}
