//! The names a `use` of a module puts in the scope it stands in, which a
//! declaration of that scope cannot take (#25116, #25187): the types and terms
//! the module declares outside every package, and the types, terms, routines
//! and variables it exports. A routine or a variable has its sigil (`&f`).

use crate::ast::parsed::ParsedStmt;
use crate::ast::{ConstantSigil, Expr, PackageKind, Stmt};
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
    /// A `multi` or a `proto`, which the importer can add candidates to.
    pub family: bool,
    /// Declared in no package, so that a `need` brings it too.
    pub global: bool,
    /// A constant set to no literal (`constant K = Other::K`, `constant W =
    /// $*DISTRO.is-win`), which can be the very object that another module
    /// exports. A literal is an object of its own.
    pub alias: bool,
    /// The tags it is exported under.
    pub tags: Vec<String>,
}

thread_local! {
    /// The names of each module a `use` in the unit being parsed named.
    static INSTALLED: RefCell<HashMap<String, Rc<[InstalledName]>>> = RefCell::new(HashMap::new());
    /// The names with a sigil that the `sub EXPORT` of each module gave every
    /// `use` of it so far.
    static HOOKED: RefCell<HashMap<String, Vec<String>>> = RefCell::new(HashMap::new());
}

/// Records the names `module` installs. A parse that cannot find the module's
/// source, or is inside its scan, records nothing: what an earlier one found
/// stays.
// Cost: O(n), n = length of `module`.
pub(super) fn record(module: &str, names: Rc<[InstalledName]>) {
    INSTALLED.with(|m| m.borrow_mut().insert(module.to_string(), names));
}

/// The routines `Test` exports that are no `multi`.
const TEST_ONLY_SUBS: [&str; 7] = [
    "MONKEY-SEE-NO-EVAL",
    "bail-out",
    "diag",
    "done-testing",
    "fails-like",
    "skip-rest",
    "throws-like",
];

/// Records what the `sub EXPORT` of `module` returned for one `use`. Uses with
/// other arguments can return other names: those that all of them got stay.
// Cost: O(k * n), k = `keys`, n = the names of an earlier `use`.
pub(super) fn record_hooked(module: &str, keys: &[String]) {
    let mut names: Vec<String> = keys.to_vec();
    names.retain(|key| key.len() > 1 && key.starts_with(['$', '@', '%', '&']));
    HOOKED.with(|m| {
        let mut m = m.borrow_mut();
        match m.get_mut(module) {
            Some(earlier) => earlier.retain(|name| names.contains(name)),
            None => {
                m.insert(module.to_string(), names);
            }
        }
    });
}

/// Records those of `module` when it is `Test`, whose source no `use` scans,
/// and answers whether it is.
// Cost: O(e), e = the routines `Test` exports.
pub(super) fn record_test_module(module: &str) -> bool {
    if module != "Test" {
        return false;
    }
    let own = InstalledName {
        name: module.to_string(),
        role: false,
        family: false,
        global: true,
        alias: false,
        tags: Vec::new(),
    };
    let routines = super::TEST_EXPORTS.iter().map(|name| InstalledName {
        name: format!("&{name}"),
        role: false,
        family: !TEST_ONLY_SUBS.contains(name),
        global: false,
        alias: false,
        tags: vec!["DEFAULT".to_string()],
    });
    record(module, std::iter::once(own).chain(routines).collect());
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
    if tags.is_some() {
        // Whether a routine of a hook is a `multi` is not known.
        let hooked = HOOKED.with(|m| m.borrow().get(module).cloned());
        names.extend(hooked.into_iter().flatten().map(|name| InstalledName {
            name,
            role: false,
            family: true,
            global: false,
            alias: false,
            tags: Vec::new(),
        }));
    }
    names
}

/// The names the module with the statements `stmts` installs.
// Cost: O(n), n = size of the module.
pub(super) fn of_module(stmts: &[Stmt]) -> Vec<InstalledName> {
    let mut scan = Names::default();
    walk_stmts(&mut scan, stmts);
    scan.out
}

/// The names an `import` of the package with the body `body`, which stands in
/// the importing unit itself, can install.
// Cost: O(n), n = size of the body.
pub fn of_package(body: &[Stmt]) -> Rc<[InstalledName]> {
    let mut scan = Names {
        packaged: true,
        ..Names::default()
    };
    walk_stmts(&mut scan, body);
    scan.out.into()
}

/// The names of `names` that an `import` with `tags` installs.
// Cost: O(n * t), n = `names`, t = tags.
pub fn exported_under(names: &[InstalledName], tags: &[String]) -> Vec<InstalledName> {
    let mut names = names.to_vec();
    names.retain(|name| !name.tags.is_empty() && super::exported_types::imports(&name.tags, tags));
    names
}

#[derive(Default)]
struct Names {
    out: Vec<InstalledName>,
    /// Inside a package.
    packaged: bool,
}

/// The tags of an `is export` with the written `tags`.
// Cost: O(t), t = tags.
fn written_tags(tags: Option<&[String]>) -> Vec<String> {
    match tags {
        Some([]) => vec!["DEFAULT".to_string()],
        Some(tags) => tags.to_vec(),
        None => Vec::new(),
    }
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
        self.out.push(InstalledName {
            name: name.rsplit("::").next().unwrap_or(name).to_string(),
            role,
            family: false,
            global,
            alias: false,
            tags: written_tags(tags),
        });
    }

    /// Notes the exported routine `name`, or the exported variable with its
    /// sigil.
    // Cost: O(l + t), l = length of the name, t = tags.
    fn note_exported(&mut self, name: String, family: bool, tags: &[String]) {
        if name.contains("::") && !name.contains(":<") {
            return;
        }
        self.out.push(InstalledName {
            name,
            role: false,
            family,
            global: false,
            alias: false,
            tags: written_tags(Some(tags)),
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
                expr,
                ..
            } => {
                let tags = is_export.then_some(export_tags.as_slice());
                let noted = self.out.len();
                self.note(name, false, !*is_our, tags);
                if let Some(constant) = self.out.get_mut(noted) {
                    constant.alias = !matches!(expr, Expr::Literal(_));
                }
            }
            Stmt::VarDecl {
                name,
                is_export: true,
                export_tags,
                marks,
                ..
            } if !marks.sigilless_decl => {
                let name = match name.starts_with(['$', '@', '%', '&']) {
                    true => name.clone(),
                    false => format!("${name}"),
                };
                self.note_exported(name, false, export_tags);
            }
            Stmt::SubDecl {
                name,
                name_expr: None,
                multi,
                is_export: true,
                export_tags,
                ..
            } => self.note_exported(format!("&{name}"), *multi, export_tags),
            Stmt::ProtoDecl {
                name,
                is_export: true,
                export_tags,
                ..
            } => self.note_exported(format!("&{name}"), true, export_tags),
            Stmt::MethodDecl {
                name,
                name_expr: None,
                is_export: true,
                export_tags,
                ..
            }
            | Stmt::TokenDecl {
                name,
                is_export: true,
                export_tags,
                ..
            } => self.note_exported(format!("&{name}"), false, export_tags),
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
        assert_eq!(
            names("sub f { }; sub g is export { }; our $x is export; multi m is export { }"),
            ["&g", "$x", "&m"]
        );
    }
}
