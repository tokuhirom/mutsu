//! What a `use` puts in its scope against what the scope declares: `use Test;
//! class Test { }` (#25116), `use Test; sub ok { }` (#25187).

use super::redeclared::{Declared, RoutineKind};
use super::redeclared_type::DeclaredType;
use super::{Ctx, ScopeDiagnostic};
use crate::ast::{Expr, PackageKind, Stmt};
use crate::parser::InstalledName;

/// A name a `use` has put in a scope.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Imported {
    /// A role, which has variants of one name.
    role: bool,
    /// A `multi` or a `proto`.
    family: bool,
    /// A constant that another module can set to the very same object.
    alias: bool,
    module: String,
}

/// Whether `name` is a routine's or a variable's, which has its sigil.
// Cost: O(1).
fn has_sigil(name: &str) -> bool {
    name.starts_with(['$', '@', '%', '&'])
}

/// The tags that a `use` or an `import` with the written `tags` asks for: one
/// with arguments and no tag (`use M ()`, `use M "x"`) imports nothing by
/// default.
// Cost: O(t), t = tags.
fn asked_tags(tags: &[String], arg: &Option<Expr>) -> Vec<String> {
    match arg {
        Some(_) if tags.is_empty() => vec!["MANDATORY".to_string()],
        _ => tags.to_vec(),
    }
}

impl Ctx {
    /// Records what an `import` of the package `stmt` installs. One in another
    /// package of the unit is not looked up.
    // Cost: O(n), n = size of the package at the top of the unit; O(1) for any
    // other statement.
    pub(super) fn note_own_exports(&mut self, stmt: &Stmt) {
        if let Stmt::Package {
            name,
            kind: PackageKind::Module | PackageKind::Package,
            is_unit: false,
            body,
            ..
        } = stmt
            && self.in_no_package()
        {
            let names = crate::parser::of_package(body);
            if !names.is_empty() {
                self.own_exports.insert(name.to_string(), names);
            }
        }
    }

    /// The names that `stmt`, a `use`, a `need` or an `import`, installs, with
    /// the module.
    // Cost: O(n), n = the names of the module.
    fn installed_names<'s>(&self, stmt: &'s Stmt) -> Option<(&'s str, Vec<InstalledName>)> {
        Some(match stmt {
            Stmt::Use {
                module,
                tags,
                arg,
                condition: None,
                ..
            } => {
                let tags = asked_tags(tags, arg);
                (module, crate::parser::installed_by(module, Some(&tags)))
            }
            Stmt::Need { module } => (module, crate::parser::installed_by(module, None)),
            Stmt::Import { module, tags, arg } => {
                let tags = asked_tags(tags, arg);
                match self.own_exports.get(module) {
                    Some(names) => (module, crate::parser::exported_under(names, &tags)),
                    None => {
                        let mut names = crate::parser::installed_by(module, Some(&tags));
                        names.retain(|name| !name.global);
                        (module, names)
                    }
                }
            }
            _ => return None,
        })
    }

    /// Records the names that `stmt`, a `use`, a `need` or an `import`,
    /// installs in the innermost scope, and refuses one that the scope has
    /// declared.
    // Cost: O(n), n = the names.
    pub(super) fn note_imported_names(&mut self, stmt: &Stmt) {
        if self.repeats_declaration {
            return;
        }
        let Some((module, names)) = self.installed_names(stmt) else {
            return;
        };
        for installed in names {
            self.note_imported_name(module, installed);
        }
    }

    /// Records one of them.
    // Cost: O(l), l = length of the name.
    fn note_imported_name(&mut self, module: &str, installed: InstalledName) {
        let name = installed.name;
        let term = self.has_lexical_term(&name);
        let Some(scope) = self.own_scope_mut() else {
            return;
        };
        let own = scope.types.get(&name);
        // A stub that the scope has is still completed by its own type.
        if own.is_some_and(DeclaredType::is_stub) {
            return;
        }
        let declared = own.is_some();
        let taken = match scope.symbols.get(name.as_str()) {
            Some(Declared::Variable(_)) => has_sigil(&name),
            Some(Declared::Routine { kind, .. }) => !kind.is_family(),
            Some(Declared::Implied) | None => false,
        };
        let now = Imported {
            role: installed.role,
            family: installed.family,
            alias: installed.alias,
            module: module.to_string(),
        };
        let earlier = scope.imported.insert(name.clone(), now);
        if self.found.is_some() {
            return;
        }
        if let Some(earlier) = earlier {
            // Two modules each export a variable or a type of their own. Two
            // routines are the import's to refuse.
            let distinct = earlier.module != module
                && !installed.global
                && !installed.tags.is_empty()
                && !name.starts_with('&')
                && !earlier.alias
                && !installed.alias
                && !(earlier.role && installed.role);
            if distinct {
                self.refuse_import(name);
            }
        } else if term || taken {
            self.refuse_term_and_type(&name);
        } else if declared {
            self.refuse_import(name);
        }
    }

    /// Reports the statement the walk is at, which imports `name` where the
    /// scope has one.
    // Cost: O(1).
    fn refuse_import(&mut self, name: String) {
        let at = self.statement.is_some().then_some(self.statement.from);
        self.found = Some(ScopeDiagnostic::RedeclaredSymbol(name, self.line, at));
    }

    /// Whether a `use` has put `name` in the innermost scope, where the type
    /// `now` cannot be declared any more.
    // Cost: O(1) expected.
    pub(super) fn is_imported_type(&self, name: &str, now: &DeclaredType) -> bool {
        self.imported_name(name)
            .is_some_and(|earlier| !(earlier.role && now.is_role()))
    }

    /// What a `use` has put in the innermost scope as `name`.
    // Cost: O(1) expected.
    pub(super) fn imported_name(&self, name: &str) -> Option<&Imported> {
        self.own_scope()?.imported.get(name)
    }

    /// Refuses the declaration of the variable `symbol`, which has its sigil,
    /// when a `use` has put one of that name in the scope.
    // Cost: O(l), l = length of the name.
    pub(super) fn refuse_imported_variable(&mut self, symbol: &str) {
        if has_sigil(symbol) && !self.repeats_declaration && self.imported_name(symbol).is_some() {
            self.refuse_term_and_type(symbol);
        }
    }

    /// Refuses the declaration of a routine `&NAME` of the kind `kind` when a
    /// `use` has put a routine of that name in the scope which it may not
    /// stand beside.
    // Cost: O(l), l = length of the name.
    pub(super) fn refuse_imported_routine(&mut self, symbol: &str, kind: RoutineKind) {
        if self.repeats_declaration || self.found.is_some() {
            return;
        }
        let Some(earlier) = self.imported_name(symbol) else {
            return;
        };
        match kind {
            RoutineKind::Multi if earlier.family => {}
            RoutineKind::Multi | RoutineKind::Proto => {
                let (line, at) = self.scope_start();
                let name = symbol.trim_start_matches('&').to_string();
                self.found = Some(ScopeDiagnostic::RedeclaredRoutine(name, line, at));
            }
            RoutineKind::Only | RoutineKind::Stub => self.refuse_term_and_type(symbol),
        }
    }
}
