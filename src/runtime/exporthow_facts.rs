//! The `package EXPORTHOW { ... }` entries a unit declares, kept per loaded
//! module so `CompUnit::Handle.export-how-package` can publish them (#14173).

use super::*;
use crate::ast::Stmt;

/// The attribute of a unit's `EXPORTHOW` stash naming the unit
/// (`exporthow_stash_of_unit`).
const EXPORTHOW_UNIT_ATTR: &str = "exporthow-unit";

impl Interpreter {
    /// The `(directive, declarator)` pairs the unit's top-level
    /// `package EXPORTHOW` declares: `package DECLARE { constant pokemon =
    /// ... }` gives `("DECLARE", "pokemon")`, and a member spelled
    /// `DECLARE::pokemon` the same.
    // Cost: O(m), m = members of the unit's `EXPORTHOW` packages.
    pub(crate) fn collect_exporthow_declares(stmts: &[Stmt]) -> Vec<(String, String)> {
        let mut out = Vec::new();
        for stmt in stmts {
            let Stmt::Package { name, body, .. } = stmt else {
                continue;
            };
            if name.resolve() != "EXPORTHOW" {
                continue;
            }
            for member in body {
                match member {
                    Stmt::Package {
                        name: directive,
                        body: inner,
                        ..
                    } => {
                        for decl in inner {
                            if let Some(declarator) = Self::declared_member_name(decl) {
                                out.push((directive.resolve(), declarator));
                            }
                        }
                    }
                    other => {
                        if let Some(full) = Self::declared_member_name(other)
                            && let Some((directive, declarator)) =
                                crate::qualified::split_first(crate::qualified::known_symbol(&full))
                        {
                            out.push((directive.to_string(), declarator.to_string()));
                        }
                    }
                }
            }
        }
        out
    }



    fn declared_member_name(stmt: &Stmt) -> Option<String> {
        match stmt {
            Stmt::VarDecl { name, .. } => Some(name.clone()),
            Stmt::ClassDecl { name, .. } | Stmt::RoleDecl { name, .. } => Some(name.resolve()),
            _ => None,
        }
    }

    /// The `EXPORTHOW` stash of the loaded unit `unit`: one `DECLARE` /
    /// `SUPERSEDE` package per directive it declares; `None` when the unit
    /// declares none.
    // TODO: the declarators' HOW objects live in the global `EXPORTHOW`
    // package (registration_class_body_exit.rs), not in a stash owned by the
    // unit that declared them, so a directive's stash also shows other units'
    // declarators.
    // Cost: O(d), d = the unit's `EXPORTHOW` entries.
    pub(crate) fn exporthow_stash_of_unit(&self, unit: &str) -> Option<Value> {
        let exporthow_declares_r = self.module.world.exporthow_declares.read();
        let declares = exporthow_declares_r.get(unit)?;
        let mut directives: Vec<&str> = Vec::new();
        for (directive, _) in declares {
            if !directives.contains(&directive.as_str()) {
                directives.push(directive);
            }
        }
        // Each directive is a package whose `.WHO` is its stash
        // (`$stash<DECLARE>.WHO<pokemon>`).
        let mut symbols = ValueMap::default();
        for directive in directives {
            symbols.insert(
                directive.to_string(),
                Value::package(Symbol::intern(&format!("EXPORTHOW::{directive}"))),
            );
        }
        let stash = Self::make_stash_instance("EXPORTHOW", symbols);
        // The unit travels with its stash, so a `merge-symbols` of it into
        // another unit's `EXPORTHOW` knows whose declarators it carries.
        if let ValueView::Instance { attributes, .. } = stash.view() {
            attributes.insert(EXPORTHOW_UNIT_ATTR, Value::str(unit.to_string()));
        }
        Some(stash)
    }

}

impl crate::runtime::module_state::ModuleState {
    /// Record as `module`'s own the `EXPORTHOW` declarators its load bound
    /// (`globals`: the qualified env bindings the load added), beyond those
    /// its source declares: a member the module computes
    /// (`BEGIN EXPORTHOW::DECLARE.WHO<gizmo> := GizmoHOW`) is a declarator of
    /// the loaded unit as much as a `constant` in `package DECLARE` is, and
    /// only the loaded unit knows it (ADR-17558 slice 3). A declarator some
    /// other module already owns (one a dependency loaded inside this load
    /// declared) stays that module's.
    // Cost: O(g + d), g = `globals`, d = declarators recorded for every
    // loaded module.
    pub(crate) fn record_bound_exporthow_declares(&mut self, module: &str, globals: &[(Symbol, Value)]) {
        let mut found: Vec<(String, String)> = Vec::new();
        let directives = ["DECLARE", "SUPERSEDE"]
            .map(|directive| (directive, crate::qualified::qualified_text("EXPORTHOW", directive)));
        for (key, _) in globals {
            let Some(parent) = crate::qualified::package_parent(*key) else {
                continue;
            };
            let Some((directive, _)) = directives.iter().find(|(_, package)| *package == parent)
            else {
                continue;
            };
            let bare = crate::qualified::unqualified_part(*key);
            let keyword = bare.as_str();
            let keyword = keyword.strip_prefix('$').unwrap_or(keyword);
            if keyword.is_empty() {
                continue;
            }
            found.push((directive.to_string(), keyword.to_string()));
        }
        if found.is_empty() {
            return;
        }
        let owned = |declares: &HashMap<String, Vec<(String, String)>>, entry: &(String, String)| {
            declares.values().any(|list| list.contains(entry))
        };
        found.retain(|entry| !owned(&self.world.exporthow_declares.read(), entry));
        found.dedup();
        if found.is_empty() {
            return;
        }
        crate::runtime::cow_table_mut(&mut self.world.exporthow_declares.write_guard())
            .entry(module.to_string())
            .or_default()
            .extend(found);
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether the HOW `how` (a declarator's `EXPORTHOW` entry) builds a
    /// parametric role: it is `Metamodel::ParametricRoleHOW`, or a class that
    /// inherits from it. rakudo's `package_def` takes a declaration's `[...]`
    /// signature exactly when its HOW's `archetypes.parametric` is true, which
    /// among the metaclasses a declarator can name is this one alone.
    // Cost: O(m), m = the MRO length of the HOW's class.
    pub(crate) fn how_builds_parametric_role(&mut self, how: &Value) -> bool {
        let ValueView::Package(sym) = how.view() else {
            return false;
        };
        let is_role_how = |name: &str| {
            matches!(
                name,
                "Metamodel::ParametricRoleHOW" | "Perl6::Metamodel::ParametricRoleHOW"
            )
        };
        let name = sym.resolve();
        is_role_how(&name)
            || (self.registry().classes.contains_key(&name)
                && self
                    .class_mro(&name)
                    .iter()
                    .any(|class| is_role_how(&class.resolve())))
    }
}

impl crate::runtime::module_state::ModuleState {
    /// `$EXPORTHOW.WHO.merge-symbols($handle.export-how-package)` while a
    /// module loads (CompUnit::Util's `re-exporthow`, #17557): the declarators
    /// of the unit `source` stash carries become the loading module's own, so
    /// its importers get them. `None` when `source` is no unit's `EXPORTHOW`
    /// stash or no module is loading.
    // Cost: O(d), d = declarators of the source unit.
    pub(crate) fn merge_exporthow_symbols(&mut self, source: &Value) -> Option<Value> {
        let ValueView::Instance { attributes, .. } = source.view() else {
            return None;
        };
        let unit = attributes.as_map().get(EXPORTHOW_UNIT_ATTR)?.to_string_value();
        let loading = self.module_load_stack.last()?.clone();
        let declares = self.world.exporthow_declares.read().get(&unit).cloned()?;
        let mut exporthow_declares_w = self.world.exporthow_declares.write_guard();
        let mine = crate::runtime::cow_table_mut(&mut exporthow_declares_w)
            .entry(loading)
            .or_default();
        for declare in declares {
            if !mine.contains(&declare) {
                mine.push(declare);
            }
        }
        Some(Value::NIL)
    }
}
