//! A module of a name that is loaded already, from another file (#24534).
//!
//! Two repositories may each hold a `Name.rakumod`; each `need` answers its
//! own compunit, with symbols of its own. Mutsu keys a module and the packages
//! it declares by name, so the second file is loaded under a unit name of its
//! own (`Name\0<id>`, `A\0<id>::B`; displayed as `Name`, `A::B`) and the packages
//! at its top level are declared lexically: each gets a storage name of its own
//! (ADR-0047) and the unit's code reaches it by its spelling. A qualified one is
//! declared inside a lexical package of its first name: `class A::B { }` as
//! `my package A { class B { } }`. `GLOBAL` keeps the first unit's.
//! What the unit declares is recorded for `CompUnit::Handle.globalish-package`.

use super::*;
use crate::ast::Stmt;
use crate::symbol::Symbol;
use std::path::Path;

/// Whether `module` is the unit name of a second file of one module name.
// Cost: O(n), n = the name's length.
pub(super) fn is_second_unit_name(module: &str) -> bool {
    module.contains('\u{0}')
}

/// The file `path` names, however it is spelled.
// Cost: one `realpath`.
fn canonical(path: &Path) -> std::path::PathBuf {
    std::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf())
}

/// What a second unit declares in its own `GLOBAL`.
#[derive(Debug, Clone)]
pub(crate) struct SecondUnit {
    /// The compunit of its file.
    unit: Symbol,
    /// Its top-level packages, as `(name, storage name)`.
    packages: Vec<(Symbol, Symbol)>,
    /// The names of its package-less `our sub`s.
    routines: Vec<Symbol>,
    /// The names of its package-less `our` variables (`x`, `@a`).
    variables: Vec<String>,
}

/// The second units loaded, and which first ones a repository's `need` loaded.
#[derive(Debug, Default, Clone)]
pub(crate) struct SecondUnits {
    /// Each second unit by its unit name.
    units: HashMap<String, SecondUnit>,
    /// The modules only a repository's `need` asked for so far: rakudo keeps
    /// their symbols out of `GLOBAL` until `merge-symbols`.
    need_only: HashSet<String>,
    /// The packages of `GLOBAL` whose name `merge-symbols` gave to a second
    /// unit's.
    pub(super) replaced: HashSet<Symbol>,
}

/// The `GLOBAL` routines [`Interpreter::hide_first_unit_routines`] set aside.
#[derive(Default)]
pub(super) struct FirstUnitRoutines {
    /// Each routine by its key, whether a module had registered it there, and
    /// its scope marks.
    functions: Vec<(
        Symbol,
        std::sync::Arc<FunctionDef>,
        bool,
        super::type_state::PackageItemScope,
    )>,
    /// The `&name` bindings that went with them.
    amp_env: Vec<(Symbol, Value)>,
}

impl Interpreter {
    /// Note that a repository's `need` loads the module `unit_name` first.
    // Cost: O(1).
    pub(crate) fn note_need_only(&mut self, unit_name: &str) {
        if !self.module.world.loaded_modules.read().contains(unit_name) {
            self.module
                .world
                .second_units
                .write_guard()
                .need_only
                .insert(unit_name.to_string());
        }
    }

    /// Note that `module` is merged into `GLOBAL`: a `use`, or `merge-symbols`.
    // Cost: O(1).
    pub(crate) fn note_module_merged(&mut self, module: &str) {
        let needed = self
            .module
            .world
            .second_units
            .read()
            .need_only
            .contains(module);
        if needed {
            self.module
                .world
                .second_units
                .write_guard()
                .need_only
                .remove(module);
        }
    }

    /// The unit name to load `source_path` under as `module`: `module` itself,
    /// unless the module of that name was loaded from another file. The same
    /// file keeps the unit name it was first loaded under.
    // Cost: O(1) when `module` is not loaded; else O(m), m = loaded files,
    // with one `realpath` for each of this module's.
    pub(crate) fn unit_name_for_source(&self, module: &str, source_path: &Path) -> String {
        if !self.module.world.loaded_modules.read().contains(module) {
            return module.to_string();
        }
        let wanted = canonical(source_path);
        let mut elsewhere = false;
        for (path, unit) in self.module.world.module_source_packages.read().iter() {
            if crate::value::user_facing_type_name(unit.as_str()) != module {
                continue;
            }
            if canonical(Path::new(path.as_str())) == wanted {
                return unit.resolve();
            }
            elsewhere = true;
        }
        if elsewhere {
            storage_name(module, crate::ast::next_global_decl_id())
        } else {
            module.to_string()
        }
    }

    /// [`Interpreter::load_module_from_repo`] for a repository's `need`. The
    /// packages a second unit declares are its own lexicals: the bindings its
    /// load leaves in the asking scope are put back as they were.
    // Cost: the load; for a second unit also one environment clone and
    // O(p) probes, p = its top-level packages.
    pub(crate) fn load_needed_unit(
        &mut self,
        unit: &str,
        source_path: std::path::PathBuf,
        repo_root: Option<std::path::PathBuf>,
    ) -> Result<bool, RuntimeError> {
        if !is_second_unit_name(unit) {
            return self.load_module_from_repo(unit, source_path, repo_root);
        }
        let before = self.env().clone();
        let loaded = self.load_module_from_repo(unit, source_path, repo_root);
        let packages = self
            .second_unit(unit)
            .map_or(Vec::new(), |unit| unit.packages);
        for (name, storage) in packages {
            let head = crate::qualified::segments(name)[0];
            let own = crate::qualified::segments(storage)[0];
            for key in [head, crate::term_names::lexical_type_key_sym(head)] {
                let leaked = self
                    .env()
                    .get_sym(key)
                    .is_some_and(|v| matches!(v.view(), ValueView::Package(p) if p == own));
                if !leaked {
                    continue;
                }
                match before.get_sym(key) {
                    Some(value) => {
                        let value = value.clone();
                        self.env_mut().insert(key.resolve(), value);
                    }
                    None => {
                        self.env_mut().remove(key.as_str());
                    }
                }
            }
        }
        loaded
    }

    /// Declare the packages at the top level of `stmts` lexically when
    /// `module` is a second unit's name, and record them as that unit's.
    // Cost: O(1) for any other module; else O(s), s = top-level statements.
    pub(super) fn separate_second_unit(
        &mut self,
        module: &str,
        source_path: &Path,
        stmts: &mut Vec<Stmt>,
    ) {
        let Some(id) = second_unit_id(module) else {
            return;
        };
        block_unit_package(stmts);
        let mut declared = SecondUnit {
            unit: self.io.unit_of_source(Some(&source_path.to_string_lossy())),
            packages: Vec::new(),
            routines: Vec::new(),
            variables: Vec::new(),
        };
        for stmt in stmts.iter_mut() {
            // A package-less `our sub` would replace the first unit's: it
            // stays the unit's own, and `GLOBALish` finds it there.
            if let Stmt::SubDecl { name, scope, .. } = stmt
                && *scope == crate::ast::SubScope::Our
            {
                *scope = crate::ast::SubScope::My;
                declared.routines.push(*name);
            }
            // So does a package-less `our` variable.
            if let Some(name) = own_our_variable(stmt) {
                declared.variables.push(name);
            }
            declared.packages.extend(declare_lexically(stmt, id));
        }
        self.module
            .world
            .second_units
            .write_guard()
            .units
            .insert(module.to_string(), declared);
    }

    /// Take the package-less routines that share a name with one the second
    /// unit `module` declares out of `GLOBAL` while its body runs: the two are
    /// no redeclaration, and the unit's own go to its private table.
    // Cost: O(1) for any other module; else O(r + a), r = the unit's
    // package-less routines, a = the GLOBAL routines of those names.
    pub(super) fn hide_first_unit_routines(&mut self, module: &str) -> FirstUnitRoutines {
        let mut hidden = FirstUnitRoutines::default();
        if !is_second_unit_name(module) {
            return hidden;
        }
        for name in self.second_unit(module).map_or(Vec::new(), |unit| unit.routines) {
            let single = crate::qualified::qualified(crate::symbol::wk::global_package(), name);
            let mut keys = self
                .types
                .routines()
                .functions
                .family_keys(single.as_str())
                .to_vec();
            keys.push(single);
            for key in keys {
                let Some(def) = self.types.routines_mut().functions_mut().remove(&key) else {
                    continue;
                };
                let registered = crate::runtime::cow_table_mut(
                    &mut self
                        .module
                        .world
                        .module_registered_functions
                        .write_guard(),
                )
                .remove(&key);
                let scope = self.types.take_package_item_scope(key.as_str());
                hidden.functions.push((key, def, registered, scope));
            }
            let amp = crate::symbol::amp_sym(name);
            if let Some(value) = self.env_mut().remove(amp.as_str()) {
                hidden.amp_env.push((amp, value));
            }
        }
        if !hidden.functions.is_empty() || !hidden.amp_env.is_empty() {
            self.invalidate_fn_resolution();
        }
        hidden
    }

    /// Put back what [`Self::hide_first_unit_routines`] took out.
    // Cost: O(h), h = the routines and bindings it took.
    pub(super) fn restore_first_unit_routines(&mut self, hidden: FirstUnitRoutines) {
        if hidden.functions.is_empty() && hidden.amp_env.is_empty() {
            return;
        }
        for (key, def, registered, scope) in hidden.functions {
            self.types.routines_mut().functions_mut().insert(key, def);
            self.types.set_package_item_scope(key.as_str(), scope);
            if registered {
                crate::runtime::cow_table_mut(
                    &mut self
                        .module
                        .world
                        .module_registered_functions
                        .write_guard(),
                )
                .insert(key);
            }
        }
        for (amp, value) in hidden.amp_env {
            self.env_mut().insert(amp.resolve(), value);
        }
        self.invalidate_fn_resolution();
    }

    /// What the second unit `unit` declares; `None` when it is no such unit.
    // Cost: O(d), d = its declarations.
    fn second_unit(&self, unit: &str) -> Option<SecondUnit> {
        self.module
            .world
            .second_units
            .read()
            .units
            .get(unit)
            .cloned()
    }

    /// The `GLOBALish` stash of the second unit `unit`: the packages
    /// and `our` routines it declares at its top level. `None` when `unit` is no such unit.
    // Cost: O(d), d = those declarations.
    pub(crate) fn second_unit_globalish(&self, unit: &str) -> Option<Value> {
        let declared = self.second_unit(unit)?;
        let mut symbols = ValueMap::default();
        for name in declared.routines {
            if let Some(def) = self.module.unit_private_routine_from(declared.unit, name) {
                let routine = self.sub_value_from_function_def((*def).clone());
                symbols.insert(format!("&{name}"), routine);
            }
        }
        {
            let lexicals = self.module.world.module_scope_lexicals.read();
            let values = lexicals.get(unit);
            for name in declared.variables {
                if let Some(value) = values.and_then(|values| values.get(&name)) {
                    symbols.insert(Self::add_sigil_prefix(&name), value.clone());
                }
            }
        }
        // `unit module A::B` puts an `A` holding `B` in the unit's GLOBAL.
        for (name, storage) in declared.packages {
            let head = crate::qualified::segments(name)[0];
            let package = crate::qualified::segments(storage)[0];
            symbols.insert(head.resolve(), Value::package(package));
        }
        let stash = Self::make_stash_instance("GLOBAL", symbols);
        if let ValueView::Instance { attributes, .. } = stash.view() {
            attributes.insert("second-unit", Value::str_from(unit));
        }
        Some(stash)
    }

    /// `stash`, `GLOBAL`'s as a first unit answers it, with that unit's own
    /// packages under the names `merge-symbols` gave to a second unit's.
    // Cost: O(1) before any such merge; else O(s), s = the stash's entries.
    pub(crate) fn first_unit_globalish(&self, stash: Value) -> Value {
        let units = self.module.world.second_units.read();
        if units.replaced.is_empty() {
            return stash;
        }
        let symbols = Self::stash_entries(&stash)
            .into_iter()
            .map(|(key, value)| {
                let own = Symbol::lookup(&key).filter(|name| units.replaced.contains(name));
                (key, own.map_or(value, Value::package))
            })
            .collect();
        Self::make_stash_instance("GLOBAL", symbols)
    }

    /// Merge the `GLOBALish` stash of a second unit into `GLOBAL`. A package
    /// of a module that is merged here already is refused, as by rakudo.
    /// `None` when `stash` is no second unit's.
    // Cost: O(p) name joins and binds, p = the unit's top-level packages.
    pub(crate) fn merge_second_unit(
        &mut self,
        stash: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance { attributes, .. } = stash.view() else {
            return None;
        };
        let unit = attributes
            .as_map()
            .get("second-unit")
            .map(Value::to_string_value)?;
        let packages = self.second_unit(&unit)?.packages;
        let first = crate::value::user_facing_type_name(&unit);
        let first_is_merged = !self
            .module
            .world
            .second_units
            .read()
            .need_only
            .contains(first.as_ref());
        if first_is_merged
            && let Some((name, _)) = packages
                .iter()
                .find(|(name, _)| self.types.is_known_package(name.as_str()))
        {
            return Some(Err(RuntimeError::new(format!(
                "Merging GLOBAL symbols failed: duplicate definition of symbol {}",
                crate::qualified::unqualified_part(*name)
            ))));
        }
        for (name, storage) in packages {
            let parent = crate::qualified::package_parent(name)
                .unwrap_or_else(crate::symbol::wk::global_package);
            let short = crate::qualified::unqualified_part(name);
            if short == name {
                self.module
                    .world
                    .second_units
                    .write_guard()
                    .replaced
                    .insert(name);
                self.publish_merged_package_name(name);
            }
            self.bind_package_stash_entry(
                parent.as_str(),
                short.as_str(),
                &Value::package(storage),
            );
        }
        Some(Ok(Value::NIL))
    }

    /// Let `name` resolve in the code that runs `merge-symbols`: the first
    /// unit's load published the name as its own, and nothing merged that
    /// unit.
    // Cost: O(1) expected, plus the tables' copy-on-write.
    fn publish_merged_package_name(&mut self, name: Symbol) {
        let importer = self.executing_unit_sym_for_module_load();
        let mut visibility = self.module.world.module_visibility.write_guard();
        if visibility.module_name_providers.contains_key(&name) {
            crate::runtime::cow_table_mut(&mut visibility.module_name_providers).remove(&name);
        }
        crate::runtime::cow_table_mut(&mut visibility.compunit_visible_packages)
            .entry(importer)
            .or_default()
            .insert(name.resolve().to_string());
    }
}

/// Give a `unit module Name;` (or `unit package`) the statements after it as
/// its block, as a `unit class` has them already.
// Cost: O(s), s = top-level statements.
fn block_unit_package(stmts: &mut Vec<Stmt>) {
    let is_unit = |stmt: &Stmt| {
        matches!(
            crate::ast::package_header::declaration(stmt),
            Some(Stmt::Package { is_unit: true, .. })
        )
    };
    let Some(at) = stmts.iter().position(is_unit) else {
        return;
    };
    let rest = stmts.split_off(at + 1);
    if let Some(Stmt::Package { body, is_unit, .. }) = stmts
        .last_mut()
        .and_then(crate::ast::package_header::declaration_mut)
    {
        body.extend(rest);
        *is_unit = false;
    }
}

/// Make the package-like declaration `stmt` is a `my` one with the id `id`:
/// its name and the storage name it gets. `None` for any other statement, and
/// for a declaration that is lexical as written.
// Cost: O(p + n), p = statements in the declaration's header wrapper, n = the
// name's length.
fn declare_lexically(stmt: &mut Stmt, id: u64) -> Option<(Symbol, Symbol)> {
    let (name, lexical, decl_id) = match crate::ast::package_header::declaration_mut(stmt)? {
        Stmt::Package {
            name,
            is_my,
            decl_id,
            ..
        } => (name, is_my, decl_id),
        Stmt::ClassDecl {
            name,
            is_lexical,
            is_unit,
            decl_id,
            ..
        } => {
            *is_unit = false;
            (name, is_lexical, decl_id)
        }
        Stmt::RoleDecl {
            name,
            is_lexical,
            decl_id,
            ..
        } => (name, is_lexical, decl_id),
        _ => return None,
    };
    if *lexical {
        return None;
    }
    let declared = (*name, Symbol::intern(&storage_name(name.as_str(), id)));
    let (&head, rest) = crate::qualified::segments(*name).split_first()?;
    if rest.is_empty() {
        *lexical = true;
        *decl_id = id;
        return Some(declared);
    }
    let rest: Vec<&str> = rest.iter().map(|segment| segment.as_str()).collect();
    *name = Symbol::intern(&rest.join("::"));
    let inner = std::mem::replace(stmt, Stmt::Block(Vec::new()));
    *stmt = Stmt::Package {
        name: head,
        body: vec![inner],
        kind: crate::ast::PackageKind::Package,
        custom_traits: Vec::new(),
        is_unit: false,
        is_my: true,
        decl_id: id,
        spans: None,
    };
    Some(declared)
}

/// Make the package-less `our` variable `stmt` declares a `my` one; its name.
/// `None` for any other statement.
// Cost: O(n), n = the name's length.
fn own_our_variable(stmt: &mut Stmt) -> Option<String> {
    match stmt {
        Stmt::VarDecl { name, is_our, .. } if *is_our => {
            *is_our = false;
            Some(name.clone())
        }
        _ => None,
    }
}

/// The storage name of the package `name` a second unit with the id `id`
/// declares: the id marks the first segment (`A\0<id>::B`).
// Cost: O(n), n = the name's length.
fn storage_name(name: &str, id: u64) -> String {
    let head = crate::qualified::segments(Symbol::intern(name))[0];
    let rest = &name[head.as_str().len()..];
    format!("{head}\u{0}{id}{rest}")
}

/// The id in the unit name of a second unit; `None` for any other module.
// Cost: O(n), n = the name's length.
fn second_unit_id(module: &str) -> Option<u64> {
    let (_, tail) = module.split_once('\u{0}')?;
    let digits = tail.bytes().take_while(u8::is_ascii_digit).count();
    tail[..digits].parse().ok()
}
