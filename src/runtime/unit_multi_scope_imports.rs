//! Grants and revocations of compilation-unit scoped multi families.

use super::*;

impl Interpreter {
    /// Make the scoped families of `name` that `value` (a routine a custom
    /// `sub EXPORT` hands the importer) belongs to visible to the importing
    /// unit. A dispatcher names its captured candidates' units and a plain
    /// code object its own; a by-name routine reference names none, and then
    /// every family of `name` is granted.
    // Cost: O(c + f), c = the value's captured candidates, f = families of
    // `name`; O(1) when `name` is not scoped.
    pub(crate) fn grant_scoped_family_import(&mut self, name: &str, value: &Value) {
        let Some(name_sym) = Symbol::lookup(name) else {
            return;
        };
        if !self.module.operator_has_import_scope_sym(name_sym) {
            return;
        }
        let mut units: HashSet<Symbol> = HashSet::new();
        if let ValueView::Sub(data) = value.view() {
            match data
                .env
                .get("__mutsu_multi_dispatch_candidates")
                .map(Value::view)
            {
                Some(ValueView::Array(cands, _)) => {
                    for cand in cands.iter() {
                        if let ValueView::Sub(cd) = cand.view() {
                            units.insert(self.io.unit_of_source_sym(cd.source_file));
                        }
                    }
                }
                _ => {
                    units.insert(self.io.unit_of_source_sym(data.source_file));
                }
            }
        }
        let importer = self.current_unit;
        let Some(families) = self.module.operator_import_units.get(&name_sym) else {
            return;
        };
        let grant: Vec<Symbol> = families
            .iter()
            .filter(|(unit, importers)| {
                (units.is_empty() || units.contains(*unit)) && !importers.contains(&importer)
            })
            .map(|(unit, _)| *unit)
            .collect();
        if grant.is_empty() {
            return;
        }
        let table = crate::runtime::cow_table_mut(&mut self.module.operator_import_units);
        if let Some(families) = table.get_mut(&name_sym) {
            for &unit in &grant {
                families.entry(unit).or_default().insert(importer);
            }
        }
        self.module.operator_import_gen += 1;
        // A block-scoped `use` grants the family to the block only: its
        // import scope takes the grant back when it closes, as it does the
        // registry writes of the import (#18100). A top-level import has no
        // scope of its own and keeps it.
        for unit in grant {
            self.log_import_write(crate::runtime::ImportWrite::FamilyGrant(
                name_sym, unit, importer,
            ));
        }
    }


    /// Scope the main script's own package-less family of `name` to the main
    /// script, once a loaded module's family of the same name is scoped
    /// (#11081) or lives in a package of the module's (#23058).
    ///
    /// Both families register under the same `GLOBAL::name/<sig>` keys. A
    /// candidate with no record is visible everywhere, so without this the
    /// script's `multi sub name(Str)` joined the dispatch inside the module,
    /// which in Raku only sees its own lexical family. Only a contested name
    /// is recorded: an uncontested script multi keeps the unit-blind dispatch
    /// caches, which a scoped name bypasses.
    // Cost: O(1) hash probes.
    pub(crate) fn scope_main_family_if_contested(&mut self, name: &str, source_file: Option<&str>) {
        let Some(name_sym) = Symbol::lookup(name) else {
            return;
        };
        if !self.module.operator_has_import_scope_sym(name_sym)
            && !self.module.package_multi_names.contains_key(&name_sym)
        {
            return;
        }
        let main = crate::runtime::main_unit();
        if self.io.unit_of_source(source_file) != main
            || self
                .module
                .operator_import_units
                .get(&name_sym)
                .is_some_and(|families| families.contains_key(&main))
        {
            return;
        }
        self.scope_main_family(name_sym);
        self.module.operator_import_gen += 1;
        self.invalidate_fn_resolution();
    }

    /// [`Self::scope_main_family_if_contested`] for a plain package-less
    /// routine: a module whose private `multi` has the script's name for it
    /// does not see it, so a call by `name` resolves per compunit.
    // Cost: O(1) hash probes; a copy-on-write insert for a contested name.
    pub(crate) fn scope_main_routine_if_contested(
        &mut self,
        name: &str,
        source_file: Option<&str>,
    ) {
        self.scope_main_family_if_contested(name, source_file);
        let main = crate::runtime::main_unit();
        let Some(name_sym) = Symbol::lookup(name) else {
            return;
        };
        if self
            .module
            .operator_import_units
            .get(&name_sym)
            .is_some_and(|families| families.contains_key(&main))
            && !self.module.world.unit_private_names.read().contains(&name_sym)
        {
            crate::runtime::cow_table_mut(&mut self.module.world.unit_private_names.write_guard())
                .insert(name_sym);
            self.invalidate_fn_resolution();
        }
    }

    /// Add the record of the main script's family `name`: the script sees it,
    /// and so does each unit whose family of that name the script imported,
    /// as a `multi` the script declares then joins the imported family
    /// (rakudo adds it to the imported dispatcher, #23058).
    // Cost: O(f), f = the units declaring a family of `name`.
    pub(super) fn scope_main_family(&mut self, name: Symbol) {
        let main = crate::runtime::main_unit();
        let imported = |families: &HashMap<Symbol, HashSet<Symbol>>| -> Vec<Symbol> {
            families
                .iter()
                .filter(|(unit, importers)| **unit != main && importers.contains(&main))
                .map(|(unit, _)| *unit)
                .collect()
        };
        let mut sharing: Vec<Symbol> = Vec::new();
        if let Some(families) = self.module.unscoped_import_units.get(&name) {
            sharing.extend(imported(families));
        }
        if let Some(families) = self.module.operator_import_units.get(&name) {
            sharing.extend(imported(families));
        }
        crate::runtime::cow_table_mut(&mut self.module.operator_import_units)
            .entry(name)
            .or_default()
            .entry(main)
            .or_default()
            .extend(sharing);
    }

    /// The main script imported the families of `name` that `units` declare:
    /// the script's own family, when it is scoped, becomes visible to them
    /// (see [`Self::scope_main_family`]).
    // Cost: O(u), u = `units`; O(1) unless the script's family is scoped.
    pub(super) fn share_main_family_with(
        &mut self,
        name: Symbol,
        importer: Symbol,
        units: &HashSet<Symbol>,
    ) {
        let main = crate::runtime::main_unit();
        if importer != main
            || !self
                .module
                .operator_import_units
                .get(&name)
                .and_then(|families| families.get(&main))
                .is_some_and(|sharing| units.iter().any(|u| *u != main && !sharing.contains(u)))
        {
            return;
        }
        if let Some(sharing) = crate::runtime::cow_table_mut(&mut self.module.operator_import_units)
            .get_mut(&name)
            .and_then(|families| families.get_mut(&main))
        {
            sharing.extend(units.iter().filter(|u| **u != main));
        }
        self.module.operator_import_gen += 1;
    }

    /// A block of the main script imports the family `name` of `defs`'s units
    /// and declares a `multi` of the name itself, which joins the imported
    /// family: those units see the script's family while the block's import
    /// scope is open (see [`Self::scope_main_family`], #23099).
    // Cost: O(d * j), d = `defs`, j = the families joined so far.
    pub(super) fn share_block_family_with(&mut self, name: Symbol, defs: &[Arc<FunctionDef>]) {
        let main = crate::runtime::main_unit();
        let units: HashSet<Symbol> = defs
            .iter()
            .map(|def| self.io.unit_of_source(def.source_file.as_deref()))
            .filter(|unit| *unit != main)
            .collect();
        for &unit in &units {
            let joined = &mut self.lexicals.block_joined_families;
            if !joined.contains(&(name, unit)) {
                joined.push((name, unit));
            }
        }
        let granted: Vec<Symbol> = {
            let sharing = crate::runtime::cow_table_mut(&mut self.module.operator_import_units)
                .entry(name)
                .or_default()
                .entry(main)
                .or_default();
            units.into_iter().filter(|unit| sharing.insert(*unit)).collect()
        };
        for unit in granted {
            self.log_import_write(crate::runtime::ImportWrite::FamilyGrant(name, main, unit));
        }
        self.module.operator_import_gen += 1;
    }
}

impl crate::runtime::module_state::ModuleState {
    /// Whether the main script's scoped family `name` joined the one `unit`
    /// declares, which the script imported (see
    /// [`Interpreter::scope_main_family`]).
    // Cost: O(1) hash probes.
    pub(crate) fn main_family_shared_with(&self, name: &str, unit: Symbol) -> bool {
        !self.operator_import_units.is_empty()
            && Symbol::lookup(name)
                .and_then(|name| self.operator_import_units.get(&name))
                .and_then(|families| families.get(&crate::runtime::main_unit()))
                .is_some_and(|sharing| sharing.contains(&unit))
    }

    /// Undo one grant [`Interpreter::grant_scoped_family_import`] made: the family
    /// `name` declared by `unit` is no longer imported by `importer`.
    // Cost: O(1) hash probes, plus a copy of the table while it is shared.
    pub(crate) fn revoke_scoped_family_import(
        &mut self,
        name: Symbol,
        unit: Symbol,
        importer: Symbol,
    ) {
        let table = crate::runtime::cow_table_mut(&mut self.operator_import_units);
        if let Some(importers) = table.get_mut(&name).and_then(|families| families.get_mut(&unit))
        {
            importers.remove(&importer);
        }
        self.operator_import_gen += 1;
    }
}
