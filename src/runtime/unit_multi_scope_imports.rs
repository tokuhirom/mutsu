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
                            units.insert(self.io.unit_of_source(cd.source_file.as_deref()));
                        }
                    }
                }
                _ => {
                    units.insert(self.io.unit_of_source(data.source_file.as_deref()));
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
    /// (#11081).
    ///
    /// Both families register under the same `GLOBAL::name/<sig>` keys. A
    /// candidate with no record is visible everywhere, so without this the
    /// script's `multi sub name(Str)` joined the dispatch inside the module,
    /// which in Raku only sees its own lexical family. Only a contested name
    /// is recorded: an uncontested script multi keeps the unit-blind dispatch
    /// caches, which a scoped name bypasses.
    // Cost: O(1) unless `name` is scoped; then O(1) hash probes.
    pub(crate) fn scope_main_family_if_contested(&mut self, name: &str, source_file: Option<&str>) {
        let Some(name_sym) = Symbol::lookup(name) else {
            return;
        };
        if !self.module.operator_has_import_scope_sym(name_sym) {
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
        crate::runtime::cow_table_mut(&mut self.module.operator_import_units)
            .entry(name_sym)
            .or_default()
            .entry(main)
            .or_default();
        self.module.operator_import_gen += 1;
        self.invalidate_fn_resolution();
    }
}

impl crate::runtime::module_state::ModuleState {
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
