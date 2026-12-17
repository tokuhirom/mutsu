//! Generated export stashes are unit symbols, not user package declarations.

use super::*;

impl Interpreter {
    // Cost: O(n + d), n = namespace name bytes, d = EVAL ancestry (at most 64).
    pub(crate) fn export_namespace_exists(&self, name: &str) -> bool {
        let name = Symbol::intern(Self::strip_pseudo_packages(name));
        if self.module.world.package_export_namespaces.read().contains(&name) {
            return true;
        }
        for anchor in [self.executing_unit_sym_for_module_load(), self.current_unit] {
            let mut unit = Some(anchor);
            for _ in 0..64 {
                let Some(owner) = unit else { break };
                if self.module.world.unit_export_namespaces.read().contains(&(owner, name)) {
                    return true;
                }
                unit = crate::runtime::eval_unit_parent(owner);
            }
        }
        false
    }

    // Cost: O(t * n), t = export tags, n = package and tag name bytes.
    pub(crate) fn declare_export_namespaces(&mut self, package: &str, tags: &[String]) {
        let unit = self.executing_unit_sym_for_module_load();
        // The fixed namespaces, interned once per process: this runs for
        // every export a module load records (#19821).
        static FIXED: std::sync::LazyLock<[Symbol; 3]> = std::sync::LazyLock::new(|| {
            let export = Symbol::intern("EXPORT");
            [
                export,
                crate::qualified::qualified(export, Symbol::intern("ALL")),
                crate::qualified::qualified(export, Symbol::intern("DEFAULT")),
            ]
        });
        let [export, export_all, export_default] = *FIXED;
        let owner = Symbol::intern(package);
        self.module.record_export_namespace(unit, owner, export);
        self.module.record_export_namespace(unit, owner, export_all);
        if tags.is_empty() {
            self.module.record_export_namespace(unit, owner, export_default);
        }
        for tag in tags {
            self.module.record_export_namespace(
                unit,
                owner,
                crate::qualified::qualified(export, Symbol::intern(tag)),
            );
        }
    }

}

impl crate::runtime::module_state::ModuleState {
    fn record_export_namespace(&mut self, unit: Symbol, owner: Symbol, name: Symbol) {
        if !self.world.unit_export_namespaces.read().contains(&(unit, name)) {
            cow_table_mut(&mut self.world.unit_export_namespaces.write_guard()).insert((unit, name));
        }
        if !crate::qualified::is_global_package(owner) {
            let public = crate::qualified::qualified(owner, name);
            if !self.world.package_export_namespaces.read().contains(&public) {
                cow_table_mut(&mut self.world.package_export_namespaces.write_guard()).insert(public);
            }
        }
    }
}
