//! The lexical pad `CompUnit::Handle.unit` answers for a loaded unit.
//!
//! Rakudo's handle wraps the unit's mainline lexpad, a hash-like map of the
//! unit's lexical entries (`$=pod`, `EXPORT`, `GLOBALish`, `&EXPORT`, ...)
//! that `CompUnit::Util::at-unit` and friends read with `nqp::existskey` /
//! `nqp::atkey`. mutsu runs a module's body and keeps no pad per unit, so the
//! pad is built from what the unit left behind: its Pod (scanned from the
//! source, not executed) and its `EXPORT` package.

use super::*;

impl Interpreter {
    /// Why each `$` or sigilless constant of the module that was just loaded is
    /// read-only. Asked while the marks by name that its body made are there.
    // Cost: O(c), c = constants of the file.
    pub(super) fn constant_kinds(
        &self,
        facts: &super::module_load_facts::ModuleLoadFacts,
    ) -> HashMap<String, crate::ast::ReadonlyKind> {
        let names = facts.unit_package_scope_names.iter().chain(&facts.my_constant_names);
        names
            .filter(|name| !name.starts_with(['@', '%', '&']))
            .filter_map(|name| Some((name.clone(), self.lexicals.readonly_kind(name)?)))
            .collect()
    }

    /// The cell in which the routines of a loaded module find its constant
    /// `name`. It says that a scalar is read-only ([`Self::constant_kinds`]):
    /// the mark by name is gone once the load is over (#26074).
    // Cost: O(1).
    pub(super) fn unit_constant_cell(
        kinds: &HashMap<String, crate::ast::ReadonlyKind>,
        name: &str,
        value: Value,
    ) -> Value {
        let kind = kinds.get(name).copied();
        if let ValueView::ContainerRef(cell) = value.view() {
            // The cell the module's routines captured.
            if kind.is_some() {
                cell.set_binding_decision(kind);
            }
            return value;
        }
        match kind {
            Some(kind) => Value::container_ref(crate::gc::Gc::new(
                crate::value::ContainerCell::new_readonly_binding(value, kind),
            )),
            None => value.into_container_ref(),
        }
    }

    /// The constants of a file without `unit` stay visible to the program that
    /// loads it: put the ones not declared with `my` in cells that say they are
    /// read-only ([`Self::unit_constant_cell`]).
    // Cost: O(c * m), c = constants of the file, m = those declared with `my`.
    pub(super) fn keep_file_constants_read_only(
        &mut self,
        kinds: &HashMap<String, crate::ast::ReadonlyKind>,
        declared_with_my: &[String],
    ) {
        for name in kinds.keys().filter(|name| !declared_with_my.contains(*name)) {
            if let Some(value) = self.env.get(name).cloned() {
                let cell = Self::unit_constant_cell(kinds, name, value);
                self.env.insert(name.clone(), cell);
            }
        }
    }

    /// Register the loading unit's own `$=pod` (just established under
    /// `env["=pod"]`) as a compunit lexical of `unit`, so a mainline read
    /// finds it before the free-variable walk climbs to an ancestor package's
    /// already-registered document.
    // Cost: O(1).
    pub(crate) fn register_unit_pod_before_mainline(&mut self, unit: Option<&str>) {
        let Some(unit) = unit else { return };
        let Some(pod) = self.env.get("=pod").cloned() else {
            return;
        };
        let cell = if pod.is_container_ref() {
            pod
        } else {
            pod.into_container_ref()
        };
        self.lexicals.unit_lexicals_write(|t| { t.entry(unit.to_string()).or_default().insert("=pod".to_string(), cell); });
    }

    /// A lexical pad over `entries`: a hash typed `BOOTContext`, which the
    /// `nqp::` hash and iteration ops accept (see `value::type_name`).
    // Cost: O(1) beyond moving `entries`.
    pub(crate) fn lexical_pad_value(entries: ValueMap) -> Value {
        let mut data = crate::value::HashData::from(entries);
        data.declared_type = Some("BOOTContext".to_string());
        Value::hash_with_data(crate::gc::Gc::new(data))
    }

    /// The pad of the loaded unit `name`, the same `Hash` on every ask.
    // Cost: O(n + s) on the first ask, n = source bytes scanned for Pod, s =
    // symbols under the unit's `EXPORT` package; O(1) after.
    pub(crate) fn loaded_unit_pad(&mut self, name: &str) -> Value {
        if let Some(pad) = self.module.world.loaded_unit_pads.read().get(name) {
            return pad.clone();
        }
        let mut pad = ValueMap::default();
        pad.insert(
            "$?PACKAGE".to_string(),
            Value::package(crate::sym!("GLOBAL")),
        );
        if let Some((path, None)) = self.resolve_module_path(name)
            && let Ok(source) = std::fs::read_to_string(&path)
        {
            let entries = self.scan_pod_source(&source);
            pad.insert("$=pod".to_string(), Value::real_array(entries));
        }
        let export = format!("{name}::EXPORT");
        if !crate::qualified_tail_index::names_under_package(&export).is_empty() {
            pad.insert(
                "EXPORT".to_string(),
                Value::package(crate::symbol::Symbol::intern(&export)),
            );
        }
        let pad = Self::lexical_pad_value(pad);
        // A unit still loading may yet add to its `EXPORT` package or Pod.
        if self.module.world.loaded_modules.read().contains(name) {
            self.module
                .world
                .loaded_unit_pads
                .write_guard()
                .insert(name.to_string(), pad.clone());
        }
        pad
    }
}
