//! BEGIN-time name visibility for hoisted sub declarations (ADR-0041 §9).
//!
//! mutsu registers every top-level `sub` of a block through a hoist pre-pass
//! emitted at the head of that block (`Compiler::hoist_sub_decls`), so a name
//! is callable from anywhere in its enclosing scope regardless of textual
//! order. Rakudo gets the same effect by installing the routine's pad entry at
//! *compile* time, which means an ordinary **runtime** reference sees the whole
//! scope — but a reference evaluated at **BEGIN** time (a `BEGIN`/`CHECK`
//! phaser body, or a `constant` initializer) only sees what compilation has
//! reached so far.
//!
//! This module carries that difference. Every hoist-pass registration records
//! what it installed and what it displaced; the declaration's own in-sequence
//! registration clears the record, because the program has now genuinely
//! reached it. While a BEGIN-time region is open, every still-recorded
//! declaration is rolled back to what it displaced (removed outright when it
//! displaced nothing), and reinstated when the region closes.
//!
//! Deriving "has this declaration been reached?" from *registry writes* does
//! not work — a declaration whose hoisted twin is byte-identical takes the
//! idempotent `SubRegisterOutcome::Unchanged` path and writes nothing (ADR-0041
//! §8). The signal used here is the `RegisterDecl` execution itself, which
//! knows whether it is the hoist copy (hoisted) or the in-sequence one,
//! whatever the registration outcome turns out to be.

use crate::ast::FunctionDef;
use crate::runtime::Interpreter;
use crate::runtime::registration_sub::registration_identity;
use crate::symbol::Symbol;
use crate::value::RuntimeError;
use std::sync::Arc;

/// One registry entry a hoist-pass registration touched.
#[derive(Debug, Clone)]
pub(crate) struct HoistedEntry {
    pub(crate) key: Symbol,
    /// What the registry held under `key` immediately after the hoist-pass
    /// registration. Used as a staleness guard: if the live entry is no longer
    /// this exact `Arc`, a later declaration or a scope restore has taken the
    /// key over and the record no longer describes reality.
    pub(crate) installed: Option<Arc<FunctionDef>>,
    /// What the registry held under `key` immediately before it.
    pub(crate) displaced: Option<Arc<FunctionDef>>,
}

/// Every registry entry one hoisted declaration touched. A plain routine's name
/// keeps one record per open scope that has not reached its declaration,
/// outermost first; a `multi`'s keeps one per candidate not reached yet.
#[derive(Debug, Clone)]
pub(crate) struct HoistedDeclRecord {
    /// The declaration's site fingerprint, `None` for a computed name.
    site: Option<u64>,
    entries: Vec<HoistedEntry>,
}

/// A registry key and the def to put back under it (`None` = remove).
type RegistryUndo = Vec<(Symbol, Option<Arc<FunctionDef>>)>;

/// Whether `inner` was hoisted over `outer`, a declaration of its own in an
/// enclosing block rather than an earlier registration of the same one.
// Cost: O(1) (the definitions' memoized identities).
fn displaced_an_outer_declaration(inner: &HoistedEntry, outer: &HoistedEntry) -> bool {
    let (Some(displaced), Some(installed)) = (&inner.displaced, &outer.installed) else {
        return false;
    };
    Arc::ptr_eq(displaced, installed)
        && inner
            .installed
            .as_ref()
            .is_none_or(|own| registration_identity(own) != registration_identity(installed))
}

impl Interpreter {
    fn hoisted_decl_key(&self, name: &str) -> Symbol {
        crate::qualified::qualified(
            self.current_package_sym(),
            crate::qualified::known_symbol(name),
        )
    }

    /// Registry keys owned by the routine `name` in the current package. A
    /// plain (non-`multi`) declaration only ever owns the single key, so it
    /// costs one intern; a `multi` family additionally spans candidate keys
    /// (`Pkg::name/2`, `Pkg::name/2:Int`, …), listed through
    /// `FunctionTable::family_keys`.
    // Cost: O(k), k = interned names of the family (see `family_keys`).
    fn routine_registry_keys(&self, name: &str, multi: bool) -> Vec<Symbol> {
        let single_sym = self.hoisted_decl_key(name);
        if !multi {
            return vec![single_sym];
        }
        let mut keys = self.types.routines().functions.family_keys(single_sym.as_str());
        keys.push(single_sym);
        keys
    }

    /// Snapshot the registry entries a hoist-pass registration of `name` is
    /// about to overwrite. Paired with [`Self::note_hoisted_decl`].
    pub(crate) fn capture_pre_hoist_defs(
        &self,
        name: &str,
        multi: bool,
    ) -> Vec<(Symbol, Arc<FunctionDef>)> {
        let keys = self.routine_registry_keys(name, multi);
        let registry = self.types.routines();
        keys.into_iter()
            .filter_map(|k| registry.functions.get(&k).map(|def| (k, def.clone())))
            .collect()
    }

    /// Record what a hoist-pass registration of `name` installed and displaced,
    /// so a BEGIN-time region opening before the declaration's own in-sequence
    /// registration can roll it back.
    pub(crate) fn note_hoisted_decl(
        &mut self,
        name: &str,
        multi: bool,
        site: Option<u64>,
        before: Vec<(Symbol, Arc<FunctionDef>)>,
    ) {
        let mut entries: Vec<HoistedEntry> = Vec::new();
        for key in self.routine_registry_keys(name, multi) {
            let installed = self.types.routines().functions.get(&key).cloned();
            let displaced = before
                .iter()
                .find(|(k, _)| *k == key)
                .map(|(_, def)| def.clone());
            // The hoist did not change this key (same `Arc` before and after,
            // or nothing on either side): nothing to roll back.
            match (&installed, &displaced) {
                (None, None) => continue,
                (Some(a), Some(b)) if Arc::ptr_eq(a, b) => continue,
                _ => {}
            }
            entries.push(HoistedEntry {
                key,
                installed,
                displaced,
            });
        }
        // A key present before but gone after is a displacement too (a plain
        // `sub` lexically shadowing a `multi` family clears its candidate keys).
        for (key, def) in before {
            if entries.iter().any(|e| e.key == key) || self.types.routines().functions.contains_key(&key)
            {
                continue;
            }
            entries.push(HoistedEntry {
                key,
                installed: None,
                displaced: Some(def),
            });
        }
        let records = self
            .lexicals
            .hoisted_unreached_decls
            .entry(self.hoisted_decl_key(name))
            .or_default();
        if multi {
            // The candidates of a family are reached one by one: a BEGIN sees
            // the ones above it. A record of this same site is of a scope that
            // was left before the declaration.
            records.retain(|record| record.site != site);
            records.push(HoistedDeclRecord { site, entries });
            return;
        }
        // An enclosing block's unreached `sub` of the same name stays recorded
        // under this one, as long as this one displaced it. Any other record
        // is of a scope that was left before the declaration, or of this very
        // declaration's earlier hoist pass.
        // Nothing to roll back; the declaration still ends its own record.
        if entries.is_empty() {
            if records.last().is_none_or(|last| !last.entries.is_empty()) {
                records.push(HoistedDeclRecord { site, entries });
            }
            return;
        }
        while records.last().is_some_and(|outer| {
            !outer.entries.iter().any(|o| {
                entries.iter().any(|e| {
                    e.key == o.key && displaced_an_outer_declaration(e, o)
                })
            })
        }) {
            records.pop();
        }
        records.push(HoistedDeclRecord { site, entries });
    }

    /// The declaration has now been reached in source order: its in-sequence
    /// `RegisterDecl` is executing, so it is visible to any later BEGIN-time
    /// evaluation exactly as rakudo's compile-time pad install would be.
    // Cost: O(1) for a plain routine, O(c) for a `multi`, c = its family's
    // candidates not reached yet.
    pub(crate) fn mark_hoisted_decl_reached(&mut self, name: &str, multi: bool, site: Option<u64>) {
        if name.starts_with("trait_mod:") {
            self.lexicals.unit_trait_handlers = true;
        }
        if self.lexicals.hoisted_unreached_decls.is_empty() {
            return;
        }
        let key = self.hoisted_decl_key(name);
        if let Some(records) = self.lexicals.hoisted_unreached_decls.get_mut(&key) {
            if !multi {
                records.pop();
            } else if let Some(at) = records.iter().rposition(|record| record.site == site) {
                records.remove(at);
            } else {
                // A site the hoist pass knew by another fingerprint (#21926).
                records.clear();
            }
            if records.is_empty() {
                self.lexicals.hoisted_unreached_decls.remove(&key);
            }
        }
    }


    /// The walk of the class body `body_plan` (whose package is current) died
    /// before it reached every `sub` it had hoisted. The scope is gone, so its
    /// records must not hide the class's routines from a later registration
    /// of the same class (a forward shell's error is dropped).
    // Cost: O(o), o = the body's statements.
    pub(crate) fn forget_hoisted_class_subs(&mut self, body_plan: &[crate::opcode::ClassBodyOp]) {
        for op in body_plan {
            if self.lexicals.hoisted_unreached_decls.is_empty() {
                return;
            }
            if let crate::opcode::ClassBodyOp::ClassSub { name, .. } = op {
                let key = self.hoisted_decl_key(name.as_str());
                self.lexicals.hoisted_unreached_decls.remove(&key);
            }
        }
    }

    /// Roll every hoisted-but-not-yet-reached declaration back to what it
    /// displaced, returning what [`Self::restore_hidden_decls`] puts back.
    // Cost: O(u), u = registry entries of the unreached declarations.
    fn hide_unreached_decls(&mut self) -> RegistryUndo {
        let records: Vec<HoistedDeclRecord> = self
            .lexicals
            .hoisted_unreached_decls
            .values()
            .flat_map(|records| records.iter().rev())
            .cloned()
            .collect();
        let mut undo: RegistryUndo = Vec::new();
        for entry in records.into_iter().flat_map(|record| record.entries) {
            // A registration deferred under the key's base (ADR-21203) is
            // materialized before the table is read.
            self.materialize_pending_base(
                crate::runtime::function_table_pending::pending_base_of(entry.key),
            );
            let live = self.types.routines().functions.get(&entry.key).cloned();
            // Staleness guard: only roll back a key the hoist still owns.
            let still_owned = match (&live, &entry.installed) {
                (Some(a), Some(b)) => Arc::ptr_eq(a, b),
                (None, None) => true,
                _ => false,
            };
            if !still_owned {
                continue;
            }
            undo.push((entry.key, live));
            self.types.apply_registry_entry(entry.key, entry.displaced);
        }
        if !undo.is_empty() {
            self.invalidate_fn_resolution();
        }
        undo
    }

    // Cost: O(u), u = `undo`'s entries.
    fn restore_hidden_decls(&mut self, undo: RegistryUndo) {
        if undo.is_empty() {
            return;
        }
        // The last state taken away from a key was its first one.
        for (key, def) in undo.into_iter().rev() {
            self.types.apply_registry_entry(key, def);
        }
        self.invalidate_fn_resolution();
    }

    /// Run `apply`, a user trait handler's call. Rakudo applies a trait when it
    /// compiles the declaration, so a handler of this unit does not see the
    /// routines declared below it (#9927). An imported handler has its own
    /// unit's lexical scope, which is complete.
    // Cost: O(1) unless the unit declares a trait handler, else O(u) for the
    // unreached declarations' registry entries.
    pub(crate) fn at_trait_time<T>(
        &mut self,
        apply: impl FnOnce(&mut Self) -> Result<T, RuntimeError>,
    ) -> Result<T, RuntimeError> {
        self.control.trait_handlers_running += 1;
        let result = self.apply_hiding_unreached(apply);
        self.control.trait_handlers_running -= 1;
        result
    }

    /// The part of [`Self::at_trait_time`] about the routines a handler sees.
    // Cost: as `at_trait_time`.
    fn apply_hiding_unreached<T>(
        &mut self,
        apply: impl FnOnce(&mut Self) -> Result<T, RuntimeError>,
    ) -> Result<T, RuntimeError> {
        if !self.lexicals.unit_trait_handlers
            || self.lexicals.hoisted_unreached_decls.is_empty()
            || self.control.in_begin_time()
            || !self.control.trait_time_hidden.is_empty()
        {
            return apply(self);
        }
        self.control.trait_time_hidden = self.hide_unreached_decls();
        let line = i64::from(self.current_source_line().unwrap_or(0));
        // A handler's error leaves the compile, not the frame the `EVAL` was
        // called in: that frame's CATCH sees the error reported below.
        let result = self.with_catch_marker(apply);
        let undo = std::mem::take(&mut self.control.trait_time_hidden);
        let result = result.map_err(|error| {
            match crate::runtime::undeclared_routines::undeclared_callee(&error) {
                Some(name) if undo.iter().any(|(key, _)| crate::qualified::last_segment(*key).as_str() == name) => {
                    crate::runtime::undeclared_routines::undeclared_routine_error(&name, line, Vec::new())
                }
                _ => error,
            }
        });
        self.restore_hidden_decls(undo);
        result
    }

    pub(crate) fn begin_time_enter(&mut self) {
        if !self.control.begin_time_hidden.is_empty()
            || self.lexicals.hoisted_unreached_decls.is_empty()
        {
            self.control.begin_time_hidden.push(Vec::new());
            return;
        }
        let undo = self.hide_unreached_decls();
        self.control.begin_time_hidden.push(undo);
    }

    /// Leave a BEGIN-time region (`CheckPhaserEnd`), putting back everything
    /// [`Self::begin_time_enter`] hid.
    pub(crate) fn begin_time_leave(&mut self) {
        let Some(undo) = self.control.begin_time_hidden.pop() else {
            return;
        };
        self.restore_hidden_decls(undo);
    }


    /// Whether the running BEGIN-time region hides the routine `name`, which
    /// the program declares further down.
    // Cost: O(1) outside a region, else O(h), h = hidden registry entries.
    pub(crate) fn begin_time_hides(&self, name: &str) -> bool {
        if !self.control.in_begin_time() && self.control.trait_time_hidden.is_empty() {
            return false;
        }
        let key = self.hoisted_decl_key(name);
        let regions = self.control.begin_time_hidden.iter().flatten();
        regions.chain(&self.control.trait_time_hidden).any(|(hidden, _)| *hidden == key)
    }

    /// Unwind BEGIN-time regions left open by a throw, back to `depth` — the
    /// `begin_time_hidden` length the enclosing scope was entered with. A
    /// region whose closing opcode is skipped must not leave declarations
    /// rolled out of the registry for the rest of the program.
    pub(crate) fn begin_time_unwind_to(&mut self, depth: u32) {
        while self.control.begin_time_hidden.len() as u32 > depth {
            self.begin_time_leave();
        }
    }
}

impl crate::runtime::control_state::ControlState {
    /// Enter a BEGIN-time region (`CheckPhaserStart`). At the outermost level
    /// this hides every hoisted-but-not-yet-reached declaration; a nested
    /// region only keeps the depth aligned.
    /// Whether a BEGIN body is running (`begin_time_enter` .. `begin_time_leave`).
    // Cost: O(1).
    pub(crate) fn in_begin_time(&self) -> bool {
        !self.begin_time_hidden.is_empty()
    }

    /// Whether code that rakudo runs while it compiles is running: a BEGIN
    /// body, or a trait handler applied to a declaration.
    // Cost: O(1).
    pub(crate) fn compiling(&self) -> bool {
        self.in_begin_time() || self.trait_handlers_running > 0
    }
}

impl crate::runtime::type_state::TypeState {
    fn apply_registry_entry(&mut self, key: Symbol, def: Option<Arc<FunctionDef>>) {
        match def {
            Some(def) => {
                self.routines_mut().functions_mut().insert(key, def);
            }
            None => {
                self.routines_mut().functions_mut().remove(&key);
            }
        }
    }
}
