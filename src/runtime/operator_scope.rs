//! Compilation-unit scoping for imported operator candidates (#9944).
//!
//! Raku resolves an operator lexically: `$a * $b` inside module `B` sees the
//! core `infix:<*>` plus whatever `B` itself declared or imported, never a
//! candidate some *other* compunit imported. mutsu's routine registry is flat,
//! and a script's (or a `unit module` body's) imports land as `GLOBAL::`
//! aliases, so a bare-name operator walk from any module used to reach every
//! candidate that anyone had imported. With a `where` clause on the foreign
//! candidate, every `*` of an unrelated module paid for evaluating it (the
//! Bitcoin distribution's `FiniteField` spent 0.8 s per point operation).
//!
//! Two layers make the visibility follow the importing compunit:
//!
//! - the name-level gate `user_declared_infix_ops` records the *importing*
//!   unit rather than "visible everywhere", so a unit that neither declared
//!   nor imported an `infix:<op>` keeps the native fast paths;
//! - [`Interpreter::operator_candidate_visible`] filters the candidate walk
//!   itself, so a unit that has an `infix:<op>` of its own in scope still does
//!   not see a candidate family only some other unit imported.
//!
//! A candidate is identified by its declaring unit (its `source_file`) and its
//! operator name. Only candidates that were imported somewhere carry a record;
//! a candidate with none keeps the older name-level scoping alone.

use super::*;

impl Interpreter {

    /// Record that the unit executing right now imported the candidates
    /// `defs` of `name`.
    ///
    /// With `create`, a family with no record yet gets one (an operator is
    /// scoped by being imported); without it only families that already carry
    /// a record -- the package-less ones `scope_unit_multi_families` scoped to
    /// their declaring unit (#11004) -- gain the importer.
    // Cost: O(d), d = the imported candidates.
    pub(crate) fn record_operator_import<'a>(
        &mut self,
        name: &str,
        defs: impl IntoIterator<Item = &'a Arc<FunctionDef>>,
        create: bool,
    ) {
        let importer = self.current_unit;
        let name_sym = Symbol::intern(name);
        let mut decl_units: HashSet<Symbol> = defs
            .into_iter()
            .map(|def| self.io.unit_of_source(def.source_file.as_deref()))
            .collect();
        if !create {
            self.share_main_family_with(name_sym, importer, &decl_units);
            let Some(families) = self.module.operator_import_units.get(&name_sym) else {
                // Not scoped (yet): remember the import for when it is (see
                // `ModuleState::unscoped_import_units`).
                let table =
                    crate::runtime::cow_table_mut(&mut self.module.unscoped_import_units);
                let families = table.entry(name_sym).or_default();
                for unit in decl_units {
                    families.entry(unit).or_default().insert(importer);
                }
                return;
            };
            let unscoped: Vec<Symbol> =
                decl_units.iter().filter(|unit| !families.contains_key(*unit)).copied().collect();
            if !unscoped.is_empty() {
                let table =
                    crate::runtime::cow_table_mut(&mut self.module.unscoped_import_units);
                let earlier = table.entry(name_sym).or_default();
                for unit in unscoped {
                    earlier.entry(unit).or_default().insert(importer);
                }
            }
            decl_units.retain(|unit| {
                families
                    .get(unit)
                    .is_some_and(|importers| !importers.contains(&importer))
            });
        }
        if decl_units.is_empty() {
            return;
        }
        self.module.operator_import_gen += 1;
        let table = crate::runtime::cow_table_mut(&mut self.module.operator_import_units);
        let families = table.entry(name_sym).or_default();
        for unit in decl_units {
            families.entry(unit).or_default().insert(importer);
        }
    }



    /// Record the importing unit in the name-level operator gate
    /// (`user_declared_infix_ops`) for an imported `infix:<op>`: the operator
    /// is lexically visible in the unit that imported it, not everywhere.
    pub(crate) fn record_infix_import_gate(&mut self, name: &str) {
        if !name.starts_with("infix:<") {
            return;
        }
        let importer = self.current_unit;
        crate::runtime::cow_table_mut(&mut self.dispatch.user_declared_infix_ops)
            .entry(name.to_string())
            .or_default()
            .insert(importer);
    }

    /// Record the declaration of an `infix:<op>` in the latches the compiled
    /// tiers read.
    ///
    /// They run the core operators on plain core values only, so a declaration
    /// no such operation can reach leaves them on: an operator of a new name
    /// (`infix:<+++>`), and a `multi` (it joins the core candidates,
    /// ADR-0071) one of whose first two parameters requires an instance of a
    /// user class. While a module loads its types may not be registered yet, so
    /// there every declaration counts until [`Self::settle_infix_decls`].
    // Cost: O(m), m = bytes of `name`, and at most two type names looked up.
    pub(crate) fn note_infix_decl(&mut self, name: &str, multi: bool, param_defs: &[ParamDef]) {
        if !crate::core_infix_names::infix_routine_may_answer_core_op(name) {
            crate::vm::vm_jit::note_user_infix_decl(false);
            return;
        }
        let types: Vec<Symbol> = param_defs
            .iter()
            .take(2)
            .filter(|pd| {
                multi
                    && !pd.named
                    && !pd.slurpy
                    && !pd.double_slurpy
                    && !pd.optional_marker
                    && pd.default.is_none()
            })
            .filter_map(|pd| {
                let tc = pd.type_constraint.as_deref()?;
                let class = tc
                    .strip_suffix(":D")
                    .or_else(|| tc.strip_suffix(":U"))
                    .unwrap_or(tc);
                (!crate::compile_shared::is_builtin_type(class)).then(|| Symbol::intern(class))
            })
            .collect();
        let loading = !self.control.module_load_order.is_empty();
        let on_core_operands = loading || !self.any_user_class(&types);
        crate::vm::vm_jit::note_user_infix_decl(on_core_operands);
        if on_core_operands && !types.is_empty() {
            self.module.undecided_infix_decls.push(types);
        }
    }

    /// Whether one of `types` is a class: a type no core value is an instance
    /// of, unlike a role, a subset or an enum. A name some package also gives
    /// one of those is not trusted, since the declaration may mean that one.
    // Cost: O(t * r), t = types, r = registered roles, subsets and enums.
    fn any_user_class(&self, types: &[Symbol]) -> bool {
        types.iter().any(|t| {
            let name = t.as_str();
            let last = crate::qualified::last_segment(*t);
            let nested = |key: &str| {
                crate::qualified::last_segment(Symbol::intern(key)) == last
            };
            self.types.is_lean_nominal_class(name) && {
                let registry = self.types.registry();
                !(registry.roles.keys().any(|k| nested(k))
                    || registry.subsets.keys().any(|k| nested(k))
                    || registry.enum_types.keys().any(|k| nested(k)))
            }
        })
    }

    /// Take back the counts of the operators whose parameter types have turned
    /// out to be classes, once the unit that declares both has loaded. One
    /// still undecided keeps its count.
    // Cost: O(1) while none is undecided; else O(d), d = undecided operators.
    pub(crate) fn settle_infix_decls(&mut self) {
        if self.module.undecided_infix_decls.is_empty() {
            return;
        }
        let mut undecided = std::mem::take(&mut self.module.undecided_infix_decls);
        let before = undecided.len();
        undecided.retain(|types| !self.any_user_class(types));
        crate::vm::vm_jit::retract_user_infix_decls((before - undecided.len()) as u32);
        self.module.undecided_infix_decls = undecided;
    }

    /// Whether operator candidate `def` of `name_sym` is visible to the code
    /// running right now: always, unless a `use` imported it somewhere, in
    /// which case only its declaring unit and the importing units see it.
    ///
    /// Two anchors, as in `prelude_visible_here`: `current_unit` names the
    /// unit of the routine being executed (including an `EVAL` unit), and the
    /// frame's `def_file` covers a body entered without switching it.
    // Cost: O(e), e = EVAL nesting depth of the running code; O(1) when no
    // operator was ever imported.
    pub(crate) fn operator_candidate_visible(&self, name_sym: Symbol, def: &FunctionDef) -> bool {
        if self.module.operator_import_units.is_empty() {
            return true;
        }
        let Some(families) = self.module.operator_import_units.get(&name_sym) else {
            return true;
        };
        let decl_unit = self.io.unit_of_source(def.source_file.as_deref());
        let Some(importers) = families.get(&decl_unit) else {
            return true;
        };
        let executing = self.executing_unit_sym();
        [self.current_unit, executing].into_iter().any(|anchor| {
            self.unit_chain_contains_unit(anchor, decl_unit)
                || self.unit_chain_contains(anchor, importers)
        })
    }



    /// Whether the code of the compunit `unit` sees `def`, a candidate of the
    /// family `name`: [`Self::operator_candidate_visible`] for a given unit.
    // Cost: O(1) hash probes.
    pub(crate) fn family_visible_to_unit(
        &self,
        name: Symbol,
        def: &FunctionDef,
        unit: Symbol,
    ) -> bool {
        let decl_unit = self.io.unit_of_source(def.source_file.as_deref());
        decl_unit == unit
            || self
                .module
                .operator_import_units
                .get(&name)
                .and_then(|families| families.get(&decl_unit))
                .is_none_or(|importers| importers.contains(&unit))
    }

    /// Drop the operator candidates of `name` that the running code cannot
    /// see (see [`Self::operator_candidate_visible`]).
    // Cost: O(c * e), c = candidates, e = EVAL nesting depth.
    pub(crate) fn retain_visible_operator_candidates(
        &self,
        name: &str,
        candidates: &mut Vec<(String, Arc<FunctionDef>)>,
    ) {
        if !self.module.operator_has_import_scope(name) {
            return;
        }
        let name_sym = Symbol::intern(name);
        candidates.retain(|(_, def)| self.operator_candidate_visible(name_sym, def));
    }

    /// `def` itself when the running code can see it as a candidate of
    /// operator `name`, `None` otherwise.
    pub(crate) fn visible_operator_def(
        &self,
        name: &str,
        def: Arc<FunctionDef>,
    ) -> Option<Arc<FunctionDef>> {
        if !self.module.operator_has_import_scope(name)
            || self.operator_candidate_visible(Symbol::intern(name), &def)
        {
            Some(def)
        } else {
            None
        }
    }
}

/// The operator gate (`user_declared_infix_ops`) to put back when a scope
/// exits: `snapshot`, plus every unit other than `scope_unit` that `now`
/// gained meanwhile. Those are the declarations and imports of modules
/// the scope loaded, which outlive it; only the scope's own unit is
/// lexically rolled back.
// Cost: O(1) when the table is unchanged; else O(n), n = entries of `now`.
pub(crate) fn keep_foreign_unit_infix_ops(
    snapshot: std::sync::Arc<crate::runtime::dispatch_state::InfixOpGate>,
    now: &std::sync::Arc<crate::runtime::dispatch_state::InfixOpGate>,
    scope_unit: Symbol,
) -> std::sync::Arc<crate::runtime::dispatch_state::InfixOpGate> {
    if std::sync::Arc::ptr_eq(&snapshot, now) {
        return snapshot;
    }
    let mut result = snapshot;
    for (name, files) in now.iter() {
        let before = result.get(name);
        // An empty set is "visible everywhere"; keep the snapshot's own
        // answer for it.
        if before.is_some_and(|b| b.is_empty()) {
            continue;
        }
        let gained: Vec<Symbol> = files
            .iter()
            .copied()
            .filter(|unit| *unit != scope_unit && !before.is_some_and(|b| b.contains(unit)))
            .collect();
        if gained.is_empty() {
            continue;
        }
        crate::runtime::cow_table_mut(&mut result)
            .entry(name.clone())
            .or_default()
            .extend(gained);
    }
    result
}

impl crate::runtime::module_state::ModuleState {
    /// The `unit module` whose own body is running: the innermost declared
    /// one of `unit_module_loading_stack`, unless the file loading right now
    /// is a bare file nested in it. What a body exports or imports belongs to
    /// its own compunit, never to the unit module that merely `use`d it.
    // Cost: O(1).
    pub(crate) fn declared_unit_module_here(&self) -> Option<&String> {
        let unit_mod = self.unit_module_loading_stack.last()?;
        let bare_body = self.module_load_stack.last().is_some_and(|loading| {
            !self.world.module_declared_unit_packages.read()
                .contains_key(&Symbol::intern(loading))
        });
        (!bare_body).then_some(unit_mod)
    }

    /// Whether any operator candidate of `name` carries an import record, so
    /// its resolution depends on the unit asking.
    // Cost: O(1).
    #[inline]
    pub(crate) fn operator_has_import_scope(&self, name: &str) -> bool {
        !self.operator_import_units.is_empty()
            && Symbol::lookup(name)
                .is_some_and(|sym| self.operator_import_units.contains_key(&sym))
    }

    /// [`Self::operator_has_import_scope`] for an already-interned name.
    // Cost: O(1).
    #[inline]
    pub(crate) fn operator_has_import_scope_sym(&self, name: Symbol) -> bool {
        !self.operator_import_units.is_empty()
            && self.operator_import_units.contains_key(&name)
    }
}

impl crate::runtime::module_state::ModuleState {
    /// The `unit module` an operator import should be installed into, if the
    /// module whose body is running declares one.
    ///
    /// `unit_module_loading_stack` names the innermost *declared* unit module,
    /// which is an ENCLOSING module's when the body running is a bare file
    /// (no `unit` declarator) loaded from inside it -- `unit module A; use B;`
    /// with a bare `B.rakumod` that itself `use`s an operator provider. Taking
    /// that name installed the operator into `A`'s package, so `B`'s own
    /// bodies (which live in `GLOBAL`) lost it. A bare file imports into its
    /// own compunit instead.
    // Cost: O(1).
    pub(crate) fn enclosing_unit_module_for_operators(&self) -> Option<String> {
        self.declared_unit_module_here().cloned()
    }
}
