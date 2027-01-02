//! The declared types of a unit's own file-scope `@`/`%` lexicals (#13086).
//!
//! A `unit module`'s body runs in its loader's env. Its file-scope lexicals
//! move out of that env into `unit_lexicals` when the load ends, but their
//! declared element types live in env metadata lanes
//! (`__mutsu_type::%seen`; a key type now travels on the hash) under qualified
//! names, which nothing took out. They stayed in the importer's env, so the
//! next module declaring a same-named typed hash overwrote them, and the first
//! module's routines checked their stores against the second module's types:
//!
//! ```text
//!   unit module MA; my %seen{List}; sub put($k) is export { %seen{$k} = 1 }
//!   unit module MB; my %seen{Hash}; ...
//!   use MA; use MB; put((1, 2));   # "expected Hash but got List"
//! ```
//!
//! So leaving a unit body records each `@`/`%` lexical's lanes per unit, as
//! `vm_class_body_static_types` does per class, and puts the importer's lanes
//! back. A constraint read that finds no lane in the env asks the running
//! unit's record, through the same package walk that finds the unit's
//! lexical itself (`unit_lexical_slot`).

use super::*;

impl Interpreter {
    /// Before a unit body runs: the importer's lanes for the unit's `@`/`%`
    /// lexicals `names`, for [`Self::leave_unit_lexical_meta_lanes`] to put
    /// back.
    // Cost: O(n), n = `names`, one env probe per lane.
    pub(crate) fn snapshot_unit_lexical_meta_lanes(
        &self,
        names: &[String],
    ) -> Vec<(Symbol, Option<Value>)> {
        names
            .iter()
            .flat_map(|name| unit_lexical_meta_lane_keys(name))
            .map(|lane| (lane, self.env().get_sym(lane).cloned()))
            .collect()
    }

    /// Leaving the body of `unit`: record the lanes the body declared for its
    /// `@`/`%` lexicals under `unit`, then restore the importer's lanes from
    /// `saved` (taken by [`Self::snapshot_unit_lexical_meta_lanes`]).
    // Cost: O(n), n = lanes in `saved`, one env probe and one insert or remove
    // each.
    pub(crate) fn leave_unit_lexical_meta_lanes(
        &mut self,
        unit: &str,
        saved: Vec<(Symbol, Option<Value>)>,
    ) {
        let declared: Vec<(String, Value)> = saved
            .iter()
            .filter_map(|(lane, _)| {
                let value = self.env().get_sym(*lane)?;
                matches!(value.view(), ValueView::Str(_)).then(|| (lane.resolve(), value.clone()))
            })
            .collect();
        if !declared.is_empty() {
            self.lexicals.unit_lexical_meta_lanes.write(|table| {
                table.entry(unit.to_string()).or_default().extend(declared);
            });
        }
        for (lane, previous) in saved {
            match previous {
                Some(value) => {
                    self.env_mut().insert_sym(lane, value);
                }
                None => {
                    self.env_mut().remove_sym(lane);
                }
            }
        }
    }

    /// The declared-type lane `lane` a constraint read checks against.
    ///
    /// A unit's routine runs with its loader's frames below it, and a same-named
    /// `@`/`%` lexical of the loader has a lane there, so the running unit's
    /// record must answer ahead of the caller chain. A lane the running frame
    /// declares itself (a routine-local `my %seen{Str}`) answers ahead of both.
    // Cost: O(1) env probe when no unit recorded a lane of that name;
    // otherwise O(d) for the frame's tiers plus `unit_lexical_meta_lane`.
    #[inline]
    pub(crate) fn declared_meta_lane(&self, lane: Symbol) -> Option<Value> {
        let recorded = {
            let table = self.lexicals.unit_lexical_meta_lanes.read();
            !table.is_empty() && table.contains_name(lane.as_str())
        };
        if !recorded {
            return self.env().get_record_sym(lane).cloned();
        }
        self.env()
            .get_sym_in_frame(lane)
            .cloned()
            .or_else(|| self.unit_lexical_meta_lane(lane))
            .or_else(|| self.env().get_record_sym(lane).cloned())
    }

    /// [`Self::declared_meta_lane`] of the variable `name`. A loaded module's
    /// own untyped variable has no lane, and what the env shows below the
    /// module's frame is the lane of the caller's variable of the spelling.
    // Cost: as `declared_meta_lane`; in a module's code plus one by-name
    // lookup.
    pub(crate) fn declared_meta_lane_of(&self, name: Symbol, lane: Symbol) -> Option<Value> {
        let text = name.as_str();
        let Some(found) = self.declared_meta_lane(lane) else {
            let code = self.running_code()?;
            if !text.starts_with(['@', '%'])
                || !self.module.code_is_loaded_module_code(code)
                || code.is_routine_scoped_free(name)
                || self.local_in_scope(code, name)
            {
                return None;
            }
            let held = self
                .unit_lexical_slot(text, Some(name))
                .or_else(|| self.our_package_container_for(text, Some(name)))?;
            return self.bound_container_lane(&held);
        };
        let Some(code) = self.running_code() else {
            return Some(found);
        };
        let in_module = self.module.code_is_loaded_module_code(code);
        if text.starts_with('&')
            || !(in_module || text.starts_with(['@', '%']))
            || (self.env().get_sym_in_frame(lane).is_some()
                && !(in_module && self.names_file_variable_beside_hiding_block(code, name)))
        {
            return Some(found);
        }
        // In the program itself an untyped variable of a routine can have the
        // name of a typed one around it.
        if !in_module {
            return (!self.record_is_of_a_caller(name, &found)).then_some(found);
        }
        // A variable of an enclosing routine has its record next to it, never
        // in that of the unit, whose variable of the name it hides.
        if code.is_routine_scoped_free(name) {
            let found = self.env().get_record_sym(lane)?;
            return (!self.record_is_of_a_caller(name, found)).then(|| found.clone());
        }
        let held = match self.unit_lexical_slot(text, Some(name)) {
            // A file without `unit` keeps its `our` variables beside its `my`.
            Some(held) if self.get_our_var(text).is_some() => Some(held),
            Some(held) => {
                return self
                    .unit_lexical_meta_lane(lane)
                    .or_else(|| self.bound_container_lane(&held));
            }
            None if self.package_scope_lexical_in(code, text).is_some() => {
                return self.unit_lexical_meta_lane(lane);
            }
            None => None,
        };
        let ours = held
            .or_else(|| self.our_package_container_for(text, Some(name)))
            .or_else(|| self.our_package_scalar_for(text, Some(name)));
        let Some(ours) = ours else {
            return Some(found);
        };
        self.unit_lexical_meta_lane(lane).or_else(|| {
            // The record of an `our` variable of a file without `unit` is only
            // in the env, where a caller's variable of the name can have its
            // own: the container tells which it is.
            let held = self.types.bound_container_constraint(text, &ours)?;
            let is_held = |of: &str| of == held;
            match found.view() {
                ValueView::Str(tc) => is_held(tc.as_str()),
                ValueView::Pair(declared, current) => {
                    is_held(declared) || current.as_str().is_some_and(is_held)
                }
                _ => false,
            }
            .then_some(found)
            .or_else(|| self.bound_container_lane(&ours))
        })
    }

    /// The record of a file's variable that holds `held` and has none of
    /// its own: an untyped one bound to a typed container (`my @v :=
    /// Array[Int].new`) obeys the type of the container.
    // Cost: O(1).
    fn bound_container_lane(&self, held: &Value) -> Option<Value> {
        let held = held.deref_container();
        // A hash's key type travels on the hash, not in the record (#21148).
        let current = self.types.container_type_metadata(&held)?.value_type;
        if current.is_empty() {
            return None;
        }
        Some(Value::pair(
            String::new(),
            crate::runtime::constraint_meta::constraint_meta_value_str(&current),
        ))
    }

    /// Whether `name` means the file's variable here although a block of the
    /// running `code` has one of its own: the record a loop's block left in
    /// the frame (`for 1 { my @v := Array[Int].new }`) is not the file's.
    // Cost: O(h), h = the code's block variables that hide an outer one; then
    // one by-name lookup.
    fn names_file_variable_beside_hiding_block(&self, code: &CompiledCode, name: Symbol) -> bool {
        code.hiding_block_slots
            .iter()
            .any(|&slot| code.locals_sym.get(slot as usize) == Some(&name))
            && !self.local_in_scope(code, name)
            && self.unit_lexical_slot(name.as_str(), Some(name)).is_some()
    }

    /// Whether `found`, which the env shows for the variable `name` of a
    /// routine around the running closure, is the record of a caller's
    /// variable of the name: an untyped declaration leaves none, and the
    /// Array or Hash of a typed one has the type too.
    // Cost: O(d), d = env tiers walked.
    fn record_is_of_a_caller(&self, name: Symbol, found: &Value) -> bool {
        let Some(held) = self.env().get_sym(name).map(Value::deref_container) else {
            return false;
        };
        matches!(found.view(), ValueView::Str(_))
            && matches!(held.view(), ValueView::Array(..) | ValueView::Hash(..))
            && self
                .types
                .bound_container_constraint(name.as_str(), &held)
                .is_none()
    }

    /// The running unit's recorded lane `lane` (a `Str` type name).
    // Cost: O(1) when no unit recorded a lane of that name; otherwise O(c·d),
    // c = candidate packages (at most four), d = their `::` depth.
    pub(crate) fn unit_lexical_meta_lane(&self, lane: Symbol) -> Option<Value> {
        let table = self.lexicals.unit_lexical_meta_lanes.read();
        let lane_name = lane.as_str();
        if table.is_empty() || !table.contains_name(lane_name) {
            return None;
        }
        if let Some(unit) = self.running_compunit_lexical_unit()
            && let Some(found) = table.get(unit.as_str()).and_then(|m| m.get(lane_name))
        {
            return Some(found.clone());
        }
        let owner = self.routine_stack().last().and_then(|frame| {
            self.lexical_package_for_frame(frame.def_file)
                .or(frame.lexical_package)
        });
        self.unit_lexical_candidates(self.current_package_sym())
            .into_iter()
            .flatten()
            .find_map(|candidate| {
                crate::vm::vm_env_helpers::lookup_unit_lexical_chain(
                    &table, candidate, lane_name, owner,
                )
                .cloned()
            })
    }
}

/// The env metadata lanes of a unit's `@`/`%` lexical `name`: its element
/// type (a hash's key type travels on the hash, #21148). Empty for a
/// scalar or code name.
// Cost: O(|name|), one meta-key derivation.
fn unit_lexical_meta_lane_keys(name: &str) -> Vec<Symbol> {
    if !name.starts_with(['@', '%']) {
        return Vec::new();
    }
    vec![crate::runtime::runtime_var_meta::type_meta_key_for_sym(
        Symbol::intern(name),
    )]
}
