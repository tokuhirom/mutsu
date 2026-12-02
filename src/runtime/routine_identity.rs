//! A routine's identity for `does` (ADR-11827).
//!
//! `does` on a routine stores the resulting composition in the routine's
//! shared cell ([`crate::value::RoutineCell`]); a routine value used as a
//! method receiver or role-checked is viewed through that cell, so every
//! alias of the routine -- an earlier `my $g = &f`, a role argument that
//! captured it, a closure's `self`, a registry rebuild -- answers with the
//! same roles, as rakudo's in-place rebless does.

use super::*;
use crate::value::RoutineCell;

/// `value` taken apart into what its compositions are layered around and the
/// compositions, innermost first: a role mixed in again is a layer of its own
/// (`Sub+{R}+{R}`, #20004).
// Cost: O(l), l = layers.
pub(crate) fn peel_mixins(
    value: &Value,
) -> (Arc<Value>, Vec<crate::gc::Gc<crate::value::MixinOverrides>>) {
    let mut layers = Vec::new();
    let mut core = Arc::new(value.clone());
    while let ValueView::Mixin(inner, overrides) = core.view() {
        layers.push(overrides.clone());
        let next = inner.clone();
        core = next;
    }
    layers.reverse();
    (core, layers)
}

impl Interpreter {
    /// The composition cell of a routine value: a Sub, or a Mixin over one.
    // Cost: O(l), l = composition layers (almost always at most 1).
    pub(crate) fn routine_cell_of(value: &Value) -> Option<RoutineCell> {
        match value.view() {
            ValueView::Sub(data) => Some(data.routine_cell.clone()),
            ValueView::Mixin(..) => match peel_mixins(value).0.view() {
                ValueView::Sub(data) => Some(data.routine_cell.clone()),
                _ => None,
            },
            _ => None,
        }
    }

    /// The composition cell of the declaration a `Method`/`Submethod` object
    /// stands for (#12287). A lookup (`.^find_method`, `.^lookup`, `.^methods`)
    /// builds a fresh object per call, so the object only carries the identity
    /// (owner, name, candidate index) of its `MethodDef`; the def's
    /// `routine_cell` is where a `does` has to land for later lookups to see it.
    // Cost: O(c), c = candidates of the method family (clones the family).
    pub(crate) fn method_object_cell(&self, value: &Value) -> Option<RoutineCell> {
        let inner = match value.view() {
            ValueView::Mixin(inner, _) => inner.clone(),
            _ => Arc::new(value.clone()),
        };
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = inner.view()
        else {
            return None;
        };
        let class_name = class_name.resolve();
        if !matches!(class_name.as_str(), "Method" | "Submethod") {
            return None;
        }
        let map = attributes.as_map();
        let owner = map.get("__mutsu_lookup_class")?.to_string_value();
        let name = map.get("__mutsu_lookup_method")?.to_string_value();
        // A `proto`'s dispatcher object composes onto the proto's own cell,
        // the one its lookups read back (`method_object_with_routine_mixins`).
        if map.get("is_dispatcher").is_some_and(|v| v.truthy())
            && let Some(proto) = self.registry().method_entry_proto(&owner, &name)
        {
            return Some(proto.routine_cell.clone());
        }
        let idx = match map.get("__mutsu_lookup_candidate_idx").map(|v| v.view()) {
            Some(ValueView::Int(i)) => i as usize,
            _ => 0,
        };
        self.registry()
            .user_method_overloads(&owner, &name)?
            .get(idx)
            .map(|def| def.routine_cell.clone())
    }

    /// `candidate` as its routine currently is: a `Sub` through its own
    /// composition cell ([`Self::routine_current_view`]), a `Method` object
    /// through its declaration's ([`Self::method_object_cell`]). A routine's
    /// `.candidates` are the dispatcher's own objects in rakudo, so a role a
    /// `does` mixed into one is on it the next time it is asked (#19955).
    // Cost: O(1) for a Sub; O(c) for a Method object (its family's lookup).
    pub(crate) fn candidate_as_current(&self, candidate: Value) -> Value {
        if let Some(current) = Self::routine_current_view(&candidate) {
            return current;
        }
        let Some(cell) = self.method_object_cell(&candidate) else {
            return candidate;
        };
        let (inner, layers) = peel_mixins(&candidate);
        Self::view_through_cell(&inner, &layers, &cell).unwrap_or(candidate)
    }

    /// `.candidates` / `.dispatchees` of a `Method`/`Submethod` object: the
    /// candidates it was built with, each as its declaration currently is
    /// ([`Self::candidate_as_current`]). `None` for any other call.
    // Cost: O(c * c'), c = candidates, c' = their family's lookup.
    pub(crate) fn method_object_current_candidates(
        &self,
        class_name: &str,
        method: &str,
        attributes: &crate::value::InstanceAttrs,
    ) -> Option<Value> {
        if !matches!(class_name, "Method" | "Submethod")
            || !matches!(method, "candidates" | "dispatchees")
        {
            return None;
        }
        let (items, _) = attributes.as_map().get("candidates").cloned()?.into_array()?;
        Some(Value::array(
            items
                .iter()
                .map(|candidate| self.candidate_as_current(candidate.clone()))
                .collect(),
        ))
    }

    /// `$method does R` on a method object: compose onto the declaration's
    /// current composition and record the result in its cell, so every later
    /// lookup of the method carries it (#12287).
    // Cost: O(c) for the lookup of the cell, plus the composition itself.
    pub(crate) fn does_on_method_object(
        &mut self,
        cell: &RoutineCell,
        left: Value,
        compose: impl FnOnce(&mut Self, Value) -> Result<Value, RuntimeError>,
    ) -> Result<Value, RuntimeError> {
        let inner = peel_mixins(&left).0;
        let earlier = cell.get();
        let view = cell
            .composed_view((*inner).clone())
            .unwrap_or_else(|| (*inner).clone());
        let composed = compose(self, view)?;
        let stored = Self::store_composition(cell, composed, earlier.as_ref());
        // The composition lives in the def's cell, not in a registry table,
        // so nothing else announces it: invalidate the memoized `.^lookup`
        // answers, which were built before this composition (#14853).
        self.registry_mut().bump_method_generation();
        Ok(stored)
    }

    /// `value` as its routine currently is: `Mixin(inner Sub, composition)`
    /// when roles were composed into the routine and `value` does not already
    /// carry exactly that composition. `None` for a non-routine, a routine
    /// never mixed into, and a value that is already current.
    // Cost: O(1); one atomic load for a routine never mixed into.
    pub(crate) fn routine_current_view(value: &Value) -> Option<Value> {
        match value.view() {
            // The cell is asked first: a routine never mixed into (nearly
            // every closure call) must not pay the `Arc` allocation.
            ValueView::Sub(data) => {
                let cell = &data.routine_cell;
                cell.get()?;
                cell.composed_view(value.clone())
            }
            ValueView::Mixin(..) => {
                let (inner, layers) = peel_mixins(value);
                let ValueView::Sub(data) = inner.view() else {
                    return None;
                };
                Self::view_through_cell(&inner, &layers, &data.routine_cell)
            }
            _ => None,
        }
    }

    /// `inner` with `cell`'s composition and layers around it, unless `layers`
    /// (the value's own, innermost first) are exactly those already. `None`
    /// when nothing was composed or the value is current.
    // Cost: O(l), l = layers.
    fn view_through_cell(
        inner: &Arc<Value>,
        layers: &[crate::gc::Gc<crate::value::MixinOverrides>],
        cell: &RoutineCell,
    ) -> Option<Value> {
        let current = cell.get()?;
        let current_layers = cell.layers();
        let same = layers.len() == current_layers.len() + 1
            && crate::gc::Gc::ptr_eq(&layers[0], &current)
            && layers[1..]
                .iter()
                .zip(&current_layers)
                .all(|(a, b)| crate::gc::Gc::ptr_eq(a, b));
        if same {
            return None;
        }
        cell.composed_view((**inner).clone())
    }

    /// `value` as its routine currently is, when roles composed into the
    /// routine's identity cell provide a `CALL-ME` that calling `value` must
    /// go through. `None` for every other value, including one that already
    /// carries the current composition.
    // Cost: O(1) for a routine never mixed into; else O(r), r = composed roles.
    pub(crate) fn routine_call_me_view(&self, value: &Value) -> Option<Value> {
        let current = Self::routine_current_view(value)?;
        let (_, layers) = peel_mixins(&current);
        layers
            .iter()
            .flat_map(|overrides| overrides.keys())
            .any(|key| {
                key.strip_prefix("__mutsu_role__")
                    .is_some_and(|role| self.role_has_method(role, "CALL-ME"))
            })
            .then_some(current)
    }

    /// [`Self::routine_call_me_view`] of the routine `def` declares.
    // Cost: O(1) when the routine was never mixed into; else a def clone.
    pub(crate) fn call_me_view_of_def(&self, def: &crate::ast::FunctionDef) -> Option<Value> {
        def.routine_cell.get()?;
        self.routine_call_me_view(&self.sub_value_from_function_def(def.clone()))
    }

    /// The routine a by-name call of `name` reaches, viewed through a
    /// composed `CALL-ME` role (see [`Self::routine_call_me_view`]): the
    /// interpreter's call path, which has no env `&name` binding to find it
    /// by once the declaring module's load is over (#12907). A proto or multi
    /// name is left to dispatch.
    // Cost: O(1) unless some routine was mixed into; then a name resolution.
    pub(crate) fn call_me_routine_for_name(&self, name: &str) -> Option<Value> {
        if !crate::value::RoutineCell::any_composed()
            || self.has_proto(name)
            || self.has_multi_candidates_unindexed(name)
        {
            return None;
        }
        let def = if crate::qualified::is_qualified_str(name) {
            self.routines().function_def(Symbol::intern(name))
        } else {
            self.resolve_function(name)
        }?;
        self.call_me_view_of_def(&def)
    }

    /// Record `composed` -- the result of a `does` on a routine -- as that
    /// routine's composition, and return the value to hand back. When the
    /// routine already had a composition (`earlier`), the new one keeps its
    /// live role cell ([`crate::value::MixinOverrides::rebased_on`]): the
    /// object is the same, so its role attributes are too. A non-routine
    /// result is returned unchanged.
    // Cost: O(1), plus O(m + a) to rebase (m = markers, a = role attributes).
    pub(crate) fn note_routine_composition(
        composed: Value,
        earlier: Option<&crate::gc::Gc<crate::value::MixinOverrides>>,
    ) -> Value {
        if !matches!(composed.view(), ValueView::Mixin(..)) {
            return composed;
        }
        let cell = match peel_mixins(&composed).0.view() {
            ValueView::Sub(data) => data.routine_cell.clone(),
            _ => return composed,
        };
        Self::store_composition(&cell, composed, earlier)
    }

    /// [`Self::note_routine_composition`] for a `cell` that is not the inner
    /// `Sub`'s own: a method object's, held by its `MethodDef` (#12287).
    // Cost: as `note_routine_composition`.
    pub(crate) fn store_composition(
        cell: &RoutineCell,
        composed: Value,
        earlier: Option<&crate::gc::Gc<crate::value::MixinOverrides>>,
    ) -> Value {
        let (inner, mut layers) = peel_mixins(&composed);
        if layers.is_empty() {
            return composed;
        }
        let overrides = layers.remove(0);
        let overrides = match earlier {
            Some(earlier) if !crate::gc::Gc::ptr_eq(earlier, &overrides) => {
                crate::gc::Gc::new(overrides.rebased_on(earlier))
            }
            _ => overrides,
        };
        cell.set(overrides);
        cell.set_layers(layers);
        cell.composed_view((*inner).clone()).unwrap_or(composed)
    }
}
