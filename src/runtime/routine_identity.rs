//! A routine's identity for `does` (ADR-11827).
//!
//! `does` on a routine stores the resulting composition in the routine's
//! shared cell ([`crate::value::RoutineCell`]); a routine value used as a
//! method receiver or role-checked is viewed through that cell, so every
//! alias of the routine -- an earlier `my $g = &f`, a role argument that
//! captured it, a closure's `self`, a registry rebuild -- answers with the
//! same roles, as rakudo's in-place rebless does.

use crate::value::{FunctionDefHostExt};
use super::*;
use crate::runtime::registry::DISPATCHER_WRAP_IDX;
use crate::value::RoutineCell;

impl Interpreter {


    /// `candidate` as its routine currently is: a `Sub` through its own
    /// composition cell ([`Self::routine_current_view`]), a `Method` object
    /// through its declaration's ([`crate::runtime::type_state::TypeState::method_object_cell`]). A routine's
    /// `.candidates` are the dispatcher's own objects in rakudo, so a role a
    /// `does` mixed into one is on it the next time it is asked (#19955).
    // Cost: O(1) for a Sub; O(c) for a Method object (its family's lookup).
    pub(crate) fn candidate_as_current(&self, candidate: Value) -> Value {
        if let Some(current) = Self::routine_current_view(&candidate) {
            return current;
        }
        let Some(cell) = self.declaration_cell_of(&candidate) else {
            return candidate;
        };
        let (inner, layers) = crate::value::peel_mixins(&candidate);
        view_through_cell(&inner, &layers, &cell).unwrap_or(candidate)
    }

    /// The routine `value` with the roles composed into it, for a question about
    /// its type; `None` when `value` is no routine, has none, or shows them
    /// already. Unlike [`Self::routine_current_view`] this also answers for a
    /// method object and for a named regex.
    // Cost: O(1) while no routine of the program has a role, and for a value
    // that is no routine; else as [`Self::declaration_cell_of`].
    pub(crate) fn composed_routine_view(&self, value: &Value) -> Option<Value> {
        if !RoutineCell::any_composed() {
            return None;
        }
        match value.view() {
            ValueView::Sub(_) => Self::routine_current_view(value),
            ValueView::Routine { is_regex: true, .. }
            | ValueView::Regex(_)
            | ValueView::RegexWithAdverbs(_) => {
                self.declaration_cell_of(value)?.composed_view(value.clone())
            }
            ValueView::Instance { class_name, .. }
                if crate::sym_in!(class_name, "Method" | "Submethod" | "Regex") =>
            {
                self.declaration_cell_of(value)?.composed_view(value.clone())
            }
            _ => None,
        }
    }

    /// The composition cell of the declaration a method object or a named regex
    /// (`&r`) stands for: neither value holds the cell itself.
    // Cost: as `TypeState::method_object_cell`; a regex costs one table probe
    // or one name resolution.
    pub(crate) fn declaration_cell_of(&self, value: &Value) -> Option<RoutineCell> {
        self.types.method_object_cell(value).or_else(|| {
            let inner = crate::value::peel_mixins(value).0;
            // A regex literal's, once it was wrapped.
            if let Some((package, name)) =
                crate::runtime::regex::regex_wrapped_match::regex_literal_wrap_key(&inner)
            {
                return self.types.registry().method_entry_wrap_cell(package, &name, 0);
            }
            let ValueView::Routine {
                package,
                name,
                is_regex: true,
                ..
            } = inner.view()
            else {
                return None;
            };
            self.types
                .regex_declaration_cell(package.resolve().as_str(), name.resolve().as_str())
                .or_else(|| {
                    let defs = self.resolve_token_defs(name.resolve().as_str())?;
                    defs.first().map(|def| def.routine_cell().clone())
                })
        })
    }

    /// [`Self::declaration_cell_of`] for a `does` on `value`, which has to
    /// land in a cell for a later lookup of the method to see it.
    // Cost: as `declaration_cell_of`.
    pub(crate) fn declaration_cell_for_mixin(&self, value: &Value) -> Option<RoutineCell> {
        self.declaration_cell_of(value)
            .or_else(|| self.types.method_object_cell_for_mixin(value))
    }

    /// The composition of the sub `value`, which a `does` is about to extend.
    // Cost: O(l), l = composition layers.
    pub(crate) fn composition_before_mixin(
        &self,
        value: &Value,
    ) -> Option<crate::gc::Gc<crate::value::MixinOverrides>> {
        let cell = routine_cell_of(value)?;
        self.note_run_time_mixin(&cell);
        cell.get()
    }

    /// Note on `cell` that its routine is mixed into, unless a `BEGIN` or a
    /// trait of the declaration does it.
    // Cost: as `RoutineCell::note_run_time_mixin`.
    fn note_run_time_mixin(&self, cell: &RoutineCell) {
        if !self.control.in_begin_time() {
            cell.note_run_time_mixin();
        }
    }

    /// `method`, the object just built for an accessor or a method of a
    /// built-in class, with the roles the program mixed into the method.
    // Cost: O(1) while no routine of the program has a role; else as
    // `TypeState::method_object_cell`.
    pub(crate) fn method_with_mixed_in_roles(&self, method: Value) -> Value {
        self.composed_routine_view(&method).unwrap_or(method)
    }

    /// `regex`, just built for a named regex, with the roles its declaration
    /// was given (#24029).
    // Cost: O(1) while no routine of the program has a role; else as
    // [`Self::declaration_cell_of`].
    pub(crate) fn regex_with_declared_roles(&self, regex: Value) -> Value {
        if !RoutineCell::any_composed() {
            return regex;
        }
        self.declaration_cell_of(&regex)
            .and_then(|cell| cell.composed_view(regex.clone()))
            .unwrap_or(regex)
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
        self.note_run_time_mixin(cell);
        let inner = crate::value::peel_mixins(&left).0;
        let earlier = cell.get();
        let view = cell
            .composed_view((*inner).clone())
            .unwrap_or_else(|| (*inner).clone());
        let composed = compose(self, view)?;
        let stored = store_composition(cell, composed, earlier.as_ref());
        // The composition lives in the def's cell, not in a registry table,
        // so nothing else announces it: invalidate the memoized `.^lookup`
        // answers, which were built before this composition (#14853).
        self.types.registry_mut().bump_method_generation();
        Ok(stored)
    }

    /// `value` as its routine currently is: `Mixin(inner Sub, composition)`
    /// when roles were composed into the routine and `value` does not already
    /// carry exactly that composition. `None` for a non-routine, a routine
    /// never mixed into, and a value that is already current.
    // Cost: O(1); one atomic load for a routine never mixed into.
    pub(crate) fn routine_current_view(value: &Value) -> Option<Value> {
        // A code value reads its cell through the typed peek (the `Sub` arm
        // below, ADR-22594); only a `Mixin` can answer otherwise.
        if let Some(data) = value.as_sub() {
            let cell = &data.routine_cell;
            cell.get()?;
            return cell.composed_view(value.clone());
        }
        if !value.is_mixin_value() {
            return None;
        }
        match value.view() {
            // The cell is asked first: a routine never mixed into (nearly
            // every closure call) must not pay the `Arc` allocation.
            ValueView::Sub(data) => {
                let cell = &data.routine_cell;
                cell.get()?;
                cell.composed_view(value.clone())
            }
            ValueView::Mixin(..) => {
                let (inner, layers) = crate::value::peel_mixins(value);
                let ValueView::Sub(data) = inner.view() else {
                    return None;
                };
                view_through_cell(&inner, &layers, &data.routine_cell)
            }
            _ => None,
        }
    }


    /// `value` as its routine currently is, when roles composed into the
    /// routine's identity cell provide a `CALL-ME` that calling `value` must
    /// go through. `None` for every other value, including one that already
    /// carries the current composition.
    // Cost: O(1) for a routine never mixed into; else O(r), r = composed roles.
    pub(crate) fn routine_call_me_view(&self, value: &Value) -> Option<Value> {
        let current = Self::routine_current_view(value)?;
        let (_, layers) = crate::value::peel_mixins(&current);
        layers
            .iter()
            .flat_map(|overrides| overrides.keys())
            .any(|key| {
                key.strip_prefix("__mutsu_role__")
                    .is_some_and(|role| self.types.role_has_method(role, "CALL-ME"))
            })
            .then_some(current)
    }

    /// [`Self::routine_call_me_view`] of the routine `def` declares.
    // Cost: O(1) when the routine was never mixed into; else a def clone.
    pub(crate) fn call_me_view_of_def(&self, def: &crate::ast::FunctionDef) -> Option<Value> {
        def.routine_cell().get()?;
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
            self.types.routines().function_def(Symbol::intern(name))
        } else {
            self.resolve_function(name)
        }?;
        self.call_me_view_of_def(&def)
    }


}

/// The composition cell of a routine value: a Sub, or a Mixin over one.
// Cost: O(l), l = composition layers (almost always at most 1).
pub(crate) fn routine_cell_of(value: &Value) -> Option<RoutineCell> {
    match value.view() {
        ValueView::Sub(data) => Some(data.routine_cell.clone()),
        ValueView::Mixin(..) => match crate::value::peel_mixins(value).0.view() {
            ValueView::Sub(data) => Some(data.routine_cell.clone()),
            _ => None,
        },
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
    let cell = match crate::value::peel_mixins(&composed).0.view() {
        ValueView::Sub(data) => data.routine_cell.clone(),
        _ => return composed,
    };
    store_composition(&cell, composed, earlier)
}

/// [`note_routine_composition`] for a `cell` that is not the inner
/// `Sub`'s own: a method object's, held by its `MethodDef` (#12287).
// Cost: as `note_routine_composition`.
pub(crate) fn store_composition(
    cell: &RoutineCell,
    composed: Value,
    earlier: Option<&crate::gc::Gc<crate::value::MixinOverrides>>,
) -> Value {
    let (inner, mut layers) = crate::value::peel_mixins(&composed);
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

impl crate::runtime::type_state::TypeState {
    /// The composition cell of the regex `name` declared in `package`.
    // Cost: O(1) expected.
    fn regex_declaration_cell(&self, package: &str, name: &str) -> Option<RoutineCell> {
        let key = Symbol::intern(crate::qualified::qualified_text(package, name).as_str());
        let scoped = crate::runtime::regex::regex_held_rules::scoped_rule_key(
            Symbol::intern(package),
            name,
        );
        let routines = self.routines();
        let def = scoped
            .and_then(|scoped| routines.token_defs.get(&scoped))
            .or_else(|| routines.token_defs.get(&key))?
            .first()?;
        Some(def.routine_cell().clone())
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
        let map = attributes.as_map();
        if class_name == "Regex" {
            let owner = map.get("__mutsu_lookup_class")?.to_string_value();
            let name = map.get("__mutsu_lookup_method")?.to_string_value();
            return self.regex_declaration_cell(&owner, &name);
        }
        if !matches!(class_name.as_str(), "Method" | "Submethod") {
            return None;
        }
        let owner = map.get("__mutsu_lookup_class")?.to_string_value();
        let name = map.get("__mutsu_lookup_method")?.to_string_value();
        // A `proto`'s dispatcher object composes onto the proto's own cell,
        // the one its lookups read back (`method_object_with_routine_mixins`).
        let idx = crate::runtime::dispatcher_wrap::method_object_wrap_slot(&map).unwrap_or(0);
        if idx == DISPATCHER_WRAP_IDX {
            return self.dispatcher_cell(&owner, &name);
        }
        // A `.clone` of a method object is a routine of its own.
        if let Some(own) = crate::runtime::dispatcher_wrap::method_object_cell(&map)
            && own.method_owner().is_some()
        {
            return Some(own);
        }
        let registry = self.registry();
        match registry.user_method_overloads(&owner, &name) {
            Some(defs) => defs.get(idx).map(|def| def.routine_cell.clone()),
            // An accessor, or a method of a built-in class.
            None => registry.method_entry_wrap_cell(&owner, &name, idx),
        }
    }

    /// The composition cell of the dispatcher of the multi method `name` of
    /// `owner`: its proto's, or for a generated one that of its method entry,
    /// once something was recorded on it.
    // Cost: O(1) expected.
    pub(crate) fn dispatcher_cell(&self, owner: &str, name: &str) -> Option<RoutineCell> {
        let registry = self.registry();
        match registry.method_entry_proto(owner, name) {
            Some(proto) => Some(proto.routine_cell().clone()),
            None => registry.method_entry_wrap_cell(owner, name, DISPATCHER_WRAP_IDX),
        }
    }

    /// [`Self::method_object_cell`] for a `does` on `value`: a method object
    /// with no declaration (a generated dispatcher, an accessor, a method of a
    /// built-in class) gets the cell of its method entry.
    // Cost: as `method_object_cell`.
    pub(crate) fn method_object_cell_for_mixin(&self, value: &Value) -> Option<RoutineCell> {
        if let Some(cell) = self.method_object_cell(value) {
            return Some(cell);
        }
        let inner = crate::value::peel_mixins(value).0;
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = inner.view()
        else {
            return None;
        };
        if !crate::sym_in!(class_name, "Method" | "Submethod") {
            return None;
        }
        let map = attributes.as_map();
        let owner = map.get("__mutsu_lookup_class")?.to_string_value();
        let name = map.get("__mutsu_lookup_method")?.to_string_value();
        let slot = crate::runtime::dispatcher_wrap::method_object_wrap_slot(&map)?;
        Some(
            self.registry_mut()
                .method_entry_wrap_cell_mut(&owner, &name, slot),
        )
    }
}
