//! A `Method` object invokes exactly its own candidate (#10344).
//!
//! A native or attribute-accessor Method object
//! (`make_native_method_object_ex_loc`, and the `.^lookup`/`.^find_method`/
//! `.^can`/`.^methods` accessor objects) carries a `Routine { package, name }`
//! callable rather than a compiled `Sub`. Resolving that callable by *name*
//! on the invocant is a virtual dispatch: an override in the invocant's class
//! wins over the object's own candidate, so `D.^lookup('x')($e)` ran `E`'s
//! `x`. Rakudo binds the object to its declaring candidate, which is exactly
//! what a qualified call `$e.D::x` does -- including running a `.wrap`
//! installed on that candidate. So the object is invoked (and assigned
//! through) under its owner-qualified name.

use super::*;
use crate::symbol::Symbol;

impl Interpreter {


    /// Invoke a native/accessor `Method` object on `args[0]` bound to its
    /// declaring candidate (see the module docs), or `None` when
    /// [`crate::runtime::type_state::TypeState::bound_method_object_name`] does not apply.
    ///
    // Cost: O(m) to bind (see `bound_method_object_name`), plus the call.
    pub(crate) fn try_call_bound_method_object(
        &mut self,
        method_obj: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let invocant = args.first()?;
        let Some(qualified) = self.types.bound_method_object_name(method_obj, invocant) else {
            return self.call_core_owner_row(method_obj, args);
        };
        Some(self.call_method_with_values(invocant.clone(), qualified.as_str(), args[1..].to_vec()))
    }

    /// A native `Method` object whose owner is a core type (`Grammar`'s
    /// `subparse`), invoked on a user class's type object or instance: run the
    /// owner's own method-table row. A by-name call would find the most
    /// derived candidate, so the subclass override ran instead (#19298).
    /// `None` when the owner has no row for the call.
    // Cost: O(o) to find the row, o = owners, plus the handler's own cost.
    fn call_core_owner_row(
        &mut self,
        method_obj: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = method_obj.view()
        else {
            return None;
        };
        if !crate::sym_in!(class_name, "Method" | "Submethod") {
            return None;
        }
        let ValueView::Routine {
            package,
            name,
            is_regex: false,
            ..
        } = attributes
            .as_map()
            .get("__mutsu_method_callable")
            .map(Value::view)?
        else {
            return None;
        };
        // A constructor's row re-enters `new` by name on the invocant
        // (`Map.^lookup('new')(MyMap)` from `MyMap.new` would recurse), so it
        // keeps the by-name call.
        if self.types.has_class(package.as_str()) || name.as_str() == "new" {
            return None;
        }
        let user_receiver = match args.first()?.view() {
            ValueView::Instance { class_name, .. } => self.types.has_class(class_name.as_str()),
            ValueView::Package(name) => self.types.has_class(name.as_str()),
            _ => false,
        };
        if !user_receiver {
            return None;
        }
        crate::builtins::method_table::invoke_owner_raw(
            self,
            &[package.as_str()],
            name.as_str(),
            args,
        )
    }
}

impl crate::runtime::type_state::TypeState {
    /// The owner-qualified method name (`D::x`) a native/accessor `Method`
    /// object binds to when invoked on `invocant`, or `None` when the object
    /// is not such a method, its owner is not a user class, or `invocant` is
    /// not an instance inheriting from that owner -- the callers then keep
    /// their by-name dispatch, which is the only meaning a type object or a
    /// builtin-type invocant has.
    ///
    // Cost: O(m), m = length of the invocant class's MRO (one linear scan);
    // the qualified name is memoized per (owner, name) pair.
    pub(crate) fn bound_method_object_name(
        &self,
        method_obj: &Value,
        invocant: &Value,
    ) -> Option<Symbol> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = method_obj.view()
        else {
            return None;
        };
        if !crate::sym_in!(class_name, "Method" | "Submethod") {
            return None;
        }
        let ValueView::Routine {
            package,
            name,
            is_regex: false,
            ..
        } = attributes
            .as_map()
            .get("__mutsu_method_callable")
            .map(Value::view)?
        else {
            return None;
        };
        self.owner_bound_method_name(package, name, invocant)
    }

    /// `owner::name` when `owner` is a user class `invocant` (an instance, or
    /// the type object itself) inherits from, else `None`.
    ///
    /// A type-object invocant is bound too: re-dispatching it by bare name
    /// would ask the receiver's method lookup again, which a user
    /// `^find_method` answers with this very Method object (#10819).
    ///
    // Cost: O(m), m = length of the invocant class's MRO.
    pub(crate) fn owner_bound_method_name(
        &self,
        owner: Symbol,
        name: Symbol,
        invocant: &Value,
    ) -> Option<Symbol> {
        // A core type owner (`Map.^lookup('raku')($subclass-instance)`) has no
        // registry class; it binds the same way for an instance of a subclass.
        // A type object stays by-name (`Map::new` on one re-enters `new`).
        let core_owner = !self.has_class(owner.as_str());
        // Only an instance of a user class: a core instance (a `Match` given to
        // `Cool.^lookup('words')`) keeps the by-name dispatch.
        if core_owner
            && !(matches!(invocant.view(), ValueView::Instance { class_name, .. }
                if self.has_class(class_name.as_str()))
                && self.is_builtin_type_method(owner.as_str(), name.as_str()))
        {
            return None;
        }
        let inst_class = match invocant.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(name) => name,
            _ => return None,
        };
        if !self.class_mro(inst_class.as_str()).contains(&owner) {
            return None;
        }
        Some(crate::qualified::qualified(owner, name))
    }
}
