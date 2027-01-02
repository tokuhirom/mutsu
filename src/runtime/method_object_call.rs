//! Invoking a `Method`/`Submethod` object (`.^lookup`, `.^find_method`,
//! `.^methods` results): `$obj.$m(...)`, `$m($obj, ...)`.
//!
//! The object answers `CALL-ME`, which used to be reached only at the tail of
//! the interpreter's instance cascade (`dispatch_instance_and_fallback`), and
//! its owner-bound call (`$obj.Owner::name`) then went through the whole
//! `call_method_with_values` cascade a second time before its qualified arm.
//! AttrX::Mooish's `invoke-opt` does `$invocant.$method(|$params)` on every
//! lazy build, and a plain `$o.$m()` cost ~107k instructions against ~18k for
//! `$o.name()`. The value-call entry (`vm_call_on_value_at`) now calls
//! [`Interpreter::call_method_object_instance`] directly, and the owner-bound
//! call goes straight to the qualified arm (`dispatch_qualified_call`).
//!
//! Both shortcuts are taken only for a method a *user* class declares: a
//! Method object is an `Instance` of the core `Method`/`Submethod` class,
//! whose cascade arms in front of `CALL-ME` are keyed on other method names
//! or other receiver classes, and nothing in front of the qualified arm
//! answers `UserClass::name`. A core type's method object (`Mu.^find_method
//! ('perl')`, which is `self.raku`) keeps the cascade, whose by-name arms
//! implement it. The entry is also skipped while any wrap chain or user
//! `^find_method` exists (those are consulted before dispatch), or when
//! `CALL-ME` has a user definition on the object's class.

use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// `CALL-ME` on a Method/Submethod `Instance`: a non-dispatcher candidate
    /// carries its callable `Sub`/`Routine` directly under
    /// `__mutsu_method_callable` (`make_method_object_with_owner`/
    /// `make_native_method_object`); a multi dispatcher has none and instead
    /// re-dispatches on the first argument as invocant, mirroring the old
    /// Sub-shaped dispatcher's `sub_multi_method_dispatcher_name` re-dispatch
    /// (verified against `raku`: calling a multi's `.^lookup` result
    /// re-resolves by argument type). `None` when `target` is not a method
    /// object or none of its shapes applies.
    // Cost: O(m) to bind the owner (m = invocant MRO length), plus the call.
    pub(crate) fn call_method_object_instance(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // A container as the invocant reaches a raw or rw invocant parameter
        // through the arrival channel, as `$n.method` hands it over.
        let arrival = args
            .first()
            .filter(|invocant| invocant.is_container_ref())
            .and_then(|cell| {
                Some(crate::vm::vm_raw_invocant_arrival::PendingRawInvocant {
                    method: method_object_raw_invocant_name(target)
                        .or_else(|| self.types.found_method_raw_invocant_name(target))?,
                    cell: cell.clone(),
                    raw_parameter: true,
                    implicit_self: false,
                })
            });
        let Some(arrival) = arrival else {
            return self.call_method_object_on_value(target, args);
        };
        let previous = self
            .dispatch
            .raw_invocant_arrival
            .replace(Box::new(arrival));
        let result = self.call_method_object_on_value(target, args);
        self.dispatch.raw_invocant_arrival = previous;
        result
    }

    /// [`Self::call_method_object_instance`] with any container of the
    /// invocant already in the arrival channel.
    // Cost: as `call_method_object_instance`.
    fn call_method_object_on_value(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // The dispatch below counts the arguments behind the invocant.
        let Some(behind) = self
            .dispatch
            .call_arg_sources
            .as_deref()
            .filter(|sources| !sources.natives().is_empty())
            .map(crate::opcode::ArgSourceNames::without_invocant)
        else {
            return self.call_method_object_on_args(target, args);
        };
        let whole = self
            .dispatch
            .call_arg_sources
            .replace(std::sync::Arc::new(behind));
        let result = self.call_method_object_on_args(target, args);
        self.dispatch.call_arg_sources = whole;
        result
    }

    /// [`Self::call_method_object_on_value`] with the argument sources of the
    /// call counted from behind the invocant.
    // Cost: as `call_method_object_instance`.
    fn call_method_object_on_args(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
            if let ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } = target.view()
                && self.types.is_method_object_class(class_name.as_str())
            {
                let am = attributes.as_map();
                if let Some(result) = self.call_method_object_own_chain(&am, args) {
                    return Some(result);
                }
                if let Some(result) = self.autothread_method_object_call(target, &am, args) {
                    return Some(result);
                }
                // The invocant is the value its variable holds: a variable
                // spread through a capture (`sub k(|c) { $m(|c) }`) arrives
                // as its container, which the owner-type test below would
                // not recognise as an instance.
                let decont_args: Vec<Value> = args
                    .iter()
                    .enumerate()
                    .map(|(i, a)| if i == 0 { a.clone().into_deref() } else { a.clone() })
                    .collect();
                // A Method object obtained from a method table carries the
                // declaring class and method name alongside its callable
                // payload. Re-enter ordinary method dispatch for that
                // shape so the body's compiled method frame (including
                // its final expression and attribute-cell handling) is
                // used. Calling the payload directly falls back to the
                // AST carrier and loses the value of a final attribute
                // assignment (`.^private_method_table<foo>($obj)`).
                let is_multi_candidate = matches!(
                    am.get(crate::sym!("multi")).map(Value::view),
                    Some(ValueView::Bool(true))
                );
                let is_method_table_entry = matches!(
                    am.get(crate::sym!("__mutsu_method_table_entry")).map(Value::view),
                    Some(ValueView::Bool(true))
                );
                // The receiver resolves the name to the object's own
                // declaration: the call is the plain call, so it replays that
                // call's plan (ADR-12875 D5). The plan's method being the
                // object's declaration already answers the owner-type test
                // below, so it is asked first. The plan binds a value as the
                // invocant: a container waiting for a raw one goes on.
                if !is_multi_candidate
                    && self.dispatch.raw_invocant_arrival.is_none()
                    && !matches!(
                        am.get(crate::sym!("__mutsu_private_method")).map(Value::view),
                        Some(ValueView::Bool(true))
                    )
                    && let Some(ValueView::Str(method_name)) =
                        am.get(crate::sym!("__mutsu_lookup_method")).map(Value::view)
                    && let Some(ValueView::Str(owner)) =
                        am.get(crate::sym!("__mutsu_lookup_class")).map(Value::view)
                    && let Some(cell) = super::dispatcher_wrap::method_object_cell(&am)
                    && let Some((invocant, rest)) = decont_args.split_first()
                    && let Some(result) = self.try_method_object_call_plan(
                        Symbol::intern(&owner),
                        Symbol::intern(&method_name),
                        Some(&cell),
                        invocant,
                        rest,
                    )
                {
                    return Some(result);
                }
                // A multi dispatcher's object (`$obj.^lookup('m')`, and the
                // `.assuming(self)` a role hands out for one) owned by the
                // receiver's own class: `Class::m` on an instance of `Class`, or
                // on `Class` itself, resolves the candidates the plain call
                // resolves, so the call replays the plain call's plan too.
                if !is_multi_candidate
                    && matches!(
                        am.get(crate::sym!("is_dispatcher")).map(Value::view),
                        Some(ValueView::Bool(true))
                    )
                    && super::dispatcher_wrap::method_object_cell(&am).is_none()
                    && !matches!(
                        am.get(crate::sym!("__mutsu_private_method")).map(Value::view),
                        Some(ValueView::Bool(true))
                    )
                    && let Some(ValueView::Str(method_name)) =
                        am.get(crate::sym!("__mutsu_lookup_method")).map(Value::view)
                    && let Some(ValueView::Str(owner)) =
                        am.get(crate::sym!("__mutsu_lookup_class")).map(Value::view)
                    && let Some((invocant, rest)) = decont_args.split_first()
                    && matches!(invocant.view(),
                        ValueView::Instance { class_name, .. } | ValueView::Package(class_name)
                        if class_name.as_str() == owner.as_str())
                    && let Some(result) = self.try_method_object_call_plan(
                        Symbol::intern(&owner),
                        Symbol::intern(&method_name),
                        None,
                        invocant,
                        rest,
                    )
                {
                    return Some(result);
                }
                if (is_method_table_entry
                    || (matches!(class_name.as_str(), "Method" | "Submethod")
                        && matches!(
                            am.get(crate::sym!("__mutsu_lookup_class")).map(Value::view),
                            Some(ValueView::Str(owner))
                                if decont_args.first().is_some_and(|inv| (matches!(inv.view(), ValueView::Instance { .. })
                                    // A type object of a user class binds the
                                    // same way; a core owner's type object
                                    // (`Map.^lookup('new')(MyMap)`) re-enters
                                    // the subclass's own `new` by name.
                                    || (matches!(inv.view(), ValueView::Package(_))
                                        && (self.types.has_class(owner.as_str()) || self.types.is_role(owner.as_str()))))
                                    && self.type_matches_value(owner.as_str(), inv))
                        )))
                    && !is_multi_candidate
                    && let Some(ValueView::Str(method_name)) =
                        am.get(crate::sym!("__mutsu_lookup_method")).map(Value::view)
                    && !decont_args.is_empty()
                {
                    let mut args = decont_args;
                    let invocant = args.remove(0);
                    let is_private = matches!(
                        am.get(crate::sym!("__mutsu_private_method")).map(Value::view),
                        Some(ValueView::Bool(true))
                    );
                    let method_name = if is_private {
                        format!("!{}", method_name.as_str())
                    } else {
                        method_name.to_string()
                    };
                    if is_private
                        && let Some(ValueView::Str(owner)) =
                            am.get(crate::sym!("__mutsu_lookup_class")).map(Value::view)
                    {
                        // Calling a private method through its reflection
                        // table is explicitly authorized by the table
                        // itself, even when the caller is outside the
                        // declaring class. Give the normal private
                        // resolver that lexical owner context so it uses
                        // the compiled method path without weakening
                        // ordinary source-level privacy checks.
                        self.types.push_method_class_authorizing_private(&owner.to_string());
                        let result = self.call_method_with_values(invocant, &method_name, args);
                        self.types.pop_method_class();
                        return Some(result);
                    }
                    // The entry is its owner's candidate, not whatever
                    // the invocant's class overrides it with (#10344).
                    if !is_private
                        && let Some(ValueView::Str(owner)) =
                            am.get(crate::sym!("__mutsu_lookup_class")).map(Value::view)
                        && let Some(qualified) = self.types.owner_bound_method_name(
                            Symbol::intern(&owner),
                            Symbol::intern(&method_name),
                            &invocant,
                        )
                    {
                        // Straight to the cascade's qualified-call arm when the
                        // owner is a user class: nothing in front of that arm
                        // answers `UserClass::name` on its instance. A core
                        // owner (`Mu::perl`, `Any::gist`) keeps the cascade,
                        // whose by-name arms implement those methods.
                        if self.types.has_class(owner.as_str())
                            && !Self::is_builtin_type(owner.as_str())
                            && let Some(result) =
                                self.dispatch_qualified_call(&invocant, qualified.as_str(), &args)
                        {
                            return Some(result);
                        }
                        return Some(self.call_method_with_values(
                            invocant,
                            qualified.as_str(),
                            args,
                        ));
                    }
                    return Some(self.call_method_with_values(invocant, &method_name, args));
                }
                if let Some(result) = self.try_call_bound_method_object(target, args) {
                    return Some(result);
                }
                if let Some(callable) = am.get(crate::sym!("__mutsu_method_callable")).cloned() {
                    return Some(self.call_sub_value(callable, args.to_vec()));
                }
                if matches!(
                    am.get(crate::sym!("is_dispatcher")).map(Value::view),
                    Some(ValueView::Bool(true))
                ) && let Some(ValueView::Str(meth)) =
                    am.get(crate::sym!("__mutsu_lookup_method")).map(Value::view)
                    && !args.is_empty()
                {
                    let mut args = args.to_vec();
                    let invocant = args.remove(0);
                    // Bound to the owner's candidates, like the entry
                    // above: a by-name re-dispatch would ask the
                    // receiver's method lookup again, which a user
                    // `^find_method` answers with this same dispatcher.
                    if let Some(ValueView::Str(owner)) =
                        am.get(crate::sym!("__mutsu_lookup_class")).map(Value::view)
                        && let Some(qualified) = self.types.owner_bound_method_name(
                            Symbol::intern(&owner),
                            Symbol::intern(meth.as_str()),
                            &invocant,
                        )
                    {
                        return Some(self.call_method_with_values(
                            invocant,
                            qualified.as_str(),
                            args,
                        ));
                    }
                    return Some(self.call_method_with_values(invocant, &meth.to_string(), args));
                }
            }

        None
    }

    /// `$obj.$m(...)` / `$m($obj, ...)` from the value-call entry: the
    /// method-object call without the instance cascade in front of it, under
    /// the conditions in the module docs. Match cursor methods can also call
    /// their late rows directly when the method object belongs to Match.
    // Cost: O(1) guard, then `call_method_object_instance`.
    pub(crate) fn try_call_method_object_value(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if let Some(result) = self.try_method_object_lane(target, args) {
            return Some(result);
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        if !crate::sym_in!(class_name, "Method" | "Submethod")
            || self.types.has_any_wrap_chains()
            || self.types.find_method_on(class_name)
            || self.has_user_method(class_name.as_str(), "CALL-ME")
        {
            return None;
        }
        let attributes = attributes.as_map();
        if matches!(attributes.get(crate::sym!("package")).map(Value::view), Some(ValueView::Package(owner)) if owner == crate::sym!("Match"))
            && let Some((_, method, _)) = super::code_do_attr::method_instance_slot(&attributes)
            && let Some((invocant, rest)) = args.split_first()
        {
            drop(attributes);
            return crate::builtins::method_table::regex_match::late_answer(
                self,
                &invocant.deref_container(),
                Symbol::intern(&method),
                rest,
            );
        }
        // Other core method objects keep the by-name arms that implement
        // their specialized invocation conventions.
        let user_owner = matches!(
            attributes.get(crate::sym!("__mutsu_lookup_class")).map(Value::view),
            Some(ValueView::Str(owner))
                if self.types.has_class(owner.as_str()) && !Self::is_builtin_type(owner.as_str())
        );
        drop(attributes);
        if !user_owner {
            return None;
        }
        self.call_method_object_instance(target, args)
    }

    /// A qualified method call (`$obj.Owner::name(...)`, `self.Mu::Str`) as
    /// the interpreter cascade answers it: the universal-base coercions, then
    /// the qualifier's own dispatch frame around `dispatch_qualified_method`.
    /// `None` when neither takes the call.
    // Cost: O(m) qualifier check (m = invocant MRO length), plus the call.
    pub(crate) fn dispatch_qualified_call(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // Qualified coercion to a universal base (self.Mu::Str, self.Any::gist):
        // route to the built-in default, bypassing the receiver's own override.
        // Must precede the instance/non-instance qualified dispatchers, which would
        // otherwise recurse (type object) or reject it as "not inherited" (instance).
        if let Some(result) = self.dispatch_universal_base_coercion(target, method, args) {
            return Some(result);
        }
        // A qualified call defers along the QUALIFIER's own chain, never the
        // receiver's (#11592): `self.Q::m` with a `callsame` reaches Q's parent,
        // and a role's method (`self.R::m`) has nothing to defer to.
        if method.starts_with('!') {
            return None;
        }
        let (qualifier, actual) = super::methods_qualified::split_method_qualifier_last(method)?;
        let qualifier = self.lexical_env_remap_name(qualifier);
        let qualifier_is_role = self.types.is_role(&qualifier);
        let pushed = if qualifier_is_role {
            self.dispatch.push_qualified_method_dispatch_frame(&qualifier, args, target.clone())
        } else {
            match self.push_method_dispatch_frame(&qualifier, actual, args, target.clone(), None) {
                Ok(pushed) => pushed,
                Err(e) => return Some(Err(e)),
            }
        };
        let result = self.dispatch_qualified_method(target, method, args);
        if pushed {
            self.dispatch.pop_method_dispatch();
        }
        // `push_method_dispatch_frame` always pushes the samewith context
        // (the frame itself is only built when a deferral builtin is named
        // anywhere, `pushed`), so it is taken back whether or not a frame
        // went on. A role's qualified frame pushes none. Left behind, a
        // later `samewith` re-dispatched the qualified method (`Eq.new`
        // after `self.Mu::new`) instead of its own routine.
        if !qualifier_is_role {
            self.dispatch.pop_method_samewith_context();
        }
        result
    }
}

/// The name of the method object `target`'s method when its invocant parameter
/// binds the caller's container.
// Cost: O(p), p = the method's parameters.
fn method_object_raw_invocant_name(target: &Value) -> Option<String> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    let attributes = attributes.as_map();
    let ValueView::Sub(data) = attributes
        .get(crate::sym!("__mutsu_method_callable"))?
        .view()
    else {
        return None;
    };
    data.param_defs
        .iter()
        .any(|pd| pd.is_invocant && crate::runtime::raw_invocant::param_is_raw_invocant(pd))
        .then(|| {
            attributes
                .get(crate::sym!("__mutsu_lookup_method"))
                .and_then(|name| name.as_str().map(str::to_string))
        })
        .flatten()
}
