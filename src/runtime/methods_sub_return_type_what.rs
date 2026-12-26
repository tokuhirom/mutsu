//! `.WHAT` of a code object declared with a return type (#20251, #20260) or a
//! core trait (#24406).
//!
//! Rakudo mixes `Callable[T]` into a `Sub`, `Method`, `Submethod` or `Block`
//! declared `--> T`, so its type object is the composition
//! `Sub+{Callable[T]}` (`Method+{Callable[T]}`, ...): `&g.WHAT.^name` is
//! `Sub+{Callable[Int]}`, and `&g.WHAT ~~ Callable[Int]` holds. Two subs with
//! the same return type share that type object, and so does
//! `Sub but Callable[T]`, because a composition's `.WHAT` is cached by its
//! (base type, roles, type arguments) key (ADR-0060). The type object is built
//! through that same composition, not as a second spelling of it.
//!
//! The core traits `is pure`, `is nodal`, `is DEPRECATED` and
//! `is hidden-from-backtrace` mix in a role of their own after that one, so
//! `&sin.^name` is `Sub+{is-pure}`. mutsu has no such roles: only their names
//! are in the composition.

use super::*;
use crate::meta_ns::MetaNs;

impl Interpreter {
    /// `.^name` of a value that has roles mixed in, for an error message;
    /// `None` for any other value.
    // Cost: that of `.^name`.
    pub(super) fn composed_type_name(&mut self, target: &Value) -> Option<String> {
        let target = match target.view() {
            ValueView::Mixin(..) | ValueView::Routine { .. } => target.clone(),
            ValueView::Sub(data) => data
                .routine_cell
                .composed_view(target.clone())
                .unwrap_or_else(|| target.clone()),
            ValueView::Instance { class_name, .. }
                if crate::sym_in!(class_name, "Method" | "Submethod") =>
            {
                target.clone()
            }
            _ => return None,
        };
        let name = self.dispatch_caret_name(&target).ok()?.to_string_value();
        name.contains("+{").then_some(name)
    }

    /// `err` from calling `method` on `base`, the value that `target` mixes
    /// roles into: a miss names the type with its roles, `Int+{R}`.
    // Cost: O(1) unless the method was not found; then that of `.^name`.
    pub(super) fn name_roles_in_not_found(
        &mut self,
        mut err: RuntimeError,
        method: &str,
        target: &Value,
        base: &Value,
    ) -> RuntimeError {
        let base_name = crate::runtime::utils::got_type_name(base);
        let missed = err.exception.as_deref().is_some_and(|ex| match ex.view() {
            ValueView::Instance { class_name, attributes, .. }
                if class_name == crate::sym!("X::Method::NotFound") =>
            {
                let attributes = attributes.as_map();
                let is = |key: &str, text: &str| {
                    attributes.get(key).is_some_and(|v| v.to_string_value() == text)
                };
                is("method", method) && is("typename", &base_name)
            }
            _ => false,
        });
        if !missed
            || self.dispatch.optional_call_target.is_some()
        {
            return err;
        }
        // An allomorph is a `Str`, which rakudo names by its text.
        let (shown, text) = match target.view() {
            ValueView::Mixin(inner, mixins)
                if crate::value::types::allomorph_type_name(inner, mixins).is_some() =>
            {
                let name = crate::value::types::what_type_name(target);
                (name, Some(target.to_string_value()))
            }
            _ => match self.composed_type_name(target) {
                Some(name) => (name, base.as_str().map(str::to_string)),
                None => return err,
            },
        };
        let named = super::methods_signature_errors::make_method_not_found_error_for(
            method,
            &shown,
            false,
            text.as_deref(),
        );
        err.message = named.message;
        err.exception = named.exception;
        err
    }

    /// The type object of `target`, a code object of type `base`, with what its
    /// declaration mixes in: `Callable[T]` for a return type, then the roles of
    /// its core traits. `None` when it mixes in nothing.
    // Cost: O(1) lookups for a plain routine, O(log p) for a core one, p = the
    // pure ones; else that of the compositions.
    pub(super) fn code_composed_what(
        &mut self,
        target: &Value,
        base: &str,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let traits = self.core_trait_roles(target);
        let returns = self.code_return_type_what(target, base, args.clone());
        if traits.is_empty() {
            return returns;
        }
        let composed = match returns {
            Some(Ok(what)) => what,
            Some(Err(err)) => return Some(Err(err)),
            None => Value::package(crate::symbol::Symbol::intern(base)),
        };
        let (inner, mut roles) = match composed.view() {
            ValueView::Mixin(inner, roles) => (inner.as_ref().clone(), (**roles).clone()),
            _ => (composed.clone(), ValueMap::default().into()),
        };
        // After every stamp of a real composition, in this order.
        let first = i64::MAX - 16;
        for (at, role) in (first..).zip(traits) {
            roles.insert(MetaNs::Role.owned_key_for_str(role), Value::TRUE);
            roles.insert(MetaNs::RoleSeq.owned_key_for_str(role), Value::int(at));
        }
        let mixed = Value::mixin_with_state(inner, roles);
        Some(self.dispatch_what(&mixed, args))
    }

    /// The `Base+{Callable[T]}` type object for `target`, a code object of
    /// type `base` (`Sub`, `Method`, `Submethod` or `Block`) whose declared
    /// return type is `T`, or `None` when it declares none.
    ///
    /// `T` is what `.returns` answers: the type object of the spelling, and the
    /// type of the value for a constant return (`--> 42` is `Callable[Int]`).
    // Cost: O(r) to resolve the return type's spelling, r = its length, plus
    // one role composition onto the `base` type object and the composition
    // cache probe of its `.WHAT`.
    pub(super) fn code_return_type_what(
        &mut self,
        target: &Value,
        base: &str,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Sub(data) = target.view() else {
            return None;
        };
        // A composed Block already carries FakeSignature[arity,count,T].
        // Its result type is still available through .of, but composing
        // Callable[T] onto the inner code would replace that Block base.
        if data.env.contains_key("__mutsu_compose_left") {
            return None;
        }
        if !matches!(
            data.env.get("__mutsu_return_type").map(Value::view),
            Some(ValueView::Str(_))
        ) {
            return None;
        }
        let returns = crate::builtins::method_table::code::answer(
            self,
            target,
            "returns",
            &[],
        )?;
        Some(returns.and_then(|ty| {
            let role =
                Value::parametric_role(crate::sym!("Callable"), vec![ty]);
            let composed = self.eval_does_values(
                Value::package(crate::symbol::Symbol::intern(base)),
                role,
            )?;
            self.dispatch_what(&composed, args)
        }))
    }

    /// [`Self::code_composed_what`] for a `Method`/`Submethod` object
    /// (`.^find_method`, `.^methods`): the composition follows the method body
    /// it carries (`__mutsu_method_callable`), so `C.^find_method("m").WHAT`
    /// is `Method+{Callable[Int]}` for `method m(--> Int)`.
    // Cost: O(1) attribute lookup plus `code_composed_what`.
    pub(super) fn method_object_composed_what(
        &mut self,
        target: &Value,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        if !crate::sym_in!(class_name, "Method" | "Submethod") {
            return None;
        }
        let callable = attributes.as_map().get(crate::sym!("__mutsu_method_callable")).cloned();
        let code = match callable {
            Some(callable) if matches!(callable.view(), ValueView::Sub(_)) => callable,
            // A built-in method.
            _ => target.clone(),
        };
        self.code_composed_what(&code, class_name.as_str(), args)
    }
}

/// Whether a code object of type `base` composes `Callable[T]` for a
/// declared return type: a `Sub`, `Operator`, `Method`, `Submethod` or `Block`, not a
/// `WhateverCode` or a `Regex`.
// Cost: O(1).
pub(super) fn return_type_composes_callable(base: &str) -> bool {
    matches!(base, "Sub" | "Operator" | "Method" | "Submethod" | "Block")
}
