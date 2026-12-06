//! `.WHAT` of a code object declared with a return type (#20251, #20260).
//!
//! Rakudo mixes `Callable[T]` into a `Sub`, `Method`, `Submethod` or `Block`
//! declared `--> T`, so its type object is the composition
//! `Sub+{Callable[T]}` (`Method+{Callable[T]}`, ...): `&g.WHAT.^name` is
//! `Sub+{Callable[Int]}`, and `&g.WHAT ~~ Callable[Int]` holds. Two subs with
//! the same return type share that type object, and so does
//! `Sub but Callable[T]`, because a composition's `.WHAT` is cached by its
//! (base type, roles, type arguments) key (ADR-0060). The type object is built
//! through that same composition, not as a second spelling of it.

use super::*;

impl Interpreter {
    /// Whether a code object of type `base` composes `Callable[T]` for a
    /// declared return type: a `Sub`, `Method`, `Submethod` or `Block`, not a
    /// `WhateverCode` or a `Regex`.
    // Cost: O(1).
    pub(super) fn return_type_composes_callable(base: &str) -> bool {
        matches!(base, "Sub" | "Method" | "Submethod" | "Block")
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
                Value::parametric_role(crate::symbol::Symbol::intern("Callable"), vec![ty]);
            let composed = self.eval_does_values(
                Value::package(crate::symbol::Symbol::intern(base)),
                role,
            )?;
            self.dispatch_what(&composed, args)
        }))
    }

    /// [`Self::code_return_type_what`] for a `Method`/`Submethod` object
    /// (`.^find_method`, `.^methods`): the composition follows the method body
    /// it carries (`__mutsu_method_callable`), so `C.^find_method("m").WHAT`
    /// is `Method+{Callable[Int]}` for `method m(--> Int)`.
    // Cost: O(1) attribute lookup plus `code_return_type_what`.
    pub(super) fn method_object_return_type_what(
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
        let callable = attributes.as_map().get("__mutsu_method_callable").cloned()?;
        if !matches!(callable.view(), ValueView::Sub(_)) {
            return None;
        }
        self.code_return_type_what(&callable, class_name.as_str(), args)
    }
}
