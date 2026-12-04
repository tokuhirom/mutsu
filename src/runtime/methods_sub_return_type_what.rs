//! `.WHAT` of a `Sub` declared with a return type (#20251).
//!
//! Rakudo mixes `Callable[T]` into a `Sub` declared `--> T`, so the routine's
//! type object is the composition `Sub+{Callable[T]}`: `&g.WHAT.^name` is
//! `Sub+{Callable[Int]}`, and `&g.WHAT ~~ Callable[Int]` holds. Two subs with
//! the same return type share that type object, and so does
//! `Sub but Callable[T]`, because a composition's `.WHAT` is cached by its
//! (base type, roles, type arguments) key (ADR-0060). The type object is built
//! through that same composition, not as a second spelling of it.

use super::*;

impl Interpreter {
    /// The `Sub+{Callable[T]}` type object for `target`, a `Sub` whose
    /// declared return type is `T`, or `None` when it declares none.
    ///
    /// `T` is what `.returns` answers: the type object of the spelling, and the
    /// type of the value for a constant return (`--> 42` is `Callable[Int]`).
    // Cost: O(r) to resolve the return type's spelling, r = its length, plus
    // one role composition onto the `Sub` type object and the composition
    // cache probe of its `.WHAT`.
    pub(super) fn sub_return_type_what(
        &mut self,
        target: &Value,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Sub(data) = target.view() else {
            return None;
        };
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
                Value::package(crate::symbol::Symbol::intern("Sub")),
                role,
            )?;
            self.dispatch_what(&composed, args)
        }))
    }
}
