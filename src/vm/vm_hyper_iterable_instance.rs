//! Hyper operands that are user `Iterable` instances (#21443).
//!
//! Rakudo's `HYPER` candidates distribute over a `Positional` operand
//! whatever the other side is, and over two `Iterable` operands element-wise;
//! anything else is one item. So a class that does `Positional` and
//! `Iterable` (Dan's `Series`) hypers as its elements against a scalar
//! (`s >>+>> 2`), while a class that only does `Iterable` does so only against
//! another list (`s >>+<< s`) and is one operand against a scalar
//! (`C.new >>+>> 1` is `C.new + 1`).

use super::*;

impl Interpreter {
    /// `operand` as the `List` of its elements when it is a user `Iterable`
    /// instance that the hyper candidates above distribute over, given
    /// whether the other operand is itself list-like (`other_listy`);
    /// otherwise `operand` unchanged.
    // Cost: O(1) for anything but an `Iterable` instance; otherwise one
    // `Positional` type check plus the instance's `iterator` drive, O(e),
    // e = its elements.
    pub(super) fn hyper_iterable_instance_operand(
        &mut self,
        operand: Value,
        other_listy: bool,
    ) -> Result<Value, RuntimeError> {
        if !matches!(operand.view(), ValueView::Instance { .. }) {
            return Ok(operand);
        }
        if !other_listy && !self.type_matches_value("Positional", &operand) {
            return Ok(operand);
        }
        Ok(match self.try_iterable_instance_items(&operand)? {
            Some(items) => Value::array(items),
            None => operand,
        })
    }

    /// Whether a hyper operand counts as a list for the other side's
    /// `Iterable`-against-`Iterable` candidate: a list value, or an instance
    /// that does `Iterable`.
    // Cost: O(1), plus one `Iterable` type check for an instance.
    pub(super) fn hyper_operand_is_iterable(&mut self, operand: &Value) -> bool {
        Self::is_listy(operand)
            || (matches!(operand.view(), ValueView::Instance { .. })
                && self.type_matches_value("Iterable", operand))
    }
}

impl Interpreter {
    /// The `sum` routine over arguments that include an instance. `sum(\SELF)`
    /// is `SELF.sum`, and `Any.sum` folds over the invocant's `iterator`, so a
    /// lone `Iterable` instance is the list it iterates (`sum Series.new(...)`,
    /// #21443). Every instance among several arguments (`sum C.new, 1`) is
    /// one addend read through its `Numeric`, as is a lone non-`Iterable`,
    /// non-`Positional` instance. A lone instance of a built-in list-like base
    /// (an `is Array` subclass, a `Buf`/`Blob`) sums the elements it stores
    /// (#21479); `None` for any other, left to the general routine path.
    // Cost: O(n) additions, n = elements summed, plus the instances' `iterator`
    // or `Numeric` calls.
    pub(super) fn sum_with_instance_args(
        &mut self,
        name_sym: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if let [only] = args {
            return match self.try_iterable_instance_items(only) {
                Ok(Some(items)) => crate::builtins::native_function(name_sym, &[Value::seq(items)]),
                // A non-`Iterable` object is its own one-element list: its
                // `Numeric` (`sum N.new` is `N.new.Numeric`).
                Ok(None)
                    if !self.type_matches_value("Iterable", only)
                        && !self.type_matches_value("Positional", only) =>
                {
                    match self.coerce_infix_operand_numeric(only.clone()) {
                        Ok(v) => crate::builtins::native_function(name_sym, &[v]),
                        Err(e) => Some(Err(e)),
                    }
                }
                // A built-in list-like base (an `is Array` subclass, a `Buf`)
                // sums the elements it stores, as its `.sum` does (#21479).
                Ok(None) => Self::builtin_list_instance_items(only).and_then(|items| {
                    crate::builtins::native_function(name_sym, &[Value::seq(items)])
                }),
                Err(e) => Some(Err(e)),
            };
        }
        let mut addends = Vec::with_capacity(args.len());
        for arg in args {
            addends.push(if matches!(arg.view(), ValueView::Instance { .. }) {
                match self.coerce_infix_operand_numeric(arg.clone()) {
                    Ok(v) => v,
                    Err(e) => return Some(Err(e)),
                }
            } else {
                arg.clone()
            });
        }
        crate::builtins::native_function(name_sym, &addends)
    }

    /// The elements an instance of a built-in list-like type stores: the
    /// backing array of an `is Array` / `is List` subclass, the elements of a
    /// `Buf`/`Blob`. `None` for any other value.
    // Cost: O(n), n = elements copied out.
    fn builtin_list_instance_items(value: &Value) -> Option<Vec<Value>> {
        let ValueView::Instance { attributes, .. } = value.view() else {
            return None;
        };
        if let Some(storage) = attributes.as_map().get(crate::symbol::wk::array_storage()) {
            return Some(crate::runtime::utils::value_to_list(
                &storage.deref_container(),
            ));
        }
        crate::value::value_buf::buf_elems(&attributes)
    }
}
