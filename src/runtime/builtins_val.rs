//! The `val` routine: a string becomes an allomorph where it spells a number,
//! a list is converted element by element.

use super::builtins_collection::builtin_val;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

/// Whether the named argument `name` was passed true.
// Cost: O(a), a = arguments.
fn flag(args: &[Value], name: &str) -> bool {
    args.iter()
        .any(|arg| matches!(arg.view(), ValueView::Pair(key, value) if key == name && value.truthy()))
}

impl Interpreter {
    /// `val(...)`: one candidate for a string, one for a Slip, and a `*@`
    /// slurpy for any other list or several arguments.
    // Cost: O(e) conversions, e = elements reached; each as `builtin_val`.
    pub(crate) fn builtin_val_routine(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let positionals: Vec<Value> = args
            .iter()
            .filter(|arg| {
                !matches!(arg.view(), ValueView::Pair(key, _)
                    if key == "val-or-fail" || key == "fail-or-nil")
            })
            .cloned()
            .collect();
        let [arg] = &positionals[..] else {
            return self.val_of_each(&positionals);
        };
        let value = arg.deref_container();
        let value = value.descalarize().clone().with_instance_itemized(false);
        match value.view() {
            // `val(|@list)`: a list of one gives `val` of its element.
            ValueView::Slip(items) => {
                let converted = self.builtin_val_routine(&items)?;
                Ok(Value::slip(match converted.view() {
                    ValueView::Array(items, _) => items.to_vec(),
                    _ => vec![converted],
                }))
            }
            // An array of a native type is no `List`: it comes back as it is.
            ValueView::Array(items, _)
                if !crate::builtins::method_table::native_array_result::is_native_array(&value) =>
            {
                self.builtin_val_routine(&items.to_vec())
            }
            _ => self.val_of_one(
                &value,
                flag(args, "val-or-fail"),
                flag(args, "fail-or-nil"),
            ),
        }
    }

    /// The List of `val` of every element of `items`, flattened as a `*@`
    /// parameter does.
    // Cost: O(e) conversions, e = elements reached.
    fn val_of_each(&mut self, items: &[Value]) -> Result<Value, RuntimeError> {
        let mut flat = Vec::new();
        crate::runtime::types::flatten_into_slurpy(items, &mut flat);
        let converted = flat
            .iter()
            .map(|item| self.builtin_val_routine(std::slice::from_ref(item)))
            .collect::<Result<Vec<_>, _>>()?;
        Ok(Value::array(converted))
    }

    /// `val` of a value that is no list. Anything but a string comes back as
    /// it is, with a warning unless it is a Pair.
    // Cost: as `builtin_val`.
    fn val_of_one(
        &mut self,
        value: &Value,
        or_fail: bool,
        or_nil: bool,
    ) -> Result<Value, RuntimeError> {
        let is_string = match value.view() {
            ValueView::Str(_) => true,
            ValueView::Mixin(_, mixins) => mixins.contains_key("Str"),
            _ => false,
        };
        if is_string {
            let text = Value::str(value.to_string_value());
            if !or_fail {
                return Ok(builtin_val(&[text]));
            }
            // The number itself, or the Failure `Str.Numeric` answers.
            if or_nil && matches!(builtin_val(std::slice::from_ref(&text)).view(), ValueView::Str(_))
            {
                return Ok(Value::NIL);
            }
            return self.call_method_with_values(text, "Numeric", Vec::new());
        }
        if matches!(value.view(), ValueView::Pair(..) | ValueView::ValuePair(..)) {
            return Ok(value.clone());
        }
        let name = self
            .call_method_with_values(value.clone(), "^name", Vec::new())?
            .to_string_value();
        self.raise_resumable_warning(
            &format!("Value of type {name} uselessly passed to val()"),
            value.clone(),
        )
    }
}
