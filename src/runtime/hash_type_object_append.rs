//! `push` and `append` on a type object that is a `Hash`.
//!
//! `Hash` declares both for any invocant, so a `Hash` type object is not made
//! into an Array as other undefined values are: the arguments are read as
//! keys and values, a pair that is complete finds nothing to store it in, and
//! a last item without a value is only warned about.

use super::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

impl Interpreter {
    /// The answer of `target.push(|args)` or `.append(|args)` when `target` is
    /// the type object of `Hash` or of a class based on it. `None` for any
    /// other receiver and method, and for a method of the program.
    // Cost: O(1) for another method or receiver; otherwise O(m + n), m = the
    // MRO of the class, n = elements of the arguments up to the first pair.
    pub(crate) fn hash_type_object_append(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(method, "push" | "append") {
            return None;
        }
        let ValueView::Package(class) = target.view() else {
            return None;
        };
        let is_hash = |name: &str| name.split('[').next() == Some("Hash");
        if !is_hash(class.as_str())
            && !(self.types.registry().classes.contains_key(class.as_str())
                && self
                    .types
                    .class_mro(class.as_str())
                    .iter()
                    .any(|ancestor| is_hash(ancestor.as_str())))
        {
            return None;
        }
        if self.has_user_method(class.as_str(), method) {
            return None;
        }
        Some(self.append_to_no_hash(target, class.as_str(), method, args))
    }

    // Cost: O(n), n = elements of the arguments up to the first pair.
    fn append_to_no_hash(
        &mut self,
        target: &Value,
        class: &str,
        method: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let positional: Vec<&Value> = args
            .iter()
            .filter(|arg| !arg.is_string_pair_value())
            .collect();
        // One list alone is the list of items (`+new`).
        let items: Vec<Value> = match positional.as_slice() {
            [only] if super::refused_argument::is_list(only) => {
                crate::value::to_list::value_to_list(only)
            }
            several => several.iter().map(|&arg| arg.clone()).collect(),
        };
        let mut key_waits = false;
        for item in &items {
            let is_pair = matches!(
                item.deref_container().view(),
                ValueView::Pair(..) | ValueView::ValuePair(..)
            );
            if key_waits || is_pair {
                return Err(RuntimeError::assignment_ro_type_object(class));
            }
            key_waits = true;
        }
        if key_waits {
            crate::builtins::method_table::mutating::hash::warn_trailing_item(self, class, method == "push")?;
        }
        Ok(target.clone())
    }
}
