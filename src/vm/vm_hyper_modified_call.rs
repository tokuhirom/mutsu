//! The calls of `».?m`, `».+m` and `».*m` on one element.

use super::vm_hyper_method_ops::iterable_instance_list;
use super::*;
use crate::symbol::Symbol;
use crate::vm::vm_stats::record_dispatch_entry_outcome;

/// What a hyper method call with a `.?`, `.+` or `.*` calls on every element.
pub(super) struct ModifiedCall<'a> {
    pub(super) method: &'a str,
    pub(super) method_sym: Symbol,
    pub(super) args: &'a [Value],
    /// `?`, `+` or `*`.
    pub(super) modifier: &'a str,
    /// The element's position, which names its temporary.
    pub(super) idx: usize,
}

/// Whether a hyper method call goes into `item` instead of calling the method
/// on it. A `Match` is one element, and is not materialized to find out.
// Cost: O(1).
pub(super) fn is_nested_iterable(item: &Value) -> bool {
    !item.is_lazy_match_value()
        && (matches!(
            item.view(),
            ValueView::Array(..) | ValueView::Seq(..) | ValueView::Slip(..) | ValueView::Hash(..)
        ) || is_nested_range(item))
}

/// Whether `item` is a Range a hyper goes into: an infinite one stays one
/// element.
// Cost: O(1).
pub(super) fn is_nested_range(item: &Value) -> bool {
    let item = item.descalarize();
    item.is_range() && !crate::value::flat::is_infinite_range(item)
}

/// The List of the elements of a Range a hyper goes into, `None` for any other
/// value.
// Cost: O(1), O(n) for such a Range, n = its elements.
pub(crate) fn nested_range_list(item: &Value) -> Option<Value> {
    is_nested_range(item).then(|| Value::array(crate::runtime::value_to_list(item.descalarize())))
}

impl Interpreter {
    /// Whether the program's class of `item` declares `method`, which then
    /// goes before a built-in one.
    // Cost: O(m), m = length of the class's MRO.
    pub(super) fn has_own_method(&mut self, item: &Value, method: &str) -> bool {
        if item.is_lazy_match_value() {
            let class = item.match_dispatch_class().to_string();
            return self.has_user_method(&class, method);
        }
        let class = match item.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(name) => name,
            _ => return false,
        };
        self.has_user_method(class.as_str(), method)
    }

    /// `item.?m`, `item.+m` or `item.*m`. `skip_native` leaves the built-in
    /// methods out. A method that changes its invocant changes `item`.
    // Cost: that of the calls.
    pub(super) fn hyper_modified_call(
        &mut self,
        item: &mut Value,
        call: &ModifiedCall<'_>,
        skip_native: bool,
    ) -> Result<Value, RuntimeError> {
        let native = if skip_native {
            None
        } else {
            self.try_wrapped_or_native_method(item, call.method_sym, call.args)
        };
        record_dispatch_entry_outcome(
            "hypermethodcall",
            if native.is_some() { "native" } else { "user" },
        );
        let args = || call.args.to_vec();
        if call.modifier == "?" {
            let answer = match native {
                Some(answer) => answer,
                None => self
                    .call_method_mut_with_temp_target(item, call.method, args(), call.idx)
                    .map(|(answer, updated)| {
                        *item = updated;
                        answer
                    }),
            };
            return match answer {
                Err(error) if self.optional_call_missed_receiver(&error, call.method, item) => {
                    Ok(Value::NIL)
                }
                answer => answer,
            };
        }
        let answers = match native {
            // One answer for each class of the MRO that has the method.
            Some(answer) => answer.map(|answer| {
                let count = self.builtin_mro_method_candidate_count(item, call.method);
                vec![answer; count]
            }),
            None => self
                .call_method_all_with_temp_target(item, call.method, args(), call.idx)
                .map(|(answers, updated)| {
                    *item = updated;
                    answers
                }),
        };
        // `.+` and `.*` answer a List; `.*` of no method an empty one.
        match answers {
            Err(_) if call.modifier == "*" => Ok(iterable_instance_list(Vec::new())),
            answers => answers.map(iterable_instance_list),
        }
    }
}
