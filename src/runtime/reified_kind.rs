//! Which type a bound list storage is (ADR-12700 §3.2).
//!
//! `nqp::bindattr($list, List, '$!reified', $storage)` moves `$storage`'s
//! elements into the list's own node (ADR-12666 §9). Rakudo's slot then holds
//! `$storage` itself, so a later `getattr` answers its type: a raw `VMArray`
//! for an `nqp::list`, an `IterationBuffer` for a buffer. The node records
//! that type, whatever wraps it.

use super::*;
use crate::value::ReifiedKind;

/// The methods of `Any` that read `self.list`. An `IterationBuffer` is not
/// `Iterable`, so that list holds the buffer as its one item; the methods that
/// read `self.iterator` (`map`, `head`, `sort`, ...) see its elements.
const VIA_LIST: &[&str] = &[
    "list",
    "cache",
    "eager",
    "flat",
    "Array",
    "reduce",
    "produce",
    "reverse",
    "pairs",
    "antipairs",
    "kv",
    "keys",
    "values",
    "end",
    "invert",
    "combinations",
    "permutations",
    "classify",
    "categorize",
    "pick",
    "roll",
];

impl Interpreter {


    /// A method call on an `IterationBuffer` view: `IterationBuffer`'s own
    /// rows (`push`, `AT-POS`, `List`, ...), which a view answers as the type's
    /// values do (ADR-12700 §3.1), not `List`'s. `None` for any other receiver
    /// or method, which the ordinary dispatch answers (`Any`'s methods).
    // Cost: O(1) to decline; otherwise the row's own cost.
    pub(crate) fn iteration_buffer_view_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !target.is_iteration_buffer_view() {
            return None;
        }
        // Rakudo renders a buffer as its elements' List repr with the type
        // appended (`(1, "two").IterationBuffer`), for `.gist` too, and its
        // `.Str` is `Mu`'s (`IterationBuffer<id>`).
        match method {
            "raku" | "perl" | "gist" if args.is_empty() => {
                return Some(Ok(Value::str(crate::value::raku_repr::raku_value(target))));
            }
            "Str" | "Stringy" if args.is_empty() => {
                let id = crate::builtins::method_table::identity_where(target, &[])?
                    .map(|v| v.to_string_value());
                return Some(id.map(|id| Value::str(format!("IterationBuffer<{id}>"))));
            }
            // `Any.join` renders `self.list`, whose one item is the buffer.
            "join" => return self.iteration_buffer_view_method(target, "Str", &[]),
            "tree" if args.is_empty() => return Some(Ok(target.clone())),
            _ if VIA_LIST.contains(&method) => {
                let list = Value::array(vec![Value::scalar(target.clone())]);
                return Some(match method {
                    "list" | "cache" | "eager" if args.is_empty() => Ok(list),
                    "flat" if args.is_empty() => {
                        Ok(Value::seq(vec![Value::scalar(target.clone())]))
                    }
                    _ => self.call_method_with_values(list, method, args.to_vec()),
                });
            }
            _ => {}
        }
        crate::builtins::method_table::invoke_owner(
            self,
            crate::builtins::method_table::carried_state::ITERATION_BUFFER,
            method,
            args,
            || target.clone(),
        )
    }
}

/// The storage type a `$!reified` bind of `storage` leaves on the node:
/// `VmArray` for a raw `VMArray`, `IterationBuffer` for an
/// `IterationBuffer` (its view, or an instance of the class itself), and
/// `None` for anything else, which leaves the node's type as it was.
// Cost: O(1).
pub(crate) fn bound_storage_reified_kind(storage: &Value) -> Option<ReifiedKind> {
    if storage.is_vm_array() {
        return Some(ReifiedKind::VmArray);
    }
    if storage.is_iteration_buffer_view() {
        return Some(ReifiedKind::IterationBuffer);
    }
    match storage.view() {
        ValueView::Instance { class_name, .. }
            if class_name == crate::sym!("IterationBuffer") =>
        {
            Some(ReifiedKind::IterationBuffer)
        }
        _ => None,
    }
}

/// Whether the elements of `storage`, an `IterationBuffer` view a
/// `$!reified` bind moves into a list's node, are bare values (#20121).
/// `None` for any other storage, which leaves the node as it was.
// Cost: O(1).
pub(crate) fn bound_storage_bare_slots(storage: &Value) -> Option<bool> {
    if !storage.is_iteration_buffer_view() {
        return None;
    }
    match storage.view() {
        ValueView::Array(data, _) => {
            Some(data.bare_slots.load(std::sync::atomic::Ordering::Relaxed))
        }
        _ => None,
    }
}
