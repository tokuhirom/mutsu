//! `Label`: the first-class value a loop label term evaluates to.
//!
//! `FOO: for ... { }` declares a label; the bareword `FOO` in term position
//! inside its scope is a `Label` object (`raku-doc/doc/Type/Label.rakudoc`), not
//! a string. It carries `name`, `file` and `line`, and the 20 characters of
//! source on either side of the label's name that its `.gist` quotes. The value
//! is built once, when the parser sees the declaration, so every reference to
//! one label is the same object.
//!
//! A `Label` drives loop control dynamically: `FOO.next`, `next(FOO)` and
//! `next |c` (a capture holding `FOO`) raise the same labelled control signal
//! as the static `next FOO`, so it also works from a routine called inside the
//! labelled loop. The signal matches the loop by label name, exactly as the
//! static form does.

use crate::value::label::{attr_str, label_name};
use crate::value::{AttrMap, Control, RuntimeError, Value, ValueView};

/// `Label.raku`: `Label.new(name => "FOO", file => "FILE", line => LINE)`.
// Cost: O(n), n = length of the rendered string.
pub(crate) fn label_raku(attributes: &AttrMap) -> String {
    let quote = |s: String| crate::builtins::methods_0arg::raku_repr::escape_raku_str(&s);
    format!(
        "Label.new(name => {}, file => {}, line => {})",
        quote(attr_str(attributes, "name")),
        quote(attr_str(attributes, "file")),
        attr_str(attributes, "line")
    )
}

/// v6.e's `last VALUE` / `next VALUE` (`OpCode::LastValue` / `NextValue`): the
/// loop-control signal carrying `value` as the iteration's contribution to the
/// loop's result. A `Label` value is the labelled form spelled as an argument
/// (`last(FOO)`), which carries no value.
// Cost: O(1).
pub(crate) fn loop_control_value_signal(control: Control, value: Value) -> RuntimeError {
    if let Some(name) = label_name(&value) {
        return crate::runtime::loop_handler_depth::loop_control_signal(control, Some(name));
    }
    let mut sig = crate::runtime::loop_handler_depth::loop_control_signal(control, None);
    if crate::runtime::loop_handler_depth::loop_handler_in_scope() {
        sig.return_value = Some(value);
    }
    sig
}

/// The routine forms `next(LABEL)` / `last(LABEL)` / `redo(LABEL)` (also what
/// `next |c` slips into): zero arguments is the plain loop control, one `Label`
/// the labelled one. Anything else has no candidate, as in Rakudo.
// Cost: O(1).
pub(crate) fn loop_control_call(control: Control, args: &[Value]) -> RuntimeError {
    let word = match control {
        Control::Last => "last",
        Control::Next => "next",
        _ => "redo",
    };
    match args {
        [] => crate::runtime::loop_handler_depth::loop_control_signal(control, None),
        [arg] if let Some(name) = label_name(arg) => {
            crate::runtime::loop_handler_depth::loop_control_signal(control, Some(name))
        }
        _ => {
            let given = args
                .iter()
                .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
                .count();
            if let Some(arity) = crate::builtins::rakudo_protos::proto_arity(word)
                && !arity.takes(given)
            {
                return RuntimeError::new(arity.mismatch_message(given));
            }
            let call = crate::runtime::dispatch_proto_call::multi_call_profile(word, args);
            crate::runtime::Interpreter::multi_no_match_exception(
                word,
                format!(
                    "Cannot resolve caller {call}; none of these signatures matches:\n    ( --> Nil)\n    (Label:D $x --> Nil)"
                ),
            )
        }
    }
}
