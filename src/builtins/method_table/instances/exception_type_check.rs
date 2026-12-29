//! `X::TypeCheck`'s own rows: the parts its message is put together from
//! (`explain`, `operation`, `gotn`, `expectedn`, `priors`).
//!
//! A type-check failure stores its finished message, whose text always reads
//! `PREFIX; expected TYPE but got VALUE`, then an optional hint sentence. The
//! rows read the parts back from it, so they cannot disagree with it.

use super::{Value, message};
use crate::value::{RuntimeError, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

/// The remark rakudo's `message` adds after `explain`.
const PERHAPS_NIL: &str = " (perhaps Nil was assigned to a :D which had no default?)";

/// The hint sentences `explain` may end in (`X::TypeCheck.explain`).
const HINTS: [&str; 2] = [". You have to pass", ". Did you mean"];

/// Whether `class` is `X::TypeCheck` or one of its subclasses with that message.
// Cost: O(1).
pub(super) fn is_type_check(class: &str) -> bool {
    matches!(
        class,
        "X::TypeCheck"
            | "X::TypeCheck::Assignment"
            | "X::TypeCheck::Binding"
            | "X::TypeCheck::Binding::Parameter"
            | "X::TypeCheck::Return"
            | "X::TypeCheck::Argument"
            | "X::TypeCheck::Splice"
            | "X::TypeCheck::Attribute::Default"
            | "X::Comp::TypeCheck"
            | "X::Syntax::Number::LiteralType"
    )
}

/// The `expected ... but got ...` part of the message, hint included.
// Cost: O(m), m = length of the message.
fn explanation(target: &Value) -> Option<String> {
    let text = message(target, &[])?.ok()?.to_string_value();
    let text = text.strip_suffix(PERHAPS_NIL).unwrap_or(&text);
    Some(text[text.find("; expected ")? + 2..].to_string())
}

/// The type and the value [`explanation`] names.
// Cost: as `explanation`.
fn sides(target: &Value) -> Option<(String, String)> {
    let text = explanation(target)?;
    let (expected, got) = text.strip_prefix("expected ")?.split_once(" but got ")?;
    let end = HINTS.iter().filter_map(|hint| got.rfind(hint)).min();
    Some((
        expected.to_string(),
        got[..end.unwrap_or(got.len())].to_string(),
    ))
}

// Cost: as `explanation`.
pub(super) fn explain(target: &Value, _args: &[Value]) -> Answer {
    explanation(target).map(|text| Ok(Value::str(text)))
}

// Cost: as `explanation`.
pub(super) fn gotn(target: &Value, _args: &[Value]) -> Answer {
    sides(target).map(|(_, got)| Ok(Value::str(got)))
}

// Cost: as `explanation`.
pub(super) fn expectedn(target: &Value, _args: &[Value]) -> Answer {
    sides(target).map(|(expected, _)| Ok(Value::str(expected)))
}

// Cost: O(1).
pub(super) fn priors(_target: &Value, _args: &[Value]) -> Answer {
    Some(Ok(Value::str(String::new())))
}

/// What the check was made for: a fixed word for the subclasses, the attribute
/// for `X::TypeCheck` itself.
// Cost: O(1).
pub(super) fn operation(target: &Value, _args: &[Value]) -> Answer {
    let ValueView::Instance { class_name, .. } = target.view() else {
        return None;
    };
    let word = match class_name.as_str() {
        "X::TypeCheck::Assignment" | "X::Syntax::Number::LiteralType" => "assignment",
        "X::TypeCheck::Binding" | "X::TypeCheck::Binding::Parameter" => "binding",
        "X::TypeCheck::Return" => "returning",
        _ => return super::attr(target, "operation").map(Ok),
    };
    Some(Ok(Value::str(word.to_string())))
}
