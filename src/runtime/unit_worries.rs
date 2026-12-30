//! The worries of a unit ("Useless use of ...") next to an error that stops
//! its compile. rakudo parses the whole unit and then judges it: an error of
//! the parse is alone, one of the CHECK phase is reported together with the
//! worries as an `X::Comp::Group`.

use super::*;
use crate::parser::WORRY_HEADER;

/// Whether the parse of rakudo stops at an error of the class `class`: only
/// the worries its grammar has met by then are known.
// Cost: O(1).
fn stops_the_parse(class: &str) -> bool {
    matches!(
        class,
        "X::Undeclared"
            | "X::InvalidType"
            | "X::Parameter::InvalidType"
            | "X::Redeclaration"
            | "X::Syntax::Malformed"
            | "X::Syntax::Confused"
            | "X::Syntax::Missing"
            | "X::Syntax::InfixInTermPosition"
            | "X::Comp::FailGoal"
            | "X::Comp::BeginTime"
            | "X::Comp::AdHoc"
            | "X::AdHoc"
    )
}

/// The class of the exception `value`, without the roles mixed into it.
// Cost: O(1).
fn class_of(value: &Value) -> Option<Symbol> {
    match value.view() {
        ValueView::Instance { class_name, .. } => Some(class_name),
        ValueView::Mixin(inner, _) => class_of(inner),
        _ => None,
    }
}

/// The attribute `name` of the exception `value`.
// Cost: O(1).
fn attribute_of(value: &Value, name: &str) -> Option<Value> {
    match value.view() {
        ValueView::Instance { attributes, .. } => attributes.as_map().get(name).cloned(),
        ValueView::Mixin(inner, _) => attribute_of(inner, name),
        _ => None,
    }
}

/// A worry as the text of its report is taken apart: the message, the file and
/// the line.
// Cost: O(m), m = length of `listed`.
fn parts(listed: &str) -> Option<(&str, &str, i64)> {
    let text = listed
        .split_once("\n    ------> ")
        .map_or(listed, |(head, _)| head)
        .trim_start();
    let (message, place) = text.rsplit_once("\n    at ")?;
    let (file, line) = place.rsplit_once(':')?;
    Some((message, file, line.trim().parse().ok()?))
}

/// The exception the worry `listed` is.
// Cost: O(m), m = length of `listed`.
fn exception_of(listed: &str) -> Option<Value> {
    let (message, file, line) = parts(listed)?;
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str_from(message));
    attrs.insert("payload".to_string(), Value::str_from(message));
    attrs.insert("filename".to_string(), Value::str_from(file));
    attrs.insert("line".to_string(), Value::int(line));
    if let Some((_, pointer)) = listed.split_once("\n    ------> ")
        && let Some((before, after)) = pointer.split_once("<HERE>")
    {
        attrs.insert("pre".to_string(), Value::str_from(before));
        attrs.insert("post".to_string(), Value::str_from(after));
    }
    Some(Value::make_instance(crate::sym!("X::Comp::AdHoc"), attrs))
}

/// `err`, which stopped the compile of a unit after its parse, together with
/// the worries among the `warnings` of that parse; alone when rakudo stops
/// before it finds them.
// Cost: O(w), w = length of the warnings.
pub(crate) fn join(mut err: RuntimeError, warnings: Vec<(Option<String>, String)>) -> RuntimeError {
    let mut worries: Vec<String> = warnings
        .iter()
        .filter_map(|(_, text)| text.strip_prefix(WORRY_HEADER))
        .map(|text| text.trim_start_matches('\n').to_string())
        .collect();
    if worries.is_empty() {
        return err;
    }
    let Some(exception) = err.exception.as_deref().cloned() else {
        worries.retain(|worry| crate::parser::is_grammar_worry(worry));
        err.set_other_worries(worries);
        return err;
    };
    let group = class_of(&exception) == Some(crate::sym!("X::Comp::Group"));
    // A group is judged by its panic.
    let attribute = |name: &str| match exception.view() {
        ValueView::Instance { attributes, .. } if group => attributes.as_map().get(name).cloned(),
        _ => None,
    };
    let panic = attribute("panic").unwrap_or_else(|| exception.clone());
    match class_of(&panic) {
        // rakudo dies of these outside of its grammar.
        Some(class)
            if class == crate::sym!("X::CompUnit::UnsatisfiedDependency")
                || class == crate::sym!("X::Inheritance::UnknownParent") =>
        {
            worries.clear();
        }
        Some(class) if !stops_the_parse(class.as_str()) => {}
        _ => worries.retain(|worry| crate::parser::is_grammar_worry(worry)),
    }
    if worries.is_empty() {
        return err;
    }
    let sorrows = attribute("sorrows")
        .and_then(|sorrows| sorrows.as_list_items().map(|items| items.to_vec()))
        .unwrap_or_default();
    // The panic's own message ends in the blank line of its report.
    let first = attribute_of(&exception, "message").map(|message| message.to_string_value());
    let messages: Vec<&str> = std::iter::once(first.as_deref().unwrap_or(err.message.as_ref()))
        .chain(worries.iter().filter_map(|worry| parts(worry).map(|(message, ..)| message)))
        .collect();
    let listed = worries.iter().filter_map(|worry| exception_of(worry)).collect();
    let joined = Value::make_comp_group(messages.join("\n"), Some(panic), sorrows, listed);
    err.exception = Some(Box::new(joined));
    err.set_other_worries(worries);
    err
}
