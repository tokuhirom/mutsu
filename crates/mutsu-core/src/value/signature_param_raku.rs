//! `Parameter.raku`: a parameter rendered from its attributes, split out of
//! `signature.rs`.

use super::signature::parameter_type_spelling;
use super::signature_render::type_spelling;
use super::{Value, ValueView};
use crate::value::AttrMap;

/// Construct the `.raku` string for a Parameter instance from its attributes.
pub fn parameter_to_raku(attrs: &AttrMap) -> String {
    // A literal parameter (`sub f(1)`) is the literal (`1`, `"a"`).
    if attrs.get("literal").is_some_and(Value::truthy)
        && let Some(lit) = attrs.get("literal_value")
    {
        return crate::value::raku_repr::raku_value(lit);
    }
    let mut parts = Vec::new();

    // Type constraint
    let mut type_name = parameter_type_spelling(attrs).unwrap_or_default();
    // The sigil-implied container role is not spelled out (`@x`, not
    // `Positional @x`), and `Positional[Int] @x` renders as `Int @x`.
    let sigil = attrs
        .get("sigil")
        .map(Value::to_string_value)
        .unwrap_or_default();
    let implied = match sigil.as_str() {
        "@" => Some("Positional"),
        "%" => Some("Associative"),
        "&" => Some("Callable"),
        _ => None,
    };
    if let Some(implied) = implied {
        if type_name == implied {
            type_name = String::new();
        } else if let Some(inner) = type_name
            .strip_prefix(implied)
            .and_then(|r| r.strip_prefix('['))
            .and_then(|r| r.strip_suffix(']'))
        {
            type_name = inner.to_string();
        }
    }
    // A `::T` capture comes before the type, which leaves its space when it is
    // left out (`::T  $x`).
    let shown = (!type_name.is_empty() && type_name != "Any").then(|| type_spelling(&type_name));
    if let Some(ValueView::Array(captures, _)) = attrs.get("type_captures").map(Value::view)
        && let Some(capture) = captures.first()
    {
        parts.push(format!("::{}", capture.to_string_value()));
        if shown.is_none() {
            parts.push(String::new());
        }
    }
    parts.extend(shown);

    // Name with sigil
    let name = attrs
        .get("name")
        .map(Value::to_string_value)
        .unwrap_or_default();
    let is_named = attrs.get("named").map(Value::truthy).unwrap_or(false);

    let prefix = attrs
        .get("prefix")
        .map(Value::to_string_value)
        .unwrap_or_default();

    let mut param_str = String::new();
    if !prefix.is_empty() {
        param_str.push_str(&prefix);
    }
    let is_capture = attrs.get("capture").map(Value::truthy).unwrap_or(false);
    let is_sigilless = !is_capture && attrs.get("sigilless").map(Value::truthy).unwrap_or(false);
    if let Some(renamed) = is_named
        .then(|| renamed_spelling(attrs, &name))
        .flatten()
        .filter(|_| prefix.is_empty())
    {
        param_str.push_str(&renamed);
    } else {
        // A slurpy hash is "named" in mutsu's model but is spelled `*%h`, not
        // `*:%h`.
        if is_named && !name.is_empty() && prefix.is_empty() {
            param_str.push(':');
        }
        // A capture is spelled `|c` (`|` alone when anonymous); it is raw
        // implicitly, so no `is raw` follows.
        if is_capture && prefix.is_empty() && !name.starts_with('|') {
            param_str.push('|');
        }
        // A sigilless parameter is spelled `\x`; likewise implicitly raw. The
        // `+` of `+a` stands for the `\`.
        if is_sigilless && prefix != "+" && !name.starts_with('\\') {
            param_str.push('\\');
        }
        param_str.push_str(&name);
    }
    // An anonymous parameter still shows the sigil it was declared with: `Int $`,
    // `@`, and the invocant's `K:D $:`. Captures (`|`) and sigilless parameters
    // carry their own spelling in `name`, so they are left alone.
    if name.is_empty() && !is_capture && !sigil.is_empty() {
        param_str.push_str(&sigil);
    }
    // `&c:(Int)` is followed by the signature it asks of the code.
    if let Some(ValueView::Instance { attributes, .. }) =
        attrs.get("signature_constraint").map(Value::view)
        && let Some(asked) = attributes.as_map().get("raku")
    {
        param_str.push_str(&asked.to_string_value());
    }
    // An invocant is followed by the marker that makes it one: `$self:`.
    if attrs.get("invocant").map(Value::truthy).unwrap_or(false) {
        param_str.push(':');
    }

    // Optional/required suffix
    let suffix = attrs
        .get("suffix")
        .map(Value::to_string_value)
        .unwrap_or_default();
    if !suffix.is_empty() {
        param_str.push_str(&suffix);
    }
    if let Some(ValueView::Instance { attributes, .. }) =
        attrs.get("sub_signature").map(Value::view)
        && let Some(sub) = attributes.as_map().get("raku")
    {
        let sub = sub.to_string_value();
        param_str.push(' ');
        param_str.push_str(sub.trim_start_matches(':'));
    }

    // Traits
    let is_raw = attrs.get("raw").map(Value::truthy).unwrap_or(false);
    let is_rw = attrs.get("rw").map(Value::truthy).unwrap_or(false);
    let is_copy = attrs.get("copy").map(Value::truthy).unwrap_or(false);

    // A nameless parameter of a subset type is the subset alone (`UInt`).
    if let Some(subset) = nameless_subset(attrs, &name, &type_name) {
        return subset;
    }
    parts.push(param_str);

    if is_rw {
        parts.push("is rw".to_string());
    }
    if is_copy {
        parts.push("is copy".to_string());
    }
    if attrs.get("is-item").is_some_and(Value::truthy) {
        parts.push("is item".to_string());
    }
    if is_raw && !is_capture && !is_sigilless {
        parts.push("is raw".to_string());
    }

    // Any post-constraint (a `where` clause, a subset the type was
    // nominalized away from, a `^parameterize` value) renders as
    // `where { ... }`, as in rakudo. (A literal parameter returned above.)
    if matches!(
        attrs.get("constraint_list").map(Value::view),
        Some(ValueView::Array(items, _)) if !items.is_empty()
    ) {
        parts.push("where { ... }".to_string());
    }

    // Default value
    if let Some(default_val) = attrs.get("default")
        && matches!(
            default_val.view(),
            ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
        )
    {
        if let Some(ValueView::Str(default_raku)) = attrs.get("default_raku").map(Value::view) {
            parts.push(format!("= {}", *default_raku));
        } else if name == "$_" || name == "$$_" {
            // Implicit topic parameter in a bare block defaults to OUTER::<$_>
            parts.push("= OUTER::<$_>".to_string());
        }
    }

    parts.join(" ")
}

/// `:key($var)`, for a named parameter that a caller names differently from
/// its variable; a chain nests (`:g(:h($i))`). `None` for a plain `:$var`.
// Cost: O(k), k = the parameter's names.
fn renamed_spelling(attrs: &AttrMap, name: &str) -> Option<String> {
    let Some(ValueView::Array(keys, _)) = attrs.get("named_names").map(Value::view) else {
        return None;
    };
    let variable = name.trim_start_matches(|c: char| !c.is_alphanumeric() && c != '_');
    // The innermost name comes first.
    let mut keys: Vec<String> = keys.iter().map(Value::to_string_value).collect();
    let mut spelling = name.to_string();
    if keys.first().is_some_and(|key| key == variable) {
        spelling.insert(0, ':');
        keys.remove(0);
    }
    if keys.is_empty() || name.is_empty() {
        return None;
    }
    for key in keys {
        spelling = format!(":{key}({spelling})");
    }
    Some(spelling)
}

/// The subset a nameless scalar parameter was declared with, unless it is a
/// subset of `Any`, which rakudo writes as `$ where { ... }`.
// Cost: O(n), n = chars of the type name.
fn nameless_subset(attrs: &AttrMap, name: &str, nominal: &str) -> Option<String> {
    let scalar = attrs
        .get("sigil")
        .is_some_and(|sigil| sigil.to_string_value() == "$");
    if !name.is_empty() || !scalar || nominal == "Any" {
        return None;
    }
    let Some(ValueView::Array(constraints, _)) = attrs.get("constraint_list").map(Value::view)
    else {
        return None;
    };
    let [constraint] = &constraints[..] else {
        return None;
    };
    match constraint.view() {
        ValueView::Package(subset) => Some(type_spelling(subset.as_str())),
        _ => None,
    }
}
