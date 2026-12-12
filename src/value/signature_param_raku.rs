//! `Parameter.raku`: a parameter rendered from its attributes, split out of
//! `signature.rs`.

use super::signature::parameter_type_spelling;
use super::{Value, ValueView, user_facing_type_name};
use crate::value::AttrMap;

/// Construct the `.raku` string for a Parameter instance from its attributes.
pub(crate) fn parameter_to_raku(attrs: &AttrMap) -> String {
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
    if !type_name.is_empty() && type_name != "Any" && type_name != "Mu" {
        parts.push(user_facing_type_name(&type_name).into_owned());
    } else if type_name == "Mu" {
        parts.push("Mu".to_string());
    }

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
    // `:key($var)`: a named parameter whose key differs from its variable name.
    let renamed_key = if is_named && prefix.is_empty() && !name.is_empty() {
        let var = name.trim_start_matches(|c: char| !c.is_alphanumeric() && c != '_');
        match attrs.get("named_names").map(Value::view) {
            Some(ValueView::Array(keys, _)) => keys
                .first()
                .map(Value::to_string_value)
                .filter(|k| !k.is_empty() && k != var),
            _ => None,
        }
    } else {
        None
    };
    if let Some(key) = renamed_key {
        // `:key($var)`, the variable keeping its sigil.
        param_str.push_str(&format!(":{key}({name})"));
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
        // A sigilless parameter is spelled `\x`; likewise implicitly raw.
        if is_sigilless && !name.starts_with('\\') {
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

    // Traits
    let is_raw = attrs.get("raw").map(Value::truthy).unwrap_or(false);
    let is_rw = attrs.get("rw").map(Value::truthy).unwrap_or(false);
    let is_copy = attrs.get("copy").map(Value::truthy).unwrap_or(false);

    parts.push(param_str);

    if is_raw && !is_capture && !is_sigilless {
        parts.push("is raw".to_string());
    }
    if is_rw {
        parts.push("is rw".to_string());
    }
    if is_copy {
        parts.push("is copy".to_string());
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
