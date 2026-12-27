//! A key-typed hash declaration, `my %h{Str}` / `my Int %h{Str}`.
//!
//! The parser folds the value and key types into one type-constraint string,
//! `"Int{Str}"`, and spells a missing value type as `Any`. The two spellings
//! `my %h{Str}` and `my Any %h{Str}` would then share one tree, so the parser
//! also sets `VarMarks::implicit_value_type` on the declaration when it supplied
//! the `Any` itself; the RakuAST converter reads it to leave the declaration's
//! `type` out.

use crate::parser::split_top_level_commas;

/// The `(value type, key type)` of a keyed hash's type-constraint string
/// (`"Int{Str}"` → `("Int", "Str")`), or `None` for any other type.
// Cost: O(k), k = length of the type string.
pub fn split(type_constraint: &str) -> Option<(&str, &str)> {
    let open = type_constraint.find('{')?;
    let key = type_constraint[open + 1..].strip_suffix('}')?;
    Some((&type_constraint[..open], key))
}

/// The type-constraint string for a keyed hash, the inverse of [`split`].
pub fn join(value_type: Option<&str>, key_type: &str) -> String {
    format!("{}{{{key_type}}}", value_type.unwrap_or("Any"))
}

/// The type constraint an `is Hash[V]` / `is Hash[V, K]` trait gives a `%`
/// variable: `my %h is Hash[Int, Str]` declares what `my Int %h{Str}` does.
/// A third argument, the default, is no part of it.
/// `None` for any other trait.
// Cost: O(n), n = length of the trait name.
pub fn from_is_trait(trait_name: &str) -> Option<String> {
    let args = trait_name.strip_prefix("Hash[")?.strip_suffix(']')?;
    match split_top_level_commas(args)[..] {
        [value] if !value.trim().is_empty() => Some(value.trim().to_string()),
        [value, key] | [value, key, _] => Some(join(Some(value.trim()), key.trim())),
        _ => None,
    }
}

/// A parameterized type's name and its last list of arguments:
/// `SetHash[Int][Str]` is `SetHash[Int]` with `Str`.
// Cost: O(n), n = length of the name.
pub fn split_last_arguments(type_name: &str) -> Option<(&str, &str)> {
    let inner = type_name.strip_suffix(']')?;
    let mut depth = 0usize;
    for (at, c) in inner.char_indices().rev() {
        match c {
            ']' => depth += 1,
            '[' if depth == 0 => return Some((&inner[..at], &inner[at + 1..])),
            '[' => depth -= 1,
            _ => {}
        }
    }
    None
}

/// A parameterized type's name as `.^name` spells it, with nothing after the
/// commas between its arguments: `Hash[Num, Str]` is `Hash[Num,Str]`.
// Cost: O(n), n = length of the name; no allocation without a space.
pub fn canonical_name(type_name: &str) -> std::borrow::Cow<'_, str> {
    let Some((base, rest)) = type_name.split_once('[') else {
        return type_name.into();
    };
    let Some(args) = rest.strip_suffix(']').filter(|args| args.contains(' ')) else {
        return type_name.into();
    };
    let args: Vec<_> = split_top_level_commas(args)
        .into_iter()
        .map(|arg| canonical_name(arg.trim()))
        .collect();
    format!("{base}[{}]", args.join(",")).into()
}
