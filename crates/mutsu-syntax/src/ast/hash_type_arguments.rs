//! The type arguments of a parameterized `Hash`: `Hash[of, keyof, default]`.
//!
//! A key type of `Str(Any)` is that of a plain hash, and a default that is the
//! value type itself says nothing; neither is part of the type's name then.

/// The parts of the `Int,Str,Any` of a `Hash[Int,Str,Any]`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct HashTypeArguments<'a> {
    pub value: &'a str,
    /// The key type, `None` for that of a plain hash.
    pub key: Option<&'a str>,
    /// The type a missing key answers, where it is not the value type.
    pub default: Option<&'a str>,
}

/// Whether `key` is the key type of a hash that is no object hash.
// Cost: O(1).
pub fn is_plain_key(key: &str) -> bool {
    matches!(key, "Str(Any)" | "Str()")
}

/// The type an unset element of the type `of` holds: the target of a coercion.
// Cost: O(n), n = the length of `of`.
pub fn default_of(of: &str) -> &str {
    crate::type_smiley::split_coercion(of).map_or(of, |(target, _)| target)
}

impl<'a> HashTypeArguments<'a> {
    /// The parts of the arguments `inner` as a type name spells them.
    // Cost: O(n), n = the length of `inner`.
    pub fn parse(inner: &'a str) -> Self {
        Self::of(
            crate::parser::split_top_level_commas(inner)
                .into_iter()
                .map(str::trim),
        )
    }

    /// [`Self::parse`] of arguments taken apart already.
    // Cost: O(n), n = the length of the arguments.
    pub fn of(mut args: impl Iterator<Item = &'a str>) -> Self {
        let value = args.next().unwrap_or_default();
        Self {
            value,
            key: args.next().filter(|key| !is_plain_key(key)),
            default: args.next().filter(|default| *default != default_of(value)),
        }
    }

    /// The parts of the type named `name`, `None` for one that is no
    /// parameterized `Hash`.
    // Cost: O(n), n = the length of `name`.
    pub fn of_type(name: &'a str) -> Option<Self> {
        Some(Self::parse(name.strip_prefix("Hash[")?.strip_suffix(']')?))
    }
}
