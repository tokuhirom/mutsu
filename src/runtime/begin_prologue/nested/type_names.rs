//! The type names a written type constraint stands for. A parameter's type is
//! reported as it was written (`Str:D`, `Int(Cool)`, `Str:D(Cool:D)`), but
//! what a `BEGIN` reaches through it is each type it names, without its
//! smiley (#20898).

use crate::ast_visit::NameKind;

/// `names` with every `Type` name split into the base types it names: the
/// target and the source of a coercion type, each without its definiteness
/// smiley. Every other name is kept as it is.
// Cost: O(n * l), n = names, l = length of a name.
pub(super) fn split_type_names(names: &[(String, NameKind)]) -> Vec<(String, NameKind)> {
    let mut split = Vec::with_capacity(names.len());
    for (name, kind) in names {
        if *kind != NameKind::Type {
            split.push((name.clone(), *kind));
            continue;
        }
        for part in type_parts(name) {
            let base = crate::type_smiley::strip_type_smiley(part);
            if !split.iter().any(|(known, k)| known == base && *k == NameKind::Type) {
                split.push((base.to_string(), NameKind::Type));
            }
        }
    }
    split
}

/// The target and, when it names one, the source type of the coercion type
/// `name` (`Int(Cool)` → `Int`, `Cool`; `Str()` → `Str`); `name` itself when
/// it is no coercion type.
// Cost: O(l), l = length of `name`.
fn type_parts(name: &str) -> Vec<&str> {
    match name.strip_suffix(')').and_then(|inner| inner.split_once('(')) {
        Some((target, "")) => vec![target],
        Some((target, source)) => vec![target, source],
        None => vec![name],
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn types(written: &str) -> Vec<String> {
        split_type_names(&[(written.to_string(), NameKind::Type)])
            .into_iter()
            .map(|(name, _)| name)
            .collect()
    }

    #[test]
    fn smiley_and_coercion_are_split() {
        assert_eq!(types("Str:D"), ["Str"]);
        assert_eq!(types("Int(Cool)"), ["Int", "Cool"]);
        assert_eq!(types("Str:D(Cool:D)"), ["Str", "Cool"]);
        assert_eq!(types("Str()"), ["Str"]);
        assert_eq!(types("Foo::Bar:U"), ["Foo::Bar"]);
        assert_eq!(types("Array[Int]"), ["Array[Int]"]);
    }

    #[test]
    fn other_names_are_kept() {
        let names = [("x".to_string(), NameKind::Var), ("Int:D".to_string(), NameKind::Type)];
        assert_eq!(
            split_type_names(&names),
            [("x".to_string(), NameKind::Var), ("Int".to_string(), NameKind::Type)]
        );
    }
}
