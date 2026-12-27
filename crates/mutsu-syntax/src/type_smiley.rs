//! The definedness smiley a written type constraint may end with (`Int:D`,
//! `Foo:U`, `Bar:_`), read in one place.
//!
//! Every layer used to strip it with its own `strip_suffix(":D")` chain, and
//! each copy read the last segment of a package-qualified name as a smiley:
//! `Pod::FormattingCode::U` (Pod::To::Anything's `subset`) became
//! `Pod::FormattingCode:`, an invalid type name.

/// The constraint without its trailing smiley, and the smiley's letter
/// (`D`, `U` or `_`). A `::D` / `::U` / `::_` suffix is a name segment, not
/// a smiley.
// Cost: O(1).
pub fn split_type_smiley(tc: &str) -> (&str, Option<char>) {
    for smiley in ['D', 'U', '_'] {
        if let Some(base) = tc.strip_suffix(smiley).and_then(|b| b.strip_suffix(':'))
            && !base.is_empty()
            && !base.ends_with(':')
        {
            return (base, Some(smiley));
        }
    }
    (tc, None)
}

/// [`split_type_smiley`]'s base: the constraint without its trailing smiley.
// Cost: O(1).
pub fn strip_type_smiley(tc: &str) -> &str {
    split_type_smiley(tc).0
}

/// The target and the written source of the coercion type `tc`: `Int(Str)` is
/// `Int` and `Str`, `Int()` is `Int` and the empty string. `None` for any other
/// type, one with a coercion among its parameters (`Array[Int()]`) included.
// Cost: O(n), n = the length of `tc`.
pub fn split_coercion(tc: &str) -> Option<(&str, &str)> {
    let inner = tc.strip_suffix(')')?;
    let mut depth = 0usize;
    for (at, ch) in inner.char_indices().rev() {
        match ch {
            ')' => depth += 1,
            '(' if depth == 0 => {
                return (at > 0).then(|| (&inner[..at], &inner[at + 1..]));
            }
            '(' => depth -= 1,
            _ => {}
        }
    }
    None
}

/// The type a declaration's `.=` calls its method on: the declared constraint
/// `tc` without its definedness smiley, and the target of a coercion
/// (`my Int:D() $x .= new: 42` calls `Int.new`).
// Cost: O(n), n = the length of `tc`.
pub fn constructed_type_name(tc: &str) -> &str {
    let written = strip_type_smiley(tc);
    strip_type_smiley(split_coercion(written).map_or(written, |(target, _)| target))
}

/// The type name `tc` without the white space around its type arguments, as
/// rakudo names it: `Hash[Int, Str]` is `Hash[Int,Str]`. A quoted argument may
/// hold a comma of its own, so a name with one stays.
// Cost: O(n), n = the length of `tc`; one scan when it has no `[`.
pub fn compact_type_arguments(tc: String) -> String {
    if !tc.contains('[') || !tc.contains(char::is_whitespace) || tc.contains(['"', '\'', '<']) {
        return tc;
    }
    let mut out = String::with_capacity(tc.len());
    let mut depth = 0usize;
    for c in tc.chars() {
        match c {
            '[' => depth += 1,
            ']' => {
                out.truncate(out.trim_end().len());
                depth = depth.saturating_sub(1);
            }
            ',' if depth > 0 => out.truncate(out.trim_end().len()),
            c if c.is_whitespace() && depth > 0 && out.ends_with([',', '[']) => continue,
            _ => {}
        }
        out.push(c);
    }
    out
}

/// The type name `tc` spelled the way rakudo names it: without white space
/// around its type arguments, and with `Any` in each coercion that names no
/// source type (`Int()` is `Int(Any)`, `Array[Int()]` is `Array[Int(Any)]`). A call among a role's arguments (`R[f()]`) is no type
/// and stays, as does everything beside a quoted argument.
// Cost: O(n), n = the length of `tc`; one scan when it has no `()`.
pub fn name_empty_coercions(tc: String) -> String {
    let tc = compact_type_arguments(tc);
    if !tc.contains("()") || tc.contains(['"', '\'']) {
        return tc;
    }
    let mut out = String::with_capacity(tc.len() + 5);
    let mut rest = tc.as_str();
    while let Some(at) = rest.find("()") {
        let (before, after) = (&rest[..at], &rest[at + 2..]);
        out.push_str(before);
        out.push_str(if ends_in_type_name(&out) {
            "(Any)"
        } else {
            "()"
        });
        rest = after;
    }
    out.push_str(rest);
    out
}

/// Whether the text `before` a `()` ends in a type: a capitalized name, a
/// smiley or a parameter list.
// Cost: O(k), k = length of the last name segment.
fn ends_in_type_name(before: &str) -> bool {
    let base = strip_type_smiley(before);
    if base.ends_with(']') {
        return true;
    }
    let start = base
        .char_indices()
        .rev()
        .take_while(|(_, c)| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
        .last();
    start.is_some_and(|(at, first)| first.is_uppercase() && !base[..at].ends_with(['&', '.', '$']))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn smiley_is_split_off() {
        assert_eq!(split_type_smiley("Int:D"), ("Int", Some('D')));
        assert_eq!(split_type_smiley("Foo::Bar:U"), ("Foo::Bar", Some('U')));
        assert_eq!(split_type_smiley("Any:_"), ("Any", Some('_')));
        assert_eq!(split_type_smiley("Int"), ("Int", None));
    }

    #[test]
    fn type_arguments_are_written_without_white_space() {
        let compact = |tc: &str| compact_type_arguments(tc.to_string());
        assert_eq!(compact("Hash[Int, Str]"), "Hash[Int,Str]");
        assert_eq!(compact("Hash[ Int , A[B,  C] ]:D"), "Hash[Int,A[B,C]]:D");
        assert_eq!(compact("R[1 + 2, 3]"), "R[1 + 2,3]");
        assert_eq!(compact("R[\"a, b\"]"), "R[\"a, b\"]");
        assert_eq!(compact("Array of Int"), "Array of Int");
    }

    #[test]
    fn an_empty_coercion_names_any() {
        let named = |tc: &str| name_empty_coercions(tc.to_string());
        assert_eq!(named("Int()"), "Int(Any)");
        assert_eq!(named("Int:D()"), "Int:D(Any)");
        assert_eq!(named("Array[Int()]"), "Array[Int(Any)]");
        assert_eq!(named("Hash[Int(),Str()]:D"), "Hash[Int(Any),Str(Any)]:D");
        assert_eq!(named("R[f()]"), "R[f()]");
        assert_eq!(named("Int(Str)"), "Int(Str)");
    }

    #[test]
    fn a_coercion_is_split() {
        assert_eq!(split_coercion("Int(Str)"), Some(("Int", "Str")));
        assert_eq!(split_coercion("Int()"), Some(("Int", "")));
        assert_eq!(
            split_coercion("Array[Int(Any)](Any)"),
            Some(("Array[Int(Any)]", "Any"))
        );
        assert_eq!(split_coercion("Array[Int(Any)]"), None);
        assert_eq!(split_coercion("Int"), None);
    }

    #[test]
    fn a_name_segment_is_not_a_smiley() {
        assert_eq!(
            split_type_smiley("Pod::FormattingCode::U"),
            ("Pod::FormattingCode::U", None)
        );
        assert_eq!(split_type_smiley("Pod::D"), ("Pod::D", None));
        assert_eq!(
            split_type_smiley("Pod::FormattingCode::U:D"),
            ("Pod::FormattingCode::U", Some('D'))
        );
        assert_eq!(split_type_smiley(":D"), (":D", None));
    }
}
