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
pub(crate) fn split_type_smiley(tc: &str) -> (&str, Option<char>) {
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
pub(crate) fn strip_type_smiley(tc: &str) -> &str {
    split_type_smiley(tc).0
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
