//! Property tests whose argument is an expression: `<:gc($g)>`,
//! `<:Numeric_Value(* > 4)>`, `<:Script("$name")>`.
//!
//! A literal argument is part of the pattern and the property predicate
//! decides it from its text. Any other argument has a value only while the
//! regex matches, so the test becomes what it means: an assertion on the next
//! character, then that character. The value is compared as Rakudo does: a
//! string names a value of the property (`"L"` covers `Ll`), and anything else
//! smartmatches the character's value.

use super::regex_parse::split_prop_args;
use super::regex_parser::RegexParser;
use super::*;
use crate::regex_syntax::RegexParseMode;

/// Whether the argument text of a property test has to be evaluated.
/// `is_name` is true for the Name property, whose regex literal the engine
/// matches itself.
// Cost: O(n), n = the length of `arg`.
fn is_expression(arg: &str, is_name: bool) -> bool {
    let arg = arg.trim();
    if arg.is_empty() || (is_name && arg.starts_with('/')) {
        return false;
    }
    let quoted = |open: char, close: char, special: &[char]| {
        arg.strip_prefix(open)
            .and_then(|rest| rest.strip_suffix(close))
            .is_some_and(|body| !body.contains(special) && !body.contains(close))
    };
    if quoted('"', '"', &['$', '@', '%', '&', '{', '\\'])
        || quoted('\'', '\'', &['\\'])
        || quoted('｢', '｣', &[])
    {
        return false;
    }
    // A number, or a range of numbers.
    !arg.chars()
        .all(|c| c.is_ascii_digit() || matches!(c, '.' | '^' | '-' | ' '))
}

/// The property and the argument of `test` (`gc($g)`), when the argument is an
/// expression. The `gc<Ll>` form quotes its argument, so it never is.
// Cost: O(n), n = the length of `test`.
fn property_with_expression(test: &str) -> Option<(&str, &str)> {
    let (name, arg) = split_prop_args(test);
    let is_plain_name = !name.is_empty()
        && name
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, '_' | '-'));
    if !is_plain_name || !test[name.len()..].starts_with('(') {
        return None;
    }
    let arg = arg?;
    is_expression(arg, is_name_property(name)).then_some((name, arg))
}

fn is_name_property(name: &str) -> bool {
    name.eq_ignore_ascii_case("name") || name.eq_ignore_ascii_case("na")
}

impl RegexParser<'_> {
    /// The pattern of the property test `test` (`gc($g)`, without the colon)
    /// when its argument is an expression, else `None`. Validation sees the
    /// plain property test: the argument itself is checked with the regex's
    /// other code.
    // Cost: O(n), n = the length of `test`.
    pub fn property_expression_pattern(
        &self,
        test: &str,
        negated: bool,
        mode: RegexParseMode,
    ) -> Option<RegexPattern> {
        if mode != RegexParseMode::Match {
            return None;
        }
        let (name, arg) = property_with_expression(test)?;
        let accepts = if is_name_property(name) {
            "mutsu-property-char.uniname ~~ mutsu-property-arg".to_string()
        } else {
            format!(
                "(mutsu-property-arg ~~ Str:D \
                 ?? mutsu-property-char.unimatch(mutsu-property-arg, '{name}') \
                 !! mutsu-property-char.uniprop('{name}') ~~ mutsu-property-arg)"
            )
        };
        let wanted = if negated { "not" } else { "so" };
        self.parse_regex_with_mode(
            &format!(
                "<?{{ $/.pos < $/.target.chars and do {{ \
                 my \\mutsu-property-arg = ({arg}); \
                 my \\mutsu-property-char = $/.target.substr($/.pos, 1); \
                 {wanted} {accepts} }} }}> ."
            ),
            mode,
        )
    }

    /// The zero-width form, `<?:gc($g)>` / `<!:gc($g)>`. Both need a
    /// character to test, so the negation is the property's, not the
    /// assertion's.
    // Cost: O(n), n = the length of `test`.
    pub fn property_expression_assertion(
        &self,
        test: &str,
        negated: bool,
        mode: RegexParseMode,
    ) -> Option<RegexAtom> {
        let pattern = self.property_expression_pattern(test, negated, mode)?;
        Some(RegexAtom::Lookaround {
            pattern,
            negated: false,
            is_behind: false,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::property_with_expression;

    #[test]
    fn a_literal_argument_is_not_evaluated() {
        for test in [
            "Ll",
            "gc<Ll>",
            "gc<$g>",
            "gc(\"Ll\")",
            "gc('$g')",
            "Block(｢Basic Latin｣)",
            "Numeric_Value(0 ^..^ 1)",
            "name(/:s LATIN $x/)",
            "gc()",
        ] {
            assert_eq!(property_with_expression(test), None, "{test}");
        }
    }

    #[test]
    fn any_other_argument_is() {
        for (test, name, arg) in [
            ("gc($g)", "gc", "$g"),
            ("gc(\"$g\")", "gc", "\"$g\""),
            ("gc(\"L\" ~ \"l\")", "gc", "\"L\" ~ \"l\""),
            ("gc(/^L/)", "gc", "/^L/"),
            ("Numeric_Value(* > 4)", "Numeric_Value", "* > 4"),
        ] {
            assert_eq!(property_with_expression(test), Some((name, arg)));
        }
    }
}
