//! Where an error about a signature points (#24575). The checks run on the
//! parameters once all are read, which hold no positions, so the source of the
//! signature is searched when there is an error.

use crate::parser::helpers::skip_balanced_parens;
use crate::parser::parse_result::PError;

/// The source of a pointy block's signature: what follows its arrow.
// Cost: O(w), w = the whitespace around the arrow.
pub(in crate::parser) fn after_arrow(input: &str) -> &str {
    let input = input.trim_start();
    input
        .strip_prefix("->")
        .or_else(|| input.strip_prefix("<->"))
        .unwrap_or(input)
        .trim_start()
}

/// The source of parameter `index`, counted from 0, of `signature`, which
/// starts at its first parameter. `None` when the signature has fewer.
// Cost: O(s), s = length of the signature.
pub(super) fn parameter_at(signature: &str, index: usize) -> Option<&str> {
    let mut rest = signature;
    let mut left = index;
    while left > 0 {
        let next = rest.find([',', '(', '[', '{', '"', '\'', ')', ']', ';', ':', '#'])?;
        let at = &rest[next..];
        rest = match at.chars().next()? {
            '(' => match skip_balanced_parens(at) {
                after if after.len() < at.len() => after,
                _ => return None,
            },
            ',' => {
                left -= 1;
                at[1..].trim_start()
            }
            // `Invocant: $first`; `:$named` and `Foo::Bar` hold no separator.
            ':' => &at[1..],
            // What else may hold a comma, or ends the signature.
            _ => return None,
        };
    }
    (!rest.is_empty()).then_some(rest)
}

/// `err`, the refusal of [`super::check_duplicate_params`], with its place in
/// `signature`: behind the second parameter of the name, or ahead of all
/// parameters for a named parameter's key that clashes.
// Cost: O(s), s = length of the signature.
pub(in crate::parser) fn place_repeated(err: PError, signature: &str) -> PError {
    let Some(exception) = &err.exception else {
        return err;
    };
    let Some(symbol) = exception.attr_str("symbol").map(str::to_string) else {
        return err.or_at(signature);
    };
    // A repeated type capture is refused where the signature starts.
    let is_variable = symbol.starts_with(['$', '@', '%', '&']);
    if !is_variable && signature.contains(&format!("::{symbol}")) {
        return err.or_at(signature);
    }
    let name_char = |c: char| c.is_alphanumeric() || matches!(c, '_' | '-' | '\'');
    let second = signature
        .match_indices(&symbol)
        .map(|(at, _)| (at, &signature[at + symbol.len()..]))
        .filter(|(at, after)| {
            !after.starts_with(name_char) && (is_variable || !signature[..*at].ends_with(name_char))
        })
        .nth(1);
    match second {
        Some((_, after)) => err.or_at(after),
        None => err,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_parameter_is_found_by_its_index() {
        let signature = "Int $a, @b (Int $c, $d), :$e = 3) { }";
        assert_eq!(parameter_at(signature, 0), Some(signature));
        assert_eq!(parameter_at(signature, 2), Some(":$e = 3) { }"));
        assert_eq!(parameter_at(signature, 3), None);
        assert_eq!(after_arrow(" -> $a { }"), "$a { }");
    }
}
