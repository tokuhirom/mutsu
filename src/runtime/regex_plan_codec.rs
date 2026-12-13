//! The stored form of a regex plan (ADR-17640 §2.3).
//!
//! A plan (`RegexPattern`) is plain data and is encoded by its serde derive,
//! with bincode's standard configuration, as the AST entry is. The exceptions
//! live next to the types (`regex_syntax::types`): runtime caches and a named
//! atom's memoized spec start empty on decode, a code body's cache id is
//! minted again, and a scoped capture-isolated group refuses to encode, so a
//! plan holding one is never stored. `Symbol`s follow the entry's string
//! table when the precomp codec is active, and their text otherwise.

use crate::runtime::RegexPattern;

/// `plan`'s stored bytes, or `None` for a plan that cannot be stored.
// Cost: O(n), n = size of the plan.
pub(crate) fn encode_plan(plan: &RegexPattern) -> Option<Vec<u8>> {
    bincode::serde::encode_to_vec(plan, bincode::config::standard()).ok()
}

/// A plan written by [`encode_plan`]; `None` for damaged bytes.
// Cost: O(n), n = size of the encoding.
pub(crate) fn decode_plan(bytes: &[u8]) -> Option<RegexPattern> {
    bincode::serde::decode_from_slice(bytes, crate::precomp::decode_config())
        .ok()
        .map(|(plan, _)| plan)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::runtime::regex_parse::RegexParseMode;
    use crate::runtime::regex_parser::RegexParser;

    fn parse(source: &str) -> RegexPattern {
        RegexParser::new(None)
            .parse_regex_with_mode(source, RegexParseMode::Validate)
            .unwrap_or_else(|| panic!("{source:?} parses"))
    }

    /// Encoding a decoded plan gives the same bytes: nothing the plan holds is
    /// lost or changed on the way through (the comparison §2.3's verify mode
    /// makes between a stored plan and a fresh parse).
    #[test]
    fn plans_survive_a_round_trip() {
        for source in [
            "abc",
            ":ratchet <word>+ % <sep>",
            ":i ^ [ foo | bar ]* $",
            "<[a..z] + [_]>+ \\d ** 2..4",
            "<+alpha -[x]> <!before \\s> (\\w+) $<n>=[\\d+]",
            "'lit' \"q\" <?wb> << >> ^^ $$",
            "a ~ b c",
            "x <at(3)> <~~>",
            "[a || b] && \\N",
            "<.ws> <foo(1, 2)> <name=other>",
        ] {
            let plan = parse(source);
            let bytes = encode_plan(&plan).unwrap_or_else(|| panic!("{source:?} encodes"));
            let decoded = decode_plan(&bytes).unwrap_or_else(|| panic!("{source:?} decodes"));
            assert_eq!(
                encode_plan(&decoded).as_deref(),
                Some(bytes.as_slice()),
                "{source:?} re-encodes to the same bytes"
            );
            assert_eq!(decoded.tokens.len(), plan.tokens.len(), "{source:?}");
        }
    }

    #[test]
    fn damaged_bytes_do_not_decode() {
        let bytes = encode_plan(&parse("<[a..z]>+ foo")).unwrap();
        assert!(decode_plan(&bytes[..bytes.len() / 2]).is_none());
    }
}
