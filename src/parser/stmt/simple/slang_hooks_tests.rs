//! Tests of the hook prefilters read from a slang token's source.

use super::{alternation_first_chars, leading_literal, slang_hook_rule, slang_lexeme_rule};

#[test]
fn the_literal_after_regex_adverbs_is_the_prefix() {
    assert_eq!(
        leading_literal("'mold' <.end-keyword>", None),
        Some("mold".into())
    );
    assert_eq!(
        leading_literal(":ratchet 'aggsub'\n\t\t<.end-keyword>", None),
        Some("aggsub".into())
    );
    assert_eq!(
        leading_literal(":!s :ratchet \"x\"", None),
        Some("x".into())
    );
}

#[test]
fn a_leading_sym_is_the_candidates_own_symbol() {
    assert_eq!(
        leading_literal("<.sym><.kok> <longname>", Some("bnf-grammar")),
        Some("bnf-grammar".into())
    );
    assert_eq!(
        leading_literal(":ratchet <sym> <.ws>", Some("twice")),
        Some("twice".into())
    );
}

#[test]
fn a_leading_plain_group_starts_with_its_first_atom() {
    assert_eq!(
        leading_literal(
            "[ <sym> {} <.in-plug-class( 'for' )> ] <ptype-name-list>",
            Some("for")
        ),
        Some("for".into())
    );
    assert_eq!(leading_literal("[ 'a' | 'b' ] <x>", None), None);
}

#[test]
fn no_prefix_when_the_first_atom_is_not_a_plain_literal() {
    assert_eq!(leading_literal(":ratchet <.ws> 'a'", None), None);
    assert_eq!(leading_literal(":my $x = 1; 'a'", None), None);
    // A case-insensitive literal is not matched by `starts_with`.
    assert_eq!(leading_literal(":i 'abc'", None), None);
    assert_eq!(leading_literal("<sym> 'a'", None), None);
}

#[test]
fn a_top_level_alternation_has_no_single_prefix() {
    assert_eq!(leading_literal(":ratchet '->' | '<->' | 'λ'", None), None);
    // A `|` inside a quote or a bracket is no alternation of the token.
    assert_eq!(leading_literal("'a|b' <x>", None), Some("a|b".into()));
    assert_eq!(leading_literal("'a' [ 'b' | 'c' ]", None), Some("a".into()));
}

#[test]
fn an_alternation_of_literals_prefilters_on_first_characters() {
    assert_eq!(
        alternation_first_chars(":ratchet '->' | '<->' | 'λ' | '↔' "),
        Some(vec!['-', '<', 'λ', '↔'])
    );
    // Any other token is asked everywhere.
    assert_eq!(alternation_first_chars("'->' | <[λΛ]> <?before \\s>"), None);
}

#[test]
fn identifier_and_name_are_lexeme_tokens_of_their_own_category() {
    use crate::parser::stmt::simple::{SlangModes, apply_slang_rule_override};
    for rule in ["identifier", "name"] {
        assert!(slang_lexeme_rule(rule));
        assert_eq!(slang_hook_rule(rule), Some(rule));
    }
    // Neither is a mode flag any more: the recognized-override map refuses them.
    let mut modes = SlangModes::default();
    assert!(apply_slang_rule_override(&mut modes, "identifier").is_none());
    assert!(apply_slang_rule_override(&mut modes, "name").is_none());
}

#[test]
fn term_identifier_is_a_lexeme_token_of_its_own_category() {
    // Slang::Tuxic's bareword call answers only where it ends; it must not join
    // the `term` category, whose candidates build a node at every term.
    assert!(slang_lexeme_rule("term:sym<identifier>"));
    assert_eq!(
        slang_hook_rule("term:sym<identifier>"),
        Some("term-identifier")
    );
    assert_eq!(slang_hook_rule("term:sym<foo>"), Some("term"));
}
