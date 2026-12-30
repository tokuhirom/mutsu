//! The leading-word gating of the statement dispatcher (`GatedParser`).

use super::*;

/// Statement heads led by words no gated parser lists, a few that are gated
/// keywords of other parsers, and heads that start with a sigil.
const OTHER_HEADS: &[&str] = &[
    "$x = 1;",
    "@a.push(2);",
    "%h<a> = 1;",
    "$x.say for 1..2;",
    "@a = 1, 2;",
    "%h := { };",
    "$*OUT.say(1);",
    "@$x;",
    "$ = 1;",
    "foo(1);",
    "my $y = 2;",
    "sub f { }",
    "say 1;",
    "if 1 { }",
    "{ 1 }",
    "x: for 1..2 { }",
    "has $.a;",
    "123;",
    "unitx;",
    "use-it;",
];

#[test]
fn a_gated_parser_fails_softly_on_another_leading_word() {
    for &(parser, leads) in STMT_PARSERS {
        for head in OTHER_HEADS {
            // What `statement` does not try must have nothing to say.
            if !skips_parser(head, statement_lead_word(head), leads) {
                continue;
            }
            let result = parser(head);
            assert!(
                result.is_err(),
                "a parser gated on {leads:?} matched {head:?}"
            );
            if let Err(err) = result {
                assert!(!err.is_fatal(), "{leads:?} on {head:?}: {err}");
            }
        }
    }
}

/// The error the dispatcher reported before the gating: every parser tried in
/// order, then the expression statement.
fn ungated_statement_error(input: &str) -> String {
    let input_len = input.len();
    let mut best_error = BestError::default();
    for &(parser, _) in STMT_PARSERS {
        match parser(input) {
            Ok(_) => return "matched".to_string(),
            Err(err) if err.is_fatal() => return err.to_string(),
            Err(err) => best_error.offer(err, input_len),
        }
    }
    match simple::expr_stmt(input) {
        Ok(_) => "matched".to_string(),
        Err(err) if err.is_fatal() => err.to_string(),
        Err(err) => {
            best_error.offer(err, input_len);
            best_error
                .into_error()
                .unwrap_or_else(|| PError::expected_at("statement", input))
                .to_string()
        }
    }
}

#[test]
fn a_failing_statement_reports_the_ungated_error() {
    // `class ;` and `if` are not here: `malformed_declarator` and
    // `lone_keyword` refuse them before any statement parser is tried.
    for input in [") 1;", "] x", "say )", "$x = ;", "@ ;", "my ;", "class A"] {
        let expected = ungated_statement_error(input);
        let got = match statement(input) {
            Ok(_) => "matched".to_string(),
            Err(err) => err.to_string(),
        };
        assert_eq!(got, expected, "{input:?}");
    }
}

#[test]
fn the_lead_word_is_what_keyword_delimits() {
    assert_eq!(statement_lead_word("say 1"), Some("say"));
    assert_eq!(statement_lead_word("take-rw $x"), Some("take-rw"));
    assert_eq!(statement_lead_word("$x"), Some(""));
    assert_eq!(statement_lead_word("if(1)"), Some("if"));
    for (kw, input) in [
        ("say", "say 1"),
        ("if", "if(1)"),
        ("use", "use-it"),
        ("has", "has$x"),
    ] {
        let lead = statement_lead_word(input).unwrap_or_default();
        assert_eq!(
            keyword(kw, input).is_some(),
            lead == kw,
            "{kw:?} on {input:?}"
        );
    }
}
