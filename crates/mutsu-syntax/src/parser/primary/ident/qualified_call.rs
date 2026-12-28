//! What a package-qualified routine name takes as its first argument when the
//! parser has not seen the routine's declaration.
//!
//! In rakudo every name that is not a known term is a call that takes whatever
//! follows the whitespace after it. This parser may meet `Pkg::name` for a
//! package it has not loaded, where the name can be a routine or a constant, so
//! it reads the name as a call only when what follows cannot continue a term:
//! a glued prefix operator (`Base58::decode ~$/`), a statement prefix that
//! begins a term and is never an infix (`Pkg::run supply { ... }, x => 1`), or
//! a pointy block (`Pkg::each -> $x { ... }`).

use crate::parser::fat_arrow::FatArrow;

/// Whether `name` is a lowercase package-qualified name that is no value
/// term: with no declared type or enum value of that name, it names a routine.
// Cost: O(1) beyond the registry lookup.
pub(super) fn names_routine(name: &str, short_name: &str) -> bool {
    name.contains("::")
        && short_name.starts_with(|c: char| c.is_ascii_lowercase())
        && !crate::parser::stmt::simple::is_user_declared_value_term(name)
}

/// Whether `input` opens with a statement prefix that begins a term:
/// `supply { }`, `react { }`, `start { }`, `gather { }`, `do { }`, `try { }`,
/// `quietly { }`, `sink { }` or an anonymous `sub`. None of these words is an
/// infix operator or a statement modifier, so after a routine name they can
/// only open its first argument. A word that merely starts with one
/// (`do-it`, `trying`) or is a pair key (`do => 1`) is not a prefix.
// Cost: O(k), k = length of the leading word.
pub(super) fn starts_with_term_prefix(input: &str) -> bool {
    let end = input
        .find(|c: char| !(c.is_alphanumeric() || matches!(c, '_' | '-' | '\'')))
        .unwrap_or(input.len());
    if !matches!(
        &input[..end],
        "supply" | "react" | "start" | "gather" | "do" | "try" | "quietly" | "sink" | "sub"
    ) {
        return false;
    }
    let after = &input[end..];
    let spaced = after.trim_start();
    (spaced.len() < after.len() || after.starts_with('{') || after.starts_with('('))
        && !after.quotes_word_before()
        && !spaced.is_empty()
}

/// Whether `input` opens with a pointy block that the name before it takes
/// as an argument. In a control statement's header
/// (`for Pkg::list -> $x { ... }`) the block is the statement's.
// Cost: O(1).
pub(super) fn starts_with_pointy_block_arg(input: &str) -> bool {
    (input.starts_with("->") || input.starts_with("<->"))
        && !crate::parser::expr::precedence::brace_goal::block_is_the_statements()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_block_prefix_opens_an_argument() {
        for input in [
            "supply { emit 1 }, x => 2",
            "react { }",
            "start { 1 }",
            "gather { take 1 }",
            "do { 1 }",
            "try { 1 }",
            "try foo()",
            "quietly { 1 }",
            "sink { 1 }",
            "sub { 1 }",
            "sub ($x) { 1 }",
            "do{ 1 }",
        ] {
            assert!(starts_with_term_prefix(input), "{input}");
        }
    }

    #[test]
    fn other_words_do_not() {
        for input in [
            "do-it(), 2",
            "trying 1",
            "do => 1",
            "supply",
            "if 1 { 2 }",
            "for 1 { 2 }",
            "x 3",
            "eq 'a'",
            "",
        ] {
            assert!(!starts_with_term_prefix(input), "{input}");
        }
    }

    #[test]
    fn a_lowercase_qualified_name_is_a_routine() {
        assert!(names_routine("pkg::run", "run"));
        assert!(names_routine("Base58::decode", "decode"));
        assert!(!names_routine("app", "app"));
        assert!(!names_routine("IO::Path", "Path"));
    }
}
