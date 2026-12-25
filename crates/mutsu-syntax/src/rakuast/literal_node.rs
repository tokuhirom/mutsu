//! The RakuAST node of a literal the source spells: a number, a type name,
//! `True`/`False`, `Empty`, a complex or imaginary number, a version, `∅`.
//! The frontend builds them itself, so a parse with no interpreter linked
//! converts them too; the runtime's object model only sees host values and
//! the literals that need it (a regex, a `Uni`).

use super::item::Item;
use super::view::{leaf_field, name_from_identifier, node_field};
use super::{RakuAstClass, RakuAstNode};
use crate::ast::literal::Repr;
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{LitView, Literal};
use crate::scope::NameScope;

// Cost: O(1).
fn leaf(class: RakuAstClass, lit: &Literal) -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class,
        fields: vec![leaf_field(None, Item::Lit(lit.clone()))],
    }
}

/// Whether `text` can be a word of a `<...>` as it is.
// Cost: O(n), n = length of the text.
fn is_plain_word(text: &str) -> bool {
    !text.is_empty()
        && !text
            .chars()
            .any(|c| c.is_whitespace() || matches!(c, '\\' | '<' | '>' | '#'))
}

/// The node of the non-host literal `lit`, or `None` when it is not one of
/// the kinds this module spells.
// Cost: O(1), besides an imaginary part's or a type name's spelling.
pub(super) fn spelled(
    names: &NameScope,
    lit: &Literal,
) -> Option<Result<RakuAstNode, ParseFailure>> {
    let node = match lit.view() {
        LitView::Rat(..) | LitView::BigRat => leaf(RakuAstClass::RatLiteral, lit),
        // A type the parser resolved to its type object (`Any`) is the same
        // `Type::Simple` an unresolved bareword type (`Int`) renders as.
        LitView::Package(name) => {
            return Some(super::type_call::package_literal(names, &name.resolve()));
        }
        // `True`/`False` are enum values: `Term::Enum.from-identifier('True')`.
        LitView::Bool(b) => RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::TermEnum,
            fields: vec![leaf_field(
                None,
                Item::str(if b { "True" } else { "False" }.to_string()),
            )],
        },
        // The parser folds the term `Empty` to the empty Slip it denotes;
        // raku keeps the name.
        LitView::Slip { empty: true } => RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::TermName,
            fields: vec![node_field(None, name_from_identifier("Empty"))],
        },
        // `2i` / `3.5i`: the parser folds the imaginary literal to the
        // Complex value; rakudo keeps the number under a `Postfix("i")`.
        LitView::Complex(re, im)
            if re == 0.0
                && !re.is_sign_negative()
                && im.is_finite()
                && im >= 0.0
                && !im.is_sign_negative() =>
        {
            return Some(super::imaginary_literal::from_value(im));
        }
        // `<1+2i>`: a complex number written whole.
        LitView::Complex(..) => leaf(RakuAstClass::ComplexLiteral, lit),
        _ => match &lit.0 {
            // `v6.d`, `v1.2.3+`.
            Repr::Version(_) => leaf(RakuAstClass::VersionLiteral, lit),
            // `∅`
            Repr::EmptySet => RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::TermEmptySet,
                fields: Vec::new(),
            },
            // `q:v/12/`: only an allomorph written as a word (`<12>`) is one.
            Repr::Allomorph(text, _) if text.is_empty() => super::empty_val_quote(),
            Repr::Allomorph(text, _) if is_plain_word(text) => super::view::word_quote(text),
            _ => return None,
        },
    };
    Some(Ok(node))
}
