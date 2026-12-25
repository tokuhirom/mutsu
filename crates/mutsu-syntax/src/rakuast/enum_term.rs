//! `enum` declarations: the `Type::Enum` node in both directions.
//!
//! Rakudo has no variant-list grammar for an enum: the body is one term that
//! is evaluated at compile time, and `RakuAST::Type::Enum.term` keeps it as
//! written (a word quote, or a parenthesized expression). A base type
//! (`our Str enum E ...`) is the `of` field. Measured on rakudo 2026.09:
//!
//! ```text
//! our Str enum E «:A<a> b»  ->  Type::Enum(name, of => Type::Simple(Str),
//!                                 term => QuotedString(processors => <quotewords val>,
//!                                   segments => (QuoteWordsAtom(ColonPair::Value), StrLiteral(" b"))))
//! enum E (:20A, slip <B>)   ->  Type::Enum(name, term => Circumfix::Parentheses(...))
//! ```
//!
//! The parser decomposes a static body into `(name, value)` variants and keeps
//! any other parenthesized body as one computed (`__DYNAMIC__`) expression.
//! Lowering a parenthesized term reuses the parser's own decomposition
//! ([`enum_variants_from_body`]), so a round-tripped enum takes the same path
//! the parsed one did.

use super::lower::{list_field, lower_expr, named_child, positional_leaf, unsupported};
use super::view::{
    leaf_field, node_field, plain_infix, quoted_string, statement_expression, view_expr,
};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{EnumVariantForm, Expr};
use crate::parser::enum_variants_from_body;
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

type Variants = Vec<(String, Option<Expr>)>;

/// The name of the computed-body placeholder variant the parser emits.
const DYNAMIC: &str = "__DYNAMIC__";

/// The `term` of an enum declaration, from the parser's variants and the
/// spelling it recorded.
// Cost: O(v), v = variants.
pub(super) fn enum_term_node(
    names: &NameScope,
    variants: &[(String, Option<Expr>)],
    form: &EnumVariantForm,
) -> Result<RakuAstNode, ParseFailure> {
    match form {
        EnumVariantForm::Words => word_term(names, variants, "words"),
        EnumVariantForm::WrittenWords(raw) => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::QuotedString,
            fields: vec![
                RakuAstField {
                    name: Some("processors"),
                    value: RakuAstFieldValue::List(vec![
                        Item::str_from("words"),
                        Item::str_from("val"),
                    ]),
                },
                RakuAstField {
                    name: Some("segments"),
                    value: RakuAstFieldValue::List(vec![str_literal(raw.to_string())]),
                },
            ],
        }),
        EnumVariantForm::QuoteWords => word_term(names, variants, "quotewords"),
        EnumVariantForm::WrittenQuoteWords(text) => written_quote_words(names, text),
        EnumVariantForm::PairList => pair_list_term(names, variants),
        EnumVariantForm::WrittenPairs(forms) => written_pairs_term(names, variants, forms),
        EnumVariantForm::Lone(form) => match variants {
            [(name, value)] => Ok(parenthesized(written_pair(names, name, value, *form)?)),
            _ => Err(super::view::unsupported("a lone enum element")),
        },
        EnumVariantForm::Computed => match variants {
            [(name, Some(body))] if name == DYNAMIC => computed_term(names, body),
            _ => Err(super::view::unsupported("enum with a computed body")),
        },
    }
}

/// Give the `term` of the `Type::Enum` `node` the ranges of the text it was
/// written as: a parenthesized body is parsed again as a fragment and its
/// ranges copied over, a `<...>` word quote spans the brackets and its literal
/// the text between them. Anything else keeps no range: exact or absent.
// Cost: O(n), n = length of the declaration's source, plus the parse of a
// parenthesized body.
pub(super) fn term_origins(names: &NameScope, node: &mut RakuAstNode) {
    use super::infix_origins::{byte_range, with_child};
    let Some((from, to)) = byte_range(node) else {
        return;
    };
    let located = super::unit_source::with_text(crate::ast::SrcSpan::new(from, to), |text| {
        let at = text.find(['(', '<', '\u{ab}'])?;
        let term = text.get(at..)?.trim_end();
        let closed = (term.starts_with('(') && term.ends_with(')'))
            || (term.starts_with('<') && term.ends_with('>'))
            || (term.starts_with('\u{ab}') && term.ends_with('\u{bb}'));
        closed.then(|| (from + at, term.to_string()))
    });
    of_type(node, from, to);
    let Some((at, term_text)) = located else {
        return;
    };
    with_child(node, "term", |term| {
        if term.origin.0.is_some() {
            return;
        }
        match term.class {
            RakuAstClass::CircumfixParentheses => {
                super::fragment_origins::expression(names, term, &term_text, at);
                // The statement inside the parentheses spans their text.
                super::list_origins::circumfix(term);
            }
            // `« :a<x> b »` / `<< ... >>`: an interpolating word quote,
            // whose words and colonpairs are placed as a string's segments.
            RakuAstClass::QuotedString
                if term_text.starts_with('\u{ab}') || term_text.starts_with("<<") =>
            {
                super::origin::set_span(term, crate::ast::SrcSpan::new(at, at + term_text.len()));
                super::string_origins::interpolated(names, term);
            }
            RakuAstClass::QuotedString if term_text.starts_with('<') => {
                let inner = &term_text[1..term_text.len() - 1];
                super::origin::set_span(term, crate::ast::SrcSpan::new(at, at + term_text.len()));
                let literal_at = crate::ast::SrcSpan::new(at + 1, at + term_text.len() - 1);
                if let Some(RakuAstFieldValue::List(segments)) = term
                    .fields
                    .iter_mut()
                    .find(|f| f.name == Some("segments"))
                    .map(|f| &mut f.value)
                    && let [only] = segments.as_mut_slice()
                    && let ItemView::RakuAst(literal) = only.view()
                    && literal.class == RakuAstClass::StrLiteral
                    && super::infix_origins::leaf_text(literal).as_deref() == Some(inner)
                {
                    let mut literal = RakuAstNode::clone(literal);
                    super::origin::set_span(&mut literal, literal_at);
                    *only = Item::rakuast(Box::new(literal));
                }
            }
            _ => {}
        }
    });
}

/// `our Str enum Sel ...`: the `of` type, written as the word right before
/// `enum`, gets that word's range.
// Cost: O(n), n = length of the text before `enum`.
fn of_type(node: &mut RakuAstNode, from: usize, to: usize) {
    use super::infix_origins::{child, with_child};
    let Some(name) = child(node, "of")
        .filter(|ty| ty.class == RakuAstClass::TypeSimple && ty.origin.0.is_none())
        .and_then(|ty| super::infix_origins::child_at(ty, 0))
        .and_then(super::infix_origins::leaf_text)
    else {
        return;
    };
    let span = super::unit_source::with_text(crate::ast::SrcSpan::new(from, to), |text| {
        let head = text[..text.find(" enum")?].trim_end();
        let start = head.len().checked_sub(name.len())?;
        let before = &head[..start];
        (head.ends_with(name.as_str())
            && (before.is_empty() || before.ends_with(char::is_whitespace)))
        .then(|| crate::ast::SrcSpan::new(from + start, from + head.len()))
    });
    if let Some(span) = span {
        with_child(node, "of", |ty| {
            super::routine_origins::type_origin(ty, span)
        });
    }
}

/// A computed body is the parenthesized term itself.
fn computed_term(names: &NameScope, body: &Expr) -> Result<RakuAstNode, ParseFailure> {
    let node = view_expr(names, body)?;
    if node.class == RakuAstClass::CircumfixParentheses {
        return Ok(node);
    }
    Ok(parenthesized(node))
}

fn parenthesized(expr: RakuAstNode) -> RakuAstNode {
    let semilist = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::SemiList,
        fields: vec![node_field(None, statement_expression(expr))],
    };
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::CircumfixParentheses,
        fields: vec![node_field(None, semilist)],
    }
}

/// The unevaluated word-list term. `processors` is part of the RakuAST
/// contract: omitting it would turn `Red Green` into one enum member named
/// "Red Green" when the node is evaluated. A `«…»` body may hold colonpair
/// variants; each is a `QuoteWordsAtom` segment between the literal words.
fn word_term(
    names: &NameScope,
    variants: &[(String, Option<Expr>)],
    processor: &'static str,
) -> Result<RakuAstNode, ParseFailure> {
    let mut segments = Vec::new();
    let mut text = String::new();
    for (i, (name, value)) in variants.iter().enumerate() {
        if i > 0 {
            text.push(' ');
        }
        let Some(value) = value else {
            text.push_str(name);
            continue;
        };
        if processor != "quotewords" {
            return Err(super::view::unsupported(
                "word-quoted enum with explicit values",
            ));
        }
        if !text.is_empty() {
            segments.push(str_literal(std::mem::take(&mut text)));
        }
        let pair = RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::ColonPairValue,
            fields: vec![
                leaf_field(Some("key"), Item::str(name.clone())),
                node_field(Some("value"), view_expr(names, value)?),
            ],
        };
        segments.push(Item::rakuast(Box::new(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::QuoteWordsAtom,
            fields: vec![node_field(None, pair)],
        })));
    }
    if !text.is_empty() || segments.is_empty() {
        segments.push(str_literal(text));
    }
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::QuotedString,
        fields: vec![
            RakuAstField {
                name: Some("processors"),
                value: RakuAstFieldValue::List(vec![
                    Item::str(processor.to_string()),
                    Item::str("val".to_string()),
                ]),
            },
            RakuAstField {
                name: Some("segments"),
                value: RakuAstFieldValue::List(segments),
            },
        ],
    })
}

fn str_literal(text: String) -> Item {
    Item::rakuast(Box::new(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::StrLiteral,
        fields: vec![leaf_field(None, Item::str(text))],
    }))
}

/// The parenthesized pair-list term.
fn pair_list_term(
    names: &NameScope,
    variants: &[(String, Option<Expr>)],
) -> Result<RakuAstNode, ParseFailure> {
    if variants.is_empty() {
        return Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::CircumfixParentheses,
            fields: vec![node_field(
                None,
                RakuAstNode {
                    origin: Default::default(),
                    class: RakuAstClass::SemiList,
                    fields: Vec::new(),
                },
            )],
        });
    }
    let operands = variants
        .iter()
        .map(|(name, value)| {
            let value = match value {
                Some(value) => view_expr(names, value)?,
                // A bare `'name'` element: the parser keeps no value for it.
                None => {
                    return Ok(Item::rakuast(Box::new(quoted_string(Item::str(
                        name.clone(),
                    )))));
                }
            };
            Ok(Item::rakuast(Box::new(RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::FatArrow,
                fields: vec![
                    leaf_field(Some("key"), Item::str(name.clone())),
                    node_field(Some("value"), value),
                ],
            })))
        })
        .collect::<Result<Vec<_>, ParseFailure>>()?;
    let list = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::ApplyListInfix,
        fields: vec![
            node_field(Some("infix"), plain_infix(",")),
            RakuAstField {
                name: Some("operands"),
                value: RakuAstFieldValue::List(operands),
            },
        ],
    };
    Ok(parenthesized(list))
}

/// The term of a `<< >>` / `« »` body, read again from its written text so
/// the spacing and the colonpair atoms are the ones the source had.
// Cost: O(n), n = length of the text.
fn written_quote_words(names: &NameScope, text: &str) -> Result<RakuAstNode, ParseFailure> {
    let expr = crate::parser::term_expr(text)
        .ok_or_else(|| super::view::unsupported("an enum's quote-words body"))?;
    view_expr(names, &expr)
}

/// The parenthesized term of a pair list that keeps a colonpair spelling: each
/// variant is viewed as the pair form it was written in.
// Cost: O(v), v = variants.
fn written_pairs_term(
    names: &NameScope,
    variants: &[(String, Option<Expr>)],
    forms: &[crate::ast::BinaryForm],
) -> Result<RakuAstNode, ParseFailure> {
    let operands = variants
        .iter()
        .zip(forms)
        .map(|((name, value), form)| {
            written_pair(names, name, value, *form).map(|n| Item::rakuast(Box::new(n)))
        })
        .collect::<Result<Vec<_>, _>>()?;
    let list = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::ApplyListInfix,
        fields: vec![
            node_field(Some("infix"), plain_infix(",")),
            RakuAstField {
                name: Some("operands"),
                value: RakuAstFieldValue::List(operands),
            },
        ],
    };
    Ok(parenthesized(list))
}

/// One element of a parenthesized body as written: a bare `'name'`, or the
/// pair in its `form` (`a => 3`, `:a(3)`, `:a`).
// Cost: O(n), n = size of the value's view.
fn written_pair(
    names: &NameScope,
    name: &str,
    value: &Option<Expr>,
    form: crate::ast::BinaryForm,
) -> Result<RakuAstNode, ParseFailure> {
    let value = match (value, form) {
        (None, crate::ast::BinaryForm::Infix) => {
            return Ok(quoted_string(Item::str(name.to_string())));
        }
        (Some(value), _) => value.clone(),
        (None, _) => Expr::Literal(crate::ast::Literal::TRUE),
    };
    let pair = Expr::Binary {
        left: Box::new(Expr::Literal(crate::ast::Literal::str(name.to_string()))),
        op: crate::token_kind::TokenKind::FatArrow,
        right: Box::new(value),
        form,
    };
    view_expr(names, &pair)
}

/// The variants and spelling of an enum's `term` (the lowering direction).
// Cost: O(v), v = variants.
pub(super) fn lower_enum_term(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<(Variants, EnumVariantForm), ParseFailure> {
    let term = named_child(node, "term")?;
    match term.class {
        RakuAstClass::QuotedString => lower_word_term(names, term),
        RakuAstClass::CircumfixParentheses => {
            let body = lower_expr(names, term)?;
            Ok(match enum_variants_from_body(&body) {
                Some(variants) => (variants, EnumVariantForm::PairList),
                None => (
                    vec![(DYNAMIC.to_string(), Some(body))],
                    EnumVariantForm::Computed,
                ),
            })
        }
        _ => Err(unsupported(node)),
    }
}

fn lower_word_term(
    names: &NameScope,
    term: &RakuAstNode,
) -> Result<(Variants, EnumVariantForm), ParseFailure> {
    let processors = list_field(term, "processors")?;
    let processor_names: Vec<_> = processors.iter().filter_map(|p| p.as_str()).collect();
    let form = match processor_names.as_slice() {
        ["words", "val"] => EnumVariantForm::Words,
        ["quotewords", "val"] => EnumVariantForm::QuoteWords,
        _ => return Err(unsupported(term)),
    };
    let mut variants = Vec::new();
    let mut written = None;
    for segment in list_field(term, "segments")? {
        let ItemView::RakuAst(segment) = segment.view() else {
            return Err(unsupported(term));
        };
        match segment.class {
            RakuAstClass::StrLiteral => {
                let text = positional_leaf(segment)?;
                let ItemView::Str(text) = text.view() else {
                    return Err(unsupported(term));
                };
                if variants.is_empty() {
                    written = Some(text.to_string());
                }
                variants.extend(text.split_whitespace().map(|name| (name.to_string(), None)));
            }
            RakuAstClass::QuoteWordsAtom if form == EnumVariantForm::QuoteWords => {
                variants.push(lower_atom_pair(names, term, segment)?);
            }
            _ => return Err(unsupported(term)),
        }
    }
    if let (EnumVariantForm::Words, Some(text)) = (&form, written) {
        let mut words = variants.iter().map(|(name, _): &(String, _)| name.as_str());
        if !text.split(' ').eq(&mut words) {
            return Ok((variants, EnumVariantForm::WrittenWords(text.into())));
        }
    }
    Ok((variants, form))
}

/// A `:key(value)` / `:key` / `:!key` colonpair word of a `«…»` body.
fn lower_atom_pair(
    names: &NameScope,
    term: &RakuAstNode,
    atom: &RakuAstNode,
) -> Result<(String, Option<Expr>), ParseFailure> {
    let [field] = atom.fields.as_slice() else {
        return Err(unsupported(term));
    };
    let pair = super::lower::child_node(&field.value)?;
    match pair.class {
        RakuAstClass::ColonPairValue => {
            let key = super::lower::leaf_str(pair, "key")?;
            let value = lower_expr(names, named_child(pair, "value")?)?;
            Ok((key, Some(value)))
        }
        RakuAstClass::ColonPairTrue | RakuAstClass::ColonPairFalse => {
            match positional_leaf(pair)?.view() {
                ItemView::Str(key) => {
                    let value = if pair.class == RakuAstClass::ColonPairTrue {
                        crate::ast::Literal::TRUE
                    } else {
                        crate::ast::Literal::FALSE
                    };
                    Ok((key.to_string(), Some(Expr::Literal(value))))
                }
                _ => Err(unsupported(term)),
            }
        }
        _ => Err(unsupported(term)),
    }
}
