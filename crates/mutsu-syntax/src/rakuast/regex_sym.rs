//! `<name:sym<text>>` regex assertions (RakuAST ↔ the subrule's arguments).
//!
//! mutsu's regex parser reads the `:sym<text>` adverb of `<value:sym<number>>`
//! as one subrule argument, `sym<number>` (an angle `Index` of the bareword
//! `sym`). Rakudo keeps it on the assertion's name instead:
//! `Assertion::Named(name => Name.from-identifier("value", colonpairs =>
//! (ColonPair::Value(key => "sym", value => QuotedString<words val>("number")),)))`
//! with no `args` (measured on 2026.09). This module maps between the two.

use super::lower::{
    leaf_str, list_field, named_child, positional_leaf, rakuast_node_of, unsupported,
};
use super::view::{leaf_field, node_field, word_quote};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, IndexSpelling};
use crate::rakuast::Item;
use crate::regex_tree::SubruleArgs;

/// The `colonpairs` field of the assertion name for arguments that are exactly
/// one `sym<text>` adverb, or `None` for any other arguments.
// Cost: O(k), k = length of the adverb text.
pub(super) fn name_colonpairs(args: &SubruleArgs) -> Option<RakuAstField> {
    let text = args.sym_adverb()?;
    let pair = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::ColonPairValue,
        fields: vec![
            leaf_field(Some("key"), Item::str("sym".to_string())),
            node_field(Some("value"), word_quote(&text)),
        ],
    };
    Some(RakuAstField {
        name: Some("colonpairs"),
        value: RakuAstFieldValue::List(vec![Item::rakuast(Box::new(pair))]),
    })
}

/// The arguments a name's `sym<text>` colonpair stands for, or `None` for a
/// name without colonpairs. The inverse of [`name_colonpairs`].
// Cost: O(k), k = length of the adverb text.
pub(super) fn args_from_name(name: &RakuAstNode) -> Result<Option<SubruleArgs>, ParseFailure> {
    if !name.fields.iter().any(|f| f.name == Some("colonpairs"))
        || colonpair_suffix(name)?.is_some()
    {
        return Ok(None);
    }
    let [pair] = list_field(name, "colonpairs")? else {
        return Err(unsupported(name));
    };
    let (key, text) = key_and_text(name, pair)?;
    let text = text.ok_or_else(|| unsupported(name))?;
    Ok(Some(SubruleArgs {
        source: Some(format!("{key}<{text}>")),
        args: vec![Expr::Index {
            target: Box::new(Expr::BareWord(key)),
            index: Box::new(Expr::Literal(crate::ast::Literal::str(text))),
            is_positional: false,
            spelling: IndexSpelling::Angle,
        }],
        literal_hash_indices: vec![false],
        colonpair_values: vec![false],
        colonpair_variables: vec![false],
        colonpair_trues: vec![false],
        colonpair_falses: vec![false],
    }))
}

/// The key of one colonpair of `name`, and the text of its value if it is not a
/// bare `:key`.
// Cost: O(k), k = length of the pair.
fn key_and_text(name: &RakuAstNode, pair: &Item) -> Result<(String, Option<String>), ParseFailure> {
    let pair = rakuast_node_of(pair).ok_or_else(|| unsupported(name))?;
    match pair.class {
        RakuAstClass::ColonPairTrue => Ok((positional_leaf(pair)?.to_string_value(), None)),
        RakuAstClass::ColonPairValue => {
            let quote = named_child(pair, "value")?;
            let [segment] = list_field(quote, "segments")? else {
                return Err(unsupported(name));
            };
            let segment = rakuast_node_of(segment).ok_or_else(|| unsupported(name))?;
            if segment.class != RakuAstClass::StrLiteral {
                return Err(unsupported(name));
            }
            let text = positional_leaf(segment)?.to_string_value();
            Ok((leaf_str(pair, "key")?, Some(text)))
        }
        _ => Err(unsupported(name)),
    }
}

/// `<statement:if>`, `<x:foo<b>("c")>`: a name extended by colonpairs, as
/// Raku's `deflongname` reads it (`Name(Simple("statement"), colonpairs =>
/// (ColonPair::True("if"),))`). mutsu's regex tree keeps the whole name, but
/// for a lone `:sym<word>`; this is the base name and the `colonpairs` field.
// Cost: O(n), n = length of the name.
pub(super) fn split_colonpairs(name: &str) -> Option<(&str, RakuAstField)> {
    let (base, pairs) = crate::regex_named_lookup::split_name_colonpairs(name)?;
    let pairs = pairs
        .iter()
        .map(|pair| {
            let key = Item::str(pair.key.to_string());
            let (class, fields) = match pair.value {
                None => (RakuAstClass::ColonPairTrue, vec![leaf_field(None, key)]),
                Some(text) => (
                    RakuAstClass::ColonPairValue,
                    vec![
                        leaf_field(Some("key"), key),
                        node_field(Some("value"), word_quote(text)),
                    ],
                ),
            };
            Item::rakuast(Box::new(RakuAstNode {
                origin: Default::default(),
                class,
                fields,
            }))
        })
        .collect();
    let field = RakuAstField {
        name: Some("colonpairs"),
        value: RakuAstFieldValue::List(pairs),
    };
    Some((base, field))
}

/// The text of a name's colonpairs (the inverse of [`split_colonpairs`]), or
/// `None` when it has none or only the `:sym<word>` of [`args_from_name`].
// Cost: O(k), k = length of the colonpairs.
pub(super) fn colonpair_suffix(name: &RakuAstNode) -> Result<Option<String>, ParseFailure> {
    if !name.fields.iter().any(|f| f.name == Some("colonpairs")) {
        return Ok(None);
    }
    let pairs = list_field(name, "colonpairs")?;
    let mut suffix = String::new();
    for pair in pairs {
        let (key, text) = key_and_text(name, pair)?;
        let pair = crate::regex_named_lookup::NameColonpair {
            key: &key,
            value: text.as_deref(),
        };
        if pairs.len() == 1 && pair.is_sym_word() {
            return Ok(None);
        }
        suffix.push(':');
        suffix.push_str(&key);
        if let Some(text) = &text {
            suffix.push_str(&crate::regex_named_lookup::quoted_sym_adverb(text));
        }
    }
    Ok(Some(suffix))
}
