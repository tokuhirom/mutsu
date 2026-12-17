//! The builders and queries of `RakuAST::Doc::Paragraph` and
//! `RakuAST::Doc::Markup` that the accessors do not cover, as rakudo 2026.09
//! has them (`src/Raku/ast/doc.rakumod`), each measured against it:
//!
//! - `Paragraph.from-string($text)` is a class method that answers the text
//!   itself; `leading-whitespace` is the run of whitespace at the start of the
//!   first atom (`""` when that atom is not text or there is none).
//! - `Paragraph.add-atom($atom)` and `Markup.add-atom($atom)` append in place
//!   and answer the atom; `Markup.add-meta($item)` does the same for the meta.
//! - `Markup.set-atoms(@atoms)` / `set-meta(@meta)` replace the list (a lone
//!   value is a list of one), `set-opener($text)` / `set-closer($text)` replace
//!   the delimiter (it must be a `Str`); all answer `Nil`.
//! - `Markup.flatten` is the text between the delimiters (the atoms, nested
//!   codes spelled out, then the meta).

use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode, origin};
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::{Item, ItemView};
use crate::value::ItemValueExt;

fn only(node: &RakuAstNode, class: RakuAstClass, method: &str) -> Result<(), ParseFailure> {
    if node.class == class {
        Ok(())
    } else {
        Err(ParseFailure::new(format!(
            "{method} is only available on {}",
            class.printed_name()
        )))
    }
}

/// `Paragraph.from-string($text)`.
// Cost: O(1).
pub(crate) fn from_string(args: &[Item]) -> Result<Item, ParseFailure> {
    match args {
        [text] if let Some(text) = text.as_str() => paragraph_from_text(text),
        [other] => Err(ParseFailure::new(format!(
            "X::TypeCheck::Binding::Parameter: Type check failed in binding to parameter \
             '$text'; expected Str but got {}",
            other.type_name()
        ))),
        _ => Err(ParseFailure::new(format!(
            "Too few positionals passed; expected 2 arguments but got {}",
            args.len() + 1
        ))),
    }
}

/// The `Doc::Paragraph` of `text` with its formatting codes, or the text
/// itself when it holds none (rakudo's `Paragraph.from-string`). A code
/// whose closer never comes dies as on rakudo (#19040).
// Cost: O(n), n = length of the text.
pub(crate) fn paragraph_from_text(text: &str) -> Result<Item, ParseFailure> {
    match super::pod_blocks::cell_paragraph(text) {
        Ok(Some(node)) => Ok(Item::rakuast(Box::new(node))),
        Ok(None) => Ok(Item::str(text.to_string())),
        // A code whose closer never comes dies as on rakudo (#19040).
        Err(why) => Err(ParseFailure::new(why.message())),
    }
}

/// `Paragraph.leading-whitespace`.
// Cost: O(w), w = the leading whitespace.
pub(crate) fn leading_whitespace(node: &RakuAstNode) -> Item {
    let first = node
        .fields
        .iter()
        .find(|f| f.name.is_none() && !origin::is_origin(f));
    let text = match first.map(|f| &f.value) {
        Some(RakuAstFieldValue::Node(v)) => match v.view() {
            ItemView::Str(s) => s.to_string(),
            _ => String::new(),
        },
        _ => String::new(),
    };
    let end = text
        .char_indices()
        .find(|(_, c)| !c.is_whitespace())
        .map_or(text.len(), |(i, _)| i);
    Item::str(text[..end].to_string())
}

/// `Paragraph.add-atom($atom)`.
// Cost: O(1) amortized.
pub(crate) fn paragraph_add_atom(
    node: &mut RakuAstNode,
    atom: &Item,
) -> Result<Item, ParseFailure> {
    only(node, RakuAstClass::DocParagraph, "add-atom")?;
    node.fields.push(RakuAstField {
        name: None,
        value: RakuAstFieldValue::Node(atom.clone()),
    });
    Ok(atom.clone())
}

// Cost: O(f), f = fields of the node.
fn list_mut<'a>(node: &'a mut RakuAstNode, name: &'static str) -> &'a mut Vec<Item> {
    let at = node
        .fields
        .iter()
        .position(|f| f.name == Some(name) && matches!(f.value, RakuAstFieldValue::List(_)))
        .unwrap_or_else(|| {
            node.fields.push(RakuAstField {
                name: Some(name),
                value: RakuAstFieldValue::List(Vec::new()),
            });
            node.fields.len() - 1
        });
    match &mut node.fields[at].value {
        RakuAstFieldValue::List(items) => items,
        _ => unreachable!("the field was just made a list"),
    }
}

/// A list argument as its items; a lone value is a list of one.
fn items_of(value: &Item) -> Vec<Item> {
    value
        .as_list_items()
        .map_or_else(|| vec![value.clone()], std::borrow::Cow::into_owned)
}

/// `Markup.add-atom($atom)` / `Markup.add-meta($item)`.
// Cost: O(f), f = fields of the node.
pub(crate) fn markup_add(
    node: &mut RakuAstNode,
    field: &'static str,
    item: &Item,
) -> Result<Item, ParseFailure> {
    only(node, RakuAstClass::DocMarkup, "add-atom/add-meta")?;
    list_mut(node, field).push(item.clone());
    Ok(item.clone())
}

/// `Markup.set-atoms(@atoms)` / `Markup.set-meta(@meta)`.
// Cost: O(f + n), f = fields of the node, n = items given.
pub(crate) fn markup_set_list(
    node: &mut RakuAstNode,
    field: &'static str,
    value: &Item,
) -> Result<Item, ParseFailure> {
    only(node, RakuAstClass::DocMarkup, "set-atoms/set-meta")?;
    *list_mut(node, field) = items_of(value);
    Ok(Item::NIL)
}

/// `Markup.set-opener($text)` / `Markup.set-closer($text)`.
// Cost: O(f), f = fields of the node.
pub(crate) fn markup_set_delimiter(
    node: &mut RakuAstNode,
    field: &'static str,
    text: &Item,
) -> Result<Item, ParseFailure> {
    only(node, RakuAstClass::DocMarkup, "set-opener/set-closer")?;
    if !matches!(text.view(), ItemView::Str(_)) {
        return Err(ParseFailure::new(format!(
            "This type cannot unbox to a native string: P6opaque, {}",
            crate::value::type_name::unbox_debug_name(&text.to_value())
        )));
    }
    let value = RakuAstFieldValue::Node(text.clone());
    match node.fields.iter_mut().find(|f| f.name == Some(field)) {
        Some(slot) => slot.value = value,
        None => node.fields.push(RakuAstField {
            name: Some(field),
            value,
        }),
    }
    Ok(Item::NIL)
}

/// `Markup.flatten`.
// Cost: O(n), n = size of the code.
pub(crate) fn flatten(node: &RakuAstNode) -> Item {
    Item::str(super::doc_str::markup_inner(node))
}

fn str_field(node: &RakuAstNode, name: &str) -> Option<String> {
    node.fields.iter().find_map(|f| match (&f.name, &f.value) {
        (Some(n), RakuAstFieldValue::Node(v)) if *n == name => match v.view() {
            ItemView::Str(s) => Some(s.to_string()),
            _ => None,
        },
        _ => None,
    })
}

/// The letters whose `check-meta` ends in a check of their own (rakudo's
/// `A`lias, `D`efinition, `E`ntity, `F`ootnote, `L`ink, `M`odule, `P`laceholder
/// and inde`X` handlers) and so answers `Any`; every other letter answers
/// `Empty`.
const META_CHECKED: &str = "ADEFLMPX";

/// `Doc::Markup.check-meta`: the report problems rakudo adds at compile time
/// do not exist for a hand-built node, so the node is left alone and only the
/// answer is rakudo's (measured over A-Z, `a` and the empty letter).
// Cost: O(f), f = fields of the node.
pub(crate) fn check_meta(node: &RakuAstNode) -> Item {
    let letter = str_field(node, "letter").unwrap_or_default();
    match letter.chars().next() {
        Some(c) if letter.len() == 1 && META_CHECKED.contains(c) => Item::NIL,
        _ => Item::from(crate::ast::Literal::empty_slip()),
    }
}
