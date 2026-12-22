//! Extended names: an identifier with keyed colonpairs (`alt:sym<foo>`,
//! `a:x`, `a:x<3>:y`), which mutsu keeps as one flat string and rakudo as a
//! `RakuAST::Name` with `colonpairs` (#23068).
//!
//! The parser evaluates a parenthesized value (`a:x(1 + 2)` is `a:x<3>`), so
//! the tree of such a name comes from its written text instead, and the flat
//! name stays beside it in a hidden field for `lower`.

use super::view::{leaf_field, node_field, word_quote_with};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

/// The hidden field holding the flat name of a written one.
const FIELD: &str = "canonical-name";

/// Whether `field` is the hidden flat name of a `Name`.
// Cost: O(1).
pub(super) fn is_hidden(node: &RakuAstNode, field: &RakuAstField) -> bool {
    node.class == RakuAstClass::Name && field.name == Some(FIELD)
}

/// The keys that belong to a package or a type, not to a name: `Foo:ver<1>`
/// is spelled by the declaration's own fields, and `Int:D` is a type smiley.
fn is_type_key(key: &str) -> bool {
    matches!(key, "ver" | "auth" | "api" | "D" | "U" | "_")
}

/// One value of a flat name's colonpair.
enum Value<'a> {
    /// `:x`
    True,
    /// `:x<text>`, or `:x«text»` when `quotewords`. An empty `<>` is how the
    /// parser spells the value of `:x()`.
    Words { quotewords: bool, text: &'a str },
}

/// The first colonpair of `pairs`, which starts at its `:`, and the rest.
// Cost: O(n), n = length of the colonpair.
fn split_pair(pairs: &str) -> Option<(&str, Value<'_>, &str)> {
    let after = pairs.strip_prefix(':')?;
    let end = after.find([':', '<', '\u{AB}']).unwrap_or(after.len());
    let (key, rest) = after.split_at(end);
    if !crate::parser::is_raku_identifier(key) || is_type_key(key) {
        return None;
    }
    let (quotewords, inner, close) = if let Some(inner) = rest.strip_prefix('<') {
        (false, inner, '>')
    } else if let Some(inner) = rest.strip_prefix('\u{AB}') {
        (true, inner, '\u{BB}')
    } else {
        return Some((key, Value::True, rest));
    };
    let (text, rest) = inner.split_once(close)?;
    // `:sym«<foo>»`: angle brackets are plain text inside French quotes.
    let delimiter = |c: char| match quotewords {
        true => c == '\u{AB}',
        false => matches!(c, '<' | '\u{AB}' | '\u{BB}'),
    };
    let plain = !text.chars().any(|c| delimiter(c) || c == '\\')
        && (rest.is_empty() || rest.starts_with(':'));
    (plain && !(quotewords && text.is_empty())).then_some((
        key,
        Value::Words { quotewords, text },
        rest,
    ))
}

/// The `Name` rakudo builds for the flat extended name `name`. `None` for
/// any other spelling, which stays one identifier string.
// Cost: O(n), n = length of the name.
pub(super) fn view(name: &str) -> Option<RakuAstNode> {
    let mut rest = crate::parser::written_name_colonpairs(name)?;
    let stem = &name[..name.len() - rest.len()];
    let segments = super::name_parts::identifier_segments(stem);
    if !segments.clone().all(crate::parser::is_raku_identifier) {
        return None;
    }
    let mut pairs = Vec::new();
    while !rest.is_empty() {
        let (key, value, after) = split_pair(rest)?;
        pairs.push(Item::rakuast(Box::new(pair_node(key, value))));
        rest = after;
    }
    Some(super::name_parts::name_with_colonpairs(
        segments.map(super::name_parts::simple_part).collect(),
        pairs,
    ))
}

/// Whether `name` is neither qualified nor extended: a call of any other
/// name is a `Call::Name` even without parentheses (`M::foo 1`, `a:x<3> 4`,
/// measured on 2026.11).
// Cost: O(n), n = length of the name.
pub(super) fn is_plain(name: &str) -> bool {
    !crate::qualified::is_qualified_str(name) && view(name).is_none()
}

// Cost: O(n), n = length of the value's text.
fn pair_node(key: &str, value: Value<'_>) -> RakuAstNode {
    let key = Item::str(key.to_string());
    let node = |class, fields| RakuAstNode {
        origin: Default::default(),
        class,
        fields,
    };
    let value = match value {
        Value::True => return node(RakuAstClass::ColonPairTrue, vec![leaf_field(None, key)]),
        Value::Words { text: "", .. } => node(
            RakuAstClass::CircumfixParentheses,
            vec![node_field(None, node(RakuAstClass::SemiList, Vec::new()))],
        ),
        Value::Words { quotewords, text } => word_quote_with(quotewords, true, text),
    };
    node(
        RakuAstClass::ColonPairValue,
        vec![
            leaf_field(Some("key"), key),
            node_field(Some("value"), value),
        ],
    )
}

/// The `Name` of a routine declared as `written`, with its colonpairs as the
/// source spells them (`a:x(3)`).
// Cost: O(n), n = length of the written name.
pub(super) fn view_written(names: &NameScope, written: &str) -> Option<RakuAstNode> {
    let pairs = crate::parser::written_name_colonpairs(written)?;
    let stem = &written[..written.len() - pairs.len()];
    let mut node = view(&format!("{stem}:x"))?;
    let views = crate::parser::name_colonpair_exprs(pairs)?
        .iter()
        .map(|e| super::view::view_expr(names, e).map(|n| Item::rakuast(Box::new(n))))
        .collect::<Result<Vec<_>, _>>()
        .ok()?;
    let field = node
        .fields
        .iter_mut()
        .find(|f| f.name == Some("colonpairs"))?;
    field.value = RakuAstFieldValue::List(views);
    Some(node)
}

/// Keep the flat name `canonical` in `name`, whose colonpairs are written
/// another way.
// Cost: O(n), n = length of the name.
pub(super) fn keep_canonical(name: &mut RakuAstNode, canonical: &str) {
    name.fields
        .push(leaf_field(Some(FIELD), Item::str(canonical.to_string())));
}

/// The flat name of a `Name` that keeps one ([`keep_canonical`]).
// Cost: O(1).
pub(super) fn canonical(node: &RakuAstNode) -> Option<&str> {
    let field = node.fields.iter().find(|f| is_hidden(node, f))?;
    match &field.value {
        RakuAstFieldValue::Node(name) => name.as_str(),
        _ => None,
    }
}

/// The flat spelling of the keyed colonpairs of a `Name` (the inverse of
/// [`view`]): empty for a name without any, `None` when one has a value whose
/// text is not known here.
// Cost: O(n), n = size of the colonpairs.
pub(super) fn suffix(node: &RakuAstNode) -> Option<String> {
    let mut out = String::new();
    let Some(field) = node.fields.iter().find(|f| f.name == Some("colonpairs")) else {
        return Some(out);
    };
    let RakuAstFieldValue::List(pairs) = &field.value else {
        return None;
    };
    for pair in pairs {
        let ItemView::RakuAst(pair) = pair.view() else {
            return None;
        };
        out.push(':');
        match pair.class {
            RakuAstClass::ColonPairTrue => out.push_str(&super::infix_origins::leaf_text(pair)?),
            RakuAstClass::ColonPairValue => {
                let RakuAstFieldValue::Node(key) = &named(pair, "key")?.value else {
                    return None;
                };
                out.push_str(key.as_str()?);
                out.push_str(&value_text(super::infix_origins::child(pair, "value")?)?);
            }
            _ => return None,
        }
    }
    Some(out)
}

fn named<'a>(node: &'a RakuAstNode, name: &str) -> Option<&'a RakuAstField> {
    node.fields.iter().find(|f| f.name == Some(name))
}

/// The bracketed text of a colonpair value: a word quote, or a literal (or
/// nothing) in parentheses or square brackets.
// Cost: O(n), n = length of the text.
fn value_text(value: &RakuAstNode) -> Option<String> {
    use super::infix_origins::child_at;
    if value.class == RakuAstClass::QuotedString {
        let text = super::name_parts::quoted_text(value)?;
        let quotewords = named(value, "processors").is_some_and(|f| {
            matches!(&f.value, RakuAstFieldValue::List(processors)
                if processors.first().and_then(|p| p.as_str()) == Some("quotewords"))
        });
        return Some(match quotewords {
            true => format!("\u{AB}{text}\u{BB}"),
            false => format!("<{text}>"),
        });
    }
    if !matches!(
        value.class,
        RakuAstClass::CircumfixParentheses | RakuAstClass::CircumfixArrayComposer
    ) {
        return None;
    }
    let list = child_at(value, 0)?;
    let text = match list.fields.len() {
        0 => String::new(),
        1 => {
            let statement = child_at(list, 0)?;
            let literal = super::infix_origins::child(statement, "expression")?;
            match literal.class {
                RakuAstClass::QuotedString => super::name_parts::quoted_text(literal)?,
                RakuAstClass::IntLiteral => match &literal.fields.first()?.value {
                    RakuAstFieldValue::Node(value) => match value.view() {
                        ItemView::Int(i) => i.to_string(),
                        _ => return None,
                    },
                    _ => return None,
                },
                RakuAstClass::StrLiteral => super::infix_origins::leaf_text(literal)?,
                _ => return None,
            }
        }
        _ => return None,
    };
    Some(format!("<{text}>"))
}
