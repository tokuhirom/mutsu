//! The contents of a Pod paragraph: its texts and `Pod::FormattingCode`s, a
//! port of the markup half of rakudo's `RakuAST::LegacyPodify`.

use super::io_pod::{Allowed, instance, leaf_str, list, push_joined, sanitize, text_of};
use super::*;
use crate::rakuast::{Item, ItemView, RakuAstNode};

/// Rakudo's `!contentify`: the podified atoms, neighbouring texts joined.
// Cost: O(n), n = size of the atoms.
fn contentify(atoms: &[Item], allowed: &Allowed, keep_leading: bool) -> Vec<Value> {
    let mut out = Vec::with_capacity(atoms.len());
    for atom in atoms {
        push_joined(
            &mut out,
            match atom.view() {
                ItemView::RakuAst(markup) => podify_markup(markup, allowed),
                _ => {
                    let text = atom.as_str().unwrap_or_default().replace('\n', " ");
                    Value::str(sanitize(&text, false))
                }
            },
        );
    }
    if !keep_leading
        && let Some(first) = out.first_mut()
        && let Some(text) = first.as_str()
    {
        *first = Value::str(text.trim_start().to_string());
    }
    out
}

/// A `Pod::FormattingCode`, or the text of a code that is not one: a `V`, or
/// a letter the block does not allow.
// Cost: O(n), n = size of the code.
pub(super) fn podify_markup(node: &RakuAstNode, allowed: &Allowed) -> Value {
    let letter = leaf_str(node, "letter");
    let (atoms, meta) = (list(node, "atoms"), list(node, "meta"));
    if !allowed.has(letter) {
        let spelled = contentify(meta, allowed, false);
        if letter == "E" || spelled.is_empty() {
            return Value::str(crate::rakuast::doc_node_text(node));
        }
        let mut out = vec![Value::str(format!("{letter}{}", leaf_str(node, "opener")))];
        for value in contentify(atoms, allowed, false) {
            push_joined(&mut out, value);
        }
        push_joined(&mut out, Value::str("|".to_string()));
        for value in spelled {
            push_joined(&mut out, value);
        }
        push_joined(&mut out, Value::str(leaf_str(node, "closer").to_string()));
        return Value::array(out);
    }
    let verbatim = || atoms.iter().map(text_of).collect::<String>().replace('\n', " ");
    let entities = |of: fn(&Item, &Item) -> String| {
        meta.iter()
            .filter_map(|pair| match pair.view() {
                ItemView::Pair(key, value) => Some(Value::str(of(key, value))),
                _ => None,
            })
            .collect::<Vec<_>>()
    };
    let (meta, contents) = match letter {
        "V" => return Value::str(verbatim()),
        "E" => (
            entities(|key, _| key.to_string_value()),
            entities(|_, value| value.to_string_value()),
        ),
        "D" | "X" => (
            split_meta(letter, meta, allowed),
            contentify(atoms, allowed, false),
        ),
        "C" => (
            contentify(meta, allowed, false),
            vec![Value::str(verbatim().trim_start().to_string())],
        ),
        _ => (
            contentify(meta, allowed, false),
            contentify(atoms, allowed, false),
        ),
    };
    instance(
        "Pod::FormattingCode",
        vec![
            ("type", Value::str(letter.to_string())),
            ("meta", Value::real_array(meta)),
            ("contents", Value::real_array(contents)),
            ("config", Value::hash(ValueMap::default())),
        ],
    )
}

/// Rakudo's `!split-meta`: the synonyms of a `D` (at each `;`), the entries of
/// an `X` (at each `;`) with their levels (at each `,`). A code among them
/// stays whole; a single entry of a single level is not nested.
// Cost: O(n), n = size of the metadata.
fn split_meta(letter: &str, meta: &[Item], allowed: &Allowed) -> Vec<Value> {
    let mut entries: Vec<Vec<Value>> = vec![Vec::new()];
    let mut level: Vec<Item> = Vec::new();
    let end_level = |level: &mut Vec<Item>, entries: &mut Vec<Vec<Value>>| {
        if level.is_empty() {
            return;
        }
        let mut value = contentify(&std::mem::take(level), allowed, true);
        let value = match value.pop() {
            Some(only) if value.is_empty() && only.as_str().is_some() => only,
            last => {
                value.extend(last);
                Value::array(value)
            }
        };
        if let Some(entry) = entries.last_mut() {
            entry.push(value);
        }
    };
    for (i, atom) in meta.iter().enumerate() {
        let Some(text) = atom.as_str() else {
            level.push(atom.clone());
            continue;
        };
        let text = if i == 0 { text.trim_start() } else { text };
        for piece in text.split_inclusive(|c| c == ';' || (c == ',' && letter == "X")) {
            let own = piece.trim_end_matches(|c| c == ';' || (c == ',' && letter == "X"));
            if !own.is_empty() {
                level.push(Item::str(own.to_string()));
            }
            if own.len() < piece.len() {
                end_level(&mut level, &mut entries);
                if piece.ends_with(';') {
                    entries.push(Vec::new());
                }
            }
        }
    }
    end_level(&mut level, &mut entries);
    entries.retain(|entry| !entry.is_empty());
    if letter == "D" || matches!(entries.as_slice(), [only] if only.len() == 1) {
        entries.into_iter().filter_map(|e| e.into_iter().next()).collect()
    } else {
        entries.into_iter().map(Value::real_array).collect()
    }
}
