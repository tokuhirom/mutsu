//! The `Pod::*` objects of a `RakuAST::Doc::Block`: a port of rakudo 2026.11's
//! `RakuAST::LegacyPodify` (`src/core.c/RakuAST/LegacyPodify.rakumod`), whose
//! result `$=pod` holds.

use super::io_pod_markup::podify_markup;
use super::*;
use crate::rakuast::{Item, ItemView, RakuAstClass, RakuAstFieldValue, RakuAstNode};
use crate::value::ValueMap;

/// The formatting codes a block reads.
pub(super) enum Allowed {
    All,
    None,
    Letters(Vec<String>),
}

impl Allowed {
    // Cost: O(l), l = letters of the list.
    pub(super) fn has(&self, letter: &str) -> bool {
        match self {
            Allowed::All => true,
            Allowed::None => false,
            Allowed::Letters(letters) => letters.iter().any(|l| l == letter),
        }
    }
}

/// The items of the list field `name`.
// Cost: O(f), f = fields of the node.
pub(super) fn list<'a>(node: &'a RakuAstNode, name: &str) -> &'a [Item] {
    node.fields
        .iter()
        .find_map(|f| match &f.value {
            RakuAstFieldValue::List(items) if f.name == Some(name) => Some(items.as_slice()),
            _ => None,
        })
        .unwrap_or_default()
}

/// The value of the leaf field `name`.
// Cost: O(f), f = fields of the node.
pub(super) fn leaf<'a>(node: &'a RakuAstNode, name: &str) -> Option<&'a Item> {
    node.fields.iter().find_map(|f| match &f.value {
        RakuAstFieldValue::Node(value) if f.name == Some(name) => Some(value),
        _ => None,
    })
}

// Cost: O(f), f = fields of the node.
pub(super) fn leaf_str<'a>(node: &'a RakuAstNode, name: &str) -> &'a str {
    leaf(node, name).and_then(Item::as_str).unwrap_or_default()
}

/// The atoms of a paragraph.
// Cost: O(f), f = fields of the node.
fn atoms_of(paragraph: &RakuAstNode) -> Vec<&Item> {
    paragraph
        .fields
        .iter()
        .filter_map(|f| match &f.value {
            RakuAstFieldValue::Node(value) if f.name.is_none() => Some(value),
            _ => None,
        })
        .collect()
}

/// `.Str` of a paragraph, an atom or a cell.
// Cost: O(n), n = size of the item.
pub(super) fn text_of(item: &Item) -> String {
    match item.view() {
        ItemView::RakuAst(node) => crate::rakuast::doc_node_text(node),
        _ => item.as_str().unwrap_or_default().to_string(),
    }
}

/// Rakudo's `sanitize`: each run of blanks one space, except that a
/// non-breaking one is a character like any other; the newlines at the end go.
// Cost: O(n), n = length of the text.
pub(super) fn sanitize(text: &str, add_space: bool) -> String {
    if text == "\n" {
        return " ".to_string();
    }
    let mut out = String::with_capacity(text.len());
    for c in text.trim_end_matches('\n').chars() {
        let breaking = !matches!(c, '\u{a0}' | '\u{202f}' | '\u{2060}' | '\u{feff}')
            && matches!(
                crate::builtins::unicode::unicode_general_category(c),
                "Zs" | "Cf" | "Cc"
            );
        if !breaking {
            out.push(c);
        } else if !out.ends_with(' ') {
            out.push(' ');
        }
    }
    if add_space && !out.is_empty() {
        out.push(' ');
    }
    out
}

/// Append `value`, a text joined to a text before it.
// Cost: O(n), n = length of the text.
pub(super) fn push_joined(out: &mut Vec<Value>, value: Value) {
    if let (Some(last), Some(text)) = (out.last_mut(), value.as_str())
        && let Some(before) = last.as_str()
    {
        *last = Value::str(format!("{before}{text}"));
    } else {
        out.push(value);
    }
}

// Cost: O(n), n = size of the attributes.
pub(super) fn instance(class: &str, attrs: Vec<(&str, Value)>) -> Value {
    Value::make_instance(
        crate::symbol::Symbol::intern(class),
        attrs
            .into_iter()
            .map(|(name, value)| (name.to_string(), value))
            .collect::<HashMap<String, Value>>(),
    )
}

// Cost: O(n), n = size of the contents.
fn block(class: &str, contents: Vec<Value>, config: ValueMap) -> Value {
    instance(
        class,
        vec![
            ("contents", Value::real_array(contents)),
            ("config", Value::hash(config)),
        ],
    )
}

// Cost: O(n), n = size of the contents.
fn para(contents: Vec<Value>) -> Value {
    block("Pod::Block::Para", contents, ValueMap::default())
}

/// The `Pod::*` object of a `RakuAST::Doc::Block`.
// Cost: O(n), n = size of the block.
pub(super) fn podify(interp: &mut Interpreter, item: &Item) -> Value {
    match item.view() {
        ItemView::RakuAst(node) => podify_block(interp, node),
        _ => Value::NIL,
    }
}

/// The resolved configuration: empty as a whole when a value is not known at
/// compile time.
// Cost: O(n), n = size of the configuration.
fn resolved_config(interp: &mut Interpreter, node: &RakuAstNode) -> ValueMap {
    list(node, "config")
        .iter()
        .map(|pair| {
            let ItemView::Pair(key, value) = pair.view() else {
                return None;
            };
            let value = match value.as_str() {
                Some(text) => super::io_pod_config::config_pair_value(interp, text)?,
                // `header-row => 0`, which the table reader adds.
                None => Value::int(0),
            };
            Some((key.to_string_value(), value))
        })
        .collect::<Option<ValueMap>>()
        .unwrap_or_default()
}

/// `Doc::Block.allowed-markup`.
// Cost: O(p), p = paragraphs of the block.
fn allowed_markup(node: &RakuAstNode, kind: &str, config: &ValueMap) -> Allowed {
    if let Some(allow) = config.get("allow").filter(|allow| allow.truthy()) {
        let letters = match allow.as_list_items() {
            Some(items) => items.iter().map(Value::to_string_value).collect(),
            None => vec![allow.to_string_value()],
        };
        return Allowed::Letters(letters);
    }
    let visual_table = matches!(kind, "table" | "numtable")
        && list(node, "paragraphs")
            .iter()
            .any(|p| class_of(p) == Some(RakuAstClass::DocLegacyRow));
    if visual_table || matches!(kind, "code" | "implicit-code" | "defn") {
        Allowed::None
    } else {
        Allowed::All
    }
}

// Cost: O(1).
fn class_of(item: &Item) -> Option<RakuAstClass> {
    match item.view() {
        ItemView::RakuAst(node) => Some(node.class),
        _ => None,
    }
}

/// The `:key` and the text of a `=data` block, `None` for any other block.
/// The text is as written, without the margin its lines share.
// Cost: O(n), n = size of the block.
pub(super) fn data_block(interp: &mut Interpreter, block: &Item) -> Option<(Option<Value>, String)> {
    let ItemView::RakuAst(node) = block.view() else {
        return None;
    };
    if leaf_str(node, "type") != "data" {
        return None;
    }
    let key = resolved_config(interp, node).remove("key");
    let text = list(node, "paragraphs")
        .iter()
        .map(text_of)
        .collect::<String>();
    Some((key, text.trim_end_matches('\n').to_string()))
}

// Cost: O(n), n = size of the block.
fn podify_block(interp: &mut Interpreter, node: &RakuAstNode) -> Value {
    let kind = leaf_str(node, "type");
    let mut config = resolved_config(interp, node);
    let allowed = allowed_markup(node, kind, &config);
    let paragraphs = list(node, "paragraphs");
    match kind {
        "table" | "numtable" => return podify_table(paragraphs, config),
        "code" => return podify_verbatim("Pod::Block::Code", paragraphs, config, &allowed),
        "input" => return podify_verbatim("Pod::Block::Input", paragraphs, config, &allowed),
        "output" => return podify_verbatim("Pod::Block::Output", paragraphs, config, &allowed),
        "implicit-code" => {
            let text = paragraphs.first().map(text_of).unwrap_or_default();
            let contents = vec![Value::str(text.trim().to_string())];
            return block("Pod::Block::Code", contents, config);
        }
        "defn" | "numdefn" => return podify_defn(kind, paragraphs, config),
        "comment" => {
            let contents = paragraphs
                .iter()
                .take(1)
                .map(|p| Value::str(format!("{}\n", text_of(p).trim_end())))
                .collect();
            return block("Pod::Block::Comment", contents, config);
        }
        "config" if leaf(node, "directive").is_some() => {
            let kind = paragraphs.first().map(text_of).unwrap_or_default();
            return instance(
                "Pod::Config",
                vec![("type", Value::str(kind)), ("config", Value::hash(config))],
            );
        }
        _ => {}
    }
    let paragraphs = match paragraphs {
        [rest @ .., last] if last.as_str() == Some("\n") => rest,
        all => all,
    };
    let contents: Vec<Value> = paragraphs
        .iter()
        .filter_map(|paragraph| match paragraph.view() {
            ItemView::RakuAst(node) if node.class == RakuAstClass::DocBlock => {
                Some(podify_block(interp, node))
            }
            ItemView::RakuAst(node) => Some(podify_paragraph(node, &allowed)),
            _ => {
                let text = sanitize(text_of(paragraph).trim_start(), false);
                (!text.is_empty()).then(|| para(vec![Value::str(text)]))
            }
        })
        .collect();
    let level = leaf(node, "level").and_then(Item::as_int);
    if matches!(kind, "numitem" | "numhead") {
        config.insert("numbered".to_string(), Value::TRUE);
    }
    let class = match kind {
        "item" | "numitem" => "Pod::Item",
        "head" | "numhead" => "Pod::Heading",
        _ => {
            let name = level.map_or(kind.to_string(), |level| format!("{kind}{level}"));
            return instance(
                "Pod::Block::Named",
                vec![
                    ("name", Value::str(name)),
                    ("contents", Value::real_array(contents)),
                    ("config", Value::hash(config)),
                ],
            );
        }
    };
    instance(
        class,
        vec![
            ("level", Value::int(level.unwrap_or(1))),
            ("contents", Value::real_array(contents)),
            ("config", Value::hash(config)),
        ],
    )
}

// Cost: O(n), n = size of the paragraph.
fn podify_paragraph(node: &RakuAstNode, allowed: &Allowed) -> Value {
    let mut atoms = atoms_of(node);
    atoms.pop_if(|last| last.as_str() == Some("\n"));
    let count = atoms.len();
    let mut contents = Vec::with_capacity(count);
    for (i, atom) in atoms.into_iter().enumerate() {
        match atom.view() {
            ItemView::RakuAst(markup) => push_joined(&mut contents, podify_markup(markup, allowed)),
            _ => {
                let text = atom.as_str().unwrap_or_default();
                let text = sanitize(text, i + 1 < count && text.ends_with('\n'));
                if !text.is_empty() {
                    push_joined(&mut contents, Value::str(text));
                }
            }
        }
    }
    para(contents)
}

/// `code`, `input` and `output`: a text per line and a `"\n"` after each,
/// exactly one of those at the end.
// Cost: O(n), n = size of the block.
fn podify_verbatim(
    class: &str,
    paragraphs: &[Item],
    config: ValueMap,
    allowed: &Allowed,
) -> Value {
    let mut contents = Vec::new();
    let add = |atom: &Item, contents: &mut Vec<Value>| match atom.view() {
        ItemView::RakuAst(markup) => {
            let value = podify_markup(markup, allowed);
            match value.as_list_items() {
                Some(items) => contents.extend(items.iter().cloned()),
                None => contents.push(value),
            }
        }
        _ => {
            for line in atom.as_str().unwrap_or_default().split_inclusive('\n') {
                let text = line.trim_end_matches('\n');
                if !text.is_empty() {
                    contents.push(Value::str(text.to_string()));
                }
                if text.len() < line.len() {
                    contents.push(Value::str("\n".to_string()));
                }
            }
        }
    };
    for paragraph in paragraphs {
        match paragraph.view() {
            ItemView::RakuAst(node) => {
                for atom in atoms_of(node) {
                    add(atom, &mut contents);
                }
            }
            _ => add(paragraph, &mut contents),
        }
    }
    while contents.pop_if(|last| last.as_str().is_some_and(|s| *s == *"\n")).is_some() {}
    contents.push(Value::str("\n".to_string()));
    block(class, contents, config)
}

/// A `defn`: its term, then a paragraph per paragraph, formatting codes as
/// written.
// Cost: O(n), n = size of the block.
fn podify_defn(kind: &str, paragraphs: &[Item], mut config: ValueMap) -> Value {
    let mut texts = paragraphs.iter().map(|p| sanitize(&text_of(p), false));
    let term = texts.next().unwrap_or_default();
    let contents = texts.map(|text| para(vec![Value::str(text)])).collect();
    if kind.starts_with("num") {
        config.insert("numbered".to_string(), Value::TRUE);
    }
    instance(
        "Pod::Defn",
        vec![
            ("term", Value::str(term)),
            ("contents", Value::real_array(contents)),
            ("config", Value::hash(config)),
        ],
    )
}

/// The text of a table cell: no formatting codes, `Z<>` left out, `\+` and
/// `\|` unescaped.
// Cost: O(n), n = size of the cell.
fn cell_text(cell: &Item) -> String {
    let text = match cell.view() {
        ItemView::RakuAst(paragraph) => atoms_of(paragraph)
            .into_iter()
            .filter(|atom| {
                !matches!(atom.view(), ItemView::RakuAst(code) if leaf_str(code, "letter") == "Z")
            })
            .map(text_of)
            .collect(),
        _ => text_of(cell),
    };
    sanitize(&text, false)
        .trim()
        .replace("\\+", "+")
        .replace("\\|", "|")
}

/// A `table`. A table rakudo dies on (no data, two separators in a row) never
/// gets here: the parser reports it.
// Cost: O(n), n = size of the table.
fn podify_table(paragraphs: &[Item], config: ValueMap) -> Value {
    let mut rows: Vec<Vec<Value>> = paragraphs
        .iter()
        .filter_map(|p| match p.view() {
            ItemView::RakuAst(row) if row.class == RakuAstClass::DocLegacyRow => Some(row),
            _ => None,
        })
        .map(|row| {
            list(row, "cells")
                .iter()
                .map(|cell| Value::str(cell_text(cell)))
                .collect()
        })
        .collect();
    let columns = rows.iter().map(Vec::len).max().unwrap_or(0);
    for row in &mut rows {
        row.resize_with(columns, || Value::str(String::new()));
    }
    let headers = config
        .get("header-row")
        .and_then(Value::as_int)
        .and_then(|at| usize::try_from(at).ok())
        .filter(|at| *at < rows.len())
        .map(|at| rows.remove(at))
        .unwrap_or_default();
    // A legacy caption is a string: `:caption<a b>` joins its words, and a
    // bare `:caption` gives none.
    let caption = config
        .get("caption")
        .filter(|caption| !matches!(caption.view(), ValueView::Bool(_)))
        .map(Value::to_string_value)
        .unwrap_or_default();
    instance(
        "Pod::Block::Table",
        vec![
            ("caption", Value::str(caption)),
            ("headers", Value::real_array(headers)),
            (
                "contents",
                crate::runtime::utils::itemize_real_array_elements(Value::real_array(
                    rows.into_iter().map(Value::real_array).collect(),
                )),
            ),
            ("config", Value::hash(config)),
        ],
    )
}
