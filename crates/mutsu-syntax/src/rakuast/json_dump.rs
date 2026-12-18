//! A JSON rendering of a RakuAST tree for tools outside mutsu (ADR-21905
//! Amendment 1, the shape of #20733).
//!
//! Each node is the constructor call Rakudo's `.AST.raku` writes for it, as
//! data:
//!
//! ```json
//! {"class": "RakuAST::Statement::If", "ctor": "new",
//!  "line": 3, "from": 10, "to": 42,
//!  "fields": [{"name": "condition", "value": {"class": "..."}}]}
//! ```
//!
//! - `class` is Rakudo's class name; `ctor` is `new`, `from-identifier`,
//!   `from-identifier-parts`, or `null` for a type object written bare.
//! - `fields` are the constructor's arguments in order; `name` is `null` for a
//!   positional one. They are exactly the fields the constructor form (`.raku`)
//!   shows, so mutsu's own bookkeeping fields are left out.
//! - Declarator docs (`#|`, `#=`) are `"declarator-docs": {"leading": [..],
//!   "trailing": [..]}` on the node, as `.raku` appends `.declarator-docs(..)`.
//! - A `Doc::Block` config entry `:key(value)` is `{"key": K, "value": V}`.
//! - `line` is 1-based; `from`/`to` are character offsets into the source.
//!   All three are `null` for a node the parser did not place.
//! - A field `value` is a node, an array (a list argument), a string, an
//!   integer, a boolean (`:item` is `item => true`), or `{"literal": TEXT}`
//!   holding the `.raku` spelling of any other leaf (`1e0`, `1.5`, `v6.d`).

use serde_json::{Map, Value as Json, json};

use super::item::{Item, ItemView};
use super::{RakuAstClass as C, RakuAstFieldValue, RakuAstNode};

/// `node` as JSON.
// Cost: O(n), n = nodes of the tree.
pub fn node_json(node: &RakuAstNode) -> Json {
    let mut json = shown_json(node, node);
    // `.declarator-docs(leading => (...), trailing => (...))` after the call.
    let docs = super::declarator_docs::shown(node);
    if !docs.is_empty()
        && let Json::Object(obj) = &mut json
    {
        let docs: Map<String, Json> = docs
            .into_iter()
            .map(|(k, v)| (k.to_string(), json!(v)))
            .collect();
        obj.insert("declarator-docs".into(), Json::Object(docs));
    }
    json
}

/// An item as JSON: a node, a `config` pair, a list or a leaf.
// Cost: O(n), n = nodes below the item.
fn item_json(item: &Item) -> Json {
    if let Some(node) = item.node_of() {
        return node_json(node);
    }
    match item.view() {
        // A `config` entry of a `Doc::Block`: `:key(value)`.
        ItemView::Pair(key, value) if super::subclass::is_node_item(value) => {
            let mut obj = Map::new();
            obj.insert("key".into(), json!(key.to_string_value()));
            obj.insert("value".into(), item_json(value));
            Json::Object(obj)
        }
        ItemView::List(items) => Json::Array(items.iter().map(item_json).collect()),
        _ => leaf_json(item),
    }
}

/// A leaf: a string, an integer, a boolean, a type object (a bodiless call),
/// or `{"literal": TEXT}` holding the leaf's `.raku` spelling (a Num, Rat,
/// version, complex or pair).
// Cost: O(s), s = length of the leaf's spelling.
fn leaf_json(item: &Item) -> Json {
    match item.view() {
        ItemView::Str(s) => Json::String(s.to_string()),
        ItemView::Int(i) => json!(i),
        ItemView::Bool(b) => json!(b),
        ItemView::Package(name) => call_json(&name.resolve(), None, Vec::new(), None),
        _ => json!({ "literal": super::render::render_leaf(item) }),
    }
}

// Cost: O(f), f = fields.
fn call_json(class: &str, ctor: Option<&str>, fields: Vec<Json>, at: Option<&RakuAstNode>) -> Json {
    let mut obj = Map::new();
    obj.insert("class".into(), json!(class));
    obj.insert("ctor".into(), json!(ctor));
    let (line, from, to) = at.map_or((None, None, None), origin_position);
    obj.insert("line".into(), json!(line));
    obj.insert("from".into(), json!(from));
    obj.insert("to".into(), json!(to));
    obj.insert("fields".into(), Json::Array(fields));
    Json::Object(obj)
}

/// Built by hand: `json!` would serialize `value` into a copy, which made the
/// dump quadratic in the depth of the tree (#22627).
// Cost: O(1).
fn field_json(name: Option<&str>, value: Json) -> Json {
    let mut obj = Map::new();
    obj.insert("name".into(), json!(name));
    obj.insert("value".into(), value);
    Json::Object(obj)
}

/// `shown` is the node as rendered; `at` the parsed node whose origin it
/// keeps (a node rewritten for display has none of its own). The same
/// decisions `render` makes (which spelling of the constructor, which
/// fields, in which order), as data instead of text.
// Cost: O(n), n = nodes of the tree.
fn shown_json(shown: &RakuAstNode, at: &RakuAstNode) -> Json {
    if shown.class == C::WhateverCodeArgument {
        let mut whatever = shown.clone();
        whatever.class = C::TermWhatever;
        return shown_json(&whatever, at);
    }
    if let Some(other) = super::role_implicit::shown(shown) {
        return shown_json(&other, at);
    }
    if shown.class == C::VarDeclarationSimple
        && let Some(other) = super::attribute::without_implicit_traits(shown)
    {
        return shown_json(&other, at);
    }
    if shown.class == C::Parameter
        && let Some(other) = super::render::parameter_in_raku_order(shown)
    {
        return shown_json(&other, at);
    }
    let class = shown.class.printed_name();
    if let Some((ctor, idents)) = type_from_identifier(shown) {
        let args = idents
            .into_iter()
            .map(|i| field_json(None, json!(i)))
            .collect();
        return call_json(class, Some(ctor), args, Some(at));
    }
    if shown.class == C::Name
        && let Some(json) = name_json(shown, at)
    {
        return json;
    }
    if shown.class.renders_bare() {
        return call_json(class, None, Vec::new(), Some(at));
    }
    let ctor = match shown.class.constructor() {
        super::Constructor::New => "new",
        super::Constructor::FromIdentifier => "from-identifier",
    };
    let fields = super::render::rendered_fields(shown)
        .into_iter()
        .map(|f| {
            let value = match &f.value {
                RakuAstFieldValue::Node(v) => item_json(v),
                RakuAstFieldValue::List(vs) => Json::Array(vs.iter().map(item_json).collect()),
                // `:item` is the named argument `item => True`.
                RakuAstFieldValue::Adverb(name) => return field_json(Some(name), json!(true)),
            };
            field_json(f.name, value)
        })
        .collect();
    call_json(class, Some(ctor), fields, Some(at))
}

/// The identifier strings of a `Name` made only of simple parts.
// Cost: O(p), p = parts of the name.
fn simple_identifiers(name: &RakuAstNode) -> Option<Vec<String>> {
    if name.fields.iter().any(|f| f.name == Some("colonpairs")) {
        return None;
    }
    if let Some(parts) = name.fields.iter().find(|f| f.name == Some("parts")) {
        let RakuAstFieldValue::List(parts) = &parts.value else {
            return None;
        };
        if parts.is_empty() {
            return None;
        }
        return parts.iter().map(simple_part).collect();
    }
    let [field] = name.fields.as_slice() else {
        return None;
    };
    let RakuAstFieldValue::Node(v) = &field.value else {
        return None;
    };
    match (field.name, v.view()) {
        (None, ItemView::Str(s)) => Some(vec![s.to_string()]),
        _ => None,
    }
}

// Cost: O(1).
fn simple_part(part: &Item) -> Option<String> {
    let part = part.node_of()?;
    if part.class != C::NamePartSimple {
        return None;
    }
    let field = part.fields.first()?;
    let RakuAstFieldValue::Node(v) = &field.value else {
        return None;
    };
    match (field.name, v.view()) {
        (None, ItemView::Str(s)) => Some(s.to_string()),
        _ => None,
    }
}

// Cost: O(1).
fn identifier_ctor(idents: &[String]) -> &'static str {
    if idents.len() == 1 {
        "from-identifier"
    } else {
        "from-identifier-parts"
    }
}

/// `Type::Simple` / `Type::Setting` / `Type::Capture` over a plain name,
/// which Rakudo spells `Type::Simple.from-identifier("Int")`.
// Cost: O(p), p = parts of the name.
fn type_from_identifier(node: &RakuAstNode) -> Option<(&'static str, Vec<String>)> {
    if !matches!(node.class, C::TypeSimple | C::TypeSetting | C::TypeCapture) {
        return None;
    }
    let [field] = node.fields.as_slice() else {
        return None;
    };
    let RakuAstFieldValue::Node(value) = &field.value else {
        return None;
    };
    let name = value.node_of()?;
    if field.name.is_some() || name.class != C::Name {
        return None;
    }
    let idents = simple_identifiers(name)?;
    Some((identifier_ctor(&idents), idents))
}

/// A `Name`, spelled as Rakudo's `.raku` spells it: `from-identifier("x")`,
/// `from-identifier-parts("A","B")`, or the general `new(part, ...,
/// colonpairs => (...))`.
// Cost: O(p), p = parts and colonpairs of the name.
fn name_json(name: &RakuAstNode, at: &RakuAstNode) -> Option<Json> {
    let class = name.class.printed_name();
    if let Some(idents) = simple_identifiers(name) {
        let args = idents.iter().map(|i| field_json(None, json!(i))).collect();
        return Some(call_json(
            class,
            Some(identifier_ctor(&idents)),
            args,
            Some(at),
        ));
    }
    let mut args: Vec<Json> = Vec::new();
    if let Some(parts) = name.fields.iter().find(|f| f.name == Some("parts")) {
        let RakuAstFieldValue::List(parts) = &parts.value else {
            return None;
        };
        for part in parts.iter() {
            args.push(field_json(None, part_json(part)));
        }
    } else if let Some(field) = name.fields.iter().find(|f| f.name.is_none())
        && let RakuAstFieldValue::Node(v) = &field.value
        && let ItemView::Str(s) = v.view()
    {
        args.push(field_json(None, simple_part_json(s)));
    }
    if let Some(pairs) = name.fields.iter().find(|f| f.name == Some("colonpairs")) {
        let RakuAstFieldValue::List(pairs) = &pairs.value else {
            return None;
        };
        args.push(field_json(
            Some("colonpairs"),
            Json::Array(pairs.iter().map(item_json).collect()),
        ));
    }
    Some(call_json(class, Some("new"), args, Some(at)))
}

// Cost: O(1).
fn simple_part_json(ident: &str) -> Json {
    call_json(
        "RakuAST::Name::Part::Simple",
        Some("new"),
        vec![field_json(None, json!(ident))],
        None,
    )
}

// Cost: O(n), n = nodes below the part.
fn part_json(part: &Item) -> Json {
    match simple_part(part) {
        Some(ident) => simple_part_json(&ident),
        None => item_json(part),
    }
}

/// The `line`, `from` and `to` a node's `RakuAST::Origin` records.
// Cost: O(1) besides the host's lookups.
fn origin_position(node: &RakuAstNode) -> (Option<i64>, Option<i64>, Option<i64>) {
    let Some(origin) = super::origin::origin_of(node) else {
        return (None, None, None);
    };
    match origin.view() {
        ItemView::Int(line) => (Some(line), None, None),
        _ => (
            origin.attr_int(super::unit_source::LINE_ATTR),
            origin.attr_int("from"),
            origin.attr_int("to"),
        ),
    }
}
