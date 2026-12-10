//! A JSON rendering of the `Str.AST` tree for tools outside mutsu.
//!
//! Static analyzers (complexity metrics, linters, formatters) want the
//! source-faithful RakuAST tree rather than mutsu's internal, execution-shaped
//! AST. This renders the same tree `Str.AST` builds, without running anything:
//! no `BEGIN` phaser runs and no `CHECK` phaser rewrites the tree.
//!
//! The schema is deliberately small and keyed on Rakudo's own class names, so
//! it does not move with mutsu's internals:
//!
//! ```json
//! {"tree": {"class": "RakuAST::Statement::If", "ctor": "new",
//!           "line": 3, "from": 10, "to": 42,
//!           "fields": [{"name": "condition", "value": {"class": "..."}}]},
//!  "errors": []}
//! ```
//!
//! Each node is the constructor call Rakudo's `.AST.raku` writes for it, as
//! data: `class` and `ctor` (`new`, `from-identifier`,
//! `from-identifier-parts`, or `null` for a type object written bare), and
//! `fields`, its arguments in order (`name` is `null` for a positional one).
//! A tree read back from Rakudo's `.raku` text is therefore this JSON without
//! the positions.
//!
//! - Declarator docs (`#|`, `#=`) are `"declarator-docs": {"leading": [..],
//!   "trailing": [..]}` on the node, as `.raku` appends `.declarator-docs(..)`.
//! - A `Doc::Block` config entry `:key(value)` is `{"key": K, "value": V}`.
//! - `line` is 1-based; `from`/`to` are character offsets into the source.
//!   All three are `null` for a node the parser did not place.
//! - A field `value` is a node, an array (a list argument), a string, an
//!   integer, a boolean (`:item` is `item => true`), or `{"literal": TEXT}`
//!   holding the `.raku` spelling of any other leaf (`1e0`, `1.5`, `v6.d`).
//! - The fields are exactly the ones the constructor form (`.raku`) shows
//!   (`render::rendered_fields`): mutsu's own bookkeeping fields are omitted,
//!   so the tree matches Rakudo's `.AST.raku` field for field.

use serde_json::{Map, Value as Json, json};

use super::{RakuAstFieldValue, RakuAstNode};
use crate::value::{RuntimeError, Value, ValueView};

/// Parse `source` and render its RakuAST `StatementList` as JSON, wrapped as
/// `{"tree": NODE | null, "errors": [{"line": N | null, "message": S}]}`.
///
/// A strict parse is tried first. When it fails, the recovering parse skips
/// each statement it cannot parse and the tree is built from the rest, so a
/// file with one unsupported construct still yields most of its tree; the
/// failures are listed in `errors` either way.
// Cost: O(n), n = nodes of the tree (the parse dominates).
pub(crate) fn render(source: &str) -> Json {
    let names = crate::scope::NameScope::default();
    match super::str_dot_ast_checked(&names, source, &super::no_unit_check) {
        Ok(tree) => json!({ "tree": value_json(&tree), "errors": [] }),
        Err(strict) => {
            let _origins_wanted = crate::parser::term_origins::Wanted::enter();
            let (stmts, _finish, recovered) =
                crate::parser::parse_program_recovering_unfinalized(source);
            let mut errors = vec![error_json(&strict)];
            errors.extend(
                recovered
                    .iter()
                    .filter(|e| e.line() != strict.line())
                    .map(error_json),
            );
            let unit_docs = crate::parser::decl_doc::take_unit_docs();
            let tree = super::statement_list_of_stmts(
                &names,
                source,
                stmts,
                unit_docs,
                &super::no_unit_check,
                None,
            );
            match tree {
                Ok(tree) => json!({ "tree": value_json(&tree), "errors": errors }),
                Err(e) => {
                    errors.push(error_json(&e));
                    json!({ "tree": null, "errors": errors })
                }
            }
        }
    }
}

fn error_json(err: &RuntimeError) -> Json {
    json!({ "line": err.line(), "message": err.message.to_string() })
}

fn value_json(value: &Value) -> Json {
    match value.view() {
        ValueView::RakuAst(node) => node_json(node),
        // A user subclass of a RakuAST class: its native base, as the
        // constructor form shows (`subclass::gist_at`).
        ValueView::Instance { attributes, .. } => match attributes.rakuast_base() {
            Some(base) => {
                let base: &Value = &base;
                value_json(base)
            }
            None => leaf_json(value),
        },
        ValueView::Mixin(inner, _) => value_json(inner),
        // A `config` entry of a `Doc::Block`: `:key(value)`.
        ValueView::Pair(key, inner) if super::is_node_value(inner) => {
            json!({ "key": key.to_string(), "value": value_json(inner) })
        }
        _ => leaf_json(value),
    }
}

/// A leaf: a string, an integer, a boolean, a type object (a bodiless call),
/// or `{"literal": TEXT}` holding the leaf's `.raku` spelling (a Num, Rat,
/// version, complex or pair).
fn leaf_json(value: &Value) -> Json {
    match value.view() {
        ValueView::Str(s) => Json::String(s.to_string()),
        ValueView::Int(i) => json!(i),
        ValueView::Bool(b) => json!(b),
        ValueView::Package(name) => call_json(&name.resolve(), None, Vec::new(), None),
        _ => json!({ "literal": super::render::leaf_literal(value) }),
    }
}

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

fn field_json(name: Option<&str>, value: Json) -> Json {
    json!({ "name": name, "value": value })
}

/// `node` as the constructor call Rakudo's `.raku` writes for it: the same
/// decisions `render::render_node_body` makes (which spelling of the
/// constructor, which fields, in which order), as data instead of text.
fn node_json(node: &RakuAstNode) -> Json {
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

/// `shown` is the node as rendered; `at` the parsed node whose origin it
/// keeps (a rewritten node for display has none of its own).
fn shown_json(shown: &RakuAstNode, at: &RakuAstNode) -> Json {
    use super::RakuAstClass as C;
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
    if shown.class == C::Name {
        if let Some(json) = name_json(shown, at) {
            return json;
        }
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
                RakuAstFieldValue::Node(v) => value_json(v),
                RakuAstFieldValue::List(vs) => Json::Array(vs.iter().map(value_json).collect()),
                // `:item` is the named argument `item => True`.
                RakuAstFieldValue::Adverb(name) => return field_json(Some(name), json!(true)),
            };
            field_json(f.name, value)
        })
        .collect();
    call_json(class, Some(ctor), fields, Some(at))
}

/// The identifier strings of a `Name` made only of simple parts.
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
        (None, ValueView::Str(s)) => Some(vec![s.to_string()]),
        _ => None,
    }
}

fn simple_part(part: &Value) -> Option<String> {
    let ValueView::RakuAst(part) = part.view() else {
        return None;
    };
    if part.class != super::RakuAstClass::NamePartSimple {
        return None;
    }
    let field = part.fields.first()?;
    let RakuAstFieldValue::Node(v) = &field.value else {
        return None;
    };
    match (field.name, v.view()) {
        (None, ValueView::Str(s)) => Some(s.to_string()),
        _ => None,
    }
}

fn identifier_ctor(idents: &[String]) -> &'static str {
    if idents.len() == 1 {
        "from-identifier"
    } else {
        "from-identifier-parts"
    }
}

/// `Type::Simple` / `Type::Setting` / `Type::Capture` over a plain name,
/// which Rakudo spells `Type::Simple.from-identifier("Int")`.
fn type_from_identifier(node: &RakuAstNode) -> Option<(&'static str, Vec<String>)> {
    use super::RakuAstClass as C;
    if !matches!(node.class, C::TypeSimple | C::TypeSetting | C::TypeCapture) {
        return None;
    }
    let [field] = node.fields.as_slice() else {
        return None;
    };
    let RakuAstFieldValue::Node(value) = &field.value else {
        return None;
    };
    let ValueView::RakuAst(name) = value.view() else {
        return None;
    };
    if field.name.is_some() || name.class != C::Name {
        return None;
    }
    let idents = simple_identifiers(name)?;
    Some((identifier_ctor(&idents), idents))
}

/// A `Name`, spelled as Rakudo's `.raku` spells it: `from-identifier("x")`,
/// `from-identifier-parts("A","B")`, or the general `new(part, ...,
/// colonpairs => (...))`.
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
        for part in parts {
            args.push(field_json(None, part_json(part)));
        }
    } else if let Some(field) = name.fields.iter().find(|f| f.name.is_none())
        && let RakuAstFieldValue::Node(v) = &field.value
        && let ValueView::Str(s) = v.view()
    {
        let part = call_json(
            "RakuAST::Name::Part::Simple",
            Some("new"),
            vec![field_json(None, json!(s.to_string()))],
            None,
        );
        args.push(field_json(None, part));
    }
    if let Some(pairs) = name.fields.iter().find(|f| f.name == Some("colonpairs")) {
        let RakuAstFieldValue::List(pairs) = &pairs.value else {
            return None;
        };
        args.push(field_json(
            Some("colonpairs"),
            Json::Array(pairs.iter().map(value_json).collect()),
        ));
    }
    Some(call_json(class, Some("new"), args, Some(at)))
}

fn part_json(part: &Value) -> Json {
    match simple_part(part) {
        Some(ident) => call_json(
            "RakuAST::Name::Part::Simple",
            Some("new"),
            vec![field_json(None, json!(ident))],
            None,
        ),
        None => value_json(part),
    }
}

/// The `line`, `from` and `to` a node's `RakuAST::Origin` records.
fn origin_position(node: &RakuAstNode) -> (Option<i64>, Option<i64>, Option<i64>) {
    let Some(origin) = super::origin::origin_of(node) else {
        return (None, None, None);
    };
    match origin.view() {
        ValueView::Int(line) => (Some(line), None, None),
        ValueView::Instance { attributes, .. } => {
            let map = attributes.as_map();
            let int = |name: &str| match map.get(name)?.view() {
                ValueView::Int(i) => Some(i),
                _ => None,
            };
            (int(super::unit_source::LINE_ATTR), int("from"), int("to"))
        }
        _ => (None, None, None),
    }
}
