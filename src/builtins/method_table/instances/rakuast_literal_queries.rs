//! `return-type`, `compile-time-value` and `has-compile-time-value` of `RakuAST::Literal` (the type of its value),
//! `RakuAST::QuotedString` and `RakuAST::QuoteWordsAtom` (`Str`), answered by
//! [`crate::rakuast_model::literal_queries`]; this file only registers the rows.

use super::super::{Handler, MethodRow, RowFlags};
use super::rakuast_visit::native_node;
use crate::value::ItemValueExt;
use crate::value::{RuntimeError, Value, ValueView};

// Cost: O(1).
fn literal_return_type(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    let answer = native_node(target).and_then(|base| match base.view() {
        ValueView::RakuAst(node) => Some(
            crate::rakuast_model::literal_queries::literal_return_type(node),
        ),
        _ => None,
    });
    Ok((answer.unwrap_or(crate::rakuast::Item::from(Value::NIL))).to_value())
}

// Cost: O(1).
fn literal_compile_time_value(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    let answer = native_node(target).and_then(|base| match base.view() {
        ValueView::RakuAst(node) => {
            Some(crate::rakuast_model::literal_queries::literal_compile_time_value(node))
        }
        _ => None,
    });
    Ok((answer.unwrap_or(crate::rakuast::Item::from(Value::NIL))).to_value())
}

// Cost: as `rakuast_quoted_literal::literal_value`.
fn quoted_string_maybe_compile_time_value(
    target: &Value,
    _args: &[Value],
) -> Result<Value, RuntimeError> {
    // The quote's literal value: its words too (`<a 42>`), #17922.
    let answer = native_node(target).and_then(|base| match base.view() {
        ValueView::RakuAst(node) => {
            Some(super::rakuast_quoted_literal::literal_value(node, false).unwrap_or(Value::NIL))
        }
        _ => None,
    });
    Ok(answer.unwrap_or(Value::NIL))
}

// Cost: O(n), n = children of the node.
fn has_compile_time_value(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    let answer = native_node(target).and_then(|base| match base.view() {
        ValueView::RakuAst(node) => Some(
            crate::rakuast::compile_time_value::has_compile_time_value(node),
        ),
        _ => None,
    });
    Ok((answer.unwrap_or(crate::rakuast::Item::from(Value::NIL))).to_value())
}

// Cost: O(d), d = depth of the class's MRO plus the meta-operator nesting.
fn needs_sink_call(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    let answer = native_node(target).and_then(|base| match base.view() {
        ValueView::RakuAst(node) => Some(crate::rakuast_model::sink_call::needs_sink_call(node)),
        _ => None,
    });
    Ok((answer.unwrap_or(crate::rakuast::Item::from(Value::NIL))).to_value())
}

// Cost: O(1).
fn string_return_type(_target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(crate::rakuast_model::literal_queries::string_return_type().to_value())
}

pub(super) static ROWS: &[MethodRow] = &[
    MethodRow {
        owner: "RakuAST::Literal",
        name: "return-type",
        arity: 0,
        handler: Handler::Pure(literal_return_type),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "RakuAST::Literal",
        name: "compile-time-value",
        arity: 0,
        handler: Handler::Pure(literal_compile_time_value),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "RakuAST::Literal",
        name: "maybe-compile-time-value",
        arity: 0,
        handler: Handler::Pure(literal_compile_time_value),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "RakuAST::QuotedString",
        name: "maybe-compile-time-value",
        arity: 0,
        handler: Handler::Pure(quoted_string_maybe_compile_time_value),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "RakuAST::Node",
        name: "has-compile-time-value",
        arity: 0,
        handler: Handler::Pure(has_compile_time_value),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "RakuAST::Node",
        name: "needs-sink-call",
        arity: 0,
        handler: Handler::Pure(needs_sink_call),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "RakuAST::QuotedString",
        name: "return-type",
        arity: 0,
        handler: Handler::Pure(string_return_type),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "RakuAST::QuoteWordsAtom",
        name: "return-type",
        arity: 0,
        handler: Handler::Pure(string_return_type),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
];
