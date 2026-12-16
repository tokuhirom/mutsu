//! The exception object a compile error describes (ADR-21905 D4).
//!
//! The parser reports a syntax error as a [`CompileError`]: a class name and
//! attributes. This is where it becomes the `X::*` instance Raku code sees.

use super::{RuntimeError, Value, ValueMap};
use crate::ast::HostValue;
use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};

impl Value {
    /// The `X::*` instance `err` describes.
    // Cost: O(n), n = total size of the attributes.
    pub(crate) fn from_compile_error(err: &CompileError) -> Value {
        if let Some(host) = &err.host {
            return host.value().clone();
        }
        let mut map: ValueMap = ValueMap::default();
        for (name, value) in err.attrs.iter() {
            map.insert(name.as_str().to_string(), Value::from_err_attr(value));
        }
        Value::make_instance(err.class, map)
    }

    // Cost: O(n), n = size of the attribute.
    fn from_err_attr(attr: &ErrAttr) -> Value {
        match attr {
            ErrAttr::Lit(lit) => lit.to_value(),
            ErrAttr::List(items) => Value::array(items.iter().map(Value::from_err_attr).collect()),
            ErrAttr::Error(err) => Value::from_compile_error(err),
        }
    }
}

impl RuntimeError {
    /// The error a parse failure described by `err` raises: its message, and
    /// the exception object `err` describes.
    // Cost: O(n), n = total size of the attributes.
    pub(crate) fn from_compile_error(err: CompileError) -> Self {
        RuntimeError::from_exception_value(Value::from_compile_error(&err))
    }
}

impl CompileError {
    /// A compile error standing for the exception object `exception` built by
    /// the frontend (see [`CompileError::host`]).
    // Cost: O(n), n = number of the exception's attributes.
    pub(crate) fn from_exception(exception: Value) -> CompileError {
        let mut attrs = ErrAttrs::new();
        let class = match exception.view() {
            super::ValueView::Instance {
                class_name,
                attributes,
                ..
            } => {
                for (name, value) in attributes.as_map().iter() {
                    if let Some(s) = value.as_str() {
                        attrs.insert(name.as_str(), ErrAttr::str_from(s));
                    } else if let super::ValueView::Int(n) = value.view() {
                        attrs.insert(name.as_str(), ErrAttr::int(n));
                    }
                }
                class_name
            }
            _ => crate::symbol::Symbol::intern("X::AdHoc"),
        };
        let mut err = CompileError::make_instance(class, attrs);
        err.host = Some(HostValue::new(exception));
        err
    }
}
