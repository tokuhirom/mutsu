//! The exception object a compile error describes (ADR-21905 D4).
//!
//! The parser reports a syntax error as a [`CompileError`]: a class name and
//! attributes. This is where it becomes the `X::*` instance Raku code sees.

use super::{RuntimeError, Value, ValueMap};
use crate::ast::HostValue;
use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
use crate::value::HostValueExt;
use crate::value::LiteralValueExt;

impl Value {
    /// The `X::*` instance `err` describes.
    // Cost: O(n), n = total size of the attributes.
    pub fn from_compile_error(err: &CompileError) -> Value {
        if let Some(host) = &err.host {
            // Attributes the parser added after taking the object (the
            // failure's `line`/`column`/`pos`) are copied onto it.
            let value = host.value().clone();
            if let super::ValueView::Instance { attributes, .. } = value.view() {
                for (name, attr) in err.attrs.iter() {
                    attributes
                        .insert_if_absent(name.as_str().to_string(), Value::from_err_attr(attr));
                }
            }
            return value;
        }
        let mut map: ValueMap = ValueMap::default();
        for (name, value) in err.attrs.iter() {
            let value = match value {
                // `has @.highexpect` of `X::Comp`.
                ErrAttr::List(items) if name.as_str() == "highexpect" => {
                    Value::real_array(items.iter().map(Value::from_err_attr).collect())
                }
                _ => Value::from_err_attr(value),
            };
            map.insert(name.as_str().to_string(), value);
        }
        Value::make_instance(err.class, map)
    }

    // Cost: O(n), n = size of the attribute.
    fn from_err_attr(attr: &ErrAttr) -> Value {
        match attr {
            ErrAttr::Lit(lit) => lit.to_value(),
            ErrAttr::List(items) => Value::array(items.iter().map(Value::from_err_attr).collect()),
            ErrAttr::Error(err) => Value::from_compile_error(err),
            ErrAttr::Hash(entries) => {
                let mut map = ValueMap::default();
                for (key, value) in entries {
                    map.insert(key.clone(), Value::from_err_attr(value));
                }
                Value::hash(map)
            }
        }
    }
}

impl RuntimeError {
    /// The error a parse failure described by `err` raises: its message, and
    /// the exception object `err` describes.
    // Cost: O(n), n = total size of the attributes.
    pub fn from_compile_error(err: CompileError) -> Self {
        RuntimeError::from_exception_value(Value::from_compile_error(&err))
    }
}

/// The runtime side of [`CompileError`] (ADR-21905 slice 8: the syntax crate
/// cannot carry these inherent methods).
pub trait CompileErrorExt: Sized {
    fn from_exception(exception: Value) -> CompileError;
}

impl CompileErrorExt for CompileError {
    /// A compile error standing for the exception object `exception` built by
    /// the frontend (see [`CompileError::host`]).
    // Cost: O(n), n = number of the exception's attributes.
    fn from_exception(exception: Value) -> CompileError {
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
            _ => crate::sym!("X::AdHoc"),
        };
        let mut err = CompileError::make_instance(class, attrs);
        err.host = Some(HostValue::new(exception));
        err
    }
}

impl From<crate::ast::parse_failure::ParseFailure> for RuntimeError {
    /// The runtime error a failed parse raises: the interpreter's own error
    /// when parse-time code raised one, otherwise one built from the failure.
    // Cost: O(n), n = total size of the exception's attributes.
    fn from(failure: crate::ast::parse_failure::ParseFailure) -> Self {
        let detail = failure.detail.map(|d| *d).unwrap_or_default();
        if let Some(host) = detail.host {
            let Ok(err) = host.downcast::<RuntimeError>() else {
                unreachable!("a parse failure's host error is a RuntimeError")
            };
            let mut err = *err;
            // What the parse learned about the failure after taking it (where
            // it happened, the file it was in) fills what the error lacks.
            if err.code().is_none() && detail.code.is_some() {
                err.set_code(detail.code);
            }
            if err.line().is_none() && detail.line.is_some() {
                err.set_line(detail.line);
            }
            if err.column().is_none() && detail.column.is_some() {
                err.set_column(detail.column);
            }
            if err.parse_pos().is_none()
                && let Some(pos) = detail.parse_pos
            {
                err.set_parse_pos(pos);
            }
            if err.source_text().is_none()
                && let Some((file, text)) = detail.source_file_text
            {
                err.set_source_file_text(file, text);
            }
            return err;
        }
        let mut err = RuntimeError::new(failure.message);
        if let Some(exception) = &failure.exception {
            err.exception = Some(Box::new(Value::from_compile_error(exception)));
        }
        if detail.code.is_some() {
            err.set_code(detail.code);
        }
        if detail.line.is_some() {
            err.set_line(detail.line);
        }
        if detail.column.is_some() {
            err.set_column(detail.column);
        }
        if let Some((line, column)) = detail.echo {
            err.set_echo_position(line, column);
        }
        if detail.hint.is_some() {
            err.set_hint(detail.hint);
        }
        if let Some((pre, post)) = detail.pre_post {
            err.set_pre_post_context(pre, post);
        }
        if let Some(pos) = detail.parse_pos {
            err.set_parse_pos(pos);
        }
        if let Some((file, text)) = detail.source_file_text {
            err.set_source_file_text(file, text);
        }
        if !detail.grouped.is_empty() {
            err.set_grouped(detail.grouped.into_iter().map(Into::into).collect());
        }
        if !detail.other_worries.is_empty() {
            err.set_other_worries(detail.other_worries);
        }
        err
    }
}

impl From<RuntimeError> for crate::ast::parse_failure::ParseFailure {
    /// A runtime error raised during a parse (by `BEGIN`-time code, a module
    /// load), carried through the parse unchanged.
    // Cost: O(n), n = length of the message.
    fn from(err: RuntimeError) -> Self {
        let mut failure =
            crate::ast::parse_failure::ParseFailure::new(err.message.clone().into_owned());
        if let Some(exception) = &err.exception {
            failure.exception = Some(Box::new(CompileError::from_exception(
                (**exception).clone(),
            )));
        }
        let detail = failure.detail_mut();
        detail.code = err.code();
        detail.line = err.line();
        detail.column = err.column();
        detail.parse_pos = err.parse_pos();
        detail.hint = err.hint().map(str::to_string);
        if let (Some(file), Some(text)) = (err.source_file(), err.source_text()) {
            detail.source_file_text = Some((file.to_string(), text.to_string()));
        }
        detail.host = Some(Box::new(err));
        failure
    }
}
