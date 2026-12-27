//! The `Format` class (Raku 6.e): a `Callable` wrapper around a sprintf-style
//! format string. `Format.new("%5s")` produces an object that stringifies to the
//! format, is callable (`$f("foo")` -> sprintf), and integrates with `.fmt`.
//!
//! Authoritative semantics mirror Rakudo's `src/core.e/Format.rakumod` and the
//! `.fmt(Format, $sep)` augmentations in `src/core.e/Fixups.rakumod`.

use std::collections::HashMap;

use crate::ast::{Expr, ParamDef, Stmt};
use crate::value::{RuntimeError, Value, ValueView};

use super::Interpreter;

/// Build a required positional `ParamDef` with the given (sigilless) name.
pub(super) fn positional_param(name: &str) -> ParamDef {
    ParamDef { spans: Default::default(), trait_host: Default::default(),
        implicit_invocant: Default::default(),
        does_target: Default::default(),
        elems_exposed: Default::default(),
        elems_slipped: Default::default(),
        target: Default::default(),
        type_capture: None,
        type_capture_smiley: None,
        name: name.to_string(),
        default: None,
        multi_invocant: true,
        required: true,
        named: false,
        named_alias: false,
        slurpy: false,
        double_slurpy: false,
        onearg: false,
        sigilless: false,
        type_constraint: None,
        literal_value: None,
        sub_signature: None,
        where_constraint: None,
        traits: Vec::new(),
        optional_marker: false,
        outer_sub_signature: None,
        code_signature: None,
        is_invocant: false,
        shape_constraints: None,
        block_param: false,
        code: Default::default(),
        trait_args: Vec::new(),
    }
}

impl Interpreter {

    /// The format string of a `Format`: the `Str` payload it carries as the
    /// `Str` subclass it is (ADR-11276 §9.153). `None` for anything else,
    /// including an instance of a user class that shadows the name.
    pub(crate) fn format_string_of(value: &Value) -> Option<String> {
        match value.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("Format") => attributes
                .as_map()
                .get(crate::value::numeric_payload::STR_PAYLOAD)
                .filter(|payload| matches!(payload.view(), ValueView::Str(_)))
                .map(Value::to_string_value),
            _ => None,
        }
    }

    /// A `Format` of `fmt`: an instance whose string is its `Str` payload.
    pub(crate) fn make_format(fmt: String) -> Value {
        let mut attrs = HashMap::new();
        attrs.insert(
            crate::value::numeric_payload::STR_PAYLOAD.to_string(),
            Value::str(fmt),
        );
        Value::make_instance(crate::sym!("Format"), attrs)
    }

    /// `Format.new($format)`: the first positional argument's string.
    pub(super) fn ctor_format(
        &mut self,
        _call: &super::native_ctor::CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let fmt = args
            .iter()
            .find(|a| !matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
            .map(Value::to_string_value)
            .unwrap_or_default();
        Ok(Self::make_format(fmt))
    }

    /// `Formatter.new($format)`: the block that renders `$format`, as
    /// `Formatter.CODE` builds it.
    pub(super) fn ctor_formatter(
        &mut self,
        _call: &super::native_ctor::CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let fmt = args.first().map(Value::to_string_value).unwrap_or_default();
        let count = super::sprintf::sprintf_directive_count(&fmt);
        Ok(self.format_callable(&fmt, count))
    }

    /// Build the underlying `Callable` (a `Sub`) for a format string. The sub has
    /// `count` required positional parameters and a body of `sprintf($fmt, ...)`.
    pub(crate) fn format_callable(&self, fmt: &str, count: usize) -> Value {
        let mut params = Vec::with_capacity(count);
        let mut param_defs = Vec::with_capacity(count);
        let mut call_args: Vec<Expr> = Vec::with_capacity(count + 1);
        call_args.push(Expr::Literal(crate::ast::Literal::str(fmt.to_string())));
        for i in 0..count {
            let pname = format!("a{i}");
            params.push(pname.clone());
            param_defs.push(positional_param(&pname));
            call_args.push(Expr::Var(pname));
        }
        // A format that names its arguments leaves the rest unread.
        if super::sprintf::sprintf_names_arguments(fmt) {
            params.push("@rest".to_string());
            param_defs.push(ParamDef {
                slurpy: true,
                double_slurpy: true,
                required: false,
                ..positional_param("@rest")
            });
        }
        let body = vec![Stmt::Expr(Expr::Call {
            name: crate::sym!("sprintf"),
            args: call_args, listop: false,
        })];
        Value::make_sub(
            crate::sym!("Formatter"),
            crate::sym!("format"),
            params,
            param_defs,
            body,
            false,
            self.env.clone(),
        )
    }

    /// Apply a format to a list of arguments, validating arity and types.
    /// This is the `CALL-ME` behaviour and the per-batch renderer used by `.fmt`.
    pub(crate) fn format_render(fmt: &str, args: &[Value]) -> Result<Value, RuntimeError> {
        super::sprintf::validate_sprintf_directives(fmt, args.len())?;
        super::sprintf::validate_sprintf_arg_types(fmt, args)?;
        Ok(Value::str(super::sprintf::format_sprintf_args(fmt, args)))
    }


    /// The values `iterator` yields, rendered by `fmt` and joined with
    /// `separator` ([`Self::format_handle_iterator`]).
    // Cost: O(v * n), v = values, n = length of the format.
    pub(crate) fn format_iterator(
        &mut self,
        fmt: &str,
        iterator: &Value,
        separator: &str,
    ) -> Result<Value, RuntimeError> {
        let items = super::value_to_list(&self.list_from_iterator("List", iterator)?);
        let count = super::sprintf::sprintf_directive_count(fmt);
        self.format_handle_iterator(fmt, count, &items, separator)
    }

    /// `Format.handle-iterator`: render a sequence of values, batching by the
    /// format's directive count and joining with `separator`.
    fn format_handle_iterator(
        &self,
        fmt: &str,
        count: usize,
        items: &[Value],
        separator: &str,
    ) -> Result<Value, RuntimeError> {
        // No-arg format: empty input renders to "", any value is an arity error.
        if count == 0 {
            if items.is_empty() {
                return Ok(Value::str(String::new()));
            }
            return Err(format_throw_arity(fmt, 0, 1));
        }

        let mut parts: Vec<String> = Vec::new();
        let mut idx = 0;
        while idx < items.len() {
            let end = (idx + count).min(items.len());
            let batch = &items[idx..end];
            if batch.len() < count {
                // A non-empty short batch is an arity error.
                return Err(format_throw_arity(fmt, batch.len(), count));
            }
            parts.push(Self::format_render(fmt, batch)?.to_string_value());
            idx = end;
        }
        Ok(Value::str(parts.join(separator)))
    }

    /// Handle `<collection>.fmt($format, $separator)` where `$format` is a `Format`.
    /// Returns `None` when the first argument is not a `Format` instance, leaving the
    /// regular string-based `.fmt` path untouched.
    pub(crate) fn dispatch_fmt_with_format(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let format_arg = args.first()?;
        if !is_format_instance(format_arg) || self.types.has_class("Format") {
            return None;
        }
        let fmt = Self::format_string_of(format_arg)?;
        let count = super::sprintf::sprintf_directive_count(&fmt);

        Some(self.fmt_with_format_inner(target, &fmt, count, args))
    }

    /// `<value>.fmt`, `.fmt($format)` and `.fmt($format, $separator)` where
    /// `$format` is a plain `Str` (the common
    /// case, as opposed to `dispatch_fmt_with_format`'s `Format` object arg)
    /// and the target's keys/values/items include an `Instance`/`Package`/
    /// role-mixin that the pure formatter can't coerce on its own
    /// (`crate::builtins::fmt_value_needs_coercion`). The native fast path
    /// (`native_method_1arg`'s "fmt" arm) already detected this and bailed
    /// here; this mirrors its branch structure exactly, but routes each
    /// value through `coerce_sprintf_args` (the same `.Str`/`.Int`/`.Numeric`
    /// dispatch `sprintf`/`printf` use) before formatting.
    pub(crate) fn dispatch_fmt_with_user_coercion(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let (given, separator) = match args {
            [] => (None, None),
            [fmt] => (Some(fmt), None),
            [fmt, separator] => (Some(fmt), Some(separator.to_string_value())),
            _ => return None,
        };
        if given.is_some_and(is_format_instance) {
            return None;
        }
        // Only a collection takes a separator.
        if separator.is_some()
            && !crate::builtins::fmt_joinable_target(target)
            && crate::builtins::associative_entries(target).is_none()
        {
            return None;
        }
        let entry_sep = separator.as_deref().unwrap_or("\n");
        let item_sep = separator.as_deref().unwrap_or(" ");
        // Without a format, an entry or a Pair is `%s\t%s`, anything else `%s`.
        let is_pair_like = |v: &Value| {
            crate::builtins::pair_key_value(v).is_some()
                || crate::builtins::associative_entries(v).is_some()
        };
        let fmt = match given {
            Some(fmt) => fmt.to_string_value(),
            None if is_pair_like(target) => "%s\t%s".to_string(),
            None => "%s".to_string(),
        };

        let format_pair = |me: &mut Self, mut vals: Vec<Value>| -> Result<String, RuntimeError> {
            super::sprintf::validate_sprintf_arg_types(&fmt, &vals)?;
            me.coerce_sprintf_args(&fmt, &mut vals)?;
            Ok(super::sprintf::format_sprintf_args(&fmt, &vals))
        };
        let format_one = |me: &mut Self, v: Value| -> Result<String, RuntimeError> {
            let mut vals = [v];
            me.coerce_sprintf_args(&fmt, &mut vals)
                .map_err(crate::builtins::bare_directive)?;
            let [v] = vals;
            Ok(super::sprintf::format_sprintf_args(&fmt, &[v]))
        };

        Some((|| match target.view() {
            _ if let Some(entries) = crate::builtins::associative_entries(target) => {
                if crate::runtime::sprintf_directive_count(&fmt) == 1 {
                    let lines = entries
                        .into_iter()
                        .map(|(k, _)| {
                            crate::builtins::validate_one_fmt_argument(&fmt, &k)?;
                            format_one(self, k)
                        })
                        .collect::<Result<Vec<_>, _>>()?;
                    return Ok(Value::str(lines.join(entry_sep)));
                }
                if let Some((k, v)) = entries.first() {
                    super::sprintf::validate_sprintf_call(&fmt, &[k.clone(), v.clone()])?;
                }
                let lines = entries
                    .into_iter()
                    .map(|(k, v)| format_pair(self, vec![k, v]))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(Value::str(lines.join(entry_sep)))
            }
            _ => {
                if let Some((k, v)) = crate::builtins::pair_key_value(target) {
                    let arguments = crate::builtins::pair_fmt_arguments(k, v);
                    super::sprintf::validate_sprintf_call(&fmt, &arguments)?;
                    return Ok(Value::str(format_pair(self, arguments)?));
                }
                if crate::builtins::fmt_joinable_target(target) {
                    let items: Vec<Value> = match target.as_list_items() {
                        // An element is formatted by its value, whatever cell holds it.
                        Some(inner) => inner.iter().map(Value::deref_container).collect(),
                        None => crate::runtime::utils::value_to_list_for_receiver(target),
                    };
                    let mut parts = Vec::with_capacity(items.len());
                    for item in items {
                        // A `List` item takes the separator along; another
                        // `Iterable` has its own default one, and a Pair met
                        // without a format its own default format.
                        let nested_args = if crate::builtins::is_fmt_nested_list(&item) {
                            Some(args)
                        } else if given.is_some()
                            && crate::builtins::fmt_item_iterates(&fmt, &item)
                        {
                            Some(&args[..1])
                        } else if given.is_none()
                            && crate::builtins::pair_key_value(&item).is_some()
                        {
                            Some(args)
                        } else {
                            None
                        };
                        if let Some(nested_args) = nested_args {
                            // The same forms as this call, so the nested call
                            // cannot decline.
                            let nested = self
                                .dispatch_fmt_with_user_coercion(&item, nested_args)
                                .unwrap_or_else(|| Err(RuntimeError::new("fmt declined")))?;
                            parts.push(nested.to_string_value());
                            continue;
                        }
                        let rendered = match crate::builtins::list_item_pair_split(&fmt, &item)? {
                            Some(arguments) => format_pair(self, arguments)?,
                            None => format_one(self, item)?,
                        };
                        parts.push(rendered);
                    }
                    return Ok(Value::str(parts.join(item_sep)));
                }
                crate::builtins::validate_one_fmt_argument(&fmt, target)?;
                Ok(Value::str(format_one(self, target.clone())?))
            }
        })())
    }

    fn fmt_with_format_inner(
        &mut self,
        target: &Value,
        fmt: &str,
        count: usize,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // Pair.fmt($format) -> $format($key, $value); no separator.
        match target.view() {
            ValueView::Pair(k, v) => {
                return Self::format_render(fmt, &[Value::str(k.clone()), v.clone()]);
            }
            ValueView::ValuePair(k, v) => {
                return Self::format_render(fmt, &[k.clone(), v.clone()]);
            }
            _ => {}
        }

        // Lazy sequences cannot be formatted.
        if Self::is_lazy_for_coerce(target) {
            return Err(cannot_lazy_fmt());
        }

        let items = self.fmt_items_for_format(target, count)?;
        let separator = match args.get(1) {
            Some(sep) => sep.to_string_value(),
            None => default_fmt_separator(target),
        };
        self.format_handle_iterator(fmt, count, &items, &separator)
    }


    /// Produce the sequence of values to format for a collection, following the
    /// 6.e `.fmt` rules: positional types yield their elements; associative types
    /// yield keys (count == 1) or flattened key/value pairs (count >= 2).
    fn fmt_items_for_format(
        &mut self,
        target: &Value,
        count: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        let is_associative = matches!(
            target.view(),
            ValueView::Hash(_) | ValueView::Set(_, _) | ValueView::Bag(_, _) | ValueView::Mix(_, _)
        );
        if is_associative {
            let method = if count == 1 { "keys" } else { "kv" };
            let result = self.call_method_with_values(target.clone(), method, Vec::new())?;
            Ok(super::value_to_list(&result))
        } else {
            Ok(super::value_to_list(target))
        }
    }

}

/// True if `value` is a `Format` instance.
pub(super) fn is_format_instance(value: &Value) -> bool {
    matches!(value.view(), ValueView::Instance { class_name, .. } if class_name.as_str() == "Format")
}

/// Throw `X::Str::Sprintf::Directives::Count` for an arity mismatch during `.fmt`.
fn format_throw_arity(fmt: &str, args_have: usize, args_used: usize) -> RuntimeError {
    let mut attrs = HashMap::new();
    attrs.insert("args-have".to_string(), Value::int(args_have as i64));
    attrs.insert("args-used".to_string(), Value::int(args_used as i64));
    attrs.insert("format".to_string(), Value::str(fmt.to_string()));
    let message = super::sprintf::directives_count_message(fmt, args_used, args_have);
    attrs.insert("message".to_string(), Value::str(message.clone()));
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Str::Sprintf::Directives::Count"),
        attrs,
    )));
    err
}

/// The default separator for `.fmt(Format)`: " " for positional types, "\n"
/// for associative types (Set/Bag/Mix/Hash/Map).
fn default_fmt_separator(target: &Value) -> String {
    match target.view() {
        ValueView::Array(..)
        | ValueView::Seq(_)
        | ValueView::Slip(_)
        | ValueView::LazyList(_)
        | ValueView::Range(_, _)
        | ValueView::RangeExcl(_, _)
        | ValueView::RangeExclStart(_, _)
        | ValueView::RangeExclBoth(_, _)
        | ValueView::GenericRange { .. } => " ".to_string(),
        _ => "\n".to_string(),
    }
}

/// `X::Cannot::Lazy` with action ".fmt".
fn cannot_lazy_fmt() -> RuntimeError {
    let mut attrs = HashMap::new();
    attrs.insert("action".to_string(), Value::str(".fmt".to_string()));
    attrs.insert(
        "message".to_string(),
        Value::str("Cannot .fmt a lazy list".to_string()),
    );
    let mut err = RuntimeError::new("Cannot .fmt a lazy list".to_string());
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Cannot::Lazy"),
        attrs,
    )));
    err
}
