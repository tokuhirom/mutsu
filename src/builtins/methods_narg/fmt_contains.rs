use crate::runtime;
use crate::value::{RuntimeError, Value, ValueView};

/// Whether formatting `v` through a `.fmt()`/`sprintf` numeric or `%s`
/// directive might need to dispatch a user-defined `.Str`/`.Int`/`.Numeric`
/// coercion method — i.e. `v` is something the pure `format_sprintf`/
/// `format_sprintf_args` formatter cannot itself resolve. That formatter's
/// numeric extractors match only the built-in `ValueView` numeric/string
/// variants and silently fall back to 0/"" for anything else (see
/// `runtime::sprintf`), so any other argument must be routed to the interpreter-aware slow path
/// (`Interpreter::dispatch_fmt_with_user_coercion`) first.
pub(crate) fn fmt_value_needs_coercion(v: &Value) -> bool {
    !runtime::sprintf::formats_natively(v)
}

pub(crate) fn fmt_joinable_target(target: &Value) -> bool {
    matches!(
        target.view(),
        ValueView::Array(..)
            | ValueView::Seq(..)
            | ValueView::Slip(..)
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. }
    )
}

/// Whether `item`, met as an element of a `List.fmt`, is itself `.fmt`-ed
/// (Rakudo recurses into every `List` element, itemized or not — an `Array`
/// and a `Slip` too — but formats a `Seq` or a `Range` as one value).
// Cost: O(1).
pub(crate) fn is_fmt_nested_list(item: &Value) -> bool {
    matches!(item.view(), ValueView::Array(..) | ValueView::Slip(..))
}

/// Whether `item`, a non-`List` `Iterable` (a `Seq`, a `Range` or an
/// associative), met as an element of a `List.fmt`, is itself `.fmt`-ed with
/// the format (and its own default separator) instead of being one `sprintf`
/// argument. Rakudo does so under any one-directive format but a bare `%s`
/// (no width or precision), which reads the item's `.Str`:
/// `((1,2).Seq,).fmt("<%x>")` is `"<1> <2>"`, `.fmt("<%s>")` is `"<1 2>"`.
// Cost: O(f), f = chars of the format.
pub(crate) fn fmt_item_iterates(fmt: &str, item: &Value) -> bool {
    let iterable = matches!(
        item.view(),
        ValueView::Seq(..)
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. }
            | ValueView::Hash(..)
            | ValueView::Bag(..)
            | ValueView::Set(..)
            | ValueView::Mix(..)
    );
    iterable && runtime::sprintf_directive_count(fmt) == 1 && !single_directive_is_bare_str(fmt)
}

/// Whether the one directive of `fmt` is `%s` with neither width nor
/// precision (flags alone, as in `%-s`, still read `.Str` whole).
// Cost: O(f), f = chars of the format.
fn single_directive_is_bare_str(fmt: &str) -> bool {
    let mut chars = fmt.chars().peekable();
    while let Some(c) = chars.next() {
        if c != '%' {
            continue;
        }
        if chars.peek() == Some(&'%') {
            chars.next();
            continue;
        }
        let mut spec = String::new();
        for d in chars.by_ref() {
            if d.is_ascii_alphabetic() {
                return d == 's'
                    && !spec
                        .chars()
                        .any(|x| x.is_ascii_digit() || x == '.' || x == '*');
            }
            spec.push(d);
        }
        return false;
    }
    false
}

/// Extract key and value from a Pair or ValuePair.
pub(crate) fn pair_key_value(val: &Value) -> Option<(Value, Value)> {
    match val.view() {
        ValueView::Pair(k, v) => Some((Value::str(k.to_string()), v.clone())),
        ValueView::ValuePair(k, v) => Some((k.clone(), v.clone())),
        _ => None,
    }
}

/// The `sprintf` arguments of `Pair.fmt`: the key and the value, and a list
/// that is not itemized by its elements (`(:a(1, 2)).fmt("%s %s %s")` is
/// `a 1 2`), as the slurpy of `sprintf` takes them.
// Cost: O(e), e = elements of the two.
pub(crate) fn pair_fmt_arguments(key: Value, value: Value) -> Vec<Value> {
    if ![&key, &value].iter().any(|v| v.as_list_items().is_some()) {
        return vec![key, value];
    }
    let mut arguments = Vec::new();
    crate::runtime::types::flatten_into_slurpy(&[key, value], &mut arguments);
    arguments
}

/// How one item of a `List.fmt` meets the format, as Rakudo does: a Pair item
/// under any format but one with a single bare `%s` is `Pair.fmt` (key and value, the
/// typed `X::Str::Sprintf::Directives::Count` on a mismatch); every other item,
/// and a Pair under a bare `%s`, is one `sprintf` argument and a
/// count other than one raises a plain `X::AdHoc` with the count message.
/// Returns the arguments to format when the item is split.
// Cost: O(f), f = chars of the format.
pub(crate) fn list_item_pair_split(
    fmt: &str,
    item: &Value,
) -> Result<Option<Vec<Value>>, RuntimeError> {
    if let Some((k, v)) = pair_key_value(item)
        && (runtime::sprintf_directive_count(fmt) != 1 || !single_directive_is_bare_str(fmt))
    {
        let arguments = pair_fmt_arguments(k, v);
        runtime::sprintf::validate_sprintf_call(fmt, &arguments)?;
        return Ok(Some(arguments));
    }
    validate_one_fmt_argument(fmt, item)?;
    Ok(None)
}

/// The one-argument arity check of `fmt` on a single value (a `List` item or a
/// scalar): Rakudo's `.fmt` dies with a plain `X::AdHoc` and this short,
/// unwrapped message where `sprintf` raises the typed
/// `X::Str::Sprintf::Directives::Count`.
// Cost: O(f), f = chars of the format.
///
/// A string that is no number under a numeric directive is refused with the
/// directive's bare letter, see [`bare_directive`].
pub(crate) fn validate_one_fmt_argument(fmt: &str, value: &Value) -> Result<(), RuntimeError> {
    runtime::sprintf::validate_sprintf_directives(fmt, 1).map_err(|e| {
        let is_count = e.exception.as_ref().is_some_and(|x| {
            matches!(x.view(), ValueView::Instance { class_name, .. }
                if class_name.as_str() == "X::Str::Sprintf::Directives::Count")
        });
        if is_count {
            let first = e.message.lines().next().unwrap_or_default();
            RuntimeError::new(format!("{first} supplied"))
        } else {
            e
        }
    })?;
    if value.is_str_value() || fmt.contains(['c', 'u']) {
        runtime::sprintf::validate_sprintf_arg_types(fmt, std::slice::from_ref(value))
            .map_err(bare_directive)?;
    }
    Ok(())
}

/// The refusal of a value by a numeric directive as `.fmt` on one value words
/// it: a plain `X::AdHoc`, `Directive d not applicable ...`, where `sprintf`
/// throws the typed exception and writes `%d`.
// Cost: O(m), m = length of the message.
pub(crate) fn bare_directive(e: RuntimeError) -> RuntimeError {
    const REFUSED: &str = " not applicable for value of type ";
    let bare = e.message.strip_prefix("Directive %").and_then(|rest| {
        let (directive, rest) = rest.split_once(REFUSED)?;
        // `sprintf` goes on with its arguments and the format.
        let type_name = rest.split([' ', '\n']).next()?;
        Some(format!("Directive {directive}{REFUSED}{type_name}"))
    });
    bare.map_or(e, RuntimeError::new)
}

/// The check of a key and a value `.fmt` formats together: `sprintf`'s own.
// Cost: O(f), f = chars of the format.
fn validate_pair_fmt_arguments(fmt: &str, arguments: &[Value]) -> Result<(), RuntimeError> {
    if arguments.iter().any(Value::is_str_value) {
        runtime::sprintf::validate_sprintf_arg_types(fmt, arguments)?;
    }
    Ok(())
}

/// The entries of a Hash or a QuantHash as key and value, which `.fmt` renders
/// one per line; `None` for any other value.
// Cost: O(e), e = entries.
pub(crate) fn associative_entries(target: &Value) -> Option<Vec<(Value, Value)>> {
    Some(match target.view() {
        ValueView::Hash(h) => h.iter().map(|(k, v)| (h.typed_key(k), v.clone())).collect(),
        ValueView::Set(s, _) => s.iter().map(|k| (s.typed_key(k), Value::TRUE)).collect(),
        ValueView::Bag(b, _) => b
            .iter()
            .map(|(k, v)| (b.typed_key(k), Value::from_bigint(v.clone())))
            .collect(),
        ValueView::Mix(m, _) => m
            .iter()
            .map(|(k, v)| (m.typed_key(k), v.to_value()))
            .collect(),
        _ => return None,
    })
}

/// Format one item of a `List.fmt` (see [`list_item_pair_split`]).
// Cost: O(f + n), f = chars of the format, n = chars of the rendered value.
pub(crate) fn fmt_list_item(fmt: &str, item: &Value) -> Result<String, RuntimeError> {
    Ok(match list_item_pair_split(fmt, item)? {
        Some(arguments) => {
            validate_pair_fmt_arguments(fmt, &arguments)?;
            runtime::format_sprintf_args(fmt, &arguments)
        }
        None => runtime::format_sprintf(fmt, Some(item)),
    })
}

/// Format one item for 0-arg `.fmt()` on lists: a Pair formats as `%s\t%s`,
/// any other value as `%s`.
// Cost: O(n), n = chars of the rendered item.
fn fmt_default_item(item: &Value) -> String {
    match item.view() {
        ValueView::Pair(k, v) => {
            runtime::format_sprintf_args("%s\t%s", &[Value::str(k.to_string()), v.clone()])
        }
        ValueView::ValuePair(k, v) => {
            runtime::format_sprintf_args("%s\t%s", &[k.clone(), v.clone()])
        }
        _ => runtime::format_sprintf("%s", Some(item)),
    }
}

/// Whether `.fmt` of `value` formats what it holds: a list, a range, a hash, a
/// set or a pair.
// Cost: O(1).
pub(crate) fn formats_elements(value: &Value) -> bool {
    value.is_range()
        || matches!(
            value.view(),
            ValueView::Array(..)
                | ValueView::Seq(_)
                | ValueView::Slip(_)
                | ValueView::Hash(_)
                | ValueView::Set(..)
                | ValueView::Bag(..)
                | ValueView::Mix(..)
                | ValueView::Pair(..)
                | ValueView::ValuePair(..)
        )
}

/// `.fmt` on a collection or a scalar, for the three forms `fmt`, `fmt($format)`
/// and `fmt($format, $separator)`: the one implementation the `fmt` rows
/// (`method_table::collections::fmt`) and the 0-, 1- and 2-argument cascades share
/// (ADR-11276, the rendering names).
///
/// The items are formatted by `format_sprintf`, which cannot dispatch a user
/// `.Str`/`.Int`/`.Numeric`, so a `$format` with a directive over an item that may
/// carry one (`fmt_value_needs_coercion`) and a `Format` object as `$format`
/// decline (`None`) to the interpreter (`dispatch_fmt_with_user_coercion`). A
/// positional collection joins its items with a space, an associative one its
/// pairs with a newline, unless `$separator` says otherwise.
// Cost: O(f + n), f = chars of the format, n = chars of the rendering; the
// coercion probe adds O(e), e = items.
pub(crate) fn fmt_native(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    // A range without an end has no text: it is not walked.
    if target.is_range() && crate::builtins::is_infinite_range(target) {
        return Some(Ok(Value::str(String::new())));
    }
    // What a `%s` (the default) reads as text: a Rational with a zero
    // denominator has none.
    let reads_text = match args.first() {
        None => true,
        Some(format) => format.as_str().is_some_and(|f| f.contains("%s")),
    };
    if reads_text && let Some(error) = runtime::utils::zero_denominator_rational_error(target) {
        return Some(Err(error));
    }
    let (fmt, sep) = match args {
        [] => return fmt_default(target),
        [fmt] => (fmt, None),
        [fmt, sep] => (fmt, Some(sep.to_string_value())),
        _ => return None,
    };
    // A Format object is handled by the slow-path Format dispatch (arity-aware
    // batching, separators, X::Str::Sprintf::Directives::Count).
    if matches!(fmt.view(), ValueView::Instance { class_name, .. } if class_name.as_str() == "Format")
    {
        return None;
    }
    let fmt = fmt.to_string_value();
    // A format with no value-consuming directive never reads an item, so no
    // coercion can be needed: skip the coercion probe entirely.
    let has_directives = runtime::sprintf_directive_count(&fmt) > 0;
    let join = |parts: Vec<String>, default: &str| {
        Some(Ok(Value::str(
            parts.join(sep.as_deref().unwrap_or(default)),
        )))
    };
    match target.view() {
        _ if let Some(entries) = associative_entries(target) => {
            if has_directives
                && entries
                    .iter()
                    .any(|(k, v)| fmt_value_needs_coercion(k) || fmt_value_needs_coercion(v))
            {
                return None;
            }
            // One directive is for the key alone; else each entry is a Pair,
            // and `Pair.fmt` counts its directives.
            if runtime::sprintf_directive_count(&fmt) == 1 {
                for (k, _) in &entries {
                    if let Err(e) = validate_one_fmt_argument(&fmt, k) {
                        return Some(Err(e));
                    }
                }
                return join(
                    entries
                        .into_iter()
                        .map(|(k, _)| runtime::format_sprintf_args(&fmt, &[k]))
                        .collect(),
                    "\n",
                );
            }
            if let Some((k, v)) = entries.first()
                && let Err(e) =
                    runtime::sprintf::validate_sprintf_call(&fmt, &[k.clone(), v.clone()])
            {
                return Some(Err(e));
            }
            for (k, v) in &entries {
                if let Err(e) = validate_pair_fmt_arguments(&fmt, &[k.clone(), v.clone()]) {
                    return Some(Err(e));
                }
            }
            join(
                entries
                    .into_iter()
                    .map(|(k, v)| runtime::format_sprintf_args(&fmt, &[k, v]))
                    .collect(),
                "\n",
            )
        }
        _ if pair_key_value(target).is_some() && sep.is_none() => {
            let (k, v) = pair_key_value(target)?;
            if has_directives && (fmt_value_needs_coercion(&k) || fmt_value_needs_coercion(&v)) {
                return None;
            }
            let arguments = pair_fmt_arguments(k, v);
            if let Err(e) = runtime::sprintf::validate_sprintf_call(&fmt, &arguments)
                .and_then(|()| validate_pair_fmt_arguments(&fmt, &arguments))
            {
                return Some(Err(e));
            }
            Some(Ok(Value::str(runtime::format_sprintf_args(
                &fmt, &arguments,
            ))))
        }
        _ if fmt_joinable_target(target) => {
            // `as_list_items` bypasses itemization: `.fmt` still iterates the
            // inner elements of `$[...]` / `$(...)`.
            let items: Vec<Value> = match target.as_list_items() {
                // An element is formatted by its value, whatever cell holds it.
                Some(inner) => inner.iter().map(Value::deref_container).collect(),
                None if sep.is_none() => runtime::value_to_list_for_receiver(target),
                None => runtime::value_to_list(target),
            };
            if has_directives
                && items.iter().any(|item| match pair_key_value(item) {
                    Some((k, v)) => fmt_value_needs_coercion(&k) || fmt_value_needs_coercion(&v),
                    None => !is_fmt_nested_list(item) && fmt_value_needs_coercion(item),
                })
            {
                return None;
            }
            let mut parts = Vec::with_capacity(items.len());
            for item in &items {
                // A `List` item is itself `.fmt`-ed with the same format and
                // separator, as Rakudo's `List.fmt` does; another `Iterable`
                // under a non-bare-`%s` format with its own default separator.
                let nested = if is_fmt_nested_list(item) {
                    Some(args)
                } else if fmt_item_iterates(&fmt, item) {
                    Some(&args[..1])
                } else {
                    None
                };
                let rendered = if let Some(nested_args) = nested {
                    match fmt_native(item, nested_args)? {
                        Ok(v) => v.to_string_value(),
                        Err(e) => return Some(Err(e)),
                    }
                } else {
                    match fmt_list_item(&fmt, item) {
                        Ok(s) => s,
                        Err(e) => return Some(Err(e)),
                    }
                };
                parts.push(rendered);
            }
            join(parts, " ")
        }
        _ if sep.is_none() => {
            if has_directives && fmt_value_needs_coercion(target) {
                return None;
            }
            if let Err(e) = validate_one_fmt_argument(&fmt, target) {
                return Some(Err(e));
            }
            Some(Ok(Value::str(runtime::format_sprintf(&fmt, Some(target)))))
        }
        _ if pair_key_value(target).is_some() => Some(Err(
            runtime::methods_signature_errors::builtin_method_no_match(target, "fmt", args),
        )),
        // A separator on a scalar: `fmt` takes at most one argument there.
        _ => Some(Err(RuntimeError::new(
            "Too many positionals passed; expected 1 or 2 arguments but got 3",
        ))),
    }
}

/// Whether only the interpreter has the text of `v`: an object that may have
/// a `Str` of its own, a value whose `Str` warns or dies, or code to run.
// Cost: O(1).
fn fmt_text_needs_coercion(v: &Value) -> bool {
    match v.view() {
        ValueView::Instance { class_name, .. } => {
            crate::value::DispatchShape::from_instance_class(class_name).is_none()
                || crate::builtins::methods_0arg::temporal::carries_formatter(v)
        }
        ValueView::Rat(_, d) | ValueView::FatRat(_, d) => d == 0,
        ValueView::Package(..)
        | ValueView::Nil
        | ValueView::Mixin(..)
        | ValueView::CustomType { .. }
        | ValueView::CustomTypeInstance(_)
        | ValueView::Regex(_)
        | ValueView::RegexWithAdverbs(_)
        | ValueView::Junction { .. }
        | ValueView::Proxy { .. }
        | ValueView::Sub(_)
        | ValueView::WeakSub(_)
        | ValueView::Routine { .. } => true,
        _ => false,
    }
}

/// Whether `.fmt` without a format meets a value whose text only the
/// interpreter has: a user `.Str`, or the warning of an undefined value.
// Cost: O(e), e = elements, nested lists included.
fn fmt_default_needs_coercion(target: &Value) -> bool {
    if let Some(entries) = associative_entries(target) {
        return entries
            .iter()
            .any(|(k, v)| fmt_text_needs_coercion(k) || fmt_text_needs_coercion(v));
    }
    if let Some((k, v)) = pair_key_value(target) {
        return fmt_text_needs_coercion(&k) || fmt_text_needs_coercion(&v);
    }
    match target.as_list_items() {
        Some(items) if fmt_joinable_target(target) => items.iter().any(|item| {
            if is_fmt_nested_list(item) || pair_key_value(item).is_some() {
                fmt_default_needs_coercion(item)
            } else {
                fmt_text_needs_coercion(item)
            }
        }),
        _ => !fmt_joinable_target(target) && fmt_text_needs_coercion(target),
    }
}

/// `.fmt` with no argument: a pair formats as `key\tvalue` (an associative
/// collection one per line), a positional collection joins its items with a
/// space, anything else is its `%s`.
// Cost: O(n), n = chars of the rendering.
fn fmt_default(target: &Value) -> Option<Result<Value, RuntimeError>> {
    if fmt_default_needs_coercion(target) {
        return None;
    }
    let rendered = match target.view() {
        _ if let Some(entries) = associative_entries(target) => entries
            .into_iter()
            .map(|entry| runtime::format_sprintf_args("%s\t%s", &[entry.0, entry.1]))
            .collect::<Vec<_>>()
            .join("\n"),
        ValueView::Pair(..) | ValueView::ValuePair(..) => {
            return fmt_native(target, &[Value::str_from("%s\t%s")]);
        }
        // A quant hash formats its pairs, one per line.
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
            return fmt_native(target, &[Value::str_from("%s\t%s")]);
        }
        _ if fmt_joinable_target(target) => runtime::value_to_list(target)
            .into_iter()
            .map(|item| fmt_default_item(&item))
            .collect::<Vec<_>>()
            .join(" "),
        _ => runtime::format_sprintf("%s", Some(target)),
    };
    Some(Ok(Value::str(rendered)))
}
