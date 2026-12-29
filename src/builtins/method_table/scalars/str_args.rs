//! `Str`'s and `Cool`'s text methods that take an argument or return another
//! type (ADR-11276 §9.74): `samecase`, `samemark`, `indent` and `encode` on
//! both owners (with an encoding, a normalization form and `:replacement`, an
//! interpreter row); `parse-base`, `substr-eq`, `naive-word-wrapper`, `Date` and
//! `DateTime` on `Str`; `encode` on `Uni`.
//!
//! As in `str.rs`, a `Cool` row points at the `Str` row's handler, which reads
//! the receiver through `with_str` (a `Str` is borrowed, anything else
//! stringified, which is what Rakudo's `Cool` candidate does). Each handler is
//! the one implementation: the cascade arms that still answer receivers with no
//! shape (an allomorph, a `Cool` subclass instance) call it too.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::grapheme_index::{with_str, with_str_index};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

macro_rules! row {
    ($owner:literal, $name:literal, $arity:literal, $handler:expr) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: $arity,
            handler: $handler,
            flags: RowFlags::NONE,
            named: &[],
        }
    };
}

/// The named arguments `encode` binds (`Str.encode`'s signature);
/// `translate-nl` and `strict` are accepted, the platform newline mode decides
/// the translation, as the cascade always did.
const ENCODE_NAMED: &[&str] = &["replacement", "strict", "translate-nl"];

/// `.encode($encoding)` and `.encode($encoding, $nf)`: an interpreter row, as
/// `Blob.decode` is (the encoding registry and the newline mode are the
/// interpreter's).
macro_rules! encode_row {
    ($owner:literal, $arity:literal) => {
        MethodRow {
            owner: $owner,
            name: "encode",
            arity: $arity,
            handler: Handler::Interp(encode_with),
            flags: RowFlags::NONE,
            named: ENCODE_NAMED,
        }
    };
}

/// The rows `Str` and `Cool` both declare.
macro_rules! shared_rows {
    ($owner:literal) => {
        &[
            row!($owner, "samecase", 1, Handler::Pure(samecase)),
            row!($owner, "samemark", 1, Handler::Pure(samemark)),
            row!($owner, "samespace", 1, Handler::Pure(samespace)),
            // `indent(*)` (Whatever) takes the common indentation away.
            MethodRow {
                owner: $owner,
                name: "indent",
                arity: 1,
                handler: Handler::Pure(indent),
                flags: RowFlags::ANY_ARGS,
                named: &[],
            },
            row!($owner, "encode", 0, Handler::Pure(encode)),
            encode_row!($owner, 1),
            encode_row!($owner, 2),
        ]
    };
}

pub(super) static COOL_ROWS: &[MethodRow] = shared_rows!("Cool");
/// `Cool.fmt($format = '%s')` (§9.76): the collections' `fmt` routine.
pub(super) static COOL_FMT_ROWS: &[MethodRow] = &[
    row!("Cool", "fmt", 0, Handler::Narrow(fmt)),
    row!("Cool", "fmt", 1, Handler::Narrow(fmt)),
    MethodRow {
        owner: "Cool",
        name: "fmt",
        arity: 2,
        handler: Handler::Narrow(fmt_separator_refusal),
        flags: RowFlags::ANY_ARGS.or(RowFlags::TYPE_OBJECT_OK),
        named: &[],
    },
];
pub(super) static STR_SHARED_ROWS: &[MethodRow] = shared_rows!("Str");
pub(super) static STR_ROWS: &[MethodRow] = &[
    row!("Str", "Stringy", 0, Handler::Pure(stringy)),
    // `ANY_ARGS`: an `IntStr` radix binds `Int:D` (§9.103), and any other
    // argument is the bind failure the handler raises.
    MethodRow {
        owner: "Str",
        name: "parse-base",
        arity: 1,
        handler: Handler::Narrow(parse_base),
        flags: RowFlags::ANY_ARGS.or(RowFlags::TYPE_OBJECT_OK),
        named: &[],
    },
    row!("Str", "Date", 0, Handler::Narrow(date)),
    row!("Str", "DateTime", 0, Handler::Narrow(date_time)),
    MethodRow {
        owner: "Str",
        name: "naive-word-wrapper",
        arity: 0,
        handler: Handler::Named(naive_word_wrapper),
        flags: RowFlags::NONE,
        named: &["indent", "max"],
    },
];
pub(super) static UNI_ROWS: &[MethodRow] = &[row!("Uni", "encode", 0, Handler::Pure(uni_encode))];

/// `Cool.fmt` and `Cool.fmt($format)`: [`fmt_native`](crate::builtins::fmt_native),
/// which every arity cascade and the collections' `fmt` rows also call.
// Cost: O(f + n), f = chars of the format, n = chars of the rendering.
fn fmt(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    crate::builtins::fmt_native(target, args)
}

/// `.fmt($format, $separator)` of a type object or a value that is no list:
/// only a list has a candidate with a separator.
// Cost: O(1).
fn fmt_separator_refusal(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let is_list = || {
        ["Positional", "Associative", "Iterable"]
            .iter()
            .any(|role| {
                crate::runtime::Interpreter::type_matches(
                    role,
                    &crate::value::what_type_name(target),
                )
            })
    };
    let lone = target.is_package_value() || !is_list();
    lone.then(|| {
        Err(crate::runtime::methods_signature_errors::builtin_method_no_match(target, "fmt", args))
    })
}

/// `Str.Stringy`: the string itself.
// Cost: O(1) (the value is shared, not copied).
fn stringy(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(target.clone())
}

/// `.samecase($pattern)`: the receiver with each character cased like the
/// pattern's character at the same position (the last one repeats).
// Cost: O(n + m), n = chars of the invocant, m = chars of the pattern.
pub(crate) fn samecase(target: &Value, args: &[Value]) -> Result<Value, RuntimeError> {
    let pattern = args[0].to_string_value();
    Ok(with_str(target, |s| {
        Value::str(crate::builtins::samecase_string(s, &pattern))
    }))
}

/// `.samemark($source)`: the receiver's base characters with the source's marks.
// Cost: O(n + m), n = chars of the invocant, m = chars of the mark source.
pub(crate) fn samemark(target: &Value, args: &[Value]) -> Result<Value, RuntimeError> {
    let source = args[0].to_string_value();
    Ok(with_str(target, |s| {
        Value::str(crate::builtins::samemark_string(s, &source))
    }))
}

/// `.samespace($pattern)`: the receiver with each run of whitespace taken from
/// the pattern's run at the same place; a run beyond the pattern's stays.
// Cost: O(n + m), n = bytes of the invocant, m = bytes of the pattern.
pub(crate) fn samespace(target: &Value, args: &[Value]) -> Result<Value, RuntimeError> {
    let pattern = args[0].to_string_value();
    Ok(with_str(target, |s| {
        Value::str(crate::vm::vm_string_regex_ops::samespace_replace(
            s, &pattern,
        ))
    }))
}

/// `.indent($steps)`: each line's leading whitespace widened or narrowed by
/// `$steps` columns (`*` removes the common indent). Removing more than a line
/// has warns, with the result as the warning's resumption value.
// Cost: O(n + L * s), n = chars of the invocant, L = lines, s = |steps|.
pub(crate) fn indent(target: &Value, args: &[Value]) -> Result<Value, RuntimeError> {
    let (result, warning) = with_str(target, |s| {
        crate::builtins::methods_narg::indent::str_indent(s, &args[0])
    })?;
    match warning {
        Some(message) => Err(RuntimeError::warn_signal_with_resume(
            message,
            Value::str(result),
        )),
        None => Ok(Value::str(result)),
    }
}

/// `.encode`: the receiver's UTF-8 bytes as a `utf8` blob (a `Uni`'s as a
/// `Buf`, see [`uni_encode`]).
// Cost: O(n), n = bytes of the invocant.
pub(crate) fn encode(target: &Value, args: &[Value]) -> Result<Value, RuntimeError> {
    if let ValueView::Uni(_) = target.view() {
        return uni_encode(target, args);
    }
    // `Str.encode` unboxes the invocant, which a type object cannot be.
    if let ValueView::Package(name) = target.view() {
        return Err(RuntimeError::new(format!(
            "Cannot unbox a type object ({}) to a str.",
            crate::value::user_facing_type_name(name.as_str())
        )));
    }
    Ok(with_str(target, |s| {
        // A doubled marker is one literal U+10FFFD (ADR-17800).
        let exposed = crate::grapheme_break::unescape_literal_marker(s);
        crate::value::value_buf::make_buf_from_bytes(crate::sym!("utf8"), exposed.as_bytes())
    }))
}

/// `.encode($encoding, $nf?, :$replacement)`:
/// [`Interpreter::dispatch_encode`], the one encoder the late `Cool.encode`
/// row (a type object, a receiver with no shape) also calls.
// Cost: O(n + p + r), n = input bytes, p = replacement bytes, r = output bytes.
fn encode_with(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let mut all = Vec::with_capacity(args.len() + named.pairs().len());
    all.extend(args.iter().cloned());
    all.extend(named.pairs().iter().cloned());
    Some(interp.dispatch_encode(target, &all))
}

/// `Uni.encode`: the codepoints as they are (no normalization), UTF-8
/// encoded into a `Buf`, as Rakudo's `Uni.encode` answers.
// Cost: O(n), n = codepoints.
fn uni_encode(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    match target.view() {
        ValueView::Uni(u) => Ok(crate::value::value_buf::make_buf_from_u8(
            u.text().as_bytes(),
        )),
        _ => Err(RuntimeError::new("Uni.encode: receiver is not a Uni")),
    }
}

/// Rakudo's `Str.parse-base` candidates, as its `X::Multi::NoMatch` lists them.
const PARSE_BASE_CANDIDATES: [&str; 3] = [
    "(Str:D $:: Int:D $radix, *%_ --> Numeric:D)",
    "(Str:D $:: \"camel\", *%_ --> Int:D)",
    "(Str:D $:: \"beer\", *%_ --> Int:D)",
];

/// `Str.parse-base($radix)`: the number the string spells in that radix.
/// The radix is an `Int:D`, or the name of a binary notation (`"camel"`,
/// `"beer"`); any other is `X::Multi::NoMatch`.
// Cost: see `parse_base` (src/builtins/parse_base.rs).
pub(crate) fn parse_base(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    // An `IntStr` is an `Int`: its number is the radix.
    let radix_arg = match args[0].view() {
        ValueView::Mixin(inner, mixins)
            if mixins.contains_key("Str") && matches!(inner.view(), ValueView::Int(_)) =>
        {
            inner
        }
        _ => &args[0],
    };
    let invocant_concrete = !matches!(target.view(), ValueView::Package(_));
    let radix = match radix_arg.view() {
        ValueView::Int(radix) if invocant_concrete => radix,
        ValueView::BigInt(radix) if invocant_concrete => {
            return Some(Ok(crate::builtins::parse_base::big_radix_out_of_range(
                &radix,
            )));
        }
        ValueView::Str(name)
            if invocant_concrete
                && let Some(digits) = crate::builtins::parse_base::named_binary_digits(&name) =>
        {
            return Some(with_str(target, |s| {
                Ok(crate::builtins::parse_base::parse_named_binary(s, digits))
            }));
        }
        _ => {
            let arg_type = match args[0].view() {
                ValueView::Package(_) | ValueView::Instance { .. } | ValueView::Mixin(..) => {
                    crate::value::types::what_type_name(&args[0])
                }
                _ => crate::runtime::utils::value_type_name(&args[0]).to_string(),
            };
            let smiley = if crate::runtime::types::value_is_defined(&args[0]) {
                ":D"
            } else {
                ":U"
            };
            return Some(Err(
                crate::runtime::methods_signature_errors::make_multi_no_match_error_detailed(
                    "parse-base",
                    "Str",
                    invocant_concrete,
                    &format!("{arg_type}{smiley}"),
                    &PARSE_BASE_CANDIDATES.map(str::to_string),
                ),
            ));
        }
    };
    Some(with_str(target, |s| {
        Ok(crate::builtins::parse_base::parse_base(s, radix))
    }))
}

/// `Str.substr-eq($needle, $pos = 0)`: whether the needle occurs at grapheme
/// position `$pos`. A position past the end is `False`, as in Rakudo. Only a
/// non-negative `Int` position binds: a negative one (an `X::OutOfRange`
/// `Failure`), a `WhateverCode` and a numeric string take the interpreter's
/// position resolution.
// Cost: O(m) amortized, m = chars of the needle, once the invocant's grapheme
// index is cached (`$pos` is resolved through it).
pub(crate) fn substr_eq(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let pos = match args.get(1).map(|pos| pos.view()) {
        None => 0,
        Some(ValueView::Int(pos)) if pos >= 0 => pos as usize,
        Some(_) => return None,
    };
    let needle = args[0].to_string_value();
    with_str_index(target, |text, idx| {
        let eq = pos <= idx.len()
            && crate::builtins::str_prim::eq_at(
                text,
                idx,
                pos,
                &needle,
                crate::builtins::str_prim::Fold::Exact,
            );
        Some(Ok(Value::truth(eq)))
    })
}

/// `Str.Date`: the `Date` an ISO `yyyy-mm-dd` string names.
// Cost: O(n), n = chars of the invocant.
pub(crate) fn date(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    use crate::builtins::methods_0arg::temporal::{make_date, parse_date_string};
    let ValueView::Str(s) = target.view() else {
        return None;
    };
    Some(parse_date_string(&s).map(|(y, m, d)| make_date(y, m, d)))
}

/// `Str.DateTime`: the `DateTime` an ISO string names; a bare `yyyy-mm-dd` is
/// midnight UTC.
// Cost: O(n), n = chars of the invocant.
pub(crate) fn date_time(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    use crate::builtins::methods_0arg::temporal::{make_datetime, parse_datetime_string};
    let ValueView::Str(s) = target.view() else {
        return None;
    };
    // A date-only string is a DateTime at midnight UTC; one that is not a
    // timestamp at all is refused as a DateTime string, not a Date one.
    Some(parse_datetime_string(&s).map(make_datetime))
}

/// `Str.naive-word-wrapper(:$max, :$indent)`.
// Cost: O(n), n = bytes of the invocant.
fn naive_word_wrapper(
    target: &Value,
    _args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let pairs: Vec<&Value> = named.pairs().iter().collect();
    crate::builtins::naive_word_wrapper::native_naive_word_wrapper(target, &pairs)
}
