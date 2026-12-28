use super::methods_string_index::Search;
use super::*;

/// Truncate an already-numeric `Value` towards zero.
fn numeric_value_to_i64(val: &Value) -> i64 {
    match val.view() {
        ValueView::Int(i) => i,
        ValueView::Num(f) => f as i64,
        ValueView::Rat(n, d) | ValueView::FatRat(n, d) if d != 0 => n / d,
        ValueView::BigInt(b) if num_traits::Signed::is_negative(b.as_ref()) => i64::MIN,
        ValueView::BigInt(_) => i64::MAX,
        ValueView::Bool(b) => i64::from(b),
        _ => 0,
    }
}

/// Numify a `Cool` offset/length argument of `substr` the way rakudo's
/// `Cool.substr` candidate does: the value is coerced with `.Int`, so a numeric
/// string is parsed (`"3.7"` is 3, `" 4 "` is 4) and a `Bool` becomes 0/1.
/// A string that is not a valid number raises `X::Str::Numeric`, matching raku
/// (`"abc".substr(0, "abc")` dies rather than silently taking the whole rest).
fn substr_cool_to_i64(val: &Value) -> Result<i64, RuntimeError> {
    if let Some(s) = val.as_str() {
        let trimmed = s.trim();
        if trimmed.is_empty() {
            return Ok(0);
        }
        return match crate::runtime::str_numeric::parse_raku_str_to_numeric(trimmed) {
            Some(numeric) => Ok(numeric_value_to_i64(&numeric)),
            None => {
                let (pos, reason) =
                    crate::runtime::str_numeric::str_numeric_failure(s).unwrap_or((
                        0,
                        "base-10 number must begin with valid digits or '.'".into(),
                    ));
                let indicator = crate::runtime::str_numeric::build_source_indicator(s, pos);
                Err(RuntimeError::typed_msg(
                    "X::Str::Numeric",
                    format!("Cannot convert string to number: {reason} {indicator}"),
                ))
            }
        };
    }
    Ok(numeric_value_to_i64(&crate::runtime::coerce_to_numeric(
        val.clone(),
    )))
}

/// Whether the argument `arg` of `substr` limits the length: it is no adverb,
/// and neither `*` nor `Inf`.
// Cost: O(1).
pub(super) fn is_length(arg: &Value) -> bool {
    match arg.view() {
        ValueView::Pair(..) | ValueView::Whatever => false,
        ValueView::Num(length) => length != f64::INFINITY,
        _ => true,
    }
}

impl Interpreter {
    // Cost: O(m) amortized, m = chars of the needle, once the invocant's
    // grapheme index is cached (`$pos` is resolved through it).
    pub(crate) fn dispatch_substr_eq(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // Separate positional and named args
        let mut positional: Vec<Value> = Vec::new();
        let mut ignore_case = false;
        let mut ignore_mark = false;
        for arg in args {
            if let ValueView::Pair(key, value) = arg.view() {
                match key.as_str() {
                    "i" | "ignorecase" => ignore_case = value.truthy(),
                    "m" | "ignoremark" => ignore_mark = value.truthy(),
                    _ => {}
                }
            } else {
                positional.push(arg.clone());
            }
        }
        if positional.is_empty() {
            return Err(RuntimeError::new(
                "Too few positionals passed to 'substr-eq'",
            ));
        }
        // Type objects (Package) as needle should throw
        if let ValueView::Package(type_name) = positional[0].view() {
            return Err(RuntimeError::new(format!(
                "Cannot resolve caller substr-eq({}:U)",
                type_name
            )));
        }
        // Positions are graphemes, like `substr` (codepoints used to be
        // counted here, so `"q\x[301]a".substr-eq("a", 1)` was False).
        let (text, idx) = crate::builtins::grapheme_index::str_and_index(&target);
        let needle = match self.regex_str_coercion(&positional[0]) {
            Some(text) => text?.to_string_value(),
            None => positional[0].to_string_value(),
        };
        let start = match positional.get(1) {
            None => 0,
            Some(pos) => {
                // `*-1` is resolved against the length first.
                let resolved = match pos.view() {
                    ValueView::Sub(_) => {
                        self.call_sub_value(pos.clone(), vec![Value::int(idx.len() as i64)])?
                    }
                    _ => pos.clone(),
                };
                match self.bind_search_position(Search::SubstrEq, &resolved, idx.len())? {
                    Ok(start) => start,
                    Err(failure) => return Ok(failure),
                }
            }
        };
        // A position past the end cannot match.
        let eq = start <= idx.len()
            && crate::builtins::str_prim::eq_at(
                &text,
                &idx,
                start,
                &needle,
                crate::builtins::str_prim::Fold::new(ignore_case, ignore_mark),
            );
        Ok(Value::truth(eq))
    }

    // Cost: O(k) amortized, k = chars returned, once the invocant's grapheme
    // index is cached (built in O(n) on first use, `grapheme_index`).
    pub(crate) fn dispatch_substr(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // Positions are resolved against the cached grapheme index, so a
        // `substr` costs O(result), not O(invocant) (#9140).
        let (s, idx) = crate::builtins::grapheme_index::str_and_index(&target);
        let total_len = idx.len();
        let slice = |start: usize, end: usize| {
            let (b0, b1) = idx.byte_range(&s, start, end.saturating_sub(start));
            // Shares the invocant's buffer (`StrBody::slice_of`).
            Value::str_from_body(crate::value::StrBody::slice_of(&s, b0, b1))
        };

        // Check if first arg is a Range — handle substr($str, 6..8) form.
        // Beside a length it is a count, as any other list (`*` and `Inf` are
        // no length).
        let has_length = args.get(1).is_some_and(is_length);
        if let Some(first_arg) = args.first()
            && !has_length
            && let Some((range_start, range_end)) =
                self.substr_extract_range(first_arg, total_len)?
        {
            if range_start < 0 || range_start as usize > total_len {
                return Ok(substr_out_of_range_failure(
                    "Start argument to substr",
                    range_start,
                    &format!("0..{total_len}"),
                ));
            }
            let start = range_start as usize;
            let chars = range_end.saturating_sub(range_start);
            return match chars {
                // rakudo hands -1 on to the primitive, where it stands for the
                // rest of the string: `substr(3..1)`.
                -1 => Ok(slice(start, total_len)),
                chars if chars < 0 => Err(RuntimeError::new(format!(
                    "Substring length ({chars}) cannot be negative"
                ))),
                _ => Ok(slice(start, (range_end as usize).min(total_len))),
            };
        }

        // First arg: start position
        let start_raw: i64 = if let Some(pos) = args.first() {
            self.substr_resolve_position(pos, total_len)?
        } else {
            0
        };

        // A WhateverCode start already resolved against the length, so a
        // negative start here is out of range, as is one past the end: rakudo
        // fails with X::OutOfRange rather than counting from the end.
        let start = start_raw;
        if start < 0 || start as usize > total_len {
            return Ok(substr_out_of_range_failure(
                "Start argument to substr",
                start,
                &format!("0..{total_len}"),
            ));
        }

        let start = start as usize;

        // Second arg: length (can be Int, WhateverCode/Sub, Num/Inf, or absent)
        let end = if let Some(len_val) = args.get(1) {
            // An itemized argument keeps its `Scalar` (see
            // `substr_resolve_position`), and a parameter's container cell
            // (`Int:D $l is copy` passed straight through) is read through.
            let len_owned = len_val.deref_container();
            let len_val = len_owned.descalarize();
            match len_val.view() {
                ValueView::Int(i) if i < 0 => {
                    return Ok(substr_out_of_range_failure(
                        "Number of characters argument to substr",
                        i,
                        "0..^Inf",
                    ));
                }
                ValueView::Int(i) => {
                    let len = i as usize;
                    (start + len).min(total_len)
                }
                ValueView::Num(f) if f.is_infinite() && f > 0.0 => total_len,
                ValueView::Num(f) => {
                    let len = (f as i64).max(0) as usize;
                    (start + len).min(total_len)
                }
                ValueView::Rat(n, d) if d != 0 => {
                    let len = (n / d).max(0) as usize;
                    (start + len).min(total_len)
                }
                ValueView::Sub(..) => {
                    // WhateverCode: call with remaining length to get actual length
                    let remaining = if start <= total_len {
                        (total_len - start) as i64
                    } else {
                        0
                    };
                    let result =
                        self.eval_call_on_value(len_val.clone(), vec![Value::int(remaining)])?;
                    let len = substr_cool_to_i64(&result.deref_container())?;
                    if len < 0 {
                        return Ok(substr_out_of_range_failure(
                            "Number of characters argument to substr",
                            len,
                            "0..^Inf",
                        ));
                    }
                    start.saturating_add(len as usize).min(total_len)
                }
                // A `Cool` length (`"3"`, `True`, an Int-valued enum) is numified
                // the way rakudo's `Cool.substr` candidate does. This is what
                // makes raku's own colon-call gotcha reproduce:
                // `$band.substr: 0, 3 .uc` parses as `$band.substr(0, "3")`.
                ValueView::Str(_) | ValueView::Bool(_) | ValueView::Enum { .. } => {
                    let len = substr_cool_to_i64(len_val)?.max(0) as usize;
                    (start + len).min(total_len)
                }
                _ => total_len, // default: take rest
            }
        } else {
            total_len // no length: take rest
        };

        Ok(slice(start, end))
    }

    /// Resolve a position argument to an i64, handling Int, Num, Rat, BigInt, WhateverCode/Sub.
    pub(crate) fn substr_resolve_position(
        &mut self,
        pos: &Value,
        total_len: usize,
    ) -> Result<i64, RuntimeError> {
        // See `substr_extract_range`: an itemized argument keeps its `Scalar`.
        let pos_owned = pos.deref_container();
        let pos = pos_owned.descalarize();
        match pos.view() {
            ValueView::Int(i) => Ok(i),
            ValueView::Num(f) => Ok(f as i64),
            ValueView::Rat(n, d) if d != 0 => Ok(n / d),
            ValueView::BigInt(b) => {
                if b.as_ref() > &num_bigint::BigInt::from(i64::MAX)
                    || b.as_ref() < &num_bigint::BigInt::from(i64::MIN)
                {
                    Err(self.out_of_range_error(Value::bigint((**b).clone())))
                } else {
                    Ok(b.to_string().parse::<i64>().unwrap_or(0))
                }
            }
            ValueView::Sub(..) => {
                // WhateverCode/Callable: call with total_len to resolve position
                let result =
                    self.eval_call_on_value(pos.clone(), vec![Value::int(total_len as i64)])?;
                substr_cool_to_i64(&result.deref_container())
            }
            // A `Cool` offset is numified like rakudo's `Cool.substr`: `"3.7"`
            // truncates to 3 and `" 4 "` is 4, rather than failing a strict
            // `i64` parse and silently starting at 0.
            // A list counts its elements.
            ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Enum { .. }
            | ValueView::Array(..)
            | ValueView::Hash(_) => substr_cool_to_i64(pos),
            _ if pos.is_range() => {
                let count = crate::runtime::coerce_to_numeric(pos.clone());
                if !count.to_f64().is_finite()
                    || crate::builtins::methods_0arg::is_lazy_count_source(pos)
                {
                    return Err(RuntimeError::cannot_convert_number(f64::INFINITY, "Int"));
                }
                Ok(numeric_value_to_i64(&count))
            }
            _ => Ok(pos.to_string_value().parse::<i64>().unwrap_or(0)),
        }
    }

    /// The first position of a Range argument of `substr` and the one behind its
    /// last, which may lie outside the string or ahead of the first; `None` for
    /// any other value.
    // Cost: O(1), plus the call of a `*-1` endpoint.
    pub(crate) fn substr_extract_range(
        &mut self,
        val: &Value,
        total_len: usize,
    ) -> Result<Option<(i64, i64)>, RuntimeError> {
        // A `$`-held Range is itemized (`my $r = 1..3`), so the argument arrives
        // wrapped in a `Scalar`. Read through it before asking "is this a
        // Range?" — otherwise `$s.substr($r)` silently fell to the "not a Range"
        // default and took the whole rest of the string.
        let val = val.descalarize();
        match val.view() {
            ValueView::Range(a, b) => Ok(Some((a, b.saturating_add(1)))),
            ValueView::RangeExcl(a, b) => Ok(Some((a, b))),
            ValueView::RangeExclStart(a, b) => {
                Ok(Some((a.saturating_add(1), b.saturating_add(1))))
            }
            ValueView::RangeExclBoth(a, b) => Ok(Some((a.saturating_add(1), b))),
            ValueView::GenericRange {
                start,
                end,
                excl_start,
                excl_end,
            } => {
                let s = self.substr_resolve_position(start, total_len)?;
                // An open end (`3..*`, `3..Inf`) resolves to a very large
                // position; the callers clamp it to the string.
                let e = self.substr_resolve_position(end, total_len)?;
                Ok(Some((
                    s.saturating_add(i64::from(excl_start)),
                    e.saturating_add(i64::from(!excl_end)),
                )))
            }
            _ => Ok(None),
        }
    }

}

/// The error of an assignment to a `substr` that starts at `start`, outside a
/// string of `len` characters.
// Cost: O(1).
pub(super) fn substr_start_out_of_range(start: i64, len: usize) -> RuntimeError {
    let exception = substr_out_of_range("Start argument to substr", start, &format!("0..{len}"));
    RuntimeError::from_exception_value(exception)
}

/// The error of an assignment to a `substr` of a negative length.
// Cost: O(1).
pub(super) fn substr_length_out_of_range(length: i64) -> RuntimeError {
    RuntimeError::from_exception_value(substr_out_of_range(
        "Number of characters argument to substr",
        length,
        "0..^Inf",
    ))
}

/// A Failure wrapping rakudo's X::OutOfRange for a substr argument
/// (`what`) that is out of `range`, with its hint to index relative to
/// the end.
// Cost: O(1).
fn substr_out_of_range_failure(what: &str, got: i64, range: &str) -> Value {
    let mut failure_attrs = std::collections::HashMap::new();
    failure_attrs.insert("exception".to_string(), substr_out_of_range(what, got, range));
    failure_attrs.insert("handled".to_string(), Value::FALSE);
    crate::value::failure_class::new_failure(failure_attrs)
}

/// The `X::OutOfRange` of the argument `what` of `substr`.
// Cost: O(1).
fn substr_out_of_range(what: &str, got: i64, range: &str) -> Value {
    let mut ex_attrs = std::collections::HashMap::new();
    ex_attrs.insert("what".to_string(), Value::str(what.to_string()));
    ex_attrs.insert("got".to_string(), Value::str(got.to_string()));
    ex_attrs.insert("range".to_string(), Value::str(range.to_string()));
    ex_attrs.insert(
        "comment".to_string(),
        Value::str(format!(
            "use *-{} if you want to index relative to the end",
            got.unsigned_abs()
        )),
    );
    Value::make_instance(crate::sym!("X::OutOfRange"), ex_attrs)
}
