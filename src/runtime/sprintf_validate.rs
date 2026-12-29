use crate::value::{RuntimeError, Value, ValueView};

/// Build rakudo's `X::Str::Sprintf::Directives::Count` message: the directive
/// count (`args_used`) is pluralized simply, the supplied count (`args_have`)
/// renders `0` as "no argument was" / `1` as "1 argument was" / `n` as
/// "n arguments were", the format is echoed after a newline, and the
/// interpolated-`$` hint is appended when fewer arguments were supplied than
/// directives expect.
pub(crate) fn directives_count_message(fmt: &str, args_used: usize, args_have: usize) -> String {
    let (have_count, have_unit, have_verb) = match args_have {
        0 => ("no".to_string(), "argument", "was"),
        1 => ("1".to_string(), "argument", "was"),
        n => (n.to_string(), "arguments", "were"),
    };
    let hint = if args_have < args_used {
        " Are you using an interpolated '$'?"
    } else {
        ""
    };
    // Rakudo word-wraps the whole message (the format is echoed inline, so a
    // long format wraps inside its own text).
    wrap_words(
        &format!(
            "Your printf-style directives specify {} argument{}, but {} {} {} supplied to format '{}'.{}",
            args_used,
            if args_used == 1 { "" } else { "s" },
            have_count,
            have_unit,
            have_verb,
            fmt,
            hint,
        ),
        71,
    )
}

/// Greedy word wrap at `width` columns, breaking only at single spaces, the
/// way rakudo wraps the `X::Str::Sprintf::Directives::Unsupported` message.
/// A word longer than `width` stays whole on its own line.
// Cost: O(n), n = chars of `text`.
fn wrap_words(text: &str, width: usize) -> String {
    let mut out = String::with_capacity(text.len() + 2);
    let mut line_len = 0usize;
    for (i, word) in text.split_whitespace().enumerate() {
        let w = word.chars().count();
        if i > 0 {
            if line_len + 1 + w > width {
                out.push('\n');
                line_len = 0;
            } else {
                out.push(' ');
                line_len += 1;
            }
        }
        out.push_str(word);
        line_len += w;
    }
    out
}

/// The argument a `*` width or precision reads when it names one (`*2$`), as an
/// index from 0; `pos` stands after the `*` and moves past the name. Only 6.e
/// has the form.
// Cost: O(d), d = digits of the index.
pub(super) fn take_star_index(bytes: &[u8], pos: &mut usize, v6e: bool) -> Option<usize> {
    let rest = bytes.get(*pos..).filter(|_| v6e)?;
    let digits = rest.iter().take_while(|b| b.is_ascii_digit()).count();
    if rest.get(digits) != Some(&b'$') {
        return None;
    }
    let index: usize = std::str::from_utf8(&rest[..digits]).ok()?.parse().ok()?;
    let index = index.checked_sub(1)?;
    *pos += digits + 1;
    Some(index)
}

/// Count the number of arguments a sprintf-style format string consumes.
/// This is the number of directives (excluding `%%`), counting `*` width/precision
/// as additional sequential args, and using the highest positional index when
/// `N$` positional directives are used. Used for `Format.count` / `Format.arity`.
// Cost: O(n), n = bytes of the format.
pub(crate) fn sprintf_directive_count(fmt: &str) -> usize {
    let (sequential_args, max_positional, uses_positional) = directive_tally(fmt);
    if super::sprintf::v6e_active() {
        max_positional.max(sequential_args)
    } else if uses_positional {
        max_positional
    } else {
        sequential_args
    }
}

/// Whether a directive of `fmt` names its argument (`%2$s`), which lets a call
/// pass more arguments than the format reads.
// Cost: O(n), n = bytes of the format.
pub(crate) fn sprintf_names_arguments(fmt: &str) -> bool {
    directive_tally(fmt).2
}

/// The arguments a format consumes in order, leaving out every explicitly
/// indexed (`N$`) directive: what `nqp::sprintfdirectives` answers
/// (`"%s %1$s %s"` is 2, `"%2$s %1$d"` is 0 -- measured).
// Cost: O(n), n = bytes of the format.
pub(crate) fn sprintf_sequential_count(fmt: &str) -> usize {
    directive_tally(fmt).0
}

/// One walk over a format's directives: (args consumed in order, highest
/// explicit `N$` index, whether any directive was explicitly indexed).
fn directive_tally(fmt: &str) -> (usize, usize, bool) {
    let bytes = fmt.as_bytes();
    let len = bytes.len();
    let mut pos = 0usize;
    let mut sequential_args = 0usize;
    let mut max_positional = 0usize;
    let mut uses_positional = false;
    let v6e = super::sprintf::v6e_active();
    while pos < len {
        if bytes[pos] != b'%' {
            pos += 1;
            continue;
        }
        pos += 1; // skip '%'
        if pos < len && bytes[pos] == b'%' {
            pos += 1;
            continue;
        }
        // Positional argument specifier: N$
        let mut positional_arg = None;
        {
            let start = pos;
            while pos < len && bytes[pos].is_ascii_digit() {
                pos += 1;
            }
            if pos > start && pos < len && bytes[pos] == b'$' {
                let n: usize = fmt[start..pos].parse().unwrap_or(0);
                positional_arg = Some(n);
                uses_positional = true;
                pos += 1;
            } else {
                pos = start;
            }
        }
        // Flags
        while pos < len {
            let b = bytes[pos];
            if b == b'-' || b == b'+' || b == b' ' || b == b'#' || b == b'0' {
                pos += 1;
            } else {
                break;
            }
        }
        // Width
        if pos < len && bytes[pos] == b'*' {
            pos += 1;
            match take_star_index(bytes, &mut pos, v6e) {
                Some(index) => {
                    uses_positional = true;
                    max_positional = max_positional.max(index + 1);
                }
                None => sequential_args += 1,
            }
        } else {
            while pos < len && bytes[pos].is_ascii_digit() {
                pos += 1;
            }
        }
        // Precision
        if pos < len && bytes[pos] == b'.' {
            pos += 1;
            if pos < len && bytes[pos] == b'*' {
                pos += 1;
                match take_star_index(bytes, &mut pos, v6e) {
                    Some(index) => {
                        uses_positional = true;
                        max_positional = max_positional.max(index + 1);
                    }
                    None => sequential_args += 1,
                }
            } else {
                while pos < len && bytes[pos].is_ascii_digit() {
                    pos += 1;
                }
            }
        }
        // Conversion specifier
        if pos < len {
            pos += 1;
            // `%5%` pads a percent sign and reads no argument.
            if bytes[pos - 1] == b'%' {
                continue;
            }
        }
        if let Some(p) = positional_arg {
            if p > max_positional {
                max_positional = p;
            }
        } else {
            sequential_args += 1;
        }
    }
    (sequential_args, max_positional, uses_positional)
}

/// The refusal of `directive` in the format `fmt`.
// Cost: O(n), n = length of the format.
fn unsupported_directive(directive: &str, fmt: &str) -> RuntimeError {
    let message = wrap_words(
        &format!("Directive {directive} is not valid in sprintf format '{fmt}'"),
        71,
    );
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("directive".to_string(), Value::str(directive.to_string()));
    attrs.insert("sequence".to_string(), Value::str(fmt.to_string()));
    attrs.insert("message".to_string(), Value::str(message.clone()));
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Str::Sprintf::Directives::Unsupported"),
        attrs,
    )));
    err
}

/// Validate sprintf format directives. Throws typed exceptions for:
/// - Unsupported directives (X::Str::Sprintf::Directives::Unsupported)
/// - Arg count mismatch (X::Str::Sprintf::Directives::Count)
pub(crate) fn validate_sprintf_directives(fmt: &str, arg_count: usize) -> Result<(), RuntimeError> {
    let bytes = fmt.as_bytes();
    let len = bytes.len();
    let mut pos = 0usize;
    let mut sequential_args = 0usize;
    let mut uses_positional = false;
    let mut max_positional = 0usize;
    let v6e = super::sprintf::v6e_active();
    while pos < len {
        if bytes[pos] != b'%' {
            pos += 1;
            continue;
        }
        pos += 1; // skip '%'
        if pos < len && bytes[pos] == b'%' {
            pos += 1;
            continue;
        }
        // Check for positional argument specifier: N$ (digits followed by '$')
        let mut positional_arg = false;
        {
            let start = pos;
            while pos < len && bytes[pos].is_ascii_digit() {
                pos += 1;
            }
            if pos > start && pos < len && bytes[pos] == b'$' {
                positional_arg = true;
                uses_positional = true;
                let index = fmt[start..pos].parse().unwrap_or(0);
                max_positional = max_positional.max(index);
                pos += 1; // skip '$'
                if v6e && index == 0 {
                    return Err(unsupported_directive(&fmt[start..pos], fmt));
                }
            } else {
                pos = start; // reset
            }
        }
        // Everything from here through the conversion char is the "directive"
        // reported in X::Str::Sprintf::Directives::Unsupported (Raku includes
        // flags / width / the vector flag in `.directive`, e.g. `%5vd` reports
        // directive `5vd`).
                // Skip flags
        while pos < len {
            let b = bytes[pos];
            if b == b'-' || b == b'+' || b == b' ' || b == b'#' || b == b'0' {
                pos += 1;
            } else {
                break;
            }
        }
        // Skip width
        if pos < len && bytes[pos] == b'*' {
            pos += 1;
            match take_star_index(bytes, &mut pos, v6e) {
                Some(index) => {
                    uses_positional = true;
                    max_positional = max_positional.max(index + 1);
                }
                None => sequential_args += 1,
            }
        } else {
            while pos < len && bytes[pos].is_ascii_digit() {
                pos += 1;
            }
        }
        // `%5%` is a percent sign in a field, which takes no index or precision.
        if !positional_arg && pos < len && bytes[pos] == b'%' {
            pos += 1;
            continue;
        }
        if v6e && positional_arg && pos < len && bytes[pos] == b'%' {
            return Err(unsupported_directive("%", fmt));
        }
        // Skip precision
        let precision = pos < len && bytes[pos] == b'.';
        if precision {
            pos += 1;
            if pos < len && bytes[pos] == b'*' {
                pos += 1;
                match take_star_index(bytes, &mut pos, v6e) {
                    Some(index) => {
                        uses_positional = true;
                        max_positional = max_positional.max(index + 1);
                    }
                    None => sequential_args += 1,
                }
            } else {
                while pos < len && bytes[pos].is_ascii_digit() {
                    pos += 1;
                }
            }
        }
        // Perl 5 vector flag (`%vd`, `%5vd`, ...) is not supported in Raku and
        // makes the whole directive invalid regardless of the following spec.
        let vector_flag = pos < len && (bytes[pos] == b'v' || bytes[pos] == b'V');
        if vector_flag {
            pos += 1;
        }
        // Read the conversion char as a full UTF-8 scalar so `pos` always lands
        // on a char boundary (the directive may be a non-ASCII char such as
        // `%♥`, which must still slice cleanly into `.directive` / `.sequence`).
        let spec = if pos < len {
            let s = fmt[pos..].chars().next().unwrap();
            pos += s.len_utf8();
            s
        } else {
            '?'
        };
        // A character and an unsigned number take no precision.
        if vector_flag
            || precision && matches!(spec, 'u' | 'c')
            || !matches!(
                spec,
                's' | 'd'
                    | 'i'
                    | 'u'
                    | 'x'
                    | 'X'
                    | 'o'
                    | 'b'
                    | 'B'
                    | 'f'
                    | 'F'
                    | 'e'
                    | 'E'
                    | 'g'
                    | 'G'
                    | 'a'
                    | 'A'
                    | 'c'
            )
        {
            // Measured against rakudo 2026.09: `.directive` is the format
            // string without its FIRST character -- `%5vd` gives `5vd`, but
            // `a%qb` gives `%qb` and `%ld a big number` gives `ld a big
            // number`, whatever the offending directive is -- and `.sequence`
            // is the full format. The message wraps at 71 columns.
            let directive = fmt.chars().next().map_or("", |c| &fmt[c.len_utf8()..]);
            return Err(unsupported_directive(directive, fmt));
        }
        if !positional_arg {
            sequential_args += 1;
        }
    }
    // 6.e needs the arguments the explicit indices name too.
    let expected_args = if v6e {
        sequential_args.max(max_positional)
    } else {
        sequential_args
    };
    // An explicit index can name any argument, so a format with one may leave
    // arguments out, or read one that is not there (it formats as undefined).
    let fits = if uses_positional {
        arg_count >= expected_args
    } else {
        arg_count == expected_args
    };
    if !fits {
        let message = directives_count_message(fmt, expected_args, arg_count);
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("args-have".to_string(), Value::int(arg_count as i64));
        attrs.insert("args-used".to_string(), Value::int(expected_args as i64));
        attrs.insert("message".to_string(), Value::str(message.clone()));
        let mut err = RuntimeError::new(message);
        err.exception = Some(Box::new(Value::make_instance(
            crate::sym!("X::Str::Sprintf::Directives::Count"),
            attrs,
        )));
        return Err(err);
    }
    Ok(())
}

/// The checks of a call that formats `args`: the directives, their number, and
/// the arguments' types. Rakudo reads the format from left to right and counts
/// at the end, so an argument that a directive before the mistake refuses is
/// reported first.
// Cost: O(f + a), f = length of the format, a = size of the Str arguments.
pub(crate) fn validate_sprintf_call(fmt: &str, args: &[Value]) -> Result<(), RuntimeError> {
    let directives = validate_sprintf_directives(fmt, args.len());
    if directives.is_err() && args.iter().any(Value::is_str_value) {
        validate_sprintf_arg_types(fmt, args)?;
    }
    directives
}

/// Validate that argument types are compatible with their corresponding directives.
/// Throws X::Str::Sprintf::Directives::BadType for incompatible types (e.g., Junction with %d).
pub(crate) fn validate_sprintf_arg_types(fmt: &str, args: &[Value]) -> Result<(), RuntimeError> {
    let bytes = fmt.as_bytes();
    let len = bytes.len();
    let mut pos = 0usize;
    let mut arg_index = 0usize;
    let v6e = super::sprintf::v6e_active();
    while pos < len {
        if bytes[pos] != b'%' {
            pos += 1;
            continue;
        }
        pos += 1;
        if pos < len && bytes[pos] == b'%' {
            pos += 1;
            continue;
        }
        // Check for positional argument specifier: N$
        let mut positional_arg: Option<usize> = None;
        {
            let start = pos;
            while pos < len && bytes[pos].is_ascii_digit() {
                pos += 1;
            }
            if pos > start && pos < len && bytes[pos] == b'$' {
                let n: usize = fmt[start..pos].parse().unwrap_or(1);
                positional_arg = Some(n.wrapping_sub(1));
                pos += 1;
            } else {
                pos = start;
            }
        }
        // Skip flags
        while pos < len {
            let b = bytes[pos];
            if b == b'-' || b == b'+' || b == b' ' || b == b'#' || b == b'0' {
                pos += 1;
            } else {
                break;
            }
        }
        // Skip width
        if pos < len && bytes[pos] == b'*' {
            pos += 1;
            if take_star_index(bytes, &mut pos, v6e).is_none() {
                arg_index += 1;
            }
        } else {
            while pos < len && bytes[pos].is_ascii_digit() {
                pos += 1;
            }
        }
        // Skip precision
        let mut negative_precision = false;
        if pos < len && bytes[pos] == b'.' {
            pos += 1;
            if pos < len && bytes[pos] == b'*' {
                pos += 1;
                if take_star_index(bytes, &mut pos, v6e).is_none() {
                    // To 6.e a negative one is none, as in C.
                    negative_precision =
                        !v6e && super::sprintf::star_count(args.get(arg_index)) < 0;
                    arg_index += 1;
                }
            } else {
                while pos < len && bytes[pos].is_ascii_digit() {
                    pos += 1;
                }
            }
        }
        let spec = if pos < len {
            let s = fmt[pos..].chars().next().unwrap();
            pos += s.len_utf8();
            s
        } else {
            '?'
        };
        if spec == '%' {
            continue;
        }
        // A negative `*` precision is none for a string or an integer; a float
        // directive has no meaning for it.
        if negative_precision
            && !matches!(spec, 's' | 'd' | 'i' | 'b' | 'B' | 'o' | 'x' | 'X')
        {
            let message = format!("Directive %{spec} does not take a negative precision");
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("directive".to_string(), Value::str(spec.to_string()));
            attrs.insert("message".to_string(), Value::str(message.clone()));
            let mut err = RuntimeError::new(message);
            err.exception = Some(Box::new(Value::make_instance(
                crate::sym!("X::Str::Sprintf::Directives::BadType"),
                attrs,
            )));
            return Err(err);
        }
        // Nothing after a letter that is no directive is read.
        if !matches!(spec, 's' | 'a' | 'A') && numeric_directive_base(spec).is_none() {
            break;
        }
        let effective_index = positional_arg.unwrap_or(arg_index);
        if let Some(arg) = args.get(effective_index)
            && matches!(arg.view(), ValueView::Junction { .. })
        {
            let type_name = "Junction";
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("type".to_string(), Value::str(type_name.to_string()));
            attrs.insert("directive".to_string(), Value::str(format!("%{}", spec)));
            attrs.insert(
                "message".to_string(),
                Value::str(format!(
                    "Directive %{} not applicable for type {}",
                    spec, type_name
                )),
            );
            let mut err = RuntimeError::new(format!(
                "Directive %{} not applicable for type {}",
                spec, type_name
            ));
            err.exception = Some(Box::new(Value::make_instance(
                crate::sym!("X::Str::Sprintf::Directives::BadType"),
                attrs,
            )));
            return Err(err);
        }
        if spec == 's'
            && let Some(arg) = args.get(effective_index)
        {
            super::utils::check_str_coercion_zero_denominator(arg)?;
        }
        // A `Str` that is no number cannot feed a numeric directive: Rakudo
        // numifies it and, on failure, throws `BadType` with the directive's
        // base spelling (`%X` and `%i` report `%x` and `%d`).
        if let Some(arg) = args.get(effective_index)
            && arg.is_str_value()
            && let Some(base) =
                numeric_directive_base(spec).or(matches!(spec, 'a' | 'A').then_some('a'))
            && let Some(Ok(numeric)) = crate::builtins::methods_0arg::native_method_0arg(
                arg,
                crate::sym!("Numeric"),
            )
            && crate::value::failure_class::is_failure_value(&numeric)
        {
            // The probe's Failure is consumed here, not left to warn on drop.
            numeric.mark_failure_handled();
            return Err(directive_bad_type(base, "Str", arg, fmt, args));
        }
        if spec == 'c'
            && let Some(arg) = args.get(effective_index)
            && matches!(arg.view(), ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Num(_)
                | ValueView::Rat(..) | ValueView::FatRat(..) | ValueView::BigRat(..))
            && super::sprintf_coerce::code_point(arg).is_none()
        {
            let type_name = crate::value::what_type_name(arg);
            return Err(directive_bad_type('c', &type_name, arg, fmt, args));
        }
        // `%u` has no way to write a negative number.
        if spec == 'u'
            && let Some(arg) = args.get(effective_index)
            && matches!(arg.view(), ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Num(_)
                | ValueView::Rat(..) | ValueView::FatRat(..) | ValueView::BigRat(..) | ValueView::Str(_))
            && super::sprintf::star_count(Some(arg)) < 0
        {
            let type_name = crate::value::what_type_name(arg);
            return Err(directive_bad_type('u', &type_name, arg, fmt, args));
        }
        if positional_arg.is_none() {
            arg_index += 1;
        }
    }
    Ok(())
}

/// The error of a numeric directive (`base`, see [`numeric_directive_base`])
/// of `fmt` whose argument `value`, of type `type_name`, is no number it can
/// write. The message shows the beginning of the arguments `args`.
// Cost: O(f + a), f = length of the format, a = size of the arguments.
pub(super) fn directive_bad_type(
    base: char,
    type_name: &str,
    value: &Value,
    fmt: &str,
    args: &[Value],
) -> RuntimeError {
    let mut shown: Vec<String> = args.iter().map(crate::value::raku_repr::raku_value).collect();
    if shown.len() == 1 {
        shown.push(String::new());
    }
    let mut list = format!("({}).IterationBuffer", shown.join(", ").trim_end());
    if list.chars().count() > 23 {
        list = list.chars().take(20).chain("...".chars()).collect();
    }
    let text = format!(
        "Directive %{base} not applicable for value of type {type_name} ({list}) in format '{fmt}'"
    );
    let message = wrap_words(&text.replace('\n', " "), 71);
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("type".to_string(), Value::str(type_name.to_string()));
    attrs.insert("directive".to_string(), Value::str(base.to_string()));
    attrs.insert("value".to_string(), value.clone());
    attrs.insert("message".to_string(), Value::str(message.clone()));
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Str::Sprintf::Directives::BadType"),
        attrs,
    )));
    err
}

/// The directive letter Rakudo reports for a numeric sprintf directive that
/// rejected its argument, or `None` for a directive taking any value.
pub(super) fn numeric_directive_base(spec: char) -> Option<char> {
    match spec {
        'd' | 'i' => Some('d'),
        'u' => Some('u'),
        'x' | 'X' => Some('x'),
        'o' => Some('o'),
        'b' | 'B' => Some('b'),
        'e' | 'E' => Some('e'),
        'f' | 'F' => Some('f'),
        'g' | 'G' => Some('g'),
        'c' => Some('c'),
        _ => None,
    }
}

/// Collect `(arg_index, conversion_spec)` for each value-consuming directive, so
/// the caller can dispatch a user-defined coercion method on Instance/Package args
/// before the pure formatter (which only knows `to_string_value`/`.gist`/numeric
/// unbox) runs: `%s` → `.Str`, integer directives → `.Int`, float directives →
/// `.Numeric`. Mirrors `validate_sprintf_arg_types`' directive walk (flags/width/
/// precision/`*`/positional `N$`); a `*` width/precision arg is counted (so the
/// effective index stays aligned) but reported with spec `*` for the caller to skip.
pub(crate) fn sprintf_arg_specs(fmt: &str) -> Vec<(usize, char)> {
    let bytes = fmt.as_bytes();
    let len = bytes.len();
    let mut pos = 0usize;
    let mut arg_index = 0usize;
    let v6e = super::sprintf::v6e_active();
    let mut out = Vec::new();
    while pos < len {
        if bytes[pos] != b'%' {
            pos += 1;
            continue;
        }
        pos += 1;
        if pos < len && bytes[pos] == b'%' {
            pos += 1;
            continue;
        }
        let mut positional_arg: Option<usize> = None;
        {
            let start = pos;
            while pos < len && bytes[pos].is_ascii_digit() {
                pos += 1;
            }
            if pos > start && pos < len && bytes[pos] == b'$' {
                let n: usize = fmt[start..pos].parse().unwrap_or(1);
                positional_arg = Some(n.wrapping_sub(1));
                pos += 1;
            } else {
                pos = start;
            }
        }
        // Skip flags
        while pos < len {
            let b = bytes[pos];
            if b == b'-' || b == b'+' || b == b' ' || b == b'#' || b == b'0' {
                pos += 1;
            } else {
                break;
            }
        }
        // Skip width (a `*` consumes an arg)
        if pos < len && bytes[pos] == b'*' {
            pos += 1;
            let at = take_star_index(bytes, &mut pos, v6e).unwrap_or_else(|| {
                arg_index += 1;
                arg_index - 1
            });
            out.push((at, '*'));
        } else {
            while pos < len && bytes[pos].is_ascii_digit() {
                pos += 1;
            }
        }
        // Skip precision (a `.*` consumes an arg)
        if pos < len && bytes[pos] == b'.' {
            pos += 1;
            if pos < len && bytes[pos] == b'*' {
                pos += 1;
                let at = take_star_index(bytes, &mut pos, v6e).unwrap_or_else(|| {
                    arg_index += 1;
                    arg_index - 1
                });
                out.push((at, '*'));
            } else {
                while pos < len && bytes[pos].is_ascii_digit() {
                    pos += 1;
                }
            }
        }
        let spec = if pos < len {
            let s = fmt[pos..].chars().next().unwrap();
            pos += s.len_utf8();
            s
        } else {
            '?'
        };
        if spec == '%' {
            continue;
        }
        let effective_index = positional_arg.unwrap_or(arg_index);
        out.push((effective_index, spec));
        if positional_arg.is_none() {
            arg_index += 1;
        }
    }
    out
}
