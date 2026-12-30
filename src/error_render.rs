//! Render a [`RuntimeError`] the way the CLI prints it to stderr.
//!
//! This lives in the library (not `main.rs`) so the in-process `is_run` /
//! `run` test helpers can produce byte-identical stderr to a real subprocess:
//! parse errors render as `===SORRY!===` with a caret snippet, runtime errors
//! with a backtrace render Raku-style (`message\n  in block <unit> at ...`).

use crate::value::{RuntimeError, Value, ValueView};

/// Extract a short, human-readable summary from a verbose parse error message.
/// The parser produces messages like:
///   "Confused. parse error at line 1, column 1: expected expected statement ..."
/// We extract a cleaner version for display.
fn short_parse_message(msg: &str) -> String {
    // A message written in the `"X::Type: text"` convention already *is* the
    // diagnosis; rakudo prints only the text ("Missing block"), with the class
    // reachable through `$!`. Drop the class prefix for display.
    if let Some((_, text)) = RuntimeError::split_typed_message_convention(msg) {
        return text.to_string();
    }
    // Remember the "Confused" marker: rakudo renders "Confused" as the SORRY
    // message body and roast checks stderr for it (S02-one-pass-parsing/misc.t),
    // so it is re-prefixed onto the simplified message below.
    let confused = msg.starts_with("Confused.");
    let body = msg.strip_prefix("Confused. ").unwrap_or(msg);

    // Strip " \u{2014} near: ..." suffix (em-dash followed by near)
    let body = body
        .find("\u{2014} near:")
        .map(|i| body[..i].trim_end())
        .or_else(|| body.find(" — near:").map(|i| body[..i].trim_end()))
        .unwrap_or(body);

    // Strip "parse error at line N, column M: " prefix to get the core message
    let core = if let Some(pos) = body.find(": expected ") {
        &body[pos + 2..] // skip ": " to get "expected ..."
    } else if let Some(pos) = body.find(": unparsed ") {
        &body[pos + 2..]
    } else {
        body
    };

    // Remove duplicate "expected expected" from Display wrapping
    let core = core
        .strip_prefix("expected expected ")
        .map(|rest| format!("expected {}", rest))
        .unwrap_or_else(|| core.to_string());

    // Strip internal location details like "at line N (after M stmts)"
    let core = strip_internal_location(&core);

    // Simplify long alternative lists
    let simplified = simplify_expected_list(&core);
    // A diagnosis with a reason renders as just the reason, as rakudo's
    // `X::Syntax::Confused.message` does ("Two terms in a row"); only the raw
    // parser-expectation fallback keeps the "Confused" marker.
    if confused && body.starts_with("parse error") {
        format!("Confused. {}", simplified)
    } else {
        simplified
    }
}

/// Strip internal location details like "at line N (after M stmts)" from parse messages.
fn strip_internal_location(msg: &str) -> String {
    let mut result = msg.to_string();
    let mut from = 0;
    while let Some(start) = result[from..].find(" at line ").map(|at| from + at) {
        // "(corresponding starter was at line 2)" is the diagnosis itself, and
        // so is "nosuch used at line 1".
        if result[..start].ends_with("starter was") || result[..start].ends_with(" used") {
            from = start + 1;
            continue;
        }
        let rest = &result[start + " at line ".len()..];
        // The line of the opening bracket is part of the message.
        if result[..start].ends_with(" was") {
            break;
        }
        let digit_end = rest
            .find(|c: char| !c.is_ascii_digit())
            .unwrap_or(rest.len());
        if digit_end == 0 {
            break;
        }
        let mut end = start + " at line ".len() + digit_end;
        // Check for optional " (after N stmts)"
        let after_digits = &result[end..];
        if after_digits.starts_with(" (after ")
            && let Some(paren_close) = after_digits.find(')')
        {
            end += paren_close + 1;
        }
        result = format!("{}{}", &result[..start], &result[end..]);
    }
    result
}

/// Trim long "expected X or Y or Z or ..." lists to a reasonable length.
fn simplify_expected_list(msg: &str) -> String {
    if let Some(pos) = msg.rfind(": expected ") {
        let prefix = &msg[..pos];
        let alternatives = &msg[pos + 11..]; // after ": expected "
        let parts: Vec<&str> = alternatives.split(" or ").collect();
        if parts.len() > 5 {
            let kept: Vec<&str> = parts[..5].to_vec();
            return format!("{}: expected {} or ...", prefix, kept.join(" or "));
        }
    }
    msg.to_string()
}

/// Format a parse error with a source code snippet and caret indicator,
/// matching Raku's ===SORRY!=== format.
pub fn format_parse_error(err: &RuntimeError, source: &str, program_name: &str) -> String {
    let mut out = String::new();

    // Several sorrows of one compile (rakudo's `X::Comp::Group`): a bare
    // header, then each error with its own position.
    if !err.grouped().is_empty() || !err.other_worries().is_empty() {
        out.push_str("===SORRY!===\n");
        for (i, one) in std::iter::once(err).chain(err.grouped()).enumerate() {
            if i > 0 {
                out.push('\n');
            }
            push_positioned(&mut out, one, source, program_name);
        }
        if !err.other_worries().is_empty() {
            out.push_str("\nOther potential difficulties:\n");
            out.push_str(&err.other_worries().join("\n"));
        } else {
            out.push('\n');
        }
        return out;
    }

    // rakudo dies of an unknown parent, and of what the argument of a
    // variable's trait dies of, with a plain exception, which names no place.
    let plain = err.exception.as_deref().is_some_and(|exception| {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = exception.view()
        else {
            return false;
        };
        class_name.as_str() == "X::Inheritance::UnknownParent"
            || (err.line().is_none()
                && !crate::builtin_types::ancestry::builtin_type_is_a(
                    class_name.as_str(),
                    "X::Comp",
                )
                && !attributes.as_map().contains_key("is-compile-time"))
    });
    if plain {
        return format!("===SORRY!===\n{}", short_parse_message(&err.message));
    }

    out.push_str(&format!(
        "===SORRY!=== Error while compiling {}\n",
        program_name
    ));

    // An undeclared-symbol report (`Undeclared routine:` / `routines:` /
    // `name:`) already names each symbol's line; rakudo prints it as is,
    // with no source snippet, and a blank line after it.
    if let Some(report) = undeclared_report(&err.message) {
        out.push_str(report);
        out.push('\n');
        return out;
    }

    push_positioned(&mut out, err, source, program_name);

    let details = err.exception.as_deref().and_then(|exception| {
        let unit = Some(program_name);
        crate::builtins::method_table::begin_time_details(exception, unit)
    });
    if let Some(details) = details {
        out.push('\n');
        out.push_str(&details);
    }

    if let Some(hint) = err.hint() {
        out.push('\n');
        out.push_str(hint);
    }

    out
}

/// The report of undeclared routines or names `message` is, if it is one.
// Cost: O(1).
fn undeclared_report(message: &str) -> Option<&str> {
    let body =
        RuntimeError::split_typed_message_convention(message).map_or(message, |(_, text)| text);
    (body.starts_with("Undeclared routine") || body.starts_with("Undeclared name")).then_some(body)
}

/// A program's compile error that rakudo raises as a plain `die` in the
/// compiler: a bare heading and the message. A typed error is kept.
// Cost: O(m), m = length of the message.
pub(crate) fn untyped_compile_error(err: RuntimeError) -> RuntimeError {
    if err.exception.is_some() {
        return err;
    }
    let mut attrs = std::collections::HashMap::new();
    attrs.insert(
        "message".to_string(),
        Value::str(format!("===SORRY!===\n{}", err.message)),
    );
    // A compile-time report has no frames to show.
    attrs.insert("backtrace".to_string(), Value::NIL);
    RuntimeError::from_exception_value(Value::make_instance(crate::sym!("X::Comp::Group"), attrs))
}

/// One compile error's message, `at FILE:LINE` and source snippet.
// Cost: O(s), s = length of `source`.
fn push_positioned(out: &mut String, err: &RuntimeError, source: &str, program_name: &str) {
    // An undeclared-symbol report names each symbol's line itself.
    if let Some(report) = undeclared_report(&err.message) {
        out.push_str(report);
        out.push('\n');
        return;
    }
    let short_msg = short_parse_message(&err.message);
    out.push_str(&short_msg);
    out.push('\n');

    if let Some(line) = err.line() {
        out.push_str(&format!("at {}:{}\n", program_name, line));

        // The `------>` snippet normally echoes the same position as `at
        // FILE:LINE`, but "Two terms in a row across lines" is the one
        // failure where rakudo's own snippet points somewhere else (the end
        // of the previous line, not the line just reported) -- see
        // `RuntimeErrorCold::echo_line` (#8329).
        let echo_line = err.echo_line().unwrap_or(line);
        let source_lines: Vec<&str> = source.lines().collect();
        if echo_line >= 1 && echo_line <= source_lines.len() {
            let col = err.echo_column().or(err.column()).unwrap_or(1);
            let (pre, post) = crate::source_excerpt::prepost_of_pos(
                source_lines[echo_line - 1],
                col.saturating_sub(1),
            );
            out.push_str(&format!("------> {pre}<HERE>{post}"));
        } else if echo_line == source_lines.len() + 1 && source.ends_with('\n') {
            // The end of a file that ends its last line.
            out.push_str("------> <BOL><HERE><EOL>");
        }
        push_expected(out, err);
    }
}

/// What the exception says the compiler expected instead (`.highexpect`).
// Cost: O(e), e = length of the expectations.
fn push_expected(out: &mut String, err: &RuntimeError) {
    let attribute = |exception: &crate::value::Value, name: &str| match exception.view() {
        ValueView::Instance { attributes, .. } => attributes.as_map().get(name).cloned(),
        _ => None,
    };
    let Some(exception) = err.exception.as_deref() else {
        return;
    };
    // An error grouped with the unit's worries is the panic of its group.
    let expected = attribute(exception, "highexpect")
        .or_else(|| attribute(&attribute(exception, "panic")?, "highexpect"))
        .map(|expected| crate::value::to_list::value_to_list(&expected))
        .unwrap_or_default();
    if !expected.is_empty() {
        out.push_str("\n    expecting any of:");
    }
    for one in expected {
        out.push_str(&format!("\n        {}", one.to_string_value()));
    }
}

/// Render an error exactly as the CLI prints it to stderr (without the
/// trailing newline). `prefix` is "Parse error" or "Runtime error".
pub fn render_error(
    prefix: &str,
    err: &RuntimeError,
    source: Option<&str>,
    program_name: Option<&str>,
) -> String {
    render_error_with_message(prefix, err, &err.message, source, program_name)
}

/// [`render_error`] with the message text supplied by the caller, for an error
/// whose exception computes its text lazily (a user `method message`).
pub fn render_error_with_message(
    prefix: &str,
    err: &RuntimeError,
    message: &str,
    source: Option<&str>,
    program_name: Option<&str>,
) -> String {
    // For runtime errors with a backtrace, use the Raku-style format:
    // message\n  in sub foo at file line N\n  in block <unit> at file line N
    if err.backtrace().is_some() && err.code().is_none() {
        let mut out = message.to_string();
        if let Some(bt) = err.backtrace() {
            // `Backtrace.Str` ends each frame with a newline.
            out.push('\n');
            out.push_str(bt.trim_end_matches('\n'));
            out.push('\n');
        }
        return out;
    }

    // A parse failure inside a `use`d module carries its own file/source
    // (set by `parse_module_source`): its line/column are relative to that
    // module, not to the entry-point script, so prefer them over whatever
    // the CLI passed in — otherwise the error renders under the wrong file
    // name with a source snippet sliced from the wrong text (or none at all,
    // if the entry-point source happens to be shorter than the module's
    // failing line number).
    let (source, program_name) = match (err.source_text(), err.source_file()) {
        (Some(text), Some(file)) => (Some(text), Some(file)),
        _ => (source, program_name),
    };

    // For parse errors with source context, show a nice snippet
    if let (Some(code), Some(src), Some(name)) = (err.code(), source, program_name)
        && code.is_parse()
    {
        return format_parse_error(err, src, name);
    }

    let mut out = format!("{}: {}", prefix, message);
    if let Some(line) = err.line() {
        if let Some(col) = err.column() {
            out.push_str(&format!("\n  at line {}, column {}", line, col));
        } else {
            out.push_str(&format!("\n  at line {}", line));
        }
    }
    if let Some(hint) = err.hint() {
        out.push_str(&format!("\n  hint: {}", hint));
    }
    out
}
