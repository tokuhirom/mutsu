//! Skipping a delimited Pod block (`=begin TYPE` ... `=end TYPE`) (#18369).
//!
//! The parser skips Pod; what it skips decides what executes. As in rakudo,
//! the `=end TYPE` that closes a delimited block is written at the `=begin`'s
//! own indentation:
//!
//! - inside a verbatim block (`code`, `input`, `output`, `comment`, `data`)
//!   any other directive, an indented `=end`/`=begin` included, is text, so
//!   the block runs to the `=end` at its own indentation;
//! - inside any other block, a `=begin` nests at its own indentation (an
//!   indented `=begin pod` / `=end pod` pair inside a `=begin pod`, as
//!   Pod::Load's SYNOPSIS has), an `=end` of another type at the innermost
//!   open block's indentation is `X::Syntax::Pod::BeginWithoutEnd`, and an
//!   `=end` at another indentation is the RakuDoc syntax error rakudo raises
//!   (`X::Syntax::InfixInTermPosition`), as is a block that is never closed.

use super::helpers::{
    names_a_directive, parse_pod_directive_line, pod_begin_with_directive_error,
    pod_begin_without_identifier_error,
};
use super::parse_result::{PError, PResult};
use std::cell::Cell;

/// The blocks whose body is text: a directive inside one is not a directive.
const VERBATIM: &[&str] = &["code", "input", "output", "comment", "data"];

/// Skip the body of the `=begin target` block at `construct`, from `body`
/// (the line after the `=begin` line) to past its closing `=end target`;
/// `margin` is the `=begin`'s indentation.
// Cost: O(n), n = length of the block's body.
pub(super) fn skip_body<'a>(
    construct: &'a str,
    body: &'a str,
    target: &str,
    margin: &str,
) -> PResult<'a, &'a str> {
    let mut remaining = body;
    // The type and the indentation of every open block, the outermost first.
    let mut open: Vec<(&str, &str)> = vec![(target, margin)];
    while !remaining.is_empty() {
        let line_end = remaining.find('\n').unwrap_or(remaining.len());
        let line = &remaining[..line_end];
        let next = remaining.get(line_end + 1..).unwrap_or_default();
        let indent = &line[..line.len() - line.trim_start().len()];
        let (innermost, block_indent) = open.last().copied().unwrap_or((target, margin));
        let closes = indent == block_indent;
        match parse_pod_directive_line(line) {
            Some(("end", kind)) if closes && kind == innermost => {
                open.pop();
                if open.is_empty() {
                    return Ok((next, ""));
                }
            }
            _ if VERBATIM.contains(&innermost) || innermost == "ignore" => {}
            Some(("end", kind)) if closes => {
                return Err(wrong_end_error(construct, innermost, block_indent, kind));
            }
            Some(("end", _)) => return Err(misplaced_end_error(remaining, innermost)),
            Some((directive @ ("begin" | "for"), kind)) if names_a_directive(kind) => {
                let at = &remaining[indent.len()..];
                return Err(pod_begin_with_directive_error(at, directive, kind));
            }
            Some(("row" | "column" | "cell", _) | ("begin" | "for", "cell"))
                if open.iter().all(|(kind, _)| *kind != "table") =>
            {
                if let Some(error) = outside_table_error(&remaining[indent.len()..]) {
                    return Err(error);
                }
            }
            // Directives that need a name, or that end the unit's code.
            Some((directive @ ("begin" | "for"), "")) => {
                return Err(pod_begin_without_identifier_error(
                    &remaining[indent.len() + 1 + directive.len()..],
                ));
            }
            Some(("finish", _)) => return Err(misplaced_end_error(construct, target)),
            // `=foo:x` is neither a directive nor text.
            None if is_malformed_directive(line) => {
                return Err(misplaced_end_error(construct, target));
            }
            Some((directive, kind)) if !header_is_whole(remaining, directive, kind, indent) => {
                return Err(misplaced_end_error(construct, target));
            }
            Some(("begin", kind)) if !kind.is_empty() => open.push((kind, indent)),
            _ => {}
        }
        remaining = next;
    }
    if open.last().is_some_and(|(kind, _)| *kind == "ignore") {
        return Ok(("", ""));
    }
    Err(misplaced_end_error(construct, target))
}

/// Whether `line` opens like a directive and is none (`=foo:x`, `=3`): it is no
/// text of a paragraph either.
// Cost: O(l), l = length of the line.
pub(super) fn is_malformed_directive(line: &str) -> bool {
    line.trim_start()
        .strip_prefix('=')
        .is_some_and(|name| name.starts_with(char::is_alphanumeric))
        && parse_pod_directive_line(line).is_none()
}

/// The error of `text`, a statement that opens with `=` behind other code on
/// its line, where no Pod can start.
// Cost: O(l), l = length of the line.
pub(super) fn inside_line_error(text: &str) -> Option<PError> {
    let after = text.strip_prefix('=')?;
    match parse_pod_directive_line(text.lines().next()?)? {
        ("begin", target) if !target.is_empty() => Some(header_error(
            text,
            "begin",
            after.trim_start_matches("begin").trim_start(),
        )),
        ("begin" | "for", _) => Some(nameless_error(text)),
        ("end", target) if !target.is_empty() => Some(orphan_end_error(text, target)),
        ("end", _) => Some(nameless_error(text)),
        _ => Some(PError::fatal_infix_in_term_position("=", after)),
    }
}

/// The error of a part of a table (`=row`, `=column`, `=cell`, `=begin cell`,
/// `=for cell`) that opens `construct` where no table is open, as rakudo words
/// it; `None` when another directive does.
// Cost: O(l), l = length of the line.
pub(super) fn outside_table_error(construct: &str) -> Option<PError> {
    let line = construct.lines().next()?;
    let part = match parse_pod_directive_line(line)? {
        (part @ ("row" | "column" | "cell"), _) => &line[..1 + part.len()],
        ("begin" | "for", "cell") => &line[..line.find("cell")? + "cell".len()],
        _ => return None,
    };
    Some(PError::fatal_at(
        format!("{part} outside of table"),
        construct,
    ))
}

/// Whether the header of the `directive` that opens `lines`, its block named
/// `kind`, holds nothing but its own parts. A block with such a header is not
/// closed for rakudo, nor are the blocks around it.
// Cost: O(n), n = length of the header.
fn header_is_whole(lines: &str, directive: &str, kind: &str, margin: &str) -> bool {
    let checked = match directive {
        "begin" | "for" => !kind.is_empty(),
        "alias" | "config" | "counter" | "place" => true,
        _ => false,
    };
    !checked
        || crate::rakuast::pod_unit::header_end(
            directive,
            &lines[margin.len() + 1 + directive.len()..],
            margin,
        )
        .is_some()
}

/// The error of a `=begin` or `=for` whose header `named` (the text after the
/// directive) holds more than a name and its configuration.
// Cost: O(l), l = length of the line.
pub(super) fn header_error(construct: &str, directive: &str, named: &str) -> PError {
    if directive == "begin" {
        let header = named.lines().next().unwrap_or_default();
        return misplaced_end_error(construct, header.trim_end());
    }
    nameless_error(construct)
}

/// The error of a marker without the name it needs.
// Cost: O(1).
pub(super) fn nameless_error(construct: &str) -> PError {
    syntax_error(
        construct,
        "An error in RakuDoc syntax is suspected. Perhaps the name on a '=for' marker was \
         forgotten? Alternately, an infix '=' was seen where a term was expected."
            .to_string(),
    )
}

thread_local! {
    /// The block checked last (its address, its length): the parser skips the
    /// same blanks once per alternative it tries.
    static CHECKED: Cell<(usize, usize)> = const { Cell::new((0, 0)) };
}

/// Report what is wrong with the text of the Pod block between `construct`
/// (its `=`, `margin` before it) and `after`: a formatting code without its
/// end, a table without data.
// Cost: O(n), n = length of the block; O(1) when asked again.
pub(super) fn check_block<'a>(margin: &str, construct: &'a str, after: &str) -> PResult<'a, ()> {
    let text = &construct[..construct.len() - after.len()];
    let key = (text.as_ptr() as usize, text.len());
    // Only a formatting code or a table can be wrong.
    if !(text.contains(['<', '«']) || text.contains("table")) || CHECKED.get() == key {
        return Ok((construct, ()));
    }
    match crate::rakuast::pod_unit::check(&format!("{margin}{text}")) {
        Ok(()) => {
            CHECKED.set(key);
            Ok((construct, ()))
        }
        Err(why) => Err(PError::fatal_at(why.message.to_string(), construct)),
    }
}

/// `X::Syntax::Pod::BeginWithoutEnd`: the `=end` of another block where the
/// one of `kind` belongs.
// Cost: O(1).
fn wrong_end_error(construct: &str, kind: &str, indent: &str, instead: &str) -> PError {
    let msg = if instead.is_empty() {
        format!("'=begin' not terminated by matching '{indent}=end {kind}'")
    } else {
        format!(
            "Expected \"=end {kind}\" to terminate \"=begin {kind}\"; found \"=end {instead}\" \
             instead."
        )
    };
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    for (name, value) in [
        ("message", msg.as_str()),
        ("type", kind),
        ("spaces", indent),
        ("instead", instead),
    ] {
        attrs.insert(
            name,
            crate::ast::compile_error::ErrAttr::str(value.to_string()),
        );
    }
    let ex = crate::ast::compile_error::CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Syntax::Pod::BeginWithoutEnd"),
        attrs,
    );
    let mut err = PError::fatal_with_exception(msg, Box::new(ex));
    err.remaining_len = Some(construct.len());
    err
}

/// An `=end target` with no open `=begin target`: rakudo's RakuDoc syntax
/// error, reported at that line (`construct` starts at its `=`).
// Cost: O(1).
pub(super) fn orphan_end_error(construct: &str, target: &str) -> PError {
    syntax_error(
        construct,
        format!(
            "An error in RakuDoc syntax is suspected. Perhaps a '=begin {target}' marker was \
             forgotten or was improperly nested? Alternately, an infix '=' was seen where a \
             term was expected."
        ),
    )
}

/// An `=end target` at another indentation than its block's `=begin`:
/// rakudo's RakuDoc syntax error, reported at that line.
// Cost: O(1).
fn misplaced_end_error(construct: &str, target: &str) -> PError {
    syntax_error(
        construct,
        format!(
            "An error in RakuDoc syntax is suspected. Perhaps an '=end {target}' marker was \
             forgotten or was improperly nested? Or such a marker was absorbed by an unclosed \
             '=begin ignore' marker? Alternately, an infix '=' was seen where a term was \
             expected."
        ),
    )
}

/// The RakuDoc syntax error rakudo raises as `X::Syntax::InfixInTermPosition`,
/// wrapped as it wraps it and reported behind the `=` that opens `construct`.
// Cost: O(1).
fn syntax_error(construct: &str, msg: String) -> PError {
    let msg = crate::word_wrap::naive_word_wrap(&msg, 72);
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Syntax::InfixInTermPosition"),
        attrs,
    );
    let mut err = PError::fatal_with_exception(msg, Box::new(ex));
    err.remaining_len = Some(construct.strip_prefix('=').unwrap_or(construct).len());
    err
}
