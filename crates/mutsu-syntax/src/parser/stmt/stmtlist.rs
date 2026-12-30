//! Statement-list and block parsing.
//!
//! Moved out of `stmt/mod.rs` (§7-8 cohesive split). These functions parse
//! blocks (`{ ... }`), statement lists (with mainline/unit capture handling),
//! and best-effort partial parsing for module loading. Re-exported from
//! `mod.rs` at their original visibility.

use super::statement_boundary::{
    has_statement_separator, is_block_ending_stmt, routine_decl_continuation_follows,
};
use super::unit_use_hoist::hoist_unit_uses;
use super::*;
use crate::parser::{parse_result::PError, primary::source_tail};

/// Parse a block: { stmts }
/// Pushes/pops a lexical import scope so that `use` inside a block
/// only affects that block and its children. The body of a `proto` is no block
/// of its own: see [`proto_block`].
pub fn block(input: &str) -> PResult<'_, Vec<Stmt>> {
    let (rest, body) = proto_block(input)?;
    crate::parser::decl_doc::attach_block(input, rest);
    Ok((rest, body))
}

/// [`block`] for the body of a routine, which `#|` and `#=` do not document.
pub fn proto_block(input: &str) -> PResult<'_, Vec<Stmt>> {
    let (input, _) =
        parse_char(input, '{').map_err(|_| PError::expected_at(MISSING_BLOCK, input))?;
    simple::push_scope();
    let mut result = block_inner(input);
    simple::finish_block_anon_states(&mut result);
    simple::pop_scope();
    result
}

/// Parse a routine body block: like [`block`], but marks the pushed scope as a
/// routine body so an anonymous state variable (`$++`) minted directly in it is
/// classified as persisting across calls, while one inside a nested block is
/// per-call — see `simple::anon_state_is_per_call`.
pub fn routine_block(input: &str) -> PResult<'_, Vec<Stmt>> {
    let (input, _) =
        parse_char(input, '{').map_err(|_| PError::expected_at(MISSING_BLOCK, input))?;
    simple::push_scope();
    simple::mark_current_scope_routine_body();
    let mut result = block_inner(input);
    simple::finish_block_anon_states(&mut result);
    simple::pop_scope();
    result.map(|(rest, mut body)| {
        super::sub::hoist_nested_also(&input[..input.len() - rest.len()], &mut body);
        (rest, body)
    })
}

/// Parse a method/submethod body block: like [`routine_block`], additionally
/// marking the scope as having `self` available. `self` availability is
/// inherited by every scope nested inside it (see `LexicalScope::self_available`),
/// so a plain `sub` declared anywhere in a method's body — directly or nested
/// in further blocks, short of a nested class/role/grammar/package body — may
/// bind an attributive parameter (`$!x`) just as the method itself can (#8452).
pub fn method_block(input: &str) -> PResult<'_, Vec<Stmt>> {
    let (input, _) =
        parse_char(input, '{').map_err(|_| PError::expected_at(MISSING_BLOCK, input))?;
    simple::push_scope();
    simple::mark_current_scope_routine_body();
    simple::mark_current_scope_self_available();
    let mut result = block_inner(input);
    simple::finish_block_anon_states(&mut result);
    simple::pop_scope();
    result.map(|(rest, mut body)| {
        super::sub::hoist_nested_also(&input[..input.len() - rest.len()], &mut body);
        (rest, body)
    })
}

/// Parse a class/role/grammar/package body block: like [`block`], additionally
/// clearing `self` availability, so a plain `sub` declared directly in such a
/// body does not inherit `self` from an enclosing method scope even though it
/// is lexically nested within it (#8452) — a fresh package body has no `self`
/// of its own.
pub fn package_body_block(input: &str) -> PResult<'_, Vec<Stmt>> {
    package_body_block_with_terms(input, &[])
}

/// [`package_body_block`] for a body whose signature declared sigilless
/// parameters (`role R[\m] { method of { m } }`): each name is a term inside
/// the body, so a bare `m` / `s` / `y` is the parameter and not a quote-like
/// operator.
pub fn package_body_block_with_terms<'a>(input: &'a str, terms: &[&str]) -> PResult<'a, Vec<Stmt>> {
    package_body_block_with_captures(input, terms, &[])
}

/// [`package_body_block_with_terms`] for a role body whose signature also
/// captures types (`role R[::T]`): each capture is a type and a term there,
/// as a routine signature's is (`register_body_type_captures`, #18939).
pub fn package_body_block_with_captures<'a>(
    input: &'a str,
    terms: &[&str],
    captures: &[&str],
) -> PResult<'a, Vec<Stmt>> {
    let (input, _) =
        parse_char(input, '{').map_err(|_| PError::expected_at(MISSING_BLOCK, input))?;
    let _unnamed = simple::enter_unnamed_package_body();
    simple::push_scope();
    simple::clear_current_scope_self_available();
    for term in terms {
        simple::register_user_term_symbol(term);
    }
    for capture in captures {
        simple::register_type_capture(capture);
        simple::register_user_term_symbol(capture);
    }
    let mut result = block_inner(input);
    simple::finish_block_anon_states(&mut result);
    simple::pop_scope();
    result.map(|(rest, mut body)| {
        super::sub::hoist_nested_also(&input[..input.len() - rest.len()], &mut body);
        (rest, body)
    })
}

/// The `}` that closes a block whose statements end at `input`. Nothing else
/// can be meant once the source ends without it.
// Cost: O(1).
pub(in crate::parser) fn close_block(input: &str) -> PResult<'_, char> {
    parse_char(input, '}').map_err(|_| {
        if crate::parser::primary::at_end_of_source(input) {
            super::control::missing_block_error(None, input)
        } else {
            PError::expected_at(MISSING_BLOCK, input)
        }
    })
}

pub fn block_inner(input: &str) -> PResult<'_, Vec<Stmt>> {
    crate::parser::primary::refuse_you_are_here(input)?;
    let (input, stmts) = stmt_list_with_mode(input, false, true)?;
    let (input, _) = ws(input)?;
    let (input, _) = close_block(input)?;
    // A block's `}` at end of line terminates the statement: whatever the next
    // line starts with is a new statement, not an infix (`parser::stmt_ending_brace`).
    crate::parser::stmt_ending_brace::mark_stmt_ending_brace(input);
    Ok((input, stmts))
}

/// Public accessor for stmt_list (used by primary.rs for block expressions).
///
/// An expression block's statements carry a `Stmt::SetLine` marker wherever
/// the line changes from the line of the block's `{` (callers skip the
/// whitespace after it before calling this), so a call from
/// its third line records that line, not the line of the statement that built
/// the block (`callframe(N).line`, a backtrace; #13627). Statements on the
/// opening line get none, so a one-line block keeps the bare body shape the
/// block-shape matchers (WhateverCode, hash/block, double closure) expect.
// Cost: O(s + l), s = statements of the body, l = its line lookups.
pub fn stmt_list_pub(input: &str) -> PResult<'_, Vec<Stmt>> {
    let mut line = crate::parser::primary::is_within_original_source(input)
        .then(|| crate::parser::primary::line_before_whitespace(input));
    let (rest, stmts) = stmt_list_with_mode(input, false, true)?;
    let stmts = stmts
        .into_iter()
        .filter(|stmt| match stmt {
            Stmt::SetLine(next, _) if line == Some(*next) => false,
            Stmt::SetLine(next, _) => {
                line = Some(*next);
                true
            }
            _ => true,
        })
        .collect();
    Ok((rest, stmts))
}

/// Parse a nested statement list while retaining source-line markers.
pub(in crate::parser) fn stmt_list_with_lines_pub(input: &str) -> PResult<'_, Vec<Stmt>> {
    stmt_list_with_mode(input, false, true)
}

/// Parse statements in best-effort mode: return all successfully parsed
/// statements even if a parse error is encountered partway through.
/// When a statement fails to parse, skip forward to the next statement
/// boundary and continue parsing. Used by `load_module` so that
/// partially-parseable `.rakumod` files still export their functions.
pub fn stmt_list_partial(input: &str) -> (Vec<Stmt>, Vec<PError>) {
    let mut stmts = Vec::new();
    let mut skipped = Vec::new();
    let mut rest = input;
    while let Ok((r, _)) = ws_bol(rest) {
        let r = consume_semicolons(r);
        let Ok((r, _)) = ws_bol(r) else { break };
        if r.is_empty() || r.starts_with('}') {
            if !stmts.is_empty() {
                trace::end_of_list(r);
            }
            break;
        }
        // Emit the same `Stmt::SetLine` marker the strict list emits. It is the
        // only positional information the AST carries, so a consumer of a
        // best-effort parse that wants to *place* what it found — the language
        // server's document outline (ADR-0065 S4) — has nothing without it.
        // Consumers that only look for declarations are unaffected: they match
        // on specific variants and ignore markers, exactly as they do for the
        // strict parse.
        let line = crate::parser::primary::current_line_number(r);
        let line_valid = crate::parser::primary::is_within_original_source(r);
        let attempt = trace::begin(r, line, stmts.is_empty());
        let start = r;
        match statement(r) {
            Ok((r, stmt)) => {
                let hook = attempt.hook(start, r, &stmt);
                trace::apply_pragma(&stmt);
                if line_valid {
                    stmts.push(Stmt::SetLine(
                        line,
                        crate::parser::primary::statement_span(start, r),
                    ));
                }
                stmts.extend(hook);
                stmts.push(stmt);
                rest = r;
            }
            Err(e) => {
                // Skip to next statement boundary and continue. Whatever was
                // skipped is missing from the result, declarations included, so
                // record it: a consumer that reasons about what a source file
                // does NOT declare (the module-export scan feeding the
                // `when`-matcher gobbled-block check) must know its view is
                // partial rather than exhaustive.
                note_partial_parse_skip();
                // The failure itself is kept too, for the consumer that wants to
                // *report* what could not be parsed rather than merely know that
                // something could not be (ADR-0065 S3). A `PError`'s
                // `remaining_len` measures the shared buffer's unconsumed tail,
                // so each one still locates itself in the whole source with no
                // offset bookkeeping here.
                skipped.push(e);
                match skip_to_next_statement(r) {
                    Some(next) => rest = next,
                    None => break,
                }
            }
        }
    }
    (stmts, skipped)
}

thread_local! {
    /// Number of statements [`stmt_list_partial`] has skipped over, across every
    /// best-effort parse in this thread. Only differences matter — see
    /// [`partial_parse_skips`].
    static PARTIAL_PARSE_SKIPS: std::cell::Cell<u64> = const { std::cell::Cell::new(0) };
}

fn note_partial_parse_skip() {
    PARTIAL_PARSE_SKIPS.with(|c| c.set(c.get() + 1));
}

/// A monotonically increasing count of statements dropped by best-effort
/// parsing. Sample it before and after a [`stmt_list_partial`]-backed parse; an
/// increase means that parse did not see the whole source.
pub fn partial_parse_skips() -> u64 {
    PARTIAL_PARSE_SKIPS.with(|c| c.get())
}

/// Advance past the current unparseable statement by tracking brace/paren
/// depth and stopping after a `;` or `}` at depth-0 that likely marks the
/// end of the current statement.
fn skip_to_next_statement(input: &str) -> Option<&str> {
    let bytes = input.as_bytes();
    let len = bytes.len();
    let mut brace_depth: i32 = 0;
    let mut paren_depth: i32 = 0;
    let mut in_single_quote = false;
    let mut in_double_quote = false;
    let mut prev_was_backslash = false;
    let mut i = 0;
    while i < len {
        let c = bytes[i] as char;
        if prev_was_backslash {
            prev_was_backslash = false;
            i += 1;
            continue;
        }
        if c == '\\' && (in_single_quote || in_double_quote) {
            prev_was_backslash = true;
            i += 1;
            continue;
        }
        // Only treat ' as quote delimiter if it's not part of an identifier
        // (e.g., "doesn't-hang" should not toggle quoting)
        if c == '\'' && !in_double_quote {
            let is_identifier_apostrophe = if i > 0 {
                let prev = bytes[i - 1];
                prev.is_ascii_alphanumeric() || prev == b'-' || prev == b'_'
            } else {
                false
            } && if i + 1 < len {
                let next = bytes[i + 1];
                next.is_ascii_alphanumeric() || next == b'-' || next == b'_'
            } else {
                false
            };
            if !is_identifier_apostrophe {
                in_single_quote = !in_single_quote;
                i += 1;
                continue;
            }
        }
        if c == '"' && !in_single_quote {
            in_double_quote = !in_double_quote;
            i += 1;
            continue;
        }
        if in_single_quote || in_double_quote {
            i += 1;
            continue;
        }
        match c {
            '{' => brace_depth += 1,
            '}' => {
                if brace_depth > 0 {
                    brace_depth -= 1;
                }
                if brace_depth == 0 && paren_depth == 0 {
                    // End of a block — skip past it
                    let after = &input[i + 1..];
                    let after = after.trim_start();
                    // Consume optional trailing semicolons
                    return Some(consume_semicolons(after));
                }
            }
            '(' => paren_depth += 1,
            ')' => {
                if paren_depth > 0 {
                    paren_depth -= 1;
                }
            }
            ';' if brace_depth == 0 && paren_depth == 0 => {
                return Some(&input[i + 1..]);
            }
            _ => {}
        }
        i += 1;
    }
    None
}

pub fn stmt_list_with_mode(
    input: &str,
    allow_mainline_capture: bool,
    emit_setline: bool,
) -> PResult<'_, Vec<Stmt>> {
    // The list a slang's `statementlist` wrapper delegates to is not wrapped
    // again; the lists nested in it are (ADR-16888 §2.2).
    let suppressed = crate::parser::stmt::simple::take_wrapper_back_call();
    stmt_list_inner(input, allow_mainline_capture, emit_setline, suppressed)
}

/// Refuses a second `CATCH` or `CONTROL` among the statements of one block,
/// where the block's statements start.
// Cost: O(s + w), s = statements, w = white space at `input`.
fn refuse_second_handler(input: &str, stmts: &[Stmt]) -> Result<(), PError> {
    let (mut catches, mut controls) = (0, 0);
    for stmt in stmts {
        match stmt {
            Stmt::Catch(_) => catches += 1,
            Stmt::Control(_) => controls += 1,
            _ => {}
        }
    }
    let block = match (catches, controls) {
        (2.., _) => "CATCH",
        (_, 2..) => "CONTROL",
        _ => return Ok(()),
    };
    use crate::ast::compile_error::{CompileError, ErrAttr};
    let message = format!("Only one {block} block is allowed");
    let exception = CompileError::make_exception(
        "X::Phaser::Multiple",
        &[
            ("block", ErrAttr::str_from(block)),
            ("message", ErrAttr::str(message.clone())),
        ],
    );
    let (start, _) = ws_bol(input)?;
    Err(PError::fatal_with_exception_at(
        message,
        Box::new(exception),
        start,
    ))
}

/// The error of a statement list that meets a closing bracket it did not open:
/// at the unit's top level nothing did, and a block ends without its `}`.
// Cost: O(1).
fn stray_closer(at: &str, mainline: bool) -> PError {
    let message = if mainline {
        crate::parser::parse_result::UNEXPECTED_CLOSER
    } else {
        MISSING_BLOCK
    };
    PError::expected_at(message, at)
}

fn stmt_list_inner(
    input: &str,
    allow_mainline_capture: bool,
    emit_setline: bool,
    suppressed: bool,
) -> PResult<'_, Vec<Stmt>> {
    // A thread that may grow continues on a fresh stack segment (ADR-17392).
    crate::grow_and_reenter!(stmt_list_inner(
        input,
        allow_mainline_capture,
        emit_setline,
        suppressed
    ));
    let _nesting = crate::parser::NestingGuard::enter(input)?;
    // A slang's `statementlist` wrapper parses the list from its start (not the
    // rest of a list it was activated in, as in rakudo).
    if let Some(wrapped) = crate::parser::stmt::simple::statementlist_wrapper(input, suppressed) {
        return wrapped;
    }
    let of_unit = allow_mainline_capture && emit_setline;
    let mut stmts = crate::parser::unit_prefix::ParsedStatements::new(input, of_unit);
    // The lexicals a slang's `statement` action merged into this scope
    // (ADR-21813 §2.3): compile-time lexicals of the whole block, so they
    // open the list (see `with_merged`).
    let mut merged_lexicals: Vec<Stmt> = Vec::new();
    let mut rest = input;
    let mut saw_compunit_declarator = false;
    // Whether the previous statement's parse stopped short of its own `;`
    // (see `trace::empty_statements`).
    let mut open_terminator = false;
    loop {
        stmts.next_statement(rest);
        // Use ws_bol (beginning-of-line) so that Pod blocks at the start of
        // the file or after newlines are consumed.  The regular ws() defaults
        // to at_line_start=false, which is correct for mid-line positions.
        let (r, _) = ws_statement(rest)?;
        // Consume any standalone semicolons
        let separators = r;
        let r = consume_semicolons(r);
        trace::empty_statements(separators, r, open_terminator);
        if let Some(after) = r.strip_prefix(',') {
            return Err(PError::infix_in_term_position(",", after));
        }
        // A `.AST` parse keeps each `;` that ends no statement (`Statement::Empty`);
        // an executing parse has no statement to build for it.
        let empty_tails = if crate::ast::spelled::kept() {
            trace::empty_statement_tails(separators, r, open_terminator)
        } else {
            Vec::new()
        };
        for tail in empty_tails {
            let at = crate::parser::primary::source_offset(tail);
            let empty = crate::ast::Expr::spelled(
                crate::ast::Expr::Literal(crate::ast::Literal::NIL),
                || crate::ast::spelled::Spelling::EmptyStatement,
            );
            stmts.push(Stmt::Expr(match at {
                Some(at) => crate::ast::Expr::spelled(empty, || {
                    crate::ast::spelled::Spelling::Origin(crate::ast::SrcSpan::new(at, at))
                }),
                None => empty,
            }));
        }
        let (r, _) = ws_statement(r)?;
        if let Some(error) = crate::parser::pod_delimited::inside_line_error(r) {
            return Err(error);
        }
        // End of block or input
        if r.is_empty() || r.starts_with('}') {
            if !stmts.is_empty() {
                trace::end_of_list(r);
            }
            refuse_second_handler(input, &stmts)?;
            return Ok((r, with_labels(with_merged(merged_lexicals, stmts.finish()))));
        }
        // No statement starts with another bracket's closer.
        if r.starts_with([')', ']']) {
            return Err(stray_closer(r, allow_mainline_capture));
        }
        // VCS conflict markers (`<<<<<<<` ... `=======` ... `>>>>>>>`): record the
        // opening-marker line and skip the whole block, so the surrounding code
        // still parses. The collected markers become an X::Comp::Group (or a lone
        // X::Comp::AdHoc) after the parse — mirroring rakudo's
        // "Found a version control conflict marker" compile error.
        if let Some((after_block, marker_line)) = detect_vcs_conflict_block(r) {
            crate::parser::record_vcs_conflict_marker(marker_line);
            rest = after_block;
            continue;
        }
        if allow_mainline_capture
            && let Ok((after_decl, mut main_sub)) = sub::top_level_main_semicolon_decl(r)
        {
            if saw_compunit_declarator {
                return Err(class::unit_sub_too_late(r, after_decl));
            }
            super::simple::note_unit_declared();
            let (tail_rest, tail_stmts) =
                stmt_list_inner(after_decl, false, emit_setline, suppressed)?;
            if let Stmt::SubDecl { body, .. } = &mut main_sub {
                // The rest of the unit follows the written-trait record the
                // declaration's body already holds (#22962).
                body.extend(tail_stmts);
            }
            stmts.push(main_sub);
            return Ok((
                tail_rest,
                with_labels(with_merged(merged_lexicals, stmts.finish())),
            ));
        }
        if allow_mainline_capture
            && let Some(after_multi) = keyword("multi", r)
            && let Ok((after_multi, _)) = ws1(after_multi)
            && sub::top_level_main_semicolon_decl(after_multi).is_ok()
        {
            return Err(sub::unit_scoped_sub(r));
        }
        // `unit class`/`unit role`/`unit grammar` (semicolon form): the rest of
        // the compilation unit is the body of the declared type — capture it
        // like `unit sub MAIN`. Without this, a top-level `has`/`method` after
        // `unit class Foo;` is seen as outside any package and rejected with
        // X::Attribute::NoPackage. (`unit module`/`unit package` are excluded:
        // the compiler keeps their package context for the rest of the scope.)
        if allow_mainline_capture
            && starts_unit_class_role_grammar(r)
            && !class::unit_takes_block(r)
        {
            let (after_decl, decl0) = class::unit_module_stmt(r)?;
            // `unit class Foo:ver(...)` comes back with the typed header node
            // around the declaration; it is put back around the finished one.
            let (mut meta_stmts, mut decl, header) = match decl0 {
                Stmt::Ast(node)
                    if matches!(*node, crate::ast::parsed::ParsedStmt::PackageHeader { .. }) =>
                {
                    let crate::ast::parsed::ParsedStmt::PackageHeader { decl, name, header } =
                        *node
                    else {
                        unreachable!("matched a PackageHeader above");
                    };
                    (Vec::new(), *decl, Some((name, header)))
                }
                other => (Vec::new(), other, None),
            };
            let (tail_rest, mut tail_stmts) =
                stmt_list_inner(after_decl, false, emit_setline, suppressed)?;
            match &mut decl {
                Stmt::ClassDecl {
                    body,
                    parents,
                    body_parents,
                    class_is_rw,
                    is_hidden,
                    implicit_grammar_parent,
                    hidden_parents,
                    custom_traits,
                    parent_args,
                    ..
                } => {
                    // A `class Foo { ... }` block extracts `also is Parent` and
                    // `also is rw` from its body into the parents list / rw flag
                    // at parse time. The `unit class Foo;` form gathers trailing
                    // statements here, so apply the same extraction — otherwise an
                    // `also is Parent` (a bare `is(also, Parent)` infix expression)
                    // would execute as a runtime "two terms in a row".
                    // A grammar has an implicit `Grammar` parent when it has no
                    // explicit `is` clause. `also is Parent` supplies that direct
                    // parent in Raku; retaining both `Grammar` and a grammar that
                    // already inherits it makes the C3 merge inconsistent.
                    // `implicit_grammar_parent` is what the declarator recorded,
                    // so this also holds for `unit grammar G does R;` (whose
                    // `parents` already carries the role) and does NOT fire for an
                    // explicit `unit grammar G is Grammar;`.
                    let also = class::written_also_traits(&mut tail_stmts);
                    tail_stmts.retain(|stmt| {
                        if class::stmt_is_also_is_rw(stmt) {
                            *class_is_rw = true;
                            false
                        } else if class::stmt_is_also_is_hidden(stmt) {
                            *is_hidden = true;
                            false
                        } else if let Some(applied) = class::stmt_also_is_trait(stmt) {
                            custom_traits.push(applied);
                            false
                        } else if let Some(parent) = class::stmt_also_parent(stmt) {
                            class::push_also_is_parent(
                                parents,
                                body_parents,
                                parent_args,
                                implicit_grammar_parent,
                                hidden_parents,
                                parent,
                            );
                            false
                        } else {
                            true
                        }
                    });
                    // `use` is compile-time in Raku, so a `unit class Foo; use Bar;
                    // also is Bar;` must load Bar before Foo's parents resolve. The
                    // unit-class body runs at class-registration time (after parents
                    // are resolved), so hoist any `use`/`need`/`import` statements
                    // out of the body to before the declaration. They stay in the
                    // same compilation-unit scope, so imported symbols remain
                    // visible. (Diamond inheritance: roast/integration/diamond.t.)
                    // The `use` also stays in the body (see `hoist_unit_uses`).
                    if !parents.is_empty() {
                        stmts.extend(hoist_unit_uses(&tail_stmts));
                    }
                    // A method declared in a nested block of the body is the
                    // class's too, as in the block form (`package_body_block`).
                    crate::rakuast::nested_methods::hoist(&mut tail_stmts);
                    // The declarator's record of its written header traits, if
                    // it kept one, still leads the body.
                    tail_stmts.splice(0..0, std::mem::take(body));
                    *body = tail_stmts;
                    crate::ast::routine_trait::append(body, also);
                }
                Stmt::RoleDecl {
                    body,
                    is_rw,
                    custom_traits,
                    marks,
                    ..
                } => {
                    // `also is Parent;` / `also is rw;` in a `unit role` body are
                    // the header's `is Parent` / `is rw` (Gnome::Gio::EmblemedIcon),
                    // as for the block form; left in, they run as a runtime
                    // "two terms in a row".
                    let mut also_parents = Vec::new();
                    crate::ast::routine_trait::append(
                        body,
                        class::written_also_traits(&mut tail_stmts),
                    );
                    tail_stmts.retain(|stmt| {
                        if class::stmt_is_also_is_rw(stmt) {
                            *is_rw = true;
                            false
                        } else if let Some(applied) = class::stmt_also_is_trait(stmt) {
                            custom_traits.push(applied);
                            false
                        } else if let Some(parent) = class::stmt_also_parent(stmt) {
                            also_parents.push(parent);
                            false
                        } else {
                            true
                        }
                    });
                    tail_stmts.splice(0..0, class::role_parent_clauses(also_parents));
                    // Same as the `unit class` case above: `use` is compile-time
                    // in Raku, so `unit role R; use Base; also does Base;` must
                    // load Base before R's composition resolves. A unit-role body
                    // runs at role-registration time, which is *after* the body's
                    // `DoesDecl` statements are processed, so a body `use` would
                    // load too late and composition failed with
                    // "Unknown role: Base" — even when Base exists (PDF::Class's
                    // roles are all written this way). Hoist the `use`/`need`/
                    // `import` statements out to before the declaration; they stay
                    // in the same compilation-unit scope, so imported symbols
                    // remain visible. Only when the body actually composes
                    // something, mirroring the class gate on `parents`.
                    let composes = tail_stmts
                        .iter()
                        .any(|s| matches!(s, Stmt::DoesDecl { .. }))
                        || body.iter().any(|s| matches!(s, Stmt::DoesDecl { .. }));
                    if composes {
                        stmts.extend(hoist_unit_uses(&tail_stmts));
                    }
                    // The declarator may have already recorded `does Role`
                    // composition as leading `DoesDecl` statements in `body`
                    // (e.g. `unit role R does Base;`). Keep those and append the
                    // absorbed compilation-unit statements after them, rather
                    // than replacing the body wholesale and dropping the
                    // parent-role composition.
                    crate::rakuast::nested_methods::hoist(&mut tail_stmts);
                    class::check_role_metamethods(
                        &tail_stmts,
                        after_decl,
                        marks.declarator.is_some(),
                    )?;
                    body.append(&mut tail_stmts);
                }
                _ => {}
            }
            crate::parser::decl_doc::attach_unit_stmt(r, &decl);
            // The statement starts at `unit`; the RakuAST conversion widens
            // its range over the rest of the unit the declaration holds.
            if emit_setline && crate::parser::primary::is_within_original_source(r) {
                stmts.push(Stmt::SetLine(
                    crate::parser::primary::current_line_number(r),
                    crate::parser::primary::statement_span(r, after_decl),
                ));
            }
            stmts.append(&mut meta_stmts);
            stmts.push(match header {
                Some((name, header)) => {
                    super::control::parsed_block::finish_package_header(decl, &name, header)
                }
                None => decl,
            });
            return Ok((
                tail_rest,
                with_labels(with_merged(merged_lexicals, stmts.finish())),
            ));
        }
        // Emit source line info for deprecation tracking and error reporting.
        let line = crate::parser::primary::current_line_number(r);
        let line_valid = crate::parser::primary::is_within_original_source(r);
        let input_before_stmt = r;
        let attempt = trace::begin(r, line, allow_mainline_capture && stmts.is_empty());
        match statement(r) {
            Ok((r, stmt)) => {
                let (r, stmt) = super::statement_boundary::routine_expression_continuation(
                    input_before_stmt,
                    r,
                    stmt,
                )?;
                // A package whose body ran a declarator slang action in
                // process composes now, as rakudo composes it when its body
                // closes (ADR-19959 slice 2).
                // A package nested in another one's body composes with it.
                // A package with a header (`is export`, `:ver<..>`) is the
                // declaration inside it; the header's statements run with the
                // unit.
                // So does a purely declarative package of the program's top
                // level (ADR-19959 §2.1, #20243).
                // The replay of a class compose that ran the bodies of the
                // roles it does (#20911), which follows the declaration.
                let mut compose_replay: Vec<Stmt> = Vec::new();
                // `class Range { }` leaves the core `Range` alone: it composes as
                // the lexical type the unit compiles it as (#23539).
                let core_named = crate::ast::package_header::declaration(&stmt)
                    .filter(|_| super::simple::statement_package().is_none())
                    .and_then(crate::ast::core_named_type::lexical_copy);
                if let Some(decl) = core_named
                    .as_ref()
                    .or_else(|| crate::ast::package_header::declaration(&stmt))
                    && !super::simple::in_package_body()
                    && let Stmt::ClassDecl { name, .. }
                    | Stmt::RoleDecl { name, .. }
                    | Stmt::Package { name, .. } = decl
                {
                    let action = matches!(decl, Stmt::ClassDecl { .. })
                        && crate::compile_time_loader::take_declarator_action(&name.resolve());
                    // A package composes in a block or a routine too, as
                    // rakudo composes it when its body closes: a lexical class
                    // registers under its declaration-site key, which no other
                    // declaration shares (ADR-0047 D1, ADR-20414), and an
                    // `our` one under its package name, which the unit adopts
                    // wherever the declaration runs (ADR-19959 §2.2).
                    let lexical_site = super::simple::lexical_class_site_key(decl);
                    let lexical = matches!(
                        decl,
                        Stmt::ClassDecl {
                            is_lexical: true,
                            ..
                        } | Stmt::RoleDecl {
                            is_lexical: true,
                            ..
                        } | Stmt::Package { is_my: true, .. }
                    );
                    let full = super::simple::statement_package().map_or_else(
                        || name.resolve().to_string(),
                        |package| format!("{package}::{}", name.resolve()),
                    );
                    // A statement replayed by a second parse of its block (a
                    // bare block is first tried as a hash composer) declares
                    // nothing again: what its first parse made of it stands.
                    let prior = super::simple::compose_outcome(decl);
                    let (composed, declarative) = if let Some(prior) = prior {
                        compose_replay = prior.replay;
                        (prior.composed, prior.declarative)
                    } else {
                        let first = lexical
                            || action
                            || super::simple::first_package_declaration(decl, &full);
                        let declarative = !action
                            && first
                            && !super::simple::nested_parent_rebound(decl)
                            && super::simple::composes_at_parse(decl);
                        let composed = if action || declarative {
                            // A declarative package needs none of the unit's
                            // `use`s run again ahead of it: it names only core
                            // types and packages composed already.
                            let uses = if declarative {
                                Vec::new()
                            } else {
                                super::simple::unit_parse_time_uses()
                            };
                            let role_index = if matches!(decl, Stmt::RoleDecl { .. }) {
                                stmts
                                    .iter()
                                    .filter_map(crate::ast::package_header::declaration)
                                    .filter(|prior| {
                                        matches!(prior, Stmt::RoleDecl { name: prior_name, .. } if prior_name == name)
                                    })
                                    .count()
                            } else {
                                0
                            };
                            crate::compile_time_loader::compose_package(
                                decl,
                                &uses,
                                declarative,
                                role_index,
                            )
                        } else if !action
                            && first
                            && !super::simple::nested_parent_rebound(decl)
                            && let Some(runs) = super::simple::role_bodies_at_parse(decl)
                            && let Some(replay) =
                                super::simple::compose_with_role_bodies(decl, &runs)
                        {
                            compose_replay = replay;
                            true
                        } else {
                            false
                        };
                        if composed && declarative {
                            super::simple::note_composed_role(decl, &full);
                        }
                        super::simple::note_compose_outcome(
                            decl,
                            composed,
                            declarative,
                            &compose_replay,
                        );
                        (composed, declarative)
                    };
                    // The header's literal adverbs (`:ver<1.2>`) are the composed
                    // package's metadata from now on, as rakudo sets them at
                    // the declaration; the unit's setters write them again.
                    if composed {
                        record_header_metadata_at_parse(&stmt, lexical_site.as_deref());
                    }
                    // A lexical role is never composed at parse time: it
                    // hides a role of its name a class there would `does`.
                    if let Stmt::RoleDecl {
                        is_lexical: true, ..
                    } = decl
                    {
                        super::simple::note_composed_lexical_type(&name.resolve(), String::new());
                        if !super::simple::in_nested_scope() {
                            super::simple::forget_composed_role(&name.resolve());
                        }
                    }
                    // A parse-time `BEGIN` of this scope reaches a composed
                    // lexical class; one the parse did not compose hides an
                    // outer one of its name.
                    if let Stmt::ClassDecl {
                        is_lexical: true, ..
                    }
                    | Stmt::Package { is_my: true, .. } = decl
                    {
                        super::simple::note_composed_lexical_type(
                            &name.resolve(),
                            lexical_site.filter(|_| composed).unwrap_or_default(),
                        );
                    } else if composed && declarative && super::simple::in_nested_scope() {
                        // An `our` package of a block or a routine binds its
                        // name there to the package it composed, which a
                        // parse-time `BEGIN` of the scope reaches by that name.
                        super::simple::note_composed_lexical_type(&name.resolve(), full);
                    }
                    // A package this parse did not compose may run a custom
                    // HOW's compose, a trait, a role body or a role argument
                    // when the unit runs. Do not let a later package or BEGIN
                    // overtake that observable effect.
                    // So does a class of a nested scope whose compose runs
                    // the body of a role it does (#20911).
                    if !composed
                        && (!super::simple::in_nested_scope()
                            || super::simple::does_running_role(decl))
                        && super::simple::compose_observable(decl)
                    {
                        if crate::trace::is_enabled("begin") {
                            super::simple::trace_effect_reason(&format!(
                                "a package not composed at parse time: {}, {}",
                                name.resolve(),
                                super::simple::compose_observable_reason(decl).unwrap_or_default()
                            ));
                        }
                        super::simple::note_unit_prologue_effect();
                    }
                }
                // A plain enum or subset of the program's top level composes now too,
                // so a later parse-time `BEGIN` reaches its type and values
                // (ADR-20414).
                let enum_or_subset =
                    crate::ast::inline_subset_term::leading_declaration(&stmt).unwrap_or(&stmt);
                if super::simple::enum_composes_at_parse(enum_or_subset) {
                    crate::compile_time_loader::compose_package(enum_or_subset, &[], true, 0);
                }
                // A `my enum` is made now too, its names lexical to this scope.
                super::simple::note_lexical_enum(&stmt);
                // So is a `my subset`, under its declaration-site key, which a
                // parse-time `BEGIN` of its scope binds its name to; one the
                // parse does not make hides an outer one of its name.
                if let Stmt::SubsetDecl {
                    name, is_my: true, ..
                } = enum_or_subset
                {
                    let site =
                        super::simple::lexical_subset_site_key(enum_or_subset).filter(|_| {
                            crate::compile_time_loader::compose_package(
                                enum_or_subset,
                                &[],
                                true,
                                0,
                            )
                        });
                    super::simple::note_composed_lexical_type(
                        &name.resolve(),
                        site.unwrap_or_default(),
                    );
                }
                let consumed_raw = source_tail(input_before_stmt, r).map_or("", |t| t.before());
                let consumed = consumed_raw.trim_end();
                // In Raku, after a statement-ending block (e.g. `sub f { 3 }`),
                // a semicolon, newline, closing brace, or end-of-input is required
                // before the next statement.  `sub f { 3 } sub g { 3 }` on a
                // single line is a syntax error.
                // A modifier chain that ended early left the offending keyword
                // for an enclosing statement to take (`do STMT unless A if B`).
                // Reaching it here means nothing did, so the statement really
                // was missing its `;` — see `pending_extra_modifier_error`.
                let (r_ws, _) = ws(r)?;
                if let Some(err) = super::modifier::pending_extra_modifier_error(r_ws) {
                    return Err(err);
                }
                if is_block_ending_stmt(&stmt, consumed)
                    && !has_statement_separator(r)
                    && !routine_decl_continuation_follows(&stmt, r, r_ws)
                {
                    return Err(super::statement_boundary::text_after_block(
                        &input_before_stmt[consumed.len()..],
                    ));
                }
                // `also is A, B`, `if 1 { }, 5`: these take no list, unlike a
                // declaration (`sub f { }, sub g { }`), which is a term.
                if r_ws.starts_with(',')
                    && let Some(refused) =
                        super::statement_boundary::comma_after_statement(consumed, r)
                {
                    return Err(refused);
                }
                // Whatever the statement is, a `}` that ends it wants a separator
                // before more text on its line (`if 1 { } say 2`, #23233); only
                // a bracket that closes around the list may follow.
                if consumed.ends_with('}')
                    && !consumed_raw[consumed.len()..]
                        .contains(super::statement_boundary::LINE_ENDS)
                    && !has_statement_separator(r)
                    && !routine_decl_continuation_follows(&stmt, r, r_ws)
                    && !r_ws.starts_with([')', ']'])
                {
                    return Err(super::statement_boundary::text_after_brace(
                        &stmt,
                        input_before_stmt,
                        consumed.len(),
                    ));
                }
                // A statement that stopped short of a separator on the same line
                // left a term behind: `my $x = (1,2) cross (3,4)`, where `cross`
                // is not an infix, would otherwise silently become two
                // statements. rakudo: "Two terms in a row" (#9918, #10257).
                // The statement parser may already have consumed its `;` and
                // any trailing whitespace or comment (and with it the newline).
                // When the rest of the statement list does not parse, its own
                // error is the precise one (`1, => 2` is an infix in term
                // position, `multi sub foo;` a unit-scoped sub, `for 1, 2 {` a
                // missing block); either way nothing is silently split.
                if !consumed.ends_with(';')
                    && !consumed.ends_with('}')
                    && !consumed_raw[consumed.len()..]
                        .contains(super::statement_boundary::LINE_ENDS)
                    && !has_statement_separator(r)
                {
                    if r_ws.starts_with([')', ']']) {
                        return Err(stray_closer(r_ws, allow_mainline_capture));
                    }
                    // Another pair of terms further on is not reached.
                    match stmt_list_inner(r_ws, false, false, true) {
                        Err(error) if !crate::parser::second_term::is_second_term(&error) => {
                            return Err(error);
                        }
                        _ => {}
                    }
                    return Err(PError::fatal_at(
                        "Confused. Two terms in a row".to_string(),
                        crate::parser::second_term::start_of(r_ws),
                    ));
                }
                // The same, across a line break: only a `;` or a closing `}` ends
                // a statement, so `say 5` newline `say 6` is not two of them
                // (#16975, #23712).
                let consumed =
                    super::statement_boundary::without_trailing_pod(consumed_raw).trim_end();
                if super::statement_boundary::runs_into_next_line(consumed, r_ws) {
                    let at_block = crate::parser::second_term::start_of(r_ws);
                    return Err(PError::fatal_at(
                        "X::Syntax::Confused: Two terms in a row across lines (missing semicolon or comma?)"
                            .to_string(),
                        if at_block == r_ws {
                            &input_before_stmt[consumed.len()..]
                        } else {
                            at_block
                        },
                    ));
                }
                if matches!(
                    stmt,
                    Stmt::Package { .. } | Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. }
                ) {
                    saw_compunit_declarator = true;
                }
                let hook = attempt.hook(input_before_stmt, r, &stmt);
                trace::apply_pragma(&stmt);
                open_terminator = !consumed.ends_with(';');
                if emit_setline && line_valid {
                    let span = crate::parser::primary::statement_span(input_before_stmt, r);
                    super::simple::note_scope_var_decl(&stmt, span.from);
                    stmts.push(Stmt::SetLine(line, span));
                }
                // A parse-time `BEGIN my ...`'s replay may be a group of
                // `BEGIN`s, which the list holds one by one.
                // A declaration's user variable traits run now, when the
                // loader takes them (#20166).
                // A slang's `statement` action sees the statement as the list
                // commits it (ADR-21813).
                let (stmt, merged) =
                    super::slang_statement_offer::offer_statement(input_before_stmt, r, stmt)?;
                let members = super::var_traits_of(input_before_stmt, stmt)
                    .map_err(|message| PError::fatal_at(message, input_before_stmt))?;
                let members: Vec<Stmt> = members
                    .into_iter()
                    .flat_map(Stmt::into_list_members)
                    .collect();
                for stmt in &members {
                    super::simple::begin_scope_vars::note_scope_statement(stmt);
                    if !super::simple::in_nested_scope() {
                        super::simple::note_unit_prologue_effects_of(stmt);
                        super::simple::note_unit_sub(stmt);
                    }
                }
                stmts.extend(hook);
                stmts.extend(members);
                for stmt in &merged {
                    super::simple::begin_scope_vars::note_scope_statement(stmt);
                }
                merged_lexicals.extend(merged);
                stmts.extend(compose_replay);
                rest = consume_trailing_comma(r);
                // In Raku, a stray `)` before `;` at statement level is allowed
                // (e.g. `throws-like 'code', Exception, 'msg');`).
                // Consume `)` followed by `;` as a statement terminator.
                rest = consume_stray_close_paren(rest);
            }
            Err(e) => {
                if e.is_fatal() {
                    return Err(e);
                }
                // An alternative that named its exception class diagnosed this
                // input precisely; flattening it into the "expected statement at
                // line N: …" description below would bury the class inside a
                // longer string and leave the failure classed
                // `X::Syntax::Confused`.
                if e.typed_convention_message().is_some() {
                    // The wrapper below is also what supplied the failure
                    // position; keep it so `parse_program` can still report a
                    // line and column (and the CLI its `------>` snippet).
                    let mut e = e;
                    e.remaining_len.get_or_insert(r.len());
                    return Err(e);
                }
                // A heredoc leaves `r` in a buffer of its own.
                let line_num = source_tail(input, r)
                    .map_or("", |t| t.before())
                    .matches('\n')
                    .count()
                    + 1;
                let context: String = r.chars().take(80).collect();
                // Keep the *furthest* position any alternative reached, not
                // this statement's start. `remaining_len` counts the
                // unconsumed tail, so the deeper failure is the smaller one.
                // Without this, a failure inside a block body was reported at
                // the opening line of the enclosing `class`/`sub` — every
                // nesting level overwrote the position with its own start, so
                // a 1200-line module reported "at line 1" and named no
                // construct at all (issue #7988).
                let deepest = e.remaining_len.map_or(r.len(), |inner| inner.min(r.len()));
                return Err(PError::raw(
                    format!(
                        "expected statement at line {} (after {} stmts): {} — near: {:?}",
                        line_num,
                        stmts.len(),
                        e,
                        context
                    ),
                    Some(deepest),
                ));
            }
        }
    }
}

/// `stmts` with the lexicals a slang's `statement` action merged into the
/// list's scope ahead of them. Such a lexical is a compile-time lexical of
/// the scope in rakudo, bound before the block runs: the statements before
/// the merge (a call resolved after the parse) and an `ENTER` phaser see it
/// too (ADR-21813 §2.3). Its value is fixed at parse time, so declaring it
/// first runs nothing earlier than its statement would.
// Cost: O(n), n = statements of the list.
fn with_merged(mut merged: Vec<Stmt>, stmts: Vec<Stmt>) -> Vec<Stmt> {
    if merged.is_empty() {
        return stmts;
    }
    merged.extend(stmts);
    merged
}

/// `stmts`, a list's statements, with the labels of the list's scope ahead of
/// them when code of the list looks names up at run time (`EVAL 'L.name'`).
// Cost: O(1) without labels; else O(t + n), t = the buffer's text, n = size of
// the statements.
fn with_labels(mut stmts: Vec<Stmt>) -> Vec<Stmt> {
    let labels = crate::parser::stmt::simple::own_loop_labels();
    if !labels.is_empty()
        && crate::parser::primary::source_mentions(&["EVAL", "::(", "throws-like", "eval-"])
        && crate::ast::scope_labels::looks_names_up(&stmts)
    {
        let records = labels
            .into_iter()
            .map(|(name, label)| crate::ast::scope_labels::record(name, label));
        stmts.splice(0..0, records);
    }
    stmts
}

/// Consume zero or more semicolons.
fn consume_semicolons(mut input: &str) -> &str {
    while let Some(after) = input.strip_prefix(';') {
        input = after;
        // Also consume whitespace after separators
        if let Ok((r, _)) = ws(input) {
            input = r;
        }
    }
    input
}

/// Consume an optional trailing comma after a statement, used as a statement
/// separator after block-bearing declarations in Raku
/// (e.g. `multi sub foo() { }, multi sub bar() { }`).
fn consume_trailing_comma(input: &str) -> &str {
    if let Ok((after_ws, _)) = ws(input)
        && after_ws.starts_with(',')
    {
        let r = &after_ws[1..];
        if let Ok((after_comma_ws, _)) = ws(r) {
            return after_comma_ws;
        }
        return r;
    }
    input
}

/// Consume a stray `)` followed by `;` at statement level.
/// In Raku, some roast test patterns use `throws-like 'code', Exception, 'msg');`
/// where the `)` before `;` is a stray closing paren that should be ignored.
fn consume_stray_close_paren(input: &str) -> &str {
    if let Ok((after_ws, _)) = ws(input)
        && after_ws.starts_with(')')
    {
        let after_paren = &after_ws[1..];
        if let Ok((after_paren_ws, _)) = ws(after_paren)
            && (after_paren_ws.starts_with(';')
                || after_paren_ws.is_empty()
                || after_paren_ws.starts_with('}'))
        {
            return after_paren_ws;
        }
    }
    input
}

/// Returns true if `line` (a single source line, trailing `\n` already removed)
/// is a VCS conflict marker: exactly seven of `ch` (`<`/`=`/`>`/`|`), not an
/// eighth, followed by horizontal whitespace or end-of-line. Matching rakudo,
/// `<<<<<<< HEAD`, `=======`, and `>>>>>>> branch` all qualify.
fn is_conflict_marker_line(line: &str, ch: u8) -> bool {
    let line = line.strip_suffix('\r').unwrap_or(line);
    let bytes = line.as_bytes();
    let mut i = 0;
    while i < bytes.len() && bytes[i] == ch {
        i += 1;
    }
    if i != 7 {
        return false;
    }
    match bytes.get(7) {
        None => true,
        Some(&b) => b == b' ' || b == b'\t',
    }
}

/// First line of `s` (without the trailing newline).
fn first_line(s: &str) -> &str {
    match s.find('\n') {
        Some(i) => &s[..i],
        None => s,
    }
}

/// If `r` begins (at beginning-of-line) with a `<<<<<<<` VCS conflict marker,
/// returns the input remaining after the whole conflict block — consumed
/// through the matching `>>>>>>>` line, or to end-of-input if there is none —
/// together with the 1-based line number of the opening marker.
fn detect_vcs_conflict_block(r: &str) -> Option<(&str, i64)> {
    if !is_conflict_marker_line(first_line(r), b'<') {
        return None;
    }
    let line = crate::parser::primary::current_line_number(r);
    let mut rest = r;
    loop {
        let (cur, after) = match rest.find('\n') {
            Some(i) => (&rest[..i], &rest[i + 1..]),
            None => (rest, ""),
        };
        if is_conflict_marker_line(cur, b'>') || after.is_empty() {
            return Some((after, line));
        }
        rest = after;
    }
}

/// Whether `rest` opens with a term no infix operator can start: a scalar or
/// array variable, a number or a quoted string. Used to tell a missing `;`
/// between two lines from a continuation of the first line's expression.
// Cost: O(1).
pub(in crate::parser) fn next_line_opens_with_plain_term(rest: &str) -> bool {
    let mut chars = rest.chars();
    match chars.next() {
        Some('$' | '@') => chars
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_' || matches!(c, '*' | '!' | '.' | '?')),
        Some(c) if c.is_ascii_digit() => true,
        Some('"' | '\'') => true,
        _ => false,
    }
}

/// Record the literal `:ver<…>` / `:auth<…>` / `:api<…>` adverbs of `stmt`, a
/// package declaration with its header that the parse composed, as the
/// package's metadata (#22101). An adverb computed by an expression is left to
/// the unit's run-time setter. A lexical package's metadata is also stored
/// under its declaration-site key (`lexical_site`), which a parse-time `BEGIN`
/// resolves its name to, as the run-time registration adopts it there.
// Cost: O(a), a = the header's adverbs.
fn record_header_metadata_at_parse(stmt: &Stmt, lexical_site: Option<&str>) {
    let Stmt::Ast(node) = stmt else {
        return;
    };
    let crate::ast::parsed::ParsedStmt::PackageHeader { name, header, .. } = node.as_ref() else {
        return;
    };
    for (key, value) in &header.adverbs {
        if let crate::ast::Expr::Literal(literal) | crate::ast::Expr::LiteralSrc(literal, _) = value
        {
            crate::compile_time_loader::set_type_metadata(name, key, literal);
            if let Some(site) = lexical_site {
                crate::compile_time_loader::set_type_metadata(site, key, literal);
            }
        }
    }
}
