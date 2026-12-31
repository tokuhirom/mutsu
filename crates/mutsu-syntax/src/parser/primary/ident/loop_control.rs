//! The argument-taking forms of the loop-control words `last` / `next` /
//! `redo`: `next(FOO)`, `next |c`, and v6.e's value form `last VALUE`.
//!
//! Rakudo declares each word as a multi routine. Through v6.d the candidates
//! are `( --> Nil)` and `(Label:D $x --> Nil)`; v6.e adds `last(\x)` and
//! `next(\x)`, which end the loop (or the iteration) and make `x` the
//! iteration's value (#11073). So the parse of an argument list depends on the
//! language version in force:
//!
//! - v6.e, one argument to `last`/`next`: an [`Expr::ControlFlow`] carrying the
//!   value. Whether the value is a `Label` (the labelled form spelled as an
//!   argument) is decided by the opcode at run time.
//! - an argument list whose types are all known at compile time and none of
//!   which can be a `Label` (`last(5)` under v6.d): the compile-time
//!   `X::TypeCheck::Argument` rakudo's optimizer raises.
//! - anything else: a call of the routine, resolved at run time by
//!   `builtins/label.rs` (a `Label` value, or `X::Multi::NoMatch`).

use crate::ast::{ControlFlowKind, Expr};
use crate::parser::expr::term_expr;
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult, parse_char};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// `last |c` / `next |c` / `redo |c`: the loop-control term applied to a slipped
/// argument list (Rakudo resolves it as `last(|c)`). Returns the slipped term.
pub(in crate::parser) fn control_flow_slip_args(input: &str) -> PResult<'_, Option<Expr>> {
    let (after_ws, _) = ws(input)?;
    if !after_ws.starts_with('|') {
        return Ok((input, None));
    }
    let (rest, slip) = term_expr(after_ws)?;
    Ok((rest, Some(slip)))
}

/// The routine forms of `last` / `next` / `redo`: `next(FOO)` with a `Label`
/// value, `next |c` slipping a capture that may hold one, and v6.e's
/// `last VALUE`. An empty `next()` stays the plain control flow term (the
/// caller's ordinary path), as does every other form.
pub(super) fn loop_control_call_form<'a>(name: &str, input: &'a str) -> PResult<'a, Option<Expr>> {
    super::infix_after_listop::refuse_spaced_comma(input)?;
    if let (rest, Some(slip)) = control_flow_slip_args(input)? {
        return Ok((rest, Some(loop_control_call(name, vec![slip]))));
    }
    let (after_ws, _) = ws(input)?;
    // `last $res` / `last 42`: a listop argument, not a label.
    if loop_control_listop_arg_start(input, after_ws) {
        let (rest, call) = super::listop::parse_expr_listop_args(after_ws, name.to_string())?;
        let expr = match call {
            Expr::Call { args, .. } => loop_control_with_args(name, args, input)
                .map_err(|error| error.starting_earlier(name.len()))?,
            other => other,
        };
        return Ok((rest, Some(expr)));
    }
    let Some(after_paren) = after_ws.strip_prefix('(') else {
        return Ok((input, None));
    };
    let (args_start, _) = ws(after_paren)?;
    if args_start.starts_with(')') {
        return Ok((input, None));
    }
    let (rest, args) = crate::parser::primary::parse_call_arg_list(args_start)?;
    let (rest, _) = ws(rest)?;
    let (rest, _) = parse_char(rest, ')')?;
    let expr = loop_control_with_args(name, args, input)
        .map_err(|error| error.starting_earlier(name.len()))?;
    Ok((rest, Some(expr)))
}

/// Whether a loop-control keyword is followed, after whitespace, by a term
/// that can only be its argument: a variable, a literal, a prefix operator
/// glued to its operand (`next -1`, as for any listop), or a word that is not a
/// label (`last Empty`). A spaced `last (1, 2)` is the listop applied to one
/// parenthesized term; only a glued `(` opens the call form.
// Cost: O(n), n = length of the word that follows.
pub(in crate::parser) fn loop_control_listop_arg_start(input: &str, after_ws: &str) -> bool {
    after_ws.len() < input.len()
        // `last [9]` (v6.e): an array composer after the space is the value;
        // glued (`last[9]`) it would be a subscript and never reaches here.
        && (after_ws.starts_with(['$', '@', '%', '[', '(', '{', '*', '\\', '«'])
            || after_ws.starts_with('/') && !after_ws.starts_with("//")
            || after_ws.starts_with("->")
            || after_ws.starts_with("sub ")
            || starts_with_glued_sigil(after_ws)
            || crate::parser::term_boundary::starts_with_unambiguous_term(after_ws)
            || starts_with_glued_prefix_op(after_ws)
            || starts_with_word_value(after_ws)
            || starts_with_label_list(after_ws)
            || starts_with_call_term(after_ws))
}

/// `next slip(7, 8)`: a word glued to `(` is a call, never a loop label, so it
/// is the loop control's value (rakudo then rejects a value the routine does
/// not take, at run time).
fn starts_with_call_term(input: &str) -> bool {
    if !input.starts_with(crate::parser::helpers::is_raku_identifier_start)
        || crate::parser::primary::ident::predicates::is_stmt_modifier_ahead(input)
    {
        return false;
    }
    let Ok((rest, word)) = crate::parser::stmt::ident_pub(input) else {
        return false;
    };
    rest.starts_with('(') && !crate::parser::primary::ident::predicates::is_infix_word_op(&word)
}

/// `last Nil` / `next Empty` / `last a => 1`: a bare word that is not a loop
/// label is the argument. A statement modifier (`last if ...`) and a word infix
/// (`last and ...`) still end the term.
// Cost: O(n), n = length of the word.
fn starts_with_word_value(input: &str) -> bool {
    use super::predicates::{is_stmt_modifier_ahead, next_word_is_listop_bareword_arg};
    if is_stmt_modifier_ahead(input) {
        return false;
    }
    if starts_with_term_keyword(input) {
        return true;
    }
    if !next_word_is_listop_bareword_arg(input) {
        return false;
    }
    crate::parser::stmt::ident_pub(input).is_ok_and(|(_, word)| !is_loop_control_label(&word))
}

/// `last do { 5 }`, `next my $x = 5`, `last die "x"`: a declarator, a prefix, a
/// phaser or a listop that is a keyword to the parser opens a term, as it does
/// after any listop.
// Cost: O(n), n = length of the word.
fn starts_with_term_keyword(input: &str) -> bool {
    crate::parser::stmt::ident_pub(input).is_ok_and(|(rest, word)| {
        // `last fail => 1` is a pair, `last do(5)` a call.
        rest.starts_with(|c: char| c.is_whitespace() || c == ';' || c == '}')
            && !ws(rest).is_ok_and(|(rest, _)| rest.starts_with("=>"))
            && matches!(
                word.as_str(),
                "my" | "our"
                    | "state"
                    | "constant"
                    | "anon"
                    | "temp"
                    | "let"
                    | "do"
                    | "try"
                    | "gather"
                    | "start"
                    | "supply"
                    | "react"
                    | "quietly"
                    | "eager"
                    | "lazy"
                    | "hyper"
                    | "race"
                    | "sink"
                    | "once"
                    | "not"
                    | "so"
                    | "return"
                    | "die"
                    | "fail"
                    | "last"
                    | "next"
                    | "redo"
                    | "take"
                    | "emit"
                    | "make"
                    | "sub"
                    | "method"
                    | "submethod"
                    | "regex"
                    | "token"
                    | "rule"
                    | "class"
                    | "role"
                    | "grammar"
                    | "enum"
                    | "subset"
                    | "BEGIN"
                    | "CHECK"
                    | "INIT"
                    | "END"
                    | "say"
                    | "print"
                    | "put"
                    | "note"
                    | "list"
                    | "cache"
                    | "module"
                    | "package"
            )
    })
}

/// `last OUTER, 5`: a list whose first element is a label is no labelled form.
// Cost: O(n), n = length of the word and the space behind it.
fn starts_with_label_list(input: &str) -> bool {
    input.starts_with(crate::parser::helpers::is_raku_identifier_start)
        && crate::parser::stmt::ident_pub(input).is_ok_and(|(rest, word)| {
            is_loop_control_label(&word) && ws(rest).is_ok_and(|(rest, _)| rest.starts_with(','))
        })
}

/// `&f`, `^3`, `.so`, `:a`, `<a b>`: a term whose first character is an
/// operator's too, told by what is glued to it.
// Cost: O(1).
fn starts_with_glued_sigil(input: &str) -> bool {
    let mut chars = input.chars();
    let first = chars.next();
    let Some(next) = chars.next() else {
        return false;
    };
    match first {
        Some('&' | '.') => next.is_alphabetic() || next == '_',
        Some('^') => next.is_ascii_digit() || next == '$',
        Some(':') => next.is_alphabetic() || next == '_' || next == '!',
        Some('<') => next.is_alphanumeric(),
        _ => false,
    }
}

/// `-1`, `+$x`, `!$ok`, `~$s`, `?$v`: a symbolic prefix operator directly
/// followed by its operand (not by whitespace, `=` or `>`, which would make it
/// an infix or an arrow).
fn starts_with_glued_prefix_op(input: &str) -> bool {
    let mut chars = input.chars();
    matches!(chars.next(), Some('-' | '+' | '!' | '~' | '?'))
        && chars
            .next()
            .is_some_and(|c| !c.is_whitespace() && c != '=' && c != '>')
}

/// Whether the bare word `name` after `last` / `next` / `redo` is a loop
/// label rather than an argument (`next Empty`): a declared one, or an all-caps
/// one that is no type and no declared constant.
// Cost: O(n), n = length of `name`.
pub fn is_loop_control_label(name: &str) -> bool {
    crate::parser::stmt::simple::is_declared_loop_label(name)
        || crate::parser::helpers::is_loop_label_name(name)
            && !crate::known_types::is_known_type_constraint(name)
            && !crate::parser::stmt::simple::is_user_declared_value_term(name)
}

/// Whether the language version in force has the value-taking `last` /
/// `next` candidates (v6.e and later).
// Cost: O(1).
fn v6e_loop_values() -> bool {
    let version = crate::parser::current_language_version();
    version
        .strip_prefix("6.")
        .and_then(|s| s.chars().next())
        .is_some_and(|letter| letter >= 'e')
}

/// The expression the parser builds for the call form `last(ARGS)` /
/// `next(ARGS)`, for the RakuAST lowering of the same call. `None` when the
/// compile-time check refuses the arguments (the parser reports that as an
/// error; the lowering leaves the call to run time).
// Cost: O(a), a = number of arguments.
pub fn loop_control_expr(name: &str, args: Vec<Expr>) -> Option<Expr> {
    // `next |c` slips a capture that may hold a label: the call form, never a
    // value (see `loop_control_call_form`).
    if let [
        Expr::Unary {
            op: TokenKind::Pipe,
            ..
        },
    ] = args.as_slice()
    {
        return Some(loop_control_call(name, args));
    }
    loop_control_with_args(name, args, "").ok()
}

/// Build the node for `name` applied to `args` (`at` is where the argument
/// list starts, for the compile-time diagnostic's position).
fn loop_control_with_args(name: &str, args: Vec<Expr>, at: &str) -> Result<Expr, PError> {
    let kind = match name {
        "last" => Some(ControlFlowKind::Last),
        "next" => Some(ControlFlowKind::Next),
        _ => None,
    };
    if let Some(kind) = kind
        && args.len() == 1
        && v6e_loop_values()
    {
        let value = args.into_iter().next().map(Box::new);
        return Ok(Expr::ControlFlow {
            kind,
            label: None,
            value,
            take_value: false,
        });
    }
    // A word quote (`last <a>`) and a constant (`last pi`) are left to the run
    // time, as rakudo does.
    let named = |at: &str| {
        at.starts_with('<') || at.starts_with(char::is_alphabetic) && !at.starts_with("Nil")
    };
    if !ws(at).is_ok_and(|(at, _)| named(at))
        && let Some(types) = static_non_label_arg_types(&args)
    {
        return Err(never_work_error(name, &types, at));
    }
    Ok(loop_control_call(name, args))
}

/// The type names of `args` when every one is a literal whose type is known
/// at compile time and cannot be a `Label` — the calls rakudo's optimizer
/// refutes against the `( --> Nil)` / `(Label:D $x --> Nil)` candidates.
fn static_non_label_arg_types(args: &[Expr]) -> Option<Vec<String>> {
    args.iter()
        .map(|arg| match arg.peel_parens() {
            Expr::Literal(v)
                if matches!(
                    v.view(),
                    crate::ast::LitView::Int(_)
                        | crate::ast::LitView::BigInt(_)
                        | crate::ast::LitView::Num(_)
                        | crate::ast::LitView::Rat(..)
                        | crate::ast::LitView::Str(_)
                ) =>
            {
                Some(v.type_name())
            }
            Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Nil) => {
                Some("Nil".to_string())
            }
            _ => None,
        })
        .collect()
}

/// Rakudo's compile-time `X::TypeCheck::Argument` for a loop-control call no
/// candidate can bind.
fn never_work_error(name: &str, types: &[String], at: &str) -> PError {
    let call = format!("Calling {name}({}) will never work with", types.join(", "));
    let message = if types.len() > 1 {
        format!("{call} signature of the proto ($?, *%)")
    } else {
        let mut signatures = String::from("    ( --> Nil)\n    (Label:D $x --> Nil)");
        if name != "redo" && v6e_loop_values() {
            signatures.push_str("\n    (\\x --> Nil)");
        }
        format!("{call} any of these multi signatures:\n{signatures}")
    };
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "objname",
        crate::ast::compile_error::ErrAttr::str(name.to_string()),
    );
    attrs.insert(
        "arguments",
        crate::ast::compile_error::ErrAttr::array(
            types
                .iter()
                .map(|t| crate::ast::compile_error::ErrAttr::str(t.clone()))
                .collect(),
        ),
    );
    let exception = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::TypeCheck::Argument"),
        attrs,
    );
    PError::fatal_with_exception_at(message, Box::new(exception), at)
}

fn loop_control_call(name: &str, args: Vec<Expr>) -> Expr {
    Expr::Call {
        name: Symbol::intern(name),
        args,
        listop: false,
    }
}
