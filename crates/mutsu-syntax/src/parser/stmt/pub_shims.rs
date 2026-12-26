//! Thin public-accessor delegation shims.
//!
//! Moved out of `stmt/mod.rs` (§7-8 cohesive split). Each function here is a
//! one-line wrapper that exposes a parser entry point (living in a sibling
//! submodule) to external callers — primarily `primary.rs` / `expr.rs`, which
//! need to parse statement/declaration fragments in expression context. They
//! are re-exported from `mod.rs` at their original `pub(super)` visibility.

use super::*;

/// Public accessor for ident (used by primary.rs for hash literal detection).
pub fn ident_pub(input: &str) -> PResult<'_, String> {
    ident(input)
}

/// Public accessor for `temp_stmt` (used by `container.rs` for `(temp @a)` parsing).
pub fn temp_stmt_pub(input: &str) -> PResult<'_, crate::ast::Stmt> {
    simple_expr_stmt::temp_stmt(input)
}

/// Public accessor for `let_stmt` (used by `container.rs` for `(let $x)` parsing).
pub fn let_stmt_pub(input: &str) -> PResult<'_, crate::ast::Stmt> {
    simple_expr_stmt::let_stmt(input)
}

/// Public accessor for parse_param_list (used by primary.rs for arrow lambda sub-signatures).
pub fn parse_param_list_pub(input: &str) -> PResult<'_, Vec<crate::ast::ParamDef>> {
    parse_param_list(input)
}

/// Public accessor for parse_param_list_with_return (used by signature literals).
pub fn parse_param_list_with_return_pub(
    input: &str,
) -> PResult<'_, (Vec<crate::ast::ParamDef>, Option<String>)> {
    sub::parse_param_list_with_return(input)
}

pub fn parse_return_type_annotation_pub(input: &str) -> PResult<'_, String> {
    sub::parse_return_type_annotation(input)
}

/// One trait at the start of `input` (a slang token's `<trait>`).
// Cost: O(n), n = size of the trait.
pub fn parse_one_trait_pub(input: &str) -> PResult<'_, sub::SubTraits> {
    sub::parse_sub_traits_upto(input, Some(1))
}

/// The argument list at the start of `input` (a slang token's `<arglist>`),
/// without its parentheses: empty when a `)` follows.
// Cost: O(n), n = size of the list.
pub fn parse_arglist_pub(input: &str) -> PResult<'_, Vec<crate::ast::CallArg>> {
    let (rest, _) = ws(input)?;
    if rest.starts_with(')') || rest.is_empty() {
        return Ok((rest, Vec::new()));
    }
    args::parse_remaining_call_args(rest)
}

pub fn parse_sub_traits_pub(input: &str) -> PResult<'_, sub::SubTraits> {
    sub::parse_sub_traits(input)
}

/// A `token`, `rule` or `regex` declaration, as a term.
// Cost: O(n), n = its length.
pub fn token_decl_pub(input: &str) -> PResult<'_, Stmt> {
    class::token_decl(input)
}

pub fn parse_sub_name_pub(input: &str) -> PResult<'_, String> {
    sub::parse_sub_name(input)
}

/// Read named colon pairs attached to a routine reference. The caller
/// supplies the end of the qualified identifier so ordinary references and
/// operator-category spellings such as `infix:<+>` use their existing paths.
pub fn parse_extended_sub_name<'a>(
    input: &'a str,
    suffix: &'a str,
    allow_parenthesized: bool,
) -> Option<(&'a str, String)> {
    let after_colon = suffix.strip_prefix(':')?;
    if !after_colon.starts_with(|c: char| c.is_alphanumeric() || c == '_') {
        return None;
    }
    let (rest, name) = sub::parse_sub_name_inner(input, false, allow_parenthesized).ok()?;
    (rest.len() < suffix.len() && !name.contains(sub::DEFERRED_NAME_MARK)).then_some((rest, name))
}

/// Public accessor for sub_decl_with_semicolon_mode (used by primary/ident.rs for multi sub exprs).
pub fn sub_decl_with_semicolon_mode_pub(
    input: &str,
    allow_main_semicolon_decl: bool,
) -> PResult<'_, Stmt> {
    sub::sub_decl_with_semicolon_mode(input, allow_main_semicolon_decl)
}

/// Public accessor for sub_decl_body (used by primary/ident for the
/// expression-form named sub `my $s = sub foo {...}` — input is positioned at
/// the sub NAME, after the `sub` keyword).
pub fn sub_decl_body_pub(input: &str) -> PResult<'_, Stmt> {
    sub::sub_decl_body(input, false, false, false)
}

/// Public accessor for a named `method NAME ...` in expression position (after
/// the declarator keyword and whitespace).
pub fn expr_position_method_decl_pub(input: &str, is_submethod: bool) -> PResult<'_, Stmt> {
    expr_position_method_decl(input, is_submethod)
}

/// Public accessor for `proto ...` in expression position (input at `proto`).
pub fn proto_decl_pub(input: &str) -> PResult<'_, Stmt> {
    class::proto_decl(input)
}

/// Public accessor for constant declaration parser (used by primary.rs in expression context).
pub fn constant_decl_pub(input: &str) -> PResult<'_, Stmt> {
    decl::constant_decl(input)
}

/// Public accessor for the null-name-component error (used by the bareword
/// type-name parser in `primary/ident`, which qualifies names of its own).
pub fn name_null_error_pub() -> super::PError {
    idents::name_null_error()
}

/// Public accessor for statement (used by primary.rs for do-statement expressions).
pub fn statement_pub(input: &str) -> PResult<'_, Stmt> {
    statement(input)
}

/// Parse `my`/`our`/`state` in expression context — does not consume
/// semicolons or apply statement modifiers.
pub fn my_decl_expr_pub(input: &str) -> PResult<'_, Stmt> {
    decl::my_decl_expr(input)
}

/// Whether the `has` at `input` is read as a term (`decl::has_tail`).
pub fn has_term_at_pub(input: &str) -> bool {
    decl::has_tail::is_term_at(input)
}

/// Parse a `has` declaration in expression context.
pub fn has_decl_pub(input: &str) -> PResult<'_, Stmt> {
    decl::has_decl(input)
}

/// Public accessor for `for` statement parser (used by primary.rs for `for` expressions).
pub fn for_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::for_stmt(input)
}

/// Public accessor for `lazy for` statement parser (used by primary.rs for `lazy for` expressions).
/// Input should start at `for` (not `lazy`).
pub fn lazy_for_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::lazy_for_body(input)
}

/// Public accessor for `hyper for` in expression position. Input starts at `for`.
pub fn hyper_for_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::hyper_for_body(input)
}

/// Public accessor for `race for` in expression position. Input starts at `for`.
pub fn race_for_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::race_for_body(input)
}

/// Public accessor for `if` statement parser (used by primary.rs for `if` expressions).
pub fn if_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::if_stmt(input)
}

/// Public accessor for the `unless` statement parser (an `unless` term).
pub fn unless_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::unless_stmt(input)
}

/// Public accessor for `while` statement parser (used by primary.rs for `while` expressions).
pub fn while_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::while_stmt(input)
}

/// Public accessor for `until` statement parser (used by primary.rs for `until` expressions).
pub fn until_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::until_stmt(input)
}

/// Public accessor for `loop` statement parser (used by primary.rs for `loop` expressions).
pub fn loop_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::loop_stmt(input)
}

/// Public accessor for the `repeat` statement parser (used by the term parser so
/// `(repeat { ... } while COND)` works as an expression, like `(loop ...)`).
pub fn repeat_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::repeat_stmt(input)
}

/// Public accessor for the `with`/`without` statement parser (used by the term parser
/// so `(with $x { ... })` works as an expression, like `(for ...)` already does).
pub fn with_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::with_stmt(input)
}

/// Public accessor for the `given` statement parser (used by the term parser for
/// `(given $x { ... })` as an expression).
pub fn given_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::given_stmt(input)
}

/// Public accessor for the `when` statement parser. Raku's `(...)` is a semilist
/// of *statements*, so a `when`/`default` clause is a legal term there
/// (`$_ == 42 and (default { ... })` — control.rakudoc). Both clauses signal a
/// match by raising `succeed`, which unwinds the enclosing topicalizer exactly
/// as the statement form does.
pub fn when_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::when_stmt(input)
}

/// Public accessor for the `default` statement parser — see `when_stmt_pub`.
pub fn default_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::default_stmt(input)
}

pub fn labeled_loop_stmt_pub(input: &str) -> PResult<'_, Stmt> {
    control::labeled_loop_stmt(input)
}

pub fn parse_pointy_param_pub(input: &str) -> PResult<'_, crate::ast::ParamDef> {
    control::parse_pointy_param(input)
}

/// The `use` / `no` / `need` statement at `input`.
// Cost: O(n), n = length of the statement; O(1) when no such keyword is there.
pub(in crate::parser) fn pragma_stmt_pub(input: &str) -> Option<(&str, Stmt)> {
    if !input.starts_with(['u', 'n']) {
        return None;
    }
    decl::use_stmt(input)
        .or_else(|_| decl::no_stmt(input))
        .or_else(|_| decl::need_stmt(input))
        .ok()
}
