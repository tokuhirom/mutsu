mod args;
pub mod assign;
pub(super) mod class;
pub mod control;
pub mod decl;
mod idents;
mod lead;
pub(super) mod modifier;
mod modifier_tail;
mod pub_shims;
pub(super) mod simple;
pub mod simple_expr_stmt;
mod slang_statement_offer;
mod statement_boundary;
pub(in crate::parser) use statement_boundary::{
    LINE_ENDS, missing_block_separator, without_trailing_pod,
};
mod stmtlist;
pub mod sub;
pub mod sub_param;
pub(in crate::parser) mod trace;
mod unit_use_hoist;
pub(super) mod will_complain;
pub mod word_logical_split;

use super::memo::{MemoEntry, MemoKey, MemoStats, ParseMemo};
use super::parse_result::{BestError, MISSING_BLOCK, PError, PResult, parse_char};
use rustc_hash::FxHashMap as HashMap;
use std::cell::RefCell;

use crate::ast::Stmt;

use super::helpers::{
    is_ident_char, is_raku_identifier_continue, is_raku_identifier_start,
    normalize_raku_identifier, ws, ws_bol, ws_statement, ws1,
};

// Re-export submodule items used across submodules
pub(in crate::parser) use args::keep_written_parens;
use args::{parse_stmt_call_args, parse_stmt_call_args_no_paren, parse_stmt_call_args_paren};
pub(in crate::parser) use assign::assign_stmt;
use assign::{
    parse_assign_expr_or_comma, parse_comma_or_expr, parse_comma_or_expr_item_no_word_logical,
    try_parse_assign_expr,
};
use class::class_decl_body;
use lead::{digit_led_expression, statement_lead_word};
pub(super) use modifier::is_stmt_modifier_keyword;
use modifier::parse_statement_modifier;
pub(in crate::parser) use sub::declared_paren_name;
use sub::{
    expr_position_method_decl, method_decl_body, method_decl_body_my, parse_param_list,
    parse_sub_traits, sub_decl_body,
};

// Re-export the identifier/keyword/variable-name parsers moved to `idents`.
// `keyword`/`parse_raku_ident` are referenced from sibling parser modules
// (`primary`, `expr`) and must keep their original `pub(super)` reach; the
// others are only used within the `stmt` descendant tree.
pub use idents::declared_name_colonpairs;
pub(super) use idents::{ends_word, keyword, parse_raku_ident};
use idents::{
    error_variable, ident, lexical_var_name, qualified_ident, starts_unit_class_role_grammar,
    unnameable_variable, var_name,
};

// Re-export the block/statement-list parsers moved to `stmtlist`.
pub(in crate::parser) use control::missing_block_error;
pub(in crate::parser) use stmtlist::block;
pub(in crate::parser) use stmtlist::close_block;
pub(in crate::parser) use stmtlist::package_body_block;
pub(super) use stmtlist::{block_inner, stmt_list_partial};
use stmtlist::{method_block, package_body_block_with_captures, routine_block};
pub(in crate::parser) use stmtlist::{next_line_opens_with_plain_term, partial_parse_skips};
pub(in crate::parser) use stmtlist::{stmt_list_pub, stmt_list_with_lines_pub};

// Re-export the thin public-accessor shims moved to `pub_shims`, all at their
// original `pub(super)` visibility (consumed by `primary`/`expr`).
pub(super) use pub_shims::{
    constant_decl_pub, default_stmt_pub, expr_position_method_decl_pub, for_stmt_pub,
    given_stmt_pub, has_decl_pub, has_term_at_pub, hyper_for_stmt_pub, ident_pub, if_stmt_pub,
    labeled_loop_stmt_pub, lazy_for_stmt_pub, let_stmt_pub, loop_stmt_pub, my_decl_expr_pub,
    name_null_error_pub, parse_arglist_pub, parse_extended_sub_name, parse_one_trait_pub,
    parse_param_list_pub, parse_param_list_with_return_pub, parse_pointy_param_pub,
    parse_return_type_annotation_pub, parse_sub_name_pub, parse_sub_traits_pub, pragma_stmt_pub,
    proto_decl_pub, race_for_stmt_pub, repeat_stmt_pub, statement_pub, sub_decl_body_pub,
    sub_decl_with_semicolon_mode_pub, temp_stmt_pub, token_decl_pub, unless_stmt_pub,
    until_stmt_pub, when_stmt_pub, while_stmt_pub, with_stmt_pub,
};

thread_local! {
    static STMT_MEMO_TLS: RefCell<HashMap<MemoKey, MemoEntry<Stmt>>> = RefCell::new(HashMap::default());
    static STMT_MEMO_STATS_TLS: RefCell<MemoStats> = RefCell::new(MemoStats::default());
    /// The anonymous-state names (`__ANON_STATE#<id>__`) each memoized statement
    /// minted into its ENCLOSING block's scope, keyed exactly like `STMT_MEMO`.
    ///
    /// A memo hit replays a statement parsed under a different — often
    /// discarded — lexical scope (`block_stmt` speculatively parses `{ … }` as a
    /// hash first, then re-parses it as a block; the second parse is a pure memo
    /// hit). The names were recorded in that first scope, so without replaying
    /// them here the surviving block would emit no implicit `state` declaration
    /// for its bare `$` — see `simple::take_anon_state_decls`.
    static STMT_ANON_STATES_TLS: RefCell<HashMap<MemoKey, Vec<String>>> =
        RefCell::new(HashMap::default());
}

static STMT_MEMO: ParseMemo<Stmt> = ParseMemo::new(&STMT_MEMO_TLS, &STMT_MEMO_STATS_TLS);

fn stmt_memo_key(input: &str) -> Option<MemoKey> {
    super::memo::memo_key(input)
}

pub(super) fn reset_statement_memo() {
    STMT_MEMO.reset();
    STMT_ANON_STATES_TLS.with(|m| m.borrow_mut().clear());
    VAR_TRAIT_RUNS_TLS.with(|m| m.borrow_mut().clear());
    slang_statement_offer::reset();
}

thread_local! {
    /// What [`var_traits_of`] made of the statement at each position: a
    /// statement list parsed again replays the memoized statement, and its
    /// user variable traits must not run twice (#20166).
    static VAR_TRAIT_RUNS_TLS: RefCell<HashMap<MemoKey, Result<Vec<Stmt>, String>>> =
        RefCell::new(HashMap::default());
}

/// `stmt`, the statement parsed at `input`, as the statements its scope keeps
/// once its user variable traits ran (`simple::run_var_traits`), once per
/// position like the statement's own parse.
// Cost: O(1) for a position already seen; `run_var_traits` otherwise.
pub(super) fn var_traits_of(input: &str, stmt: Stmt) -> Result<Vec<Stmt>, String> {
    if crate::var_trait_lift::liftable_traits(&stmt, true).is_none() {
        return Ok(vec![stmt]);
    }
    let key = stmt_memo_key(input);
    if let Some(key) = key
        && let Some(done) = VAR_TRAIT_RUNS_TLS.with(|m| m.borrow().get(&key).cloned())
    {
        return done;
    }
    let done = simple::run_var_traits(stmt);
    if let Some(key) = key {
        VAR_TRAIT_RUNS_TLS.with(|m| m.borrow_mut().insert(key, done.clone()));
    }
    done
}

pub(super) fn reset_user_subs() {
    simple::reset_user_subs();
}

pub(super) fn set_eval_operator_preseed(names: Vec<String>) {
    simple::set_eval_operator_preseed(names);
}

pub(super) fn set_eval_caller_operators(operators: simple::CallerOperators) {
    simple::set_eval_caller_operators(operators);
}

pub(super) fn set_eval_user_type_preseed(names: Option<std::sync::Arc<simple::CallerTypes>>) {
    simple::set_eval_user_type_preseed(names);
}

pub(super) fn set_eval_user_value_term_preseed(names: Vec<String>) {
    simple::set_eval_user_value_term_preseed(names);
}

pub(super) fn set_eval_user_sub_preseed(names: Vec<String>) {
    simple::set_eval_user_sub_preseed(names);
}

pub(super) fn set_eval_language_version_preseed(version: Option<String>) {
    simple::set_eval_language_version_preseed(version);
}

pub(super) fn statement_memo_stats() -> (usize, usize, usize) {
    STMT_MEMO.stats()
}

/// Statement parser function type.
type StmtParser = fn(&str) -> PResult<'_, Stmt>;

/// A statement parser and the leading words it can start with.
///
/// A parser listed with words takes its first step as `keyword(w, input)` for
/// one of them and otherwise fails softly, touching no state: on a statement
/// whose leading word is none of them it would fail without looking further,
/// so [`statement`] skips it (#19807). `ANY` is a parser that may start
/// anywhere (a sigil, a label, a block, a dynamically registered declarator,
/// or a head that does more than one keyword test).
type GatedParser = (StmtParser, &'static [&'static str]);

/// The leading words of a parser that is always tried.
const ANY: &[&str] = &[];

/// Dispatch table for statement parsers.
/// Each parser is tried in order until one succeeds.
/// Order is critical — do not reorder without careful consideration.
const STMT_PARSERS: &[GatedParser] = &[
    (decl::use_stmt, &["use"]),
    (decl::import_stmt, &["import"]),
    (decl::no_stmt, &["no"]),
    (decl::need_stmt, &["need"]),
    (class::unit_module_stmt, &["unit"]),
    (decl::my_decl, ANY),
    (decl::constant_stmt, ANY),
    (class::augment_class_decl, &["augment"]),
    (class::anon_class_decl, &["anon"]),
    (class::class_decl, &["class"]),
    (class::native_decl, &["native"]),
    (class::declare_decl, ANY),
    (class::role_decl, &["role"]),
    (class::grammar_decl, ANY),
    (class::module_stmt, &["module"]),
    (decl::subset_decl, &["subset"]),
    (decl::anon_enum_decl, &["anon"]),
    (decl::enum_decl, &["enum"]),
    (decl::has_decl, &["has", "HAS"]),
    (class::does_decl, &["does"]),
    (class::trusts_decl, &["trusts"]),
    (class::proto_decl, &["proto"]),
    (sub::anon_multi_check, ANY),
    (sub::sub_decl, ANY),
    (sub::method_decl, ANY),
    (sub::submethod_decl, ANY),
    (class::token_decl, ANY),
    (simple::say_stmt, &["say"]),
    (simple::put_stmt, &["put"]),
    (simple::print_stmt, &["print"]),
    (simple::note_stmt, &["note"]),
    (control::if_stmt, &["if"]),
    (control::unless_stmt, &["unless"]),
    (control::with_stmt, &["with", "without"]),
    (control::labeled_loop_stmt, ANY),
    (control::foreach_stmt, &["foreach"]),
    (control::race_for_stmt, &["race"]),
    (control::hyper_for_stmt, &["hyper"]),
    (control::for_stmt, ANY),
    (control::while_stmt, &["while"]),
    (control::until_stmt, &["until"]),
    (control::loop_stmt, &["loop"]),
    (control::repeat_stmt, &["repeat"]),
    (control::given_stmt, &["given"]),
    (control::when_stmt, &["when"]),
    (control::default_stmt, &["default"]),
    (simple::return_stmt, ANY),
    (simple::goto_stmt, &["goto"]),
    (simple::last_stmt, &["last"]),
    (simple::next_stmt, &["next"]),
    (simple::redo_stmt, &["redo"]),
    (simple::die_stmt, &["fail", "die"]),
    (simple::take_stmt, ANY),
    (simple::catch_stmt, &["CATCH"]),
    (simple::control_stmt, &["CONTROL"]),
    (simple::phaser_stmt, ANY),
    (control::react_stmt, &["react"]),
    (control::whenever_stmt, &["whenever"]),
    (class::package_stmt, ANY),
    (class::also_trait_stmt, &["also"]),
    (simple::let_stmt, &["let"]),
    (simple::temp_stmt, &["temp"]),
    (simple::known_call_stmt, ANY),
    (assign_stmt, ANY),
    (simple::block_stmt, ANY),
];

fn statement(input: &str) -> PResult<'_, Stmt> {
    use crate::parser::expr::precedence;
    let (input, _) = ws(input)?;
    precedence::brace_goal::as_statement(|| statement_inner(input))
        .map_err(|err| precedence::at_expression(err, input))
        // A refusal that names no position of its own is about this statement.
        .map_err(|err| {
            let start = ws(input).map_or(input, |(rest, ())| rest);
            err.or_at(start)
        })
}

thread_local! {
    /// Where the innermost statement being parsed starts: the address of its
    /// text, only ever compared.
    static STATEMENT_START: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Whether the innermost statement being parsed starts at `input`.
// Cost: O(1).
pub(in crate::parser) fn starts_at(input: &str) -> bool {
    STATEMENT_START.get() == input.as_ptr() as usize
}

fn statement_inner(input: &str) -> PResult<'_, Stmt> {
    let (input, _) = ws(input)?;
    let outer = STATEMENT_START.replace(input.as_ptr() as usize);
    let result = statement_at(input);
    STATEMENT_START.set(outer);
    result
}

/// [`statement`] at its first character.
fn statement_at(input: &str) -> PResult<'_, Stmt> {
    // Rakudo accepts a leading pipe before a declaration, including the
    // `|# ...` spelling used for a documentation line before a method.  The
    // pipe is an expression prefix in other contexts, but declaration parsers
    // need to see the keyword at the start of the statement or a method/has
    // declaration is misparsed as an expression followed by a detached block.
    // Strip it only when the following token is a declaration keyword; plain
    // `|` expressions keep their normal parsing path below.
    if let Some(after_pipe) = input.strip_prefix('|') {
        let (after_pipe_ws, _) = ws(after_pipe)?;
        const DECLARATION_KEYWORDS: &[&str] = &[
            "also",
            "anon",
            "class",
            "constant",
            "declare",
            "does",
            "enum",
            "grammar",
            "has",
            "let",
            "method",
            "module",
            "my",
            "native",
            "package",
            "proto",
            "role",
            "rule",
            "state",
            "sub",
            "submethod",
            "subset",
            "temp",
            "token",
            "trusts",
            "unit",
        ];
        if DECLARATION_KEYWORDS
            .iter()
            .any(|keyword_name| keyword(keyword_name, after_pipe_ws).is_some())
            && let Ok(result) = statement(after_pipe)
        {
            return Ok(result);
        }
    }

    if let Some(cached) = STMT_MEMO.get(input) {
        // See `STMT_ANON_STATES_TLS`: the replayed statement's bare `$`s were
        // recorded into the scope of the parse that filled the memo.
        if let Some(names) = stmt_memo_key(input)
            .and_then(|key| STMT_ANON_STATES_TLS.with(|m| m.borrow().get(&key).cloned()))
        {
            for name in &names {
                simple::record_anon_state_name(name);
            }
        }
        return cached;
    }
    let anon_states_before = simple::current_scope_anon_state_count();
    // A slang's own `statement-control` productions compete ahead of the
    // built-in ones (ADR-15762 §2.1).
    if let Some(result) = simple::statement_control_hook(input) {
        STMT_MEMO.store(input, &result);
        return result;
    }
    // ... and after a `multi`/`proto`/`only` keyword, as rakudo's
    // `multi-declarator` parses `<declarator>` (#16888).
    if let Some(result) = simple::multi_declarator_hook(input) {
        STMT_MEMO.store(input, &result);
        return result;
    }
    if let Some(lead) = statement_lead_word(input)
        && let Err(refused) =
            crate::parser::primary::ident::lone_keyword::refuse_glued(lead, &input[lead.len()..])
    {
        let result = Err(refused);
        STMT_MEMO.store(input, &result);
        return result;
    }
    if let Some(refused) = decl::malformed_declarator::refusal(input) {
        let result = Err(refused);
        STMT_MEMO.store(input, &result);
        return result;
    }
    let input_len = input.len();
    let mut best_error = BestError::default();

    // Try each statement parser in order, skipping the keyword-led ones
    // whose keyword the statement does not start with (see `GatedParser`).
    // Their errors only matter when no parser succeeds; they are then made
    // and offered in the table's order, so the error is the one trying
    // every parser would have reported.
    let lead = statement_lead_word(input);
    let mut failed: Vec<(usize, PError)> = Vec::new();
    let mut early_success = digit_led_expression(input, lead);
    for (i, &(parser, leads)) in STMT_PARSERS.iter().enumerate() {
        if early_success.is_some() {
            break;
        }
        if let Some(lead) = lead
            && !leads.is_empty()
            && !leads.contains(&lead)
        {
            continue;
        }
        match parser(input) {
            Ok(r) => {
                early_success = Some(r);
                break;
            }
            Err(err) => {
                if err.is_fatal() {
                    let result = Err(err);
                    STMT_MEMO.store(input, &result);
                    return result;
                }
                failed.push((i, err));
            }
        }
    }

    let result = if let Some(r) = early_success {
        Ok(r)
    } else {
        // Fall back to expression statement
        match simple::expr_stmt(input) {
            Ok(r) if !fails_in_block(&failed, lead, r.0) => Ok(r),
            Err(err) if err.is_fatal() && !fails_behind(&failed, lead, err.remaining_len) => {
                Err(err)
            }
            read => {
                // Only now are the table's errors read: an expression
                // statement that parses never needs them.
                offer_in_table_order(input, lead, failed, &mut best_error);
                if let Err(err) = read
                    && !err.is_fatal()
                {
                    best_error.offer(err, input_len);
                }
                Err(best_error
                    .into_error()
                    .unwrap_or_else(|| PError::expected_at("statement", input)))
            }
        }
    };
    let mut result = result
        .and_then(|(rest, stmt)| routine_decl_modifier(input, rest, stmt))
        .and_then(|parsed| declaration_as_operand(input, parsed));
    if let Ok((rest, stmt)) = &mut result {
        place_modified_body(input, stmt);
        crate::parser::decl_doc::attach_stmt(input, rest, stmt);
        simple::note_package_declared(stmt);
    }
    // A statement that is the whole text leaves nothing after it to fail, so
    // its statement list is not parsed again: no copy of its tree is kept.
    if !matches!(&result, Ok((rest, _)) if rest.is_empty() && super::memo::starts_buffer(input)) {
        STMT_MEMO.store(input, &result);
    }
    let minted = simple::current_scope_anon_state_names_from(anon_states_before);
    if !minted.is_empty()
        && let Some(key) = stmt_memo_key(input)
    {
        STMT_ANON_STATES_TLS.with(|m| m.borrow_mut().insert(key, minted));
    }
    result
}

/// Whether a control statement (`given 1 { say 1 2 }`) failed in its block, when
/// the statement could only be read as a call (`given 1`) or a name (`for`) that
/// ends where `rest` starts, before that block.
// Cost: O(p + n), p = the statement parsers that failed, n = the length of the
// header.
fn fails_in_block(failed: &[(usize, PError)], lead: Option<&str>, rest: &str) -> bool {
    let rest = ws(rest).map_or(rest, |(rest, _)| rest);
    !rest.starts_with([';', '}', ')', ',', '=', '.'])
        && rest
            .find('{')
            .is_some_and(|block| fails_behind(failed, lead, Some(rest.len() - block)))
}

/// Whether the parser of the control statement `lead` failed behind the point
/// with `left` bytes left, where its other reading, a call, ends or fails.
// Cost: O(p), p = the statement parsers that failed.
fn fails_behind(failed: &[(usize, PError)], lead: Option<&str>, left: Option<usize>) -> bool {
    let control = lead.is_some_and(|lead| {
        matches!(
            lead,
            "for"
                | "given"
                | "when"
                | "default"
                | "with"
                | "without"
                | "while"
                | "until"
                | "whenever"
        )
    });
    let Some(left) = left.filter(|_| control) else {
        return false;
    };
    let behind = |err: &PError| err.remaining_len.is_some_and(|len| len < left);
    failed.iter().any(|(_, err)| behind(err))
}

/// Offer the errors of a statement no parser matched, in the table's order:
/// the ones tried (`failed`, with their table index) and the ones skipped for
/// their leading word, whose soft keyword failure is made here.
// Cost: O(p), p = statement parsers.
fn offer_in_table_order(
    input: &str,
    lead: Option<&str>,
    failed: Vec<(usize, PError)>,
    best_error: &mut BestError,
) {
    let input_len = input.len();
    let mut failed = failed.into_iter().peekable();
    for (i, &(parser, leads)) in STMT_PARSERS.iter().enumerate() {
        if let Some((_, err)) = failed.next_if(|(at, _)| *at == i) {
            best_error.offer(err, input_len);
            continue;
        }
        let skipped = lead.is_some_and(|lead| !leads.is_empty() && !leads.contains(&lead));
        if skipped && let Err(err) = parser(input) {
            best_error.offer(err, input_len);
        }
    }
}

/// A statement written with modifiers, which the modifier parser records only
/// the end of, starts where the statement does (`ast::parsed::Modified::body`).
// Cost: O(h), h = leaked heredoc regions.
fn place_modified_body(input: &str, stmt: &mut Stmt) {
    if let Stmt::Ast(node) = stmt
        && let crate::ast::parsed::ParsedStmt::Modified(m) = node.as_mut()
        && m.body.is_some()
        && m.body.from == m.body.to
    {
        let start = crate::parser::primary::source_span(input, input);
        if start.is_some() && start.from < m.body.to {
            m.body.from = start.from;
        }
    }
}

/// `class D { } == 1;`: a package, enum or subset declaration is a term, so an
/// infix after it on its line makes the statement an expression.
// Cost: O(w), w = whitespace after the declaration; O(n) more, n = length of
// the statement, when something other than its end follows on the line.
fn declaration_as_operand<'a>(input: &'a str, parsed: (&'a str, Stmt)) -> PResult<'a, Stmt> {
    let (rest, stmt) = &parsed;
    // `subset S of Int; .say`: the declaration took its `;`.
    if crate::parser::primary::source_tail(input, rest)
        .is_some_and(|tail| tail.before().trim_end().ends_with(';'))
    {
        return Ok(parsed);
    }
    let after = rest.trim_start_matches([' ', '\t']);
    let ends = after.is_empty() || after.starts_with(['\n', '\r', ';', '}', ')', ']', '#']);
    if ends
        || matches!(stmt, Stmt::SubDecl { .. })
        || !crate::rakuast::is_compile_time_declaration(stmt)
    {
        return Ok(parsed);
    }
    match simple::expr_stmt(input) {
        Ok((tail, whole)) if tail.len() < after.len() => Ok((tail, whole)),
        // `enum E <a b> cmp 3 cmp 4`: the operators refuse each other.
        Err(error) if error.is_fatal() && !crate::parser::second_term::is_second_term(&error) => {
            Err(error)
        }
        _ => match dangling_infix(after) {
            Some(end) => Err(PError::fatal_at(
                "X::Comp::AdHoc: Missing required term after infix".to_string(),
                end,
            )),
            None => Ok(parsed),
        },
    }
}

/// What follows the infix that `after`, the text behind a declaration,
/// consists of up to its end or a comma: `class A { } does;`.
// Cost: O(w + k), w = length of the infix, k = the operators.
pub(in crate::parser) fn dangling_infix(after: &str) -> Option<&str> {
    let length = after.find(|c: char| c.is_whitespace() || ";)]},".contains(c));
    let (infix, end) = after.split_at(length.unwrap_or(after.len()));
    let behind = end.trim_start();
    let ends = behind.is_empty() || behind.starts_with([';', ')', ']', '}', ',']);
    let written = ["} ", infix].concat();
    let is_infix = matches!(
        infix,
        "+" | "-" | "*" | "/" | "%" | "~" | "|" | "&" | "^" | "x"
    ) || crate::parser::source_ends_with_infix(&written);
    (ends && !infix.is_empty() && is_infix).then_some(end)
}

/// `sub a() { } given 3`: a statement modifier on the same line as a routine,
/// package, enum or subset declaration. The declaration itself is compile-time and happens anyway; the
/// modifier only governs evaluating the statement's (sunk) value, so its
/// condition or topic still runs. Left unparsed, the modifier keyword became a
/// statement of its own (#10257).
fn routine_decl_modifier<'a>(input: &str, rest: &'a str, stmt: Stmt) -> PResult<'a, Stmt> {
    // After a `;` the declaration took, a new statement starts.
    if !crate::rakuast::is_compile_time_declaration(&stmt)
        || crate::parser::primary::source_tail(input, rest)
            .is_some_and(|tail| tail.before().trim_end().ends_with(';'))
    {
        return Ok((rest, stmt));
    }
    same_line_modifier(rest, stmt)
}

/// A statement modifier on the same line after a statement that ends in a
/// closing `}` (a routine declaration, a block-form phaser): the modifier
/// governs the statement's value, and its condition or topic still runs. A
/// line break after the `}` ends the statement instead.
// Cost: O(w) plus the modifier's parse, w = whitespace after `stmt`.
pub(super) fn same_line_modifier(rest: &str, stmt: Stmt) -> PResult<'_, Stmt> {
    let (r_ws, _) = ws(rest)?;
    if rest[..rest.len() - r_ws.len()].contains('\n') || !is_stmt_modifier_keyword(r_ws) {
        return Ok((rest, stmt));
    }
    parse_statement_modifier(rest, stmt)
}

/// Parse a full program (sequence of statements).
pub(super) fn program(input: &str) -> PResult<'_, Vec<Stmt>> {
    // Strip BOM if present
    let input = if let Some(stripped) = input.strip_prefix('\u{FEFF}') {
        stripped
    } else {
        input
    };
    // Enable SetLine emission so that source line tracking works for
    // backtraces and $?LINE at the top level.
    stmtlist::stmt_list_with_mode(input, true, true)
}

/// [`program`] as the unit runs: finalized by `rakuast::frontend::finish_unit`, the
/// tree the compiler sees. For the tests that assert the executable shape.
#[cfg(test)]
pub(super) fn lowered_program(input: &str) -> PResult<'_, Vec<Stmt>> {
    let (rest, stmts) = program(input)?;
    let stmts = crate::rakuast::frontend::finish_unit(stmts).map_err(PError::from_runtime)?;
    Ok((rest, stmts))
}

/// This module's per-unit thread-locals, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take(&STMT_MEMO_TLS, HashMap::default());
    unit.take(&STMT_ANON_STATES_TLS, HashMap::default());
    slang_statement_offer::suspend_unit_state(unit);
    simple::suspend_unit_state(unit);
    sub_param::suspend_unit_state(unit);
    sub::suspend_unit_state(unit);
    modifier::suspend_unit_state(unit);
    trace::suspend_unit_state(unit);
}

#[cfg(test)]
mod tests;
#[cfg(test)]
mod tests_2;
#[cfg(test)]
mod tests_3;
#[cfg(test)]
mod tests_4;
#[cfg(test)]
mod tests_lead_dispatch;
