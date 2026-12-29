//! The adverb at the end of an operand belongs to the operator before it.
//!
//! An adverb binds at item assignment's precedence, to the loosest operator
//! before it that is tighter: `1 + @a[0]:exists` hands `:exists` to `+`, and
//! `$x && %h<a>:exists` is refused, because `&&` takes no arguments. The term
//! parser has already given the adverb to the subscript it touches, which is
//! right only when no such operator stands before it. [`give_to_operator`]
//! moves it.

use super::list_infix::with_adverb;
use crate::ast::parsed::ParsedExpr;
use crate::ast::subscript_adverb::pair_key;
use crate::ast::{BinaryForm, Expr, Literal};
use crate::parser::expr::operators::LogicalOp;
use crate::parser::parse_result::PError;
use crate::parser::primary::container::{adverb_not_allowed_error, refuse_adverb_of_term};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// What an adverb does behind an expression.
enum Taker {
    /// It stays with the subscript.
    Term,
    /// The operator is called with it.
    Call,
    /// The operator is called without it, and nothing reads it.
    Drop,
    /// The operator, as spelled, takes none.
    Refuses(String),
}

/// `expr`, read from `input` up to `rest`, with the adverb of its last
/// subscript handed to its outermost operator. What follows at `rest` is no
/// operator tighter than a conditional.
// Cost: O(d), d = operators around the last term; O(n) more, n = length of the
// adverb, when there is one.
pub(super) fn give_to_operator(input: &str, rest: &str, mut expr: Expr) -> Result<Expr, PError> {
    if trailing_adverbs(&mut expr).is_none() || !ends_in_adverb(before(input, rest)) {
        return Ok(expr);
    }
    match taker(&expr) {
        Taker::Term => Ok(expr),
        Taker::Refuses(operator) if refused_later() => Ok(keep_refused(&operator, expr)),
        Taker::Refuses(operator) => Err(refusal(&operator, input)),
        Taker::Drop => {
            take_adverbs(&mut expr);
            Ok(expr)
        }
        Taker::Call => {
            // The call has no spelling of its own.
            while let Expr::Spelled(spelled) = expr {
                expr = spelled.expr;
            }
            match &mut expr {
                Expr::Unary { op, expr, .. } => return Ok(prefix_with_adverbs(op, expr)),
                Expr::Binary {
                    right,
                    form: BinaryForm::CaretPrefix,
                    ..
                } => return Ok(call_with_adverbs("prefix:<^>", None, right)),
                Expr::Binary {
                    left, op, right, ..
                } if !super::list_infix::takes_adverbs(op) => {
                    let name = format!("infix:<{}>", infix_spelling(op).unwrap_or_default());
                    return Ok(call_with_adverbs(&name, Some(left), right));
                }
                _ => {}
            }
            for pair in take_adverbs(&mut expr) {
                with_adverb(&mut expr, pair);
            }
            Ok(expr)
        }
    }
}

thread_local! {
    static REFUSE_LATER: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// While alive, `1 && .<a>:exists` parses to an application with an adverb.
/// Rakudo refuses it when it checks the finished tree, so a slang's action may
/// take the application apart before (Qwiratry's `when { … && .<a>:exists }`).
/// What stays in the tree is refused when it is lowered ([`refusal_of_call`]).
pub(crate) struct RefuseLater(bool);

impl RefuseLater {
    // Cost: O(1).
    pub(crate) fn enter() -> Self {
        RefuseLater(REFUSE_LATER.with(|f| f.replace(true)))
    }
}

impl Drop for RefuseLater {
    fn drop(&mut self) {
        REFUSE_LATER.with(|f| f.set(self.0));
    }
}

/// Whether the parse running is a slang's production. A compilation unit
/// loaded meanwhile keeps no spellings.
// Cost: O(1).
fn refused_later() -> bool {
    REFUSE_LATER.with(std::cell::Cell::get) && crate::ast::spelled::kept()
}

/// `expr`, an application of `operator`, as the routine's application with the
/// adverbs of its last operand.
// Cost: O(d), d = operators around the last term.
fn keep_refused(operator: &str, mut expr: Expr) -> Expr {
    while let Expr::Spelled(spelled) = expr {
        expr = spelled.expr;
    }
    if !matches!(expr, Expr::Binary { .. }) {
        return expr;
    }
    let pairs = take_adverbs(&mut expr);
    let Expr::Binary { left, right, .. } = expr else {
        return expr;
    };
    let mut operands = vec![*right];
    operands.extend(pairs);
    Expr::InfixFunc {
        name: operator.to_string(),
        left,
        right: operands,
        modifier: None,
    }
}

/// The error of an application of the core infix `operator` with an adverb,
/// where it takes none.
// Cost: O(n), n = length of `operator`.
pub(crate) fn refusal_of_call(operator: &str) -> Option<crate::ast::parse_failure::ParseFailure> {
    let error = refuses_adverbs(operator).then(|| refusal(operator, ""))?;
    Some(match error.exception {
        Some(exception) => crate::ast::parse_failure::ParseFailure::typed(*exception),
        None => crate::ast::parse_failure::ParseFailure::new(error.messages.join(", ")),
    })
}

/// The text of `input` up to `rest`, its tail.
// Cost: O(1).
fn before<'a>(input: &'a str, rest: &str) -> &'a str {
    input
        .get(..input.len().saturating_sub(rest.len()))
        .unwrap_or(input)
}

/// `You can't adverb &infix:<&&>`, reported at `input`.
// Cost: O(n), n = length of `operator`.
fn refusal(operator: &str, input: &str) -> PError {
    let mut error = adverb_not_allowed_error(&operator_name(operator));
    error.remaining_len = Some(input.len());
    error
}

/// How rakudo names the infix `operator`.
// Cost: O(n), n = its length.
pub(in crate::parser::expr) fn operator_name(operator: &str) -> String {
    if operator.contains(['<', '>']) {
        format!("&infix:\u{ab}{operator}\u{bb}")
    } else {
        format!("&infix:<{operator}>")
    }
}

/// `prefix:<->(OPERAND, |ADVERBS)`; `!%h<a>:exists` is told about `:!exists`.
// Cost: O(d), d = operators around the last term.
fn prefix_with_adverbs(op: &TokenKind, operand: &mut Expr) -> Expr {
    if *op == TokenKind::Bang && asks_exists(operand) {
        let message = "Precedence issue with ! and :exists, perhaps you meant :!exists?";
        return Expr::Call {
            name: Symbol::intern("die"),
            args: vec![Expr::Literal(Literal::str(message.to_string()))],
            listop: false,
        };
    }
    let name = prefix_spelling(op).unwrap_or("!");
    call_with_adverbs(&format!("prefix:<{name}>"), None, operand)
}

/// The call `name(FIRST, LAST, |ADVERBS)`, the adverbs taken from `last`.
// Cost: O(d), d = operators around the last term.
fn call_with_adverbs(name: &str, first: Option<&mut Expr>, last: &mut Expr) -> Expr {
    let taken = |operand: &mut Expr| std::mem::replace(operand, Expr::Literal(Literal::NIL));
    let pairs = take_adverbs(last);
    let mut args: Vec<Expr> = first.map(taken).into_iter().collect();
    args.push(taken(last));
    args.extend(pairs);
    Expr::Call {
        name: Symbol::intern(name),
        args,
        listop: false,
    }
}

/// The spelling of a symbolic prefix operator that is a routine.
// Cost: O(1).
fn prefix_spelling(op: &TokenKind) -> Option<&'static str> {
    match op {
        TokenKind::PlusPlus => Some("++"),
        TokenKind::MinusMinus => Some("--"),
        _ => crate::parser::sink_describe::pure_prefix_symbol(op),
    }
}

/// What the outermost operator of `expr` does with an adverb.
// ast-walkers: allow -- looks at the outermost operator only, below its spelling or negation
// Cost: O(1).
fn taker(expr: &Expr) -> Taker {
    match expr {
        Expr::Spelled(spelled) => taker(&spelled.expr),
        Expr::Binary {
            form: BinaryForm::CaretPrefix,
            ..
        } => Taker::Call,
        Expr::Binary { op, .. } => infix_taker(op),
        Expr::ChainedCompare { ops, .. } => {
            ops.last().map_or(Taker::Term, |(op, _)| infix_taker(op))
        }
        // `1 !== 2`: a negated infix. A prefix `!` is tighter than any infix
        // and has none for its operand.
        Expr::Unary {
            op: TokenKind::Bang,
            expr,
            word: false,
        } if matches!(**expr, Expr::Binary { .. }) => match taker(expr) {
            Taker::Refuses(operator) => Taker::Refuses(operator),
            _ => Taker::Term,
        },
        Expr::Unary {
            op: TokenKind::Pipe,
            word: false,
            ..
        } => Taker::Drop,
        Expr::Unary {
            op, word: false, ..
        } if prefix_spelling(op).is_some() => Taker::Call,
        Expr::InfixFunc { name, .. } if name.contains("ff") && is_flipflop(name) => {
            Taker::Refuses(name.clone())
        }
        Expr::InfixFunc { modifier: None, .. } => Taker::Call,
        Expr::MetaOp { meta, op, .. } if meta == "R" => {
            if refuses_adverbs(op) {
                Taker::Refuses(op.clone())
            } else {
                Taker::Call
            }
        }
        Expr::WhateverCurry(body, ..) => match taker(body) {
            Taker::Refuses(operator) => Taker::Refuses(operator),
            Taker::Term => Taker::Term,
            // rakudo primes the operator without the adverb.
            Taker::Call | Taker::Drop => Taker::Drop,
        },
        _ => Taker::Term,
    }
}

// Cost: O(1).
fn is_flipflop(name: &str) -> bool {
    matches!(name.trim_matches('^'), "ff" | "fff")
}

// Cost: O(1), a fixed list.
fn infix_taker(op: &TokenKind) -> Taker {
    match infix_spelling(op) {
        // Looser than item assignment, so the adverb is the term's.
        None
        | Some(
            "=>" | "..." | "...^" | "Z" | "X" | "and" | "or" | "xor" | "andthen" | "notandthen"
            | "orelse" | "minmax",
        ) => Taker::Term,
        Some(spelling) if refuses_adverbs(spelling) => Taker::Refuses(spelling.to_string()),
        Some(_) => Taker::Call,
    }
}

// Cost: O(1).
fn infix_spelling(op: &TokenKind) -> Option<&str> {
    Some(match op {
        TokenKind::AndAnd => "&&",
        TokenKind::OrOr => "||",
        TokenKind::SlashSlash => "//",
        TokenKind::XorXor => "^^",
        TokenKind::SmartMatch => "~~",
        TokenKind::BangTilde => "!~~",
        TokenKind::Ident(name) => name.as_str(),
        _ => return crate::parser::sink_describe::pure_op_symbol(op),
    })
}

/// `1 [&&] 2 :foo`: the adverb at `rest` behind the bracketed infix
/// `operator`, which may take none. `operand` starts with its right operand:
/// behind an operator looser than an adverb, the adverb is that operand's.
// Cost: O(n), n = length of the adverb.
pub(super) fn reject_adverb_of(operator: &str, operand: &str, rest: &str) -> Result<(), PError> {
    reject_adverb_behind(operator, operand, rest)?;
    if !refuses_adverbs(operator) {
        return Ok(());
    }
    super::chain_cmp::reject_chaining_adverb(rest, operator)
}

/// `1 && 2 :foo`: the adverb at `rest` behind the right operand of the
/// short-circuiting infix `op`, written at `written`. The program's own
/// `infix:<&&>` takes one.
// Cost: O(n), n = length of the adverb.
pub(super) fn reject_adverb_of_logical(
    written: &str,
    op: LogicalOp,
    rest: &str,
) -> Result<(), PError> {
    let spelling = match op {
        LogicalOp::AndAnd => "&&",
        LogicalOp::OrOr => "||",
        LogicalOp::DefinedOr => "//",
        LogicalOp::XorXor => "^^",
        _ => return Ok(()),
    };
    // (`Z&&` and a word that is l10n's are left alone.)
    if !written.trim_start_matches(['[', '!']).starts_with(spelling)
        || crate::parser::stmt::simple::is_user_defined_infix(spelling)
    {
        return Ok(());
    }
    super::chain_cmp::reject_chaining_adverb(rest, spelling)
}

/// `(1, 2) [Z] (3, 4) :foo`: the adverb at `rest` behind the right operand,
/// which starts at `operand`, of an infix looser than an adverb. Such an adverb
/// is the operand's, which takes none. Nothing is said for a tighter infix.
// Cost: O(n), n = length of the operand and the adverb.
pub(super) fn reject_adverb_behind(
    operator: &str,
    operand: &str,
    rest: &str,
) -> Result<(), PError> {
    if !is_looser_than_adverbs(operator) {
        return Ok(());
    }
    refuse_adverb_of_term(before(operand, rest).trim_end(), rest)
}

/// Whether the infix is looser than item assignment, where an adverb binds.
// Cost: O(1), a fixed list.
fn is_looser_than_adverbs(operator: &str) -> bool {
    matches!(
        operator,
        "," | "Z" | "X" | "and" | "or" | "xor" | "andthen" | "orelse" | "notandthen"
    )
}

/// Whether the infix is compiled to something else than a call: the
/// short-circuiting and the chaining operators, and `xx`.
// Cost: O(1), a fixed list.
fn refuses_adverbs(operator: &str) -> bool {
    matches!(
        operator,
        "&&" | "||"
            | "//"
            | "^^"
            | "xx"
            | "~~"
            | "!~~"
            | "=="
            | "!="
            | "==="
            | "!==="
            | "=:="
            | "!=:="
            | "<"
            | "<="
            | ">"
            | ">="
            | "eq"
            | "ne"
            | "lt"
            | "le"
            | "gt"
            | "ge"
            | "eqv"
            | "before"
            | "after"
            | "(elem)"
            | "(cont)"
            | "(<=)"
            | "(>=)"
            | "(<)"
            | "(>)"
            | "(==)"
    )
}

/// The adverbs of the subscript that ends `expr`, behind at least one
/// operator tighter than item assignment.
// Cost: O(d), d = operators around the last term.
// ast-walkers: allow -- a spine: follows the last operand to the last term
fn trailing_adverbs(expr: &mut Expr) -> Option<&mut Expr> {
    let operand = match expr {
        Expr::Binary { right, .. } | Expr::MetaOp { right, .. } => right.as_mut(),
        Expr::Unary {
            expr, word: false, ..
        } => expr.as_mut(),
        Expr::InfixFunc { right, .. } => right.last_mut()?,
        Expr::ChainedCompare { operands, .. } => operands.last_mut()?,
        Expr::WhateverCurry(body, ..) => return trailing_adverbs(body),
        Expr::Spelled(spelled) => return trailing_adverbs(&mut spelled.expr),
        _ => return None,
    };
    if is_adverbed(operand) {
        return Some(operand);
    }
    trailing_adverbs(operand)
}

// Cost: O(1).
fn is_adverbed(expr: &Expr) -> bool {
    matches!(expr, Expr::Ast(node) if matches!(**node, ParsedExpr::SubscriptAdverbs(_)))
}

/// Whether `expr` is a subscript with an `:exists` adverb.
// Cost: O(a), a = adverbs.
fn asks_exists(expr: &Expr) -> bool {
    matches!(expr, Expr::Ast(node)
        if matches!(node.as_ref(), ParsedExpr::SubscriptAdverbs(s) if s.has_exists()))
}

/// Takes the adverbs off the subscript that is, or ends, `expr`.
// Cost: O(d), d = operators around the last term.
fn take_adverbs(expr: &mut Expr) -> Vec<Expr> {
    let term = if is_adverbed(expr) {
        expr
    } else {
        match trailing_adverbs(expr) {
            Some(term) => term,
            None => return Vec::new(),
        }
    };
    match std::mem::replace(term, Expr::Literal(Literal::NIL)) {
        Expr::Ast(node) => match *node {
            ParsedExpr::SubscriptAdverbs(adverbed) => {
                *term = adverbed.subscript;
                adverbed.pairs
            }
            other => {
                *term = Expr::Ast(Box::new(other));
                Vec::new()
            }
        },
        other => {
            *term = other;
            Vec::new()
        }
    }
}

/// Whether `text` ends in a colonpair (`:exists`, `:!k`, `:$v`, `:delete(1)`)
/// rather than in the parenthesis around one.
// Cost: O(n), n = length of the colonpair.
fn ends_in_adverb(text: &str) -> bool {
    let mut text = text.trim_end();
    if let Some(close) = text.chars().next_back()
        && let Some(open) = matching_open(close)
    {
        let mut depth = 0usize;
        let mut start = None;
        for (at, c) in text.char_indices().rev() {
            if c == close {
                depth += 1;
            } else if c == open {
                depth -= 1;
                if depth == 0 {
                    start = Some(at);
                    break;
                }
            }
        }
        let Some(start) = start else {
            return false;
        };
        text = &text[..start];
    }
    let before =
        text.trim_end_matches(|c: char| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''));
    before.len() < text.len()
        && before
            .strip_suffix(['!', '$', '@', '%', '&'])
            .unwrap_or(before)
            .ends_with(':')
}

// Cost: O(1).
fn matching_open(close: char) -> Option<char> {
    Some(match close {
        ')' => '(',
        ']' => '[',
        '>' => '<',
        '}' => '{',
        _ => return None,
    })
}

/// The refusal of an adverb in the last part of a conditional (`$c ?? 1 !!
/// %h<a>:exists`): it would be the conditional's. `then` is the source of the
/// middle part; the last one was read from `input` up to `rest`.
// Cost: O(n), n = length of `then` and of the adverb.
pub(super) fn reject_in_else(
    then: &str,
    input: &str,
    rest: &str,
    expr: &Expr,
) -> Result<(), PError> {
    // An operator of the last part may have taken it already.
    let taken = matches!(expr, Expr::InfixFunc { right, .. }
        if right.last().is_some_and(|last| pair_key(last).is_some()));
    if !(taken || is_adverbed(expr)) || !ends_in_adverb(before(input, rest)) {
        return Ok(());
    }
    let mut error = adverb_not_allowed_error(&format!("?? {} !!", then.trim()));
    error.remaining_len = Some(rest.len());
    Err(error)
}

/// The refusal of an adverb in the middle part of a conditional (`$c ??
/// %h<a>:exists !! 1`), which it is too loose for.
// Cost: O(n), n = length of the adverb.
pub(super) fn reject_in_then(input: &str, rest: &str, expr: &Expr) -> Result<(), PError> {
    let Expr::Ast(node) = expr else {
        return Ok(());
    };
    let ParsedExpr::SubscriptAdverbs(adverbed) = node.as_ref() else {
        return Ok(());
    };
    if !ends_in_adverb(before(input, rest)) {
        return Ok(());
    }
    let name = adverbed.pairs.last().and_then(pair_key).unwrap_or_default();
    Err(super::conditional_precedence_too_loose_error(&format!(
        ":{name}"
    )))
}
