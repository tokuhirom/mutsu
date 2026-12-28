use super::super::expr::{
    QuotedMethodName, expression, expression_no_sequence, expression_no_word_logical,
    item_assignment_value, parse_called_quoted_method_name,
};
use super::super::helpers::ws;
use super::super::parse_result::{
    PError, PResult, merge_expected_messages, parse_char, take_while1,
};
use super::super::primary::parse_call_arg_list;

use crate::ast::{AssignOp, Expr, Stmt};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

use super::{ident, parse_statement_modifier};

/// Strip a leading atomic compound-assignment operator, returning the rest of
/// the input and whether the delta must be negated.
///
/// `⚛+=` and `⚛-=` are the same read-modify-write on the same target; only the
/// sign of the delta differs, so the compiler lowers both onto
/// `__mutsu_atomic_add_var` and negates the right-hand side of the subtract
/// form. Doing it there rather than with a second builtin keeps the atomicity
/// identical — the negation is applied to the delta expression, before the
/// atomic update ever runs.
///
/// rakudo declares the minus form under two spellings (see
/// `core_infix_names`): ASCII HYPHEN-MINUS and U+2212 MINUS SIGN.
/// Both were already listed there as operators mutsu claims to know, while the
/// parser only ever recognised `⚛+=` — so `$i ⚛-= 2` (Async::Workers,
/// FFmpegProgressBar, Russian) failed to parse at all.
pub fn strip_atomic_compound_assign(rest: &str) -> Option<(&str, bool)> {
    // `$x [⚛+=] 3`
    if rest.starts_with('[') {
        return crate::parser::expr::operators::bracketed_op(rest, |inner| {
            strip_atomic_compound_assign(inner)
                .map(|(after, negate)| (negate, inner.len() - after.len()))
        })
        .map(|(negate, len)| (&rest[len..], negate));
    }
    if let Some(stripped) = rest.strip_prefix("⚛+=") {
        return Some((stripped, false));
    }
    for minus in ["⚛-=", "⚛\u{2212}="] {
        if let Some(stripped) = rest.strip_prefix(minus) {
            return Some((stripped, true));
        }
    }
    None
}

/// The atomic store `@a[0] ⚛= rhs` / `%h<k> ⚛= rhs` is: the call
/// `atomic-assign(@a[0], rhs)`, which the compiler lowers onto the element's own
/// atomic cell (the one `cas(@a[0], ...)` swaps), so a refused element --
/// one of a narrow native-int array (#12008) -- is refused like any other
/// atomic. `None` for a target that is not an `@`/`%` element.
pub fn atomic_elem_store_call(target: &Expr, rhs: Expr) -> Option<Expr> {
    crate::parser::expr::is_atomic_elem_target(target).then(|| Expr::Call {
        name: Symbol::intern("atomic-assign"),
        args: vec![target.clone(), rhs],
        listop: false,
    })
}

/// Strip a leading atomic STORE operator, returning the rest of the input.
///
/// Both spellings rakudo accepts are consumed: `⚛=` itself, and `⚛==`, which is
/// `infix:<⚛=>` under the assignment metaoperator (`&infix:«⚛==».name` answers
/// `infix:<⚛=> + {assigning}`). The metaoperator form assigns the base
/// operator's result back to the target, and `⚛=`'s result *is* the value it
/// just stored, so the two spellings are the same store and lower to the same
/// `__mutsu_atomic_store_var` call.
///
/// Selkie writes the metaoperator form (`$!mouse-capture-stale ⚛== 1`), which
/// no site recognised at all.
pub fn strip_atomic_store_assign(rest: &str) -> Option<&str> {
    // `$x [⚛=] 3`
    if rest.starts_with('[') {
        return crate::parser::expr::operators::bracketed_op(rest, |inner| {
            strip_atomic_store_assign(inner).map(|after| ((), inner.len() - after.len()))
        })
        .map(|(_, len)| &rest[len..]);
    }
    let after = rest.strip_prefix("⚛=")?;
    // The metaoperator's own `=`. `⚛=>` is not one of ours, and a `⚛=` followed
    // by a further `=` after that (`⚛===`) is the error rakudo reports too.
    Some(after.strip_prefix('=').unwrap_or(after))
}

/// The `⚛+=` / `⚛-=` update of `target` (a variable, or an array / hash element)
/// by `rhs`: a call of Rakudo's own `infix:<⚛+=>` / `infix:<⚛-=>`, so a refused
/// target is reported under the operator the program wrote and the AST
/// round-trips through RakuAST (#11834). The compiler lowers both onto the one
/// atomic add; the subtract form negates its operand there.
pub fn atomic_compound_call(target: Expr, rhs: Expr, negate: bool) -> Expr {
    let operator = if negate {
        "infix:<⚛-=>"
    } else {
        "infix:<⚛+=>"
    };
    Expr::Call {
        name: Symbol::intern(operator),
        args: vec![target, rhs],
        listop: false,
    }
}

pub use crate::rakuast::compound::op::CompoundAssignOp;

mod assign_stmt;

/// Colonpair adverbs written after a `.=` method call (`$s .= subst('a',
/// 'b'):g:x(1)`) are named arguments of that call, as after `$s.subst(...)`.
/// The `.=` shortcut takes only the call itself (its further postfixes apply
/// to the assignment's result), so it absorbs the adverbs first.
// Cost: O(n), n = length of the adverb run.
pub(super) fn absorb_dotty_call_adverbs(input: &str, mut call: Expr) -> PResult<'_, Expr> {
    use crate::parser::primary::container::looks_like_colonpair_start;
    let mut r = input;
    loop {
        let (r_ws, _) = ws(r)?;
        if r_ws.starts_with("::") || !looks_like_colonpair_start(r_ws) {
            break;
        }
        let Ok((r_next, pair)) = crate::parser::primary::misc::colonpair_expr(r_ws) else {
            break;
        };
        match &mut call {
            Expr::MethodCall { args, .. } | Expr::DynamicMethodCall { args, .. } => args.push(pair),
            _ => break,
        }
        r = r_next;
    }
    Ok((r, call))
}

/// `TARGET = SOURCE` in expression position: kept in its RakuAST shape
/// for the conversion (ADR-10723 Stage 2, #14948).
// Cost: O(n), n = size of the target and source (lowering only).
pub fn written_assignment(target: Expr, source: Expr) -> Expr {
    let node = crate::ast::parsed::Assign::written(target, source);
    Expr::Ast(Box::new(crate::ast::parsed::ParsedExpr::Assign(node)))
}

/// `TARGET = SOURCE;` written as a statement, the same way.
// Cost: O(n), n = size of the target and source (lowering only).
pub fn written_assignment_stmt(target: Expr, source: Expr) -> Stmt {
    let node = crate::ast::parsed::Assign::written(target, source);
    Stmt::Expr(Expr::Ast(Box::new(crate::ast::parsed::ParsedExpr::Assign(
        node,
    ))))
}
mod bracket;
mod comma;
mod op;
mod paren;
mod reversed_meta;
mod set_compound;
mod sink;
mod try_assign;

// ---- Re-exports preserving each public function's original visibility ----
pub use crate::rakuast::compound::lower::{
    lower_compound_expression, written_bracketed_meta_assignment, written_compound_assignment,
    written_compound_assignment_stmt, written_dotty_assignment, written_meta_assignment,
    written_meta_assignment_stmt, written_reverse_assignment, written_routine_compound_assignment,
    written_set_assignment, written_topic_dotty_assignment,
};
pub(in crate::parser) use assign_stmt::{
    SourceOf, assign_stmt, comma_items_expr, item_initializer, try_wrap_list_infix_left_operand,
    wrap_list_infix_left_operand,
};
pub use comma::normalize_comma_list_items;
pub(in crate::parser) use comma::parse_feed_operand;
pub(in crate::parser) use comma::{
    comma_list_ends_here, comma_list_of, parse_comma_or_expr,
    parse_comma_or_expr_item_no_word_logical, parse_comma_or_expr_no_word_logical,
};
pub(in crate::parser) use try_assign::{
    assign_expr_before_word_logical, paren_assign_rhs_is_complete, try_parse_assign_expr,
};

pub use crate::rakuast::compound::expansion::{DOTTY_ASSIGN_OP, is_dotty_assign};
pub use crate::rakuast::compound::op::{
    compound_assign_op_from_name, compound_assigned_value_expr, short_circuit_compound_assign_expr,
};
pub use crate::rakuast::compound::set::set_op_from_spelling;
pub use crate::rakuast::{callable_lvalue_assign_expr, subscript_adverb_lvalue_assign_expr};
pub use bracket::parse_bracket_meta_assign_op;
pub use op::{
    parse_compound_assign_op, parse_custom_compound_assign_op, parse_meta_compound_assign_op,
};
pub use paren::{looks_like_parenthesized_assignment, parenthesized_assign_expr};
pub use reversed_meta::{
    after_item_assign, assign_sign_len, is_reversed_list_assign, parse_reversed_assign_meta,
    plain_assign_at, reversed_plain_list_assign,
};
pub use set_compound::parse_set_compound_assign_op;
pub(in crate::parser::stmt) use sink::with_block_argument;
use sink::with_comma_list;
pub(in crate::parser) use sink::{
    list_assign_source, with_assigned_list, with_assigned_sequence, with_subscript_list,
};
pub use sink::{parse_assign_expr_or_comma, parse_assign_expr_or_comma_no_word_logical};
pub use try_assign::{parse_colon_args, parse_colon_args_with};
