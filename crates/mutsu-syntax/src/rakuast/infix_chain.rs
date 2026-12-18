//! Long infix chains in the RakuAST view (#22627).
//!
//! `$a + $a + ... + $a` is a left-nested tree as deep as the chain is long. A
//! generated chain can hold tens of thousands of terms, so `view::view_expr`
//! takes its left spine apart here and views the levels in a loop instead of
//! one native frame per operator. The tree it builds is still that deep, and
//! the passes after the view recurse over it, so a chain too long for this
//! thread's stack is refused with a diagnostic rather than aborting the
//! process in one of them.

use super::RakuAstNode;
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{BinaryForm, Expr};
use crate::scope::NameScope;
use crate::token_kind::TokenKind;

thread_local! {
    /// How many `view::view_expr` calls are open on this thread.
    static VIEW_DEPTH: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// The nesting allowed on a thread without an armed stack floor, as sink
/// propagation allows.
const UNGUARDED_LIMIT: usize = 1024;

/// One open `view::view_expr` call, counted in [`VIEW_DEPTH`].
pub(super) struct ViewDepth;

impl ViewDepth {
    /// Refuse a view nested past the stack this thread has left (or, on a
    /// thread without an armed floor, past a fixed count).
    // Cost: O(1).
    pub(super) fn enter() -> Result<Self, ParseFailure> {
        let depth = VIEW_DEPTH.with(|d| d.get());
        if super::nesting::exceeded(depth, UNGUARDED_LIMIT) {
            return Err(too_deep());
        }
        VIEW_DEPTH.with(|d| d.set(depth + 1));
        Ok(Self)
    }
}

impl Drop for ViewDepth {
    fn drop(&mut self) {
        VIEW_DEPTH.with(|d| d.set(d.get() - 1));
    }
}

// Cost: O(1).
fn too_deep() -> ParseFailure {
    ParseFailure::new(crate::native_stack::DEEP_RECURSION_MESSAGE)
}

/// `expr` viewed with `one` viewing each term that is no plain infix: the
/// levels of a chain in a loop, inner first, each exactly as the recursion
/// did (left operand, right operand, then the term's own origin).
// Cost: O(n), n = size of `expr`.
pub(super) fn view(
    names: &NameScope,
    expr: &Expr,
    one: fn(&NameScope, &Expr) -> Result<RakuAstNode, ParseFailure>,
) -> Result<RakuAstNode, ParseFailure> {
    let (spine, base) = left_spine(expr);
    check_fits(spine.len())?;
    let mut node = one(names, base)?;
    for level in spine.into_iter().rev() {
        node = super::mixin_value::apply_infix_to(names, node, level.op, level.right)?;
        super::expr_origins::place(names, level.expr, &mut node);
    }
    Ok(node)
}

/// One level of an infix chain: the binary itself, its operator and its
/// right operand.
struct Level<'a> {
    expr: &'a Expr,
    op: &'a TokenKind,
    right: &'a Expr,
}

/// The levels of the plain infix chain `expr` heads, outermost first, and the
/// term at its bottom; no levels when `expr` is no such infix.
///
/// A level is an infix `view_expr_at` renders through its generic
/// `ApplyInfix` arm with nothing earlier in `view_expr_one` claiming it: the
/// plain `Infix` form, not `=>` (pairs and colonpairs have arms of their own)
/// and not a list-associative operator (one flat `ApplyListInfix`).
// Cost: O(d), d = length of the chain.
fn left_spine(expr: &Expr) -> (Vec<Level<'_>>, &Expr) {
    let mut levels = Vec::new();
    let mut base = expr;
    while let Expr::Binary {
        left,
        op,
        right,
        form: BinaryForm::Infix,
    } = base
        && !matches!(op, TokenKind::FatArrow)
        && !super::view::is_list_infix(op)
    {
        levels.push(Level {
            expr: base,
            op,
            right,
        });
        base = left;
    }
    (levels, base)
}

/// Refuse a chain `levels` long whose tree the passes after the view could
/// not walk on this thread's stack.
// Cost: O(1).
fn check_fits(levels: usize) -> Result<(), ParseFailure> {
    let fits =
        crate::native_stack::room_for_tree_levels(levels, crate::native_stack::TreePasses::RakuAst)
            .unwrap_or_else(|| VIEW_DEPTH.with(|d| d.get()) + levels < UNGUARDED_LIMIT);
    if fits { Ok(()) } else { Err(too_deep()) }
}
