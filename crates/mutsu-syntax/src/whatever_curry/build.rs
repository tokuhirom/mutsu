//! WhateverCode closure construction: expanding an `Expr::WhateverCurry`
//! marker's un-curried body into the `Lambda` / `AnonSubParams` closure the
//! parser used to build eagerly (`wrap_whatevercode`, pre-ADR-0033).

use super::replace::{replace_whatever_numbered, replace_whatever_single};
use crate::ast::scope_scan::is_code_object;
use crate::ast::{BinaryForm, Expr, ParamDef, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt};
use crate::parser::{contains_whatever, is_whatever, should_wrap_whatevercode};
use crate::rakuast::compound::expansion::reversed_assign_base;
use crate::regex_tree::RegexNode;
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

pub fn make_wc_param(name: String) -> ParamDef {
    ParamDef {
        implicit_invocant: Default::default(),
        does_target: Default::default(),
        elems_exposed: Default::default(),
        elems_slipped: Default::default(),
        target: Default::default(),
        spans: Default::default(),
        trait_host: Default::default(),
        type_capture: None,
        type_capture_smiley: None,
        name,
        default: None,
        multi_invocant: true,
        required: false,
        named: false,
        named_alias: false,
        slurpy: false,
        double_slurpy: false,
        onearg: false,
        sigilless: false,
        type_constraint: None,
        literal_value: None,
        sub_signature: None,
        where_constraint: None,
        traits: Vec::new(),
        optional_marker: false,
        outer_sub_signature: None,
        code_signature: None,
        is_invocant: false,
        shape_constraints: None,
        block_param: false,
        code: Default::default(),
        trait_args: Vec::new(),
    }
}

/// A WhateverCode parameter (`__wc_N`) is `is raw` when `body` mutates it, so
/// `*++`, `*.=foo` and `* =:= $x` write back to the caller's container. A
/// read-only placeholder binds by value, like the single-`*` `_` parameter
/// (`compile_expr_lambda`), which keeps `* + *` on the light closure call.
fn make_wc_param_for(name: String, body: &[Stmt]) -> ParamDef {
    let traits = if super::body_mutates_placeholder(body, &name)
        || super::body_zips_placeholder(body, &name)
    {
        vec!["raw".to_string()]
    } else {
        Vec::new()
    };
    ParamDef {
        traits,
        ..make_wc_param(name)
    }
}

/// Build a WhateverCode lambda from an expression containing Whatever
/// placeholders. This is the closure-construction step ADR-0033 defers out of
/// the parser: the parser now wraps the un-curried body in
/// `Expr::WhateverCurry`, and the compiler calls this from its
/// `Expr::WhateverCurry` arm at compile time. The result is exactly what the
/// parser used to build on the spot, so emitted bytecode is unchanged.
// ast-walkers: allow -- a lowering: builds the closure of a curried expression
pub fn build_closure(expr: &Expr) -> Expr {
    if let Expr::CallOn { target, args } = expr
        && should_wrap_whatevercode(target)
        && !args.iter().any(contains_whatever)
    {
        return Expr::CallOn {
            target: Box::new(build_closure(target)),
            args: args.clone(),
        };
    }

    let wc_count = count_whatever(expr);

    // A HyperWhatever primes the expression with a slurpy positional parameter
    // and maps the primed body over every supplied argument. Reuse the ordinary
    // single-Whatever substitution for the per-item callback so all operators
    // and postfix chains retain their normal compiler path.
    if wc_count == 0 && contains_hyperwhatever(expr) {
        let item_body = replace_whatever_single(expr);
        let mapper = Expr::Lambda {
            param: "_".to_string(),
            body: vec![Stmt::Expr(item_body)],
            is_whatever_code: true,
            param_sigilless: false,
        };
        let args_name = "@__hw_args".to_string();
        let mut args_def = make_wc_param(args_name.clone());
        args_def.slurpy = true;
        return Expr::AnonSubParams {
            params: vec![args_name],
            param_defs: vec![args_def],
            return_type: None,
            body: vec![Stmt::Expr(Expr::MethodCall {
                target: Box::new(Expr::ArrayVar("__hw_args".to_string())),
                name: Symbol::intern("map"),
                args: vec![mapper],
                modifier: None,
                quoted: false,
                sugar: false,
            })],
            is_rw: false,
            is_raw: false,
            custom_traits: Default::default(),
            is_whatever_code: true,
            declarator: crate::ast::RoutineDeclarator::Block,
        };
    }

    if wc_count <= 1 && !expr_contains_topic(expr) {
        // Single-arg: use Lambda with param "_" for backward compat (this keeps the
        // `deepmap`/hyper container-passing path working, which binds each leaf to
        // the topic `_`). `compile_expr_lambda` marks `_` `is raw` when the body
        // mutates the placeholder (`*++`, `* =:= $x`), so mutation/identity work.
        let body_expr = replace_whatever_single(expr);
        Expr::Lambda {
            param: "_".to_string(),
            body: vec![Stmt::Expr(body_expr)],
            is_whatever_code: true,
            param_sigilless: false,
        }
    } else if wc_count <= 1 {
        // Single-arg, but expression already contains $_ — use a numbered param
        // to avoid shadowing the outer $_.
        let mut counter = 0;
        let body_expr = replace_whatever_numbered(expr, &mut counter);
        let param_name = "__wc_0".to_string();
        let body = vec![Stmt::Expr(body_expr)];
        Expr::AnonSubParams {
            params: vec![param_name.clone()],
            param_defs: vec![make_wc_param_for(param_name, &body)],
            return_type: None,
            body,
            is_rw: false,
            is_raw: false,
            custom_traits: Default::default(),
            is_whatever_code: true,
            declarator: crate::ast::RoutineDeclarator::Block,
        }
    } else {
        // Multi-arg: use AnonSubParams with numbered params
        let mut counter = 0;
        let body_expr = replace_whatever_numbered(expr, &mut counter);
        let params: Vec<String> = (0..counter).map(|i| format!("__wc_{i}")).collect();
        let body = vec![Stmt::Expr(body_expr)];
        Expr::AnonSubParams {
            params: params.clone(),
            param_defs: params
                .iter()
                .map(|p| make_wc_param_for(p.clone(), &body))
                .collect(),
            return_type: None,
            body,
            is_rw: false,
            is_raw: false,
            custom_traits: Default::default(),
            is_whatever_code: true,
            declarator: crate::ast::RoutineDeclarator::Block,
        }
    }
}

/// Whether this priming scope contains a HyperWhatever placeholder.
///
/// `contains_whatever` also reports composed, already-planted ordinary
/// `WhateverCurry` operands.  Those can have a zero visible placeholder count
/// at an enclosing scope, so using that broader predicate here would mistake
/// ordinary compositions such as `(^*).roll` for HyperWhatever and give them
/// slurpy/map semantics.
// ast-walkers: allow -- visits only the operands that curry; that list is the semantics
fn contains_hyperwhatever(expr: &Expr) -> bool {
    match expr {
        // `((**))` is a frozen value, not a placeholder; plain parentheses are
        // transparent.
        e if crate::parser::is_frozen_whatever(e) => false,
        Expr::Grouped(inner) => contains_hyperwhatever(inner),
        Expr::AssignExpr { expr, .. } => contains_hyperwhatever(expr),
        Expr::CompoundAssign {
            target, op, rhs, ..
        } if reversed_assign_base(op).is_some() => {
            contains_hyperwhatever(target) || contains_hyperwhatever(rhs)
        }
        Expr::CompoundAssign { op, rhs, .. } => {
            crate::parser::compound_source_primes(op, rhs) && contains_hyperwhatever(rhs)
        }
        Expr::HyperWhatever => true,
        Expr::WhateverCurry(inner, ..) => contains_hyperwhatever(inner),
        e if super::plant::is_thunk_barrier(e) => false,
        Expr::ChainedCompare { operands, .. } => operands.iter().any(contains_hyperwhatever),
        Expr::Binary { left, right, .. }
        | Expr::HyperOp { left, right, .. }
        | Expr::HyperFuncOp { left, right, .. } => {
            contains_hyperwhatever(left) || contains_hyperwhatever(right)
        }
        Expr::Unary { expr, .. } | Expr::PostfixOp { expr, .. } => contains_hyperwhatever(expr),
        Expr::MethodCall { target, .. }
        | Expr::DynamicMethodCall { target, .. }
        | Expr::HyperMethodCall { target, .. }
        | Expr::HyperMethodCallDynamic { target, .. }
        | Expr::CallOn { target, .. }
        | Expr::Exists { target, .. }
        | Expr::Index { target, .. } => contains_hyperwhatever(target),
        Expr::Call { name, args, .. } if is_subscript_adverb_call(*name) && !args.is_empty() => {
            contains_hyperwhatever(&args[0])
        }
        Expr::InfixFunc { left, right, .. } => {
            contains_hyperwhatever(left) || right.iter().any(contains_hyperwhatever)
        }
        Expr::MetaOp { left, right, .. } => {
            contains_hyperwhatever(left) || contains_hyperwhatever(right)
        }
        _ => false,
    }
}

/// Count the number of distinct Whatever (`*`) placeholders in an expression.
// ast-walkers: allow -- visits only the operands that curry; that list is the semantics
pub fn count_whatever(expr: &Expr) -> usize {
    match expr {
        // `((*))` is a frozen `Whatever` value and primes nothing; a single
        // layer of parentheses is transparent and `is_whatever` already looks
        // through it.
        e if crate::parser::is_frozen_whatever(e) => 0,
        e if is_whatever(e) => 1,
        Expr::Grouped(inner) => count_whatever(inner),
        // The non-bareword `=>` spelling lowers through PositionalPair. A
        // parenthesized bareword pair has an inner Grouped marker instead and
        // keeps its Whatever value (`(a => *)`).
        Expr::PositionalPair(inner) => {
            if matches!(inner.as_ref(), Expr::Grouped(_)) {
                0
            } else {
                count_whatever(inner)
            }
        }
        // The execution half of a compound assignment is an AssignExpr. A
        // `WhateverCurry` wrapped around it must see the RHS placeholder so
        // `$out ~= *` becomes `{ $out ~= $_ }`.
        Expr::AssignExpr { expr, .. } => count_whatever(expr),
        // A bare `*` target joins the RHS's priming scope only when the RHS
        // primes too: `* += *` is arity 2. `* += 1` alone keeps its own
        // one-parameter expansion (`build_compound_assign_expr`).
        Expr::CompoundAssign {
            target, op, rhs, ..
        } if reversed_assign_base(op).is_some() => count_whatever(target) + count_whatever(rhs),
        Expr::CompoundAssign {
            target, op, rhs, ..
        } => {
            let n = if crate::parser::compound_source_primes(op, rhs) {
                count_whatever(rhs)
            } else {
                0
            };
            if is_whatever(target) {
                n + usize::from(n > 0)
            } else {
                n + count_whatever(target)
            }
        }
        // A nested, already-planted WhateverCurry operand (e.g. `(* - 1)`
        // inside `(* - 1) - 1`) contributes its own un-curried placeholder
        // count. `count_whatever` already handles the chained-comparison
        // dedup below, so recursing here yields exactly the arity
        // `build_closure` would give it if built standalone.
        Expr::WhateverCurry(inner, ..) => count_whatever(inner),
        // A thunk barrier is opaque to the enclosing priming scope: its operands
        // are scopes of their own (already materialised as `WhateverCurry`
        // markers by `super::plant`), so they contribute no placeholder to the
        // arity of whatever encloses them. ADR-0033 Phase 4.
        e if super::plant::is_thunk_barrier(e) => 0,
        // `todo/tickets/chained-compare-ast-node.md`: unlike the retired
        // `TokenKind::ChainAnd` expansion, `operands` is never duplicated —
        // each distinct operand appears exactly once — so the arity is simply
        // the sum of each operand's own count, EXCEPT the final operand when
        // the chain's last link is a SmartMatch/BangTilde (mirrors the
        // SmartMatch/BangTilde arm below: only a bare `*` RHS counts, a
        // compound one autoprimes independently). See the matching
        // `contains_whatever` arm for why only the *last* operand can ever
        // be in that RHS role.
        Expr::ChainedCompare { operands, ops } => {
            let last_is_smartmatch_rhs = ops
                .last()
                .is_some_and(|(op, _)| matches!(op, TokenKind::SmartMatch | TokenKind::BangTilde));
            let (init, last) = operands.split_at(operands.len() - 1);
            let init_sum: usize = init.iter().map(count_whatever).sum();
            let last_contrib = if last_is_smartmatch_rhs {
                usize::from(is_whatever(&last[0]))
            } else {
                count_whatever(&last[0])
            };
            init_sum + last_contrib
        }
        // A bare `*` endpoint of a range is its open end; any other endpoint
        // primes as an operand does (`*-3 .. *-1` is arity 2), and so do the
        // operands of the prefix `^*` and of the metaoperator `S..`.
        Expr::Binary {
            op:
                TokenKind::DotDot
                | TokenKind::DotDotCaret
                | TokenKind::CaretDotDot
                | TokenKind::CaretDotDotCaret,
            left,
            right,
            form,
        } => {
            let placeholders = |endpoint: &Expr| {
                if is_whatever(endpoint) && *form == BinaryForm::Infix {
                    0
                } else {
                    count_whatever(endpoint)
                }
            };
            placeholders(left) + placeholders(right)
        }
        Expr::Binary {
            op: TokenKind::DotDotDot | TokenKind::DotDotDotCaret,
            ..
        } => 0,
        // SmartMatch/BangTilde: a *compound* Whatever on the RHS is left for
        // runtime autoprime (not curried), so only LHS counts in general. But
        // the RHS-autoprime forms `X ~~ *` / `X !~~ *` (ADR-0033 Phase 2 section
        // 2.5) plant a `WhateverCurry` directly over this Binary with a *bare*
        // placeholder on the right, and that placeholder must be counted too —
        // it is the only one when the LHS has none (`Int ~~ *`).
        Expr::Binary {
            op: TokenKind::SmartMatch | TokenKind::BangTilde,
            left,
            right,
            form: BinaryForm::Infix,
        } => count_whatever(left) + usize::from(is_whatever(right)),
        // Under `S` every operand of the infix primes: `1 Sxx *`.
        Expr::Binary {
            left,
            right,
            form: BinaryForm::Sequential,
            ..
        } => count_whatever(left) + count_whatever(right),
        Expr::Binary {
            left, op, right, ..
        } if is_repeated_value(op, left) => count_whatever(right),
        Expr::Binary {
            left, op, right, ..
        } if is_endless_repetition(op, right) => count_whatever(left),
        Expr::Binary { left, right, .. }
        | Expr::HyperOp { left, right, .. }
        | Expr::HyperFuncOp { left, right, .. } => count_whatever(left) + count_whatever(right),
        Expr::Unary { expr, .. } | Expr::PostfixOp { expr, .. } => count_whatever(expr),
        Expr::MethodCall { target, .. }
        | Expr::DynamicMethodCall { target, .. }
        | Expr::HyperMethodCall { target, .. }
        | Expr::HyperMethodCallDynamic { target, .. } => count_whatever(target),
        Expr::CallOn { target, .. } => {
            // Only the *target* of an invocation curries. A Whatever passed as a
            // call *argument* (`$sub(*)`, `&infix:<+>(*, 42)`) is a Whatever value
            // handed to the callee, NOT a placeholder of the enclosing
            // WhateverCode — so it must not add to the arity. This mirrors
            // `contains_whatever`, which already only inspects the target.
            count_whatever(target)
        }
        // Only check target, not index (subscript handles its own WhateverCode)
        Expr::Index { target, .. } | Expr::MultiDimIndex { target, .. } => count_whatever(target),
        // `*<a>:exists`: the adverb applies to the subscript, which primes.
        Expr::Exists { target, .. } => count_whatever(target),
        // `*<a>:k` and kin: the same, spelled as a builtin call whose first
        // argument is the subscripted target (#15446).
        Expr::Call { name, args, .. } if is_subscript_adverb_call(*name) && !args.is_empty() => {
            count_whatever(&args[0])
        }
        // A zen slice is the empty-subscript postcircumfix; like `Index`, only
        // its target can hold the `*` that decides the arity.
        Expr::ZenSlice(target) => count_whatever(target),
        // `(* > 1) [xx] *.succ` repeats as `xx` does.
        Expr::InfixFunc {
            name, left, right, ..
        } if name == "xx" && is_repeated_operand(left) => {
            right.iter().map(count_whatever).sum::<usize>()
        }
        // User-defined infix operators
        Expr::InfixFunc { left, right, .. } => {
            count_whatever(left) + right.iter().map(count_whatever).sum::<usize>()
        }
        // User-declared prefix/postfix operators: the operand primes like a
        // built-in unary's (see `operator_call_operands`).
        e if crate::parser::operator_call_operands(e).is_some() => {
            crate::parser::operator_call_operands(e)
                .into_iter()
                .flatten()
                .map(count_whatever)
                .sum()
        }
        // R/X/Z meta-operators. R always curries on a Whatever operand; X/Z
        // currying is decided at parse time in `container.rs` (a standalone `*`
        // operand curries, a trailing `*` in a comma-list operand extends), but
        // once the decision to wrap is made we must count placeholders here so
        // the WhateverCode gets the right arity.
        Expr::MetaOp { left, right, .. } => count_whatever(left) + count_whatever(right),
        _ => 0,
    }
}

/// Whether `left` is what an `xx` with the operator `op` repeats as it is: a
/// bare `*` or a finished `(* > 1)`. In `(* > 1) xx * - 1` only the count
/// primes, so the whole is a WhateverCode of one parameter; `*.succ xx * - 1`
/// has two.
// Cost: O(d), d = the parenthesization depth of `left`.
pub(super) fn is_repeated_value(op: &TokenKind, left: &Expr) -> bool {
    matches!(op, TokenKind::Ident(name) if name == "xx") && is_repeated_operand(left)
}

/// The operand half of [`is_repeated_value`], for an operator known to be `xx`.
// Cost: O(d), d = the parenthesization depth of `left`.
pub(super) fn is_repeated_operand(left: &Expr) -> bool {
    match left {
        Expr::Whatever | Expr::WhateverArg => true,
        Expr::Grouped(inner) => matches!(
            inner.peel_parens(),
            Expr::Whatever | Expr::WhateverArg | Expr::WhateverCurry(..)
        ),
        _ => false,
    }
}

/// Whether an infix `op` with the right operand `right` is `xx *`, whose `*` is
/// no parameter: `* - 1 xx *` has one.
// Cost: O(d), d = the parenthesization depth of `right`.
pub(super) fn is_endless_repetition(op: &TokenKind, right: &Expr) -> bool {
    matches!(op, TokenKind::Ident(name) if name == "xx") && is_whatever(right)
}

/// Check if an expression contains a reference to `$_` (the topic variable).
/// Used to determine whether a WhateverCode lambda should avoid using `$_` as
/// its param: a `Lambda` with param `_` would shadow the outer topic the
/// expression means (`* + foo($_)`, `* ~ "$_"`).
// Cost: O(n), n = size of `expr`'s subtree outside nested code objects.
pub fn expr_contains_topic(expr: &Expr) -> bool {
    let mut v = MentionsTopic { found: false };
    v.visit_expr(expr);
    v.found
}

/// Whether `code` is a block with parameters none of which is `$_`: its `$_`
/// is the enclosing one.
// Cost: O(p), p = parameters.
fn reads_outer_topic(code: &Expr) -> bool {
    match code {
        Expr::Lambda { param, .. } => !matches!(param.as_str(), "_" | ""),
        Expr::AnonSubParams {
            params, declarator, ..
        } => {
            *declarator == crate::ast::RoutineDeclarator::Block
                && !params.is_empty()
                && !params
                    .iter()
                    .any(|name| name.trim_start_matches('$') == "_")
        }
        Expr::Block(body) => crate::ast::collect_unattached_placeholders(body)
            .iter()
            .any(|name| !matches!(name.as_str(), "@_" | "%_")),
        _ => false,
    }
}

struct MentionsTopic {
    found: bool,
}

impl<'ast> Visit<'ast> for MentionsTopic {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.found {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        // A code object (block, sub, an already-built WhateverCode) binds a
        // `$_` of its own; a pointy block or one with placeholders reads the
        // one around it.
        if !self.found && (!is_code_object(expr) || reads_outer_topic(expr)) {
            walk_expr(self, expr);
        }
    }

    // A regex binds its own topic.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if kind == NameKind::Var && name == "_" {
            self.found = true;
        }
    }
}

/// Whether `name` is the builtin a subscript adverb (`:k`, `:v`, `:p`, ...)
/// lowers to; its first argument is the subscripted target.
// Cost: O(1).
pub fn is_subscript_adverb_call(name: crate::symbol::Symbol) -> bool {
    name.with_str(|n| n == crate::ast::subscript_adverb::SUBSCRIPT_ADVERB_FN)
}
