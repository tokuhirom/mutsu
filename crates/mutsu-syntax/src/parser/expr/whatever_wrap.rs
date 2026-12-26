//! WhateverCode-adjacent AST shaping that stays parser-side (ADR-0033):
//! composing `o`/`\u{2218}` operands, and threading a curried `CallOn` target
//! through a trailing method-call chain. These decide *shape*, not closure
//! construction — the un-curried operands are wrapped in `Expr::WhateverCurry`
//! markers; `crate::whatever_curry::build_closure` expands those at compile
//! time.

use super::*;
use crate::whatever_curry::make_wc_param;

/// [`wrap_composition_operands`] for an expression the parser just read from
/// `input`, refusing an infix chain too long for the passes that recurse over
/// the tree after it (`native_stack::room_for_tree_levels`, #22627).
// Cost: O(n), n = size of `expr`.
pub(super) fn wrap_composition_checked(
    input: &str,
    expr: Expr,
) -> Result<Expr, crate::parser::parse_result::PError> {
    let mut levels = 0usize;
    let mut spine = &expr;
    while let Expr::Binary { left, .. } = spine {
        levels += 1;
        spine = left;
    }
    if levels > 0
        && crate::native_stack::room_for_tree_levels(levels, crate::native_stack::TreePasses::Parse)
            == Some(false)
    {
        // Dropped the ordinary way, the refused chain would recurse once per
        // level too.
        let mut rest = expr;
        while let Expr::Binary { left, .. } = rest {
            rest = *left;
        }
        return Err(crate::parser::parse_result::PError::raw(
            format!(
                "FATAL:X::AdHoc: {}",
                crate::native_stack::DEEP_RECURSION_MESSAGE
            ),
            Some(input.len()),
        ));
    }
    if !holds_composition(&expr) {
        return Ok(expr);
    }
    Ok(wrap_composition_operands(expr))
}

/// Whether [`wrap_composition_operands`] reaches an `o` in `expr`. Without
/// one it would only rebuild the tree as it stands.
// Cost: O(n), n = size of `expr`; the left spine of an infix chain is a loop.
// ast-walkers: allow -- the nodes `wrap_composition_operands` descends into
fn holds_composition(expr: &Expr) -> bool {
    let mut expr = expr;
    loop {
        expr = match expr {
            Expr::Binary {
                left, op, right, ..
            } => {
                if matches!(op, TokenKind::Ident(name) if name == "o") || holds_composition(right) {
                    return true;
                }
                left
            }
            Expr::Unary { expr, .. } => expr,
            Expr::MethodCall { target, args, .. } | Expr::CallOn { target, args } => {
                if args.iter().any(holds_composition) {
                    return true;
                }
                target
            }
            Expr::Index { target, index, .. } => {
                if holds_composition(index) {
                    return true;
                }
                target
            }
            _ => return false,
        };
    }
}

// ast-walkers: allow -- a rewrite of the operands of an `o` chain
pub fn wrap_composition_operands(expr: Expr) -> Expr {
    match expr {
        // A long infix chain (`$a + $a + ...`) nests to the left as deep as
        // it is long: take its left spine apart in a loop rather than one
        // native frame per operator (#22627). Each level is wrapped as the
        // recursion did, inner levels first.
        Expr::Binary { .. } => {
            let mut spine = Vec::new();
            let mut base = expr;
            while let Expr::Binary {
                left,
                op,
                right,
                form,
            } = base
            {
                spine.push((op, right, form));
                base = *left;
            }
            let mut wrapped = wrap_composition_operands(base);
            for (op, right, form) in spine.into_iter().rev() {
                wrapped = wrap_binary(wrapped, op, wrap_composition_operands(*right), form);
            }
            wrapped
        }
        Expr::Unary { op, expr, word } => Expr::Unary {
            op,
            expr: Box::new(wrap_composition_operands(*expr)),
            word,
        },
        Expr::MethodCall {
            target,
            name,
            args,
            modifier,
            quoted,
            sugar,
        } => Expr::MethodCall {
            target: Box::new(wrap_composition_operands(*target)),
            name,
            args: args.into_iter().map(wrap_composition_operands).collect(),
            modifier,
            quoted,
            sugar,
        },
        Expr::CallOn { target, args } => Expr::CallOn {
            target: Box::new(wrap_composition_operands(*target)),
            args: args.into_iter().map(wrap_composition_operands).collect(),
        },
        Expr::Index {
            target,
            index,
            is_positional,
            spelling,
        } => Expr::Index {
            target: Box::new(wrap_composition_operands(*target)),
            index: Box::new(wrap_composition_operands(*index)),
            is_positional,
            spelling,
        },
        other => other,
    }
}

/// One level of [`wrap_composition_operands`] over a binary whose operands are
/// wrapped already.
fn wrap_binary(left: Expr, op: TokenKind, right: Expr, form: crate::ast::BinaryForm) -> Expr {
    if matches!(&op, TokenKind::Ident(name) if name == "o") {
        let mut bare_count = 0usize;
        if is_whatever(&left) {
            bare_count += 1;
        }
        if is_whatever(&right) {
            bare_count += 1;
        }
        if bare_count > 0 {
            let source = Expr::Binary {
                left: Box::new(left.clone()),
                op: op.clone(),
                right: Box::new(right.clone()),
                form,
            };
            let mut params = Vec::new();
            let mut param_defs = Vec::new();
            let left_expr = if is_whatever(&left) {
                let name = format!("__wc_{}", params.len());
                params.push(name.clone());
                param_defs.push(make_wc_param(name.clone()));
                Expr::Var(name)
            } else if should_wrap_whatevercode(&left) {
                Expr::curry(left)
            } else {
                left
            };
            let right_expr = if is_whatever(&right) {
                let name = format!("__wc_{}", params.len());
                params.push(name.clone());
                param_defs.push(make_wc_param(name.clone()));
                Expr::Var(name)
            } else if should_wrap_whatevercode(&right) {
                Expr::curry(right)
            } else {
                right
            };
            let body_expr = Expr::Binary {
                left: Box::new(left_expr),
                op,
                right: Box::new(right_expr),
                form: Default::default(),
            };
            if params.len() == 1 {
                return Expr::spelled(
                    Expr::Lambda {
                        param: params[0].clone(),
                        body: vec![Stmt::Expr(body_expr)],
                        is_whatever_code: false,
                        param_sigilless: false,
                    },
                    || crate::ast::spelled::Spelling::CompositionWhatever(Box::new(source)),
                );
            }
            return Expr::spelled(
                Expr::AnonSubParams {
                    params,
                    param_defs,
                    return_type: None,
                    body: vec![Stmt::Expr(body_expr)],
                    is_rw: false,
                    is_raw: false,
                    custom_traits: Default::default(),
                    is_whatever_code: false,
                    declarator: crate::ast::RoutineDeclarator::Block,
                },
                || crate::ast::spelled::Spelling::CompositionWhatever(Box::new(source)),
            );
        }
        let left_wrapped = if should_wrap_whatevercode(&left) {
            Expr::curry(left)
        } else {
            left
        };
        let right_wrapped = if should_wrap_whatevercode(&right) {
            Expr::curry(right)
        } else {
            right
        };
        Expr::Binary {
            left: Box::new(left_wrapped),
            op,
            right: Box::new(right_wrapped),
            form,
        }
    } else {
        Expr::Binary {
            left: Box::new(left),
            op,
            right: Box::new(right),
            form,
        }
    }
}

/// Try to detect and fix a chain of MethodCalls leading to a CallOn whose target
/// contains Whatever. If found, wrap only the CallOn target as a WhateverCurry
/// marker, leaving the outer method calls outside the curried scope.
///
/// Handles patterns like: *.foo().(args).bar().baz()
/// where only *.foo() should be wrapped as WhateverCode.
// ast-walkers: allow -- a rewrite along a method-call chain
pub fn try_wrap_whatevercode_call_chain(expr: &Expr) -> Option<Expr> {
    // Check if this is a MethodCall chain ending at a CallOn with Whatever target
    match expr {
        Expr::MethodCall {
            target,
            name,
            args,
            modifier,
            quoted,
            ..
        } if !args.iter().any(contains_whatever) => {
            match target.as_ref() {
                // Direct: MethodCall -> CallOn -> Whatever-containing target
                Expr::CallOn {
                    target: inner_target,
                    args: call_args,
                } if should_wrap_whatevercode(inner_target)
                    && !call_args.iter().any(contains_whatever) =>
                {
                    Some(Expr::MethodCall {
                        target: Box::new(Expr::CallOn {
                            target: Box::new(Expr::curry((**inner_target).clone())),
                            args: call_args.clone(),
                        }),
                        name: *name,
                        args: args.clone(),
                        modifier: *modifier,
                        quoted: *quoted,
                        sugar: false,
                    })
                }
                // Recursive: MethodCall -> MethodCall -> ... -> CallOn
                inner @ Expr::MethodCall { .. } => {
                    let wrapped_inner = try_wrap_whatevercode_call_chain(inner)?;
                    Some(Expr::MethodCall {
                        target: Box::new(wrapped_inner),
                        name: *name,
                        args: args.clone(),
                        modifier: *modifier,
                        quoted: *quoted,
                        sugar: false,
                    })
                }
                _ => None,
            }
        }
        _ => None,
    }
}
