use super::*;

/// Whether `index` may be evaluated twice -- once for the read of the current
/// element, once for the store -- with no observable difference, so the
/// compound assignment needs no temporary to hold it: a literal, or a plain
/// scalar variable (`%h{$k} += 1`, `%h<k> += 1`). Both evaluations come before
/// the right-hand side runs (the store's index is pushed first, `index_first`),
/// so a right-hand side that rebinds the variable (`%h{$k} += ($k = 5)`) still
/// meets the subscript the statement started with. Anything else (a call, an
/// operator, `$k++`) is evaluated once into the temporary.
fn index_is_reevaluable(index: &Expr) -> bool {
    match index {
        Expr::Literal(_) => true,
        Expr::Var(name) => {
            !name.is_empty()
                && name
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-')
        }
        _ => false,
    }
}

fn compound_index_assign_expr<F>(
    mut target: Expr,
    index: Expr,
    is_positional: bool,
    build_assigned_value: F,
) -> Expr
where
    F: FnOnce(Expr) -> Expr,
{
    let mut body = hoist_inner_subscripts(&mut target, &index);
    if index_is_reevaluable(&index) {
        // No temporary and no isolating block: the read and the store each
        // evaluate the subscript themselves (see `index_is_reevaluable`).
        let lhs_expr = Expr::Index {
            target: Box::new(target.clone()),
            index: Box::new(index.clone()),
            is_positional,
            spelling: Default::default(),
        };
        let store = Expr::IndexAssign {
            target: Box::new(target),
            index: Box::new(index),
            value: Box::new(build_assigned_value(lhs_expr)),
            is_positional,
            spelling: Default::default(),
        };
        if body.is_empty() {
            return store;
        }
        body.push(Stmt::Expr(store));
        return Expr::desugar_block(body);
    }
    let tmp_idx = format!(
        "__mutsu_idx_{}",
        TMP_INDEX_COUNTER.fetch_add(1, Ordering::Relaxed)
    );
    let tmp_idx_expr = Expr::Var(tmp_idx.clone());
    let lhs_expr = Expr::Index {
        target: Box::new(target.clone()),
        index: Box::new(tmp_idx_expr.clone()),
        is_positional,
        spelling: Default::default(),
    };
    let index = settled_subscript(&target, index, is_positional);
    body.push(subscript_declaration(tmp_idx, index));
    // Preserve the subscript's positional/associative kind so an autovivified
    // intermediate is a Hash for `%h<a><b> += 1` (associative) and an Array for
    // `@a[0][1] += 1` (positional) — a hardcoded `true` here wrongly made
    // `%h<a><b> += 1` an Array.
    let store = move |value: Expr| Expr::IndexAssign {
        target: Box::new(target),
        index: Box::new(tmp_idx_expr),
        value: Box::new(value),
        is_positional,
        spelling: Default::default(),
    };
    body.push(Stmt::Expr(store(build_assigned_value(lhs_expr))));
    Expr::desugar_block(body)
}

/// Whether evaluating the subscript `index` runs no code that a second
/// evaluation could show: a value, a variable, or an operator over those.
// Cost: O(n), n = nodes of `index`.
pub fn subscript_runs_no_code(index: &Expr) -> bool {
    let mut pending = vec![index];
    while let Some(part) = pending.pop() {
        match part.peel_parens() {
            Expr::Literal(_) | Expr::Var(_) | Expr::Whatever => {}
            // A `*-1` is a closure; the subscript calls it with the length.
            Expr::WhateverCurry(..)
            | Expr::Lambda {
                is_whatever_code: true,
                ..
            } => {}
            Expr::ArrayLiteral(items) => pending.extend(items),
            Expr::Unary { op, expr, .. }
                if !matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus) =>
            {
                pending.push(expr);
            }
            Expr::Binary { left, right, .. } => pending.extend([&**left, &**right]),
            _ => return false,
        }
    }
    true
}

/// A new name for the temporary that holds a subscript.
// Cost: O(1).
pub fn subscript_temp_name() -> String {
    format!(
        "__mutsu_idx_{}",
        TMP_INDEX_COUNTER.fetch_add(1, Ordering::Relaxed)
    )
}

/// Whether `root` answers the container one of its operands or its last
/// statement names, and may do more than that.
// Cost: O(1).
fn is_chosen_root(root: &Expr) -> bool {
    match root {
        Expr::Ternary { .. } => true,
        Expr::Binary { op, .. } => matches!(
            op,
            TokenKind::OrOr | TokenKind::SlashSlash | TokenKind::AndAnd
        ),
        Expr::DoBlock { .. } | Expr::DoStmt(_) | Expr::Try { .. } => {
            crate::ast::call_result::is_container_call(root)
        }
        _ => false,
    }
}

/// Bind the subscripts of `target`, the element a compound assignment or a
/// step stores below, to temporaries, so that each is evaluated once, before
/// `index` and from left to right: `%h{$i++}{$i++} += 1` reads and writes one
/// element. So is what the subscripts are written on, when that is a block, a
/// statement or a conditional: `(do { f(); $r })<a> += 1` calls `f` once.
/// Answers the declarations; a subscript that is the same each time stays as
/// written.
// Cost: O(n), n = nodes of the subscripts.
pub fn hoist_inner_subscripts(target: &mut Expr, index: &Expr) -> Vec<Stmt> {
    let mut declarations = Vec::new();
    hoist_subscripts_below(target, subscript_runs_no_code(index), &mut declarations);
    declarations
}

/// [`hoist_inner_subscripts`] for the chain `level`. `settled` says that no
/// subscript written outside it runs code: a variable such a subscript may
/// write is read before it runs.
// Cost: O(n), n = nodes of the subscripts.
// ast-walkers: allow -- a rewrite along the subscript chain of one lvalue
fn hoist_subscripts_below(level: &mut Expr, settled: bool, declarations: &mut Vec<Stmt>) {
    let Expr::Index {
        target,
        index,
        is_positional,
        ..
    } = level
    else {
        if is_chosen_root(level.peel_parens()) {
            let root = std::mem::replace(level, Expr::Whatever);
            let (declaration, held) = crate::ast::call_result::bind_chosen_root(root);
            *level = held;
            declarations.push(declaration);
        }
        return;
    };
    let stays = subscript_runs_no_code(index);
    hoist_subscripts_below(target, settled && stays, declarations);
    // A subscript that is a temporary already stays one.
    let varies = matches!(index.peel_parens(), Expr::Var(name)
        if !name.starts_with("__mutsu_"));
    if !stays || (!settled && varies) {
        let name = subscript_temp_name();
        let subscript = std::mem::replace(&mut **index, Expr::Var(name.clone()));
        let subscript = settled_subscript(target, subscript, *is_positional);
        declarations.push(subscript_declaration(name, subscript));
    }
}

/// The subscript `index` of `target` for a store that also reads it: the `*` of
/// `%h{*} += 2` is the keys the hash has now, since `*` itself is no place to
/// assign to, and a block is the position it answers for the length of the
/// array, so that it runs once. Only a target that can be evaluated twice is
/// asked.
// Cost: O(n), n = nodes of `target` and `index`.
pub fn settled_subscript(target: &Expr, index: Expr, is_positional: bool) -> Expr {
    let asked = if is_positional {
        is_position_block(&index)
    } else {
        matches!(index.peel_parens(), Expr::Whatever)
    };
    if !asked {
        return index;
    }
    let mut level = target.peel_parens();
    while let Expr::Index {
        target, index: key, ..
    } = level
    {
        if !subscript_runs_no_code(key) {
            return index;
        }
        level = target.peel_parens();
    }
    match level {
        Expr::Var(_) | Expr::HashVar(_) => {}
        Expr::ArrayVar(_) if is_positional => {}
        _ => return index,
    }
    if is_positional {
        return block_position(target, &index);
    }
    ask(ask(target.clone(), "keys"), "List")
}

/// `target.name`
// Cost: O(1).
fn ask(target: Expr, name: &str) -> Expr {
    Expr::MethodCall {
        target: Box::new(target),
        name: crate::symbol::Symbol::intern(name),
        args: Vec::new(),
        modifier: None,
        quoted: false,
        sugar: false,
    }
}

/// Whether `index` is a block or `sub` written in a subscript that takes at most the
/// length of the array. A WhateverCode is none: it stays in the subscript.
// Cost: O(1).
pub fn is_position_block(index: &Expr) -> bool {
    match index.peel_parens() {
        Expr::AnonSub { .. } => true,
        Expr::Lambda {
            is_whatever_code, ..
        } => !is_whatever_code,
        Expr::AnonSubParams {
            params,
            declarator,
            is_whatever_code,
            ..
        } => {
            params.len() == 1
                && !is_whatever_code
                && !matches!(
                    declarator,
                    crate::ast::RoutineDeclarator::Method
                        | crate::ast::RoutineDeclarator::Submethod
                )
        }
        _ => false,
    }
}

/// The call that answers the position the block `index` names in `target`.
// Cost: O(n), n = nodes of `target` and `index`.
pub fn block_position(target: &Expr, index: &Expr) -> Expr {
    let elems = ask(target.clone(), "elems");
    let length = match target.peel_parens() {
        Expr::ArrayVar(_) => elems,
        // An array that has yet to be made is empty, a type object is one item.
        _ => Expr::Ternary {
            cond: Box::new(ask(target.clone(), "defined")),
            then_expr: Box::new(elems),
            else_expr: Box::new(Expr::Literal(crate::ast::Literal::int(0))),
        },
    };
    let block = index.peel_parens();
    // A `sub` without a signature takes the length only as `@_`.
    let takes_length = match block {
        Expr::AnonSub { body, is_block, .. } => {
            *is_block || crate::ast::body_reads_args_array(body)
        }
        _ => true,
    };
    Expr::CallOn {
        target: Box::new(block.clone()),
        args: if takes_length {
            vec![length]
        } else {
            Vec::new()
        },
    }
}

/// `my $name = subscript`, for a temporary of an expansion.
// Cost: O(1).
pub(in crate::rakuast) fn subscript_declaration(name: String, subscript: Expr) -> Stmt {
    Stmt::VarDecl {
        marks: Default::default(),
        anonymous: false,
        name,
        expr: subscript,
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer: false,
        constant: None,
        bind: None,
        where_constraint: None,
    }
}

/// Bind each dimension of a multi-dimensional subscript to a temp, so a
/// side-effecting one (`@a[$i++; f()] += 1`) is evaluated exactly once, shared
/// by the read-back and the write. Answers the declarations and the dimensions
/// to use. A dimension that evaluates to the same thing each time stays as
/// written: a list held in a `$` temp would be one index, not a slice.
pub(crate) fn hoist_dimensions(dimensions: Vec<Expr>) -> (Vec<Stmt>, Vec<Expr>) {
    let is_constant = |dim: &Expr| match dim {
        Expr::Literal(_) | Expr::Whatever => true,
        Expr::ArrayLiteral(items) => items.iter().all(|item| matches!(item, Expr::Literal(_))),
        _ => false,
    };
    let mut body = Vec::with_capacity(dimensions.len() + 1);
    let mut hoisted = Vec::with_capacity(dimensions.len());
    for dim in dimensions {
        if is_constant(&dim) {
            hoisted.push(dim);
            continue;
        }
        let tmp = format!(
            "__mutsu_idx_{}",
            TMP_INDEX_COUNTER.fetch_add(1, Ordering::Relaxed)
        );
        body.push(Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name: tmp.clone(),
            expr: dim,
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: false,
            constant: None,
            bind: None,
            where_constraint: None,
        });
        hoisted.push(Expr::Var(tmp));
    }
    (body, hoisted)
}

/// `$o."$m"() op= rhs`: the accessor named at run time is read, combined and
/// written back. The name is computed once. `call` is the invocant and the
/// name expression.
// Cost: O(n), n = size of the call, plus `combine`.
fn compound_dynamic_method_assign(
    call: (Expr, Expr),
    args: Vec<Expr>,
    modifier: Option<char>,
    quoted: bool,
    combine: impl FnOnce(Expr) -> Expr,
) -> Expr {
    let (target, name_expr) = call;
    let (mut body, mut names) = hoist_dimensions(vec![name_expr]);
    let name = names.remove(0);
    let target_var_name = crate::parser::method_lvalue_target_name(&target);
    let value = combine(Expr::DynamicMethodCall {
        target: Box::new(target.clone()),
        name_expr: Box::new(name.clone()),
        args: args.clone(),
        modifier,
        quoted,
    });
    let store = crate::rakuast::dynamic_method_lvalue_assign_expr(
        target,
        target_var_name,
        name,
        modifier,
        args,
        value,
    );
    body.push(Stmt::Expr(store));
    Expr::desugar_block(body)
}

/// [`compound_index_assign_expr`] for a plain compound-assignment operator,
/// which additionally knows how to SHORT CIRCUIT (see
/// [`short_circuit_subscript_assign`]).
fn compound_index_assign_op_expr(
    mut target: Expr,
    index: Expr,
    is_positional: bool,
    op: CompoundAssignOp,
    rhs: Expr,
) -> Expr {
    let Some(keep) = short_circuit_keep(op) else {
        return compound_index_assign_expr(target, index, is_positional, |lhs| {
            compound_assigned_value_expr(lhs, op, rhs)
        });
    };
    let tmp_idx = format!(
        "__mutsu_idx_{}",
        TMP_INDEX_COUNTER.fetch_add(1, Ordering::Relaxed)
    );
    let tmp_idx_expr = Expr::Var(tmp_idx.clone());
    let mut body = hoist_inner_subscripts(&mut target, &index);
    let index = settled_subscript(&target, index, is_positional);
    body.push(subscript_declaration(tmp_idx, index));
    let lhs_expr = Expr::Index {
        target: Box::new(target.clone()),
        index: Box::new(tmp_idx_expr.clone()),
        is_positional,
        spelling: Default::default(),
    };
    let store = move |value: Expr| Expr::IndexAssign {
        target: Box::new(target),
        index: Box::new(tmp_idx_expr),
        value: Box::new(value),
        is_positional,
        spelling: Default::default(),
    };
    let tail = short_circuit_subscript_assign(keep, lhs_expr, rhs, &mut body, store);
    body.push(Stmt::Expr(tail));
    Expr::desugar_block(body)
}

/// The subscript twin of [`short_circuit_compound_assign_expr`]: `//=`/`||=`/
/// `&&=` must NOT store when the current value is kept, and for a subscript
/// that is observable — the flat `LHS = (LHS // v)` desugar wrote the value
/// back and so AUTOVIVIFIED a path rakudo leaves untouched:
///
/// ```raku
/// my %h is default(9); %h<a> //= 7;   # rakudo {}, mutsu used to give {:a(9)}
/// my %h;               %h{1;2} //= 7; # rakudo {}, mutsu used to give
///                                     #   {"1" => ${"2" => Any}}
/// ```
///
/// The multi-dim associative case is the sharpest: under 6.d `%h{1;2}` is a
/// MULTISLICE, so the lvalue is a one-element `List` — always defined and
/// always true — and `//=`/`||=` can therefore never store. Only the store was
/// wrong; the read already produced the wrapper.
///
/// Pushes the LHS temp declaration onto `body` and returns the ternary.
fn short_circuit_subscript_assign(
    keep: ShortCircuitKeep,
    lhs_expr: Expr,
    rhs: Expr,
    body: &mut Vec<Stmt>,
    store: impl FnOnce(Expr) -> Expr,
) -> Expr {
    let tmp_lhs = format!(
        "__mutsu_compound_lhs_{}",
        TMP_INDEX_COUNTER.fetch_add(1, Ordering::Relaxed)
    );
    body.push(Stmt::VarDecl {
        marks: Default::default(),
        anonymous: false,
        name: tmp_lhs.clone(),
        expr: lhs_expr,
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer: false,
        constant: None,
        bind: None,
        where_constraint: None,
    });
    let (test, true_means_keep) = short_circuit_test(keep, Expr::Var(tmp_lhs.clone()));
    let kept = keep.answer(Expr::Var(tmp_lhs));
    let stored = store(rhs);
    let (then_expr, else_expr) = if true_means_keep {
        (kept, stored)
    } else {
        (stored, kept)
    };
    Expr::Ternary {
        cond: Box::new(test),
        then_expr: Box::new(then_expr),
        else_expr: Box::new(else_expr),
    }
}

// ast-walkers: allow -- a lowering: builds the expansion of a compound assignment
pub fn build_compound_assign_expr(
    lhs: Expr,
    op: CompoundAssignOp,
    rhs: Expr,
) -> Result<Expr, PError> {
    let lhs = match lhs {
        Expr::Grouped(inner) => *inner,
        other => other,
    };
    // `(state @t)[0] //= 1`: declare, then assign to an element of the variable.
    let mut lhs = lhs;
    if let Some(decl) = crate::ast::declared_root::take_declared_root(&mut lhs) {
        return Ok(Expr::desugar_block(vec![
            Stmt::Expr(decl),
            Stmt::Expr(build_compound_assign_expr(lhs, op, rhs)?),
        ]));
    }
    // `(temp $x) += 2`: save, then assign to what was saved.
    let lhs = match crate::rakuast::assign_target::temporized_lvalue(lhs) {
        Ok((mut body, lvalue)) => {
            let store = build_compound_assign_expr(lvalue, op, rhs)?;
            body.push(crate::ast::Stmt::Expr(store));
            return Ok(Expr::desugar_block(body));
        }
        Err(lhs) => lhs,
    };
    // `$(@a[0]) += 1`: the item contextualizer names the same container.
    let lhs = match lhs {
        Expr::Contextualizer {
            kind: crate::ast::ContextKind::Item,
            inner,
        } if !matches!(inner.peel_parens(), Expr::ArrayLiteral(_)) => {
            return build_compound_assign_expr(*inner, op, rhs);
        }
        Expr::MethodCall {
            target, name, args, ..
        } if name == crate::sym!("item") && args.is_empty() => {
            return build_compound_assign_expr(*target, op, rhs);
        }
        other => other,
    };
    // `l() += 3`, `$o.m() ~= "x"`: run the call once and store into the
    // container it returned.
    if crate::ast::call_result::is_container_call(&lhs) {
        let (mut body, result) = crate::ast::call_result::bind_call(lhs);
        let Expr::Var(name) = &result else {
            unreachable!("a call's result is bound to a variable");
        };
        let store = match super::op::short_circuit_compound_assign_expr(
            name,
            result.clone(),
            op,
            rhs.clone(),
        ) {
            Some(store) => store,
            None => build_compound_assign_expr(result, op, rhs)?,
        };
        body.push(Stmt::Expr(store));
        return Ok(Expr::desugar_block(body));
    }
    // `(l() += 3) *= 2`: the inner assignment yields that container.
    if let Expr::CompoundAssign { expanded, .. } = &lhs
        && let Some(result) = crate::ast::call_result::bound_temporary(expanded)
    {
        let outer = build_compound_assign_expr(result, op, rhs)?;
        return Ok(Expr::desugar_block(vec![
            Stmt::Expr(lhs),
            Stmt::Expr(outer),
        ]));
    }
    let lhs = match crate::ast::call_result::hoist_call_root(lhs) {
        Ok((decl, element)) => {
            return Ok(Expr::desugar_block(vec![
                decl,
                Stmt::Expr(build_compound_assign_expr(element, op, rhs)?),
            ]));
        }
        Err(lhs) => lhs,
    };
    Ok(match lhs {
        // `(A || B) //= v`, `(A || B) ||= v`, `(A // B) //= v`: the left operator
        // yields the selected operand's container. When `A` is the selected
        // operand its value is defined (resp. true), so the short-circuit
        // assignment does nothing; otherwise the target is `B`. So the target
        // is `B` and `A` is only the guard, evaluated once:
        // `A || (B //= v)`. (`Rakudo`: `callsame() || %!meths{$n} //= ...`.)
        Expr::Binary {
            left,
            op: guard @ (TokenKind::OrOr | TokenKind::SlashSlash),
            right,
            ..
        } if matches!(
            (&guard, op),
            (
                &TokenKind::OrOr,
                CompoundAssignOp::DefinedOr | CompoundAssignOp::LogicalOr
            ) | (&TokenKind::SlashSlash, CompoundAssignOp::DefinedOr)
        ) =>
        {
            Expr::Binary {
                left,
                op: guard,
                right: Box::new(build_compound_assign_expr(*right, op, rhs)?),
                form: Default::default(),
            }
        }
        // Bare `* op= rhs` curries to a WhateverCode that mutates its topic:
        // `{ $_ op= rhs }`. Used for e.g. `@a.map(* *= 2)`.
        Expr::Whatever => {
            let body = build_compound_assign_expr(Expr::Var("_".to_string()), op, rhs)?;
            Expr::Lambda {
                param: "_".to_string(),
                body: vec![crate::ast::Stmt::Expr(body)],
                is_whatever_code: true,
                param_sigilless: false,
            }
        }
        // `(@a[$i] OP= x) OP2= y`: the inner expansion is an opaque block, so
        // bind the subscript once and apply both operators to that element.
        Expr::CompoundAssign {
            target: inner_target,
            op: inner_op,
            rhs: inner_rhs,
            ..
        } if matches!(inner_target.as_ref(), Expr::Index { .. })
            && CompoundAssignOp::from_op_name(inner_op.trim_end_matches('=')).is_some() =>
        {
            let Expr::Index {
                target,
                index,
                is_positional,
                ..
            } = *inner_target
            else {
                unreachable!("guarded by the match arm");
            };
            let inner_cop = CompoundAssignOp::from_op_name(inner_op.trim_end_matches('='))
                .expect("guarded by the match arm");
            let tmp_idx = format!(
                "__mutsu_idx_{}",
                TMP_INDEX_COUNTER.fetch_add(1, Ordering::Relaxed)
            );
            let tmp_expr = Expr::Var(tmp_idx.clone());
            let inner = build_compound_assign_expr(
                Expr::Index {
                    target: target.clone(),
                    index: Box::new(tmp_expr.clone()),
                    is_positional,
                    spelling: Default::default(),
                },
                inner_cop,
                *inner_rhs,
            )?;
            let outer = compound_index_assign_op_expr(*target, tmp_expr, is_positional, op, rhs);
            return Ok(Expr::desugar_block(vec![
                Stmt::VarDecl {
                    marks: Default::default(),
                    anonymous: false,
                    name: tmp_idx,
                    expr: *index,
                    type_constraint: None,
                    is_state: false,
                    is_our: false,
                    is_dynamic: false,
                    is_export: false,
                    export_tags: Vec::new(),
                    custom_traits: Vec::new(),
                    has_initializer: false,
                    constant: None,
                    bind: None,
                    where_constraint: None,
                },
                Stmt::Expr(inner),
                Stmt::Expr(outer),
            ]));
        }
        Expr::CompoundAssign { expanded, .. } => {
            // The source marker is transparent to the execution AST. Reuse the
            // established nested-assignment handling when another compound op
            // applies to `($x OP= y)`; retaining the inner marker here would make
            // the outer lvalue look immutable to the existing expansion logic.
            return build_compound_assign_expr(*expanded, op, rhs);
        }
        Expr::AssignExpr {
            name,
            expr,
            is_bind: _,
        } => {
            // ($x += 2) *= 3 → first evaluate inner assign, then apply outer op
            // to the variable's value and assign back.
            // This becomes: { let _ = ($x = $x + 2); $x = $x * 3 }
            Expr::AssignExpr {
                name: name.clone(),
                expr: Box::new(compound_assigned_value_expr(
                    Expr::AssignExpr {
                        name,
                        expr,
                        is_bind: false,
                    },
                    op,
                    rhs,
                )),
                is_bind: false,
            }
        }
        Expr::Var(name) => Expr::AssignExpr {
            name: name.clone(),
            expr: Box::new(compound_assigned_value_expr(Expr::Var(name), op, rhs)),
            is_bind: false,
        },
        Expr::ArrayVar(name) => Expr::AssignExpr {
            name: format!("@{}", name),
            expr: Box::new(compound_assigned_value_expr(Expr::ArrayVar(name), op, rhs)),
            is_bind: false,
        },
        Expr::HashVar(name) => Expr::AssignExpr {
            name: format!("%{}", name),
            expr: Box::new(compound_assigned_value_expr(Expr::HashVar(name), op, rhs)),
            is_bind: false,
        },
        Expr::Index {
            target,
            index,
            is_positional,
            ..
        } => {
            return Ok(compound_index_assign_op_expr(
                *target,
                *index,
                is_positional,
                op,
                rhs,
            ));
        }
        // `@a[$x;$y] op= rhs` — the multi-dimensional twin of the `Expr::Index`
        // arm above. Without it the LHS fell through to the `other` arm and
        // compiled to an unconditional `__mutsu_assignment_ro`, so every
        // `@lanes[$x;$y] +^= @D[$x]` died with "Cannot modify an immutable
        // value" (Digest::SHA3's `KeccakF1600`) even though the plain
        // `@a[$x;$y] = v` form has always worked.
        Expr::MultiDimIndex {
            target,
            dimensions,
            is_positional,
        } => {
            let (mut body, tmp_dims) = hoist_dimensions(dimensions);
            let read_back = Expr::MultiDimIndex {
                target: target.clone(),
                dimensions: tmp_dims.clone(),
                is_positional,
            };
            let store = move |value: Expr| Expr::MultiDimIndexAssign {
                target,
                dimensions: tmp_dims,
                value: Box::new(value),
                is_positional,
            };
            let tail = match short_circuit_keep(op) {
                None => store(compound_assigned_value_expr(read_back, op, rhs)),
                // See `short_circuit_subscript_assign`: an associative
                // multi-dim lvalue is a MULTISLICE (a one-element `List`), so
                // it is always defined and always true and `//=`/`||=` can
                // never store -- and must not autovivify the path either.
                Some(keep) => {
                    short_circuit_subscript_assign(keep, read_back, rhs, &mut body, store)
                }
            };
            body.push(Stmt::Expr(tail));
            Expr::desugar_block(body)
        }
        // A bareword target is a term, spelled by its term key (ADR-12441), or
        // a type object, whose assignment dies.
        Expr::BareWord(name) => {
            let store = |value| crate::rakuast::assign_writeback::term_assign_expr(&name, value);
            let term = Expr::BareWord(name.clone());
            if crate::qualified::is_qualified_str(&name) {
                return Ok(match short_circuit_keep(op) {
                    None => store(compound_assigned_value_expr(term, op, rhs)),
                    Some(keep) => {
                        let mut body = Vec::with_capacity(2);
                        let tail =
                            short_circuit_subscript_assign(keep, term, rhs, &mut body, store);
                        body.push(Stmt::Expr(tail));
                        Expr::desugar_block(body)
                    }
                });
            }
            let key = crate::term_names::bareword_target_key(&name);
            super::op::short_circuit_compound_assign_expr(&key, term.clone(), op, rhs.clone())
                .unwrap_or_else(|| store(compound_assigned_value_expr(term, op, rhs)))
        }
        Expr::BracketArray(items, tc) => Expr::Binary {
            left: Box::new(Expr::BracketArray(items, tc)),
            op: op.token_kind(),
            right: Box::new(rhs),
            form: Default::default(),
        },
        // `(EXPR if COND) op= rhs`: a statement-modifier conditional whose body is
        // an lvalue (`($s = $x.chop if $s) ~= $y`, from P5reset). Push the compound
        // assignment into the then-branch so it runs only when the condition holds;
        // an unrun modifier yields Empty in raku, which the metaop-assign ignores
        // (`($s = "a" if 0) ~= "y"` is a silent no-op). Only a single-expression
        // then-branch with an empty else is a well-defined lvalue.
        Expr::DoStmt(stmt)
            if matches!(
                stmt.as_ref(),
                Stmt::If { then_branch, else_branch, binding_var: None, .. }
                    if then_branch.len() == 1
                        && else_branch.is_empty()
                        && matches!(
                            then_branch[0],
                            Stmt::Expr(_)
                                | Stmt::Assign {
                                    op: crate::ast::AssignOp::Assign,
                                    target_is_sigilless: false,
                                    ..
                                }
                        )
            ) =>
        {
            let Stmt::If {
                cond,
                then_branch,
                else_branch,
                binding_var,
                ..
            } = *stmt
            else {
                unreachable!("guarded by the match arm")
            };
            let mut then_branch = then_branch;
            let inner = match then_branch.pop() {
                Some(Stmt::Expr(e)) => e,
                // The statement-level scalar assignment the parser keeps for
                // `$s = v if $c` inside a larger expression is the same lvalue.
                Some(Stmt::Assign { name, expr, .. }) => Expr::AssignExpr {
                    name,
                    expr: Box::new(expr),
                    is_bind: false,
                },
                _ => unreachable!("guarded by the match arm"),
            };
            let inner_assign = build_compound_assign_expr(inner, op, rhs)?;
            Expr::DoStmt(Box::new(Stmt::If {
                cond,
                then_branch: vec![Stmt::Expr(inner_assign)],
                else_branch,
                binding_var,
                is_statement_modifier: false,
                is_unless: false,
                with_kind: None,
            }))
        }
        // `(A || B) op= rhs`, `(A && B) op= rhs`, `(A // B) op= rhs`: the operator
        // yields the selected operand's container (`callsame() || %!h{$k} //= v`
        // parses as `(callsame() || %!h{$k}) //= v`), so the compound assignment
        // writes to whichever operand it picked. `A` is evaluated once for the
        // decision, as the plain `=` form does; `op= rhs` then runs on the
        // selected side only.
        Expr::Binary {
            left,
            op: logical @ (TokenKind::OrOr | TokenKind::AndAnd | TokenKind::SlashSlash),
            right,
            ..
        } => {
            static NEXT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
            let tmp = format!(
                "__mutsu_logical_compound_{}",
                NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
            );
            let tmp_var = Expr::Var(tmp.clone());
            let left_assign = build_compound_assign_expr((*left).clone(), op, rhs.clone())?;
            let right_assign = build_compound_assign_expr(*right, op, rhs)?;
            let (cond, then_expr, else_expr) = match logical {
                TokenKind::SlashSlash => (
                    Expr::Call {
                        name: Symbol::intern("defined"),
                        args: vec![tmp_var],
                        listop: false,
                    },
                    left_assign,
                    right_assign,
                ),
                TokenKind::OrOr => (tmp_var, left_assign, right_assign),
                _ => (tmp_var, right_assign, left_assign),
            };
            Expr::desugar_block(vec![
                Stmt::VarDecl {
                    marks: Default::default(),
                    anonymous: false,
                    name: tmp,
                    expr: *left,
                    type_constraint: None,
                    is_state: false,
                    is_our: false,
                    is_dynamic: false,
                    is_export: false,
                    export_tags: Vec::new(),
                    custom_traits: Vec::new(),
                    has_initializer: false,
                    constant: None,
                    bind: None,
                    where_constraint: None,
                },
                Stmt::Expr(Expr::Ternary {
                    cond: Box::new(cond),
                    then_expr: Box::new(then_expr),
                    else_expr: Box::new(else_expr),
                }),
            ])
        }
        // `(cond ?? A !! B) op= rhs`: the ternary is an lvalue selecting one
        // branch, so the compound assignment writes through to whichever branch
        // is taken. Desugar to `cond ?? (A op= rhs) !! (B op= rhs)` so only the
        // selected branch is mutated and `rhs` is evaluated once, in that branch.
        // A non-lvalue branch (a literal like `9` in `True ?? 9 !! $l ~= "x"`)
        // recurses to the RO-error `other` arm below, which raises only if that
        // branch is taken -- matching raku ("Cannot modify an immutable Int (9)").
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
        } => {
            let then_assign = build_compound_assign_expr(*then_expr, op, rhs.clone())?;
            let else_assign = build_compound_assign_expr(*else_expr, op, rhs)?;
            Expr::Ternary {
                cond,
                then_expr: Box::new(then_assign),
                else_expr: Box::new(else_assign),
            }
        }
        // `(state $best) max= $score` / `(my $n) += 1`: the declaration *is* the lvalue.
        // Unlike plain `=`, the new value has to read the variable back, so this cannot
        // become a `VarDecl` with an initializer — a `state` initializer runs once, but the
        // compound assignment must run on every pass. Route it through the same
        // callable-lvalue helper the parenthesized `=` form uses: the declaration is
        // evaluated first (declaring the variable and yielding its container), the value
        // then reads it, and the helper assigns back into that container.
        Expr::DoStmt(stmt) if crate::ast::decl_target_var_name(&stmt).is_some() => {
            let name = crate::ast::decl_target_var_name(&stmt).expect("guarded by the match arm");
            let read_back = match name.as_bytes().first() {
                Some(b'@') => Expr::ArrayVar(name[1..].to_string()),
                Some(b'%') => Expr::HashVar(name[1..].to_string()),
                _ => Expr::Var(name),
            };
            let assigned_value = compound_assigned_value_expr(read_back, op, rhs);
            crate::rakuast::callable_lvalue_assign_expr(
                Expr::DoStmt(stmt),
                Vec::new(),
                assigned_value,
            )
        }
        // `@a[i]:v += x`, `%h<k>:v ~= x`: an internal `__mutsu_*` call lowers a
        // subscript adverb, and its value is what Rakudo refuses to modify
        // (`Cannot modify an immutable Int (10)`). Assign to that value so the
        // error names it. The call is pure, so reading it twice is safe.
        Expr::Call { ref name, .. } if name.with_str(|n| n.starts_with("__mutsu_")) => {
            let assign_through = |value: Expr| {
                crate::rakuast::callable_lvalue_assign_expr(lhs.clone(), Vec::new(), value)
            };
            if op.is_short_circuit() {
                Expr::Binary {
                    left: Box::new(lhs.clone()),
                    op: op.token_kind(),
                    right: Box::new(assign_through(rhs)),
                    form: Default::default(),
                }
            } else {
                assign_through(compound_assigned_value_expr(lhs.clone(), op, rhs))
            }
        }
        // `($a, $b) += 1` assigns the one result to the list: `$a` takes it,
        // `$b` is left undefined. A short-circuit operator stores only when it
        // reaches its right operand.
        Expr::ArrayLiteral(items) => {
            let current = Expr::ArrayLiteral(items.clone());
            let store = |value: Expr| {
                crate::rakuast::callable_lvalue_assign_expr(
                    Expr::ArrayLiteral(items.clone()),
                    Vec::new(),
                    value,
                )
            };
            if op.is_short_circuit() {
                Expr::Binary {
                    left: Box::new(current),
                    op: op.token_kind(),
                    right: Box::new(store(rhs)),
                    form: Default::default(),
                }
            } else {
                store(compound_assigned_value_expr(current, op, rhs))
            }
        }
        // `$::($name) += 1`: read, combined and stored by name.
        Expr::SymbolicDeref { sigil, expr } if sigil != "&" => {
            let current = Expr::SymbolicDeref {
                sigil: sigil.clone(),
                expr: expr.clone(),
            };
            let store = |value: Expr| Expr::SymbolicDerefAssign {
                sigil,
                expr,
                value: Box::new(value),
            };
            if op.is_short_circuit() {
                Expr::Binary {
                    left: Box::new(current),
                    op: op.token_kind(),
                    right: Box::new(store(rhs)),
                    form: Default::default(),
                }
            } else {
                store(compound_assigned_value_expr(current, op, rhs))
            }
        }
        other => {
            // For short-circuit operators (or=, and=, ||=, &&=, //=, orelse=,
            // andthen=), preserve short-circuit semantics so that when the LHS
            // triggers short-circuit the RHS is never evaluated and no
            // assignment error is raised.
            if op.is_short_circuit() {
                Expr::Binary {
                    left: Box::new(other),
                    op: op.token_kind(),
                    right: Box::new(Expr::desugar_block(vec![
                        Stmt::Expr(rhs),
                        Stmt::Expr(Expr::Call {
                            name: Symbol::intern("__mutsu_assignment_ro"),
                            args: Vec::new(),
                            listop: false,
                        }),
                    ])),
                    form: Default::default(),
                }
            } else if matches!(other, Expr::Literal(_) | Expr::LiteralSrc(..)) {
                // `3 += 4`: the error names the value.
                Expr::desugar_block(vec![
                    Stmt::Expr(rhs),
                    Stmt::Expr(Expr::Call {
                        name: Symbol::intern("__mutsu_assignment_ro"),
                        args: vec![other],
                        listop: false,
                    }),
                ])
            } else {
                Expr::desugar_block(vec![
                    Stmt::Expr(other),
                    Stmt::Expr(rhs),
                    Stmt::Expr(Expr::Call {
                        name: Symbol::intern("__mutsu_assignment_ro"),
                        args: Vec::new(),
                        listop: false,
                    }),
                ])
            }
        }
    })
}

/// Preserve a compound assignment's source-level shape while retaining the
/// already-proven execution expansion used by the compiler.
pub fn preserve_compound_assign(
    lhs: Expr,
    op: CompoundAssignOp,
    rhs: Expr,
) -> Result<Expr, PError> {
    let expanded = build_compound_assign_expr(lhs.clone(), op, rhs.clone())?;
    Ok(compound_assign_marker(lhs, op, rhs, expanded))
}

/// Wrap an already-built execution expansion with the source-level compound
/// assignment metadata. This variant is used for short-circuit compound
/// assignments, whose expansion is intentionally different from the ordinary
/// METAOP_ASSIGN path.
pub fn compound_assign_marker(lhs: Expr, op: CompoundAssignOp, rhs: Expr, expanded: Expr) -> Expr {
    Expr::CompoundAssign {
        target: Box::new(lhs),
        op: op.symbol().to_string(),
        rhs: Box::new(rhs),
        expanded: Box::new(expanded),
    }
}

/// The source-level marker for the `.=` metaop (`$x .= meth(...)`).
///
/// `.=` is a *read-modify-write*: raku evaluates the left-hand side once as a
/// container and stores the method result back into that container. The
/// expansion the compiler runs (`$x = $x.meth(...)`) spells a plain assignment
/// instead, and the two are not interchangeable -- `$.attr .= uc` writes into
/// the itemized throwaway a non-`rw` scalar accessor hands back (so it lives and
/// leaves the attribute alone), while the byte-identical-looking
/// `$.attr = $.attr.uc` writes *through* the accessor and dies
/// `X::Assignment::RO`. Both lower to the same `Expr::AssignExpr`, so without
/// this marker nothing downstream can tell them apart.
///
/// Rakudo agrees that `.=` is its own construct: it models the source as
/// `ApplyDottyInfix(DottyInfix::CallAssign)`, a node distinct from the
/// `MetaInfix::Assign` used for `+=` and friends. `op` is therefore the literal
/// `".="` rather than a [`CompoundAssignOp`] symbol, and `rhs` is the method
/// call applied to the target. Like every other compound-assignment marker this
/// is transparent to execution: `expanded` stays the shape the compiler runs.
pub fn dotty_assign_marker(lhs: Expr, method_call: Expr, expanded: Expr) -> Expr {
    Expr::CompoundAssign {
        target: Box::new(lhs),
        op: DOTTY_ASSIGN_OP.to_string(),
        rhs: Box::new(method_call),
        expanded: Box::new(expanded),
    }
}

/// The marker for the reverse metaop assignment `LHS R-= RHS`, which assigns to
/// its RIGHT operand (`RHS -= LHS`). `op` is the base operator (`-`, or `=` for
/// `R=`); the marker's `op` is spelled `R-=` the way the source writes it.
/// The compound lowering (`compound_lower`) builds the execution shape with
/// [`crate::parser::build_compound_assign_target_expr`].
pub fn reverse_assign_marker(lhs: Expr, op: &str, rhs: Expr, expanded: Expr) -> Expr {
    Expr::CompoundAssign {
        target: Box::new(lhs),
        op: format!("R{op}="),
        rhs: Box::new(rhs),
        expanded: Box::new(expanded),
    }
}

/// The base operator of a [`reverse_assign_marker`]'s `op`: `-` for `R-=`, `=`
/// for `R=`.
// Cost: O(1).
pub fn reversed_assign_base(op: &str) -> Option<&str> {
    let base = op.strip_prefix('R')?.strip_suffix('=')?;
    (base == "=" || super::op::CompoundAssignOp::from_op_name(base).is_some()).then_some(base)
}

/// The `op` spelling [`dotty_assign_marker`] stamps on its `Expr::CompoundAssign`.
pub const DOTTY_ASSIGN_OP: &str = ".=";

/// Whether `expr` is a `.=` metaop marker built by [`dotty_assign_marker`].
///
/// `.=` binds at method-postfix (dotty-infix) precedence, far tighter than `=`
/// and the `OP=` compound assignments, so it is the one assignment-like
/// expression that may appear unparenthesized inside a ternary branch.
pub fn is_dotty_assign(expr: &Expr) -> bool {
    match expr {
        Expr::CompoundAssign { op, .. } => op == DOTTY_ASSIGN_OP,
        // A bare `.=meth` in expression position stays the plain `$_ = $_.meth`
        // an `andthen` chain retargets (`compound_lower::topic_dotty_expression`);
        // the topic call it wraps is the sugar a written `$_ = $_.meth` lacks.
        Expr::AssignExpr {
            name,
            expr,
            is_bind: false,
        } => {
            name == "_"
                && matches!(
                    expr.as_ref(),
                    Expr::MethodCall { target, sugar: true, .. }
                        if matches!(target.as_ref(), Expr::Var(v) if v == "_")
                )
        }
        // The same `.=` as a `.AST` parse keeps it (ADR-10723 Stage 2).
        Expr::Ast(node) => matches!(
            node.as_ref(),
            crate::ast::parsed::ParsedExpr::CompoundAssign(a)
                if matches!(
                    a.meta,
                    crate::ast::parsed::CompoundMeta::Dotty
                        | crate::ast::parsed::CompoundMeta::TopicDotty
                )
        ),
        _ => false,
    }
}

pub fn build_custom_compound_assign_expr(
    lhs: Expr,
    op_name: String,
    rhs: Expr,
) -> Result<Expr, PError> {
    assign_combined(lhs, &|current| {
        let left = match current {
            list @ Expr::ArrayLiteral(_) => list,
            current => super::op::autoviv_routine_compound_lhs(current, &op_name),
        };
        Expr::InfixFunc {
            left: Box::new(left),
            name: op_name.clone(),
            right: vec![rhs.clone()],
            modifier: None,
        }
    })
}

/// `lhs = combine(lhs)`, in each arm of a conditional (`($c ?? $a !! $b) [+]= 4`).
// Cost: O(n), n = size of the target, plus `combine` for each arm.
fn assign_combined(mut lhs: Expr, combine: &dyn Fn(Expr) -> Expr) -> Result<Expr, PError> {
    let mut pending = vec![&mut lhs];
    while let Some(target) = pending.pop() {
        while let Expr::Grouped(inner) = target {
            *target = std::mem::replace(inner.as_mut(), Expr::Whatever);
        }
        if let Expr::Ternary {
            then_expr,
            else_expr,
            ..
        } = target
        {
            pending.extend([then_expr.as_mut(), else_expr.as_mut()]);
            continue;
        }
        let place = std::mem::replace(target, Expr::Whatever);
        *target = assign_combined_place(place, combine)?;
    }
    Ok(lhs)
}

/// `lhs = combine(lhs)`: the current value of the target, combined, and stored
/// back through the target's own form of assignment.
// Cost: O(n), n = size of the target, plus `combine`.
fn assign_combined_place(mut lhs: Expr, combine: &dyn Fn(Expr) -> Expr) -> Result<Expr, PError> {
    let declaration = crate::ast::declared_root::take_declared_root(&mut lhs);
    // `f() [R-]= 3`, `$o.m() mod= 3`: run the call once and store into the
    // container it returned.
    let store = if crate::ast::call_result::is_container_call(&lhs) {
        let (mut body, result) = crate::ast::call_result::bind_call(lhs);
        body.push(Stmt::Expr(store_combined_place(result, combine)?));
        Expr::desugar_block(body)
    } else {
        store_combined_place(lhs, combine)?
    };
    Ok(match declaration {
        Some(decl) => Expr::desugar_block(vec![Stmt::Expr(decl), Stmt::Expr(store)]),
        None => store,
    })
}

/// [`assign_combined_place`] for a target that declares nothing.
// Cost: O(n), n = size of the target, plus `combine`.
fn store_combined_place(lhs: Expr, combine: &dyn Fn(Expr) -> Expr) -> Result<Expr, PError> {
    let assign = |name: String, target: Expr| Expr::AssignExpr {
        name,
        expr: Box::new(combine(target)),
        is_bind: false,
    };
    Ok(match lhs {
        Expr::Var(name) => assign(name.clone(), Expr::Var(name)),
        Expr::ArrayVar(name) => assign(format!("@{name}"), Expr::ArrayVar(name)),
        Expr::HashVar(name) => assign(format!("%{name}"), Expr::HashVar(name)),
        // `(&f o= &g)` (#22962).
        Expr::CodeVar(name) => assign(format!("&{name}"), Expr::CodeVar(name)),
        Expr::BareWord(name) => crate::rakuast::assign_writeback::term_assign_expr(
            &name,
            combine(Expr::BareWord(name.clone())),
        ),
        Expr::SymbolicDeref { sigil, expr } => Expr::SymbolicDerefAssign {
            sigil: sigil.clone(),
            expr: expr.clone(),
            value: Box::new(combine(Expr::SymbolicDeref { sigil, expr })),
        },
        Expr::Index {
            target,
            index,
            is_positional,
            ..
        } => compound_index_assign_expr(*target, *index, is_positional, combine),
        // `$tmp.weekday mod= 7`: an rw accessor read, combined, and written
        // back, as `build_compound_assign_expr` does for the operators that have
        // a `CompoundAssignOp`.
        Expr::MethodCall {
            target,
            name,
            args,
            modifier: None,
            ..
        } if name != crate::sym!("AT-POS") => {
            let target_var_name = crate::parser::method_lvalue_target_name(&target);
            let value = combine(Expr::MethodCall {
                target: target.clone(),
                name,
                args: args.clone(),
                modifier: None,
                quoted: false,
                sugar: false,
            });
            method_lvalue_roundtrip_assign_expr(
                *target,
                target_var_name,
                name.resolve(),
                args,
                value,
            )
        }
        Expr::DynamicMethodCall {
            target,
            name_expr,
            args,
            modifier,
            quoted,
        } => compound_dynamic_method_assign((*target, *name_expr), args, modifier, quoted, combine),
        // The same for a user's routine named like a built-in one.
        Expr::UserRoutineCall { name, args, listop } => {
            let value = combine(Expr::UserRoutineCall {
                name,
                args: args.clone(),
                listop,
            });
            crate::lvalue_call::assign_named_sub(name.resolve(), args, value)
        }
        // `f() [+]= 4`: written through the container an rw routine returns.
        Expr::Call { name, args, .. }
            if !name.with_str(|n| n.starts_with("__mutsu_") || n.starts_with("nqp::")) =>
        {
            let value = combine(Expr::Call {
                name,
                args: args.clone(),
                listop: false,
            });
            crate::rakuast::named_sub_lvalue_assign_expr(name.resolve(), args, value)
        }
        // `($a, $b) mod= 1` assigns the one result to the list: `$a` takes it.
        Expr::ArrayLiteral(items) => {
            let value = combine(Expr::ArrayLiteral(items.clone()));
            crate::rakuast::callable_lvalue_assign_expr(
                Expr::ArrayLiteral(items),
                Vec::new(),
                value,
            )
        }
        _ => return Err(PError::expected("assignment expression")),
    })
}

/// The element-wise assignment of `source` into the container `target`
/// names: `__mutsu_zip_assign` rebuilds the container, and the assignment
/// around it stores it back.
// Cost: O(1).
pub fn zip_assign_call(target: Expr, source: Expr) -> Expr {
    Expr::Call {
        name: Symbol::intern("__mutsu_zip_assign"),
        args: vec![target, source],
        listop: false,
    }
}

pub fn build_meta_assign_expr(
    lhs: Expr,
    meta: String,
    op: String,
    rhs: Expr,
) -> Result<Expr, PError> {
    // For "reduce" meta (plain [op]=), reduce on two values is just the base op.
    if meta == "reduce"
        && let Some(compound_op) = CompoundAssignOp::from_op_name(&op)
    {
        return preserve_compound_assign(lhs, compound_op, rhs);
    }
    Ok(match lhs {
        Expr::Index {
            target,
            index,
            is_positional,
            spelling,
            ..
        } if op != "=" && matches!(meta.as_str(), "X" | "Z") => {
            let lhs_expr = Expr::Index {
                target: target.clone(),
                index: index.clone(),
                is_positional,
                spelling: Default::default(),
            };
            Expr::IndexAssign {
                target,
                index,
                value: Box::new(Expr::MetaOp {
                    meta,
                    op,
                    left: Box::new(lhs_expr),
                    right: Box::new(rhs),
                }),
                is_positional,
                spelling,
            }
        }
        // `X=` / `Z=` assign through the containers the left side lists
        // (`@a.values X= 5`, `($a, $b) Z= 1, 2`, `$x X= 3`; #23204, #23793).
        lhs if (meta == "Z" || meta == "X") && op == "=" => Expr::MetaOp {
            meta,
            op,
            left: Box::new(lhs),
            right: Box::new(rhs),
        },
        // `$a.x [R-]= 4`, `$::($n) [foo]= 4`: the target combined with the source.
        lhs if op != "=" => {
            return assign_combined(lhs, &|current| Expr::MetaOp {
                meta: meta.clone(),
                op: op.clone(),
                left: Box::new(super::op::autoviv_reversed_lhs(current, &meta, &op)),
                right: Box::new(rhs.clone()),
            });
        }
        _ => return Err(PError::expected("assignment expression")),
    })
}
