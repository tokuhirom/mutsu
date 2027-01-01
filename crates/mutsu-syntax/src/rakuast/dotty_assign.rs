//! The `.=` (dotty assignment) expansion: `X .= meth` becomes the assignment of
//! `X.meth` back to `X`, evaluated once, for each shape of lvalue (a simple
//! variable, an element, a chained `.=`, an inline declaration, the topic).
//! One implementation for the parser and for `rakuast::lower`; the written
//! `.=` marker is `compound::expansion::dotty_assign_marker`.

use crate::ast::{Expr, LvaluePeel, LvalueRoot, Stmt};
use crate::symbol::Symbol;

/// The writeback variable name (`AssignExpr`-convention: `x` / `@a` / `%h`) for an
/// expression whose value is a simple-variable lvalue, or `None` otherwise. Used to
/// route an outer `.=` through a `do { … }`-block target back to its lvalue.
// Cost: O(w + |name|), w = wrappers peeled.
fn lvalue_assign_name(e: &Expr) -> Option<String> {
    // A compound-assignment marker (`$x .= m`, `$x += 1`) is transparent: its
    // expansion carries the lvalue the chain must write back through. The
    // expansion of `$x //= 1` and the other short-circuit ones is a
    // conditional, so the operator's target names the variable.
    e.lvalue_root(LvaluePeel::GROUPED | LvaluePeel::ASSIGN)
        .map(LvalueRoot::into_spelled_key)
        .or_else(|| match e {
            Expr::CompoundAssign { target, .. } => super::assign_lower::variable_name(target),
            _ => None,
        })
}

/// `EXPR .= meth` where `EXPR` is itself an assignment writing to `assign_name`
/// (`($x = 5).=uc`, or the left half of a chained `$s .= uc .= flip`): run the
/// inner assignment, then read the variable back and assign the method result
/// to it, so the chain keeps mutating the same lvalue.
fn chained_assign_writeback(
    target: Expr,
    assign_name: String,
    method_call_fn: &impl Fn(Expr) -> Expr,
) -> Expr {
    let var_expr = if let Some(rest) = assign_name.strip_prefix('@') {
        Expr::ArrayVar(rest.to_string())
    } else if let Some(rest) = assign_name.strip_prefix('%') {
        Expr::HashVar(rest.to_string())
    } else {
        Expr::Var(assign_name.clone())
    };
    let method_result = method_call_fn(var_expr);
    Expr::desugar_block(vec![
        Stmt::Expr(target),
        Stmt::Expr(dot_assign_to_name(assign_name, method_result)),
    ])
}

/// The `.=` expansion for a simple-variable lvalue, tagged with its
/// read-modify-write origin.
///
/// `$x .= meth` runs as the ordinary assignment `$x = $x.meth`, but it is *not*
/// one: raku evaluates the lvalue once as a container and stores into it. The
/// distinction is invisible in the expansion and decides whether
/// `$.attr .= meth` lives (writing the itemized throwaway a non-`rw` scalar
/// accessor returns) or dies like the hand-written `$.attr = $.attr.meth`, so
/// every `.=` lowering keeps the marker. See
/// [`super::compound::expansion::dotty_assign_marker`].
pub fn dot_assign_to_name(name: String, method_call: Expr) -> Expr {
    let target = dot_assign_target(&name);
    let expanded = Expr::AssignExpr {
        name,
        expr: Box::new(method_call.clone()),
        is_bind: false,
    };
    super::compound::expansion::dotty_assign_marker(target, method_call, expanded)
}

/// `call`, a `.=` method call written over one invocant, applied to
/// `invocant` instead.
// Cost: O(n), n = size of the call.
pub fn retarget_dotty_call(call: &Expr, invocant: Expr) -> Expr {
    let mut call = call.clone();
    if let Expr::MethodCall { target, .. }
    | Expr::DynamicMethodCall { target, .. }
    | Expr::HyperMethodCall { target, .. } = &mut call
    {
        **target = invocant;
    }
    call
}

/// The variable an `AssignExpr`-convention name (`x`, `@a`, `%h`, a term key)
/// spells as an expression.
// Cost: O(|name|).
pub fn dot_assign_target(name: &str) -> Expr {
    if let Some(rest) = name.strip_prefix('@') {
        Expr::ArrayVar(rest.to_string())
    } else if let Some(rest) = name.strip_prefix('%') {
        Expr::HashVar(rest.to_string())
    } else if let Some(term) = crate::term_names::term_spelling(name) {
        Expr::BareWord(term.to_string())
    } else {
        Expr::Var(name.to_string())
    }
}

/// Wrap a `.=` method call result in the appropriate assignment expression:
/// [`dot_assign_to_name`]'s marked `AssignExpr` for a simple variable, an
/// `IndexAssign` in a block for an element, the method call as-is for a
/// non-lvalue target. Every shape carries the source-level `.=` marker
/// ([`super::compound::expansion::dotty_assign_marker`]). `is_term` is the
/// caller's notion of which barewords name a sigilless term: the parser asks
/// its scopes, the RakuAST lowering asks the declarations its unit carries.
// Cost: O(n), n = size of the target and the method call (both are cloned).
pub fn wrap_dot_assign_with_terms(
    target: Expr,
    method_call_fn: impl Fn(Expr) -> Expr,
    is_term: &dyn Fn(&str) -> bool,
) -> Expr {
    let source = target.clone();
    let method_call = method_call_fn(source.clone());
    // `l()[0] .= m`: the call runs once for the read and the store.
    let expanded = match crate::ast::call_result::hoist_call_root(target.peel_parens().clone()) {
        Ok((decl, element)) => {
            let mut expanded = expand_dot_assign(element, &method_call_fn, is_term);
            if let Expr::DoBlock { body, .. } = &mut expanded {
                body.insert(0, decl);
            }
            expanded
        }
        Err(_) => expand_dot_assign(target, &method_call_fn, is_term),
    };
    // The simple-variable expansion already carries the marker.
    if super::compound::expansion::is_dotty_assign(&expanded) {
        return expanded;
    }
    super::compound::expansion::dotty_assign_marker(source, method_call, expanded)
}

/// The store of `target .= method`, whatever shape `target` has.
// Cost: O(n), n = size of the target and the method call (both are cloned).
// ast-walkers: allow -- a lowering: the arms of a conditional target each get a store
fn expand_dot_assign(
    target: Expr,
    method_call_fn: &impl Fn(Expr) -> Expr,
    is_term: &dyn Fn(&str) -> bool,
) -> Expr {
    // Unwrap Grouped and identity `.self` calls to get at the lvalue. `.self`
    // returns its invocant unchanged, so `(X.self).=meth` is exactly `X.=meth`
    // (the assignment writes back through `X`).
    let mut target = target;
    let target = loop {
        let is_self_call = matches!(
            &target,
            Expr::MethodCall { name, args, modifier: None, .. }
                if name.resolve() == "self" && args.is_empty()
        );
        target = match target {
            Expr::Grouped(inner) => *inner,
            Expr::MethodCall { target: inner, .. } if is_self_call => *inner,
            other => break other,
        };
    };
    // A previous `.=` (or other compound) step whose expansion is not a simple
    // variable write: continue from the expansion, which is what the chain
    // keeps mutating (`@a[i] .= m1 .= m2`).
    let target = match target {
        Expr::CompoundAssign { .. } if lvalue_assign_name(&target).is_some() => target,
        Expr::CompoundAssign { expanded, .. } => *expanded,
        other => other,
    };
    // `(temp $x) .= m`: save, then assign to what was saved.
    let target = match super::assign_target::temporized_lvalue(target) {
        Ok((mut body, lvalue)) => {
            body.push(Stmt::Expr(expand_dot_assign(
                lvalue,
                method_call_fn,
                is_term,
            )));
            return Expr::desugar_block(body);
        }
        Err(target) => target,
    };
    if crate::ast::call_result::is_container_call(&target) {
        return dot_assign_to_call(target, method_call_fn);
    }
    match &target {
        // `(C ?? $x !! $y) .= m` stores through the arm that was chosen.
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
        } => Expr::Ternary {
            cond: cond.clone(),
            then_expr: Box::new(expand_dot_assign(
                (**then_expr).clone(),
                method_call_fn,
                is_term,
            )),
            else_expr: Box::new(expand_dot_assign(
                (**else_expr).clone(),
                method_call_fn,
                is_term,
            )),
        },
        // NOTE: an *expression*-position `$_ .= meth` keeps the plain `AssignExpr`
        // form (so a chain-retarget can redirect the implied `$_`). The whole-
        // container topic write-through (`given @a { $_ .= uc }`) is a *statement*
        // and is handled via `Expr::TopicDotAssign` in the statement
        // assign parser instead.
        Expr::Var(name) => {
            let name = name.clone();
            dot_assign_to_name(name, method_call_fn(target))
        }
        Expr::ArrayVar(name) => {
            let name = format!("@{}", name);
            dot_assign_to_name(name, method_call_fn(target))
        }
        Expr::HashVar(name) => {
            let name = format!("%{}", name);
            dot_assign_to_name(name, method_call_fn(target))
        }
        // A sigilless term (`my \foo`): its assignments are named by its
        // term key, the same one `foo += 1` writes back to (#9551,
        // ADR-12441).
        Expr::BareWord(name) if is_term(name) => {
            let name = crate::term_names::bareword_target_key(name);
            dot_assign_to_name(name, method_call_fn(target))
        }
        Expr::Index {
            target: idx_target,
            index,
            is_positional,
            spelling,
            ..
        } => {
            use std::sync::atomic::Ordering;
            let mut idx_target = idx_target.clone();
            let mut body = super::compound::hoist_inner_subscripts(&mut idx_target, index);
            let tmp_idx = format!(
                "__mutsu_idx_{}",
                super::compound::TMP_INDEX_COUNTER.fetch_add(1, Ordering::Relaxed)
            );
            let tmp_idx_expr = Expr::Var(tmp_idx.clone());
            let lhs_expr = Expr::Index {
                target: idx_target.clone(),
                index: Box::new(tmp_idx_expr.clone()),
                is_positional: *is_positional,
                spelling: Default::default(),
            };
            let assigned_value = method_call_fn(lhs_expr);
            body.push(super::compound::subscript_declaration(
                tmp_idx,
                super::compound::settled_subscript(&idx_target, (**index).clone(), *is_positional),
            ));
            body.push(Stmt::Expr(Expr::IndexAssign {
                target: idx_target.clone(),
                index: Box::new(tmp_idx_expr),
                value: Box::new(assigned_value),
                is_positional: *is_positional,
                spelling: *spelling,
            }));
            Expr::desugar_block(body)
        }
        // `@a[0;1] .= m`, the same for a multi-dimensional subscript.
        Expr::MultiDimIndex {
            target: idx_target,
            dimensions,
            is_positional,
        } => {
            let (mut body, dimensions) = super::compound::hoist_dimensions(dimensions.clone());
            let assigned_value = method_call_fn(Expr::MultiDimIndex {
                target: idx_target.clone(),
                dimensions: dimensions.clone(),
                is_positional: *is_positional,
            });
            body.push(Stmt::Expr(Expr::MultiDimIndexAssign {
                target: idx_target.clone(),
                dimensions,
                value: Box::new(assigned_value),
                is_positional: *is_positional,
            }));
            Expr::desugar_block(body)
        }
        // ($var = expr).=method => evaluate the assignment, then $var = $var.method
        Expr::AssignExpr { name, .. } => {
            let assign_name = name.clone();
            chained_assign_writeback(target, assign_name, method_call_fn)
        }
        // The same, for a compound-assignment marker on the left: a chained
        // `.=` (`$s .= uc .= flip`) now arrives as the previous step's `.=`
        // marker, and `($x += 2).=uc` as a `+=` one.
        Expr::CompoundAssign { .. } if let Some(assign_name) = lvalue_assign_name(&target) => {
            chained_assign_writeback(target, assign_name, method_call_fn)
        }
        // An inline declaration target (`(my Int $x .= new).= new: 42`) parses to
        // `DoStmt(VarDecl)`. Run the declaration (which declares and initializes the
        // variable), then assign the method result back to the just-declared
        // variable so the outer `.=` writes through, mirroring the AssignExpr case.
        // `(my $x += 1).=succ` and `(my $y := $x).=succ` declare first in the
        // same way.
        Expr::DoStmt(stmt)
            if let Some(decl_name) = crate::ast::decl_target_var_name(
                crate::ast::decl_compound_assign::declared(stmt).unwrap_or(stmt),
            ) =>
        {
            chained_assign_writeback(target, decl_name, method_call_fn)
        }
        // A chained `.=` on an index lvalue (`@a[i] .= m1 .= m2`). The first `.=`
        // already lowered `@a[i] .= m1` to `do { my idx = i; @a[idx] = @a[idx].m1 }`
        // (an `IndexAssign` tail), which `lvalue_assign_name` does not recognize.
        // Re-read `@a[idx]` (now holding m1's result, via the already-declared `idx`
        // temp), apply this method, and write it back to the same element so the
        // chain keeps mutating `@a[i]` rather than a detached copy.
        Expr::DoBlock { body, origin, .. }
            if matches!(body.last(), Some(Stmt::Expr(Expr::IndexAssign { .. }))) =>
        {
            let (idx_target, index, is_positional) = match body.last() {
                Some(Stmt::Expr(Expr::IndexAssign {
                    target,
                    index,
                    is_positional,
                    ..
                })) => (target.clone(), index.clone(), *is_positional),
                _ => unreachable!(),
            };
            let read_expr = Expr::Index {
                target: idx_target.clone(),
                index: index.clone(),
                is_positional,
                spelling: Default::default(),
            };
            let new_value = method_call_fn(read_expr);
            let mut new_body = body.clone();
            new_body.push(Stmt::Expr(Expr::IndexAssign {
                target: idx_target,
                index,
                value: Box::new(new_value),
                is_positional,
                spelling: Default::default(),
            }));
            // A rewrap of the node that came in: appending the writeback does
            // not change whether it was a block, so carry its origin over.
            Expr::DoBlock {
                body: new_body,
                label: None,
                origin: *origin,
            }
        }
        // A `do { … }` block whose value is an lvalue (`do { …; ($x .= new) }.= new`)
        // writes the outer `.=` result back to that lvalue. Run the block once (its
        // side effects included), then assign `$x = $x.method`.
        Expr::DoBlock { body, .. }
            if let Some(Stmt::Expr(e)) =
                crate::ast::last_value_stmt(body, crate::ast::TailSkip::Markers)
                && let Some(assign_name) = lvalue_assign_name(e) =>
        {
            chained_assign_writeback(target, assign_name, method_call_fn)
        }
        // A parenthesized list of lvalues (`($x, $y) .= reverse`) applies the
        // method to the WHOLE list and assigns the result back element-wise
        // (`($x, $y) = ($x, $y).reverse`), not per-element.
        Expr::ArrayLiteral(_) => {
            let lhs = target.clone();
            let value = method_call_fn(target);
            crate::rakuast::callable_lvalue_assign_expr(lhs, Vec::new(), value)
        }
        // A non-lvalue target (`(1 + 2).=meth`). In Raku
        // `X.=meth` is `X = X.meth`; when X (evaluated once) provides a `STORE`
        // method it is a custom container, so this becomes `X.STORE(X.meth)` and
        // the expression value is the container X itself (not STORE's return). An
        // object without STORE keeps mutsu's historical plain-method-call value
        // (Raku errors with "Cannot modify an immutable ..." there, but that path
        // is untested and the lax form is relied on elsewhere). Bind the target to
        // a temp so it is evaluated exactly once, then branch at runtime on
        // `__mutsu_custom_store` (a user `STORE`, not a built-in one):
        //   do { my $t = TARGET;
        //        __mutsu_custom_store($t) ?? do { $t.STORE($t.meth); $t } !! $t.meth }
        _ => {
            use std::sync::atomic::Ordering;
            let tmp = format!(
                "__mutsu_dotassign_{}",
                super::compound::TMP_INDEX_COUNTER.fetch_add(1, Ordering::Relaxed)
            );
            let tmp_var = Expr::Var(tmp.clone());
            // `method_call_fn` is `FnOnce`; call it once against the temp and clone
            // the resulting `$t.meth(args)` for both the STORE argument and the
            // no-STORE fallback (both branches share the same target `$t`).
            let meth_result = method_call_fn(tmp_var.clone());
            let can_store = custom_store_check(tmp_var.clone());
            let store_call = Expr::MethodCall {
                target: Box::new(tmp_var.clone()),
                name: Symbol::intern("STORE"),
                args: vec![meth_result.clone()],
                modifier: None,
                quoted: false,
                sugar: false,
            };
            let then_expr =
                Expr::desugar_block(vec![Stmt::Expr(store_call), Stmt::Expr(tmp_var.clone())]);
            // A literal is no container: `"ab".=uc` computes the method and
            // then fails the store with rakudo's `X::Assignment::RO` naming
            // the value ("Cannot modify an immutable Str (ab)"), as
            // `"ab" = 1` does (#18986).
            let meth_result = if matches!(target, Expr::Literal(_)) {
                Expr::desugar_block(vec![
                    Stmt::Expr(meth_result),
                    Stmt::Expr(Expr::Call {
                        name: Symbol::intern("__mutsu_assignment_ro"),
                        args: vec![tmp_var],
                        listop: false,
                    }),
                ])
            } else {
                meth_result
            };
            let ternary = Expr::Ternary {
                cond: Box::new(can_store),
                then_expr: Box::new(then_expr),
                else_expr: Box::new(meth_result),
            };
            Expr::desugar_block(vec![
                Stmt::VarDecl {
                    marks: Default::default(),
                    anonymous: false,
                    name: tmp,
                    expr: target,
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
                Stmt::Expr(ternary),
            ])
        }
    }
}

/// `call .= meth`: the call may return a container (an `is rw` routine or
/// accessor). It runs once, its result is bound to a temporary, and the method's
/// result is stored through that (`f() = f().uc` with one evaluation, #19024). A
/// container with a `STORE` of its own is stored to by calling it:
///
/// ```text
/// do { my $t := CALL;
///      __mutsu_custom_store($t) ?? do { $t.STORE($t.meth); $t } !! ($t = $t.meth) }
/// ```
// Cost: O(n), n = size of the method call (it is cloned).
fn dot_assign_to_call(call: Expr, method_call_fn: &impl Fn(Expr) -> Expr) -> Expr {
    let (mut body, result) = crate::ast::call_result::bind_call(call);
    let Expr::Var(name) = &result else {
        unreachable!("a call's result is bound to a variable");
    };
    let changed = method_call_fn(result.clone());
    let store = Expr::MethodCall {
        target: Box::new(result.clone()),
        name: Symbol::intern("STORE"),
        args: vec![changed.clone()],
        modifier: None,
        quoted: false,
        sugar: false,
    };
    let assign = Expr::AssignExpr {
        name: name.clone(),
        expr: Box::new(changed),
        is_bind: false,
    };
    body.push(Stmt::Expr(Expr::Ternary {
        cond: Box::new(custom_store_check(result.clone())),
        then_expr: Box::new(Expr::desugar_block(vec![
            Stmt::Expr(store),
            Stmt::Expr(result),
        ])),
        else_expr: Box::new(assign),
    }));
    Expr::desugar_block(body)
}

/// The statement `.=` on the topic (`$_ .= meth`, `.= meth`), tagged with its
/// source-level shape. It is an [`Expr::TopicDotAssign`]
/// (compiled to `TopicDotAssign`) so it can reassign a read-only
/// whole-container topic (`given @a { .=uc }`, writing through to `@a`) while a
/// plain `$_ = ...` keeps throwing X::Assignment::RO.
pub fn topic_dot_assign(method_call: Expr) -> Expr {
    let expanded = Expr::TopicDotAssign(Box::new(method_call.clone()));
    super::compound::expansion::dotty_assign_marker(
        Expr::Var("_".to_string()),
        method_call,
        expanded,
    )
}

/// `__mutsu_custom_store(VALUE)`: whether `.=` stores through the value's own
/// `STORE` (a `Proxy`, or a user class or role declaring one) rather than
/// assigning (`runtime/builtins_dot_assign_store.rs`). A built-in container's
/// `STORE` does not count: `self.x .= Hash` on a `$` attribute rebinds it.
fn custom_store_check(value: Expr) -> Expr {
    Expr::Call {
        name: Symbol::intern("__mutsu_custom_store"),
        args: vec![value],
        listop: false,
    }
}
