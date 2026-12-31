//! The then-branch of `with COND [-> PARAM] { BODY }`: the topicalization and
//! parameter binds a `with` block expands into. `conditional_lower` is the one
//! caller.

use super::pointy_bind::{
    given_pointy_body, pointy_param_bind_decl, simple_pointy_bind, topicalize,
};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, GivenWithKind, ParamDef, Stmt};

/// The then-branch of `with COND [-> PARAM] { BODY }`: the topicalization and
/// parameter binds the parser expands the block into. `lower` calls it too, so
/// a hand-built `Statement::With` over a `PointyBlock` expands the same way.
// Cost: O(n), n = size of the body.
pub fn with_then_branch(
    cond_expr: &Expr,
    tmp_var: &Expr,
    param_name: &Option<String>,
    param_def: &Option<ParamDef>,
    body: Vec<Stmt>,
) -> Result<Vec<Stmt>, ParseFailure> {
    let cond_expr = cond_expr.clone();
    let tmp_var = tmp_var.clone();
    let param_name = param_name.clone();
    let param_def = param_def.clone();
    // The body uses $_ which was set in the condition block.
    // We still prepend topicalize(&tmp_var) as a no-op marker so that
    // $_ is visible in the body scope (but it's already set by the condition).
    // If the topic source is a literal value, wrap $_ in a Mixin marked as
    // read-only so that mutating ops like tr/// throw X::Assignment::RO.
    // Encoding the read-only flag in the value itself avoids leaking marker
    // variables across exception boundaries.
    // When the topic is a plain variable and there is no pointy parameter, run
    // the body under a `given` so `$_` aliases that variable (matching `given`'s
    // semantics). This lets in-place mutations through `$_` (e.g. `.=uc`,
    // `$_ = ...`) write back to the original container, while `$_` stays writable
    // exactly as in `given`. The `.defined` condition is still evaluated
    // separately via `$tmp`. Container variables (`@a` / `%h`) also alias their
    // container topic through `given`, so `with @a { .push }` propagates the
    // mutation back to `@a` (the `given` opcode treats `@`/`%` topics as
    // read-only-for-reassign but writes container mutations back to the source).
    // A container *element* subscript on a simple variable (`with %h<k>` /
    // `with @a[i]`) is an lvalue: routing it through `given` makes the `given`
    // element-source writeback propagate both `$_ = ...` and `.push` back to the
    // element (the element topic is rw, unlike a whole-container topic).
    let topic_is_element_lvalue = matches!(
        &cond_expr,
        Expr::Index { target, .. }
            if matches!(
                target.as_ref(),
                Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_)
            )
    );
    // A scalar declaration (`with my $y = 3`, `with (my $y = 3)`) is an
    // lvalue too: the condition declares and initializes `$y` once, and the
    // topic aliases the declared variable, as `given my $y = 3` does (#20093).
    let declared_scalar = declared_scalar_name(&cond_expr);
    // A short-circuit choice over variables and literals (`with $b // 2`)
    // yields the variable it chose, container and all; reading it again for
    // the `given` topic is unobservable, so it topicalizes like a plain
    // variable (#20102).
    let pure_choice = is_pure_choice(&cond_expr);
    let cond_is_lvalue = matches!(
        &cond_expr,
        Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_)
    ) || topic_is_element_lvalue
        || declared_scalar.is_some()
        || pure_choice;
    // A container/scalar pointy parameter on an lvalue condition is routed
    // through `given` so it shares `given`'s topic semantics: a plain `-> @p`
    // aliases the source (writeback of `@p.push` / `@p[0]=v`), while `-> @p is
    // copy` becomes a flattened fresh copy (see `pointy_topic_bind`). Exclude
    // sub-signatures, callables, and attributive (`$!x`/`$.x`) params — those keep the copy-style VarDecl binding below.
    let pointy_routes_through_given = param_def
        .as_ref()
        .map(|pd| {
            pd.sub_signature.is_none()
                && !pd.name.is_empty()
                && !pd.name.starts_with('&')
                && !pd.name.starts_with('!')
                && !pd.name.starts_with('.')
        })
        .unwrap_or(false);
    // An explicit `-> $_` pointy parameter names the TOPIC. Binding it as an
    // ordinary lexical (`my $_ = $tmp`) writes the enclosing scope's topic slot
    // and leaves the value behind after the block, so it is routed through
    // `given` instead — the same fresh-topic-scope treatment the parameterless
    // form already gets, and the same fix as `if COND -> $_` in
    // `conditionals.rs`. Sub-signature / sigilless / attributive params keep
    // their own binding.
    let pointy_is_topic = param_name
        .as_deref()
        .is_some_and(|p| p.trim_start_matches('$') == "_")
        && param_def
            .as_ref()
            .is_none_or(|pd| !pd.sigilless && pd.sub_signature.is_none());
    // A plain `-> $_` holds the condition's value as one item (#24172).
    let topic_is_item = pointy_is_topic
        && param_def
            .as_ref()
            .is_none_or(super::pointy_bind::holds_one_item);
    let as_topic_param = |topic: Expr| match topic_is_item {
        true => Expr::Itemize(Box::new(topic)),
        false => topic,
    };
    let use_given_alias = cond_is_lvalue && (param_name.is_none() || pointy_routes_through_given);
    // A pointy parameter over any other condition (`without Nil -> $s`,
    // `with foo() -> $x`) binds the once-evaluated condition the way the
    // `else -> $y` branch does: through `given $tmp`, as a readonly bound
    // parameter. An assigning declaration turned an undefined `Nil` into
    // `Any` and left the parameter writable (#18390).
    let pointy_via_tmp_given = !cond_is_lvalue && pointy_routes_through_given && !pointy_is_topic;
    // A non-lvalue, non-literal topic (`with foo()`) with no pointy parameter is
    // run under `given $tmp` (the once-evaluated condition value), so `$_` is
    // properly scoped: it is saved/restored around the body and the enclosing
    // `given`/`with`'s topic-source writeback is suspended for the inner body.
    // Without this, the flat `$_ = $tmp` topicalization runs in the outer scope
    // and leaks back into the outer topic source — e.g. nested
    // `with $x { with foo() { } }` clobbered `$x` with `foo()`'s value.
    let is_literal_topic = matches!(&cond_expr, Expr::Literal(_));
    let route_through_given_tmp = !cond_is_lvalue && !is_literal_topic && param_name.is_none();
    // A literal topic (`with 5 { }`) runs under `given <literal>`: that yields a
    // fresh read-only `$_` topic scope (matching `given`'s immutable-literal
    // semantics) and, crucially, establishes the topic via the `given` opcode
    // rather than a plain `$_ = <literal>` assignment — so it nests correctly
    // inside a `for ^N { }`, whose `$_` readonly mark would otherwise make that
    // assignment throw X::Assignment::RO.
    let route_literal_through_given = is_literal_topic && param_name.is_none();
    // Topicalize `$_` for the body. For a non-literal, non-`given` topic reuse the
    // `$tmp` holding the (once-evaluated) condition value.
    let topic_assign = topicalize(&tmp_var);
    // A block with an explicit signature does not bind `$_`: `with 1 -> $a { $_ }` leaves
    // the outer topic alone, exactly as `for 1 -> $b { $_ }` does. Only the parameterless
    // form topicalizes.
    let mut with_body = if use_given_alias || route_literal_through_given || param_name.is_some() {
        Vec::new()
    } else {
        vec![topic_assign]
    };
    // If a named parameter was given (-> $param), also assign it. A
    // container/scalar pointy param is handled by the `given` routing below
    // (it prepends the alias/copy bind to the given body), so skip the VarDecl
    // here for those.
    if let Some(ref pname) = param_name
        && !(use_given_alias && pointy_routes_through_given)
        && !pointy_via_tmp_given
        && !pointy_is_topic
    {
        // Attributive parameter (`-> $!foo` / `-> $.foo`): bind the value to
        // self's attribute via an attribute assignment. This must be checked
        // first (an attributive param never has a sub-signature), and it must be
        // an Assign (not a VarDecl) so it writes through to the attribute even
        // when the body runs inside a nested `given` topic scope.
        if pname.starts_with('!') || pname.starts_with('.') {
            let attr_name = &pname[1..];
            with_body.push(Stmt::Assign {
                name: format!("!{}", attr_name),
                expr: tmp_var.clone(),
                op: crate::ast::AssignOp::Assign,
                target_is_sigilless: false,
            });
        } else if let Some(ref pdef) = param_def {
            if super::for_capture::is_capture(pdef) {
                with_body.extend(super::for_capture::capture_binds(pdef, tmp_var.clone()));
            } else if let Some(ref sub_params) = pdef.sub_signature {
                // A destructuring parameter unpacks the condition value into the
                // sub-signature's lexicals. The unpack is the shared lowering
                // `for` and `given` use; the copy that used to live here called a
                // method named after the sub-parameter *with its sigil attached*
                // (`$obj.@list`), and knew nothing of hash fallback, `|`
                // captures, renames or defaults.
                let unpack_target =
                    crate::param_destructure::decl_stmt(pname.clone(), tmp_var.clone());
                // An aggregate-sigil pattern (`-> % (:$k is rw)`) BINDS the value,
                // so its elements alias the source rather than a copy.
                with_body.push(if pname.starts_with(['@', '%']) {
                    crate::ast::var_marks::bound_decl_group(unpack_target)
                } else {
                    unpack_target
                });
                crate::param_destructure::destructure_declaring(pname, sub_params, &mut with_body);
            } else {
                // Simple parameter with possible traits from parse_for_params
                with_body.push(pointy_param_bind_decl(pdef, &tmp_var));
            }
        } else {
            with_body.push(simple_pointy_bind(pname, &tmp_var, false));
        }
    }
    // Tag the scaffold `given` so the RakuAST view can tell it from a
    // source-level one. A pointy body prepends its own binding to the same
    // `given`, a shape raku spells as a `PointyBlock` rather than an
    // implicit-topic `Block`, so it gets the distinct tag that makes the
    // view report the boundary instead of swallowing the parameter.
    let block_topic = Some(if param_name.is_none() {
        GivenWithKind::BlockTopic
    } else {
        GivenWithKind::BlockTopicPointy
    });
    if use_given_alias {
        let mut given_body = body;
        // For a container/scalar pointy param, prepend the alias/copy bind
        // (`@p := $_` for aliasing, `@p = $_.list` for `is copy`) so the `given`
        // mechanism handles topic-source writeback (alias) or a flattened fresh
        // copy (matching `given @a -> @p`).
        // `-> $_` is bound too, so that a plain one is read-only.
        if pointy_routes_through_given && let Some(ref pd) = param_def {
            let may_be_junction = !matches!(&cond_expr, Expr::ArrayVar(_) | Expr::HashVar(_));
            given_body = given_pointy_body(pd.clone(), given_body, may_be_junction);
        }
        let given_topic = if topic_is_element_lvalue {
            tmp_var.clone()
        } else if let Some(name) = &declared_scalar {
            // The declaration already ran in the condition; read the variable
            // it declared rather than running it a second time.
            Expr::Var(name.clone())
        } else {
            cond_expr.clone()
        };
        let given_topic = as_topic_param(given_topic);
        with_body = vec![Stmt::Given {
            // Plain variables can be topicalized directly, preserving their
            // source container. An element subscript uses the hidden temp;
            // its already-evaluated source is tagged while compiling the
            // condition so the body still writes back without re-running an
            // effectful index expression.
            topic: given_topic,
            body: given_body,
            is_statement_modifier: false,
            with_kind: block_topic,
        }];
    } else if pointy_via_tmp_given && let Some(ref pd) = param_def {
        let given_body = given_pointy_body(pd.clone(), body, true);
        // A `$` parameter holds the value as an item, as a signature's
        // scalar parameter does (`with (1, 2) -> $s` binds a Scalar).
        let topic = if !pd.sigilless && !pd.name.starts_with(['@', '%', '&']) {
            Expr::Itemize(Box::new(tmp_var.clone()))
        } else {
            tmp_var.clone()
        };
        with_body = vec![Stmt::Given {
            topic,
            body: given_body,
            is_statement_modifier: false,
            with_kind: block_topic,
        }];
    } else if route_through_given_tmp || pointy_is_topic {
        let body = match param_def {
            Some(ref pd) if pointy_is_topic => given_pointy_body(pd.clone(), body, true),
            _ => body,
        };
        with_body = vec![Stmt::Given {
            topic: as_topic_param(tmp_var.clone()),
            body,
            is_statement_modifier: false,
            with_kind: block_topic,
        }];
    } else if route_literal_through_given {
        with_body = vec![Stmt::Given {
            topic: cond_expr.clone(),
            body,
            is_statement_modifier: false,
            with_kind: block_topic,
        }];
    } else {
        with_body.extend(body);
    }

    Ok(with_body)
}

/// Whether `cond` is a short-circuit choice (`//`, `||`, `&&`, their word
/// forms, `?? !!`) whose operands are all scalar variables or literals and
/// which can return a variable, so evaluating it a second time reads the same
/// operand and has no effect. A symbolic name (`$::($n)`) chooses a variable
/// too.
// Cost: O(d), d = the condition's grouping depth.
fn is_pure_choice(mut cond: &Expr) -> bool {
    use crate::token_kind::TokenKind;
    while let Expr::Grouped(inner) = cond {
        cond = inner;
    }
    let (operands, results): (Vec<&Expr>, [&Expr; 2]) = match cond {
        Expr::Binary {
            left,
            op:
                TokenKind::SlashSlash
                | TokenKind::OrOr
                | TokenKind::OrWord
                | TokenKind::AndAnd
                | TokenKind::AndWord,
            right,
            ..
        } => (
            vec![left.as_ref(), right.as_ref()],
            [left.as_ref(), right.as_ref()],
        ),
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
        } => (
            vec![cond.as_ref(), then_expr.as_ref(), else_expr.as_ref()],
            [then_expr.as_ref(), else_expr.as_ref()],
        ),
        cond => return is_repeatable_place(cond),
    };
    let place = |e: &Expr| pure_choice_var(e) || is_repeatable_place(e);
    results.iter().any(|e| place(e))
        && operands
            .into_iter()
            .all(|e| place(e) || matches!(peel_grouping(e), Expr::Literal(_)))
}

/// Whether `e` is a symbolic name (`$::($n)`), or an element of an `@` or `%`
/// variable (`@a[0]`, `%h{$k}`), spelled with plain variables and literals.
// Cost: O(d + |name|), d = the grouping depth.
fn is_repeatable_place(e: &Expr) -> bool {
    let plain = |e: &Expr| pure_choice_var(e) || matches!(peel_grouping(e), Expr::Literal(_));
    match peel_grouping(e) {
        Expr::SymbolicDeref { sigil, expr } => sigil == "$" && plain(expr),
        Expr::Index { target, index, .. } => {
            matches!(target.as_ref(), Expr::ArrayVar(_) | Expr::HashVar(_)) && plain(index)
        }
        _ => false,
    }
}

/// `e` without its grouping parentheses.
// Cost: O(d), d = the grouping depth.
fn peel_grouping(mut e: &Expr) -> &Expr {
    while let Expr::Grouped(inner) = e {
        e = inner;
    }
    e
}

/// Whether `e` is a plain `$x` lexical a choice may return and alias.
// Cost: O(d + |name|), d = the grouping depth.
fn pure_choice_var(e: &Expr) -> bool {
    matches!(
        peel_grouping(e),
        Expr::Var(name)
            if !name.is_empty()
                && name != "_"
                && !name.starts_with(['!', '.', '*', '?', '^', '=', '\\'])
                && !crate::qualified::is_qualified_str(name)
                && !crate::with_desugar::is_tmp_name(name)
    )
}

/// The name of the plain scalar a `with` condition declares
/// (`my $y = 3`, optionally parenthesized), or `None` for any other condition.
// Cost: O(d), d = the condition's grouping depth.
fn declared_scalar_name(mut cond: &Expr) -> Option<String> {
    while let Expr::Grouped(inner) = cond {
        cond = inner;
    }
    let Expr::DoStmt(stmt) = cond else {
        return None;
    };
    match stmt.as_ref() {
        Stmt::VarDecl {
            name,
            anonymous: false,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            constant: None,
            bind: None,
            ..
        } if !name.is_empty()
            && !name.starts_with(['@', '%', '&', '\\', '!', '.', '*', '?'])
            && !crate::with_desugar::is_tmp_name(name) =>
        {
            Some(name.clone())
        }
        _ => None,
    }
}
