//! The branch lowering of `if` / `unless` / `else -> $x`: a pointy clause's
//! parameters bound to the tested value, an `elsif` / `orwith` chain folded into
//! nested `Stmt::If`s, and `unless` as an `if` over a negated condition.
//! `conditional_lower` is the one caller.

use super::pointy_bind::simple_pointy_bind;
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, ParamDef, ReadonlyKind, Stmt, WithBlockKind};
use crate::token_kind::TokenKind;
use std::sync::atomic::{AtomicUsize, Ordering};

static IF_BIND_TMP_COUNTER: AtomicUsize = AtomicUsize::new(0);

#[derive(Clone)]
pub struct IfChainClause {
    pub cond: Expr,
    pub then_branch: Vec<Stmt>,
    pub binding_var: Option<String>,
    /// `Some(WithBlockKind::Orwith)` for an `orwith` clause, which desugars
    /// into the same `.defined` conditional an `elsif` would but which raku
    /// models as its own `Statement::Orwith`. See `Stmt::If`'s `with_kind`.
    pub with_kind: Option<WithBlockKind>,
}

pub struct ElseClause {
    pub binding_params: Option<Vec<ParamDef>>,
    pub body: Vec<Stmt>,
}

/// Whether the branch `body` can bind its one parameter as a plain scalar of
/// the surrounding frame instead of through the real signature binder.
/// [`declared_param_branch`] keeps it read-only there.
// Cost: O(1).
pub(super) fn is_simple_if_binding(param: &ParamDef) -> bool {
    param.traits.is_empty()
        && param.shape_constraints.is_none()
        && !param.named
        && !param.slurpy
        && !param.double_slurpy
        // `+@a` (the single-argument rule) is a slurpy too: it must reach the
        // real signature binder rather than the simple `my @a := COND`
        // desugar, which cannot apply the one-arg rule.
        && !param.onearg
        && param.default.is_none()
        && !param.optional_marker
        && param.type_constraint.is_none()
        && param.sub_signature.is_none()
        && param.outer_sub_signature.is_none()
        && param.code_signature.is_none()
}

/// `body` with the plain parameter `param` declared in front from `source`,
/// and marked read-only if the body may write it.
// Cost: O(n), n = AST nodes of the body.
fn declared_param_branch(param: &ParamDef, source: &Expr, body: Vec<Stmt>) -> Vec<Stmt> {
    let mut branch = Vec::with_capacity(body.len() + 2);
    branch.push(simple_pointy_bind(&param.name, source, param.sigilless));
    if !param.sigilless && crate::ast::scalar_writes::writes_scalar(&body, &param.name) {
        let name = param.name.trim_start_matches('$').to_string();
        branch.push(Stmt::MarkReadonly(name, ReadonlyKind::Alias));
    }
    branch.extend(body);
    branch
}

/// The name prefix of the hidden scalar a pointy `if` whose signature is not
/// [`is_simple_if_binding`] binds its condition to; the then-branch passes it
/// to the real signature binder as an argument.
const IF_BIND_TMP_PREFIX: &str = "__mutsu_if_bind_";

/// The name prefix of the hidden scalar that is handed to a pointy `if`'s
/// real signature binder as its one argument. It extends
/// [`IF_BIND_TMP_PREFIX`], so [`is_if_bind_tmp`] holds for it too.
const IF_BIND_ARG_PREFIX: &str = "__mutsu_if_bind_arg_";

fn next_if_bind_tmp_name() -> String {
    let tmp_idx = IF_BIND_TMP_COUNTER.fetch_add(1, Ordering::Relaxed);
    format!("${IF_BIND_TMP_PREFIX}{tmp_idx}")
}

fn next_if_bind_arg_name() -> String {
    let tmp_idx = IF_BIND_TMP_COUNTER.fetch_add(1, Ordering::Relaxed);
    format!("${IF_BIND_ARG_PREFIX}{tmp_idx}")
}

/// Whether `name` (sigil-less) is the hidden condition scalar of
/// [`next_if_bind_tmp_name`]. It is a compiler temporary, not the
/// parameter: the signature binder it is handed to decides the parameter's
/// writability, so the temporary itself must stay a container.
// Cost: O(1).
pub fn is_if_bind_tmp(name: &str) -> bool {
    name.starts_with(IF_BIND_TMP_PREFIX)
}

/// Whether `name` (sigil-less) is the hidden scalar passed to a pointy `if`'s
/// signature binder ([`next_if_bind_arg_name`]). It is BOUND to the condition
/// (`:=`), not assigned, so an `is rw` parameter binds the condition's own
/// container (#20932), and a condition that is a bare value stays one: the
/// binder then refuses it for `is rw`, as rakudo does.
// Cost: O(1).
pub fn is_if_bind_arg_tmp(name: &str) -> bool {
    name.starts_with(IF_BIND_ARG_PREFIX)
}

/// The expansion of `if COND -> PARAMS { BODY }`: the `binding_var` the
/// compiler binds the condition to, and the then-branch. `rakuast::lower`
/// calls it too, so a hand-built `Statement::If` over a `PointyBlock` expands
/// the same way.
// Cost: O(n), n = size of the body.
pub fn if_pointy_clause(
    param_defs: Vec<ParamDef>,
    then_branch: Vec<Stmt>,
) -> Result<(Option<String>, Vec<Stmt>), ParseFailure> {
    if param_defs.is_empty() {
        return Ok((None, then_branch));
    }
    Ok(expand_if_pointy(param_defs, then_branch))
}

fn expand_if_pointy(
    param_defs: Vec<ParamDef>,
    then_branch: Vec<Stmt>,
) -> (Option<String>, Vec<Stmt>) {
    // A term the branch assigns is the condition's own container, which the
    // signature binder below hands over.
    let assigned_term = |p: &ParamDef| {
        p.sigilless && crate::ast::scalar_writes::writes_scalar(&then_branch, &p.name)
    };
    if param_defs.len() == 1
        && is_simple_if_binding(&param_defs[0])
        && !assigned_term(&param_defs[0])
    {
        // A sigilless pointy (`if EXPR -> \r { }`) is marked with a leading
        // `\` so the compiler binds the value itself (no scalar itemization)
        // and resolves the name as a bare word — see
        // `Compiler::compile_if_binding_decl`.
        let p = &param_defs[0];
        if !p.sigilless && p.name.trim_start_matches('$') == "_" {
            // `if COND -> $_ { BODY }` binds a FRESH topic for the block, not an
            // ordinary lexical: declaring it as one (`my $_ = COND`) writes the
            // enclosing scope's topic slot and leaves the bound value behind
            // after the branch. Evaluate the condition once into a hidden temp
            // and topicalize the body through `given`, whose own topic opcodes
            // establish and restore the scope — the same reason the `orwith`
            // arm below lowers through `given`.
            let source_binding = next_if_bind_tmp_name();
            let source_expr = Expr::Var(source_binding.trim_start_matches('$').to_string());
            return (
                Some(source_binding),
                vec![Stmt::Given {
                    topic: source_expr,
                    body: then_branch,
                    is_statement_modifier: false,
                    with_kind: None,
                }],
            );
        }
        let name = if p.sigilless {
            format!("\\{}", p.name)
        } else {
            p.name.clone()
        };
        if !p.sigilless && crate::ast::scalar_writes::writes_scalar(&then_branch, &p.name) {
            // The branch declares the parameter itself, so the read-only mark
            // ends with the branch's own scope.
            let source_binding = next_if_bind_arg_name();
            let source = binding_var_read(&source_binding);
            let branch = declared_param_branch(p, &source, then_branch);
            return (Some(source_binding), branch);
        }
        return (Some(name), then_branch);
    }

    let source_binding = next_if_bind_arg_name();
    let source_expr = Expr::Var(source_binding.trim_start_matches('$').to_string());
    // The condition is ONE argument. `if (1, 2) -> $a, $b` is "expected 2
    // arguments but got 1" in rakudo, not a two-way bind -- the clause receives
    // the condition value itself, and it is the *signature* that decides what
    // to do with it. Slipping it (`|$tmp`) made a list condition bind several
    // parameters, which no source ever asked for.
    //
    // The slurpy spellings in `roast/S04-statements/if.t` all follow from this
    // one rule rather than needing their own: `*@a` flattens the single list
    // argument, `**@a` keeps it whole, `+@a` applies the one-argument rule to
    // it. `**@a` used to be special-cased here for exactly that reason.
    // Named parameters alone take no argument (`if 1 -> :$n { }`).
    let takes_positional = param_defs
        .iter()
        .any(|p| !p.named && !(p.name.starts_with('%') && (p.slurpy || p.double_slurpy)));
    let args = if !takes_positional {
        Vec::new()
    } else {
        vec![source_expr]
    };
    let call_expr = Expr::CallOn {
        target: Box::new(Expr::AnonSubParams {
            params: param_defs.iter().map(|p| p.name.clone()).collect(),
            param_defs,
            return_type: None,
            body: then_branch,
            is_rw: false,
            is_raw: false,
            custom_traits: Default::default(),
            is_whatever_code: false,
            declarator: crate::ast::RoutineDeclarator::PointyBlock,
        }),
        args,
    };
    (Some(source_binding), vec![Stmt::Expr(call_expr)])
}

fn ensure_last_clause_binding_var(clauses: &mut [IfChainClause]) -> Option<String> {
    let last_clause = clauses.last_mut()?;
    Some(if let Some(existing) = &last_clause.binding_var {
        existing.clone()
    } else {
        // Bound to the condition like the then-branch's own argument, so an
        // `else -> $y is rw` writes the condition's container (#20643).
        let generated = next_if_bind_arg_name();
        last_clause.binding_var = Some(generated.clone());
        generated
    })
}

/// Bind the last clause's condition to a hidden argument scalar when that
/// clause declared its own simple `-> $q`: the `else` is handed the
/// condition's container rather than `$q`'s copy of its value (#21208), and
/// does not name `$q`, which its own block does not see (#23436).
// Cost: O(n), n = statements of the clause's branch.
fn rebind_last_clause_to_condition(clauses: &mut [IfChainClause]) {
    if let Some(last_clause) = clauses.last_mut()
        && let Some(param) = last_clause.binding_var.as_deref()
        && let Some(hidden) = hide_if_param(param, &mut last_clause.then_branch)
    {
        last_clause.binding_var = Some(hidden);
    }
}

/// Declare the simple parameter `param` (as `binding_var` spells it) of an
/// `if` in its `then_branch`, from a hidden scalar whose name is the answer:
/// the `if` then binds that one, and an `else` sees an enclosing variable
/// called like the parameter. `None` when `param` is hidden already.
// Cost: O(n), n = statements of the branch.
pub fn hide_if_param(param: &str, then_branch: &mut Vec<Stmt>) -> Option<String> {
    let bare = param.trim_start_matches(['$', '\\']);
    if is_if_bind_tmp(bare) {
        return None;
    }
    let sigilless = param.starts_with('\\');
    let user_name = if sigilless { bare } else { param };
    let hidden = next_if_bind_arg_name();
    let bind = simple_pointy_bind(user_name, &binding_var_read(&hidden), sigilless);
    then_branch.insert(0, bind);
    Some(hidden)
}

/// Read the value the last clause's binding variable holds.
///
/// `binding_var` keeps the declaration's own spelling, and a sigilless
/// `if COND -> \\a { }` is recorded as `\\a` — so the `\\` has to come off before
/// the name is read, and the read itself is the bare word a sigilless binding
/// is spelled as. Stripping only `$` left `Expr::Var("\\a")`, a name nothing
/// declares, so `if 0 -> \\a { } else -> $x { }` handed the else clause Nil
/// instead of the condition value.
fn binding_var_read(source_binding: &str) -> Expr {
    match source_binding.strip_prefix('\\') {
        Some(bare) => Expr::BareWord(bare.to_string()),
        None => Expr::Var(source_binding.trim_start_matches('$').to_string()),
    }
}

fn lower_else_binding(
    source_binding: &str,
    else_clause: ElseClause,
) -> Result<Vec<Stmt>, ParseFailure> {
    Ok(expand_else_binding(source_binding, else_clause))
}

fn expand_else_binding(source_binding: &str, else_clause: ElseClause) -> Vec<Stmt> {
    let Some(param_defs) = else_clause.binding_params else {
        return else_clause.body;
    };
    if param_defs.is_empty() {
        return else_clause.body;
    }
    if param_defs.len() == 1 && is_simple_if_binding(&param_defs[0]) {
        if param_defs[0].name.trim_start_matches('$') == "_" && !param_defs[0].sigilless {
            // `else -> $_ { }` topicalizes through `given` for the same reason
            // as the then-branch form — see `lower_if_clause_binding`.
            return vec![Stmt::Given {
                topic: binding_var_read(source_binding),
                body: else_clause.body,
                is_statement_modifier: false,
                with_kind: None,
            }];
        }
        return declared_param_branch(
            &param_defs[0],
            &binding_var_read(source_binding),
            else_clause.body,
        );
    }

    let call_expr = Expr::CallOn {
        target: Box::new(Expr::AnonSubParams {
            params: param_defs.iter().map(|p| p.name.clone()).collect(),
            param_defs,
            return_type: None,
            body: else_clause.body,
            is_rw: false,
            is_raw: false,
            custom_traits: Default::default(),
            is_whatever_code: false,
            declarator: crate::ast::RoutineDeclarator::PointyBlock,
        }),
        // One argument, as in `lower_if_clause_binding` -- `else -> ...` shares
        // the rule.
        args: vec![binding_var_read(source_binding)],
    };
    vec![Stmt::Expr(call_expr)]
}

pub fn lower_if_chain(
    mut clauses: Vec<IfChainClause>,
    else_clause: Option<ElseClause>,
) -> Result<Stmt, ParseFailure> {
    let mut else_branch = if let Some(else_clause) = else_clause {
        let mut body = lower_else_clause(&mut clauses, else_clause)?;
        // An explicit `else {}` with an empty body should evaluate to Nil,
        // not be indistinguishable from a missing else clause.
        if body.is_empty() {
            body.push(Stmt::Expr(Expr::Literal(crate::ast::Literal::NIL)));
        }
        body
    } else {
        Vec::new()
    };

    while let Some(clause) = clauses.pop() {
        else_branch = vec![Stmt::If {
            cond: clause.cond,
            then_branch: clause.then_branch,
            else_branch,
            binding_var: clause.binding_var,
            is_statement_modifier: false,
            is_unless: false,
            with_kind: clause.with_kind,
        }];
    }

    else_branch
        .pop()
        .ok_or_else(|| ParseFailure::new("if chain must have at least one clause"))
}

fn lower_else_clause(
    clauses: &mut [IfChainClause],
    mut else_clause: ElseClause,
) -> Result<Vec<Stmt>, ParseFailure> {
    if else_clause.binding_params.is_none() {
        else_clause.binding_params = placeholder_param(&else_clause.body);
    }
    if else_clause.binding_params.is_none() {
        return Ok(else_clause.body);
    }
    rebind_last_clause_to_condition(clauses);
    let Some(source_binding) = ensure_last_clause_binding_var(clauses) else {
        return Ok(else_clause.body);
    };
    lower_else_binding(&source_binding, else_clause)
}

/// The signature `$^x` gives an `else` / `unless` block that has no other
/// positional placeholder: the block is called with the value that was tested,
/// as `-> $x` there is. With more placeholders the call dies, which the
/// compiler sees to.
// Cost: O(n), n = size of the block.
fn placeholder_param(body: &[Stmt]) -> Option<Vec<ParamDef>> {
    let placeholders = crate::ast::collect_placeholders_shallow(body);
    match placeholders.as_slice() {
        [name] if name.starts_with('^') => Some(vec![ParamDef::blank(name.clone())]),
        _ => None,
    }
}

/// Expand the written unless clause through the same conditional binder.
// Cost: O(n), n = size of the signature and body.
pub fn unless_clause(
    cond: Expr,
    binding_params: Option<Vec<ParamDef>>,
    body: Vec<Stmt>,
) -> Result<Stmt, ParseFailure> {
    expand_unless_clause(cond, binding_params, body)
}

fn expand_unless_clause(
    cond: Expr,
    binding_params: Option<Vec<ParamDef>>,
    body: Vec<Stmt>,
) -> Result<Stmt, ParseFailure> {
    // `unless COND -> $x { BODY }` binds the condition's OWN value (rakudo:
    // `unless 0 -> $_ { $_.say }` prints `0`, not the negation). Lower it as
    // the *else* branch of an un-negated `if`, which is exactly the machinery
    // `if COND { } else -> $x { }` already uses to hand the else clause the
    // condition value — rather than negating the condition and binding that.
    if let Some(params) = binding_params.or_else(|| placeholder_param(&body)) {
        let clauses = vec![IfChainClause {
            cond,
            then_branch: Vec::new(),
            binding_var: None,
            with_kind: None,
        }];
        let else_clause = ElseClause {
            binding_params: Some(params),
            body,
        };
        return lower_if_chain(clauses, Some(else_clause));
    }
    Ok(Stmt::If {
        cond: Expr::Unary {
            op: TokenKind::Bang,
            expr: Box::new(cond),
            word: false,
        },
        then_branch: body,
        else_branch: Vec::new(),
        binding_var: None,
        is_statement_modifier: false,
        is_unless: true,
        with_kind: None,
    })
}
