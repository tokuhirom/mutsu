//! The one lowering of statement modifiers (ADR-10723 Stage 2): a
//! [`Modified`] statement the parser built, or one read off a hand-built
//! `Statement::Expression` with a `condition-modifier` / `loop-modifier`,
//! becomes the statement the compiler runs.
//!
//! This is the desugaring the parser used to do while it parsed: `S if C` as
//! an `If` flagged as a modifier, `unless` / `until` over a negated condition,
//! `S when M` inside a `given $_` that catches its `succeed`, `S with T` as a
//! once-topicalized `.defined` test, and `S for L` as a `For` whose body is
//! `S`. The condition modifier applies first: `S if C for L` loops over
//! `S if C`.

use super::placeholder_block::{plain_block, takes_value};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::parsed::{
    BlockParams, Conditional, ConditionalKind, Modified, ModifierKind, ParsedBlock,
    StatementModifier,
};
use crate::ast::{Expr, ForMode, GivenWithKind, ParamDef, RoutineDeclarator, SrcSpan, Stmt};
use crate::parser::{make_param, rw_block_param};
use crate::symbol::Symbol;

/// Lower a statement with its modifiers.
// Cost: O(n), n = size of the statement and its modifiers' operands.
pub fn lower(node: Modified) -> Result<Stmt, ParseFailure> {
    let Modified {
        stmt,
        condition,
        mut loop_,
        ..
    } = node;
    let mut stmt = *stmt;
    // `sub a() { } given 3`: the declaration is compile-time and happens
    // anyway; the modifier only governs evaluating the statement's (sunk)
    // value, so its operand still runs (#10257). A block-form phaser is the
    // same: it is installed, and runs, whatever the modifier says (#18148).
    // So are a package, an enum and a subset: `class D { } if 0` declares D.
    // The code of a package's body is what the modifier governs, though, and
    // `class C { ... } for 1, 2` runs it twice.
    if (is_compile_time_declaration(&stmt) && !body_runs_code(&stmt))
        || matches!(stmt, Stmt::Phaser { .. })
    {
        let value = lower(Modified {
            stmt: Box::new(Stmt::Expr(Expr::Literal(crate::ast::Literal::NIL))),
            condition,
            loop_,
            body: crate::ast::SrcSpan::NONE,
        })?;
        return Ok(Stmt::SyntheticBlock(vec![stmt, value]));
    }
    // A lexical one whose body stays under the modifier is still declared when
    // the modifier skips it: its shell registers here, as the shell of an
    // `our` one does with the unit's.
    if is_lexical_class(&stmt) && (condition.is_some() || loop_.is_some()) {
        let shell = Stmt::NestedTypeShells(vec![crate::ast::NestedTypeShell {
            homes: Vec::new(),
            ours: Vec::new(),
            body_types: Vec::new(),
            packages: Vec::new(),
            decl: stmt.clone(),
        }]);
        let run = lower(Modified {
            stmt: Box::new(Stmt::SyntheticBlock(vec![stmt])),
            condition,
            loop_,
            body: crate::ast::SrcSpan::NONE,
        })?;
        return Ok(Stmt::SyntheticBlock(vec![shell, run]));
    }
    // `has $.x for LIST`: an attribute is composed with its class, so the loop
    // cannot repeat it; the declaration stays and the modifiers only evaluate
    // their operands, over an empty statement.
    if is_attribute_declaration(&stmt) && loop_.is_some() {
        let value = lower(Modified {
            stmt: Box::new(Stmt::SyntheticBlock(Vec::new())),
            condition,
            loop_,
            body: crate::ast::SrcSpan::NONE,
        })?;
        return Ok(Stmt::SyntheticBlock(vec![stmt, value]));
    }
    if let Some(modifier) = condition {
        stmt = condition_modifier(modifier, stmt)?;
    }
    // `my $x = $_ given T` declares `$x` once, in the scope the statement
    // stands in; the modifier only repeats or topicalizes the assignment.
    if loop_.is_some()
        && let Some((declaration, assignment)) =
            super::decl_modifier_split::repeated_declaration(&stmt)?
        && let Some(modifier) = loop_.take()
    {
        let body = assignment.unwrap_or_else(|| Stmt::SyntheticBlock(vec![]));
        return Ok(crate::ast::modifier_decl_hoist::around_loop(
            [declaration],
            loop_modifier(modifier, body),
        ));
    }
    // A signature declaration that no modifier took is lowered whole.
    stmt = super::signature_expand::lower_pending(stmt)?;
    if let Some(modifier) = loop_ {
        // A `for` has its own split (`ast::modifier_decl_hoist`).
        if modifier.kind != ModifierKind::For {
            let declared = crate::parser::later_vars::split_group(&mut stmt);
            return Ok(crate::ast::modifier_decl_hoist::around_loop(
                declared,
                loop_modifier(modifier, stmt),
            ));
        }
        stmt = loop_modifier(modifier, stmt);
    }
    Ok(stmt)
}

/// Whether `stmt` declares something the compiler installs, which a statement
/// modifier cannot hold back.
// Cost: O(1).
pub fn is_compile_time_declaration(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::SubDecl { .. }
            | Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::EnumDecl { .. }
            | Stmt::SubsetDecl { .. }
    )
}

/// Whether `stmt` is a `my` class or role.
// Cost: O(1).
fn is_lexical_class(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::ClassDecl {
            is_lexical: true,
            ..
        } | Stmt::RoleDecl {
            is_lexical: true,
            ..
        }
    )
}

/// Whether `stmt` is a class or role whose body holds more than declarations.
// Cost: O(s), s = statements of the body.
fn body_runs_code(stmt: &Stmt) -> bool {
    let (Stmt::ClassDecl { body, .. } | Stmt::RoleDecl { body, .. }) = stmt else {
        return false;
    };
    body.iter().any(|member| {
        !(is_compile_time_declaration(member)
            || is_attribute_declaration(member)
            || matches!(
                member,
                Stmt::SetLine(..)
                    | Stmt::MethodDecl { .. }
                    | Stmt::ProtoDecl { .. }
                    | Stmt::TokenDecl { .. }
                    | Stmt::RuleDecl { .. }
                    | Stmt::ProtoToken { .. }
                    | Stmt::DoesDecl { .. }
                    | Stmt::TrustsDecl { .. }
                    | Stmt::Use { .. }
            ))
    })
}

/// Whether `stmt` is an attribute declaration: one alone, a list of them, or
/// one followed by the assignment of its compound initializer.
// Cost: O(1).
fn is_attribute_declaration(stmt: &Stmt) -> bool {
    matches!(stmt, Stmt::HasDecl { .. } | Stmt::AttributeDeclGroup(_))
}

/// `S if C`, `S unless C`, `S when M`, `S with T`, `S without T`.
// Cost: O(n), n = size of `stmt` and the operand.
fn condition_modifier(modifier: StatementModifier, stmt: Stmt) -> Result<Stmt, ParseFailure> {
    let StatementModifier { kind, expr, .. } = modifier;
    // An attribute is composed with its class, so a modifier cannot gate it:
    // the declaration stays and the modifier only evaluates its operand.
    // `has $.g //= EXPR if C` is the declaration and its assignment, which
    // stay in the one flat block.
    if is_attribute_declaration(&stmt)
        && let Some(kind) = declaration_modifier(kind)
    {
        return Ok(crate::ast::attribute_modifier::expand(stmt, expr, kind));
    }
    match kind {
        ModifierKind::If | ModifierKind::Unless => {
            let is_unless = kind == ModifierKind::Unless;
            let kind = if is_unless {
                ConditionalKind::Unless
            } else {
                ConditionalKind::If
            };
            let stmt = match pointy_block(stmt) {
                Ok(block) => return pointy_conditional(kind, expr, block),
                Err(stmt) => *stmt,
            };
            // A declaration takes effect unconditionally; only its
            // initializer is gated.
            if let Some(split) =
                super::decl_modifier_split::conditional_declaration(&stmt, &expr, is_unless)?
            {
                return Ok(split);
            }
            let stmt = super::signature_expand::lower_pending(stmt)?;
            Ok(Stmt::If {
                cond: negate_if(expr, is_unless),
                then_branch: vec![stmt],
                else_branch: Vec::new(),
                binding_var: None,
                is_statement_modifier: true,
                is_unless,
                with_kind: None,
            })
        }
        // `When` signals a match by raising `succeed`, which only an enclosing
        // topicalizer catches. Wrapping in a `given $_` gives it that catcher
        // without changing the topic, and composes with a following `given`
        // modifier, which re-topicalizes `$_` first.
        ModifierKind::When => {
            let body = match pointy_block(stmt) {
                // The value a `when` tests is the match, which is True here.
                Ok(block) => pointy_conditional(
                    ConditionalKind::If,
                    Expr::Literal(crate::ast::Literal::truth(true)),
                    block,
                )?,
                Err(stmt) => super::signature_expand::lower_pending(*stmt)?,
            };
            Ok(Stmt::Given {
                topic: Expr::Var("_".to_string()),
                body: vec![Stmt::When {
                    cond: expr,
                    body: vec![body],
                    is_statement_modifier: true,
                }],
                is_statement_modifier: true,
                with_kind: None,
            })
        }
        ModifierKind::With | ModifierKind::Without => {
            let is_without = kind == ModifierKind::Without;
            let kind = if is_without {
                ConditionalKind::Without
            } else {
                ConditionalKind::With
            };
            match pointy_block(stmt) {
                Ok(block) => pointy_conditional(kind, expr, block),
                Err(stmt) => with_modifier(is_without, expr, *stmt),
            }
        }
        _ => unreachable!("a loop modifier is not a condition modifier"),
    }
}

/// `S with T` is `given T { if .defined { S } }` (`!.defined` for `without`).
// Cost: O(n), n = size of `stmt` and the topic.
fn with_modifier(is_without: bool, topic: Expr, stmt: Stmt) -> Result<Stmt, ParseFailure> {
    let is_expression = matches!(stmt, Stmt::Expr(_));
    let defined = Expr::MethodCall {
        target: Box::new(Expr::Var("_".to_string())),
        name: Symbol::intern("defined"),
        args: Vec::new(),
        modifier: None,
        quoted: false,
        sugar: false,
    };
    let test = negate_if(defined, is_without);
    let with_kind = if is_without {
        GivenWithKind::Without
    } else {
        GivenWithKind::With
    };
    let if_stmt = |stmt| Stmt::If {
        cond: test,
        then_branch: vec![stmt],
        else_branch: Vec::new(),
        binding_var: None,
        is_statement_modifier: true,
        is_unless: false,
        with_kind: None,
    };
    // An expression statement keeps its value: the conditional is a `do`.
    if is_expression {
        let given = Stmt::Given {
            topic,
            body: vec![Stmt::Expr(Expr::DoStmt(Box::new(if_stmt(stmt))))],
            is_statement_modifier: true,
            with_kind: Some(with_kind),
        };
        return Ok(Stmt::Expr(Expr::DoStmt(Box::new(given))));
    }
    if let Some(expanded) =
        super::decl_modifier_split::topical_declaration(&stmt, &topic, is_without)?
    {
        return Ok(expanded);
    }
    let stmt = super::signature_expand::lower_pending(stmt)?;
    Ok(Stmt::Given {
        topic,
        body: vec![if_stmt(stmt)],
        is_statement_modifier: true,
        with_kind: Some(with_kind),
    })
}

/// `S for L`, `S while C`, `S until C`, `S given T`.
// Cost: O(n), n = size of `stmt` and the operand.
fn loop_modifier(modifier: StatementModifier, stmt: Stmt) -> Stmt {
    let StatementModifier { kind, expr, .. } = modifier;
    match kind {
        ModifierKind::For => for_modifier(expr, stmt),
        ModifierKind::While | ModifierKind::Until => {
            let is_until = kind == ModifierKind::Until;
            Stmt::While {
                cond: negate_if(expr, is_until),
                body: vec![while_body(stmt)],
                label: None,
                is_statement_modifier: true,
                is_until,
                is_bare_term: false,
            }
        }
        ModifierKind::Given => {
            let stmt = match stmt {
                Stmt::Block(body) if takes_value(&body) => {
                    return super::conditional_lower::given_block(expr, plain_block(body));
                }
                other => other,
            };
            Stmt::Given {
                topic: expr,
                body: vec![stmt],
                is_statement_modifier: true,
                with_kind: None,
            }
        }
        _ => unreachable!("a condition modifier is not a loop modifier"),
    }
}

/// The declaration modifier an attribute keeps for a condition modifier.
// Cost: O(1).
fn declaration_modifier(
    kind: ModifierKind,
) -> Option<crate::ast::decl_modifier::DeclarationModifier> {
    use crate::ast::decl_modifier::DeclarationModifier as D;
    Some(match kind {
        ModifierKind::If => D::If,
        ModifierKind::Unless => D::Unless,
        ModifierKind::With => D::With,
        ModifierKind::Without => D::Without,
        ModifierKind::When => D::When,
        _ => return None,
    })
}

/// `expr`, or `!expr` when `negate` is set.
// Cost: O(1).
fn negate_if(expr: Expr, negate: bool) -> Expr {
    if negate {
        expr.negated_condition()
    } else {
        expr
    }
}

/// A bare block to the left of `while`/`until` runs on each pass, and its value
/// is the pass's value, so it is a `do` block.
// Cost: O(1).
fn while_body(stmt: Stmt) -> Stmt {
    match stmt {
        // A block that takes arguments is called with none.
        Stmt::Block(body) if takes_value(&body) => Stmt::Expr(Expr::CallOn {
            target: Box::new(crate::ast::make_anon_sub(body)),
            args: Vec::new(),
        }),
        Stmt::Block(body) => Stmt::Expr(Expr::DoStmt(Box::new(Stmt::Block(body)))),
        other => other,
    }
}

/// The `(param, param_def, params, params_def, rw_block, explicit_zero_params)`
/// shape `Stmt::For` uses to describe a loop's own signature.
type ForParamShape = (
    Option<String>,
    Box<Option<ParamDef>>,
    Vec<String>,
    Vec<ParamDef>,
    bool,
    bool,
);

/// `S for L`: a loop over `L` whose body is `S`.
// Cost: O(n), n = size of `stmt`.
fn for_modifier(iterable: Expr, stmt: Stmt) -> Stmt {
    let (hoisted_decl, stmt) = crate::ast::modifier_decl_hoist::split(stmt);
    let no_signature =
        || -> ForParamShape { (None, Box::new(None), Vec::new(), Vec::new(), false, false) };
    // Whether the modified statement is a block, which is the loop's own.
    let mut has_block = true;
    let ((param, param_def, params, params_def, rw_block, explicit_zero_params), body) = match stmt
    {
        // `{ ... } for LIST` is the very same loop as `for LIST { ... }`: the
        // block's placeholders are the loop's signature, and its phasers and
        // `state` variables are the loop's.
        Stmt::Block(body) => {
            let (param, params, params_def) =
                crate::parser::placeholder_loop_params(&body).unwrap_or_default();
            (
                (param, Box::new(None), params, params_def, false, false),
                body,
            )
        }
        // A Whatever-curried statement (`* + 1 for @a`) is an ordinary
        // expression evaluated once per iteration, so the loop yields one
        // WhateverCode per element and calls nothing (#13308); it falls
        // through to the generic arm below. A pointy block is the
        // statement itself and is called per element.
        Stmt::Expr(Expr::Lambda {
            param,
            body,
            is_whatever_code: false,
            param_sigilless,
        }) => {
            let mut def = make_param(param.clone());
            def.sigilless = param_sigilless;
            (
                closure_signature_as_for_params(vec![param], vec![def], false),
                body,
            )
        }
        // A routine (`sub (...) { ... }`, `method (...) { ... }`) is a value
        // like any other expression: the loop builds it once per element
        // and calls nothing (rakudo 2026.09).
        routine @ Stmt::Expr(Expr::AnonSubParams { declarator, .. }) if declarator.is_routine() => {
            has_block = false;
            (no_signature(), vec![routine])
        }
        // A multi-/zero-/slurpy-param signature written as a pointy block:
        // the block's signature is the loop's, so the loop consumes N
        // elements per iteration, as `for LIST -> SIG { ... }` does. The
        // implicit-`@_` bare block (`{ @_ } for LIST`) is invoked one
        // element at a time instead.
        Stmt::Expr(Expr::AnonSubParams {
            params,
            param_defs,
            body,
            is_rw,
            ..
        }) if !(params.len() == 1
            && params[0] == "@_"
            && param_defs.first().is_some_and(|d| d.block_param)) =>
        {
            (
                closure_signature_as_for_params(params, param_defs, is_rw),
                body,
            )
        }
        Stmt::Expr(expr @ Expr::AnonSubParams { .. }) => {
            has_block = false;
            (no_signature(), vec![call_with_topic(expr)])
        }
        other => {
            has_block = false;
            (no_signature(), vec![other])
        }
    };
    let uses_block_magic = has_block && super::callable_context::uses_block(&body);
    let loop_stmt = Stmt::For {
        iterable,
        param,
        param_def,
        params,
        params_def,
        body,
        label: None,
        mode: ForMode::Normal,
        rw_block,
        explicit_zero_params,
        is_statement_modifier: !has_block,
        uses_block_magic,
    };
    crate::ast::modifier_decl_hoist::around_loop(hoisted_decl, loop_stmt)
}

/// The pointy block (`-> $x { ... }`) that is the modified statement, as the
/// block of a written conditional; any other statement comes back unchanged.
// Cost: O(p), p = parameters (the body is moved).
fn pointy_block(stmt: Stmt) -> Result<ParsedBlock, Box<Stmt>> {
    let (params, body) = match stmt {
        // `{ $^a } if C` hands its block the value `if C { $^a }` does.
        Stmt::Block(body) if takes_value(&body) => return Ok(plain_block(body)),
        Stmt::Expr(Expr::Lambda {
            param,
            body,
            is_whatever_code: false,
            param_sigilless,
        }) => {
            let mut def = make_param(param);
            def.sigilless = param_sigilless;
            (vec![def], body)
        }
        Stmt::Expr(Expr::AnonSubParams {
            param_defs,
            return_type,
            body,
            is_rw,
            is_whatever_code: false,
            declarator: RoutineDeclarator::PointyBlock,
            ..
        }) => {
            // The result type is checked by a block of its own.
            let body = match return_type {
                Some(_) => vec![Stmt::Expr(Expr::CallOn {
                    target: Box::new(Expr::AnonSubParams {
                        params: Vec::new(),
                        param_defs: Vec::new(),
                        return_type,
                        body,
                        is_rw: false,
                        is_raw: false,
                        custom_traits: Default::default(),
                        is_whatever_code: false,
                        declarator: RoutineDeclarator::PointyBlock,
                    }),
                    args: Vec::new(),
                })],
                None => body,
            };
            let params = param_defs
                .into_iter()
                .map(|def| rw_block_param(def, is_rw))
                .collect();
            (params, body)
        }
        other => return Err(Box::new(other)),
    };
    Ok(ParsedBlock {
        params: BlockParams::List(params),
        body,
        span: SrcSpan::NONE,
        blockoid: SrcSpan::NONE,
        list: SrcSpan::NONE,
    })
}

/// `-> $x { ... } if C` is `if C -> $x { ... }`: the block's signature binds
/// the tested value, and the topic stays as it was.
// Cost: O(n), n = size of the block.
fn pointy_conditional(
    kind: ConditionalKind,
    condition: Expr,
    block: ParsedBlock,
) -> Result<Stmt, ParseFailure> {
    super::conditional_lower::lower(Conditional {
        kind,
        condition,
        then: block,
        clauses: Vec::new(),
        else_block: None,
    })
}

/// `CLOSURE($_)`: the per-element call of a closure under `for`.
// Cost: O(1).
fn call_with_topic(closure: Expr) -> Stmt {
    Stmt::Expr(Expr::CallOn {
        target: Box::new(closure),
        args: vec![Expr::Var("_".to_string())],
    })
}

/// A closure's own explicit signature in the shape `Stmt::For` uses: one
/// named parameter in the singular `param` slot, several (or a lone sigilled
/// slurpy) in the plural `params` slot, an explicit empty signature as
/// `explicit_zero_params`.
// Cost: O(p), p = parameters.
fn closure_signature_as_for_params(
    params: Vec<String>,
    param_defs: Vec<ParamDef>,
    is_rw: bool,
) -> ForParamShape {
    match params.len() {
        0 => (None, Box::new(None), Vec::new(), Vec::new(), is_rw, true),
        // A lone sigil'd slurpy (`*@all { ... } for @list`) binds a *list* of
        // the iteration chunk, so it needs the plural shape whose binder knows
        // about slurpies.
        1 if param_defs[0].is_variadic() && !param_defs[0].sigilless => {
            (None, Box::new(None), params, param_defs, is_rw, false)
        }
        1 => {
            let param = params.into_iter().next();
            let param_def = param_defs.into_iter().next();
            (
                param,
                Box::new(param_def),
                Vec::new(),
                Vec::new(),
                is_rw,
                false,
            )
        }
        _ => (None, Box::new(None), params, param_defs, is_rw, false),
    }
}
