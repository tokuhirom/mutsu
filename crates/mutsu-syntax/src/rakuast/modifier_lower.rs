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

use crate::ast::parse_failure::ParseFailure;
use crate::ast::parsed::{
    BlockParams, Conditional, ConditionalKind, Modified, ModifierKind, ParsedBlock,
    StatementModifier,
};
use crate::ast::{Expr, ForMode, GivenWithKind, ParamDef, RoutineDeclarator, SrcSpan, Stmt};
use crate::parser::{make_param, rw_block_param};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// Lower a statement with its modifiers.
// Cost: O(n), n = size of the statement and its modifiers' operands.
pub fn lower(node: Modified) -> Result<Stmt, ParseFailure> {
    let Modified {
        stmt,
        condition,
        loop_,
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
    // A signature declaration no condition took is lowered whole.
    stmt = super::signature_expand::lower_pending(stmt)?;
    if let Some(modifier) = loop_ {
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
            let stmt = match placeholder_block(stmt) {
                Ok(block) => return pointy_conditional(kind, expr, block),
                Err(stmt) => rewrite_placeholder_block(*stmt, &expr),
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
                Err(stmt) => match placeholder_block(*stmt) {
                    Ok(block) => pointy_conditional(kind, expr, block),
                    Err(stmt) => with_modifier(is_without, expr, *stmt),
                },
            }
        }
        _ => unreachable!("a loop modifier is not a condition modifier"),
    }
}

/// `S with T` is `given T { if .defined { S } }` (`!.defined` for `without`).
// Cost: O(n), n = size of `stmt` and the topic.
fn with_modifier(is_without: bool, topic: Expr, stmt: Stmt) -> Result<Stmt, ParseFailure> {
    let is_expression = matches!(stmt, Stmt::Expr(_));
    // A bare block's placeholders take the tested value: the topic for
    // `with`, the written operand for `without`.
    let placeholder_value = if is_without {
        topic.clone()
    } else {
        Expr::Var("_".to_string())
    };
    let stmt = rewrite_placeholder_block(stmt, &placeholder_value);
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
            let stmt = match placeholder_block(stmt) {
                Ok(block) => {
                    return Stmt::Given {
                        topic: expr,
                        body: block.body,
                        is_statement_modifier: false,
                        with_kind: None,
                    };
                }
                Err(stmt) => rewrite_placeholder_block(*stmt, &expr),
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
        Expr::Unary {
            op: TokenKind::Bang,
            expr: Box::new(expr),
            word: false,
        }
    } else {
        expr
    }
}

/// A bare block to the left of `while`/`until` runs on each pass, and its value
/// is the pass's value, so it is a `do` block.
// Cost: O(1).
fn while_body(stmt: Stmt) -> Stmt {
    match stmt {
        Stmt::Block(body) => Stmt::Expr(Expr::DoStmt(Box::new(Stmt::Block(body)))),
        other => other,
    }
}

/// The bare block whose first placeholder is a positional scalar (`$^x`) that
/// is the modified statement, as the block of the written statement: a
/// modifier calls such a block with its value, so `{ ... $^x ... } given V` is
/// `given V { ... $^x ... }`. Any other statement comes back unchanged.
// Cost: O(n), n = size of the block.
fn placeholder_block(stmt: Stmt) -> Result<ParsedBlock, Box<Stmt>> {
    match stmt {
        Stmt::Block(body)
            if crate::ast::collect_placeholders_shallow(&body)
                .first()
                .is_some_and(|name| name.starts_with('^')) =>
        {
            Ok(ParsedBlock {
                params: BlockParams::None,
                body,
                span: SrcSpan::NONE,
                blockoid: SrcSpan::NONE,
                list: SrcSpan::NONE,
            })
        }
        other => Err(Box::new(other)),
    }
}

/// A bare block under a modifier binds its other placeholders (`@^x`, `$:x`,
/// `@_`): the first takes `value`, the rest are declared undefined.
// Cost: O(n), n = size of the block.
fn rewrite_placeholder_block(stmt: Stmt, value: &Expr) -> Stmt {
    let Stmt::Block(body) = stmt else {
        return stmt;
    };
    let placeholders = crate::ast::collect_placeholders_shallow(&body);
    if placeholders.is_empty() {
        return Stmt::Block(body);
    }
    let mut rewritten = Vec::with_capacity(placeholders.len() + body.len());
    for (idx, name) in placeholders.into_iter().enumerate() {
        rewritten.push(Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name,
            expr: if idx == 0 {
                value.clone()
            } else {
                Expr::Literal(crate::ast::Literal::NIL)
            },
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
    }
    rewritten.extend(body);
    Stmt::Block(rewritten)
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
    let ((param, param_def, params, params_def, rw_block, explicit_zero_params), body) = match stmt
    {
        // `{ ... } for LIST` is the very same loop as `for LIST { ... }`,
        // so the bare block gives the loop its implicit placeholder
        // signature exactly as a `for LIST { ... }` body block does.
        Stmt::Block(_) => {
            let (param, params) = loop_params(&stmt);
            (
                (param, Box::new(None), params, Vec::new(), false, false),
                vec![stmt],
            )
        }
        // A Whatever-curried statement (`* + 1 for @a`) is an ordinary
        // expression evaluated once per iteration, so the loop yields one
        // WhateverCode per element and calls nothing (#13308); it falls
        // through to the generic arm below. A pointy block is the
        // statement itself and is called per element.
        Stmt::Expr(
            expr @ Expr::Lambda {
                is_whatever_code: false,
                ..
            },
        ) => (no_signature(), vec![call_with_topic(expr)]),
        // A routine (`sub (...) { ... }`, `method (...) { ... }`) is a value
        // like any other expression: the loop builds it once per element
        // and calls nothing (rakudo 2026.09).
        routine @ Stmt::Expr(Expr::AnonSubParams { declarator, .. }) if declarator.is_routine() => {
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
            (no_signature(), vec![call_with_topic(expr)])
        }
        other => (no_signature(), vec![other]),
    };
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
        is_statement_modifier: true,
        uses_block_magic: false,
    };
    crate::ast::modifier_decl_hoist::around_loop(hoisted_decl, loop_stmt)
}

/// The pointy block (`-> $x { ... }`) that is the modified statement, as the
/// block of a written conditional; any other statement comes back unchanged.
// Cost: O(p), p = parameters (the body is moved).
fn pointy_block(stmt: Stmt) -> Result<ParsedBlock, Box<Stmt>> {
    let (params, body) = match stmt {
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

/// The loop signature `S for LIST` gives `stmt` as its own: a bare block's
/// placeholders (`{ $^a ~ $^b } for ...`), none for any other statement.
// Cost: O(n), n = size of the block.
fn loop_params(stmt: &Stmt) -> (Option<String>, Vec<String>) {
    match stmt {
        Stmt::Block(body) => {
            crate::parser::placeholder_loop_params(body).unwrap_or((None, Vec::new()))
        }
        _ => (None, Vec::new()),
    }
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
