//! RakuAST node tree → internal AST (`Stmt`/`Expr`) — the write direction that
//! backs `EVAL($rakuast)` (ADR-0011 Phase 5). The lowered AST is fed to the
//! existing compiler; there is no second execution engine.
//!
//! Slice 1 covers the literal cluster (and the `StatementList` /
//! `Statement::Expression` wrappers around it). Constructs outside that set
//! produce an explicit `ParseFailure` (the documented coverage boundary).

#[path = "lower_conditional.rs"]
mod conditional;
use crate::scope::NameScope;
use conditional::*;

use super::name_parts::{self, NameShape};
use super::routine_lower::lower_sub;
use super::{RakuAstClass, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::parsed::{ConditionalKind, Modified, ModifierKind, StatementModifier};
use crate::ast::{ContextKind, Expr, ParamDef, ParamTarget, Stmt};
use crate::rakuast::{Item, ItemView};
use crate::regex_tree::{RegexNode, RegexTree};
use crate::symbol::Symbol;

pub fn unsupported(node: &RakuAstNode) -> ParseFailure {
    ParseFailure::new(format!(
        "RakuAST: EVAL does not yet support lowering `{}`",
        node.class.printed_name()
    ))
}

/// Lower a top-level RakuAST node to a statement list. A bare expression node
/// (e.g. `EVAL(RakuAST::IntLiteral.new(42))`) becomes a single expression
/// statement.
pub fn lower(
    names: &crate::scope::NameScope,
    node: &RakuAstNode,
) -> Result<Vec<Stmt>, ParseFailure> {
    // The tree the compiler receives carries no spellings (ADR-15760 §2.5).
    let _spellings = crate::ast::spelled::KeepSpellings::enter(false);
    let normalized = super::subclass::normalize_for_lower(node, 0)?;
    lower_normalized(names, normalized.as_ref().unwrap_or(node))
}

fn lower_normalized(names: &NameScope, node: &RakuAstNode) -> Result<Vec<Stmt>, ParseFailure> {
    let _method_scope = super::underscore_bindings::MethodScope::enter(false);
    let _unit = super::shadowed_terms::scan(names, node);
    let mut stmts = crate::parser::with_rakuast_lexical_scope(|| lower_stmts(names, node))?;
    finish_unit(&mut stmts)?;
    super::body_imports::declare(&mut stmts);
    // A parsed unit has its bare type names qualified by the package they are
    // written in (`parser::type_qualify`); a hand-built or read-back tree
    // gets the same pass, so `my Inner $x` inside `class Outer` names
    // `Outer::Inner` as it does from source.
    crate::parser::qualify_type_names(&mut stmts);
    // A closure that names a code variable its block declares later sees it,
    // as after a parse (#18248).
    crate::parser::forward_code_vars::hoist_nested(&mut stmts);
    crate::rakuast::pattern_declarations::lower_program(&mut stmts);
    crate::parser::later_vars::declare_early(&mut stmts);
    crate::rakuast::inline_block_var::lower_program(&mut stmts);
    // The frame-reading `nqp::p6*` ops are placed on the tree, as after a parse.
    crate::parser::p6_frame_state::lower_program(&mut stmts);
    Ok(stmts)
}

/// The passes a lowered unit goes through before the compiler sees it: the
/// priming scopes of a `*` are planted and the scope diagnostics are reported.
/// A lowered tree carries no spellings: nothing that lowers keeps them.
// Cost: O(n), n = size of the unit.
pub(super) fn finish_unit(stmts: &mut [Stmt]) -> Result<(), ParseFailure> {
    // ADR-0033 Phase 3. A lowered tree carries `Expr::WhateverArg` leaves but no
    // priming *scopes*: those are planted by the parser at its own grammar
    // positions, and there is no parser here. Run the same scope authority the
    // parser's output goes through, in the mode that plants every scope rather
    // than only the thunk-barrier ones, so a `WhateverCode::Argument` tree —
    // hand-built or read back from `.AST` — becomes the same closure the
    // equivalent source does.
    crate::whatever_curry::with_all_scopes(|| crate::whatever_curry::mark::mark_program(stmts));
    // The scope pass the parser runs after a unit: it marks each declaration
    // whose initializer reads the binding it declares (`__init_sees_self`),
    // and reports the compile-time errors of a redeclaration or of `my $x = $x`.
    if let Some(diagnostic) = crate::parser::find_scope_diagnostic(stmts) {
        return Err(crate::parser::scope_diagnostic_error(diagnostic));
    }
    Ok(())
}

/// The statements of a block body. Each body is a frame for the anonymous
/// variables written in it (see `anon_state`); the unit's own list is not,
/// as the parser declares none at the top level either.
pub(super) fn lower_stmts(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Vec<Stmt>, ParseFailure> {
    // Operators the list declares are scoped to it.
    let _operators = super::infix_func::enter_scope(names);
    let _keywords = super::shadowed_terms::enter_scope(names);
    match node.class {
        RakuAstClass::CompUnit => lower_stmt_list(names, named_child(node, "statement-list")?),
        _ => super::anon_state::with_frame(|| lower_stmt_list(names, node)),
    }
}

/// [`lower_stmts`] for a routine body (a `sub`, a method, a `proto`): a bare
/// `$` directly in it persists across calls, one in a block below it is per
/// call.
// Cost: O(n), n = size of the body.
pub(super) fn lower_routine_stmts(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Vec<Stmt>, ParseFailure> {
    super::anon_state::next_body_is_routine();
    lower_stmts(names, node)
}

/// The statements of a `StatementSequence`, which opens no scope.
// Cost: O(n), n = size of the statements.
pub(super) fn lower_statement_sequence(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Vec<Stmt>, ParseFailure> {
    let mut stmts = Vec::with_capacity(node.fields.len());
    for f in &node.fields {
        let child = child_node(&f.value)?;
        // An empty statement runs nothing and is no sequence's value.
        if child.class == RakuAstClass::StatementEmpty {
            continue;
        }
        if let Some(trace) = super::origin::trace_of(child)? {
            stmts.push(trace);
        }
        stmts.push(lower_stmt(names, child)?);
    }
    Ok(stmts)
}

fn lower_stmt_list(names: &NameScope, node: &RakuAstNode) -> Result<Vec<Stmt>, ParseFailure> {
    match node.class {
        RakuAstClass::StatementList => {
            let mut stmts = Vec::with_capacity(node.fields.len());
            for f in &node.fields {
                // The list's own origin (ADR-10723 Stage 2) is no statement.
                if super::origin::is_origin(f) || super::unit_finish::is_hidden(node, f) {
                    continue;
                }
                let child = child_node(&f.value)?;
                // An empty statement runs nothing and is no block's value.
                if child.class == RakuAstClass::StatementEmpty {
                    continue;
                }
                // A Pod block runs nothing (`$=pod` is built from the source).
                if child.class == RakuAstClass::DocBlock {
                    continue;
                }
                if let Some(begin) = super::begin_at_parse_view::lower(names, child) {
                    stmts.append(&mut begin?);
                    continue;
                }
                super::infix_func::note_declaration(names, child);
                super::shadowed_terms::note_keyword_declaration(names, child);
                if let Some(line) = super::origin::line_of(child) {
                    stmts.push(Stmt::SetLine(line, crate::ast::SrcSpan::NONE));
                }
                if let Some(trace) = super::origin::trace_of(child)? {
                    stmts.push(trace);
                }
                let line = super::origin::line_of(child);
                let mut stmt = super::origin::with_line(line, || lower_stmt(names, child))?;
                // The body of a `unit module` is the rest of the unit, which
                // the parser leaves beside the declaration.
                let rest = take_unit_package_body(&mut stmt);
                crate::parser::register_rakuast_user_sub_binding(&stmt);
                // The rest of the unit is lowered under the revision it asks
                // for (a tree has no parse that set it).
                if let Some(version) = crate::parser::language_version_of_use(&stmt) {
                    crate::parser::set_current_language_version(&version);
                }
                stmts.push(stmt);
                stmts.extend(rest);
            }
            crate::ast::decl_tail::split_constants(&mut stmts);
            Ok(stmts)
        }
        _ => Ok(vec![lower_stmt(names, node)?]),
    }
}

/// Lower one statement node on its own, inside a parse (ADR-15762 §2.5): the
/// unit's closing passes (`finish_unit`) run on the whole unit later.
// Cost: O(n), n = size of the node.
pub(super) fn lower_fragment(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    // A production is parsed for its node (spellings kept); what it lowers to
    // is executed and keeps none.
    let _spellings = crate::ast::spelled::KeepSpellings::enter(false);
    let _method_scope = super::underscore_bindings::MethodScope::enter(false);
    let _unit = super::shadowed_terms::scan(names, node);
    crate::parser::with_rakuast_lexical_scope(|| lower_stmt(names, node))
}

pub(super) fn lower_stmt(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let label = node_label(node)?;
    let _label_scope = super::label_context::enter(label.as_deref())?;
    if let Some(doc) = super::doc_phaser::lower(names, node) {
        return doc;
    }
    if node.class == RakuAstClass::StatementExpression
        && let Some(label) = label
    {
        let mut inner = node.clone();
        inner.fields.retain(|field| field.name != Some("labels"));
        let statement = lower_stmt(names, &inner)?;
        let expression = named_child(&inner, "expression")?;
        return match statement {
            Stmt::Expr(Expr::DoBlock { body, origin, .. }) => Ok(Stmt::Expr(Expr::DoBlock {
                body,
                origin,
                label: Some(label),
            })),
            Stmt::Block(body) if expression.class == RakuAstClass::Block => {
                Ok(Stmt::Expr(Expr::DoBlock {
                    body,
                    label: Some(label),
                    origin: crate::ast::DoBlockOrigin::SourceBlock,
                }))
            }
            stmt => Ok(Stmt::Label {
                name: label,
                stmt: Box::new(stmt),
            }),
        };
    }
    match node.class {
        RakuAstClass::StatementEmpty => Ok(Stmt::Expr(Expr::Literal(crate::ast::Literal::NIL))),
        // Statements standing together without a scope of their own: a slang
        // production and the replay of its actions (ADR-17243).
        RakuAstClass::StatementSequence => {
            Ok(Stmt::SyntheticBlock(lower_statement_sequence(names, node)?))
        }
        // A declaration wrapped in Statement::Expression lowers to its own
        // statement (a `my $x = …` is a `Stmt::VarDecl`, not a `Stmt::Expr`).
        RakuAstClass::StatementAlso => super::role::lower_also(names, node),
        RakuAstClass::StatementWhenever => super::react::lower_whenever(names, node),
        RakuAstClass::StatementExpression => {
            // A statement that is exactly a bare block runs it once, here and
            // now, even when it reads placeholders or `@_` / `%_` (`{ say $^a }`
            // is then called with no arguments and dies "Too few positionals").
            let expression = named_child(node, "expression")?;
            if let Some(signature_bind) = lower_signature_bind(names, expression)? {
                return Ok(signature_bind);
            }
            if expression.class == RakuAstClass::Block
                && !node
                    .fields
                    .iter()
                    .any(|f| matches!(f.name, Some("loop-modifier" | "condition-modifier")))
            {
                return super::underscore_bindings::lower_statement_block(names, expression);
            }
            // `anon sub f { }` written as a statement is still an expression:
            // the parser keeps it a `DoStmt`, which declares nothing.
            if expression.class == RakuAstClass::Sub
                && leaf_str(expression, "scope").is_ok_and(|s| s == "anon")
                && !node
                    .fields
                    .iter()
                    .any(|f| matches!(f.name, Some("loop-modifier" | "condition-modifier")))
            {
                return Ok(Stmt::Expr(Expr::DoStmt(Box::new(lower_sub(
                    names, expression,
                )?))));
            }
            // `my Positional[my class X1 { }] $t`: the packages declared in
            // the type's arguments are declared ahead of the variable.
            if expression.class == RakuAstClass::VarDeclarationSimple
                && let Some((declaration, packages)) = super::type_arg_decl::hoist(expression)
            {
                let packages = packages
                    .iter()
                    .map(|package| lower_stmt_inner(names, package))
                    .collect::<Result<Vec<_>, _>>()?;
                let declaration = lower_modified(names, node, &declaration)?;
                return Ok(crate::ast::type_arg_decl::declare_ahead(
                    packages,
                    declaration,
                ));
            }
            lower_modified(names, node, expression)
        }
        _ => lower_stmt_inner(names, node),
    }
}

/// A statement with modifiers. A bare block under one is run, in expression
/// position (`({ 42 } if 1)`) as at statement level.
// Cost: O(n), n = size of the statement and its modifiers.
fn lower_modified(
    names: &NameScope,
    node: &RakuAstNode,
    expression: &RakuAstNode,
) -> Result<Stmt, ParseFailure> {
    let modifier = |name: &str| -> Result<Option<StatementModifier>, ParseFailure> {
        let Some(field) = node.fields.iter().find(|f| f.name == Some(name)) else {
            return Ok(None);
        };
        let modifier = child_node(&field.value)?;
        let kind = modifier_kind(modifier).ok_or_else(|| unsupported(modifier))?;
        Ok(Some(StatementModifier {
            kind,
            expr: lower_expr(names, named_child_or_positional(modifier)?)?,
            span: crate::ast::SrcSpan::NONE,
        }))
    };
    let condition = modifier("condition-modifier")?;
    let loop_ = modifier("loop-modifier")?;
    if condition.is_none() && loop_.is_none() {
        return lower_stmt_inner(names, expression);
    }
    // A bare block under a modifier is the statement the modifier
    // runs (or, for `while` / `until`, evaluates).
    let stmt = if expression.class == RakuAstClass::Block {
        Stmt::Block(lower_block(names, expression)?)
    } else {
        // A signature declaration stays as written for the modifier
        // that may split it.
        match lower_stmt_kept(names, expression)? {
            Stmt::Ast(node)
                if matches!(
                    node.as_ref(),
                    crate::ast::parsed::ParsedStmt::SignatureDecl(_)
                ) =>
            {
                Stmt::Ast(node)
            }
            other => finish_kept(names, other)?,
        }
    };
    let mut modified = crate::ast::parsed::ParsedStmt::Modified(Modified {
        stmt: Box::new(stmt),
        condition,
        loop_,
        body: crate::ast::SrcSpan::NONE,
    });
    // A parsed unit has these blocks' `*%_` written out already.
    if expression.class == RakuAstClass::Block
        && super::underscore_bindings::declares_named_only(expression)?
    {
        let own = crate::ast::parsed::OuterArgs {
            hash: true,
            ..Default::default()
        };
        crate::ast::block_slurpies::declare_on_modified(&mut modified, own);
    }
    match modified {
        crate::ast::parsed::ParsedStmt::Modified(modified) => {
            super::modifier_lower::lower(modified)
        }
        other => super::lower_parsed_stmt(names, other),
    }
}

/// Lower a signature-literal `:=` through the parser's shared expansion.
// Cost: O(n), n = signature parameters and RHS expression size.
fn lower_signature_bind(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Option<Stmt>, ParseFailure> {
    if node.class != RakuAstClass::ApplyInfix {
        return Ok(None);
    }
    let left = named_child(node, "left")?;
    if left.class != RakuAstClass::FakeSignature
        || infix_token(named_child(node, "infix")?)? != crate::token_kind::TokenKind::Bind
    {
        return Ok(None);
    }
    let signature = lower_expr(names, left)?;
    let rhs = lower_expr(names, named_child(node, "right")?)?;
    super::lower_parsed_stmt(
        names,
        crate::ast::parsed::ParsedStmt::SignatureBind { signature, rhs },
    )
    .map(Some)
    .map_err(|_| unsupported(node))
}

/// The modifier a `StatementModifier::*` node is.
// Cost: O(1).
fn modifier_kind(node: &RakuAstNode) -> Option<ModifierKind> {
    Some(match node.class {
        RakuAstClass::StatementModifierIf => ModifierKind::If,
        RakuAstClass::StatementModifierUnless => ModifierKind::Unless,
        RakuAstClass::StatementModifierWhen => ModifierKind::When,
        RakuAstClass::StatementModifierWith => ModifierKind::With,
        RakuAstClass::StatementModifierWithout => ModifierKind::Without,
        RakuAstClass::StatementModifierFor => ModifierKind::For,
        RakuAstClass::StatementModifierWhile => ModifierKind::While,
        RakuAstClass::StatementModifierUntil => ModifierKind::Until,
        RakuAstClass::StatementModifierGiven => ModifierKind::Given,
        _ => return None,
    })
}

/// The calls `lower_stmt_inner` turns into statements of their own, which a
/// routine of the same name declared in the unit takes back.
///
const SHADOWABLE_STATEMENTS: [&str; 14] = [
    "say", "put", "print", "note", "die", "fail", "take", "take-rw", "return", "last", "next",
    "redo", "proceed", "succeed",
];

fn lower_stmt_inner(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    finish_kept(names, lower_stmt_kept(names, node)?)
}

/// The statement a lowering built, lowered if it is a parser node kept in its
/// written shape ([`lower_stmt_kept`]).
// Cost: O(n), n = size of the statement.
fn finish_kept(names: &NameScope, stmt: Stmt) -> Result<Stmt, ParseFailure> {
    match stmt {
        Stmt::Ast(node) => super::lower_parsed_stmt(names, *node),
        other => Ok(other),
    }
}

/// [`lower_stmt_inner`], except that a `.=` declaration comes back as its
/// written [`crate::ast::parsed::ParsedStmt::MethodAssignDecl`] (in `Stmt::Ast`), which an
/// expression-position declaration lowers differently.
pub(super) fn lower_stmt_kept(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    // A package whose type its `meta-object` already declared is not declared
    // again: the statement is that type (ADR-17472).
    if let Some(declared) = super::model_hooks::declared_type(node) {
        return Ok(Stmt::Expr(crate::ast::Expr::Host(declared)));
    }
    // A unit variable a package declared ahead closes over: bind the shared
    // container, then assign the initializer through it (#17522).
    if let Some((bound, assign)) = super::model_hooks::unit_var_rewrite(node) {
        let mut stmts = vec![lower_stmt_inner(names, &bound)?];
        if let Some(assign) = assign {
            stmts.push(lower_stmt_inner(names, &assign)?);
        }
        return Ok(Stmt::SyntheticBlock(stmts));
    }
    if let Some(restored) = super::stub_package::restore(node) {
        return lower_stmt_kept(names, &restored);
    }
    if let Some(routine) = super::also_statements::applied_to_routine(node) {
        return lower_stmt_kept(names, &routine);
    }
    // A feed keeps declarations as operands until compiler lowering. The
    // loose-tail declaration splitter would turn a leftwards sink into an
    // initializer executed on every modifier iteration.
    if super::decl_tail::feeds_will_declaration(node)
        && let Some(stmt) = super::decl_tail::lower(names, node)
    {
        return stmt;
    }
    if let Some(feed) = super::feed_op::lower(names, node) {
        return Ok(Stmt::Expr(feed?));
    }
    if node
        .fields
        .iter()
        .any(|field| field.name == Some("export-term-name"))
    {
        return Ok(Stmt::Expr(lower_expr(names, node)?));
    }
    // `my $x OP= EXPR`: the parser's declaration-then-assignment expansion,
    // not a declaration with a loose tail.
    if super::decl_compound_assign::is_declaration_compound_assign(node) {
        return super::decl_compound_assign::lower(names, node);
    }
    if let Some(zip_declaration) = zip_declaration_assign(names, node) {
        return zip_declaration;
    }
    // `my $x = 1 and 2`: a declaration is the leftmost operand of the statement.
    if let Some(stmt) = super::decl_tail::lower(names, node) {
        return stmt;
    }
    if let Some(declarations) = lower_comma_declarations(names, node)? {
        return Ok(declarations);
    }
    match node.class {
        RakuAstClass::StatementPrefixReact => super::react::lower_react(names, node),
        // `sub f { … }(ARGS)`: the parser's declaration-then-call expansion.
        RakuAstClass::ApplyPostfix if super::immediate_call::is_immediate_call(node) => {
            super::immediate_call::lower(names, node)
        }
        // `done VALUE` is `emit VALUE; done`.
        RakuAstClass::CallNameWithoutParentheses
            if call_name_str(node).is_ok_and(|n| n == "done")
                && !super::declared_routines::is_declared(names, "done")
                && named_child(node, "args").is_ok_and(|args| args.fields.len() == 1) =>
        {
            let value = arg_exprs(names, node)?.remove(0);
            super::lower_parsed_stmt(names, crate::ast::parsed::ParsedStmt::DoneValue(value))
        }
        // A bare `done` is the react/supply completion unless a lexical
        // `&done` shadows it; the compiler decides that for the bare word
        // (`Expr::BareWord("done")`), so lower to it rather than to a fixed
        // `Stmt::ReactDone`.
        RakuAstClass::CallNameWithoutParentheses
            if call_name_str(node).is_ok_and(|n| n == "done")
                && !node.fields.iter().any(|f| f.name == Some("args")) =>
        {
            Ok(Stmt::Expr(Expr::BareWord("done".to_string())))
        }
        // `temp` / `let` over an lvalue, with or without an assignment.
        RakuAstClass::ApplyPrefix | RakuAstClass::ApplyInfix | RakuAstClass::ApplyDottyInfix
            if super::temporize::is_temporized(node) =>
        {
            super::temporize::lower(names, node)
        }
        RakuAstClass::VarDeclarationSimple
            if node.fields.iter().any(super::attribute_group::is_metadata) =>
        {
            super::attribute_group::lower_colon(names, node)
        }
        RakuAstClass::VarDeclarationSimple => lower_var_decl_kept(names, node),
        // `my $o .= $m.uc`: a postfix chain over a `.=` declaration.
        RakuAstClass::ApplyPostfix if super::method_assign_decl::is_chained_declaration(node) => {
            super::method_assign_decl::lower_chained(names, node)
        }
        RakuAstClass::VarDeclarationConstant => lower_constant(names, node),
        RakuAstClass::VarDeclarationTerm => lower_term_declaration(names, node),
        RakuAstClass::VarDeclarationAnonymous => super::anon_state::lower_statement(names, node),
        RakuAstClass::ApplyDottyInfix => lower_dotty_statement(names, node),
        RakuAstClass::TermTopicCall if let Some(compound) = topic_dotty_node(names, node)? => {
            super::compound::lower::lower_compound_statement(compound)
                .map_err(super::compound::runtime_error)
        }
        // The conditional family reads the node into the parser's own
        // `Conditional` and lowers that (ADR-10723 Stage 2).
        RakuAstClass::StatementIf => lower_conditional(names, node, ConditionalKind::If),
        RakuAstClass::StatementWith => lower_conditional(names, node, ConditionalKind::With),
        RakuAstClass::StatementWithout => lower_conditional(names, node, ConditionalKind::Without),
        RakuAstClass::StatementUnless => lower_conditional(names, node, ConditionalKind::Unless),
        RakuAstClass::StatementLoopWhile
        | RakuAstClass::StatementLoopUntil
        | RakuAstClass::StatementLoop
        | RakuAstClass::StatementLoopRepeatWhile
        | RakuAstClass::StatementLoopRepeatUntil
        | RakuAstClass::StatementGiven
        | RakuAstClass::StatementWhen
        | RakuAstClass::StatementDefault => lower_block_statement(names, node),
        RakuAstClass::StatementFor => lower_for(names, node),
        // `INIT { … }` / `LEAVE { … }` / … -> `Stmt::Phaser`, one class per kind.
        // `BEGIN` is absent deliberately — see `lower_phaser`.
        RakuAstClass::StatementPrefixPhaserBegin
        | RakuAstClass::StatementPrefixPhaserCheck
        | RakuAstClass::StatementPrefixPhaserInit
        | RakuAstClass::StatementPrefixPhaserEnd
        | RakuAstClass::StatementPrefixPhaserEnter
        | RakuAstClass::StatementPrefixPhaserLeave
        | RakuAstClass::StatementPrefixPhaserKeep
        | RakuAstClass::StatementPrefixPhaserUndo
        | RakuAstClass::StatementPrefixPhaserFirst
        | RakuAstClass::StatementPrefixPhaserNext
        | RakuAstClass::StatementPrefixPhaserLast
        | RakuAstClass::StatementPrefixPhaserQuit
        | RakuAstClass::StatementPrefixPhaserClose => lower_phaser(names, node),
        RakuAstClass::StatementPrefixPhaserPre => {
            super::phaser_condition::lower(names, node, crate::ast::PhaserKind::Pre)
        }
        RakuAstClass::StatementPrefixPhaserPost => {
            super::phaser_condition::lower(names, node, crate::ast::PhaserKind::Post)
        }
        RakuAstClass::StatementTrusts => Ok(Stmt::TrustsDecl {
            name: crate::symbol::Symbol::intern(&simple_type_name(
                names,
                node,
                named_child(node, "type")?,
            )?),
        }),
        // `augment class C { ... }` and the other package declarators.
        class
            if let Some(kind) = super::package_header::augment_kind(class)
                && leaf_str(node, "scope").is_ok_and(|s| s == "augment") =>
        {
            let (node, roles) = take_does_roles(names, node)?;
            Ok(Stmt::AugmentClass {
                name: crate::symbol::Symbol::intern(&call_name_str(&node)?),
                body: lower_package_body(lower_block(names, named_child(&node, "body")?)?),
                does_roles: roles
                    .iter()
                    .map(|role| crate::symbol::Symbol::intern(role))
                    .collect(),
                kind,
            })
        }
        RakuAstClass::Class => super::package_header::lower_with_header(names, node, lower_class),
        RakuAstClass::Native => super::package_header::lower_with_header(names, node, lower_native),
        RakuAstClass::Grammar => {
            super::package_header::lower_with_header(names, node, lower_grammar)
        }
        RakuAstClass::RegexDeclaration
        | RakuAstClass::TokenDeclaration
        | RakuAstClass::RuleDeclaration => lower_regex_declaration(names, node),
        RakuAstClass::Role => {
            super::package_header::lower_with_header(names, node, super::role::lower)
        }
        RakuAstClass::Method if super::proto::is_proto(node) => super::proto::lower(names, node),
        RakuAstClass::Method | RakuAstClass::Submethod
            if super::routine_source::is_method_literal(node) =>
        {
            Ok(Stmt::Expr(lower_method_literal(names, node)?))
        }
        RakuAstClass::Method | RakuAstClass::Submethod => lower_method(names, node),
        RakuAstClass::Module | RakuAstClass::Package => {
            super::package_header::lower_with_header(names, node, lower_package)
        }
        RakuAstClass::TypeEnum => lower_enum(names, node),
        RakuAstClass::TypeSubset => lower_subset(names, node),
        // `CATCH { … }` — the `exception`/topic flags on its body block are
        // implied by the statement class, so only the block's statements are
        // read back.
        RakuAstClass::StatementCatch => {
            Ok(Stmt::Catch(lower_block(names, named_child(node, "body")?)?))
        }
        RakuAstClass::StatementControl => Ok(Stmt::Control(lower_block(
            names,
            named_child(node, "body")?,
        )?)),
        RakuAstClass::VarDeclarationSignature
            if node.fields.iter().any(super::attribute_group::is_metadata) =>
        {
            super::attribute_group::lower(names, node)
        }
        RakuAstClass::VarDeclarationSignature => super::signature_decl::lower(names, node),
        // `use` / `no` statements (see `use_stmt`).
        RakuAstClass::Pragma => super::use_stmt::lower_pragma(names, node),
        RakuAstClass::StatementUse => super::use_stmt::lower_use(names, node),
        RakuAstClass::StatementRequire => {
            Ok(Stmt::Expr(super::use_stmt::lower_require(names, node)?))
        }
        RakuAstClass::StatementNeed => super::use_stmt::lower_need(node),
        RakuAstClass::StatementImport => super::use_stmt::lower_import(names, node),
        RakuAstClass::StatementLanguageVersion => super::use_stmt::lower_language_version(node),
        // Root and statement blocks share the zero-argument invocation rule.
        RakuAstClass::Block => super::underscore_bindings::lower_statement_block(names, node),
        // A named `sub f { … }` is a declaration; a nameless one (`sub ($x) { … }`,
        // `sub { … }`) is a closure *value*, so it lowers through the expression
        // path instead.
        RakuAstClass::Sub
            if node.fields.iter().any(|f| f.name == Some("name"))
                && super::proto::is_proto(node) =>
        {
            super::proto::lower(names, node)
        }
        RakuAstClass::Sub if node.fields.iter().any(|f| f.name == Some("name")) => {
            lower_sub(names, node)
        }
        // `$x OP= EXPR` is represented by a `MetaInfix::Assign` child. Keep the
        // source-level marker while reusing the parser's existing execution
        // expansion.
        RakuAstClass::ApplyInfix if infix_is_compound_assignment(node) => {
            let compound = compound_assign_node(names, node)?.ok_or_else(|| unsupported(node))?;
            super::compound::lower::lower_compound_statement(compound)
                .map_err(super::compound::runtime_error)
        }
        // `$x = EXPR` is an `ApplyInfix` whose infix is an `Assignment` node; it is
        // a `Stmt::Assign`, not a general binary expression.
        RakuAstClass::ApplyInfix if infix_is_assignment(node) => {
            let assign = match super::symbolic_deref::lower_assign(names, node)? {
                Some(assign) => Some(assign),
                None => match literal_assign(names, node)? {
                    Some(assign) => Some(assign),
                    None => expression_assign(names, node)?,
                },
            };
            match assign {
                Some(assign) => Ok(Stmt::Expr(assign)),
                None => lower_assign(names, node),
            }
        }
        // `$::($p)::A::x := EXPR` / `::($p)::A := EXPR` -- a bind through a
        // run-time name.
        RakuAstClass::ApplyInfix
            if infix_is_bind(node) && super::indirect_bind::is_target(node) =>
        {
            Ok(Stmt::Expr(super::indirect_bind::lower(names, node)?))
        }
        // `@a[i] := EXPR` -- the parser's indexed-bind statement.
        RakuAstClass::ApplyInfix if infix_is_bind_to_subscript(node) => {
            Ok(Stmt::Expr(lower_index_bind(names, node)?))
        }
        // `$x := EXPR` is an `ApplyInfix` with a plain `:=` infix -- the
        // parser's `Stmt::Assign` with a `Bind` op.
        RakuAstClass::ApplyInfix if infix_is_bind_to_variable(node) => {
            let (name, expr) = lower_assign_parts(names, node)?;
            Ok(Stmt::Assign {
                name,
                expr,
                op: crate::ast::AssignOp::Bind,
                target_is_sigilless: false,
            })
        }
        // The listop I/O calls (`say`/`put`/`print`/`note`) are their own
        // statements in the internal AST.
        RakuAstClass::CallName
            if call_name_stash(node).is_some()
                || super::symbolic_deref::package_indirect(node).is_some() =>
        {
            Ok(Stmt::Expr(lower_expr(names, node)?))
        }
        // A routine the unit declares itself wins over the builtin of the same
        // name (`sub take($x) { … }; take(5)`), as it does in the parser.
        RakuAstClass::CallName | RakuAstClass::CallNameWithoutParentheses
            if call_name_str(node).is_ok_and(|n| {
                SHADOWABLE_STATEMENTS.contains(&n.as_str())
                    && (super::declared_routines::is_declared(names, &n)
                        || super::declared_routines::is_user_call(node))
            }) =>
        {
            Ok(Stmt::Expr(lower_expr(names, node)?))
        }
        RakuAstClass::CallName | RakuAstClass::CallNameWithoutParentheses => {
            let name = call_name_str(node)?;
            let mut args = arg_exprs(names, node)?;
            match name.as_str() {
                "say" => Ok(Stmt::Say(args)),
                "put" => Ok(Stmt::Put(args)),
                "print" => Ok(Stmt::Print(args)),
                "note" => Ok(Stmt::Note(args)),
                // `return`/`last`/`next` are modelled as bare calls in RakuAST but
                // are control-flow statements in the internal AST.
                "return" => Ok(Stmt::Return(
                    args.into_iter()
                        .next()
                        .unwrap_or(Expr::Literal(crate::ast::Literal::NIL)),
                )),
                "goto" => {
                    let target = match args.as_slice() {
                        [expr] => super::label_context::expression_name(expr)
                            .map(|name| Expr::Literal(crate::ast::Literal::str(name)))
                            .unwrap_or_else(|| expr.clone()),
                        _ => args
                            .into_iter()
                            .next()
                            .unwrap_or(Expr::Literal(crate::ast::Literal::NIL)),
                    };
                    Ok(Stmt::Goto(target))
                }
                // A value or a slip (`last $v`, `next |$c`) is not a label:
                // the parser keeps that statement as the expression form.
                "last" | "next" | "redo" => match loop_label(node, args) {
                    Ok(label) => Ok(match name.as_str() {
                        "last" => Stmt::Last(label),
                        "next" => Stmt::Next(label),
                        _ => Stmt::Redo(label),
                    }),
                    Err(_) => Ok(Stmt::Expr(lower_expr(names, node)?)),
                },
                // A bare `die` / `fail` throws `$!` again, as the parser has it.
                "die" | "fail" if args.is_empty() => {
                    let default = if name == "die" { "Died" } else { "Failed" };
                    let error = crate::ast::spelled::implicit_error(default);
                    Ok(if name == "die" {
                        Stmt::Die(error)
                    } else {
                        Stmt::Fail(error)
                    })
                }
                "die" => Ok(Stmt::Die(die_argument(args))),
                // `fail("a", "b")`: the arguments as one list, as the parser
                // keeps them (the message joins them, #16356).
                "fail" if args.len() > 1 => Ok(Stmt::Fail(Expr::ArrayLiteral(args))),
                "fail" => Ok(Stmt::Fail(
                    args.into_iter()
                        .next()
                        .unwrap_or(Expr::Literal(crate::ast::Literal::NIL)),
                )),
                // `take(1, 2)`: one list, as the parser keeps it (#16356).
                "take" | "take-rw" if args.len() > 1 => Ok(Stmt::Take(
                    Expr::ArrayLiteral(args),
                    crate::ast::TakeKind::of_name(&name),
                )),
                // `take if $x` stays a call, which dies where it runs.
                "take" | "take-rw" if args.len() == 1 => Ok(Stmt::Take(
                    args.remove(0),
                    crate::ast::TakeKind::of_name(&name),
                )),
                // Without arguments these are the control-flow statements;
                // `proceed |c` / `succeed EXPR` stay calls, as the parser has them.
                "proceed" if args.is_empty() => Ok(Stmt::Proceed),
                "succeed" if args.is_empty() => Ok(Stmt::Succeed),
                // `proceed |c` / `succeed |c`: the parser's guarded transfer.
                "proceed" | "succeed"
                    if matches!(
                        args.as_slice(),
                        [Expr::Unary {
                            op: crate::token_kind::TokenKind::Pipe,
                            ..
                        }]
                    ) =>
                {
                    let slip = args.into_iter().next().expect("one slip argument");
                    let flow = if name == "proceed" {
                        Stmt::Proceed
                    } else {
                        Stmt::Succeed
                    };
                    Ok(crate::parser::slipped_control_stmt(&name, slip, flow))
                }
                _ => Ok(Stmt::Expr(lower_expr(names, node)?)),
            }
        }
        _ => Ok(Stmt::Expr(lower_expr(names, node)?)),
    }
}

/// A comma list of declarations is one source statement whose execution is
/// the declarations in order, with no new lexical scope.
// Cost: O(n), n = declaration operand nodes.
fn lower_comma_declarations(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Option<Stmt>, ParseFailure> {
    if node.class != RakuAstClass::ApplyListInfix {
        return Ok(None);
    }
    let infix = named_child(node, "infix")?;
    if infix.class != RakuAstClass::Infix
        || !matches!(positional_leaf(infix)?.view(), ItemView::Str(op) if op == ",")
    {
        return Ok(None);
    }
    let operands = list_field(node, "operands")?;
    let is_declaration = |value: &Item| {
        matches!(value.view(), ItemView::RakuAst(child) if matches!(child.class,
            RakuAstClass::VarDeclarationSimple
                | RakuAstClass::VarDeclarationSignature
                | RakuAstClass::VarDeclarationTerm
                | RakuAstClass::VarDeclarationConstant))
    };
    // The declarations lead the list; any operands after them are the loose
    // tail (`my $b = 2, my $c = 3, say "$b $c"`).
    let leading = operands
        .iter()
        .take_while(|value| is_declaration(value))
        .count();
    if leading < 2 {
        return Ok(None);
    }
    let mut declarations = Vec::with_capacity(operands.len());
    for (at, value) in operands.iter().enumerate() {
        let ItemView::RakuAst(child) = value.view() else {
            return Err(unsupported(node));
        };
        if at < leading {
            declarations.push(lower_stmt_inner(names, child)?);
        } else {
            declarations.push(Stmt::Expr(lower_expr(names, child)?));
        }
    }
    super::conditional_lower::lower_parsed(
        names,
        crate::ast::parsed::ParsedStmt::CommaDecls(declarations),
    )
    .map(Some)
}

// Cost: O(n + t), n = Native node fields, t = its traits.
fn lower_native(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let mut stmt = lower_class(names, node)?;
    if let Stmt::ClassDecl { is_native, .. } = &mut stmt {
        *is_native = true;
    }
    Ok(stmt)
}

/// The label of a loop node: the name in its `labels => (Label("…"),)` field,
/// which the view writes first. An unlabelled loop has none.
// Cost: O(l), l = labels of the node (one in practice).
fn node_label(node: &RakuAstNode) -> Result<Option<String>, ParseFailure> {
    let Some(field) = node.fields.iter().find(|f| f.name == Some("labels")) else {
        return Ok(None);
    };
    let RakuAstFieldValue::List(items) = &field.value else {
        return Err(unsupported(node));
    };
    match items.first().and_then(rakuast_node_of) {
        Some(label) if label.class == RakuAstClass::Label => Ok(Some(
            if label.fields.iter().any(|field| field.name == Some("name")) {
                leaf_str(label, "name")?
            } else {
                positional_leaf(label)?.to_string_value()
            },
        )),
        Some(_) => Err(unsupported(node)),
        None => Ok(None),
    }
}

/// The label of `last LABEL` / `next LABEL` / `redo LABEL`: its one argument,
/// a name; `None` for the unlabelled call.
// Cost: O(1).
fn loop_label(node: &RakuAstNode, args: Vec<Expr>) -> Result<Option<String>, ParseFailure> {
    match args.as_slice() {
        [] => Ok(None),
        [expr] => super::label_context::expression_name(expr)
            .map(Some)
            .ok_or_else(|| unsupported(node)),
        _ => Err(unsupported(node)),
    }
}

/// Lower `for SOURCE BLOCK` to `Stmt::For`. A plain block (`for @x { … $_ }`)
/// has no explicit parameter and the body sees `$_`. A pointy block's
/// parameters land where the parser puts them: one in `param` / `param_def`
/// (keeping its type and traits), several in `params` / `params_def`.
fn lower_for(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let for_loop = lower_for_loop(names, node)?;
    // `for ... otherwise { ... }` (rakudo 2026.09): the block runs when the loop
    // produced nothing, the loop's own result otherwise -- `(for ...) || do { ... }`.
    let block = super::for_otherwise::otherwise(node);
    let ItemView::RakuAst(otherwise) = block.view() else {
        return Ok(for_loop);
    };
    let body = lower_block(names, otherwise)?;
    Ok(Stmt::Expr(Expr::Binary {
        left: Box::new(Expr::Grouped(Box::new(Expr::DoStmt(Box::new(for_loop))))),
        op: crate::token_kind::TokenKind::OrOr,
        right: Box::new(Expr::DoBlock {
            body,
            label: None,
            origin: crate::ast::DoBlockOrigin::SourceBlock,
        }),
        form: Default::default(),
    }))
}

fn lower_for_loop(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let iterable = lower_expr(names, named_child(node, "source")?)?;
    let mode = match leaf_str(node, "mode")?.as_str() {
        "serial" => crate::ast::ForMode::Normal,
        "hyper" => crate::ast::ForMode::Hyper,
        "race" => crate::ast::ForMode::Race,
        "lazy" => crate::ast::ForMode::Lazy,
        _ => return Err(unsupported(node)),
    };
    let block = named_child(node, "body")?;
    let mut explicit_zero_params = false;
    // Both a Block and a PointyBlock wrap their statements in a `body` Blockoid.
    let mut body = lower_block(names, block)?;
    let returns = super::parameter_signature::block_return_type(names, block)?;
    crate::ast::block_return::attach(&mut body, returns);
    let (param, param_def, params, params_def) = match block.class {
        // A bare block's placeholders (`for 1..8 { $^a + $^b }`) are its signature.
        RakuAstClass::Block => match crate::parser::placeholder_loop_params(&body) {
            Some((param, params, params_def)) => (param, None, params, params_def),
            None => (None, None, Vec::new(), Vec::new()),
        },
        RakuAstClass::PointyBlock => {
            let (mut names, mut defs) = signature_positional_params(names, block)?;
            name_for_unpack_params(&mut names, &mut defs);
            // The parser spells a sigilless loop parameter of a multi-parameter
            // loop by its term key (`-> \k, \v` is `params: ["\\k", "\\v"]`,
            // ADR-12441); the compiler keys the loop variable by that name.
            if defs.len() > 1 {
                for (name, def) in names.iter_mut().zip(&defs) {
                    if def.sigilless && *name == def.name {
                        *name = def.storage_name().into_owned();
                    }
                }
            }
            match defs.len() {
                // `for @x -> { … }`: a pointy block with no signature.
                0 => {
                    explicit_zero_params = true;
                    (None, None, Vec::new(), Vec::new())
                }
                // A lone slurpy (`-> *@a`, `-> *%h`) is kept in `params`, as the
                // parser does; a lone capture (`-> |c`) is the one parameter.
                1 if (!defs[0].slurpy && !defs[0].double_slurpy) || defs[0].sigilless => {
                    (names.into_iter().next(), defs.pop(), Vec::new(), Vec::new())
                }
                _ => (None, None, names, defs),
            }
        }
        _ => return Err(unsupported(node)),
    };
    // `<->`: every parameter is a writable container.
    let rw_block = block.class == RakuAstClass::PointyBlock && has_default_rw(block);
    let uses_block_magic = super::callable_context::uses_block(&body);
    Ok(Stmt::For {
        iterable,
        param,
        param_def: Box::new(param_def),
        params,
        params_def,
        body,
        label: node_label(node)?,
        mode,
        rw_block,
        explicit_zero_params,
        // The modifier form is `StatementModifierFor`, lowered with its
        // statement; a `RakuAst::Statement::For` is the block form.
        is_statement_modifier: false,
        uses_block_magic,
    })
}

/// Whether the signature of the pointy block `block` marks a parameter
/// `default-rw => True` (what `<->` writes).
// Cost: O(p), p = parameters.
fn has_default_rw(block: &RakuAstNode) -> bool {
    let Ok(signature) = named_child(block, "signature") else {
        return false;
    };
    let Ok(parameters) = list_field(signature, "parameters") else {
        return false;
    };
    parameters.iter().any(|parameter| {
        matches!(parameter.view(), ItemView::RakuAst(p)
            if p.fields.iter().any(|f| f.name == Some("default-rw")))
    })
}

/// A `for` loop names its anonymous destructuring parameters apart from a
/// signature's `@` / `__subsig__`: `__for_unpack[_array]` when it is the only
/// parameter, numbered by position among several, as the parser does.
// Cost: O(p), p = parameters.
pub(super) fn name_for_unpack_params(names: &mut [String], defs: &mut [ParamDef]) {
    use crate::parser::{FOR_UNPACK, FOR_UNPACK_ARRAY};
    let several = defs.len() > 1;
    for (index, (name, def)) in names.iter_mut().zip(defs.iter_mut()).enumerate() {
        if def.sub_signature.is_none() || def.slurpy || def.named {
            continue;
        }
        let form = match def.target {
            ParamTarget::Brackets => FOR_UNPACK_ARRAY,
            ParamTarget::Parens => "",
            _ => continue,
        };
        let renamed = if several {
            crate::parser::indexed_unpack_name(form, index)
        } else if form.is_empty() {
            FOR_UNPACK.to_string()
        } else {
            form.to_string()
        };
        def.name = renamed.clone();
        *name = renamed;
    }
}

/// A class declaration's `traits` list, back into mutsu's three fields:
/// `Trait::Is(type => …)` is inheritance, `Trait::Does(…)` is role composition
/// (which mutsu records in BOTH `parents` and `does_parents`), and
/// `Trait::Is(name => "rw")` is the `rw` flag.
#[allow(clippy::type_complexity)]
/// What a class declaration's `traits` say.
struct ClassTraits {
    parents: Vec<String>,
    does_parents: Vec<String>,
    parent_args: Vec<(String, Vec<Expr>)>,
    is_rw: bool,
    is_hidden: bool,
    hidden_parents: Vec<String>,
    /// `is NAME` / `is NAME(ARGS)`: a trait of the program's own.
    custom_traits: Vec<(String, Option<Expr>)>,
    /// `Trait::Trusts(type => B)`: what a `trusts B;` in the body declares.
    trusts: Vec<String>,
}

/// The expression of a class trait's argument: a words quote (`is ctype<long>`)
/// or the parenthesised list of `is trait(ARG)`.
// Cost: O(n), n = size of the argument.
pub(super) fn trait_argument(
    names: &NameScope,
    owner: &RakuAstNode,
    argument: &RakuAstNode,
) -> Result<Expr, ParseFailure> {
    if argument.class == RakuAstClass::QuotedString {
        lower_expr(names, argument)
    } else {
        super::attribute::lower_paren_argument(names, owner, argument)
    }
}

fn class_traits(names: &NameScope, node: &RakuAstNode) -> Result<ClassTraits, ParseFailure> {
    let Some(f) = node.fields.iter().find(|f| f.name == Some("traits")) else {
        return Ok(ClassTraits {
            parents: Vec::new(),
            does_parents: Vec::new(),
            parent_args: Vec::new(),
            is_rw: false,
            is_hidden: false,
            hidden_parents: Vec::new(),
            custom_traits: Vec::new(),
            trusts: Vec::new(),
        });
    };
    let RakuAstFieldValue::List(items) = &f.value else {
        return Err(unsupported(node));
    };
    let mut parents = Vec::new();
    let mut does_parents = Vec::new();
    let mut parent_args = Vec::new();
    let mut is_rw = false;
    let mut is_hidden = false;
    let mut hidden_parents = Vec::new();
    let mut custom_traits = Vec::new();
    let mut trusts = Vec::new();
    for item in items {
        let ItemView::RakuAst(t) = item.view() else {
            return Err(unsupported(node));
        };
        match t.class {
            RakuAstClass::TraitIs => {
                if let Ok(type_node) = named_child(t, "type") {
                    let parent = simple_type_name(names, node, type_node)?;
                    if let Some(args) =
                        super::type_lower::type_application_args(names, node, type_node)?
                    {
                        parent_args.push((parent.clone(), args));
                    }
                    parents.push(parent);
                } else if let Ok(name_node) = named_child(t, "name") {
                    match positional_leaf(name_node)?.view() {
                        ItemView::Str("rw") => is_rw = true,
                        ItemView::Str("hidden") => is_hidden = true,
                        ItemView::Str(s)
                            if matches!(node.class, RakuAstClass::Native | RakuAstClass::Class)
                                && matches!(s, "ctype" | "unsigned" | "nativesize") =>
                        {
                            let argument = match named_child(t, "argument") {
                                Ok(argument) => Some(trait_argument(names, t, argument)?),
                                Err(_) => None,
                            };
                            custom_traits.push((s.to_string(), argument));
                        }
                        // A class can spell a parent as a bare name here.
                        // On a grammar, written parents are already type nodes.
                        ItemView::Str(s)
                            if node.class != RakuAstClass::Grammar
                                && super::decl_traits::is_class_trait(s)
                                && named_child(t, "argument").is_err() =>
                        {
                            parents.push(s.to_string());
                        }
                        ItemView::Str(s) if super::decl_traits::is_class_trait(s) => {
                            let argument = match named_child(t, "argument") {
                                Ok(argument) => {
                                    let value = trait_argument(names, t, argument)?;
                                    // A list `(a, b)` is the parser's grouped array literal.
                                    Some(match value {
                                        Expr::ArrayLiteral(_) => Expr::Grouped(Box::new(value)),
                                        other => other,
                                    })
                                }
                                Err(_) => None,
                            };
                            custom_traits.push((s.to_string(), argument));
                        }
                        _ => return Err(unsupported(node)),
                    }
                } else {
                    return Err(unsupported(node));
                }
            }
            RakuAstClass::TraitWill => {
                custom_traits.push(super::will_trait::lower_complain(names, t)?);
            }
            // `hides B`: B is a parent the class hides, and one it inherits.
            RakuAstClass::TraitHides => {
                let hidden = simple_type_name(names, node, named_child_or_positional(t)?)?;
                parents.push(hidden.clone());
                hidden_parents.push(hidden);
            }
            RakuAstClass::TraitDoes => {
                let type_node = named_child_or_positional(t)?;
                let role = simple_type_name(names, node, type_node)?;
                if let Some(args) =
                    super::type_lower::type_application_args(names, node, type_node)?
                {
                    parent_args.push((role.clone(), args));
                }
                // mutsu's dispatcher reads `parents`, so a composed role has to
                // appear there too — exactly what the parser records.
                parents.push(role.clone());
                does_parents.push(role);
            }
            // A hand-built `Trait::Trusts` is the trait form of a `trusts B;`
            // statement (rakudo deparses it as one in the body).
            RakuAstClass::TraitTrusts => {
                trusts.push(simple_type_name(names, node, named_child(t, "type")?)?);
            }
            _ => return Err(unsupported(node)),
        }
    }
    Ok(ClassTraits {
        parents,
        does_parents,
        parent_args,
        is_rw,
        is_hidden,
        hidden_parents,
        custom_traits,
        trusts,
    })
}

/// `constant X = 5` -> a `Stmt::VarDecl` carrying mutsu's `__constant` marker
/// pair. The package-scoped default spelling is `is_our`; `scope => "my"` is the
/// lexical one. Only the sigilless form round-trips, matching what the
/// view renders.
/// `VarDeclaration::Term` (`my \x = 5`, `my Int \x := $s`) -> the parser's own
/// expansion of a sigilless declaration. Only the default scope round-trips.
// Cost: O(n), n = size of the initializer.
fn lower_term_declaration(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    // `our \x` / `state \x` (#18426); `my` is the default.
    let scope = leaf_str(node, "scope").ok();
    let (is_our, is_state) = match scope.as_deref() {
        None | Some("my") => (false, false),
        Some("our") => (true, false),
        Some("state") => (false, true),
        Some(_) => return Err(unsupported(node)),
    };
    let name = call_name_str(node)?;
    let type_constraint = match named_child(node, "type") {
        Ok(type_node) => Some(simple_type_name(names, node, type_node)?),
        Err(_) => None,
    };
    let init = named_child(node, "initializer")?;
    if init.class == RakuAstClass::InitializerCallAssign {
        let call = named_child_or_positional(init)?;
        let (method, callee, args) = super::dynamic_method::call_assign_initializer(names, call)?;
        if callee.is_some() {
            return Err(unsupported(node));
        }
        // The invocant is the declared type, `Mu` when untyped.
        // The definiteness smiley qualifies the variable, not the type that
        // is constructed (`my Int:D \b .= new: 42` calls `Int.new`).
        let invocant = type_constraint
            .as_deref()
            .map(|t| {
                [":D", ":U", ":_"]
                    .iter()
                    .find_map(|smiley| t.strip_suffix(smiley))
                    .unwrap_or(t)
            })
            .unwrap_or("Mu")
            .to_string();
        let expr = Expr::MethodCall {
            target: Box::new(Expr::BareWord(invocant)),
            name: crate::symbol::Symbol::intern(&method),
            args,
            modifier: None,
            quoted: false,
            sugar: false,
        };
        return super::conditional_lower::lower_sigilless(
            crate::ast::parsed::SigillessSource {
                name,
                expr,
                type_constraint,
                is_state,
                is_our,
                form: crate::ast::parsed::SigillessForm::CallAssign,
                declared_at: Default::default(),
            },
            &|name| super::shadowed_terms::is_declared_term(names, name),
        );
    }
    let form = match init.class {
        RakuAstClass::InitializerAssign => crate::ast::parsed::SigillessForm::Assign,
        RakuAstClass::InitializerBind => crate::ast::parsed::SigillessForm::Bind,
        _ => return Err(unsupported(node)),
    };
    let expr = lower_expr(names, named_child_or_positional(init)?)?;
    super::conditional_lower::lower_sigilless(
        crate::ast::parsed::SigillessSource {
            name,
            expr,
            type_constraint,
            is_state,
            is_our,
            form,
            declared_at: Default::default(),
        },
        &|name| super::shadowed_terms::is_declared_term(names, name),
    )
}

/// `Term::TopicCall` over a method call with the `.=` dispatch (`.= meth`
/// written with no target) as the typed node the parser builds for it;
/// `None` for any other topic call.
// Cost: O(n), n = size of the call.
fn topic_dotty_node(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Option<crate::ast::parsed::CompoundAssign>, ParseFailure> {
    let call = named_child_or_positional(node)?;
    if !is_method_call(call) || dispatch_modifier(call)? != Some('=') {
        return Ok(None);
    }
    let source = match lower_method_postfix(names, Expr::Var("_".to_string()), call)? {
        Expr::MethodCall {
            target,
            name,
            args,
            quoted,
            ..
        } => Expr::MethodCall {
            target,
            name,
            args,
            modifier: None,
            quoted,
            sugar: false,
        },
        _ => return Err(unsupported(node)),
    };
    Ok(Some(crate::ast::parsed::CompoundAssign {
        target: Expr::Var("_".to_string()),
        op: ".".to_string(),
        meta: crate::ast::parsed::CompoundMeta::TopicDotty,
        source,
    }))
}

/// `ApplyDottyInfix(left, DottyInfix::CallAssign, Call::Method)` -> the
/// parser's `.=` expansion. As a statement, `$_ .= meth` is the topic form that
/// can write through a read-only whole-container topic.
// Cost: O(n), n = size of the target and the arguments.
pub(super) fn lower_dotty_assign(
    names: &NameScope,
    node: &RakuAstNode,
    as_statement: bool,
) -> Result<Expr, ParseFailure> {
    Ok(match dotty_parts(names, node)? {
        Dotty::Call(call) => call,
        Dotty::Assign(compound) => {
            super::compound::lower::lower_dotty(compound, as_statement, &|name| {
                super::shadowed_terms::is_declared_term(names, name)
            })
        }
    })
}

/// [`lower_dotty_assign`] written as a statement, which a type object's `.=`
/// (`C .= new`) lowers to the assignment to it.
// Cost: O(n), n = size of the target and the arguments.
fn lower_dotty_statement(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    Ok(match dotty_parts(names, node)? {
        Dotty::Call(call) => Stmt::Expr(call),
        Dotty::Assign(compound) => {
            super::compound::lower::lower_dotty_statement(compound, &|name| {
                super::shadowed_terms::is_declared_term(names, name)
            })
        }
    })
}

/// What an `ApplyDottyInfix` reads as: the method call itself (`TERM .meth`),
/// or the typed `.=` node.
enum Dotty {
    Call(Expr),
    Assign(crate::ast::parsed::CompoundAssign),
}

// Cost: O(n), n = size of the target and the arguments.
fn dotty_parts(names: &NameScope, node: &RakuAstNode) -> Result<Dotty, ParseFailure> {
    let target = lower_expr(names, named_child(node, "left")?)?;
    let call = named_child(node, "right")?;
    // `TERM .meth`: the dotty infix call is the method call itself.
    if named_child(node, "infix")?.class == RakuAstClass::DottyInfixCall {
        if !is_method_call(call) && !super::dynamic_method::is_dynamic(call) {
            return Err(unsupported(node));
        }
        return Ok(Dotty::Call(lower_method_postfix(names, target, call)?));
    }
    let template = if call.class == RakuAstClass::MetaPostfixHyper {
        let inner = named_child_or_positional(call)?;
        if !is_method_call(inner) {
            return Err(unsupported(node));
        }
        let (name, quoted) = if inner.class == RakuAstClass::CallQuotedMethod {
            (quoted_method_name(inner)?, true)
        } else {
            (call_name_str(inner)?, false)
        };
        Expr::HyperMethodCall {
            target: Box::new(Expr::Literal(crate::ast::Literal::NIL)),
            name: crate::symbol::Symbol::intern(&name),
            args: arg_exprs(names, inner)?,
            // The method of `@a>>.=uc` carries the `.=` dispatch itself.
            modifier: dispatch_modifier(inner)?.filter(|m| *m != '='),
            quoted,
        }
    } else {
        if !is_method_call(call) && !super::dynamic_method::is_dynamic(call) {
            return Err(unsupported(node));
        }
        // The call over a placeholder invocant; each target the expansion reaches
        // gets its own copy.
        lower_method_postfix(names, Expr::Literal(crate::ast::Literal::NIL), call)?
    };
    let call = super::dotty_assign::retarget_dotty_call(&template, target.clone());
    Ok(Dotty::Assign(crate::ast::parsed::CompoundAssign {
        target,
        op: ".".to_string(),
        meta: crate::ast::parsed::CompoundMeta::Dotty,
        source: call,
    }))
}

fn lower_constant(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    // `constant X is export`: the trait is the declaration's export flag.
    let (stripped, header) = super::package_header::strip(names, node, true)?;
    let (stripped, custom_traits) = super::decl_traits::take_is_traits(names, &stripped)?;
    if stripped.fields.iter().any(|f| f.name == Some("traits")) {
        return Err(unsupported(node));
    }
    let node = &stripped;
    let (is_export, export_tags) = match header.export_tags {
        Some(tags) => (true, tags),
        None => (false, Vec::new()),
    };
    let written = leaf_str(node, "name")?;
    // The parser strips a `$` sigil into `__constant_sigil` and keeps the
    // others in the name.
    let (name, sigil) = match written.chars().next() {
        _ if written.starts_with("term:<") && written.ends_with('>') => {
            let term = &written["term:<".len()..written.len() - 1];
            if !term.starts_with(['$', '@', '%', '&']) {
                // A sigilless term constant keeps its `term:<...>` spelling,
                // the name the parser records for it.
                (written, "")
            } else {
                (term.to_string(), "")
            }
        }
        Some('$') => (written[1..].to_string(), "$"),
        Some('@') => (written.clone(), "@"),
        Some('%') => (written.clone(), "%"),
        Some('&') => (written.clone(), "&"),
        _ => (written, ""),
    };
    let is_our = match node.fields.iter().find(|f| f.name == Some("scope")) {
        None => true,
        Some(_) => match leaf_str(node, "scope")?.as_str() {
            "my" => false,
            _ => return Err(unsupported(node)),
        },
    };
    let init = named_child(node, "initializer")?;
    // A constant runs `:=` the same as `=`.
    if !matches!(
        init.class,
        RakuAstClass::InitializerAssign | RakuAstClass::InitializerBind
    ) {
        return Err(unsupported(node));
    }
    let expr = lower_expr(names, named_child_or_positional(init)?)?;
    let type_constraint = match node.fields.iter().find(|f| f.name == Some("type")) {
        Some(f) => Some(super::type_lower::return_constraint(
            names,
            node,
            child_node(&f.value)?,
        )?),
        None => None,
    };
    Ok(Stmt::VarDecl {
        marks: Default::default(),
        anonymous: false,
        name,
        expr,
        type_constraint,
        is_state: false,
        is_our,
        is_dynamic: false,
        is_export,
        export_tags,
        custom_traits,
        has_initializer: true,
        constant: Some(crate::ast::ConstantSigil::from_sigil(
            sigil.bytes().next().unwrap_or(0),
        )),
        bind: None,
        where_constraint: None,
    })
}

/// A `StatementPrefix::Phaser::<Kind>` -> `Stmt::Phaser`.
///
/// One kind is deliberately absent: `PRE`/`POST` — rakudo wraps their block in
/// a call (the phaser's child is an `ApplyPostfix`, not a `Block`), and mutsu
/// also keeps a source-text condition for the `X::Phaser::PrePost` message, so
/// the view refuses them and nothing lowered can be one.
///
/// `BEGIN` runs at *compile* time, which the re-entrant carrier this lowering
/// feeds did not do — it ran the phaser in statement position, so
/// `EVAL(Q{my $x = 0; BEGIN { $x = 1 }; $x}.AST)` answered 1 where raku and
/// mutsu's own direct execution both answer 0, and lowering it was refused
/// outright. Both EVAL carriers now run `run_toplevel_begin_phasers` — the same
/// compile-time pass the mainline pipeline uses — before
/// `reorder_phasers_for_eval` handles `CHECK`/`INIT`, so `BEGIN` lowers like any
/// other kind.
fn lower_phaser(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    // A `BEGIN` that ran when `Str.AST` parsed it does not run again: only
    // what it left is written (ADR-18342 D3, D5).
    let ran = super::origin::begin_ran_left(node);
    let kind = phaser_kind(node)?;
    let child = named_child_or_positional(node)?;
    let bare = child.class != RakuAstClass::Block;
    let body = super::bare_prefix::lower_body(names, child)?;
    let phaser = Stmt::Phaser {
        spans: Default::default(),
        kind,
        body,
        condition: None,
        // A hand-built RakuAST tree is lowered and run at run time, like an
        // `EVAL`, so its ENDs install where execution reaches them rather than
        // at a source position of the main compunit. One converted from the
        // parser's tree keeps its number (see `origin`).
        end_index: super::origin::end_index_of(node),
        bare,
        scope: 0,
    };
    Ok(match ran {
        Some(left) => {
            let value = super::origin::begin_ran_value(node).map(crate::ast::Literal::from);
            let left: Vec<(String, crate::ast::Literal)> = left
                .into_iter()
                .map(|(name, value)| (name, crate::ast::Literal::from(value)))
                .collect();
            Stmt::ran_begin_replay(&phaser, &left, value.as_ref())
        }
        None => phaser,
    })
}

/// The kind of the `StatementPrefix::Phaser::*` node `node`.
// Cost: O(1).
fn phaser_kind(node: &RakuAstNode) -> Result<crate::ast::PhaserKind, ParseFailure> {
    use crate::ast::PhaserKind;
    let kind = match node.class {
        RakuAstClass::StatementPrefixPhaserBegin => PhaserKind::Begin,
        RakuAstClass::StatementPrefixPhaserCheck => PhaserKind::Check,
        RakuAstClass::StatementPrefixPhaserInit => PhaserKind::Init,
        RakuAstClass::StatementPrefixPhaserEnd => PhaserKind::End,
        RakuAstClass::StatementPrefixPhaserEnter => PhaserKind::Enter,
        RakuAstClass::StatementPrefixPhaserLeave => PhaserKind::Leave,
        RakuAstClass::StatementPrefixPhaserKeep => PhaserKind::Keep,
        RakuAstClass::StatementPrefixPhaserUndo => PhaserKind::Undo,
        RakuAstClass::StatementPrefixPhaserFirst => PhaserKind::First,
        RakuAstClass::StatementPrefixPhaserNext => PhaserKind::Next,
        RakuAstClass::StatementPrefixPhaserLast => PhaserKind::Last,
        RakuAstClass::StatementPrefixPhaserQuit => PhaserKind::Quit,
        RakuAstClass::StatementPrefixPhaserClose => PhaserKind::Close,
        _ => return Err(unsupported(node)),
    };
    Ok(kind)
}

/// A package body as the parser leaves it: the `method`s declared in its
/// nested blocks and routine bodies hoisted into it (the view rendered
/// them where they were written, `nested_methods::unhoist`).
pub(super) fn lower_package_body(mut body: Vec<Stmt>) -> Vec<Stmt> {
    super::nested_methods::hoist(&mut body);
    crate::ast::bare_attributes::resolve_body(&mut body);
    body
}

/// The `trusts B;` statements a package's `Trait::Trusts` traits stand for,
/// placed ahead of the body's own statements.
// Cost: O(b + t), b = body statements, t = trusted types.
fn prepend_trusts(body: &mut Vec<Stmt>, trusts: Vec<String>) {
    if trusts.is_empty() {
        return;
    }
    let mut stmts: Vec<Stmt> = trusts
        .into_iter()
        .map(|name| Stmt::TrustsDecl {
            name: crate::symbol::Symbol::intern(&name),
        })
        .collect();
    stmts.append(body);
    *body = stmts;
}

/// `class NAME { … }` -> `Stmt::ClassDecl`. The body is a `Block` whose
/// statements are the class body (methods, attributes, …), lowered by the same
/// statement dispatch. Only the plain form round-trips: the view refuses
/// to *read* a class with inheritance, scope, a repr, or traits, so nothing
/// lowered here can carry them either.
fn lower_class(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let retained = super::role_header::retained_name(node)?;
    let head = package_head(names, node, || {
        retained.unwrap_or_else(crate::parser::next_anon_class_name)
    })?;
    let mut body = lower_package_body(lower_block(names, named_child(node, "body")?)?);
    let ClassTraits {
        mut parents,
        does_parents,
        mut parent_args,
        is_rw: class_is_rw,
        is_hidden,
        mut hidden_parents,
        custom_traits: mut written_traits,
        trusts,
    } = class_traits(names, node)?;
    prepend_trusts(&mut body, trusts);
    let mut body_parents = Vec::new();
    for parent in super::role::take_also_is_parents(&head.name, &mut body) {
        crate::parser::push_also_is_parent(
            &mut parents,
            &mut body_parents,
            &mut parent_args,
            &mut false,
            &mut hidden_parents,
            parent,
        );
    }
    let also = super::also_statements::take(&mut body);
    let class_is_rw = also.is_rw || class_is_rw;
    let is_hidden = also.is_hidden || is_hidden;
    written_traits.extend(also.custom_traits);
    let repr = written_repr(node)?;
    let name_expr = match node.fields.iter().any(|f| f.name == Some("name")) {
        true => super::symbolic_deref::lower_declarator_name(names, named_child(node, "name")?)?
            .map(|(_, expr)| expr),
        false => None,
    };
    Ok(head.finish(Stmt::ClassDecl {
        spans: Default::default(),
        name: crate::symbol::Symbol::intern(&head.name),
        name_expr,
        parents,
        class_is_rw,
        is_hidden,
        is_lexical: head.is_lexical,
        hidden_parents,
        does_parents,
        repr,
        body,
        language_version: crate::parser::current_language_version(),
        custom_traits: written_traits,
        is_unit: head.is_unit,
        is_native: false,
        export_tags: None,
        marks: Default::default(),
        implicit_grammar_parent: false,
        is_grammar: false,
        // Lowering is the parser's counterpart, so the declaration gets its
        // own site id as a parsed one does: a lexical class is registered
        // under a name mangled with it, which is what keeps it lexical.
        decl_id: crate::ast::next_class_decl_id(),
        parent_args,
        body_parents,
    }))
}

/// What a package declaration node (`class`, `grammar`, `role`) says about its
/// own name and scope.
pub(super) struct PackageHead {
    /// The registry name: the source name, or, when the node has none
    /// (`class { }`), a fresh internal one minted as the parser mints it.
    pub name: String,
    pub is_lexical: bool,
    /// Written `unit class A;`: the rest of the file is its body.
    pub is_unit: bool,
    /// Written with the empty name (`class :: { }`): an `anon` scope over the
    /// name `::`. The parser marks such a declaration, so lowering does too.
    pub colons: bool,
    /// Written `class ::Name`: the name's leading empty part.
    pub leading_colons: bool,
    /// Written `class Name::`: the name's trailing empty part.
    pub trailing_colons: bool,
    /// Written with a registered `EXPORTHOW::DECLARE` declarator: its keyword.
    pub declarator: Option<String>,
    /// Written `anon class Name`: built but not installed under its name.
    pub anon: bool,
}

impl PackageHead {
    /// `stmt`, the declaration built from this head, marked and renamed the
    /// way the parser marks a named `anon` declaration.
    // Cost: O(k), k = length of the name.
    pub(super) fn finish(&self, mut stmt: Stmt) -> Stmt {
        if let Stmt::ClassDecl { marks, .. } | Stmt::RoleDecl { marks, .. } = &mut stmt {
            marks.colons = self.colons;
            marks.leading_colons = self.leading_colons && !self.colons;
            marks.trailing_colons = self.trailing_colons;
            if self.declarator.is_some() {
                marks.declarator = self.declarator.clone();
            }
        }
        if self.anon {
            crate::parser::mark_anon_package_stmt(&mut stmt);
        }
        stmt
    }
}

/// `class N:: { }`: the name without its trailing empty part.
// Cost: O(k), k = length of the name.
fn trailing_colons_name(node: &RakuAstNode) -> Option<String> {
    match name_parts::name_shape(named_child(node, "name").ok()?)? {
        NameShape::Stash(stash) if stash != "::" => stash.strip_suffix("::").map(str::to_string),
        _ => None,
    }
}

// Cost: O(k), k = length of the name.
pub(super) fn package_head(
    names: &NameScope,
    node: &RakuAstNode,
    fresh: impl FnOnce() -> String,
) -> Result<PackageHead, ParseFailure> {
    let scope = match node.fields.iter().find(|f| f.name == Some("scope")) {
        Some(_) => Some(leaf_str(node, "scope")?),
        None => None,
    };
    match scope.as_deref() {
        // `anon class { }`: a nameless package, minted a fresh internal name.
        Some("anon") if !node.fields.iter().any(|f| f.name == Some("name")) => Ok(PackageHead {
            name: fresh(),
            is_lexical: false,
            is_unit: false,
            colons: false,
            leading_colons: false,
            trailing_colons: false,
            declarator: super::declare_how::marker(node)?,
            anon: true,
        }),
        Some("anon") => match name_parts::name_shape(named_child(node, "name")?) {
            Some(NameShape::Stash(stash)) if stash == "::" => Ok(PackageHead {
                name: fresh(),
                is_lexical: false,
                is_unit: false,
                colons: true,
                leading_colons: false,
                trailing_colons: false,
                declarator: super::declare_how::marker(node)?,
                anon: false,
            }),
            Some(NameShape::Identifier(_)) => Ok(PackageHead {
                name: call_name_str(node)?,
                is_lexical: false,
                is_unit: false,
                colons: false,
                leading_colons: false,
                trailing_colons: false,
                declarator: super::declare_how::marker(node)?,
                anon: true,
            }),
            _ => Err(unsupported(node)),
        },
        // `my class :: { }` (a lexical class written as a term): nameless,
        // like `anon class :: { }`, but kept `my`.
        Some("my")
            if named_child(node, "name").is_ok_and(
                |n| matches!(name_parts::name_shape(n), Some(NameShape::Stash(s)) if s == "::"),
            ) =>
        {
            Ok(PackageHead {
                name: fresh(),
                is_lexical: true,
                is_unit: false,
                colons: true,
                leading_colons: false,
                trailing_colons: false,
                declarator: super::declare_how::marker(node)?,
                anon: false,
            })
        }
        None | Some("my" | "our" | "unit") => Ok(PackageHead {
            name: if let Some(name) = trailing_colons_name(node) {
                name
            } else if node.fields.iter().any(|f| f.name == Some("name")) {
                super::routine_lower::declarator_name(names, node)?.0
            } else {
                fresh()
            },
            trailing_colons: trailing_colons_name(node).is_some(),
            is_lexical: scope.as_deref() == Some("my"),
            is_unit: scope.as_deref() == Some("unit"),
            colons: false,
            leading_colons: node
                .fields
                .iter()
                .find(|f| f.name == Some("name"))
                .is_some_and(|f| match &f.value {
                    RakuAstFieldValue::Node(v) => matches!(
                        v.view(),
                        ItemView::RakuAst(n) if name_parts::has_leading_empty(n)
                            && !matches!(
                                name_parts::name_shape(n),
                                Some(NameShape::Indirect { .. })
                            )
                    ),
                    _ => false,
                }),
            declarator: super::declare_how::marker(node)?,
            anon: false,
        }),
        Some(_) => Err(unsupported(node)),
    }
}

/// The representation a class or grammar node names (`is repr('P6opaque')`).
// Cost: O(1), a node has a handful of fields.
fn written_repr(node: &RakuAstNode) -> Result<Option<String>, ParseFailure> {
    if !node.fields.iter().any(|f| f.name == Some("repr")) {
        return Ok(None);
    }
    leaf_str(node, "repr").map(Some)
}

fn lower_grammar(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let retained = super::role_header::retained_name(node)?;
    let head = package_head(names, node, || {
        retained.unwrap_or_else(crate::parser::next_anon_grammar_name)
    })?;
    let mut body = lower_package_body(lower_block(names, named_child(node, "body")?)?);
    let ClassTraits {
        mut parents,
        does_parents,
        mut parent_args,
        is_rw,
        is_hidden,
        mut hidden_parents,
        custom_traits: mut written_traits,
        trusts,
    } = class_traits(names, node)?;
    prepend_trusts(&mut body, trusts);
    let also = super::also_statements::take(&mut body);
    let is_hidden = also.is_hidden || is_hidden;
    written_traits.extend(also.custom_traits);
    // With no written parent a grammar inherits `Grammar`, which the parser
    // puts first in `parents`, before any composed role.
    let mut implicit_grammar_parent = parents.iter().all(|p| does_parents.contains(p));
    if implicit_grammar_parent {
        parents.insert(0, "Grammar".to_string());
    }
    // `also is Base;` leaves the body for the parents, as the parser does it,
    // so the body-positioned parent is resolved after the body's `use` ran.
    let mut body_parents = Vec::new();
    for parent in super::role::take_also_is_parents(&head.name, &mut body) {
        crate::parser::push_also_is_parent(
            &mut parents,
            &mut body_parents,
            &mut parent_args,
            &mut implicit_grammar_parent,
            &mut hidden_parents,
            parent,
        );
    }
    Ok(head.finish(Stmt::ClassDecl {
        spans: Default::default(),
        name: crate::symbol::Symbol::intern(&head.name),
        name_expr: None,
        parents,
        class_is_rw: is_rw || also.is_rw,
        is_hidden,
        is_lexical: head.is_lexical,
        hidden_parents,
        does_parents,
        repr: written_repr(node)?,
        body,
        language_version: crate::parser::current_language_version(),
        custom_traits: written_traits,
        is_unit: head.is_unit,
        is_native: false,
        export_tags: None,
        marks: Default::default(),
        implicit_grammar_parent,
        is_grammar: true,
        decl_id: crate::ast::next_class_decl_id(),
        parent_args,
        body_parents,
    }))
}

/// `(my, our)` of a regex declaration's `scope`.
fn regex_declaration_scope(node: &RakuAstNode) -> Result<(bool, bool), ParseFailure> {
    Ok(match node.fields.iter().find(|f| f.name == Some("scope")) {
        None => (false, false),
        Some(_) => match leaf_str(node, "scope")?.as_str() {
            "my" => (true, false),
            "our" => (false, true),
            "has" => (false, false),
            _ => return Err(unsupported(node)),
        },
    })
}

fn lower_regex_declaration(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    if !node.fields.iter().any(|f| f.name == Some("name")) {
        return Ok(Stmt::Expr(lower_anon_regex_declaration(names, node)?));
    }
    let (node_without_header, header) = super::package_header::strip(names, node, true)?;
    if !header.adverbs.is_empty() {
        return Err(unsupported(node));
    }
    let (is_export, export_tags) = match header.export_tags {
        None => (false, Vec::new()),
        Some(tags) if tags == ["DEFAULT"] => (true, Vec::new()),
        Some(tags) => (true, tags),
    };
    let node = &node_without_header;
    let custom_traits = super::regex_declaration::lower_traits(names, node)?;
    let name = call_name_str(node)?;
    let body = named_child(node, "body")?;
    let declaration_kind = match node.class {
        RakuAstClass::RegexDeclaration => crate::regex_tree::RegexDeclKind::Regex,
        RakuAstClass::TokenDeclaration => crate::regex_tree::RegexDeclKind::Token,
        RakuAstClass::RuleDeclaration => crate::regex_tree::RegexDeclKind::Rule,
        _ => return Err(unsupported(node)),
    };
    let multiness = match node.fields.iter().find(|f| f.name == Some("multiness")) {
        None => String::new(),
        Some(_) => leaf_str(node, "multiness")?,
    };
    if !matches!(multiness.as_str(), "" | "multi" | "proto") {
        return Err(unsupported(node));
    }
    // `proto token t {*}`: only the dispatcher, whose body is `{*}`.
    if multiness == "proto" {
        if body.class != RakuAstClass::OnlyStar || !custom_traits.is_empty() {
            return Err(unsupported(node));
        }
        let (is_my, is_our) = regex_declaration_scope(node)?;
        return Ok(Stmt::ProtoToken {
            name: crate::symbol::Symbol::intern(&name),
            param_defs: signature_positional_params(names, node)?.1,
            regex_kind: declaration_kind,
            is_my,
            is_our,
        });
    }
    let tree = RegexTree {
        body: lower_regex_node(names, body)?,
        match_immediately: false,
        adverbs: Vec::new(),
        declaration_kind: Some(declaration_kind),
        name_written: crate::regex_tree::no_written_name(),
    };
    let source = tree.to_source();
    let execution_pattern = match node.class {
        RakuAstClass::RegexDeclaration => source,
        RakuAstClass::TokenDeclaration => {
            crate::regex_source_scan::behind_adverbs(":ratchet ", &source)
        }
        RakuAstClass::RuleDeclaration => {
            let pattern = crate::parser::inject_implicit_rule_ws(&source);
            let pattern = crate::parser::inject_separator_ws(&pattern);
            crate::regex_source_scan::behind_adverbs(":ratchet ", &pattern)
        }
        _ => unreachable!("declaration kind was checked above"),
    };
    let value = super::regex_declaration::restore_source(
        node,
        crate::ast::regex_lit::RegexLit::plain(execution_pattern).with_source_tree(tree.clone()),
    )?;
    let body = vec![Stmt::Expr(Expr::Literal(crate::ast::Literal::regex_lit(
        value,
    )))];
    let source_regex = Some(tree);
    let (params, param_defs) = signature_positional_params(names, node)?;
    let (is_my, is_our) = regex_declaration_scope(node)?;
    let multi = multiness == "multi";
    match node.class {
        RakuAstClass::RegexDeclaration | RakuAstClass::TokenDeclaration => Ok(Stmt::TokenDecl {
            name: crate::symbol::Symbol::intern(&name),
            params,
            param_defs,
            body,
            source_regex,
            regex_kind: if node.class == RakuAstClass::RegexDeclaration {
                crate::regex_tree::RegexDeclKind::Regex
            } else {
                crate::regex_tree::RegexDeclKind::Token
            },
            multi,
            is_my,
            is_our,
            is_export,
            export_tags,
            custom_traits,
        }),
        RakuAstClass::RuleDeclaration => Ok(Stmt::RuleDecl {
            name: crate::symbol::Symbol::intern(&name),
            params,
            param_defs,
            body,
            source_regex,
            multi,
            is_export,
            export_tags,
            custom_traits,
            is_my,
            is_our,
        }),
        _ => Err(unsupported(node)),
    }
}

/// `role NAME { … }` -> `Stmt::RoleDecl`. A role's body is a `RoleBody` (not a
/// plain `Block`) wrapping the `Blockoid`, matching what the view renders.
/// Parameterised roles, export, `is rw`, and traits are refused on the read
/// side, so nothing lowered here carries them.
/// `method NAME (…) { … }` -> `Stmt::MethodDecl`, the `Method` counterpart of
/// [`lower_sub`]. The return type comes back through the same
/// `signature.returns` / `Trait::Returns` / `Trait::Of` reading `lower_sub`
/// uses, so all three spellings the view renders lower back.
/// `module M { … }` / `package P { … }` -> `Stmt::Package`. raku names the
/// declarator with the class, so the keyword comes back from `node.class`
/// rather than from a field. `grammar` is refused on the read side (its body
/// holds regex declarations this layer does not model), so nothing lowered
/// here is one.
fn lower_package(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let kind = match node.class {
        RakuAstClass::Module => crate::ast::PackageKind::Module,
        RakuAstClass::Package => crate::ast::PackageKind::Package,
        _ => return Err(unsupported(node)),
    };
    let scope = match node.fields.iter().find(|f| f.name == Some("scope")) {
        Some(_) => leaf_str(node, "scope")?,
        None => "our".to_string(),
    };
    if !matches!(scope.as_str(), "our" | "my" | "unit") {
        return Err(unsupported(node));
    }
    let mut body = lower_package_body(lower_block(names, named_child(node, "body")?)?);
    let mut custom_traits = super::package_traits::lower(names, node)?;
    // The body of a `unit` package is the rest of the unit, where the trait may
    // name what an earlier statement declares: it stays in its place there.
    if scope != "unit" {
        custom_traits.extend(super::also_statements::take_for_package(&mut body));
    }
    Ok(Stmt::Package {
        name: crate::symbol::Symbol::intern(&call_name_str(node)?),
        body,
        kind,
        custom_traits,
        is_unit: scope == "unit",
        is_my: scope == "my",
        decl_id: crate::ast::next_class_decl_id(),
        spans: None,
    })
}

/// `RakuAST::Type::Enum(name, term)` -> the existing enum declaration path.
/// The source form is recovered from the term node because the internal AST
/// stores only normalized variants for execution.
fn lower_enum(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let (node, is_my, is_export, export_tags) =
        super::package_header::strip_scope_and_export(names, node)?;
    let (node, complaint) = super::will_trait::take_complain(names, &node)?;
    let (node, custom_traits) = super::decl_traits::take_is_traits(names, &node)?;
    let (node, roles) = take_does_roles(names, &node)?;
    let node = &node;
    let name = call_name_str(node)?;
    let base_type = match node.fields.iter().find(|f| f.name == Some("of")) {
        Some(field) => Some(simple_type_name(names, node, child_node(&field.value)?)?),
        None => None,
    };
    let (variants, variant_form) = super::enum_term::lower_enum_term(names, node)?;
    Ok(Stmt::EnumDecl {
        spans: Default::default(),
        name: crate::symbol::Symbol::intern(&name),
        variants,
        variant_form,
        is_export,
        export_tags,
        is_my,
        base_type,
        roles,
        custom_traits,
        complaint: complaint.map(Box::new),
        language_version: crate::parser::current_language_version(),
        decl_id: crate::ast::next_class_decl_id(),
    })
}

/// `subset S of T where P` -> `Stmt::SubsetDecl`. An explicit base type arrives
/// as the single `Trait::Of` entry of the `traits` list; a `subset` that writes
/// no `of` carries no `traits` field at all and takes the implied `Any`. Any
/// other trait is a shape the view never produced.
fn lower_subset(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let (node, is_my, is_export, export_tags) =
        super::package_header::strip_scope_and_export(names, node)?;
    let node = &node;
    // `subset :: where ...` names itself as the parser does.
    let name = match name_parts::name_shape(named_child(node, "name")?) {
        Some(NameShape::Stash(stash)) if stash == "::" => crate::parser::mint_anon_subset_name(),
        _ => call_name_str(node)?,
    };
    let predicate = match node.fields.iter().find(|f| f.name == Some("where")) {
        Some(f) => Some(lower_expr(names, child_node(&f.value)?)?),
        None => None,
    };
    let mut base = ("Any".to_string(), false);
    let mut is_traits: Vec<Item> = Vec::new();
    if node.fields.iter().any(|f| f.name == Some("traits")) {
        for item in list_field(node, "traits")? {
            let ItemView::RakuAst(t) = item.view() else {
                return Err(unsupported(node));
            };
            match t.class {
                RakuAstClass::TraitOf => {
                    base = (
                        simple_type_name(names, node, named_child_or_positional(t)?)?,
                        true,
                    );
                }
                RakuAstClass::TraitIs | RakuAstClass::TraitWill => is_traits.push(item.clone()),
                _ => return Err(unsupported(node)),
            }
        }
    }
    let (base, base_is_explicit) = base;
    let custom_traits = if is_traits.is_empty() {
        Vec::new()
    } else {
        let holder = RakuAstNode {
            origin: Default::default(),
            class: node.class,
            fields: vec![super::RakuAstField {
                name: Some("traits"),
                value: super::RakuAstFieldValue::List(is_traits),
            }],
        };
        super::decl_traits::lower(names, &holder)?.0
    };
    Ok(Stmt::SubsetDecl {
        spans: Default::default(),
        name: crate::symbol::Symbol::intern(&name),
        base,
        base_is_explicit,
        predicate,
        version: crate::parser::current_language_version(),
        is_export,
        export_tags,
        custom_traits,
        is_my,
        decl_id: crate::ast::next_class_decl_id(),
    })
}

/// `multiness => "multi"`. A `proto` carries a `{*}` body shape mutsu keeps in
/// a separate `Stmt::ProtoDecl`, so it stays the boundary.
pub(super) fn multiness(node: &RakuAstNode) -> Result<bool, ParseFailure> {
    match node.fields.iter().find(|f| f.name == Some("multiness")) {
        None => Ok(false),
        Some(_) => match leaf_str(node, "multiness")?.as_str() {
            "multi" => Ok(true),
            // `only` is the default dispatch: the same declaration as no word.
            "only" => Ok(false),
            _ => Err(unsupported(node)),
        },
    }
}

fn lower_method(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let _method_scope = super::underscore_bindings::MethodScope::enter(true);
    let (name, name_expr) = super::routine_lower::declarator_name(names, node)?;
    let (params, mut param_defs) = signature_positional_params(names, node)?;
    let mut is_traits = super::routine_traits::IsTraits::default();
    let (return_type, mut custom_traits) = routine_return_type(names, node, Some(&mut is_traits))?;
    // The parser keeps a method's `is default` and `is DEPRECATED` in fields of
    // their own, not among its custom traits.
    let is_default_candidate = custom_traits
        .iter()
        .any(|(t, a)| t == "default" && a.is_none());
    let deprecated_message = custom_traits
        .iter()
        .find_map(|(t, _)| super::routine_traits::deprecated_message(t).map(str::to_string));
    custom_traits.retain(|(t, arg)| {
        t != "default"
            && (super::routine_traits::deprecated_message(t).is_none()
                // The expression of a message evaluated at declaration time.
                || (t == "DEPRECATED" && arg.is_some()))
    });
    if is_traits.assoc.is_some() || is_traits.precedence.is_some() {
        return Err(unsupported(node));
    }
    // `scope => "my"` / `"our"`; a plain method or submethod has none.
    let (is_our, is_my) = match node.fields.iter().find(|f| f.name == Some("scope")) {
        None => (false, false),
        Some(_) => match (leaf_str(node, "scope")?.as_str(), node.class) {
            ("our", RakuAstClass::Method | RakuAstClass::Submethod) => (true, false),
            ("my", RakuAstClass::Method | RakuAstClass::Submethod) => (false, true),
            ("has" | "anon", RakuAstClass::Method | RakuAstClass::Submethod) => (false, false),
            _ => return Err(unsupported(node)),
        },
    };
    let mut body = lower_routine_stmts(
        names,
        named_child_or_positional(named_child(node, "body")?)?,
    )?;
    super::routine_source::retain(names, node, &mut body)?;
    let handles = super::routine_source::handle_specs(&body).ok_or_else(|| unsupported(node))?;
    crate::ast::does_target::mark_does_targets(&name, &mut param_defs, &body);
    crate::ast::slurpy_elems::mark_exposed_slurpies(&mut param_defs, &body);
    // The routine a slang's action worked on at parse time is the method the
    // class installs (ADR-19903).
    if let Some(stand_in) = crate::rakuast::model_hooks::minted_stand_in(node) {
        custom_traits.push((
            crate::rakuast::model_hooks::MINTED_ROUTINE_TRAIT.to_string(),
            Some(crate::ast::Expr::Host(stand_in)),
        ));
    }
    Ok(Stmt::MethodDecl {
        is_hidden_from_backtrace: is_traits.is_hidden_from_backtrace,
        nested_capture_index: None,
        nested_capture_names: Vec::new(),
        nested_capture_subs: Vec::new(),
        spans: Default::default(),
        value_prototype: None,
        name: crate::symbol::Symbol::intern(&name),
        name_expr,
        params,
        param_defs,
        body,
        multi: multiness(node)?,
        is_rw: is_traits.is_rw,
        is_raw: is_traits.is_raw,
        is_private: bool_field(node, "private")?,
        is_our,
        is_my,
        // raku names the declarator with the class, so `submethod` comes back
        // from `node.class` rather than from a field.
        is_submethod: node.class == RakuAstClass::Submethod,
        return_type,
        is_default_candidate,
        deprecated_message,
        handles,
        custom_traits,
        is_export: !is_traits.export_tags.is_empty(),
        export_tags: is_traits.export_tags,
    })
}

/// A routine's return type, from either spelling: `signature.returns` (the
/// `-->` arrow) or a `traits => (Trait::Returns|Trait::Of(Type),)` entry. The
/// trait spelling is recorded by the source traits (`routine_trait`), so `EVAL`
/// reproduces the source form the view read.
/// Declaring both is refused rather than silently collapsed. A
/// `Trait::Is(name => rw|raw)` sets `is_traits` when the caller takes one
/// (a method) and is refused otherwise.
#[allow(clippy::type_complexity)]
pub(super) fn routine_return_type(
    names: &NameScope,
    node: &RakuAstNode,
    mut is_traits: Option<&mut super::routine_traits::IsTraits>,
) -> Result<(Option<String>, Vec<(String, Option<Expr>)>), ParseFailure> {
    let arrow = match named_child(node, "signature") {
        Ok(sig) => match sig.fields.iter().find(|f| f.name == Some("returns")) {
            Some(f) => Some(super::type_lower::return_constraint(
                names,
                node,
                child_node(&f.value)?,
            )?),
            None => None,
        },
        Err(_) => None,
    };
    let mut via_trait = None;
    // Custom traits, in source order.
    let mut custom = Vec::new();
    if let Some(f) = node.fields.iter().find(|f| f.name == Some("traits")) {
        let RakuAstFieldValue::List(items) = &f.value else {
            return Err(unsupported(node));
        };
        for item in items {
            let ItemView::RakuAst(t) = item.view() else {
                return Err(unsupported(node));
            };
            match t.class {
                RakuAstClass::TraitReturns | RakuAstClass::TraitOf => {}
                RakuAstClass::TraitIs => {
                    let read = match is_traits.as_deref_mut() {
                        Some(flags) => flags.read(names, t)?,
                        None => false,
                    };
                    if read {
                        if let Some(flags) = is_traits.as_deref_mut() {
                            custom
                                .extend(flags.core_marks.drain(..).map(|m| (m.to_string(), None)));
                        }
                        continue;
                    }
                    if is_traits.is_some()
                        && let Some(entry) = super::routine_traits::lower_custom(names, node, t)?
                    {
                        custom.push(entry);
                        continue;
                    }
                    return Err(unsupported(node));
                }
                RakuAstClass::TraitWill if is_traits.is_some() => {
                    let (phase, block) = super::will_trait::lower(names, t)?;
                    custom.push(crate::ast::routine_trait::will_entry(&phase, block));
                    continue;
                }
                RakuAstClass::TraitDoes if is_traits.is_some() => {
                    custom.push(super::routine_traits::lower_does(names, node, t)?);
                    continue;
                }
                // A method's `handles TERM`: `routine_source::retain` keeps it.
                RakuAstClass::TraitHandles if is_traits.is_some() => continue,
                _ => return Err(unsupported(node)),
            };
            if via_trait.is_some() {
                return Err(unsupported(node));
            }
            via_trait = Some(super::type_lower::return_constraint(
                names,
                node,
                named_child_or_positional(t)?,
            )?);
        }
    }
    match (arrow, via_trait) {
        (Some(t), None) => Ok((Some(t), custom)),
        (None, Some(t)) => Ok((Some(t), custom)),
        (None, None) => Ok((None, custom)),
        (Some(_), Some(_)) => Err(unsupported(node)),
    }
}

/// The parser's type-constraint spelling of a type node (`Int`, `Str:D`,
/// `Int()`, `Array[Int]`) -- see `type_lower`.
pub(super) fn simple_type_name(
    names: &NameScope,
    node: &RakuAstNode,
    type_node: &RakuAstNode,
) -> Result<String, ParseFailure> {
    super::type_lower::type_constraint(names, node, type_node)
}

/// The positional parameter names of a routine's `signature`, each with its
/// `$` sigil stripped. Nested `sub-signature` nodes are lowered recursively
/// into `ParamDef.sub_signature`.
#[allow(clippy::type_complexity)]
pub(super) fn signature_positional_params(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<(Vec<String>, Vec<ParamDef>), ParseFailure> {
    let Ok(sig) = named_child(node, "signature") else {
        return Ok((Vec::new(), Vec::new()));
    };
    let defs = lower_signature_parameters(names, sig, node)?;
    let names = defs.iter().map(|def| def.name.clone()).collect();
    Ok((names, defs))
}

/// A `FakeSignature` -> the `Signature` literal the parser makes for `:(...)`.
// Cost: O(n), n = size of the parameter list.
fn lower_fake_signature(names: &NameScope, node: &RakuAstNode) -> Result<Expr, ParseFailure> {
    let sig = child_node(&node.fields.first().ok_or_else(|| unsupported(node))?.value)?;
    lower_signature_value(names, sig, node)
}

/// A bare `Signature` node -> the `Signature` value it denotes
/// (`RakuAST::Signature.new(...).EVAL`), the same value `:(...)` builds.
// Cost: O(n), n = size of the parameter list.
fn lower_signature_value(
    names: &NameScope,
    sig: &RakuAstNode,
    node: &RakuAstNode,
) -> Result<Expr, ParseFailure> {
    let mut defs = lower_signature_parameters(names, sig, node)?;
    // The literal is a value, so `lower`'s program-wide curry pass never sees
    // the parameters' `where` clauses inside it; run it here so a
    // `where *.foo` becomes the WhateverCode closure the binder expects.
    crate::whatever_curry::with_all_scopes(|| {
        crate::whatever_curry::mark::mark_param_defs(&mut defs)
    });
    let returns = match sig.fields.iter().find(|f| f.name == Some("returns")) {
        Some(f) => Some(super::type_lower::return_constraint(
            names,
            node,
            child_node(&f.value)?,
        )?),
        None => None,
    };
    Ok(crate::parser::signature_literal_expr(defs, returns))
}

pub(super) fn lower_signature_parameters(
    names: &NameScope,
    signature: &RakuAstNode,
    owner: &RakuAstNode,
) -> Result<Vec<ParamDef>, ParseFailure> {
    if signature.class != RakuAstClass::Signature {
        return Err(unsupported(owner));
    }
    let params = match signature
        .fields
        .iter()
        .find(|f| f.name == Some("parameters"))
    {
        Some(f) => match &f.value {
            RakuAstFieldValue::List(items) => items,
            _ => return Err(unsupported(owner)),
        },
        None => return Ok(Vec::new()),
    };
    let mut defs = Vec::with_capacity(params.len());
    for v in params {
        let ItemView::RakuAst(p) = v.view() else {
            return Err(unsupported(owner));
        };
        let mut def = lower_parameter(names, p, owner)?;
        if owner.class == RakuAstClass::PointyBlock {
            def.mark_block_param();
        }
        if p.fields
            .iter()
            .any(|field| field.name == Some("multi-invocant"))
        {
            def.multi_invocant = bool_field(p, "multi-invocant")?;
        }
        defs.push(def);
    }
    Ok(defs)
}

pub(super) fn lower_parameter_def(
    names: &NameScope,
    parameter: &RakuAstNode,
) -> Result<ParamDef, ParseFailure> {
    lower_parameter(names, parameter, parameter)
}

fn lower_parameter(
    names: &NameScope,
    parameter: &RakuAstNode,
    owner: &RakuAstNode,
) -> Result<ParamDef, ParseFailure> {
    if parameter.class != RakuAstClass::Parameter {
        return Err(unsupported(owner));
    }
    let type_capture = if let Some(type_captures) = parameter
        .fields
        .iter()
        .find(|f| f.name == Some("type-captures"))
    {
        let RakuAstFieldValue::List(items) = &type_captures.value else {
            return Err(unsupported(owner));
        };
        let [type_capture] = items.as_slice() else {
            return Err(unsupported(owner));
        };
        let ItemView::RakuAst(type_capture) = type_capture.view() else {
            return Err(unsupported(owner));
        };
        if type_capture.class != RakuAstClass::TypeCapture {
            return Err(unsupported(owner));
        }
        let name_node = named_child_or_positional(type_capture)?;
        if let Some(indirect) = super::type_capture_indirect::lowered_name(names, name_node) {
            Some(indirect)
        } else {
            let name_value = positional_leaf(name_node)?;
            let ItemView::Str(name) = name_value.view() else {
                return Err(unsupported(owner));
            };
            Some(name.to_string())
        }
    } else {
        None
    };
    let mut sigilless = false;
    let invocant = match parameter
        .fields
        .iter()
        .find(|f| matches!(f.name, Some("invocant" | "capture-invocant")))
    {
        Some(field) => match &field.value {
            RakuAstFieldValue::Node(value) => match value.view() {
                ItemView::Bool(b) => b,
                _ => return Err(unsupported(owner)),
            },
            _ => return Err(unsupported(owner)),
        },
        None => false,
    };
    let has_target = parameter.fields.iter().any(|f| f.name == Some("target"));
    let mut form = ParamTarget::Variable;
    let name = if let Some(target) = parameter.fields.iter().find(|f| f.name == Some("target")) {
        let target = child_node(&target.value)?;
        match target.class {
            RakuAstClass::ParameterTargetVar => {
                let raw = leaf_str(target, "name")?;
                match raw.as_str() {
                    "$" => super::view::ANONYMOUS_SCALAR_PARAM.to_string(),
                    "@" => super::view::ANONYMOUS_ARRAY_PARAM.to_string(),
                    "%" => super::view::ANONYMOUS_HASH_PARAM.to_string(),
                    _ => raw.strip_prefix('$').map(str::to_string).unwrap_or(raw),
                }
            }
            // `\x`: the term's name is the parameter's, with no sigil to strip.
            RakuAstClass::ParameterTargetTerm => {
                sigilless = true;
                match name_parts::name_shape(named_child_or_positional(target)?) {
                    Some(NameShape::Identifier(name)) => name,
                    _ => return Err(unsupported(owner)),
                }
            }
            _ => return Err(unsupported(owner)),
        }
    } else if parameter.fields.iter().any(|f| f.name == Some("value")) {
        // `sub f(1)`: a literal-value parameter, which the parser names so.
        super::literal_parameter::NAME.to_string()
    } else if invocant {
        // `Foo:D:` / `::?CLASS:U:`: the parser names a synthesized invocant
        // `self`.
        "self".to_string()
    } else if let Some(type_capture) = &type_capture
        && named_child(parameter, "sub-signature").is_err()
    {
        form = ParamTarget::TypeCapture;
        format!("{}{type_capture}", crate::ast::TYPE_CAPTURE_PREFIX)
    } else if parameter.fields.iter().any(|f| f.name == Some("type"))
        && !parameter.fields.iter().any(|f| f.name == Some("slurpy"))
        && !parameter
            .fields
            .iter()
            .any(|f| f.name == Some("sub-signature"))
    {
        // `sub f(Int)`: a parameter of a bare type.
        form = ParamTarget::TypeOnly;
        crate::ast::TYPE_ONLY_PARAM.to_string()
    } else if named_child(parameter, "sub-signature").is_err() && is_single_argument(parameter) {
        // The bare `+`.
        sigilless = true;
        form = ParamTarget::Anonymous('@');
        crate::ast::ANON_ARRAY_PARAM.to_string()
    } else if parameter.fields.iter().any(|f| {
        f.name == Some("slurpy")
            && matches!(&f.value, RakuAstFieldValue::Node(v)
                if super::slurpy_marker_class(v) == Some(RakuAstClass::ParameterSlurpyCapture))
    }) {
        // An anonymous capture `|` binds under the parser's placeholder name,
        // and `| (…)` under its anonymous sub-signature's.
        sigilless = true;
        if parameter
            .fields
            .iter()
            .any(|f| f.name == Some("sub-signature"))
        {
            form = ParamTarget::Parens;
            crate::ast::PARENS_PARAM.to_string()
        } else {
            ANONYMOUS_CAPTURE.to_string()
        }
    } else if let Ok(sub_signature) = named_child(parameter, "sub-signature") {
        // An anonymous destructuring parameter: `[$a, $b]` marks its
        // signature `is-array`, `($a, $b)` does not; each binds under the
        // parser's placeholder name for its form.
        if bool_field(sub_signature, "is-array")?
            || parameter.fields.iter().any(|f| f.name == Some("slurpy"))
            || parameter.fields.iter().any(|f| f.name == Some("names"))
                && !parameter.fields.iter().any(|f| f.name == Some("type"))
                && !super::named_param::is_anonymous_named(parameter)
        {
            form = ParamTarget::Brackets;
            crate::ast::BRACKETS_PARAM.to_string()
        } else {
            form = ParamTarget::Parens;
            crate::ast::PARENS_PARAM.to_string()
        }
    } else {
        return Err(unsupported(owner));
    };
    let mut def = positional_param(&name);
    if form != ParamTarget::Variable {
        def.target = form;
    }
    def.sigilless = sigilless;
    if invocant {
        def.is_invocant = true;
        def.implicit_invocant = !has_target;
    }
    // A named parameter `:$x` carries a `names` list; it binds by name and is
    // optional by default. More than one name is an alias chain, rebuilt once
    // the parameter's own fields are read (`named_param::wrap_aliases`).
    let param_names = match parameter.fields.iter().find(|f| f.name == Some("names")) {
        Some(field) => {
            let RakuAstFieldValue::List(items) = &field.value else {
                return Err(unsupported(owner));
            };
            let mut param_names = Vec::with_capacity(items.len());
            for item in items {
                let ItemView::Str(name) = item.view() else {
                    return Err(unsupported(owner));
                };
                param_names.push(name.to_string());
            }
            def.named = true;
            def.required = false;
            Some(param_names)
        }
        None => None,
    };
    // `optional => True` makes a positional parameter optional. For named
    // parameters, an explicit False marks it required.
    if let Some(optional) = parameter.fields.iter().find(|f| f.name == Some("optional")) {
        let RakuAstFieldValue::Node(value) = &optional.value else {
            return Err(unsupported(owner));
        };
        let ItemView::Bool(is_optional) = value.view() else {
            return Err(unsupported(owner));
        };
        def.required = !is_optional;
        def.optional_marker = is_optional;
    }
    // `$x is copy` / `is rw` / `is raw` / `is readonly`: argument-less
    // `Trait::Is` nodes, kept by name as the parser keeps them.
    if let Some(traits) = parameter.fields.iter().find(|f| f.name == Some("traits")) {
        let RakuAstFieldValue::List(items) = &traits.value else {
            return Err(unsupported(owner));
        };
        for item in items {
            let ItemView::RakuAst(t) = item.view() else {
                return Err(unsupported(owner));
            };
            if t.class == RakuAstClass::TraitWill {
                let (name, block) = super::will_trait::lower_entry(names, t)?;
                def.trait_args.extend(block.map(|b| (name.clone(), b)));
                def.traits.push(name);
                continue;
            }
            if t.class == RakuAstClass::TraitDoes {
                let (name, role) = super::routine_traits::lower_does(names, owner, t)?;
                def.trait_args.extend(role.map(|role| (name.clone(), role)));
                def.traits.push(name);
                continue;
            }
            if t.class != RakuAstClass::TraitIs {
                return Err(unsupported(owner));
            }
            let name = positional_leaf(named_child(t, "name")?)?;
            let name = match name.view() {
                ItemView::Str(name) => name.to_string(),
                _ => return Err(unsupported(owner)),
            };
            let argument = match named_child(t, "argument") {
                Ok(argument) => Some(super::attribute::lower_paren_argument(
                    names, owner, argument,
                )?),
                Err(_) if t.fields.len() == 1 => None,
                Err(_) => return Err(unsupported(owner)),
            };
            let builtin = matches!(name.as_str(), "copy" | "rw" | "raw" | "readonly");
            // A builtin trait takes no argument; any other plain name is a
            // trait of the program's own, kept with its argument.
            if builtin && argument.is_some()
                || !builtin
                    && (name.starts_with("__")
                        || name.is_empty()
                        || !name
                            .chars()
                            .all(|c| c.is_alphanumeric() || c == '_' || c == '-'))
            {
                return Err(unsupported(owner));
            }
            if let Some(argument) = argument {
                def.trait_args.push((name.clone(), argument));
            }
            def.traits.push(name);
        }
    }
    // A slurpy parameter `*@a` / `**@a` carries a `slurpy` marker: the
    // `RakuAST::Parameter::Slurpy::*` type object, as rakudo stores it (a node
    // of the same class is accepted too -- see `slurpy_marker_class`).
    if let Some(s) = parameter.fields.iter().find(|f| f.name == Some("slurpy")) {
        let RakuAstFieldValue::Node(val) = &s.value else {
            return Err(unsupported(owner));
        };
        match super::slurpy_marker_class(val) {
            Some(RakuAstClass::ParameterSlurpyFlattened) => def.slurpy = true,
            // The parser marks `**@a` both slurpy and double-slurpy.
            Some(RakuAstClass::ParameterSlurpyUnflattened) => {
                def.slurpy = true;
                def.double_slurpy = true;
            }
            // `+a` and `|c` are the parser's sigilless slurpies, told apart
            // by `onearg`.
            Some(RakuAstClass::ParameterSlurpySingleArgument) if def.sigilless => {
                // The parser marks the bare `+` as it marks `+@a`.
                def.slurpy = has_target;
                def.onearg = true;
            }
            // `+@a` / `+$a` / `+%a`: the parser marks only `onearg`.
            Some(RakuAstClass::ParameterSlurpySingleArgument) => {
                def.onearg = true;
                // `+[...]` collects before destructuring; `+@a` only sets
                // `onearg`, just as the parser's two forms do.
                def.slurpy = !has_target;
            }
            Some(RakuAstClass::ParameterSlurpyCapture) if def.sigilless => def.slurpy = true,
            _ => return Err(unsupported(owner)),
        }
        def.required = false;
    }
    // `Int $x` -> a type constraint. `Type::Simple` (a plain type name) is
    // handled; the implicit `Type::Setting(Any)` on an untyped param is
    // ignored, and richer type forms (definite/coercion/parameterised) defer.
    if let Some(t) = parameter.fields.iter().find(|f| f.name == Some("type")) {
        if let RakuAstFieldValue::Node(val) = &t.value
            && let ItemView::RakuAst(type_node) = val.view()
        {
            if type_node.class != RakuAstClass::TypeSetting {
                // `Type::Setting(Any)` is the implicit type of an untyped param.
                def.type_constraint = Some(simple_type_name(names, owner, type_node)?);
            }
        } else {
            return Err(unsupported(owner));
        }
    }
    if let Some(type_capture) = type_capture {
        if super::type_capture_indirect::is_indirect(&type_capture) {
            // `::(EXPR)` is kept by the parser as the constraint text.
            def.type_constraint = Some(format!("::{type_capture}"));
        } else {
            def.type_capture = Some(type_capture);
            def.type_capture_smiley = super::type_capture_ctor::parameter_capture_smiley(parameter);
            if let Some(smiley @ ('D' | 'U')) = def.type_capture_smiley
                && def.type_constraint.is_none()
            {
                def.type_constraint = Some(format!("Any:{smiley}"));
            }
        }
    }
    // `$y = EXPR` -> an optional positional with a default value.
    if let Some(d) = parameter.fields.iter().find(|f| f.name == Some("default")) {
        let default_node = match &d.value {
            RakuAstFieldValue::Node(val) => match val.view() {
                ItemView::RakuAst(child) => child,
                _ => return Err(unsupported(owner)),
            },
            _ => return Err(unsupported(owner)),
        };
        def.default = Some(lower_expr(names, default_node)?);
        def.required = false;
    }
    if let Some(w) = parameter.fields.iter().find(|f| f.name == Some("where")) {
        let where_node = match &w.value {
            RakuAstFieldValue::Node(val) => match val.view() {
                ItemView::RakuAst(child) => child,
                _ => return Err(unsupported(owner)),
            },
            _ => return Err(unsupported(owner)),
        };
        def.where_constraint = Some(Box::new(lower_expr(names, where_node)?));
    }
    if let Some(shape) = parameter
        .fields
        .iter()
        .find(|f| f.name == Some("array-shape"))
    {
        def.shape_constraints = Some(super::parameter_shape::lower(
            names,
            child_node(&shape.value)?,
        )?);
    }
    if let Some(sub_signature) = parameter
        .fields
        .iter()
        .find(|f| f.name == Some("sub-signature"))
    {
        let sub_signature = child_node(&sub_signature.value)?;
        def.sub_signature = Some(lower_signature_parameters(names, sub_signature, owner)?);
    }
    super::parameter_signature::lower_constraint(names, parameter, &mut def)?;
    // A literal-value parameter keeps its value, and is not required (the
    // parser's `make_param` default).
    if let Some(value) = parameter.fields.iter().find(|f| f.name == Some("value")) {
        let RakuAstFieldValue::Node(value) = &value.value else {
            return Err(unsupported(owner));
        };
        if matches!(value.view(), ItemView::RakuAst(_)) || has_target {
            return Err(unsupported(owner));
        }
        def.literal_value = Some(crate::ast::Literal::from(value.clone()));
        def.required = false;
        // A pointy block's literal parameter keeps no type of its own (the
        // parser leaves it to the value); a routine's has the inferred one.
        if owner.class == RakuAstClass::PointyBlock {
            def.type_constraint = None;
            def.block_param = true;
        }
    }
    if def.is_type_only()
        && (def.where_constraint.is_none() || owner.class == RakuAstClass::PointyBlock)
        && let Some(value) = match def.type_constraint.as_deref() {
            Some("True") => Some(true),
            Some("False") => Some(false),
            _ => None,
        }
    {
        if def.where_constraint.is_some() {
            // `-> True where 1 { }`: the value beside its constraint.
            def.name = super::literal_parameter::NAME.to_string();
            def.target = ParamTarget::Literal;
            def.type_constraint = None;
            def.literal_value = Some(crate::ast::Literal::truth(value));
            def.required = false;
            def.block_param = true;
        } else {
            let literal = crate::ast::ParamDef::bool_literal(value);
            def.type_constraint = literal.type_constraint;
            def.where_constraint = literal.where_constraint;
        }
    }
    match param_names {
        Some(names) => super::named_param::wrap_aliases(def, &names, parameter),
        None => Ok(def),
    }
}

/// The name the parser gives an anonymous capture parameter (`|`).
pub(super) const ANONYMOUS_CAPTURE: &str = "_capture";

/// Whether the sigilless slurpy `pd` has a name of its own (`+a`, `|c`), unlike
/// a bare `+` or `|`.
// Cost: O(1).
pub(super) fn names_term(pd: &ParamDef) -> bool {
    pd.name != ANONYMOUS_CAPTURE
        && !matches!(pd.target, ParamTarget::Parens | ParamTarget::Anonymous(_))
}

/// Whether the node `parameter` has the marker of a single-argument slurpy.
// Cost: O(f), f = fields.
fn is_single_argument(parameter: &RakuAstNode) -> bool {
    parameter.fields.iter().any(|field| {
        field.name == Some("slurpy")
            && matches!(&field.value, RakuAstFieldValue::Node(marker)
                if super::slurpy_marker_class(marker)
                    == Some(RakuAstClass::ParameterSlurpySingleArgument))
    })
}

/// A default positional (required, non-slurpy, untyped) `ParamDef` for `name`.
pub(super) fn positional_param(name: &str) -> ParamDef {
    ParamDef {
        target: ParamTarget::of_name(name),
        required: true,
        ..ParamDef::blank(name.to_string())
    }
}

/// Lower a `Block` (`body => Blockoid` wrapping a positional `StatementList`) to a
/// statement list.
pub(super) fn lower_block(
    names: &NameScope,
    block: &RakuAstNode,
) -> Result<Vec<Stmt>, ParseFailure> {
    with_block_scope(names, block, Ok)
}

/// Lower a block while its lexical declarations remain visible to its caller.
// Cost: O(n), n = size of the block.
pub(super) fn with_block_scope<T>(
    names: &NameScope,
    block: &RakuAstNode,
    f: impl FnOnce(Vec<Stmt>) -> Result<T, ParseFailure>,
) -> Result<T, ParseFailure> {
    crate::parser::with_rakuast_lexical_scope(|| {
        let blockoid = named_child(block, "body")?;
        let body = lower_stmts(names, named_child_or_positional(blockoid)?)?;
        f(body)
    })
}

/// A `Method` / `Submethod` that is a value (`is_method_literal`) ->
/// `parser::anon_method_expr` over its
/// written parameters. A declared invocant is folded into the receiver by the
/// parser, so a signature naming one stays the boundary.
// Cost: O(n), n = size of the node.
fn lower_method_literal(names: &NameScope, node: &RakuAstNode) -> Result<Expr, ParseFailure> {
    let _method_scope = super::underscore_bindings::MethodScope::enter(true);
    let (_, mut param_defs) = signature_positional_params(names, node)?;
    // A leading `invocant` parameter that names itself is the receiver as it
    // is; a nameless one gives its type and default to the synthetic receiver.
    let named = param_defs
        .first()
        .is_some_and(crate::parser::names_receiver);
    let declared = if !named && param_defs.first().is_some_and(|p| p.is_invocant) {
        let first = param_defs.remove(0);
        Some((first.type_constraint, first.default))
    } else {
        None
    };
    let mut rest = param_defs.iter().skip(usize::from(named));
    if rest.any(|p| p.is_invocant) {
        return Err(unsupported(node));
    }
    let mut flags = super::routine_traits::IsTraits::default();
    let (return_type, custom_traits) = routine_return_type(names, node, Some(&mut flags))?;
    if !flags.export_tags.is_empty() || flags.assoc.is_some() || flags.precedence.is_some() {
        return Err(unsupported(node));
    }
    let body_node = named_child(node, "body")?;
    // A body that is only `{*}`: the nameless stand-in a slang's action takes
    // for a `proto` declarator at parse time (ADR-19903, #19949), whose body
    // re-dispatches as rakudo's `{*}` does.
    let mut body = if body_node.class == RakuAstClass::OnlyStar {
        vec![Stmt::Expr(Expr::onlystar_dispatch())]
    } else {
        lower_routine_stmts(names, named_child_or_positional(body_node)?)?
    };
    super::routine_source::retain(names, node, &mut body)?;
    let declarator = if node.class == RakuAstClass::Submethod {
        crate::ast::RoutineDeclarator::Submethod
    } else {
        crate::ast::RoutineDeclarator::Method
    };
    crate::ast::does_target::mark_does_targets("", &mut param_defs, &body);
    crate::ast::slurpy_elems::mark_exposed_slurpies(&mut param_defs, &body);
    let mut literal = match declared {
        Some((type_constraint, default)) => crate::parser::anon_method_expr_declared(
            type_constraint,
            default,
            param_defs,
            return_type,
            body,
            declarator,
        ),
        None => crate::parser::anon_method_expr(param_defs, return_type, body, declarator),
    };
    if let Expr::AnonSubParams {
        is_rw,
        is_raw,
        custom_traits: traits,
        ..
    } = &mut literal
    {
        *is_rw = flags.is_rw;
        *is_raw = flags.is_raw;
        *traits = custom_traits.into();
        if node.fields.iter().any(|f| f.name == Some("name")) {
            traits.set_routine_name(crate::symbol::Symbol::intern(&call_name_str(node)?));
        }
    }
    Ok(literal)
}

/// Whether an `ApplyInfix`'s `infix` child is an `Assignment` node (`$x = …`),
/// or the plain `Infix('=')` a hand-built tree spells it with (EEL's `:my`
/// locals), which rakudo compiles as the same assignment.
// Cost: O(f), f = fields of the node.
pub(super) fn infix_is_assignment(node: &RakuAstNode) -> bool {
    named_child(node, "infix").is_ok_and(|c| {
        c.class == RakuAstClass::Assignment
            || (c.class == RakuAstClass::Infix
                && positional_leaf(c).is_ok_and(|op| op.as_str() == Some("=")))
    })
}

/// Whether an `ApplyInfix` is `VAR := …`: a plain `:=` infix whose left side
/// is a variable. Any other bind target (a subscript, an attribute) stays the
/// boundary, as the view never renders one.
fn infix_is_bind_to_variable(node: &RakuAstNode) -> bool {
    infix_is_bind(node)
        && named_child(node, "left")
            .is_ok_and(|left| variable_spelling(left).is_ok() || term_target_key(left).is_some())
}

/// The storage key of a bareword assignment target, `t` in `t = 5` /
/// `t := $x`: the term key `\t` a sigilless binding lives under
/// (ADR-12441), or `None` when `left` is not a plain `Term::Name`.
fn term_target_key(left: &RakuAstNode) -> Option<String> {
    if left.class != RakuAstClass::TermName {
        return None;
    }
    match name_parts::name_shape(named_child_or_positional(left).ok()?) {
        Some(NameShape::Identifier(name)) => Some(crate::term_names::term_key(&name)),
        _ => None,
    }
}

/// Whether an `ApplyInfix`'s infix is a plain `:=`.
fn infix_is_bind(node: &RakuAstNode) -> bool {
    named_child(node, "infix").is_ok_and(|infix| {
        infix.class == RakuAstClass::Infix
            && positional_leaf(infix)
                .is_ok_and(|op| matches!(op.view(), ItemView::Str(s) if s == ":="))
    })
}

/// Whether an `ApplyInfix` is `SUBSCRIPT := …` (`@a[i] := v`, `%h<k> := v`).
fn infix_is_bind_to_subscript(node: &RakuAstNode) -> bool {
    infix_is_bind(node)
        && named_child(node, "left").is_ok_and(|left| {
            left.class == RakuAstClass::ApplyPostfix
                && named_child(left, "postfix").is_ok_and(|p| {
                    matches!(
                        p.class,
                        RakuAstClass::PostcircumfixArrayIndex
                            | RakuAstClass::PostcircumfixHashIndex
                            | RakuAstClass::PostcircumfixLiteralHashIndex
                    )
                })
        })
}

/// `SUBSCRIPT := EXPR` through the parser's own `index_bind_expr`.
// Cost: O(n), n = size of the node.
fn lower_index_bind(names: &NameScope, node: &RakuAstNode) -> Result<Expr, ParseFailure> {
    let (target, index, is_positional, spelling) =
        match lower_expr(names, named_child(node, "left")?)? {
            Expr::Index {
                target,
                index,
                is_positional,
                spelling,
            } => (target, index, is_positional, spelling),
            Expr::MultiDimIndex {
                target,
                dimensions,
                is_positional,
            } => (
                target,
                Box::new(Expr::ArrayLiteral(dimensions)),
                is_positional,
                crate::ast::IndexSpelling::SemicolonDimensions,
            ),
            _ => return Err(unsupported(node)),
        };
    let rhs = lower_expr(names, named_child(node, "right")?)?;
    Ok(crate::parser::index_bind_expr(
        target,
        index,
        is_positional,
        spelling,
        rhs,
    ))
}

/// Whether an `ApplyInfix` uses Raku's compound-assignment metaoperator.
pub(super) fn infix_is_compound_assignment(node: &RakuAstNode) -> bool {
    // `X+=` / `Z+=` hold a metaoperator, not a plain infix: `meta_infix` lowers them.
    named_child(node, "infix")
        .map(|child| {
            (child.class == RakuAstClass::MetaInfixAssign
                && (compound_assign_base(child).is_some()
                    || bracketed_meta_assign(child).is_some()))
                || reverse_assign_base(child).is_some()
        })
        .unwrap_or(false)
}

/// Peel bracketed infix pairs inside a compound assignment and read its base.
// Cost: O(d), d = bracket depth, bounded at 128.
fn compound_assign_base(assign: &RakuAstNode) -> Option<(String, usize)> {
    if assign.class != RakuAstClass::MetaInfixAssign {
        return None;
    }
    let mut inner = named_child_or_positional(assign).ok()?;
    let mut depth = 0;
    while inner.class == RakuAstClass::BracketedInfix {
        depth += 1;
        if depth > 128 {
            return None;
        }
        inner = named_child_or_positional(inner).ok()?;
    }
    if inner.class != RakuAstClass::Infix {
        return None;
    }
    match positional_leaf(inner).ok()?.view() {
        ItemView::Str(op) => Some((op.to_string(), depth)),
        _ => None,
    }
}

/// The metaoperator and base infix nested inside a bracketed assignment.
// Cost: O(d), d = bracket depth, bounded at 128.
fn bracketed_meta_assign(assign: &RakuAstNode) -> Option<(&'static str, String, usize)> {
    if assign.class != RakuAstClass::MetaInfixAssign {
        return None;
    }
    let mut inner = named_child_or_positional(assign).ok()?;
    let mut depth = 0;
    while inner.class == RakuAstClass::BracketedInfix {
        depth += 1;
        if depth > 128 {
            return None;
        }
        inner = named_child_or_positional(inner).ok()?;
    }
    if depth == 0 {
        return None;
    }
    let meta = match inner.class {
        RakuAstClass::MetaInfixReverse => "R",
        RakuAstClass::MetaInfixCross => "X",
        RakuAstClass::MetaInfixZip => "Z",
        _ => return None,
    };
    let base = named_child_or_positional(inner).ok()?;
    if base.class != RakuAstClass::Infix {
        return None;
    }
    match positional_leaf(base).ok()?.view() {
        ItemView::Str(op) => Some((meta, op.to_string(), depth)),
        _ => None,
    }
}

/// The base operator of `Reverse(MetaInfix::Assign(Infix(OP)))` (`R-=`) or `=`
/// for `Reverse(Assignment)` (`R=`); `None` for any other infix.
// Cost: O(1).
fn reverse_assign_base(infix: &RakuAstNode) -> Option<String> {
    if infix.class != RakuAstClass::MetaInfixReverse {
        return None;
    }
    let inner = named_child_or_positional(infix).ok()?;
    match inner.class {
        RakuAstClass::Assignment => Some("=".to_string()),
        RakuAstClass::MetaInfixAssign => {
            let plain = named_child_or_positional(inner).ok()?;
            if plain.class != RakuAstClass::Infix {
                return None;
            }
            match positional_leaf(plain).ok()?.view() {
                ItemView::Str(value) => Some(value.to_string()),
                _ => None,
            }
        }
        _ => None,
    }
}

/// `ApplyInfix(left, MetaInfix::Assign([BracketedInfix…] Infix(OP)), right)`
/// (a built-in compound operator, a set operator, or an infix called by name),
/// a bracketed metaoperator, or `MetaInfix::Reverse` around the assignment,
/// as the typed node the parser builds for it; `None` when the infix is none
/// of these.
// Cost: O(n), n = size of the node.
fn compound_assign_node(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Option<crate::ast::parsed::CompoundAssign>, ParseFailure> {
    let infix = named_child(node, "infix")?;
    let (op, meta) = match reverse_assign_base(infix) {
        Some(op) => (op, crate::ast::parsed::CompoundMeta::Reverse),
        None if let Some((meta, op, depth)) = bracketed_meta_assign(infix) => {
            let kind = crate::ast::parsed::BracketedMeta::from_spelling(meta)
                .ok_or_else(|| unsupported(node))?;
            let depth = u8::try_from(depth).map_err(|_| unsupported(node))?;
            (
                op,
                crate::ast::parsed::CompoundMeta::BracketedMeta(kind, depth),
            )
        }
        None => {
            let Some((op, depth)) = compound_assign_base(infix) else {
                return Ok(None);
            };
            let meta = match depth {
                0 if super::compound::set::set_op_from_spelling(&op).is_some()
                    && super::compound::op::compound_assign_op_from_name(&op).is_none() =>
                {
                    crate::ast::parsed::CompoundMeta::Set
                }
                // `$x [foo]= 1`: a bracketed infix that is no compound
                // operator applies as a reduction.
                depth
                    if depth > 0
                        && super::compound::op::compound_assign_op_from_name(&op).is_none() =>
                {
                    crate::ast::parsed::CompoundMeta::BracketedMeta(
                        crate::ast::parsed::BracketedMeta::Reduce,
                        u8::try_from(depth).map_err(|_| unsupported(node))?,
                    )
                }
                // `$n mod= 5`, `$x +%+= 1`: a word or user-declared infix
                // is called by name.
                0 => crate::ast::parsed::CompoundMeta::Plain,
                depth => crate::ast::parsed::CompoundMeta::Bracketed(
                    u8::try_from(depth).map_err(|_| unsupported(node))?,
                ),
            };
            (op, meta)
        }
    };
    let target = super::compound_stmt::restore_conditional_target(lower_expr(
        names,
        named_child(node, "left")?,
    )?);
    // `* *= 2` curries to `{ $_ *= 2 }`; the parser expands a bare `*` target
    // so, and a read-back tree spells that `*` as a priming argument.
    let target = match target {
        Expr::WhateverArg => Expr::Whatever,
        other => other,
    };
    Ok(Some(crate::ast::parsed::CompoundAssign {
        target,
        op,
        meta,
        source: lower_expr(names, named_child(node, "right")?)?,
    }))
}

/// Lower `ApplyInfix(MetaInfix::Assign(Infix(OP)))` through the parser's one
/// compound-assignment lowering.
pub(super) fn lower_compound_assign_expr(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Expr, ParseFailure> {
    let compound = compound_assign_node(names, node)?.ok_or_else(|| unsupported(node))?;
    super::compound::lower::lower_compound_expression(compound)
        .map_err(super::compound::runtime_error)
}

/// The `(name, right)` of an `ApplyInfix(Assignment)`: the target variable name
/// (`$` sigil stripped to match the parser's naming; `@`/`%`/`&` kept) and the
/// lowered right-hand side.
fn lower_assign_parts(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<(String, Expr), ParseFailure> {
    let left = named_child(node, "left")?;
    // `($ = 1)`: an assignment to an anonymous scalar.
    if super::anon_state::is_anonymous(left) {
        let name = super::anon_state::assign_target(left)?;
        return Ok((name, lower_expr(names, named_child(node, "right")?)?));
    }
    if let Some(key) = term_target_key(left) {
        return Ok((key, lower_expr(names, named_child(node, "right")?)?));
    }
    // `$^x = v`, `@_ = v`: a placeholder parameter, named as the parser names
    // its variable.
    if left
        .class
        .printed_name()
        .starts_with("RakuAST::VarDeclaration::Placeholder::")
        && let Some(name) = super::assign_lower::variable_name(&lower_expr(names, left)?)
    {
        return Ok((name, lower_expr(names, named_child(node, "right")?)?));
    }
    let raw = variable_spelling(left).map_err(|_| unsupported(node))?;
    // The user lexical `$self` keeps its sigil as the key (ADR-0061).
    let name = match raw.strip_prefix('$') {
        Some(bare) if raw != crate::env_key_names::LEX_SELF => bare.to_string(),
        _ => raw,
    };
    let expr = lower_expr(names, named_child(node, "right")?)?;
    Ok((name, expr))
}

/// `120 = 3`: an assignment to an immutable literal throws once the
/// right-hand side has run; `None` for any other left side.
// Cost: O(n), n = size of the node.
fn literal_assign(names: &NameScope, node: &RakuAstNode) -> Result<Option<Expr>, ParseFailure> {
    let left = named_child(node, "left")?;
    if !matches!(
        left.class,
        RakuAstClass::IntLiteral
            | RakuAstClass::NumLiteral
            | RakuAstClass::RatLiteral
            | RakuAstClass::StrLiteral
            | RakuAstClass::QuotedString
            | RakuAstClass::TermName
            | RakuAstClass::TermWhatever
            | RakuAstClass::TermHyperWhatever
    ) {
        return Ok(None);
    }
    let literal = match lower_expr(names, left)? {
        Expr::LiteralSrc(value, _) => Expr::Literal(value),
        other => other,
    };
    if !matches!(
        literal,
        Expr::Literal(_) | Expr::Whatever | Expr::HyperWhatever
    ) {
        return Ok(None);
    }
    let value = lower_expr(names, named_child(node, "right")?)?;
    Ok(Some(super::literal_assign_ro_expr(literal, value)))
}

/// `TARGET = SOURCE` over any other target the assignment family's lowering
/// takes (`rakuast::assign_lower`), such as an adverbed subscript
/// (`@a[0]:v = 3`) or a declared term (`constant term:<$box> = …; $box = 3`).
/// A variable target stays with [`lower_assign`], which knows the anonymous
/// and attribute spellings.
// Cost: O(n), n = size of the target and source.
fn expression_assign(names: &NameScope, node: &RakuAstNode) -> Result<Option<Expr>, ParseFailure> {
    let left = named_child(node, "left")?;
    if matches!(
        left.class,
        RakuAstClass::VarLexical
            | RakuAstClass::VarDynamic
            | RakuAstClass::VarAttribute
            | RakuAstClass::VarPackage
    ) || super::anon_state::is_anonymous(left)
    {
        return Ok(None);
    }
    // A sigilless variable (`my \v`, `-> \x`) assigns into what it is bound
    // to ([`lower_assign`]); only a term spelled otherwise lowers here.
    if left.class == RakuAstClass::TermName
        && matches!(
            name_parts::name_shape(named_child_or_positional(left)?),
            Some(NameShape::Identifier(name))
                if name.starts_with(|c: char| c.is_alphabetic() || c == '_')
        )
    {
        return Ok(None);
    }
    let target = lower_expr(names, left)?;
    // `sub f { } = 3`, `class C { } = 3`: the declared object is immutable.
    if let Expr::DoStmt(declaration) = &target
        && matches!(
            **declaration,
            Stmt::SubDecl { .. }
                | Stmt::ClassDecl { .. }
                | Stmt::RoleDecl { .. }
                | Stmt::EnumDecl { .. }
        )
    {
        let source = lower_expr(names, named_child(node, "right")?)?;
        return Ok(Some(super::literal_assign_ro_expr(target, source)));
    }
    if matches!(target, Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_))
        || !(super::assign_lower::is_expression_target(&target)
            || super::assign_lower::is_callable_lvalue_target(&target)
            || super::assign_lower::is_item_target(&target))
    {
        return Ok(None);
    }
    let source = lower_expr(names, named_child(node, "right")?)?;
    Ok(Some(super::assign_lower::lower_expression(
        crate::ast::parsed::Assign::written(target, source),
    )))
}

fn lower_assign(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    // `v = …` where `v` is a sigilless term (`my \v = @a`) assigns into what
    // the term is bound to.
    let left = named_child(node, "left")?;
    // `$ = EXPR`: an assignment to an anonymous scalar.
    if super::anon_state::is_anonymous(left) {
        return Ok(Stmt::Assign {
            name: super::anon_state::assign_target(left)?,
            expr: lower_expr(names, named_child(node, "right")?)?,
            op: crate::ast::AssignOp::Assign,
            target_is_sigilless: false,
        });
    }
    if left.class == RakuAstClass::TermName
        && let Some(NameShape::Identifier(name)) =
            name_parts::name_shape(named_child_or_positional(left)?)
    {
        return Ok(Stmt::Assign {
            name,
            expr: lower_expr(names, named_child(node, "right")?)?,
            op: crate::ast::AssignOp::Assign,
            target_is_sigilless: true,
        });
    }
    let (name, expr) = lower_assign_parts(names, node)?;
    // `$.x = v` writes through the attribute's rw accessor; the parser builds
    // it as an assignment expression, as `Stmt::Assign` has no accessor path.
    if name.starts_with('.') {
        return Ok(Stmt::Expr(Expr::AssignExpr {
            name,
            expr: Box::new(expr),
            is_bind: false,
        }));
    }
    Ok(Stmt::Assign {
        name,
        expr,
        op: crate::ast::AssignOp::Assign,
        target_is_sigilless: false,
    })
}

/// The source spelling of a variable node: `$x` for a `Var::Lexical`, `$*x`
/// for a `Var::Dynamic` (the parser names it `*x` after the sigil), and the
/// sigil plus the `::`-joined name for a `Var::Package` (`$Foo::v`), which is
/// how the parser names a package-qualified variable.
fn variable_spelling(node: &RakuAstNode) -> Result<String, ParseFailure> {
    match node.class {
        RakuAstClass::VarLexical | RakuAstClass::VarDynamic | RakuAstClass::VarAttribute => {
            match positional_leaf(node)?.view() {
                ItemView::Str(s) => Ok(s.to_string()),
                _ => Err(unsupported(node)),
            }
        }
        // `Var::Doc.new("pod")` is `$=pod`, which the parser names `=pod`.
        RakuAstClass::VarDoc => match positional_leaf(node)?.view() {
            ItemView::Str(s) => Ok(format!("$={}", s)),
            _ => Err(unsupported(node)),
        },
        // `Var::Slang.new(name => "MAIN")` is `$~MAIN`.
        RakuAstClass::VarSlang => Ok(format!("$~{}", leaf_str(node, "name")?)),
        // `$.x` -> the whole spelling is the `name`; the `$.x(1)` form (an
        // `args` field) is a method call, which the parser keeps elsewhere.
        RakuAstClass::VarAttributePublic if !node.fields.iter().any(|f| f.name == Some("args")) => {
            leaf_str(node, "name")
        }
        RakuAstClass::VarPackage => {
            let sigil = leaf_str(node, "sigil")?;
            if !matches!(sigil.as_str(), "$" | "@" | "%" | "&") {
                return Err(unsupported(node));
            }
            match name_parts::name_shape(named_child(node, "name")?) {
                Some(NameShape::Identifier(name)) => Ok(format!("{sigil}{name}")),
                _ => Err(unsupported(node)),
            }
        }
        _ => Err(unsupported(node)),
    }
}

/// The identifier string of a call node's `name` (a `Name`) child.
pub fn call_name_str(node: &RakuAstNode) -> Result<String, ParseFailure> {
    match name_parts::name_shape(named_child(node, "name")?) {
        Some(NameShape::Identifier(name)) => Ok(name),
        // `C.WHO::`: the parser keeps the trailing `::` in the method's name.
        Some(NameShape::Stash(name)) if node.class == RakuAstClass::CallMethod => Ok(name),
        _ => Err(unsupported(node)),
    }
}

/// A named call `f(1, 2)` / `f` -> `Expr::Call`.
///
/// The parser stamps internal arguments onto a call so the callee can report
/// the caller's line: a call-site marker on an argument-less call of a routine
/// the unit declares, and the markers of a `Test` assertion and of `callframe`
/// / `caller`. The node has no argument for them (rakudo's tree has none), so
/// they are put back here, from the line the statement began on. Without the
/// marker a zero-argument call of a user routine takes the plain `CallFunc`
/// path, which the parser's own trees never reach.
// Cost: O(n), n = size of the call's arguments.
fn lower_named_call(names: &NameScope, node: &RakuAstNode) -> Result<Expr, ParseFailure> {
    let name = call_name_str(node)?;
    if super::declared_routines::is_source_bareword(node) {
        return Ok(Expr::BareWord(name));
    }
    let mut args = arg_exprs(names, node)?;
    // `last` / `next` / `redo` in expression position are the parser's
    // `ControlFlow` unless the unit declares a routine of that name.
    let kind = match name.as_str() {
        "last" => Some(crate::ast::ControlFlowKind::Last),
        "next" => Some(crate::ast::ControlFlowKind::Next),
        "redo" => Some(crate::ast::ControlFlowKind::Redo),
        _ => None,
    };
    if let Some(kind) = kind
        && !super::declared_routines::is_declared(names, &name)
        && !super::declared_routines::is_user_call(node)
    {
        let flow = |label, value| Expr::ControlFlow {
            kind,
            label,
            value,
            take_value: false,
        };
        match args.as_slice() {
            [] => return Ok(flow(None, None)),
            [expr] => {
                if let Some(label) = super::label_context::expression_name(expr) {
                    return Ok(flow(Some(label), None));
                }
                if name != "redo"
                    && let Some(expr) = crate::parser::loop_control_expr(&name, args.clone())
                {
                    return Ok(expr);
                }
            }
            _ => {}
        }
    }
    // `not(...)` / `so(...)` with one argument is the parser's prefix operator
    // (its argument is evaluated once, in boolean context), not a sub call.
    if matches!(name.as_str(), "not" | "so")
        && args.len() == 1
        && !matches!(&args[0], Expr::Unary { op, .. } if *op == crate::token_kind::TokenKind::Pipe)
        && !super::declared_routines::is_declared(names, &name)
        && !super::declared_routines::is_user_call(node)
    {
        let op = if name == "not" {
            crate::token_kind::TokenKind::Bang
        } else {
            crate::token_kind::TokenKind::Question
        };
        return Ok(Expr::Unary {
            op,
            expr: Box::new(args.remove(0)),
            word: false,
        });
    }
    if let Some(line) = super::origin::current_line() {
        if args.is_empty() && super::declared_routines::is_declared(names, &name) {
            args.push(crate::parser::callsite_line_arg(line));
        }
        crate::parser::stamp_call_site_markers(&name, line, &mut args);
    }
    let user_call = super::declared_routines::is_user_call(node);
    let name = crate::symbol::Symbol::intern(&name);
    if user_call {
        Ok(Expr::UserRoutineCall {
            name,
            args,
            listop: node.class == RakuAstClass::CallNameWithoutParentheses,
        })
    } else {
        Ok(Expr::Call {
            name,
            args,
            listop: false,
        })
    }
}

/// The lowered positional arguments of a call node's `args` (`ArgList`) child, or
/// an empty vec when there are none.
pub(super) fn arg_exprs(names: &NameScope, node: &RakuAstNode) -> Result<Vec<Expr>, ParseFailure> {
    match node.fields.iter().find(|f| f.name == Some("args")) {
        Some(f) => arg_list_exprs(names, child_node(&f.value)?),
        None => Ok(Vec::new()),
    }
}

/// The lowered arguments of an `ArgList` node.
// Cost: O(n), n = nodes of the arguments.
pub(super) fn arg_list_exprs(
    names: &NameScope,
    arglist: &RakuAstNode,
) -> Result<Vec<Expr>, ParseFailure> {
    arglist
        .fields
        .iter()
        .filter(|af| !super::is_unvisited_field(arglist, af))
        .map(|af| lower_expr(names, child_node(&af.value)?))
        .collect()
}

/// Lower a plain `my $x = EXPR` declaration to `Stmt::VarDecl`. Scoped/typed/
/// attribute forms (which carry `scope`/`type`/`twigil`/`traits` fields) are the
/// coverage boundary.
pub(super) fn lower_var_decl(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    finish_kept(names, lower_var_decl_kept(names, node)?)
}

/// A declaration in expression position (`(my Int $x .= new(4)).^name`,
/// where rakudo drops the parentheses): a `.=` declaration is the one
/// expression-position declaration, not the statement-level expansion.
// Cost: O(n), n = size of the declaration.
pub(super) fn lower_expression_declaration(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Stmt, ParseFailure> {
    let kept = if node.class == RakuAstClass::VarDeclarationAnonymous {
        // The statement dispatch would expand the `.=` form at statement level.
        lower_var_decl_kept(names, node)?
    } else {
        lower_stmt_kept(names, node)?
    };
    Ok(match kept {
        Stmt::Ast(kept) => match *kept {
            crate::ast::parsed::ParsedStmt::MethodAssignDecl(form) => {
                match crate::ast::method_assign_decl::expression_declaration(&form) {
                    Some(single) => single,
                    None => crate::ast::method_assign_decl::expand(*form),
                }
            }
            other => super::lower_parsed_stmt(names, other)?,
        },
        other => other,
    })
}

/// [`lower_var_decl`], except that a `.=` declaration comes back as its
/// written [`crate::ast::parsed::ParsedStmt::MethodAssignDecl`] (in `Stmt::Ast`).
pub(super) fn lower_var_decl_kept(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Stmt, ParseFailure> {
    // `my %h does R`: the role is a trait the parser expands separately. An
    // attribute (`has $.x does R`) reads its own traits.
    let is_attribute = matches!(leaf_str(node, "scope").as_deref(), Ok("has" | "HAS"))
        || matches!(leaf_str(node, "twigil").as_deref(), Ok("." | "!"));
    // `my $x will begin { ... }`: the parser's phasers after the declaration.
    if !is_attribute && let Some(split) = super::var_will::split(names, node)? {
        let super::var_will::SplitWill {
            node: stripped,
            phasers,
            first_will,
        } = split;
        let mut declaration = lower_var_decl(names, &stripped)?;
        let Stmt::VarDecl { name, marks, .. } = &mut declaration else {
            return Err(unsupported(node));
        };
        marks.will_traits_pos = u16::try_from(first_will).ok();
        let name = name.clone();
        return super::conditional_lower::lower_parsed(
            names,
            crate::ast::parsed::ParsedStmt::WillDecl {
                decl: Box::new(declaration),
                name,
                phasers,
            },
        );
    }
    if !is_attribute && let Some((stripped, roles)) = super::var_does::split(node)? {
        let declaration = lower_var_decl_plain(names, &stripped)?;
        if names
            .unit()
            .routines
            .contains(crate::ast::var_does::HANDLER)
        {
            return super::var_does::lower_traits(names, node, declaration, &roles);
        }
        return super::var_does::lower_expansion(names, node, declaration, &roles);
    }
    lower_var_decl_plain(names, node)
}

fn lower_var_decl_plain(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    // `scope => "has"` is an attribute declaration, not a variable one; it is
    // the only scope that lowers (the view renders no other).
    // `our $.x` / `my $.x` (a public or private class-level attribute) is one
    // too, by its twigil.
    if matches!(leaf_str(node, "scope").as_deref(), Ok("has" | "HAS"))
        || matches!(leaf_str(node, "twigil").as_deref(), Ok("." | "!"))
    {
        return super::attribute_decl::lower(names, node);
    }
    // `is export` is the parsed declaration's flag and tags, not a custom trait.
    let (stripped, header) = super::package_header::strip(names, node, true)?;
    let node = &stripped;
    let (is_export, export_tags) = match header.export_tags {
        Some(tags) => (true, tags),
        None => (false, Vec::new()),
    };
    // The remaining scopes the view renders are `our` and `state`; `my` is
    // the default and carries no `scope` field at all. Anything else (a scope
    // raku has that the view never emits) stays the boundary.
    let (is_our, is_state) = match node.fields.iter().find(|f| f.name == Some("scope")) {
        None => (false, false),
        Some(_) => match leaf_str(node, "scope")?.as_str() {
            "our" => (true, false),
            "state" => (false, true),
            "my" => (false, false),
            _ => return Err(unsupported(node)),
        },
    };
    // Only an `our` variable can be exported; the parser rejects the rest.
    if is_export && !is_our {
        return Err(unsupported(node));
    }
    // `*` is a dynamic variable (`my $*x`); any other twigil on a non-`has`
    // declaration stays the boundary.
    let is_dynamic = match node.fields.iter().find(|f| f.name == Some("twigil")) {
        None => false,
        Some(_) if leaf_str(node, "twigil")? == "*" => true,
        Some(_) => return Err(unsupported(node)),
    };
    let type_constraint = match node.fields.iter().find(|f| f.name == Some("type")) {
        Some(f) => Some(simple_type_name(names, node, child_node(&f.value)?)?),
        None => None,
    };
    let super::decl_traits::LoweredTraits {
        traits: mut custom_traits,
        dynamic: dynamic_trait,
        dynamic_pos,
        of_type,
    } = super::decl_traits::lower_with_of(names, node)?;
    let mut marks = crate::ast::var_marks::VarMarks::default();
    // `my @a of Int`: the `Trait::Of` is the declaration's type.
    let type_constraint = match (type_constraint, of_type) {
        (Some(_), Some(_)) => return Err(unsupported(node)),
        (None, Some(of_type)) => {
            marks.type_from_of = true;
            Some(of_type)
        }
        (written, None) => written,
    };
    if let Some(argument) = &dynamic_trait {
        marks.dynamic_argument = argument.clone().map(Box::new);
        marks.dynamic_trait_pos = u16::try_from(dynamic_pos).ok();
    }
    let sigil = leaf_str(node, "sigil")?;
    // As the parser does: `my Int &f` holds a `Callable[Int]`.
    let type_constraint = match type_constraint {
        Some(returned) if sigil == "&" && !returned.starts_with("::") => {
            Some(format!("Callable[{returned}]"))
        }
        other => other,
    };
    let mut type_constraint =
        super::keyed_hash::lower(names, node, &sigil, type_constraint, &mut marks)?;
    marks.imply_element_type(
        sigil.chars().next().unwrap_or('$'),
        &custom_traits,
        &mut type_constraint,
        false,
    );
    if !marks.type_quant_hash(
        sigil.chars().next().unwrap_or('$'),
        &mut custom_traits,
        &mut type_constraint,
    ) {
        return Err(unsupported(node));
    }
    let anonymous = node.class == RakuAstClass::VarDeclarationAnonymous;
    let desigil = if anonymous {
        // The parser's names for a bare declared `$` / `@` / `%`.
        match sigil.as_str() {
            "&" => "__ANON_CODE__".to_string(),
            _ => crate::ast::anon_state::fresh_declared_name(),
        }
    } else {
        let desigil_node = named_child(node, "desigilname")?;
        if let Some(name) = super::name_colonpairs::lower(names, desigil_node) {
            name?
        } else {
            match name_parts::name_shape(desigil_node) {
                // `my $a::b`: a package-qualified name, `::`-joined as the parser
                // keeps it (`Name.from-identifier-parts("a", "b")`).
                Some(NameShape::Identifier(name))
                    if !name_parts::has_leading_empty(desigil_node) =>
                {
                    name
                }
                _ => return Err(unsupported(node)),
            }
        }
    };
    let twigil = if is_dynamic { "*" } else { "" };
    let is_dynamic = is_dynamic || dynamic_trait.is_some();
    let name = if sigil == "$" && twigil.is_empty() && desigil == "self" {
        // The user lexical `$self` is keyed apart from the invocant (ADR-0061).
        crate::env_key_names::LEX_SELF.to_string()
    } else if sigil == "$" {
        format!("{twigil}{desigil}")
    } else {
        format!("{sigil}{twigil}{desigil}")
    };
    // The initializer field is present only for `= EXPR`; without it a plain
    // `my $x` declares an undefined value.
    let mut is_binding = false;
    let mut call_assign = None;
    let (expr, has_initializer) = match node.fields.iter().find(|f| f.name == Some("initializer")) {
        Some(_) => {
            let init = named_child(node, "initializer")?;
            is_binding = init.class == RakuAstClass::InitializerBind;
            if init.class == RakuAstClass::InitializerCallAssign {
                let call = named_child_or_positional(init)?;
                call_assign = Some(super::dynamic_method::call_assign_initializer(names, call)?);
                (Expr::Literal(crate::ast::Literal::NIL), false)
            } else {
                let source = named_child_or_positional(init)?;
                let value = lower_expr(names, source)?;
                // The parser keeps initializer parentheses. Assignment codegen
                // uses that grouping for itemization and multi-match results.
                let value = if source.class == RakuAstClass::CircumfixParentheses
                    && !matches!(value, Expr::Grouped(_) | Expr::PositionalPair(_))
                {
                    Expr::Grouped(Box::new(value))
                } else {
                    value
                };
                (value, !is_binding)
            }
        }
        // The same sigil-aware default the parser gives an uninitialized
        // declaration: `my @a` is an empty Array and `my %h` an empty Hash,
        // not a container holding `Nil` (which read back as `[(Any)]`, #9568).
        None => (
            match sigil.as_str() {
                "@" => Expr::Literal(crate::ast::Literal::empty_array()),
                "%" => Expr::Hash(Vec::new(), crate::ast::HashSpelling::Composer),
                _ => crate::parser::seed_type(type_constraint.as_deref(), &custom_traits)
                    .map(crate::parser::typed_default_expr)
                    .unwrap_or_else(|| Expr::Literal(crate::ast::Literal::NIL)),
            },
            false,
        ),
    };
    // `my Int $x where * > 0`: the `where` field, the declaration's last.
    let where_constraint = match node.fields.iter().find(|f| f.name == Some("where")) {
        None => None,
        Some(f) => Some(Box::new(lower_expr(names, child_node(&f.value)?)?)),
    };
    if where_constraint.is_some() && call_assign.is_some() {
        return Err(unsupported(node));
    }
    // A shaped array: the parser's `Array.new(shape => ..., data => ...)`.
    let shape_dims = super::keyed_hash::lower_dimensions(names, node, &sigil)?;
    if shape_dims.is_some() && is_binding {
        return Err(unsupported(node));
    }
    if let Some((method, callee, args)) = call_assign {
        return Ok(Stmt::Ast(Box::new(
            crate::ast::parsed::ParsedStmt::MethodAssignDecl(Box::new(
                crate::ast::method_assign_decl::MethodAssignDecl {
                    name,
                    anonymous,
                    type_constraint,
                    is_state,
                    is_our,
                    is_dynamic,
                    is_export,
                    export_tags: export_tags.clone(),
                    custom_traits,
                    marks,
                    where_constraint: None,
                    method: crate::symbol::Symbol::intern(&method),
                    callee: callee.map(Box::new),
                    quoted: false,
                    args,
                    chain: None,
                    // The parser keeps a shaped `.=` declaration's dimensions for
                    // its source only (`my @c[2;2] .= new(:shape(2,2), …)`).
                    shape: shape_dims,
                    is_v6c: crate::parser::current_language_version_starts_with("6.c"),
                },
            )),
        )));
    }
    let expr = match shape_dims {
        Some(dims) if has_initializer => {
            marks.shaped = true;
            crate::ast::shaped_decl::new_with_data_expr(dims, expr)
        }
        Some(dims) => crate::ast::shaped_decl::new_expr(dims),
        None => expr,
    };
    // `:=`: the same declaration the parser builds, expanded by the same
    // function (`ast::bind_decl`). A natively typed scalar cannot be bound;
    // the parser rejects it, and this path stays the boundary for it.
    if is_binding {
        let bound_name = name.clone();
        if crate::ast::bind_decl::is_scalar_bind_name(&name)
            && type_constraint
                .as_deref()
                .is_some_and(crate::native_types::is_native_array_element_type)
        {
            return Err(unsupported(node));
        }
        return super::conditional_lower::lower_parsed(
            names,
            crate::ast::parsed::ParsedStmt::BindDecl(Box::new(Stmt::VarDecl {
                anonymous,
                name,
                expr,
                type_constraint,
                is_state,
                is_our,
                is_dynamic,
                is_export,
                export_tags: export_tags.clone(),
                custom_traits,
                has_initializer,
                constant: None,
                bind: crate::ast::bind_decl::is_scalar_bind_name(&bound_name)
                    .then_some(crate::ast::bind_decl::BindKind::Scalar),
                marks,
                where_constraint,
            })),
        );
    }
    Ok(Stmt::VarDecl {
        anonymous,
        name,
        expr,
        type_constraint,
        is_state,
        is_our,
        is_dynamic,
        is_export,
        export_tags,
        custom_traits,
        has_initializer,
        constant: None,
        bind: None,
        marks,
        where_constraint,
    })
}

/// The value of a leaf-valued named field (e.g. `sigil => "$"`), as a `String`.
pub(super) fn leaf_str(node: &RakuAstNode, name: &str) -> Result<String, ParseFailure> {
    let field = node
        .fields
        .iter()
        .find(|f| f.name == Some(name))
        .ok_or_else(|| unsupported(node))?;
    match &field.value {
        RakuAstFieldValue::Node(v) => match v.view() {
            ItemView::Str(s) => Ok(s.to_string()),
            _ => Err(unsupported(node)),
        },
        _ => Err(unsupported(node)),
    }
}

/// The child node of an `Initializer::Assign` — its single positional child.
pub(super) fn named_child_or_positional(node: &RakuAstNode) -> Result<&RakuAstNode, ParseFailure> {
    match node.fields.first() {
        Some(f) if f.name.is_none() => child_node(&f.value),
        _ => Err(unsupported(node)),
    }
}

/// Lower a `RakuAST::Name` used as a term. Static names are the barewords that
/// the parser already uses for declared constants; a stash lookup (`Foo::`,
/// a trailing empty edge) is the parser's `PseudoStash`; a leading empty edge
/// followed by an expression part is the dynamic `::(...)` lookup retained by
/// `Expr::IndirectTypeLookup`.
/// A setting term named by a bare identifier, as the parser produces it:
/// `True`/`False` are the Bool literals the parser folds them to (a
/// `BareWord("False")` would evaluate to the string), anything else the
/// bareword. Shared by `Term::Enum` and `Term::Name`, which rakudo both
/// resolve against the setting.
// Cost: O(1).
pub(super) fn term_identifier_expr(names: &NameScope, name: &str) -> Expr {
    match name {
        "True" | "False" if !super::shadowed_terms::is_keyword_shadowed(names, name) => {
            let value = Item::truth(name == "True");
            // In a unit that imported through a run-time `sub EXPORT` hook the
            // parser keeps the keyword shadowable (#9047); so does lowering.
            if crate::parser::term_keywords_shadowable() {
                Expr::ShadowableTermKeyword {
                    name: crate::symbol::Symbol::intern(name),
                    value: crate::ast::Literal::from(value),
                }
            } else {
                Expr::Literal(crate::ast::Literal::from(value))
            }
        }
        // `Empty` is the empty Slip literal the parser folds it to (a
        // `BareWord("Empty")` as a `use` argument would be read as a tag).
        "Empty" if !super::shadowed_terms::is_shadowed(names, name) => {
            let value = crate::ast::Literal::empty_slip();
            if crate::parser::term_keywords_shadowable() {
                Expr::ShadowableTermKeyword {
                    name: crate::symbol::Symbol::intern(name),
                    value,
                }
            } else {
                Expr::Literal(value)
            }
        }
        // The math constants are the numeric literals the parser folds them to,
        // unless the unit declares a term of that name.
        "pi" | "\u{3c0}" if !super::shadowed_terms::is_shadowed(names, name) => {
            Expr::Literal(crate::ast::Literal::num(std::f64::consts::PI))
        }
        "tau" | "\u{3c4}" if !super::shadowed_terms::is_shadowed(names, name) => {
            Expr::Literal(crate::ast::Literal::num(std::f64::consts::TAU))
        }
        "e" | "\u{1D452}" if !super::shadowed_terms::is_shadowed(names, name) => {
            Expr::Literal(crate::ast::Literal::num(std::f64::consts::E))
        }
        _ => Expr::BareWord(name.to_string()),
    }
}

/// The stash a `Call::Name` names when it is the argument-less form Rakudo
/// gives an unresolved stash lookup (`Foo::`), or `None` for an ordinary call.
fn call_name_stash(node: &RakuAstNode) -> Option<String> {
    if node.fields.iter().any(|f| f.name == Some("args")) {
        return None;
    }
    match name_parts::name_shape(named_child(node, "name").ok()?)? {
        NameShape::Stash(stash) => Some(stash),
        _ => None,
    }
}

/// Lower a regex assertion name, preserving qualified name-part boundaries in
/// the execution spelling used by the existing matcher.
pub(super) fn lower_regex_subrule_name(node: &RakuAstNode) -> Result<String, ParseFailure> {
    if node.class != RakuAstClass::Name {
        return Err(unsupported(node));
    }
    // `<statement:if>`: the colonpairs are part of the rule's name.
    if let Some(suffix) = super::regex_sym::colonpair_suffix(node)? {
        let mut base = node.clone();
        base.fields.retain(|field| field.name != Some("colonpairs"));
        return Ok(lower_regex_subrule_name(&base)? + &suffix);
    }
    if let Some(field) = node.fields.iter().find(|field| field.name == Some("parts")) {
        let RakuAstFieldValue::List(parts) = &field.value else {
            return Err(unsupported(node));
        };
        if parts.is_empty() {
            return Err(unsupported(node));
        }
        let mut names = Vec::with_capacity(parts.len());
        for part in parts {
            let ItemView::RakuAst(part) = part.view() else {
                return Err(unsupported(node));
            };
            if part.class != RakuAstClass::NamePartSimple {
                return Err(unsupported(node));
            }
            let value = positional_leaf(part)?;
            let ItemView::Str(name) = value.view() else {
                return Err(unsupported(node));
            };
            if name.is_empty() {
                return Err(unsupported(node));
            }
            names.push(name.to_string());
        }
        return Ok(names.join("::"));
    }
    let value = positional_leaf(node)?;
    let ItemView::Str(name) = value.view() else {
        return Err(unsupported(node));
    };
    Ok(name.to_string())
}

fn lower_regex_subrule_args(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<crate::regex_tree::SubruleArgs, ParseFailure> {
    let Some(field) = node.fields.iter().find(|field| field.name == Some("args")) else {
        return Ok(crate::regex_tree::SubruleArgs {
            args: Vec::new(),
            source: None,
            literal_hash_indices: Vec::new(),
            colonpair_values: Vec::new(),
            colonpair_variables: Vec::new(),
            colonpair_trues: Vec::new(),
            colonpair_falses: Vec::new(),
        });
    };
    let args = child_node(&field.value)?;
    if args.class != RakuAstClass::ArgList {
        return Err(unsupported(node));
    }
    let mut lowered = Vec::with_capacity(args.fields.len());
    let mut sources = Vec::with_capacity(args.fields.len());
    let mut literal_hash_indices = Vec::with_capacity(args.fields.len());
    let mut colonpair_values = Vec::with_capacity(args.fields.len());
    let mut colonpair_variables = Vec::with_capacity(args.fields.len());
    let mut colonpair_trues = Vec::with_capacity(args.fields.len());
    let mut colonpair_falses = Vec::with_capacity(args.fields.len());
    for field in &args.fields {
        if field.name.is_some() {
            return Err(unsupported(node));
        }
        let argument = child_node(&field.value)?;
        literal_hash_indices.push(is_literal_hash_index(argument));
        colonpair_values.push(is_colonpair_value(argument));
        colonpair_variables.push(is_colonpair_variable(argument));
        colonpair_trues.push(is_colonpair_true(argument));
        colonpair_falses.push(is_colonpair_false(argument));
        sources.push(regex_subrule_argument_source(names, argument)?);
        lowered.push(lower_expr(names, argument)?);
    }
    Ok(crate::regex_tree::SubruleArgs {
        args: lowered,
        source: Some(sources.join(", ")),
        literal_hash_indices,
        colonpair_values,
        colonpair_variables,
        colonpair_trues,
        colonpair_falses,
    })
}

fn is_literal_hash_index(node: &RakuAstNode) -> bool {
    node.class == RakuAstClass::ApplyPostfix
        && named_child(node, "postfix")
            .is_ok_and(|postfix| postfix.class == RakuAstClass::PostcircumfixLiteralHashIndex)
}

fn is_colonpair_value(node: &RakuAstNode) -> bool {
    node.class == RakuAstClass::ColonPairValue
}

fn is_colonpair_variable(node: &RakuAstNode) -> bool {
    node.class == RakuAstClass::ColonPairVariable
}

fn is_colonpair_true(node: &RakuAstNode) -> bool {
    node.class == RakuAstClass::ColonPairTrue
}

fn is_colonpair_false(node: &RakuAstNode) -> bool {
    node.class == RakuAstClass::ColonPairFalse
}

pub(super) fn regex_subrule_argument_source(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<String, ParseFailure> {
    if is_literal_hash_index(node) {
        let operand = lower_expr(names, named_child(node, "operand")?)?;
        let postfix = named_child(node, "postfix")?;
        let index = lower_expr(names, named_child(postfix, "index")?)?;
        return Ok(format!(
            "{}<{}>",
            crate::regex_tree::expression_source(&operand).ok_or_else(|| unsupported(node))?,
            regex_literal_hash_index_source(&index).ok_or_else(|| unsupported(node))?,
        ));
    }
    if is_colonpair_value(node) {
        let key = leaf_str(node, "key")?;
        let value = lower_expr(names, named_child(node, "value")?)?;
        let value = match value {
            Expr::Grouped(inner) => *inner,
            value => value,
        };
        let explicit_pointy_source = match &value {
            Expr::AnonSubParams {
                params,
                param_defs,
                body,
                is_rw: false,
                is_raw: false,
                is_whatever_code: false,
                return_type: None,
                declarator: crate::ast::RoutineDeclarator::PointyBlock,
                ..
            } if !params.is_empty() => pointy_block_source(param_defs, body),
            _ => None,
        };
        let block_body = match &value {
            Expr::AnonSub {
                is_block: true,
                body,
                ..
            } => Some(body),
            Expr::AnonSubParams { body, .. }
                if crate::ast::placeholders::is_implicit_placeholder_block(&value) =>
            {
                Some(body)
            }
            _ => None,
        };
        let value = if let Some(source) = explicit_pointy_source {
            format!(":{key}({source})")
        } else if let Some(body) = block_body {
            let body = block_value_source(body).ok_or_else(|| unsupported(node))?;
            format!(":{key}{body}")
        } else if let Expr::Hash(pairs, crate::ast::HashSpelling::Composer) = &value {
            let body = hash_composer_source(pairs).ok_or_else(|| unsupported(node))?;
            format!(":{key}{body}")
        } else {
            let value = colonpair_value_source(&value).ok_or_else(|| unsupported(node))?;
            format!(":{key}({value})")
        };
        return Ok(value);
    }
    if is_colonpair_true(node) {
        let value = positional_leaf(node)?;
        let ItemView::Str(key) = value.view() else {
            return Err(unsupported(node));
        };
        return Ok(format!(":{key}"));
    }
    if is_colonpair_false(node) {
        let value = positional_leaf(node)?;
        let ItemView::Str(key) = value.view() else {
            return Err(unsupported(node));
        };
        return Ok(format!(":!{key}"));
    }
    if is_colonpair_variable(node) {
        let value = lower_expr(names, named_child(node, "value")?)?;
        let value =
            crate::regex_tree::expression_source(&value).ok_or_else(|| unsupported(node))?;
        return Ok(format!(":{value}"));
    }
    let expr = lower_expr(names, node)?;
    // A block-literal argument (`<demo: { key => 1 }>`) is a hash composer.
    if let Expr::Hash(pairs, crate::ast::HashSpelling::Composer) = &expr {
        return hash_composer_source(pairs).ok_or_else(|| unsupported(node));
    }
    crate::regex_tree::expression_source(&expr).ok_or_else(|| unsupported(node))
}

fn regex_literal_hash_index_source(index: &Expr) -> Option<String> {
    if let Expr::Literal(value) = index
        && let crate::ast::LitView::Str(key) = value.view()
        && crate::parser::is_identifier_spelling(key)
    {
        return Some(key.to_string());
    }
    crate::regex_tree::expression_source(index)
}

fn colonpair_value_source(expr: &Expr) -> Option<String> {
    match expr {
        // `:name(a, b)` lowers to an ArrayLiteral internally, but its source
        // value is a parenthesized comma list rather than an Array composer.
        Expr::ArrayLiteral(items) => items
            .iter()
            .map(crate::regex_tree::expression_source)
            .collect::<Option<Vec<_>>>()
            .map(|parts| parts.join(", ")),
        expr => crate::regex_tree::expression_source(expr),
    }
}

/// Render the deliberately small explicit pointy-signature subset accepted by
/// the regex colonpair write direction. The source parser already supports all
/// closure signatures; this helper reconstructs ordinary multiple bare scalar
/// parameters, one named scalar parameter, one typed scalar parameter, and one
/// defaulted scalar parameter from a hand-built RakuAST tree. Slurpy and
/// trait-bearing parameters remain separate boundaries.
fn pointy_block_source(
    param_defs: &[crate::ast::ParamDef],
    body: &[crate::ast::Stmt],
) -> Option<String> {
    let ordinary_parameter = |param: &crate::ast::ParamDef| {
        !param.name.is_empty()
            && param
                .name
                .chars()
                .all(|ch| ch.is_ascii_alphanumeric() || ch == '_')
            && !param.slurpy
            && !param.double_slurpy
            && !param.onearg
            && !param.sigilless
            && param.type_capture.is_none()
            && param.literal_value.is_none()
            && param.sub_signature.is_none()
            && param.where_constraint.is_none()
            && param.no_traits()
            && !param.optional_marker
            && param.outer_sub_signature.is_none()
            && param.code_signature.is_none()
            && !param.is_invocant
            && param.shape_constraints.is_none()
            && param.trait_args.is_empty()
    };

    let params = if let [param] = param_defs {
        if !ordinary_parameter(param) {
            return None;
        }
        let simple_type_name = |type_name: &str| {
            name_parts::identifier_segments(type_name).all(|part| {
                !part.is_empty()
                    && part
                        .chars()
                        .all(|ch| ch.is_ascii_alphanumeric() || ch == '_')
            })
        };
        if param.named {
            if param.type_constraint.is_some() || param.required {
                return None;
            }
            match param.default.as_ref() {
                Some(default) => format!(
                    ":${} = {}",
                    param.name,
                    crate::regex_tree::expression_source(default)?
                ),
                None => format!(":${}", param.name),
            }
        } else {
            match (
                param.type_constraint.as_deref(),
                param.default.as_ref(),
                param.required,
            ) {
                (Some(type_name), None, true) if simple_type_name(type_name) => {
                    format!("{type_name} ${}", param.name)
                }
                (Some(type_name), Some(default), false) if simple_type_name(type_name) => format!(
                    "{type_name} ${} = {}",
                    param.name,
                    crate::regex_tree::expression_source(default)?
                ),
                (None, Some(default), false) => format!(
                    "${} = {}",
                    param.name,
                    crate::regex_tree::expression_source(default)?
                ),
                _ => return None,
            }
        }
    } else {
        if param_defs.len() < 2
            || !param_defs.iter().all(|param| {
                ordinary_parameter(param)
                    && !param.named
                    && param.type_constraint.is_none()
                    && param.default.is_none()
                    && param.required
            })
        {
            return None;
        }
        param_defs
            .iter()
            .map(|param| format!("${}", param.name))
            .collect::<Vec<_>>()
            .join(", ")
    };

    if param_defs.is_empty() {
        return None;
    }
    Some(format!("-> {params} {}", block_value_source(body)?))
}

/// Render the small block subset used by a constructed regex's block-valued
/// colonpair. `SetLine` markers are compiler metadata and do not belong in the
/// reconstructed source. A comma list made entirely of fat-arrow pairs is
/// rendered without the internal `ArrayLiteral` brackets, because the source
/// parser intentionally reads `{ key => value, ... }` as a hash composer.
fn block_value_source(body: &[crate::ast::Stmt]) -> Option<String> {
    let mut expressions = Vec::new();
    for stmt in body {
        match stmt {
            crate::ast::Stmt::SetLine(..) => {}
            crate::ast::Stmt::Expr(Expr::ArrayLiteral(items)) => {
                if !items.iter().all(|item| {
                    matches!(
                        item,
                        Expr::Binary {
                            op: crate::token_kind::TokenKind::FatArrow,
                            ..
                        }
                    )
                }) {
                    return None;
                }
                expressions.push(
                    items
                        .iter()
                        .map(crate::regex_tree::expression_source)
                        .collect::<Option<Vec<_>>>()?
                        .join(", "),
                );
            }
            crate::ast::Stmt::Expr(expr) => {
                expressions.push(crate::regex_tree::expression_source(expr)?);
            }
            _ => return None,
        }
    }
    Some(format!("{{ {} }}", expressions.join("; ")))
}

/// The source of a `{a => 1, b => 2}` composer used as a colonpair value.
fn hash_composer_source(pairs: &[(String, Option<Expr>)]) -> Option<String> {
    let entries = pairs
        .iter()
        .map(|(key, value)| {
            let pair = Expr::Binary {
                left: Box::new(Expr::Literal(crate::ast::Literal::str(key.clone()))),
                op: crate::token_kind::TokenKind::FatArrow,
                right: Box::new(value.clone()?),
                form: Default::default(),
            };
            crate::regex_tree::expression_source(&pair)
        })
        .collect::<Option<Vec<_>>>()?;
    Some(format!("{{ {} }}", entries.join(", ")))
}

pub(super) fn lower_regex_node(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<RegexNode, ParseFailure> {
    if let Some(extension) = super::regex_extension::lower(names, node) {
        return extension;
    }
    match node.class {
        RakuAstClass::RegexLiteral => match positional_leaf(node)?.view() {
            ItemView::Str(text) => Ok(RegexNode::Literal(text.to_string())),
            _ => Err(unsupported(node)),
        },
        RakuAstClass::RegexQuote => {
            let quoted = named_child_or_positional(node)?;
            if quoted.class != RakuAstClass::QuotedString {
                return Err(unsupported(node));
            }
            let segments = list_field(quoted, "segments")?;
            let [segment] = segments else {
                return Err(unsupported(node));
            };
            let ItemView::RakuAst(segment) = segment.view() else {
                return Err(unsupported(node));
            };
            if segment.class != RakuAstClass::StrLiteral {
                return Err(unsupported(node));
            }
            match positional_leaf(segment)?.view() {
                ItemView::Str(text) => Ok(RegexNode::Quote(text.to_string())),
                _ => Err(unsupported(node)),
            }
        }
        RakuAstClass::RegexSequence
        | RakuAstClass::RegexAlternation
        | RakuAstClass::RegexSequentialAlternation => {
            let mut children = Vec::with_capacity(node.fields.len());
            for field in &node.fields {
                if field.name.is_some() {
                    return Err(unsupported(node));
                }
                children.push(lower_regex_node(names, child_node(&field.value)?)?);
            }
            match node.class {
                RakuAstClass::RegexSequence => Ok(RegexNode::Sequence(children)),
                RakuAstClass::RegexAlternation => Ok(RegexNode::Alternation(children)),
                RakuAstClass::RegexSequentialAlternation => {
                    Ok(RegexNode::SequentialAlternation(children))
                }
                _ => Err(unsupported(node)),
            }
        }
        RakuAstClass::RegexGroup => Ok(RegexNode::Group(Box::new(lower_regex_node(
            names,
            named_child_or_positional(node)?,
        )?))),
        RakuAstClass::RegexCapturingGroup => Ok(RegexNode::CapturingGroup(Box::new(
            lower_regex_node(names, named_child_or_positional(node)?)?,
        ))),
        RakuAstClass::RegexNamedCapture => {
            let array = bool_field(node, "array")?;
            let hash = bool_field(node, "hash")?;
            if array && hash {
                return Err(ParseFailure::new(
                    "RakuAST::Regex::NamedCapture cannot combine `array` and `hash`",
                ));
            }
            Ok(RegexNode::NamedCapture {
                name: leaf_str(node, "name")?,
                array,
                hash,
                regex: Box::new(lower_regex_node(names, named_child(node, "regex")?)?),
            })
        }
        RakuAstClass::RegexAssertionNamed
            if let Some(NameShape::Indirect {
                expr,
                tail,
                trailing: false,
            }) = name_parts::name_shape(named_child(node, "name")?)
                && tail.is_empty() =>
        {
            let expr = lower_expr(names, expr)?;
            Ok(RegexNode::SymbolicSubrule {
                source: crate::regex_tree::expression_source(&expr)
                    .ok_or_else(|| unsupported(node))?,
                expr: Box::new(expr),
                capturing: bool_field(node, "capturing")?,
            })
        }
        RakuAstClass::RegexAssertionNamed => Ok(RegexNode::Subrule {
            name: lower_regex_subrule_name(named_child(node, "name")?)?,
            capturing: bool_field(node, "capturing")?,
            args: super::regex_sym::args_from_name(named_child(node, "name")?)?.map(Box::new),
        }),
        RakuAstClass::RegexAssertionNamedArgs => {
            let args = lower_regex_subrule_args(names, node)?;
            Ok(RegexNode::Subrule {
                name: lower_regex_subrule_name(named_child(node, "name")?)?,
                capturing: bool_field(node, "capturing")?,
                args: Some(Box::new(args)),
            })
        }
        RakuAstClass::RegexAssertionAlias => {
            let assertion = named_child(node, "assertion")?;
            let (name, capturing, args) = match assertion.class {
                RakuAstClass::RegexAssertionNamed => (
                    lower_regex_subrule_name(named_child(assertion, "name")?)?,
                    bool_field(assertion, "capturing")?,
                    super::regex_sym::args_from_name(named_child(assertion, "name")?)?
                        .map(Box::new),
                ),
                RakuAstClass::RegexAssertionNamedArgs => {
                    let args = lower_regex_subrule_args(names, assertion)?;
                    (
                        lower_regex_subrule_name(named_child(assertion, "name")?)?,
                        bool_field(assertion, "capturing")?,
                        Some(Box::new(args)),
                    )
                }
                _ => return Err(unsupported(node)),
            };
            Ok(RegexNode::SubruleAlias {
                alias: leaf_str(node, "name")?,
                name,
                capturing,
                args,
            })
        }
        RakuAstClass::RegexAssertionLookahead => {
            let assertion = named_child(node, "assertion")?;
            match assertion.class {
                RakuAstClass::RegexAssertionNamedRegexArg => {
                    let RegexNode::NamedLookaround {
                        assertion: regex_arg,
                        is_behind,
                        ..
                    } = lower_regex_node(names, assertion)?
                    else {
                        return Err(unsupported(node));
                    };
                    Ok(RegexNode::Lookaround {
                        assertion: regex_arg,
                        negated: bool_field(node, "negated")?,
                        is_behind,
                    })
                }
                RakuAstClass::RegexAssertionInterpolatedVar => {
                    let RegexNode::RegexValueInterpolation { name, sigil, .. } =
                        lower_regex_node(names, assertion)?
                    else {
                        return Err(unsupported(node));
                    };
                    if sigil != '@' {
                        return Err(unsupported(node));
                    }
                    Ok(RegexNode::ArrayLookaround {
                        name,
                        negated: bool_field(node, "negated")?,
                    })
                }
                _ => Err(unsupported(node)),
            }
        }
        RakuAstClass::RegexAssertionInterpolatedVar => {
            let sequential = bool_field(node, "sequential")?;
            let var = named_child(node, "var")?;
            // `<@Pkg::name>`: a package variable keeps its qualified name.
            let name = if var.class == RakuAstClass::VarPackage {
                variable_spelling(var)?
            } else if var.class.is_simple_variable() {
                let name_value = positional_leaf(var)?;
                let ItemView::Str(name) = name_value.view() else {
                    return Err(unsupported(node));
                };
                name.to_string()
            } else {
                return Err(unsupported(node));
            };
            let Some(sigil) = name.chars().next() else {
                return Err(unsupported(node));
            };
            if !matches!(sigil, '$' | '@' | '%') {
                return Err(unsupported(node));
            }
            let name = &name[sigil.len_utf8()..];
            if name.is_empty() || name.starts_with(['?', '^', '.', '!']) || name == "*" {
                return Err(unsupported(node));
            }
            Ok(RegexNode::RegexValueInterpolation {
                name: name.to_string(),
                sequential,
                sigil,
            })
        }
        RakuAstClass::RegexAssertionCallable => {
            let callee = named_child(node, "callee")?;
            let name = if callee.class == RakuAstClass::ContextualizerItem {
                // `<&$var>`: the scalar the contextualizer holds.
                match lower_expr(names, named_child_or_positional(callee)?)? {
                    Expr::Var(name) => format!("${name}"),
                    _ => return Err(unsupported(node)),
                }
            } else {
                let Expr::CodeVar(name) = lower_expr(names, callee)? else {
                    return Err(unsupported(node));
                };
                name
            };
            let args = match node.fields.iter().find(|f| f.name == Some("args")) {
                Some(field) => {
                    let args = child_node(&field.value)?;
                    if args.class != RakuAstClass::ArgList {
                        return Err(unsupported(node));
                    }
                    let mut lowered = Vec::with_capacity(args.fields.len());
                    for field in &args.fields {
                        if field.name.is_some() {
                            return Err(unsupported(node));
                        }
                        lowered.push(lower_expr(names, child_node(&field.value)?)?);
                    }
                    lowered
                }
                None => Vec::new(),
            };
            let arg_source = if args.is_empty() {
                None
            } else {
                Some(
                    args.iter()
                        .map(crate::regex_tree::expression_source)
                        .collect::<Option<Vec<_>>>()
                        .ok_or_else(|| unsupported(node))?
                        .join(", "),
                )
            };
            Ok(RegexNode::Callable {
                name,
                args,
                arg_source,
            })
        }
        RakuAstClass::RegexAssertionPredicateBlock => Ok(RegexNode::CodeAssertion {
            code: super::regex_code::execution_source_of(node),
            negated: bool_field(node, "negated")?,
            body: lower_block(names, named_child(node, "block")?)?,
        }),
        RakuAstClass::RegexBlock => Ok(RegexNode::CodeBlock {
            code: super::regex_code::execution_source_of(node),
            body: lower_block(names, named_child_or_positional(node)?)?,
        }),
        RakuAstClass::RegexAssertionInterpolatedBlock => Ok(RegexNode::InterpolatedBlock {
            code: super::regex_code::execution_source_of(node),
            body: lower_block(names, named_child(node, "block")?)?,
            sequential: bool_field(node, "sequential")?,
        }),
        RakuAstClass::RegexAssertionNamedRegexArg => {
            let name_node = named_child(node, "name")?;
            if name_node.class != RakuAstClass::Name {
                return Err(unsupported(node));
            }
            let name_value = positional_leaf(name_node)?;
            let ItemView::Str(name) = name_value.view() else {
                return Err(unsupported(node));
            };
            let is_behind = match name {
                "before" => false,
                "after" => true,
                _ => return Err(unsupported(node)),
            };
            Ok(RegexNode::NamedLookaround {
                assertion: Box::new(lower_regex_node(names, named_child(node, "regex-arg")?)?),
                is_behind,
                capturing: bool_field(node, "capturing")?,
            })
        }
        RakuAstClass::RegexInterpolation => {
            let sequential = bool_field(node, "sequential")?;
            let var = named_child(node, "var")?;
            // `$Pkg::name` / `$OUR::name`: a package variable keeps its
            // qualified name.
            let name: String = if var.class == RakuAstClass::VarPackage {
                variable_spelling(var)?
            } else if var.class.is_simple_variable() {
                let name_value = positional_leaf(var)?;
                let ItemView::Str(name) = name_value.view() else {
                    return Err(unsupported(node));
                };
                name.to_string()
            } else {
                return Err(unsupported(node));
            };
            let (array, name) = if let Some(name) = name.strip_prefix('$') {
                (false, name)
            } else if let Some(name) = name.strip_prefix('@') {
                (true, name)
            } else {
                return Err(unsupported(node));
            };
            if name.is_empty() || name.starts_with(['?', '^', '.', '!']) || name == "*" {
                return Err(unsupported(node));
            }
            if array {
                Ok(RegexNode::ArrayInterpolation {
                    name: name.to_string(),
                    sequential,
                })
            } else {
                Ok(RegexNode::Interpolation {
                    name: name.to_string(),
                    sequential,
                })
            }
        }
        RakuAstClass::RegexWithWhitespace => Ok(RegexNode::WithWhitespace(Box::new(
            lower_regex_node(names, named_child_or_positional(node)?)?,
        ))),
        RakuAstClass::RegexQuantifiedAtom => {
            let atom = lower_regex_node(names, named_child(node, "atom")?)?;
            let mut quantifier =
                super::regex_quantifier::lower_quantifier(names, named_child(node, "quantifier")?)
                    .ok_or_else(|| unsupported(node))?;
            if node.fields.iter().any(|f| f.name == Some("separator")) {
                let separator = lower_regex_node(names, named_child(node, "separator")?)?;
                quantifier.separator = super::regex_quantifier::separator(
                    separator,
                    super::regex_quantifier::trailing_separator(node),
                );
            }
            Ok(RegexNode::Quantified {
                atom: Box::new(atom),
                quantifier,
            })
        }
        RakuAstClass::RegexAssertionCharClass => super::regex_enumeration::lower(names, node)
            .map(RegexNode::CharClassAssertion)
            .ok_or_else(|| unsupported(node)),
        RakuAstClass::RegexCharClass(kind) => super::regex_char_class::lower(kind, node)
            .map(RegexNode::CharClass)
            .ok_or_else(|| unsupported(node)),
        RakuAstClass::RegexInternalModifierIgnoreCase
        | RakuAstClass::RegexInternalModifierIgnoreMark
        | RakuAstClass::RegexInternalModifierSigspace
        | RakuAstClass::RegexInternalModifierRatchet => {
            use crate::regex_tree::RegexModifierKind;
            let kind = match node.class {
                RakuAstClass::RegexInternalModifierIgnoreCase => RegexModifierKind::IgnoreCase,
                RakuAstClass::RegexInternalModifierIgnoreMark => RegexModifierKind::IgnoreMark,
                RakuAstClass::RegexInternalModifierSigspace => RegexModifierKind::Sigspace,
                _ => RegexModifierKind::Ratchet,
            };
            let (short, long_name) = kind.spellings();
            let long = match node.fields.iter().find(|f| f.name == Some("modifier")) {
                None => false,
                Some(_) => match leaf_str(node, "modifier")?.as_str() {
                    s if s == short => false,
                    s if s == long_name => true,
                    _ => return Err(unsupported(node)),
                },
            };
            let negated = node.fields.iter().any(|f| {
                f.name == Some("negated")
                    && matches!(&f.value, RakuAstFieldValue::Node(v) if v.truthy())
            });
            Ok(RegexNode::InternalModifier {
                kind,
                long,
                negated,
            })
        }
        RakuAstClass::RegexAnchorBeginningOfString => Ok(RegexNode::AnchorBeginningOfString),
        RakuAstClass::RegexAnchorBeginningOfLine => Ok(RegexNode::AnchorBeginningOfLine),
        RakuAstClass::RegexAnchorEndOfString => Ok(RegexNode::AnchorEndOfString),
        RakuAstClass::RegexAnchorEndOfLine => Ok(RegexNode::AnchorEndOfLine),
        RakuAstClass::RegexAnchorLeftWordBoundary => Ok(RegexNode::AnchorLeftWordBoundary),
        RakuAstClass::RegexMatchFrom => Ok(RegexNode::MatchFrom),
        RakuAstClass::RegexAssertionPass => Ok(RegexNode::AssertionPass),
        RakuAstClass::RegexAssertionFail => Ok(RegexNode::AssertionFail),
        RakuAstClass::RegexMatchTo => Ok(RegexNode::MatchTo),
        RakuAstClass::RegexAnchorRightWordBoundary => Ok(RegexNode::AnchorRightWordBoundary),
        _ => Err(unsupported(node)),
    }
}

/// `regex { }` / `token { }` / `rule { }` without a name: the term the parser
/// builds, a `Regex` value carrying its tree and signature.
fn lower_anon_regex_declaration(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Expr, ParseFailure> {
    let kind = match node.class {
        RakuAstClass::RegexDeclaration => crate::regex_tree::RegexDeclKind::Regex,
        RakuAstClass::TokenDeclaration => crate::regex_tree::RegexDeclKind::Token,
        RakuAstClass::RuleDeclaration => crate::regex_tree::RegexDeclKind::Rule,
        _ => return Err(unsupported(node)),
    };
    if node
        .fields
        .iter()
        .any(|f| matches!(f.name, Some("scope") | Some("multiness")))
    {
        return Err(unsupported(node));
    }
    let tree = RegexTree {
        body: lower_regex_node(names, named_child(node, "body")?)?,
        match_immediately: false,
        adverbs: Vec::new(),
        declaration_kind: Some(kind),
        name_written: crate::regex_tree::no_written_name(),
    };
    let pattern = crate::parser::finalize_anon_declarator_pattern(&tree.to_source(), kind);
    let params = node
        .fields
        .iter()
        .any(|f| f.name == Some("signature"))
        .then(|| signature_positional_params(names, node))
        .transpose()?
        .map(|(_, defs)| defs);
    Ok(Expr::Literal(crate::ast::Literal::regex_lit(
        super::regex_declaration::restore_source(
            node,
            crate::ast::regex_lit::RegexLit::anon_code(pattern, params).with_source_tree(tree),
        )?,
    )))
}

/// The execution value of a regex literal: what the parser builds from the
/// same written adverbs (`rx:i/a/`, `m:g:x(2)/a/`), with the tree beside it.
// Cost: O(n), n = size of the pattern and adverbs.
fn regex_execution_value(
    tree: &RegexTree,
) -> Result<crate::ast::regex_lit::RegexLit, ParseFailure> {
    crate::parser::regex_execution_value(tree.to_source(), &tree.adverbs)
        .map(|value| value.with_source_tree(tree.clone()))
        .ok_or_else(|| {
            ParseFailure::new("RakuAST: EVAL does not yet support this regex adverb".to_string())
        })
}

pub(super) fn lower_expr(names: &NameScope, node: &RakuAstNode) -> Result<Expr, ParseFailure> {
    // The priming scope the parser planted here (see `thunk`).
    if super::thunk::is_thunk(node) {
        let body = lower_expr(names, &super::thunk::unmark(node))?;
        return Ok(Expr::WhateverCurry(
            Box::new(body),
            super::thunk::source(node),
        ));
    }
    if let Some(expr) = super::deferred_name::lower(names, node) {
        return expr;
    }
    if let Some(routine) = super::also_statements::applied_to_routine(node) {
        return lower_expr(names, &routine);
    }
    // `1 [+] 2` runs as `1 + 2` (#18504).
    if let Some(peeled) = super::bracketed_infix::peeled(node) {
        return lower_expr(names, &peeled);
    }
    // `1 [&plus] 2`: the call of the routine (#18469).
    if let Some(call) = super::function_infix::lower(names, node) {
        return call;
    }
    // A leaf carries the parser's own tree (`passthrough`); a deferred term
    // wraps one, so it is read first.
    // `⚛$x`, `$x ⚛= 5`, `$x⚛++`, ...: plain operator nodes, the parser's calls.
    if let Some(call) = super::atomic_op::lower(names, node) {
        return call;
    }
    // `$x R-= $y`: the reverse metaop assignment is a compound assignment, not
    // the reverse of an operator.
    if node.class == RakuAstClass::ApplyInfix && infix_is_compound_assignment(node) {
        return lower_compound_assign_expr(names, node);
    }
    // `@a Z @b`, `@a X+ @b`, `@a R- @b`: the parser's `MetaOp` chain.
    if let Some(meta) = super::meta_infix::lower(names, node) {
        return meta;
    }
    // `$a minmax $b`, `$a foo $b`: the parser's `InfixFunc` call of the operator.
    if let Some(call) = super::infix_func::lower(names, node) {
        return call;
    }
    // `1 ==> foo()`: the parser's deferred feed node.
    if let Some(feed) = super::feed_op::lower(names, node) {
        return feed;
    }
    // `\(1, :a)` / `\$x`: the parser's capture literal.
    if node.class == RakuAstClass::TermCapture {
        return super::capture_term::lower(names, node);
    }
    match node.class {
        RakuAstClass::OnlyStar => Ok(Expr::onlystar_dispatch()),
        RakuAstClass::RegexDeclaration
        | RakuAstClass::TokenDeclaration
        | RakuAstClass::RuleDeclaration => lower_anon_regex_declaration(names, node),
        // `$<name>` / `@<name>`.
        RakuAstClass::VarNamedCapture => super::match_vars::lower(names, node),
        RakuAstClass::VarPositionalCapture => super::match_vars::lower_positional(names, node),
        RakuAstClass::VarDeclarationAnonymous => super::anon_state::lower_term(names, node),
        // `(temp $x)` / `(let $x = 1)`: the parser's save, wrapped in a `DoStmt`.
        RakuAstClass::ApplyPrefix | RakuAstClass::ApplyInfix | RakuAstClass::ApplyDottyInfix
            if super::temporize::is_temporized(node) =>
        {
            Ok(Expr::DoStmt(Box::new(super::temporize::lower(
                names, node,
            )?)))
        }
        RakuAstClass::StatementPrefixSupply => super::react::lower_supply(names, node),
        // A signature declaration in expression position (`if my ($a, $b) = …`)
        // is the parser's expansion wrapped in a `DoStmt`.
        RakuAstClass::VarDeclarationSignature => Ok(Expr::DoStmt(Box::new(finish_kept(
            names,
            super::signature_decl::lower(names, node)?,
        )?))),
        // `:(Int $x)`: the `Signature` value the parser builds for the literal.
        RakuAstClass::FakeSignature => lower_fake_signature(names, node),
        RakuAstClass::Signature => lower_signature_value(names, node, node),
        RakuAstClass::IntLiteral
        | RakuAstClass::NumLiteral
        | RakuAstClass::RatLiteral
        | RakuAstClass::VersionLiteral
        | RakuAstClass::Constant
        | RakuAstClass::Literal
        | RakuAstClass::ComplexLiteral
        | RakuAstClass::StrLiteral => Ok(Expr::Literal(crate::ast::Literal::from(
            positional_leaf(node)?,
        ))),
        // `"..."` parses to a QuotedString wrapping StrLiteral segments; a single
        // plain segment lowers to its string literal.
        // A `Heredoc` is the same quoted text; `stop` only records the
        // terminator line, which the lowered string no longer has.
        RakuAstClass::QuotedString | RakuAstClass::Heredoc => {
            super::quoted_string::lower(names, node)
        }
        RakuAstClass::Substitution => super::substitution::lower_substitution(names, node),
        RakuAstClass::Transliteration => super::substitution::lower_transliteration(names, node),
        RakuAstClass::QuotedRegex | RakuAstClass::QuotedRegexRx => {
            let is_rx_literal = node.class == RakuAstClass::QuotedRegexRx;
            let body = named_child(node, "body")?;
            let match_immediately = bool_field(node, "match-immediately")?;
            let lowered_adverbs = super::substitution::lower_match_adverbs(names, node)?;
            let tree = RegexTree {
                body: lower_regex_node(names, body)?,
                match_immediately,
                adverbs: lowered_adverbs.adverbs,
                declaration_kind: None,
                name_written: crate::regex_tree::no_written_name(),
            };
            let value = if is_rx_literal {
                crate::parser::rx_execution_value(tree.to_source(), &tree.adverbs)
                    .map(|value| value.with_source_tree(tree.clone()))
                    .ok_or_else(|| {
                        ParseFailure::new("RakuAST: unsupported rx adverb".to_string())
                    })?
            } else {
                regex_execution_value(&tree)?
            };
            // `m:nth(...)` / `m:x(...)` evaluate their argument where the
            // match runs, as the parser's `m//` does.
            let (nth_expr, x_expr) = if tree.match_immediately && !is_rx_literal {
                crate::parser::match_adverb_exprs(&tree.adverbs).ok_or_else(|| unsupported(node))?
            } else {
                (None, None)
            };
            if lowered_adverbs.pos_expr.is_some()
                || lowered_adverbs.continue_expr.is_some()
                || nth_expr.is_some()
                || x_expr.is_some()
            {
                if !tree.match_immediately {
                    return Err(unsupported(node));
                }
                Ok(Expr::MatchRegexDynamicAdverbs {
                    value,
                    pos_expr: lowered_adverbs.pos_expr,
                    continue_expr: lowered_adverbs.continue_expr,
                    nth_expr,
                    x_expr,
                })
            } else if tree.match_immediately {
                Ok(Expr::MatchRegexTree { value, tree })
            } else {
                Ok(Expr::RegexLiteral { value, tree })
            }
        }
        // A statement with a modifier in expression position (`[EXPR for LIST]`)
        // is the statement itself, as the parser carries it (`DoStmt`).
        RakuAstClass::StatementExpression
            if node.fields.iter().any(|f| {
                matches!(
                    f.name,
                    Some("loop-modifier" | "condition-modifier" | "labels")
                )
            }) =>
        {
            let expression = named_child(node, "expression")?;
            if node.fields.iter().all(|f| f.name != Some("labels")) {
                return Ok(Expr::DoStmt(Box::new(lower_modified(
                    names, node, expression,
                )?)));
            }
            Ok(Expr::DoStmt(Box::new(lower_stmt(names, node)?)))
        }
        RakuAstClass::StatementExpression => lower_expr(names, named_child(node, "expression")?),
        // An inline subset term declares its generated name and yields it.
        RakuAstClass::TypeSubset => Ok(crate::ast::inline_subset_term::lower(lower_subset(
            names, node,
        )?)),
        RakuAstClass::VarCompilerBlock => {
            crate::rakuast::inline_block_var::note_code_var("?BLOCK");
            Ok(Expr::CodeVar("?BLOCK".to_string()))
        }
        RakuAstClass::VarCompilerRoutine => Ok(Expr::CodeVar("?ROUTINE".to_string())),
        RakuAstClass::VarLexicalConstant => super::compiler_var::lower_pseudo_package(node),
        RakuAstClass::VarCompilerLookup
        | RakuAstClass::VarCompilerFile
        | RakuAstClass::VarCompilerLine
        | RakuAstClass::VarCompilerDistribution
        | RakuAstClass::VarCompilerResources => super::compiler_var::lower(node),
        // `class { }` / `role { }` / `grammar { }` as a term: the parser carries
        // a declaration in expression position as a `DoStmt`.
        RakuAstClass::Class | RakuAstClass::Grammar | RakuAstClass::Role => {
            let mut declaration = lower_stmt_inner(names, node)?;
            // A class expression composes its `does` roles through statements
            // at the front of its body; the statement form does not.
            if let Stmt::ClassDecl {
                body, does_parents, ..
            } = &mut declaration
            {
                crate::parser::prepend_does_header(body, does_parents);
            }
            Ok(Expr::DoStmt(Box::new(declaration)))
        }
        // A `Block` in expression position (e.g. the `{ … }` argument to `.map`) is
        // a bare-block closure value. Root and statement blocks instead go
        // through the zero-argument statement lowering above.
        // Placeholder declarations are represented in the execution AST as
        // caret-prefixed variables, so let the existing closure builder
        // recover the implicit signature when this is a constructed tree.
        RakuAstClass::Block => {
            let body = lower_block(names, node)?;
            super::underscore_bindings::lower_block_value(node, body)
        }
        // A nameless `RakuAST::Sub` in expression position is an anonymous
        // routine (`sub { … }`, `sub ($a, $b) { … }`). Unlike a pointy block it
        // keeps its `sub` spelling on the way back, so a re-read of the lowered
        // tree renders the same node.
        // A nameless `Method` / `Submethod` is a method literal; the parser's
        // own builder puts the synthetic receiver back in front.
        RakuAstClass::Method | RakuAstClass::Submethod
            if super::routine_source::is_method_literal(node) =>
        {
            lower_method_literal(names, node)
        }
        // A declaration used as a term (`push my @u, 1`, `@a[1] := my $x`,
        // `foo(my $e = %())`): the parser carries a statement in expression
        // position as a `DoStmt`.
        RakuAstClass::VarDeclarationSimple => Ok(Expr::DoStmt(Box::new(
            lower_expression_declaration(names, node)?,
        ))),
        RakuAstClass::VarDeclarationTerm
        | RakuAstClass::VarDeclarationConstant
        | RakuAstClass::TypeEnum
        | RakuAstClass::Module
        | RakuAstClass::Package
        | RakuAstClass::Method
        | RakuAstClass::Submethod => Ok(Expr::DoStmt(Box::new(lower_stmt_inner(names, node)?))),
        RakuAstClass::Sub if node.fields.iter().any(|f| f.name == Some("name")) => {
            Ok(Expr::DoStmt(Box::new(lower_stmt_inner(names, node)?)))
        }
        RakuAstClass::Sub if !node.fields.iter().any(|f| f.name == Some("name")) => {
            let (params, mut param_defs) = signature_positional_params(names, node)?;
            let mut flags = super::routine_traits::IsTraits::default();
            let (return_type, custom_traits) = routine_return_type(names, node, Some(&mut flags))?;
            if !flags.export_tags.is_empty() {
                // Only the `-->` spelling survives an anonymous sub's internal
                // node (it keeps no `custom_traits`), so a `returns`/`of` trait
                // would be silently dropped. Refuse instead.
                return Err(unsupported(node));
            }
            // A Sub's `body` is the Blockoid directly (not a Block wrapping one).
            let mut body = lower_routine_stmts(
                names,
                named_child_or_positional(named_child(node, "body")?)?,
            )?;
            super::routine_source::retain(names, node, &mut body)?;
            crate::ast::does_target::mark_does_targets("", &mut param_defs, &body);
            crate::ast::slurpy_elems::mark_exposed_slurpies(&mut param_defs, &body);
            let doc = super::declarator_docs::slot(node);
            if params.is_empty() && return_type.is_none() && custom_traits.is_empty() {
                return Ok(Expr::AnonSub {
                    body,
                    is_rw: flags.is_rw,
                    is_raw: flags.is_raw,
                    is_block: false,
                    doc: doc.unwrap_or_default(),
                });
            }
            let mut custom_traits = crate::ast::AnonSubTraits::from(custom_traits);
            if let Some(doc) = doc {
                custom_traits.set_doc_slot(doc);
            }
            Ok(Expr::AnonSubParams {
                params,
                param_defs,
                return_type,
                body,
                is_rw: flags.is_rw,
                is_raw: flags.is_raw,
                custom_traits,
                is_whatever_code: false,
                declarator: crate::ast::RoutineDeclarator::Sub,
            })
        }
        // A pointy block in expression position (`-> $x { … }`) is a closure. A
        // single plain parameter without a default lowers to `Expr::Lambda`;
        // zero or several to
        // `AnonSubParams` — which is exactly what the parser builds for
        // `-> { … }`, an arity-0 closure that (unlike a bare block) rejects
        // arguments. Keep a typed single parameter on `AnonSubParams`: Lambda
        // has no field for its type constraint or type capture, so collapsing
        // it would make a constructed `-> Int $x { … }` accept values that
        // Rakudo rejects, and leave the `T` of `-> ::T { … }` unbound.
        RakuAstClass::PointyBlock => super::parameter_signature::lower_pointy(names, node),
        // `(EXPR)` -> its inner expression (parens are transparent for EVAL). The
        // node wraps a `SemiList` of `Statement::Expression`s; only the
        // single-statement form is handled.
        RakuAstClass::CircumfixParentheses => {
            let semilist = named_child_or_positional(node)?;
            // `()`: a semilist with no statement at all.
            if semilist.fields.is_empty() {
                return Ok(Expr::ArrayLiteral(Vec::new()));
            }
            // `(1; 2)`: one statement per semicolon section, the way the parser
            // builds it.
            if semilist.fields.len() > 1 {
                let mut sections = Vec::new();
                for field in &semilist.fields {
                    let statement = child_node(&field.value)?;
                    sections.push(match lower_expr(names, statement)? {
                        Expr::ArrayLiteral(items) => items,
                        other => vec![other],
                    });
                }
                return Ok(Expr::Grouped(Box::new(
                    super::sections::lower_paren_sections(sections, Vec::new(), true),
                )));
            }
            let inner = named_child_or_positional(semilist)?;
            // The contents of `(...)` are a semilist of *statements*: a
            // declaration written there (`(my $x = 9) given 2`) is a statement,
            // and mutsu carries a statement in expression position as `DoStmt`.
            let declaration = if inner.class == RakuAstClass::StatementExpression {
                named_child(inner, "expression").ok()
            } else {
                Some(inner)
            };
            let is_declaration = |declaration: &RakuAstNode| {
                matches!(
                    declaration.class,
                    RakuAstClass::VarDeclarationSimple
                        | RakuAstClass::VarDeclarationTerm
                        | RakuAstClass::VarDeclarationConstant
                        | RakuAstClass::VarDeclarationSignature
                ) || (declaration.class == RakuAstClass::VarDeclarationAnonymous
                    && named_child(declaration, "initializer")
                        .is_ok_and(|init| init.class == RakuAstClass::InitializerCallAssign))
            };
            // `(my $x = $_ for 1..3)`: the statement with its modifier.
            let looped = named_child(inner, "loop-modifier").is_ok();
            let conditional = named_child(inner, "condition-modifier");
            if let Ok(modifier) = conditional
                && !looped
                && let Some(declaration) = declaration
                && is_declaration(declaration)
            {
                // `(my $x = 5 if $c)`: the parser keeps the declaration an
                // expression of the branch, so `$x` is visible after it.
                let declared = lower_expression_declaration(names, declaration)?;
                let condition = Some(StatementModifier {
                    kind: modifier_kind(modifier).ok_or_else(|| unsupported(modifier))?,
                    expr: lower_expr(names, named_child_or_positional(modifier)?)?,
                    span: crate::ast::SrcSpan::NONE,
                });
                let statement = super::modifier_lower::lower(Modified {
                    stmt: Box::new(Stmt::Expr(Expr::DoStmt(Box::new(declared)))),
                    condition,
                    loop_: None,
                    body: crate::ast::SrcSpan::NONE,
                })?;
                return Ok(Expr::Grouped(Box::new(Expr::DoStmt(Box::new(statement)))));
            }
            if let Some(declaration) = declaration
                && !looped
                && is_declaration(declaration)
            {
                // A `.=` declaration is one expression-position declaration,
                // not the statement-level expansion.
                let statement = lower_expression_declaration(names, declaration)?;
                return Ok(Expr::Grouped(Box::new(Expr::DoStmt(Box::new(statement)))));
            }
            let lowered = lower_expr(names, inner)?;
            // A parenthesized bareword fat-arrow is a positional Pair at the
            // call site (`f((a => 1))`), even though RakuAST represents the
            // pair itself with the same `FatArrow` node as an unparenthesized
            // named argument. Preserve the parser's `PositionalPair` marker
            // across the RakuAST round trip so call-site namedness remains
            // observable to the compiler.
            if matches!(
                &lowered,
                Expr::Binary {
                    op: crate::token_kind::TokenKind::FatArrow,
                    ..
                }
            ) {
                return Ok(Expr::PositionalPair(Box::new(Expr::Grouped(Box::new(
                    lowered,
                )))));
            }
            // `~~ ($_)` differs from `~~ $_`: only the bare spelling reads the
            // enclosing topic, so the compiler needs the parser's `Grouped`.
            if matches!(&lowered, Expr::Var(n) if n == "_") {
                return Ok(Expr::Grouped(Box::new(lowered)));
            }
            Ok(Expr::Grouped(Box::new(lowered)))
        }
        RakuAstClass::CircumfixHashComposer => super::hash_literal::lower_composer(names, node),
        RakuAstClass::ContextualizerHash => {
            super::contextualizer::lower(names, node, ContextKind::Hash)
        }
        RakuAstClass::ContextualizerItem => {
            super::contextualizer::lower(names, node, ContextKind::Item)
        }
        RakuAstClass::ContextualizerList => {
            super::contextualizer::lower(names, node, ContextKind::List)
        }
        // `[1, 2, 3]` -> an array literal. The composer wraps a `SemiList` of a
        // single `Statement::Expression` (a comma list, or a lone element).
        RakuAstClass::CircumfixArrayComposer => {
            let semilist = named_child_or_positional(node)?;
            if semilist.fields.len() > 1
                || semilist.fields.first().is_some_and(|field| {
                    child_node(&field.value)
                        .is_ok_and(|child| child.class == RakuAstClass::StatementEmpty)
                })
            {
                let mut sections = Vec::new();
                for field in &semilist.fields {
                    let statement = child_node(&field.value)?;
                    if statement.class == RakuAstClass::StatementEmpty {
                        sections.push(Vec::new());
                        continue;
                    }
                    sections.push(match lower_expr(names, statement)? {
                        Expr::ArrayLiteral(items) => items,
                        other => vec![other],
                    });
                }
                return Ok(super::sections::lower_array_sections(
                    sections,
                    Vec::new(),
                    true,
                    false,
                ));
            }
            // `[]`: a semilist with no statement at all.
            if semilist.fields.is_empty() {
                return Ok(Expr::BracketArray(Vec::new(), false));
            }
            let inner = named_child_or_positional(semilist)?;
            // A one-operand comma list is `[$x,]`: the trailing comma that keeps
            // a lone array element from flattening.
            let (items, trailing_comma) = match lower_expr(names, inner)? {
                Expr::ArrayLiteral(items) => {
                    let single = items.len() == 1;
                    (items, single)
                }
                other => (vec![other], false),
            };
            Ok(Expr::BracketArray(items, trailing_comma))
        }
        // A bareword naming something the unit declared, or a dynamic
        // `::(...)` name. Both are represented by RakuAST::Term::Name; the
        // nested Name part tells the lowerer which internal expression to keep.
        RakuAstClass::TermName
            if node
                .fields
                .iter()
                .any(|field| field.name == Some("label-value")) =>
        {
            let value = node
                .fields
                .iter()
                .find_map(|field| {
                    if field.name == Some("label-value")
                        && let RakuAstFieldValue::Node(value) = &field.value
                    {
                        Some(value.clone())
                    } else {
                        None
                    }
                })
                .ok_or_else(|| unsupported(node))?;
            if super::label_context::label_name(&value).is_none() {
                return Err(unsupported(node));
            }
            Ok(Expr::Literal(crate::ast::Literal::from(value)))
        }
        // `::($a)::($b)`: a symbolic name of dynamic parts.
        RakuAstClass::TermName
            if let Some(lookup) = super::symbolic_deref::lower_indirect_parts(names, node) =>
        {
            lookup
        }
        // `MY::(EXPR)` / `GLOBAL::(EXPR)`: a package-qualified symbolic lookup.
        RakuAstClass::TermName | RakuAstClass::CallName
            if let Some(lookup) = super::symbolic_deref::lower_package_indirect(names, node) =>
        {
            lookup
        }
        RakuAstClass::TermName => super::term_name::lower(names, node),
        // `.method(...)` on the topic: the same method call `$_.method(...)`
        // compiles to.
        RakuAstClass::TermTopicCall if let Some(compound) = topic_dotty_node(names, node)? => {
            super::compound::lower::lower_compound_expression(compound)
                .map_err(super::compound::runtime_error)
        }
        RakuAstClass::TermTopicCall => {
            let call = named_child_or_positional(node)?;
            if call.class == RakuAstClass::Postfix {
                return super::topic_postfix::lower(call);
            }
            // `.(args)`: a call of the topic.
            if call.class == RakuAstClass::CallTerm {
                return Ok(Expr::CallOn {
                    target: Box::new(Expr::Var("_".to_string())),
                    args: arg_exprs(names, call)?,
                });
            }
            if super::topic_subscript::is_subscript(call) {
                return super::topic_subscript::lower(names, call);
            }
            match lower_method_postfix(names, Expr::Var("_".to_string()), call)? {
                Expr::MethodCall {
                    target,
                    name,
                    args,
                    modifier,
                    quoted,
                    sugar: _,
                } => Ok(Expr::MethodCall {
                    target,
                    name,
                    args,
                    modifier,
                    quoted,
                    sugar: true,
                }),
                other => Ok(other),
            }
        }
        // `[+] @a` / `[\\+] @a` -> a reduction over a single argument. mutsu's
        // `Expr::Reduction` keeps the triangle form in the operator string
        // itself (a leading backslash), which is how the view reads it
        // back out into the `triangle` field.
        RakuAstClass::TermRadixNumber => super::radix_number::lower(names, node),
        RakuAstClass::TermReduce => super::reduce_term::lower(names, node),
        // The `*` whatever term — the *value* leaf (`1..*`, `@a[*]`).
        RakuAstClass::TermWhatever => Ok(Expr::Whatever),
        // `∅`: the parser's literal empty Set.
        RakuAstClass::TermEmptySet => Ok(Expr::Literal(crate::ast::Literal::empty_set())),
        RakuAstClass::TermRand => Ok(Expr::Call {
            name: Symbol::intern("rand"),
            args: vec![],
            listop: false,
        }),
        RakuAstClass::TermHyperWhatever => Ok(Expr::HyperWhatever),
        // The `*` priming-argument leaf (`* + 1`, `* > 3`). ADR-0033 splits the
        // two leaf roles; the enclosing priming *scope* is planted afterwards by
        // `whatever_curry`, not here — see `lower`'s entry point.
        RakuAstClass::WhateverCodeArgument => Ok(Expr::WhateverArg),
        // A loop or conditional statement in expression position (`(for 1, 2 { $_ })`,
        // inside parentheses): the statement itself, which the parser carries as
        // a `DoStmt`.
        RakuAstClass::StatementFor
        | RakuAstClass::StatementGiven
        | RakuAstClass::StatementIf
        | RakuAstClass::StatementWith
        | RakuAstClass::StatementWithout
        | RakuAstClass::StatementUnless
        | RakuAstClass::StatementLoopWhile
        | RakuAstClass::StatementLoopUntil
        | RakuAstClass::StatementLoop
        | RakuAstClass::StatementLoopRepeatWhile
        | RakuAstClass::StatementLoopRepeatUntil
        | RakuAstClass::StatementWhenever
        | RakuAstClass::StatementWhen
        | RakuAstClass::StatementUse
        | RakuAstClass::StatementNeed
        | RakuAstClass::Pragma
        | RakuAstClass::StatementDefault => Ok(Expr::DoStmt(Box::new(lower_stmt(names, node)?))),
        // `nqp::const::NAME`: the constant as the bareword the parser keeps.
        RakuAstClass::NqpConst => match node.fields.first().map(|f| &f.value) {
            Some(RakuAstFieldValue::Node(name)) => match name.view() {
                ItemView::Str(name) => Ok(Expr::BareWord(format!("nqp::const::{}", name))),
                _ => Err(unsupported(node)),
            },
            _ => Err(unsupported(node)),
        },
        // `nqp::op(ARGS)`: the first positional is the op, the rest its arguments.
        RakuAstClass::Nqp => {
            let mut fields = node.fields.iter();
            let op = match fields.next() {
                Some(super::RakuAstField {
                    name: None,
                    value: RakuAstFieldValue::Node(op),
                }) => match op.view() {
                    ItemView::Str(op) => op.to_string(),
                    _ => return Err(unsupported(node)),
                },
                _ => return Err(unsupported(node)),
            };
            let mut args = Vec::new();
            for field in fields {
                args.push(lower_expr(names, child_node(&field.value)?)?);
            }
            Ok(Expr::Call {
                name: crate::symbol::Symbol::intern(&format!("nqp::{op}")),
                args,
                listop: false,
            })
        }
        // `Array[Int]` / `Hash[Str, Int]` -> a positional subscript on the type
        // name, as the parser spells a type application in an expression.
        RakuAstClass::TypeParameterized => {
            let base = lower_expr(names, named_child(node, "base-type")?)?;
            let mut args = arg_exprs(names, node)?;
            let index = if args.len() == 1 {
                args.remove(0)
            } else {
                Expr::ArrayLiteral(args)
            };
            Ok(Expr::Index {
                target: Box::new(base),
                index: Box::new(index),
                is_positional: true,
                spelling: Default::default(),
            })
        }
        // `start` / `quietly` / `sink` -> the call the parser spells them as.
        RakuAstClass::StatementPrefixStart
        | RakuAstClass::StatementPrefixQuietly
        | RakuAstClass::StatementPrefixSink => super::prefix_call::lower(names, node),
        // `lazy EXPR` / `hyper EXPR` / `race EXPR` -> the method call the
        // parser spells them as.
        RakuAstClass::StatementPrefixLazy
        | RakuAstClass::StatementPrefixHyper
        | RakuAstClass::StatementPrefixRace => super::prefix_call::lower_method(names, node),
        // `once { … }` -> a once expression over the lowered block body.
        RakuAstClass::StatementPrefixOnce => Ok(Expr::Once {
            body: super::bare_prefix::lower_body(names, named_child_or_positional(node)?)?,
        }),
        // A phaser block in expression position (`my $x = BEGIN { 1 }`).
        RakuAstClass::StatementPrefixPhaserBegin
        | RakuAstClass::StatementPrefixPhaserCheck
        | RakuAstClass::StatementPrefixPhaserInit
        | RakuAstClass::StatementPrefixPhaserEnd
        | RakuAstClass::StatementPrefixPhaserEnter
        | RakuAstClass::StatementPrefixPhaserLeave
        | RakuAstClass::StatementPrefixPhaserKeep
        | RakuAstClass::StatementPrefixPhaserUndo
        | RakuAstClass::StatementPrefixPhaserFirst
        | RakuAstClass::StatementPrefixPhaserNext
        | RakuAstClass::StatementPrefixPhaserLast
        | RakuAstClass::StatementPrefixPhaserQuit
        | RakuAstClass::StatementPrefixPhaserClose => Ok(Expr::PhaserExpr {
            kind: phaser_kind(node)?,
            body: super::bare_prefix::lower_body(names, named_child_or_positional(node)?)?,
        }),
        // `do { … }` -> a do-block expression over the lowered block body.
        RakuAstClass::StatementPrefixDo => {
            let block = named_child_or_positional(node)?;
            // `do STATEMENT` (`do for ... { }`, `do say 1`): the
            // statement itself, which the parser carries as a `DoStmt`.
            if block.class != RakuAstClass::Block {
                return Ok(Expr::DoStmt(Box::new(lower_stmt(names, block)?)));
            }
            Ok(Expr::DoBlock {
                body: lower_block(names, block)?,
                label: None,
                // The round-trip of a source `do { … }`, so it carries the same
                // block identity the parser gives that form (GH-7635).
                origin: crate::ast::DoBlockOrigin::SourceBlock,
            })
        }
        // `try { … }` -> a try expression over the lowered block body.
        RakuAstClass::StatementPrefixTry => {
            let block = named_child_or_positional(node)?;
            Ok(Expr::Try {
                body: super::bare_prefix::lower_body(names, block)?,
                catch: None,
            })
        }
        // `eager EXPR` -> the eager expression over the statement's expression.
        RakuAstClass::StatementPrefixEager => {
            let statement = named_child_or_positional(node)?;
            if statement.class == RakuAstClass::Block {
                return Ok(Expr::Eager(Box::new(Expr::DoBlock {
                    body: lower_block(names, statement)?,
                    label: None,
                    origin: crate::ast::DoBlockOrigin::SourceBlock,
                })));
            }
            if statement.class != RakuAstClass::StatementExpression {
                return Err(unsupported(node));
            }
            Ok(Expr::Eager(Box::new(
                super::prefix_call::lower_prefix_statement(names, statement)?,
            )))
        }
        // `gather { … }` -> a gather expression over the lowered block body.
        RakuAstClass::StatementPrefixGather => {
            let block = named_child_or_positional(node)?;
            Ok(Expr::Gather(super::bare_prefix::lower_body(names, block)?))
        }
        // A `FatArrow` is raku's node for a BAREWORD key (`a => 1`), which is a
        // *named* argument -- mutsu spells that as a bare `Binary{FatArrow}`.
        // The quoted/computed spelling arrives as an `ApplyInfix` over `=>`
        // instead and lowers, below, to the `PositionalPair` that marks it
        // positional.
        RakuAstClass::ColonPairTrue | RakuAstClass::ColonPairFalse => {
            let value = positional_leaf(node)?;
            let ItemView::Str(key) = value.view() else {
                return Err(unsupported(node));
            };
            let value = if node.class == RakuAstClass::ColonPairTrue {
                Item::TRUE
            } else {
                Item::FALSE
            };
            Ok(Expr::Binary {
                left: Box::new(Expr::Literal(crate::ast::Literal::str(key.to_string()))),
                op: crate::token_kind::TokenKind::FatArrow,
                right: Box::new(Expr::Literal(crate::ast::Literal::from(value))),
                form: if node.class == RakuAstClass::ColonPairTrue {
                    crate::ast::BinaryForm::ColonPairTrue
                } else {
                    crate::ast::BinaryForm::ColonPairFalse
                },
            })
        }
        // `:a:!b:42c`: the list of the pairs.
        RakuAstClass::ColonPairs => Ok(Expr::ArrayLiteral(
            node.fields
                .iter()
                .filter(|f| f.name.is_none())
                .map(|f| lower_expr(names, child_node(&f.value)?))
                .collect::<Result<Vec<_>, _>>()?,
        )),
        RakuAstClass::ColonPairVariable
        | RakuAstClass::ColonPairValue
        | RakuAstClass::ColonPairNumber => {
            let key = leaf_str(node, "key")?;
            let value_node = named_child(node, "value")?;
            // `:a<2/3>` is quote-words, so its one word is the allomorph
            // (`RatStr`), unlike the lone `<2/3>` term, which is a `Rat`.
            let single_word = if node.class == RakuAstClass::ColonPairValue
                && value_node.class == RakuAstClass::QuotedString
            {
                // An interpolating word quote (`:a«$x»`) is no single literal
                // word; the ordinary lowering below handles it.
                match super::quoted_string::word_quote_content(value_node)
                    .ok()
                    .flatten()
                {
                    Some((false, true, word))
                        if !word.is_empty() && !word.contains(char::is_whitespace) =>
                    {
                        Some(word)
                    }
                    _ => None,
                }
            } else {
                None
            };
            let value = match single_word {
                Some(word) => Expr::Literal(crate::parser::angle_word_literal(&word)),
                // The outer parentheses of `:key(EXPR)` delimit the
                // colonpair's value; they are not an extra written grouping
                // around EXPR. Keep any additional inner parentheses, while
                // producing the same container operand as the source parser.
                None => match lower_expr(names, value_node)? {
                    Expr::Grouped(inner)
                        if value_node.class == RakuAstClass::CircumfixParentheses =>
                    {
                        *inner
                    }
                    value => value,
                },
            };
            Ok(Expr::Binary {
                left: Box::new(Expr::Literal(crate::ast::Literal::str(key))),
                op: crate::token_kind::TokenKind::FatArrow,
                right: Box::new(value),
                form: if node.class == RakuAstClass::ColonPairVariable {
                    crate::ast::BinaryForm::ColonPairVariable
                } else if node.class == RakuAstClass::ColonPairNumber {
                    crate::ast::BinaryForm::ColonPairNumber
                } else if matches!(
                    value_node.class,
                    RakuAstClass::CircumfixArrayComposer
                        | RakuAstClass::QuotedString
                        | RakuAstClass::Block
                        | RakuAstClass::CircumfixHashComposer
                ) {
                    // `:a[1, 2]` / `:a<x y>` / `:a{...}`: no parentheses around
                    // the value.
                    crate::ast::BinaryForm::ColonPairBracketed
                } else {
                    crate::ast::BinaryForm::ColonPairValue
                },
            })
        }
        RakuAstClass::FatArrow => {
            let key = leaf_str(node, "key")?;
            let value = lower_expr(names, named_child(node, "value")?)?;
            Ok(Expr::Binary {
                left: Box::new(Expr::Literal(crate::ast::Literal::str(key))),
                op: crate::token_kind::TokenKind::FatArrow,
                right: Box::new(value),
                form: Default::default(),
            })
        }
        // A bare type name `Int` (a `Type::Simple`) in expression position -> a
        // bareword term, which mutsu evaluates to the type object. `Nil` is
        // the parser's `Nil` literal instead (`term_literals`), which is what
        // `is default` restores on assignment.
        RakuAstClass::TypeSimple => match simple_type_name(names, node, node)?.as_str() {
            "Nil" if !super::shadowed_terms::declares_package(names, "Nil") => {
                Ok(Expr::Literal(crate::ast::Literal::NIL))
            }
            name => Ok(Expr::BareWord(name.to_string())),
        },
        // `Map:D` (a `Type::Definedness`) in expression position, such as a
        // role argument `does R[Map:D]`: the bareword the parser keeps for the
        // smiley spelling.
        RakuAstClass::TypeCoercion => super::type_call::lower_coercion(names, node),
        RakuAstClass::TypeDefinedness | RakuAstClass::TypeAnyDefinedness => {
            Ok(Expr::BareWord(simple_type_name(names, node, node)?))
        }
        // `Term::Named.new("now")` -> the argument-less call the parser
        // produces for the term (`now`, or a unit's `term:<NAME>`).
        RakuAstClass::TermNamed => match positional_leaf(node)?.view() {
            ItemView::Str(s) => Ok(Expr::Call {
                name: Symbol::intern(&super::term_named::routine_name(s)),
                args: vec![],
                listop: false,
            }),
            _ => Err(unsupported(node)),
        },
        // `Term::Declaration` over a `Declaration::ResolvedConstant`: the
        // compile-time value itself, as a literal.
        RakuAstClass::TermDeclaration => {
            let declaration = positional_leaf(node)?;
            match declaration.view() {
                ItemView::RakuAst(inner)
                    if inner.class == RakuAstClass::DeclarationResolvedConstant =>
                {
                    match inner
                        .fields
                        .iter()
                        .find(|f| f.name == Some("compile-time-value"))
                    {
                        Some(super::RakuAstField {
                            value: RakuAstFieldValue::Node(v),
                            ..
                        }) => Ok(Expr::Literal(crate::ast::Literal::from(v.clone()))),
                        _ => Err(unsupported(node)),
                    }
                }
                _ => Err(unsupported(node)),
            }
        }
        // `self` -> the bareword the parser produces for it.
        RakuAstClass::TermSelf => Ok(Expr::BareWord("self".to_string())),
        // `...` / `!!!` / `???` -> the parser's stub marker call, with the
        // message as its only argument when there is one.
        RakuAstClass::StubFail | RakuAstClass::StubDie | RakuAstClass::StubWarn => {
            let name = match node.class {
                RakuAstClass::StubFail => crate::ast::stub::FAIL,
                RakuAstClass::StubDie => crate::ast::stub::DIE,
                _ => crate::ast::stub::WARN,
            };
            Ok(Expr::Call {
                name: crate::symbol::Symbol::intern(name),
                args: arg_exprs(names, node)?,
                listop: false,
            })
        }
        // `True`/`False` -> the Bool literal; any other setting enum value
        // (`Less`, `Kept`) -> the bareword the parser produces for it.
        RakuAstClass::TermEnum => match positional_leaf(node)?.view() {
            ItemView::Str(s) if !s.is_empty() => Ok(term_identifier_expr(names, s)),
            _ => Err(unsupported(node)),
        },
        // `$x` / `@a` / `%h` / `&f` -> the sigil-specific variable expression.
        RakuAstClass::VarPackage
            if let Some(lookup) = super::symbolic_deref::lower_indirect_code(names, node) =>
        {
            lookup
        }
        RakuAstClass::VarPackage if let Some(deref) = super::symbolic_deref::lower(names, node) => {
            deref
        }
        // `$.meth(args)`: the call it stands for.
        RakuAstClass::VarAttributePublic
            if let Some(call) =
                super::attribute_call::lower(node, |args| arg_list_exprs(names, args)) =>
        {
            call
        }
        RakuAstClass::VarLexical
        | RakuAstClass::VarPackage
        | RakuAstClass::VarDynamic
        | RakuAstClass::VarDoc
        | RakuAstClass::VarSlang
        | RakuAstClass::VarAttribute
        | RakuAstClass::VarAttributePublic => {
            let name = variable_spelling(node)?;
            let (sigil, bare) = name.split_at(name.chars().next().map_or(0, char::len_utf8));
            Ok(match sigil {
                "@" => Expr::ArrayVar(bare.to_string()),
                "%" => Expr::HashVar(bare.to_string()),
                "&" => Expr::CodeVar(bare.to_string()),
                // The user lexical `$self` is keyed apart from the invocant (ADR-0061).
                "$" if bare == "self" => Expr::Var(crate::env_key_names::LEX_SELF.to_string()),
                _ => Expr::Var(bare.to_string()),
            })
        }
        // RakuAST's implicit scalar placeholder declaration (`$^x`) lowers
        // back to the caret-prefixed lexical name used by the parser's
        // `make_anon_sub` path.
        RakuAstClass::VarDeclarationPlaceholderPositional => {
            let (sigil, name) = super::placeholder::spelling(node)?;
            Ok(match sigil {
                '$' => Expr::Var(format!("^{name}")),
                '@' => Expr::ArrayVar(format!("^{name}")),
                '%' => Expr::HashVar(format!("^{name}")),
                '&' => Expr::CodeVar(format!("^{name}")),
                _ => return Err(unsupported(node)),
            })
        }
        // `$:foo` / `@:foo` / `%:foo` / `&:foo`: a named placeholder, spelled `:foo` by the execution AST.
        RakuAstClass::VarDeclarationPlaceholderNamed => {
            let (sigil, name) = super::placeholder::spelling(node)?;
            Ok(match sigil {
                '$' => Expr::Var(format!(":{name}")),
                '@' => Expr::ArrayVar(format!(":{name}")),
                '%' => Expr::HashVar(format!(":{name}")),
                '&' => Expr::CodeVar(format!(":{name}")),
                _ => return Err(unsupported(node)),
            })
        }
        // RakuAST's implicit flattened array placeholder (`@_`) lowers back
        // to the legacy array variable used by `make_anon_sub`.
        RakuAstClass::VarDeclarationPlaceholderSlurpyArray => Ok(Expr::ArrayVar("_".to_string())),
        // RakuAST's implicit named hash placeholder (`%_`) lowers back to the
        // legacy hash variable used by `make_anon_sub`.
        RakuAstClass::VarDeclarationPlaceholderSlurpyHash => Ok(Expr::HashVar("_".to_string())),
        RakuAstClass::ApplyInfix
            if super::decl_compound_assign::is_declaration_compound_assign(node) =>
        {
            Ok(Expr::DoStmt(Box::new(super::decl_compound_assign::lower(
                names, node,
            )?)))
        }
        // `($x OP= EXPR)` in expression position -> a compound assignment.
        RakuAstClass::ApplyInfix if infix_is_compound_assignment(node) => {
            lower_compound_assign_expr(names, node)
        }
        // `($x = EXPR)` in expression position -> an assignment expression.
        RakuAstClass::ApplyInfix if infix_is_assignment(node) => {
            if let Some(assign) = super::symbolic_deref::lower_assign(names, node)? {
                return Ok(assign);
            }
            if let Some(assign) = literal_assign(names, node)? {
                return Ok(assign);
            }
            if let Some(assign) = expression_assign(names, node)? {
                return Ok(assign);
            }
            let (name, expr) = lower_assign_parts(names, node)?;
            Ok(Expr::AssignExpr {
                name,
                expr: Box::new(expr),
                is_bind: false,
            })
        }
        // `($::($p)::A::x := EXPR)` in expression position.
        RakuAstClass::ApplyInfix
            if infix_is_bind(node) && super::indirect_bind::is_target(node) =>
        {
            super::indirect_bind::lower(names, node)
        }
        // `(@a[i] := EXPR)` in expression position -> an indexed bind.
        RakuAstClass::ApplyInfix if infix_is_bind_to_subscript(node) => {
            lower_index_bind(names, node)
        }
        // `($x := EXPR)` in expression position -> a binding expression.
        RakuAstClass::ApplyInfix if infix_is_bind_to_variable(node) => {
            let (name, expr) = lower_assign_parts(names, node)?;
            Ok(Expr::AssignExpr {
                name,
                expr: Box::new(expr),
                is_bind: true,
            })
        }
        // `@a »+=» @b`: `MetaInfix::Assign` around the hyper operator.
        RakuAstClass::ApplyInfix
            if let Some(lowered) = super::hyper_assign::lower_assign_hyper(names, node) =>
        {
            lowered
        }
        // `@a >>+<< @b` -> the hyper operator, keeping both dwim flags.
        RakuAstClass::ApplyInfix
            if named_child(node, "infix")
                .is_ok_and(|i| i.class == RakuAstClass::MetaInfixHyper) =>
        {
            let hyper = named_child(node, "infix")?;
            let infix = named_child(hyper, "infix")?;
            let left = Box::new(lower_expr(names, named_child(node, "left")?)?);
            let right = Box::new(lower_expr(names, named_child(node, "right")?)?);
            let dwim_left = bool_field(hyper, "dwim-left")?;
            let dwim_right = bool_field(hyper, "dwim-right")?;
            if infix.class == RakuAstClass::FunctionInfix {
                let function = positional_leaf(infix)?;
                let ItemView::RakuAst(function) = function.view() else {
                    return Err(unsupported(node));
                };
                let Expr::CodeVar(func_name) = lower_expr(names, function)? else {
                    return Err(unsupported(node));
                };
                return Ok(Expr::HyperFuncOp {
                    func_name,
                    left,
                    right,
                    dwim_left,
                    dwim_right,
                });
            }
            // `(LVALUES) »=» VALUE`: the hyper assignment's infix is the
            // `Assignment` node; the parser's own expansion handles a literal
            // list of lvalues.
            if infix.class == RakuAstClass::Assignment {
                return Ok(super::hyper_assign::lower_hyper_assignment(
                    *left, *right, dwim_left, dwim_right,
                ));
            }
            let op_value = positional_leaf(infix)?;
            let ItemView::Str(op) = op_value.view() else {
                return Err(unsupported(node));
            };
            Ok(Expr::HyperOp {
                op: op.to_string(),
                left,
                right,
                dwim_left,
                dwim_right,
            })
        }
        // `a S+ b`: the wrapped operator, marked sequential.
        RakuAstClass::ApplyInfix | RakuAstClass::ApplyListInfix
            if let Some(lowered) = super::sequence_meta::lower_sequential(names, node) =>
        {
            lowered
        }
        RakuAstClass::ApplyInfix => {
            if let Some(chain) = super::chain::lower_chain(names, node)? {
                return Ok(chain);
            }
            let left = lower_expr(names, named_child(node, "left")?)?;
            let right = lower_expr(names, named_child(node, "right")?)?;
            let infix = named_child(node, "infix")?;
            if let Some(relation) = super::negated_set::glyph_relation(infix) {
                return Ok(super::negated_set::threaded_negation(left, relation, right));
            }
            let op = infix_token(infix)?;
            let right = super::mixin_value::lower_right(names, node, infix, right)?;
            let binary = Expr::Binary {
                left: Box::new(left),
                op,
                right: Box::new(right),
                form: Default::default(),
            };
            // `=>` as an ordinary infix is raku's node for a non-bareword key
            // (`"a" => 1`, `$k => 1`), which is a POSITIONAL pair rather than a
            // named argument. mutsu marks that with `PositionalPair`; the
            // bareword spelling is a `FatArrow` node and lowers bare, above.
            if matches!(
                &binary,
                Expr::Binary {
                    op: crate::token_kind::TokenKind::FatArrow,
                    ..
                }
            ) {
                return Ok(Expr::PositionalPair(Box::new(binary)));
            }
            if matches!(&binary, Expr::Binary { op: crate::token_kind::TokenKind::Ident(name), .. } if name == "o")
            {
                return Ok(crate::parser::lower_composition(binary));
            }
            Ok(binary)
        }
        // `$x .= meth(args)`: the parser's own `.=` expansion over the target.
        RakuAstClass::ApplyDottyInfix => lower_dotty_assign(names, node, false),
        RakuAstClass::ApplyPrefix => {
            if let Some(chain) = super::chain::lower_chain(names, node)? {
                return Ok(chain);
            }
            if let Some(hyper) = super::hyper_prefix::lower(names, node) {
                return hyper;
            }
            let operand = lower_expr(names, named_child(node, "operand")?)?;
            let prefix = named_child(node, "prefix")?;
            // `so EXPR` / `not EXPR`: the loose word prefixes, which the parser
            // folds into `?` / `!`.
            let word_op = match positional_leaf(prefix)?.view() {
                ItemView::Str("so") => Some(crate::token_kind::TokenKind::Question),
                ItemView::Str("not") => Some(crate::token_kind::TokenKind::Bang),
                _ => None,
            };
            if let Some(op) = word_op {
                return Ok(Expr::Unary {
                    op,
                    expr: Box::new(operand),
                    word: true,
                });
            }
            // A prefix the core does not define is a user-declared operator,
            // and so is a core one the parser saw a user candidate of.
            if let ItemView::Str(symbol) = positional_leaf(prefix)?.view()
                && (!super::user_prefix::is_core_prefix(symbol)
                    || super::user_prefix::is_user_override(prefix))
            {
                return Ok(super::user_prefix::lower(symbol, operand));
            }
            let op = prefix_token(prefix)?;
            // `^N` is the range `0 ..^ N` as the parser spells it; a Whatever
            // operand (`^*`) is a WhateverCode and stays the unary.
            if op == crate::token_kind::TokenKind::Caret
                && !crate::parser::contains_whatever(&operand)
                && !crate::parser::is_whatever(&operand)
            {
                return Ok(Expr::Binary {
                    left: Box::new(Expr::Literal(crate::ast::Literal::int(0))),
                    op: crate::token_kind::TokenKind::DotDotCaret,
                    right: Box::new(operand),
                    form: crate::ast::BinaryForm::CaretPrefix,
                });
            }
            Ok(Expr::Unary {
                op,
                expr: Box::new(operand),
                word: false,
            })
        }
        // `COND ?? THEN !! ELSE` -> the ternary expression.
        RakuAstClass::Ternary => Ok(Expr::Ternary {
            cond: Box::new(lower_expr(names, named_child(node, "condition")?)?),
            then_expr: Box::new(lower_expr(names, named_child(node, "then")?)?),
            else_expr: Box::new(lower_expr(names, named_child(node, "else")?)?),
        }),
        // A named call `f(1, 2)` -> Expr::Call (the listop I/O calls are handled
        // as statements in `lower_stmt_inner`; here they are ordinary calls too).
        // `done` in expression position uses the same compiler special form
        // as a bareword parsed directly from source. Preserve that marker so
        // the compiler emits its supply/react completion behavior.
        RakuAstClass::CallNameWithoutParentheses
            if call_name_str(node).is_ok_and(|n| n == "done")
                && !node.fields.iter().any(|f| f.name == Some("args")) =>
        {
            Ok(Expr::BareWord("done".to_string()))
        }
        // An argument-less `Call::Name` of a stash name is how Rakudo renders
        // an unresolved stash lookup `Foo::`; it is the same lookup.
        RakuAstClass::CallName if let Some(stash) = call_name_stash(node) => {
            Ok(Expr::PseudoStash(stash))
        }
        RakuAstClass::CallName | RakuAstClass::CallNameWithoutParentheses => {
            lower_named_call(names, node)
        }
        RakuAstClass::StatementRequire => super::use_stmt::lower_require(names, node),
        // A comma list `1, 2, 3` (or parenthesised `(1, 2, 3)`) -> ApplyListInfix
        // with a `,` infix. `andthen` / `orelse` / `notandthen` are list infixes
        // in raku too, but mutsu keeps them as ordinary left-nested `Binary`
        // nodes, so they fold back into that shape. Other list infixes
        // (`Z`/`X`/...) are deferred.
        RakuAstClass::ApplyListInfix => {
            let infix = named_child(node, "infix")?;
            let infix_value = positional_leaf(infix)?;
            let ItemView::Str(op) = infix_value.view() else {
                return Err(unsupported(node));
            };
            let op = super::infix_spelling::lowered_name(op).to_string();
            let left_exclusive = super::negated_set::left_exclusive_base(&op);
            let op = left_exclusive.map_or(op, str::to_string);
            let mut items = Vec::new();
            for v in list_field(node, "operands")? {
                let ItemView::RakuAst(child) = v.view() else {
                    return Err(unsupported(node));
                };
                items.push(lower_expr(names, child)?);
            }
            if op == "," {
                return Ok(Expr::ArrayLiteral(items));
            }
            // Every other list infix mutsu renders — the `andthen` family, the
            // junction constructors, `min`/`max` — is an ordinary left-nested
            // `Expr::Binary` internally, so the operator name maps straight back
            // to its token.
            let Some(token) = crate::op_names::op_name_to_token_kind(&op) else {
                return Err(unsupported(node));
            };
            // These chain left-associatively: `a andthen b andthen c` is
            // `(a andthen b) andthen c`, which is how the parser builds it.
            let mut items = items.into_iter();
            let Some(first) = items.next() else {
                return Err(unsupported(node));
            };
            Ok(items.fold(first, |left, right| {
                let sequence = Expr::Binary {
                    left: Box::new(left),
                    op: token.clone(),
                    right: Box::new(right),
                    form: Default::default(),
                };
                if left_exclusive.is_some() {
                    super::negated_set::skip_first(sequence)
                } else {
                    sequence
                }
            }))
        }
        // A postfix method call (`$x.abs`, `$x.?abs`, `$x."abs"()`), a hyper
        // method call (`@a>>.abs`), a postfix operator (`$x++`), or a positional
        // subscript (`@a[1]`). Associative subscripts carry a different postfix
        // and are deferred.
        RakuAstClass::ApplyPostfix if super::immediate_call::is_immediate_call(node) => Ok(
            Expr::DoStmt(Box::new(super::immediate_call::lower(names, node)?)),
        ),
        RakuAstClass::ApplyPostfix => {
            let operand_node = named_child(node, "operand")?;
            let postfix = named_child(node, "postfix")?;
            let mut lowered_operand = lower_expr(names, operand_node)?;
            // Rakudo omits the parentheses that let the parser represent a
            // subscript store through inline declarations as one group
            // declaration (`Stmt::GroupDecl`). Restore that form only for a subscript
            // lvalue; metaassignment targets need individual declaration terms.
            if postfix.class == RakuAstClass::PostcircumfixArrayIndex
                && named_child(postfix, "assignee").is_ok()
                && let Expr::ArrayLiteral(items) = &lowered_operand
                && items.len() > 1
                && items.iter().all(|item| {
                    matches!(item, Expr::DoStmt(stmt) if matches!(stmt.as_ref(), Stmt::VarDecl { .. }))
                })
            {
                let Expr::ArrayLiteral(items) = lowered_operand else {
                    unreachable!()
                };
                lowered_operand = Expr::DoStmt(Box::new(
                    crate::ast::signature_decl::group_declaration(
                        items
                            .into_iter()
                            .map(|item| match item {
                                Expr::DoStmt(stmt) => *stmt,
                                _ => unreachable!("all operands checked as declarations"),
                            })
                            .collect(),
                    ),
                ));
            }
            let operand = super::postfix_grouping::restore(node, operand_node, lowered_operand)?;
            match postfix.class {
                // `.method`, `self!priv`, `."name"`, `.^name`, `.$name` / `.&f`.
                RakuAstClass::CallMethod
                | RakuAstClass::CallPrivateMethod
                | RakuAstClass::CallQuotedMethod
                | RakuAstClass::CallMetaMethod
                | RakuAstClass::CallTermAsMethod
                | RakuAstClass::CallNameAsMethod
                | RakuAstClass::CallBlockMethod => lower_method_postfix(names, operand, postfix),
                // `@a>>.abs` -> MetaPostfix::Hyper wrapping the ordinary
                // method-call postfix.
                RakuAstClass::MetaPostfixHyper => {
                    let inner = named_child_or_positional(postfix)?;
                    if super::hyper_subscript::is_subscript(inner) {
                        return super::hyper_subscript::lower(names, operand, inner);
                    }
                    if inner.class == RakuAstClass::Postfix {
                        return super::hyper_subscript::lower_postfix_operator(operand, inner);
                    }
                    if inner.class == RakuAstClass::PostfixPower {
                        return super::postfix_power::lower_hyper_power(inner, operand);
                    }
                    // `@a».(args)`: each element called.
                    if inner.class == RakuAstClass::CallTerm {
                        return Ok(Expr::HyperMethodCall {
                            target: Box::new(operand),
                            name: crate::symbol::Symbol::intern("CALL-ME"),
                            args: arg_exprs(names, inner)?,
                            modifier: None,
                            quoted: false,
                        });
                    }
                    if super::dynamic_method::is_dynamic(inner) {
                        return super::dynamic_method::lower_hyper(names, operand, inner);
                    }
                    // `@a».^name`: a metamethod call is not distributed, so the
                    // hyper lowers to the plain call (`Spelling::HyperMetaMethod`).
                    if inner.class == RakuAstClass::CallMetaMethod {
                        return lower_method_postfix(names, operand, inner);
                    }
                    let (name, quoted) = match inner.class {
                        RakuAstClass::CallMethod | RakuAstClass::CallPrivateMethod => {
                            (call_name_str(inner)?, false)
                        }
                        RakuAstClass::CallQuotedMethod => (quoted_method_name(inner)?, true),
                        _ => return Err(unsupported(node)),
                    };
                    Ok(Expr::HyperMethodCall {
                        target: Box::new(operand),
                        name: crate::symbol::Symbol::intern(&name),
                        args: arg_exprs(names, inner)?,
                        modifier: dispatch_modifier(inner)?,
                        quoted,
                    })
                }
                // `2i` -> the Complex value the parser folds an imaginary
                // literal to.
                RakuAstClass::Postfix
                    if leaf_str(postfix, "operator").is_ok_and(|op| op == "i")
                        && let Expr::Literal(number) = &operand
                        && let Some(im) = imaginary_part(number) =>
                {
                    Ok(Expr::Literal(crate::ast::Literal::complex(0.0, im)))
                }
                // `(1 + 2)i` / `$x\i`: the imaginary-unit operator over a term
                // is the call the parser builds for it.
                RakuAstClass::Postfix
                    if leaf_str(postfix, "operator").is_ok_and(|op| op == "i") =>
                {
                    Ok(Expr::Call {
                        name: crate::symbol::Symbol::intern("postfix:<i>"),
                        args: vec![operand],
                        listop: false,
                    })
                }
                // `2²`: the superscript power the parser reads as `**`.
                RakuAstClass::PostfixPower => super::postfix_power::lower_power(postfix, operand),
                // `1½`: the vulgar fraction the parser adds.
                RakuAstClass::PostfixVulgar => super::postfix_power::lower_vulgar(postfix, operand),
                // `$x++` / `$x--` -> Postfix(operator => "++"); a user
                // operator routine (`5!`, a user `postfix:<++>`) is called.
                RakuAstClass::Postfix => {
                    let symbol = leaf_str(postfix, "operator")?;
                    match super::user_postfix::lower(postfix, &symbol, operand) {
                        Ok(call) => Ok(call),
                        Err(operand) => Ok(Expr::PostfixOp {
                            op: postfix_token(postfix)?,
                            expr: Box::new(operand),
                        }),
                    }
                }
                // `$f(EXPR)` / `Type.(EXPR)` -> Call::Term(args) -> a call on the
                // operand term.
                RakuAstClass::CallTerm
                    if let Some(call) = super::type_call::lower(names, &operand, postfix)? =>
                {
                    Ok(call)
                }
                RakuAstClass::CallTerm => Ok(Expr::CallOn {
                    target: Box::new(operand),
                    args: arg_exprs(names, postfix)?,
                }),
                // `@a[EXPR]` / `%h{EXPR}` -> Postcircumfix::*Index(index =>
                // SemiList(Statement::Expression(EXPR))).
                RakuAstClass::PostcircumfixArrayIndex
                | RakuAstClass::PostcircumfixHashIndex
                | RakuAstClass::PostcircumfixLiteralHashIndex => {
                    let index_node = named_child(postfix, "index")?;
                    let is_positional =
                        matches!(postfix.class, RakuAstClass::PostcircumfixArrayIndex);
                    // `@a[]` / `%h{}`: a subscript of no dimensions.
                    if postfix.class != RakuAstClass::PostcircumfixLiteralHashIndex
                        && index_node.fields.is_empty()
                    {
                        if named_child(postfix, "assignee").is_ok() {
                            return Err(unsupported(postfix));
                        }
                        if list_field(postfix, "colonpairs").is_ok_and(|c| !c.is_empty()) {
                            // `@a[]:exists` is the zen slice itself.
                            let exists = super::subscript_adverb::leads_with_exists(postfix);
                            let subscript = if exists && is_positional {
                                Expr::ZenSlice(Box::new(operand))
                            } else {
                                Expr::Index {
                                    target: Box::new(operand),
                                    // `%h{}:exists` answers like `%h{*}:exists`.
                                    index: Box::new(if exists {
                                        Expr::Whatever
                                    } else {
                                        Expr::Literal(crate::ast::Literal::WHATEVER)
                                    }),
                                    is_positional,
                                    spelling: Default::default(),
                                }
                            };
                            return super::subscript_adverb::lower(names, subscript, postfix);
                        }
                        return Ok(Expr::ZenSlice(Box::new(operand)));
                    }
                    // `@a[0;1]`: a `SemiList` of several statements.
                    if postfix.class != RakuAstClass::PostcircumfixLiteralHashIndex
                        && index_node.fields.len() > 1
                    {
                        if named_child(postfix, "assignee").is_ok() {
                            return Err(unsupported(postfix));
                        }
                        let mut dimensions = Vec::with_capacity(index_node.fields.len());
                        for field in &index_node.fields {
                            let statement = child_node(&field.value)?;
                            if statement.class != RakuAstClass::StatementExpression {
                                return Err(unsupported(postfix));
                            }
                            dimensions
                                .push(lower_expr(names, named_child(statement, "expression")?)?);
                        }
                        return super::subscript_adverb::lower(
                            names,
                            Expr::MultiDimIndex {
                                target: Box::new(operand),
                                dimensions,
                                is_positional,
                            },
                            postfix,
                        );
                    }
                    // `@a[|| @i]`: `@i` spread over the dimensions.
                    if postfix.class != RakuAstClass::PostcircumfixLiteralHashIndex
                        && let [field] = index_node.fields.as_slice()
                        && let Some(spread) =
                            super::multidim_splat::spread_operand(child_node(&field.value)?)
                    {
                        let dimensions = vec![lower_expr(names, spread)?];
                        // rakudo folds `@a[|| @i] = v` into the subscript's
                        // `assignee`.
                        if let Ok(value) = named_child(postfix, "assignee") {
                            return Ok(Expr::MultiDimIndexAssign {
                                target: Box::new(operand),
                                dimensions,
                                value: Box::new(lower_expr(names, value)?),
                                is_positional,
                            });
                        }
                        return super::subscript_adverb::lower(
                            names,
                            Expr::MultiDimIndex {
                                target: Box::new(operand),
                                dimensions,
                                is_positional,
                            },
                            postfix,
                        );
                    }
                    let index = if postfix.class == RakuAstClass::PostcircumfixLiteralHashIndex {
                        lower_expr(names, index_node)?
                    } else {
                        let item = named_child_or_positional(index_node)?;
                        let mut index = lower_expr(names, item)?;
                        let source = if item.class == RakuAstClass::StatementExpression {
                            named_child(item, "expression")?
                        } else {
                            item
                        };
                        if source.class == RakuAstClass::CircumfixParentheses {
                            index = Expr::Grouped(Box::new(index));
                        }
                        index
                    };
                    // `@a<>`: an empty word quote is the zen slice, not a lookup
                    // of the key "".
                    if postfix.class == RakuAstClass::PostcircumfixLiteralHashIndex
                        && super::name_parts::quoted_text(index_node)
                            .is_some_and(|text| text.trim().is_empty())
                        && named_child(postfix, "assignee").is_err()
                        && !list_field(postfix, "colonpairs").is_ok_and(|c| !c.is_empty())
                    {
                        return Ok(Expr::zen_angle(operand));
                    }
                    // `@a[0] = 1`: rakudo folds an assignment to a subscript
                    // into the postcircumfix's `assignee`; the parser keeps it
                    // as `IndexAssign`.
                    if let Ok(assignee) = named_child(postfix, "assignee") {
                        if list_field(postfix, "colonpairs").is_ok_and(|c| !c.is_empty()) {
                            return Err(unsupported(postfix));
                        }
                        return Ok(Expr::IndexAssign {
                            target: Box::new(operand),
                            index: Box::new(index),
                            value: Box::new(lower_expr(names, assignee)?),
                            is_positional,
                            // `%h<a> = 1` keeps its brackets.
                            spelling: if postfix.class
                                == RakuAstClass::PostcircumfixLiteralHashIndex
                            {
                                crate::ast::IndexSpelling::Angle
                            } else {
                                Default::default()
                            },
                        });
                    }
                    // A subscript node on a type name is `Array.[0]`:
                    // `Array[Int]` is a `Type::Parameterized`.
                    let dotted = is_positional
                        && (matches!(operand, Expr::BareWord(_)) || operand.is_type_literal());
                    super::subscript_adverb::lower(
                        names,
                        Expr::Index {
                            target: Box::new(operand),
                            index: Box::new(index),
                            is_positional,
                            // `%h<a>` keeps its brackets.
                            spelling: if postfix.class
                                == RakuAstClass::PostcircumfixLiteralHashIndex
                            {
                                crate::ast::IndexSpelling::Angle
                            } else if dotted {
                                crate::ast::IndexSpelling::DottedBareword
                            } else {
                                Default::default()
                            },
                        },
                        postfix,
                    )
                }
                _ => Err(unsupported(node)),
            }
        }
        _ => Err(unsupported(node)),
    }
}

/// A method-call postfix (`.name`, `!name`, `."name"`, `.^name`, `.$name`,
/// `.&name`) applied to `operand`.
pub(super) fn lower_method_postfix(
    names: &NameScope,
    operand: Expr,
    postfix: &RakuAstNode,
) -> Result<Expr, ParseFailure> {
    match postfix.class {
        // `self!priv(...)` carries the `!` modifier, as a class of its own.
        RakuAstClass::CallMethod | RakuAstClass::CallPrivateMethod => Ok(Expr::MethodCall {
            target: Box::new(operand),
            name: crate::symbol::Symbol::intern(&call_name_str(postfix)?),
            args: arg_exprs(names, postfix)?,
            modifier: dispatch_modifier(postfix)?,
            quoted: false,
            sugar: false,
        }),
        // `$x."name"()` -> Call::QuotedMethod, whose `name` is a QuotedString
        // rather than a Name. An interpolated name lowers to the existing
        // DynamicMethodCall execution path.
        RakuAstClass::CallQuotedMethod => {
            let modifier = dispatch_modifier(postfix)?;
            let name_expr = lower_expr(names, named_child(postfix, "name")?)?;
            match name_expr {
                Expr::Literal(value) if matches!(value.view(), crate::ast::LitView::Str(_)) => {
                    Ok(Expr::MethodCall {
                        target: Box::new(operand),
                        name: crate::symbol::Symbol::intern(&value.to_string_value()),
                        args: arg_exprs(names, postfix)?,
                        modifier,
                        quoted: true,
                        sugar: false,
                    })
                }
                name_expr => Ok(Expr::DynamicMethodCall {
                    target: Box::new(operand),
                    name_expr: Box::new(name_expr),
                    args: arg_exprs(names, postfix)?,
                    modifier,
                    quoted: true,
                }),
            }
        }
        // `.^name` -> a metamethod call. Its `name` is a plain string, not a
        // `Name` node, and mutsu keeps the `^` in the same `modifier` slot the
        // dispatch modifiers use.
        RakuAstClass::CallMetaMethod => Ok(Expr::MethodCall {
            target: Box::new(operand),
            name: crate::symbol::Symbol::intern(&leaf_str(postfix, "name")?),
            args: arg_exprs(names, postfix)?,
            modifier: Some('^'),
            quoted: false,
            sugar: false,
        }),
        // `$o.$name(1)` / `$o.&f(1)`.
        RakuAstClass::CallTermAsMethod
        | RakuAstClass::CallNameAsMethod
        | RakuAstClass::CallBlockMethod => super::dynamic_method::lower(names, operand, postfix),
        _ => Err(unsupported(postfix)),
    }
}

/// Whether a node is a method call: `Call::Method`, or the private
/// `Call::PrivateMethod`.
fn is_method_call(node: &RakuAstNode) -> bool {
    matches!(
        node.class,
        RakuAstClass::CallMethod | RakuAstClass::CallPrivateMethod | RakuAstClass::CallQuotedMethod
    )
}

/// The `.?` / `.+` / `.*` dispatch modifier of a `Call::Method`, as the single
/// character mutsu's `MethodCall.modifier` keeps. The field is absent for a
/// plain `.method`.
pub(super) fn dispatch_modifier(node: &RakuAstNode) -> Result<Option<char>, ParseFailure> {
    // `self!priv(...)` is a class of its own, with no `dispatch` string.
    if node.class == RakuAstClass::CallPrivateMethod {
        return Ok(Some('!'));
    }
    let Some(f) = node.fields.iter().find(|f| f.name == Some("dispatch")) else {
        return Ok(None);
    };
    let RakuAstFieldValue::Node(v) = &f.value else {
        return Err(unsupported(node));
    };
    let ItemView::Str(s) = v.view() else {
        return Err(unsupported(node));
    };
    // `self!"name"` renders its dispatch as a bare `!`.
    if s == "!" {
        return Ok(Some('!'));
    }
    // The rendered form is `.?` / `.+` / `.*`; mutsu keeps only the modifier.
    match s.strip_prefix('.').and_then(|rest| {
        let mut chars = rest.chars();
        match (chars.next(), chars.next()) {
            (Some(c), None) => Some(c),
            _ => None,
        }
    }) {
        Some(c) => Ok(Some(c)),
        None => Err(unsupported(node)),
    }
}

/// The name of a `Call::QuotedMethod`, whose `name` child is a `QuotedString`
/// rather than a `Name`. Only a single `StrLiteral` segment lowers; an
/// interpolated method name is a different internal node.
fn quoted_method_name(node: &RakuAstNode) -> Result<String, ParseFailure> {
    let quoted = named_child(node, "name")?;
    if quoted.class != RakuAstClass::QuotedString {
        return Err(unsupported(node));
    }
    let Some(f) = quoted.fields.iter().find(|f| f.name == Some("segments")) else {
        return Err(unsupported(node));
    };
    let RakuAstFieldValue::List(items) = &f.value else {
        return Err(unsupported(node));
    };
    let [only] = items.as_slice() else {
        return Err(unsupported(node));
    };
    let ItemView::RakuAst(seg) = only.view() else {
        return Err(unsupported(node));
    };
    if seg.class != RakuAstClass::StrLiteral {
        return Err(unsupported(node));
    }
    match positional_leaf(seg)?.view() {
        ItemView::Str(s) => Ok(s.to_string()),
        _ => Err(unsupported(node)),
    }
}

/// The `TokenKind` for a `Postfix` operator node. Unlike `Infix`/`Prefix`, a
/// `Postfix` carries its operator in a NAMED `operator` field.
fn postfix_token(node: &RakuAstNode) -> Result<crate::token_kind::TokenKind, ParseFailure> {
    let name = leaf_str(node, "operator")?;
    crate::op_names::op_name_to_token_kind(&name).ok_or_else(|| unsupported(node))
}

/// The `TokenKind` for an `Infix`/`Prefix` operator node (its positional operator
/// string), or an error for an operator the lowerer doesn't handle yet.
pub(super) fn infix_token(
    node: &RakuAstNode,
) -> Result<crate::token_kind::TokenKind, ParseFailure> {
    let name = positional_leaf(node)?;
    let ItemView::Str(s) = name.view() else {
        return Err(unsupported(node));
    };
    crate::op_names::op_name_to_token_kind(super::infix_spelling::lowered_name(s))
        .ok_or_else(|| unsupported(node))
}

/// Resolve a `Prefix` operator's positional spelling in prefix context.
pub(super) fn prefix_token(
    node: &RakuAstNode,
) -> Result<crate::token_kind::TokenKind, ParseFailure> {
    let name = positional_leaf(node)?;
    let ItemView::Str(s) = name.view() else {
        return Err(unsupported(node));
    };
    crate::op_names::prefix_op_name_to_token_kind(s).ok_or_else(|| unsupported(node))
}

/// An optional boolean-valued named field (an omitted field is `False`, which
/// is exactly how raku's gist elides a false `dwim-left` / `dwim-right`).
pub(super) fn bool_field(node: &RakuAstNode, name: &str) -> Result<bool, ParseFailure> {
    match node.fields.iter().find(|f| f.name == Some(name)) {
        None => Ok(false),
        Some(f) => match &f.value {
            RakuAstFieldValue::Node(v) => match v.view() {
                ItemView::Bool(b) => Ok(b),
                _ => Err(unsupported(node)),
            },
            _ => Err(unsupported(node)),
        },
    }
}

/// The value of a node's single positional (name-less) leaf field.
pub fn positional_leaf(node: &RakuAstNode) -> Result<Item, ParseFailure> {
    match node.fields.first() {
        Some(f) if f.name.is_none() => match &f.value {
            RakuAstFieldValue::Node(v) => Ok(v.clone()),
            _ => Err(unsupported(node)),
        },
        _ => Err(unsupported(node)),
    }
}

/// The child RakuAST node of a named field.
pub(super) fn named_child<'a>(
    node: &'a RakuAstNode,
    name: &str,
) -> Result<&'a RakuAstNode, ParseFailure> {
    node.fields
        .iter()
        .find(|f| f.name == Some(name))
        .and_then(|f| match &f.value {
            RakuAstFieldValue::Node(v) => rakuast_node_of(v),
            _ => None,
        })
        .ok_or_else(|| unsupported(node))
}

/// The RakuAST node a field value holds, seeing through a role mixed in with
/// `but` (`RakuAST::Term::TopicCall.new(...) but Type('and')`): the mixin
/// only adds methods for the caller's own bookkeeping, and the node it
/// wraps is what lowers.
// Cost: O(d), d = depth of nested mixins (normally 0 or 1).
pub fn rakuast_node_of(v: &Item) -> Option<&RakuAstNode> {
    v.node_of()
}

/// The child RakuAST node wrapped in a `Node` field value.
pub(super) fn child_node(fv: &RakuAstFieldValue) -> Result<&RakuAstNode, ParseFailure> {
    if let RakuAstFieldValue::Node(v) = fv
        && let Some(child) = rakuast_node_of(v)
    {
        return Ok(child);
    }
    Err(ParseFailure::new("RakuAST: EVAL expected a child node"))
}

pub fn list_field<'a>(node: &'a RakuAstNode, name: &str) -> Result<&'a [Item], ParseFailure> {
    match node.fields.iter().find(|f| f.name == Some(name)) {
        Some(f) => match &f.value {
            RakuAstFieldValue::List(items) => Ok(items),
            _ => Err(unsupported(node)),
        },
        None => Err(unsupported(node)),
    }
}

/// The imaginary part an `Int` / `Rat` / `Num` literal denotes under the `i`
/// postfix, as the parser computes it (an `f64`).
// Cost: O(1).
fn imaginary_part(number: &crate::ast::Literal) -> Option<f64> {
    use crate::ast::LitView;
    match number.view() {
        LitView::Int(n) => Some(n as f64),
        LitView::Num(f) => Some(f),
        LitView::Rat(..) | LitView::BigRat => number.to_num(),
        _ => None,
    }
}

/// The body of the `unit module` / `unit package` `stmt` is (or wraps), taken
/// out of it: the parser keeps that body beside the declaration, not in it.
// Cost: O(p), p = statements in the wrapper.
fn take_unit_package_body(stmt: &mut Stmt) -> Vec<Stmt> {
    match crate::ast::package_header::declaration_mut(stmt) {
        Some(Stmt::Package {
            is_unit: true,
            body,
            ..
        }) => std::mem::take(body),
        _ => Vec::new(),
    }
}

/// The roles a declaration's `traits` compose (`Trait::Does`), and the node
/// without them. Any other trait stays the boundary.
// Cost: O(t), t = traits of the node.
fn take_does_roles(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<(RakuAstNode, Vec<String>), ParseFailure> {
    let mut stripped = node.clone();
    let mut roles = Vec::new();
    if let Some(field) = stripped
        .fields
        .iter_mut()
        .find(|f| f.name == Some("traits"))
    {
        let RakuAstFieldValue::List(items) = &field.value else {
            return Err(unsupported(node));
        };
        for item in items {
            let ItemView::RakuAst(t) = item.view() else {
                return Err(unsupported(node));
            };
            if t.class != RakuAstClass::TraitDoes {
                return Err(unsupported(node));
            }
            roles.push(simple_type_name(
                names,
                node,
                named_child_or_positional(t)?,
            )?);
        }
        stripped.fields.retain(|f| f.name != Some("traits"));
    }
    Ok((stripped, roles))
}

/// `my @a Z= EXPR`: `ApplyListInfix(MetaInfix::Zip(Assignment))` whose first
/// operand is a variable declaration, as the parser's `DeclCompound`.
// Cost: O(n), n = size of the declaration and the right-hand side.
fn zip_declaration_assign(
    names: &NameScope,
    node: &RakuAstNode,
) -> Option<Result<Stmt, ParseFailure>> {
    if node.class != RakuAstClass::ApplyListInfix {
        return None;
    }
    let infix = named_child(node, "infix").ok()?;
    if super::meta_infix::eq_meta_assignment(infix)
        != Some((crate::ast::parsed::BracketedMeta::Zip, 0))
    {
        return None;
    }
    let operands = list_field(node, "operands").ok()?;
    if operands.len() != 2 {
        return Some(Err(unsupported(node)));
    }
    let declaration = rakuast_node_of(&operands[0])?;
    if declaration.class != RakuAstClass::VarDeclarationSimple {
        return None;
    }
    let source = rakuast_node_of(&operands[1])?;
    Some((|| {
        super::decl_compound_assign::lower_parsed(
            lower_stmt(names, declaration)?,
            super::decl_compound_assign::ZIP_ASSIGN.to_string(),
            lower_expr(names, source)?,
        )
    })())
}

/// The argument of a lowered `die`: the parser keeps several arguments as one
/// `ArrayLiteral` and groups a lone bare list (`die <x y>`) to tell it from
/// them, so the message joins `die "a", "b"` and space-joins `die <x y>`.
// Cost: O(n), n = number of arguments.
fn die_argument(mut args: Vec<Expr>) -> Expr {
    match args.len() {
        0 => Expr::Literal(crate::ast::Literal::NIL),
        1 => {
            let arg = args.remove(0);
            let bare_list = match &arg {
                Expr::ArrayLiteral(_) => true,
                Expr::Spelled(spelled) => matches!(spelled.expr, Expr::ArrayLiteral(_)),
                _ => false,
            };
            if bare_list {
                Expr::Grouped(Box::new(arg))
            } else {
                arg
            }
        }
        _ => Expr::ArrayLiteral(args),
    }
}
