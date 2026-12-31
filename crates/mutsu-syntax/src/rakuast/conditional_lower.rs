//! The one lowering of the conditional family (ADR-10723 Stage 2): a
//! [`Conditional`] the parser built, or one read off a hand-built
//! `Statement::If` / `::Unless` / `::With` / `::Without`, becomes the `Stmt::If`
//! the compiler runs.
//!
//! This is the desugaring the parser used to do while it parsed: `unless` as an
//! `if` over a negated condition, `with` as a once-evaluated `.defined` test
//! with a topicalized body, each `elsif` / `orwith` nested in the `else` of the
//! clause before it, and a pointy block's parameters bound to the tested value.

use super::if_branch::{
    ElseClause, IfChainClause, if_pointy_clause, lower_if_chain, unless_clause,
};
use super::loop_bind::collects;
use super::placeholder_block::with_placeholder_params;
use super::with_branch::with_then_branch;
use crate::ast::parse_failure::ParseFailure;
use crate::ast::parsed::{
    BlockParams, ClauseKind, Conditional, ConditionalKind, ParsedBlock, ParsedStmt,
};
use crate::ast::{Expr, ParamDef, Stmt, WithBlockKind};

/// Lower a construct of a migrated statement family to the statement the
/// compiler runs.
// Cost: O(n), n = size of the construct (each block body is moved once).
pub fn lower_parsed(
    names: &crate::scope::NameScope,
    node: ParsedStmt,
) -> Result<Stmt, ParseFailure> {
    match node {
        ParsedStmt::Lowered { stmt, .. } => Ok(*stmt),
        ParsedStmt::Conditional(c) => lower(c),
        ParsedStmt::Given { topic, block } => Ok(given_block(topic, block)),
        ParsedStmt::When { condition, block } => Ok(Stmt::When {
            cond: condition,
            body: block.body,
            is_statement_modifier: false,
        }),
        ParsedStmt::Default(block) => Ok(Stmt::Default(block.body)),
        ParsedStmt::BareBlock(block) => Ok(Stmt::Block(block.body)),
        ParsedStmt::Loop(l) => lower_loop(l),
        ParsedStmt::For { stmt, .. } => Ok(*stmt),
        ParsedStmt::DoesDecl { decl, role, init } => {
            let name = match decl.as_ref() {
                Stmt::VarDecl { name, .. } => name.clone(),
                _ => return Err(ParseFailure::new("does declaration without a variable")),
            };
            let init = init.map(|expr| Stmt::Assign {
                name: name.clone(),
                expr,
                op: crate::ast::AssignOp::Assign,
                target_is_sigilless: false,
            });
            Ok(crate::ast::var_does::expand(
                &name, *decl, "does", role, init,
            ))
        }
        ParsedStmt::WillDecl {
            decl,
            name,
            phasers,
        } => Ok(super::will_decl::wrap(*decl, &name, phasers)),
        ParsedStmt::DeclTail { head, tail } => {
            let head = match *head {
                Stmt::Ast(node) => match *node {
                    ParsedStmt::WillDecl {
                        decl,
                        name,
                        phasers,
                    } => super::will_decl::wrap(*decl, &name, phasers),
                    other => Stmt::Ast(Box::new(other)),
                },
                other => other,
            };
            Ok(crate::ast::decl_tail::expand(
                super::signature_expand::lower_pending(head)?,
                tail,
            ))
        }
        ParsedStmt::DeclCompound { decl, op, source } => {
            super::decl_compound_assign::lower_parsed(*decl, op, source)
        }
        ParsedStmt::PackageHeader { decl, name, header } => {
            Ok(crate::ast::package_header::wrap(*decl, &name, header))
        }
        ParsedStmt::TempDecl(decl) => {
            let name = match decl.as_ref() {
                Stmt::VarDecl { name, .. } => name.clone(),
                _ => return Err(ParseFailure::new("temp declaration without a variable")),
            };
            let save = crate::ast::temporize::save(&name, None, None, true);
            Ok(Stmt::SyntheticBlock(vec![*decl, save]))
        }
        // Not code: the execution fields hold what the traits say.
        ParsedStmt::RoutineTraits(_) => Ok(Stmt::SyntheticBlock(Vec::new())),
        ParsedStmt::InlineProtoUse { proto, use_stmt } => {
            Ok(Stmt::SyntheticBlock(vec![*proto, *use_stmt]))
        }
        ParsedStmt::TypeArgDecl { decls, decl } => Ok(crate::ast::type_arg_decl::declare_ahead(
            decls.into_iter().map(|(_, stmt)| stmt),
            *decl,
        )),
        // `done VALUE` is `emit VALUE; done`.
        ParsedStmt::DoneValue(value) => Ok(Stmt::SyntheticBlock(vec![
            Stmt::Call {
                name: crate::symbol::Symbol::intern("emit"),
                args: vec![crate::ast::CallArg::Positional(value)],
                listop: false,
            },
            Stmt::ReactDone,
        ])),
        ParsedStmt::CallAssignList { head, items } => {
            let mut parts = Vec::with_capacity(items.len() + 1);
            parts.push(*head);
            parts.extend(items.into_iter().map(Stmt::Expr));
            Ok(crate::ast::signature_decl::comma_list(parts))
        }
        ParsedStmt::CommaDecls(declarations) => {
            Ok(crate::ast::signature_decl::comma_list(declarations))
        }
        ParsedStmt::ImmediateCall { decl, args } => {
            if !matches!(decl.as_ref(), Stmt::SubDecl { .. }) {
                return Err(ParseFailure::new("immediate call without a named sub"));
            }
            Ok(crate::ast::immediate_call::expand(*decl, args))
        }
        ParsedStmt::AttributeGroup {
            members: attributes,
            ..
        }
        | ParsedStmt::AttributeColonArglist(attributes) => {
            Ok(crate::ast::attribute_list::expand(attributes))
        }
        ParsedStmt::Temporize(t) => crate::ast::temporize::expand(*t)
            .ok_or_else(|| ParseFailure::new("temp/let of something that is not a variable")),
        ParsedStmt::SignatureDecl(decl) => super::signature_expand::signature_decl(*decl),
        ParsedStmt::SignatureBind { signature, rhs } => {
            crate::ast::signature_bind::expand(signature, rhs)
                .ok_or_else(|| ParseFailure::new("signature bind without a signature literal"))
        }
        ParsedStmt::MethodAssignDecl(form) => Ok(crate::ast::method_assign_decl::expand(*form)),
        ParsedStmt::SigillessDecl(d) => lower_sigilless(*d, &|name| {
            super::shadowed_terms::is_value_term(names, name)
        }),
        ParsedStmt::BindDecl(decl) => Ok(crate::ast::bind_decl::expand(*decl)),
        ParsedStmt::Modified(m) => super::modifier_lower::lower(m),
        ParsedStmt::WhileLoop(w) => {
            let block = with_placeholder_params(w.block);
            let defs = match block.params {
                BlockParams::None => None,
                BlockParams::Topic { def, .. } => Some(def.into_iter().map(|d| *d).collect()),
                BlockParams::List(defs) => Some(defs),
            };
            let mut stmt = super::loop_bind::loop_pointy_clause(
                w.condition,
                defs,
                block.body,
                w.until,
                w.label,
            )?;
            let run = match &mut stmt {
                Stmt::LoopCondDeclGroup(stmts) => stmts.last_mut(),
                stmt => Some(stmt),
            };
            if w.bare_term
                && let Some(Stmt::While { is_bare_term, .. }) = run
            {
                *is_bare_term = true;
            }
            Ok(stmt)
        }
    }
}

/// `given TOPIC BLOCK`.
// Cost: O(n), n = size of the block.
pub(super) fn given_block(topic: Expr, block: ParsedBlock) -> Stmt {
    let block = with_placeholder_params(block);
    let body = match block.params {
        BlockParams::Topic { def: Some(def), .. } => {
            // An array or hash variable never holds a Junction.
            let may_be_junction = !matches!(topic, Expr::ArrayVar(_) | Expr::HashVar(_));
            super::pointy_bind::given_pointy_body(*def, block.body, may_be_junction)
        }
        // `-> $a, $b?` binds its parameters; `-> { }` takes none, so
        // calling it with the topic dies, as on rakudo (#22971).
        BlockParams::List(defs) if defs.len() != 1 || defs[0].named => {
            super::pointy_bind::call_with_topic(defs, block.body)
        }
        _ => block.body,
    };
    Stmt::Given {
        topic,
        body,
        is_statement_modifier: false,
        with_kind: None,
    }
}

/// Lower `node` to the statement the compiler runs.
// Cost: O(n), n = size of the conditional (each block body is moved once).
pub fn lower(node: Conditional) -> Result<Stmt, ParseFailure> {
    match node.kind {
        ConditionalKind::If => lower_if(node),
        ConditionalKind::Unless => {
            let (params, body) = block_parts(node.then)?;
            unless_clause(node.condition, params, body)
        }
        ConditionalKind::With | ConditionalKind::Without => lower_with(node),
    }
}

// Cost: O(n), n = size of the conditional.
fn lower_if(node: Conditional) -> Result<Stmt, ParseFailure> {
    let (params, body) = block_parts(node.then)?;
    let (binding_var, then_branch) = match params {
        Some(defs) => if_pointy_clause(defs, body)?,
        None => (None, body),
    };
    let mut clauses = vec![IfChainClause {
        cond: node.condition,
        then_branch,
        binding_var,
        with_kind: None,
    }];
    let (mut chain, else_clause) = lower_chain(node.clauses, node.else_block)?;
    clauses.append(&mut chain);
    lower_if_chain(clauses, else_clause)
}

/// `with` / `without`: the condition is evaluated once into a hidden temp,
/// tested with `.defined`, and topicalizes the body.
// Cost: O(n), n = size of the conditional (the condition is copied once for the
// `else` block).
fn lower_with(node: Conditional) -> Result<Stmt, ParseFailure> {
    let is_without = node.kind == ConditionalKind::Without;
    let tmp_name = crate::with_desugar::next_tmp_name();
    let tmp_var = Expr::Var(tmp_name.clone());
    let with_body = value_branch(&node.condition, &tmp_var, node.then)?;
    let source = node.condition.clone();
    let cond = crate::with_desugar::defined_condition(is_without, &tmp_name, node.condition);
    let else_branch = if !node.clauses.is_empty() {
        let (clauses, else_clause) = lower_chain(node.clauses, node.else_block)?;
        vec![lower_if_chain(clauses, else_clause)?]
    } else if let Some(block) = node.else_block {
        value_branch(&source, &tmp_var, block)?
    } else {
        Vec::new()
    };
    Ok(Stmt::If {
        cond,
        then_branch: with_body,
        else_branch,
        binding_var: None,
        is_statement_modifier: false,
        is_unless: false,
        with_kind: Some(if is_without {
            WithBlockKind::Without
        } else {
            WithBlockKind::With
        }),
    })
}

/// The `elsif` / `orwith` clauses and the `else` block, as the clause list and
/// trailing `else` that `lower_if_chain` folds. An `else` after an `orwith`
/// runs under the value that `orwith` tested.
// Cost: O(n), n = size of the clauses and the else block.
fn lower_chain(
    clauses: Vec<crate::ast::parsed::ConditionalClause>,
    else_block: Option<ParsedBlock>,
) -> Result<(Vec<IfChainClause>, Option<ElseClause>), ParseFailure> {
    let mut lowered = Vec::with_capacity(clauses.len());
    let mut last_orwith: Option<(Expr, Expr)> = None;
    for clause in clauses {
        match clause.kind {
            ClauseKind::Elsif => {
                let (params, body) = block_parts(clause.then)?;
                let (binding_var, then_branch) = match params {
                    Some(defs) => if_pointy_clause(defs, body)?,
                    None => (None, body),
                };
                lowered.push(IfChainClause {
                    cond: clause.condition,
                    then_branch,
                    binding_var,
                    with_kind: Some(WithBlockKind::Elsif),
                });
                last_orwith = None;
            }
            ClauseKind::Orwith => {
                let tmp = crate::with_desugar::next_tmp_name();
                let tmp_var = Expr::Var(tmp.clone());
                let then_branch = value_branch(&clause.condition, &tmp_var, clause.then)?;
                last_orwith = Some((clause.condition.clone(), tmp_var));
                lowered.push(IfChainClause {
                    cond: crate::with_desugar::defined_condition(false, &tmp, clause.condition),
                    then_branch,
                    binding_var: None,
                    with_kind: Some(WithBlockKind::Orwith),
                });
            }
        }
    }
    let Some(block) = else_block else {
        return Ok((lowered, None));
    };
    let (binding_params, body) = match last_orwith {
        // The `else` of an `orwith` topicalizes the last tested value, like
        // the clause itself.
        Some((source, topic)) => (None, value_branch(&source, &topic, block)?),
        None => block_parts(block)?,
    };
    Ok((
        lowered,
        Some(ElseClause {
            binding_params,
            body,
        }),
    ))
}

/// The branch `block` of a `with`-family clause, which `source` was tested for
/// and `tmp` holds. The value is its topic or parameter; `-> { ... }` takes
/// nothing, and the topic stays as it was.
// Cost: O(p), p = size of the parameters (the body is moved).
fn value_branch(source: &Expr, tmp: &Expr, block: ParsedBlock) -> Result<Vec<Stmt>, ParseFailure> {
    let takes_nothing = match &block.params {
        BlockParams::List(defs) => defs.is_empty(),
        BlockParams::Topic { name, def } => name.is_none() && def.is_none(),
        BlockParams::None => false,
    };
    if takes_nothing {
        return Ok(block.body);
    }
    let block = with_placeholder_params(block);
    let named_only = match &block.params {
        BlockParams::List(defs) => super::loop_bind::takes_no_positional(defs),
        BlockParams::Topic { def: Some(def), .. } => {
            super::loop_bind::takes_no_positional(std::slice::from_ref(def))
        }
        _ => false,
    };
    if named_only {
        let (defs, body) = block_parts(block)?;
        let defs = defs.unwrap_or_default();
        return Ok(super::loop_bind::call_pointy(defs, body, Vec::new()));
    }
    let ((name, def), body) = topic_parts(block);
    with_then_branch(source, tmp, &name, &def, body)
}

/// A block's parameter list (`None` for a plain block) and its body.
// Cost: O(1) (the body is moved).
fn block_parts(block: ParsedBlock) -> Result<(Option<Vec<ParamDef>>, Vec<Stmt>), ParseFailure> {
    let block = with_placeholder_params(block);
    let params = match block.params {
        BlockParams::None => None,
        BlockParams::List(defs) => Some(defs),
        BlockParams::Topic { def, .. } => Some(def.into_iter().map(|def| *def).collect()),
    };
    Ok((params, block.body))
}

/// A `with`-family block's topic parameter: its name and declaration.
type TopicParam = (Option<String>, Option<ParamDef>);

/// The topic parameter of a `with`-family block and its body: the
/// parameter's name and declaration (both `None` for a plain block). A block with several parameters (`-> $v, $w? { }`) runs as a
/// call of the pointy block on the topic, so its signature binds the tested
/// value as rakudo's does.
// Cost: O(p), p = size of the parameters (the body is moved).
fn topic_parts(block: ParsedBlock) -> (TopicParam, Vec<Stmt>) {
    match block.params {
        BlockParams::None => ((None, None), block.body),
        BlockParams::Topic { def: Some(def), .. } if collects(&def) => (
            (None, None),
            super::pointy_bind::call_with_topic(vec![*def], block.body),
        ),
        BlockParams::Topic { name, def } => ((name, def.map(|def| *def)), block.body),
        BlockParams::List(mut defs) => match defs.len() {
            0 => ((None, None), block.body),
            1 if !collects(&defs[0]) => {
                let def = defs.pop();
                ((def.as_ref().map(|def| def.name.clone()), def), block.body)
            }
            _ => (
                (None, None),
                super::pointy_bind::call_with_topic(defs, block.body),
            ),
        },
    }
}

/// `loop` keeps its header; `repeat` holds its pointy parameter in the loop's
/// `init` and runs `until` as `while` over a negated condition.
// Cost: O(1) (the parts are moved).
fn lower_loop(l: crate::ast::parsed::LoopStmt) -> Result<Stmt, ParseFailure> {
    use crate::ast::parsed::LoopKind;
    if l.kind == LoopKind::Loop {
        return Ok(Stmt::Loop {
            init: l.init,
            cond: l.condition,
            step: l.step,
            body: l.block.body,
            repeat: false,
            label: l.label,
            is_until: false,
            is_bare_term: l.bare_term,
        });
    }
    let until = l.kind == LoopKind::RepeatUntil;
    let block = with_placeholder_params(l.block);
    let (param, collecting, body, kept) = match block.params {
        BlockParams::Topic { def: Some(def), .. }
            if def.named || def.name.starts_with('%') && collects(&def) =>
        {
            let (param, body, kept) = super::loop_bind::repeat_call(vec![*def], block.body);
            (param, false, body, kept)
        }
        BlockParams::List(defs)
            if defs.len() > 1 || super::loop_bind::takes_no_positional(&defs) =>
        {
            let (param, body, kept) = super::loop_bind::repeat_call(defs, block.body);
            (param, false, body, kept)
        }
        BlockParams::Topic { name, def } => {
            let def = def.map(|def| *def);
            let collecting = def.as_ref().is_some_and(collects);
            let (param, body, kept) = super::loop_bind::repeat_pointy_body(name, def, block.body);
            (param, collecting, body, kept)
        }
        _ => (None, false, block.body, None),
    };
    let (init, step) = super::loop_bind::repeat_param_clause(param, collecting);
    let cond = l.condition.map(|cond| {
        if until {
            cond.negated_condition()
        } else {
            cond
        }
    });
    let stmt = Stmt::Loop {
        init,
        cond,
        step,
        body,
        repeat: true,
        label: l.label,
        is_until: until,
        is_bare_term: l.bare_term,
    };
    Ok(match kept {
        Some(block) => block.around(stmt),
        None => stmt,
    })
}

/// Lower a sigilless declaration. `is_value_term` says whether a bareword
/// names a declared sigilless value term: the parser asks its own scopes, the
/// RakuAST lowering the terms the unit declares.
// Cost: O(n), n = size of the initializer.
pub fn lower_sigilless(
    d: crate::ast::parsed::SigillessSource,
    is_value_term: &dyn Fn(&str) -> bool,
) -> Result<Stmt, ParseFailure> {
    use crate::ast::parsed::SigillessForm;
    let mut declaration = match d.form {
        SigillessForm::CallAssign => crate::ast::sigilless_decl::call_assign_expansion(
            d.name,
            d.expr,
            d.type_constraint,
            d.is_state,
            d.is_our,
        ),
        SigillessForm::Assign | SigillessForm::Bind => {
            super::sigilless_lower::build_sigilless_bind_stmt(
                d.name,
                d.expr,
                d.type_constraint,
                d.is_state,
                d.is_our,
                is_value_term,
            )
        }
    };
    // The one declaration, in the group that makes it a term.
    let decl = match &mut declaration {
        Stmt::TermDeclGroup(stmts) | Stmt::BindGroup(stmts) => stmts.first_mut(),
        single => Some(single),
    };
    if let Some(Stmt::VarDecl { marks, .. }) = decl {
        marks.declared_at = d.declared_at;
    }
    Ok(declaration)
}
