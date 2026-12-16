//! The unit variables a bare parse-time `BEGIN my ...` declares (ADR-18342
//! D5).

use super::begin_at_parse::UNIT_VARS;
use crate::ast::Stmt;

/// Note the variables a bare `BEGIN my $x = EXPR` (or `my ($a, @b) = EXPR`)
/// that ran at parse time
/// declared in the unit, holding what `EXPR` gave (ADR-18342 D5), so later
/// BEGIN-time code reads it. Whether it was one.
// Cost: O(l), l = the values left.
pub(super) fn note_declared_var(
    body: &[Stmt],
    bare: bool,
    left: &[(String, crate::ast::Literal)],
) -> bool {
    if !bare {
        return false;
    }
    let names: Vec<&String> = match body {
        [Stmt::VarDecl { name, .. }] => vec![name],
        // `BEGIN my ($a, @b) = EXPR` declares each of its variables.
        [Stmt::Ast(node)]
            if matches!(
                node.as_ref(),
                crate::ast::parsed::ParsedStmt::SignatureDecl(_)
            ) =>
        {
            match node.as_ref() {
                crate::ast::parsed::ParsedStmt::SignatureDecl(decl) => {
                    decl.vars.iter().map(|var| &var.name).collect()
                }
                _ => return false,
            }
        }
        // `BEGIN EXPR` whose expression declares plain variables (#20166).
        body => match crate::ast::begin_expr_decls::expression_declared_vars(body) {
            Some(decls) => decls
                .into_iter()
                .filter_map(|decl| match decl {
                    Stmt::VarDecl { name, .. } => Some(name),
                    _ => None,
                })
                .collect(),
            None => return false,
        },
    };
    let values: Option<Vec<_>> = names
        .iter()
        .map(|name| left.iter().find(|(var, _)| var == *name))
        .collect();
    let Some(values) = values else {
        return false;
    };
    // A scalar's value is held in its unit-pad container, which a later
    // `BEGIN` that reaches it runs against and the unit adopts: a plain
    // value there would bind the variable to it, read-only.
    let decl = match body {
        [decl @ Stmt::VarDecl { .. }] => Some(decl),
        _ => None,
    };
    UNIT_VARS.with(|vars| {
        vars.borrow_mut()
            .extend(values.into_iter().map(|(name, value)| {
                let value = if name.starts_with(['@', '%', '&']) || value.is_container() {
                    value.clone()
                } else {
                    declared_scalar_cell(name, decl, value.clone()).unwrap_or_else(|| value.clone())
                };
                (name.clone(), Some(value))
            }));
    });
    true
}

/// The replay of a bare `BEGIN my ...` that ran at parse time: its
/// declaration, holding what it left (`Stmt::ran_begin_replay`), after the
/// bindings of the unit variables in `reached` to the containers it ran
/// against. The unit adopts those as it does for any other parse-time
/// `BEGIN` (ADR-20166 §2.2), so a closure the declaration holds sees the
/// variables the program writes (#20166). The statement list holds the
/// bindings as a `BEGIN` of their own (`Stmt::into_list_members`).
// Cost: O(l + r), l = the values left, r = the variables reached.
pub(super) fn declared_replay(
    begin: &Stmt,
    left: &[(String, crate::ast::Literal)],
    reached: &[(String, crate::ast::Literal)],
) -> Stmt {
    let mut replay = Stmt::ran_begin_replay(begin, left, None);
    if let Stmt::Phaser {
        body, bare: true, ..
    } = &mut replay
    {
        let binds = reached.iter().map(|(name, value)| Stmt::Assign {
            name: name.clone(),
            expr: value.clone().into_expr(),
            op: crate::ast::AssignOp::Bind,
            target_is_sigilless: false,
        });
        *body = binds.chain(body.drain(..)).collect();
    }
    replay
}

/// The variables the bare `BEGIN my ...` with `body` declares: one
/// `VarDecl`'s, or each of a signature declaration's (`my ($a, @b)`).
// Cost: O(v), v = the variables declared.
pub(super) fn declared_var_names(body: &[Stmt]) -> Vec<String> {
    match body {
        [Stmt::VarDecl { name, .. }] => vec![name.clone()],
        [Stmt::Ast(node)]
            if matches!(
                node.as_ref(),
                crate::ast::parsed::ParsedStmt::SignatureDecl(_)
            ) =>
        {
            match node.as_ref() {
                crate::ast::parsed::ParsedStmt::SignatureDecl(decl) => {
                    decl.vars.iter().map(|var| var.name.clone()).collect()
                }
                _ => Vec::new(),
            }
        }
        // `BEGIN EXPR` whose expression declares plain variables (#20166).
        body => crate::ast::begin_expr_decls::expression_declared_vars(body)
            .map(|decls| {
                decls
                    .into_iter()
                    .filter_map(crate::ast::begin_expr_decls::decl_name)
                    .map(str::to_string)
                    .collect()
            })
            .unwrap_or_default(),
    }
}

/// The unit-pad container of the scalar `name` a bare `BEGIN my $x = EXPR`
/// declared, holding `value`: constrained to its type when `decl` is a typed
/// declaration (`BEGIN my Int $x = 5`).
// Cost: O(t), t = length of the type name.
fn declared_scalar_cell(
    name: &str,
    decl: Option<&Stmt>,
    value: crate::ast::Literal,
) -> Option<crate::ast::Literal> {
    let ty = decl
        .and_then(super::begin_at_parse::begin_declared_typed_var)
        .map(|(_, ty)| ty);
    crate::ast::host_factory::scalar_cell(&crate::ast::host_factory::ScalarCell {
        shown_name: &format!("${name}"),
        constraint: ty.as_deref(),
        value,
        default: ty
            .as_deref()
            .map(|ty| crate::ast::Literal::package(crate::symbol::Symbol::intern(ty))),
    })
}

/// The variable a bare nested `BEGIN my $x = EXPR` declares in its own scope
/// (ADR-20414): the one declaration the loader runs in that shape.
// Cost: O(1).
pub(super) fn declared_names(body: &[Stmt]) -> Vec<String> {
    match body {
        [Stmt::VarDecl { name, .. }] => vec![name.clone()],
        _ => Vec::new(),
    }
}

/// Note the variable a bare nested `BEGIN my $x = EXPR` that ran at parse
/// time declared in its own scope, holding what `EXPR` gave, so a later
/// `BEGIN` of the scope reads it (ADR-20414). Whether it was one.
// Cost: O(l + v), l = the values left, v = declarations of the scope.
pub(super) fn note_scope_declared_var(
    body: &[Stmt],
    left: &[(String, crate::ast::Literal)],
) -> bool {
    let [decl @ Stmt::VarDecl { name, .. }] = body else {
        return false;
    };
    let Some((_, value)) = left.iter().find(|(var, _)| var == name) else {
        return false;
    };
    // A scalar's value is held in a container, as at the top level.
    let value = if name.starts_with(['@', '%', '&']) || value.is_container() {
        value.clone()
    } else {
        declared_scalar_cell(name, Some(decl), value.clone()).unwrap_or_else(|| value.clone())
    };
    super::begin_scope_vars::note_declaration(decl);
    super::begin_scope_vars::note_scope_left_values(&[(name.clone(), value)]);
    true
}
