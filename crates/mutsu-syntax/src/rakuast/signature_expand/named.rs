//! A declarator list bound as a signature (`my (:$a, *@r) := \(…)`): the
//! right-hand side is an argument list, which the routine binder takes apart.

use super::predeclare;
use crate::ast::var_marks::TermMark;
use crate::ast::{Expr, ParamDef, ParamTrait, SignatureDecl, SignatureVar, Stmt, signature_bind};

/// Whether a bind of `decl` goes through the routine binder: always, except
/// for a declaration that carries more than a parameter can (a variable trait,
/// `our`, `state`) or whose groups were flattened into its variables.
// Cost: O(v), v = declared variables.
pub(super) fn needs_binder(decl: &SignatureDecl) -> bool {
    decl.params.is_some()
        || decl
            .vars
            .iter()
            .any(|var| var.is_named || (var.is_slurpy && var.name.starts_with('%')))
        || !(decl.has_nested_group
            || decl.is_our
            || decl.is_state
            || decl.group_default.is_some()
            || decl
                .vars
                .iter()
                .any(|var| var.container_default.is_some() || var.complaint.is_some()))
}

/// Bind `rhs` to the signature `decl` writes, and declare each of its variables
/// bound to what its parameter bound to. Parsing and RakuAST lowering share
/// this implementation.
// Cost: O(n), n = declaration nodes and parameters.
pub(super) fn expand(decl: &SignatureDecl, rhs: Expr) -> Vec<Stmt> {
    let mut params = super::binding_result::param_defs(decl);
    if let Some(ty) = &decl.type_constraint {
        for param in &mut params {
            param.type_constraint.get_or_insert_with(|| ty.clone());
        }
    }
    // An untyped parameter of a declared signature is a `Mu`, not a routine's
    // `Any`: what an absent argument leaves behind shows it.
    for param in &mut params {
        if !param.sigilless
            && !param.slurpy
            && param.sub_signature.is_none()
            && !param.name.starts_with(['@', '%', '&'])
        {
            param
                .type_constraint
                .get_or_insert_with(|| "Mu".to_string());
        }
    }
    let writable = writable_names(&params);
    let captured = super::captures::captured_names(decl);
    let names: Vec<String> = decl
        .vars
        .iter()
        .map(storage_name)
        .chain(captured.iter().cloned())
        .collect();
    let signature = crate::parser::signature_literal_expr(params, None);
    // The variables are declared before the right-hand side runs, which already
    // sees them.
    let predeclared = predeclare::predeclared_names(decl);
    let mut stmts: Vec<Stmt> =
        predeclare::predeclarations(&predeclared, decl.declared_at).collect();
    let (staged, bound) = signature_bind::bind_to_temporary(signature, &names, rhs);
    stmts.extend(staged);
    stmts.extend(captured.iter().map(|name| {
        super::captures::bound_capture(name, signature_bind::bound_value(&bound, name))
    }));
    for var in &decl.vars {
        let is_scalar = !var.sigilless && !var.name.starts_with(['@', '%', '&']);
        let declared = Stmt::VarDecl {
            marks: crate::ast::var_marks::VarMarks {
                sigilless_decl: var.sigilless,
                signature_element: true,
                declared_at: decl.declared_at,
                term: if var.sigilless {
                    TermMark::Bound
                } else {
                    TermMark::No
                },
                ..Default::default()
            },
            anonymous: false,
            name: var.name.clone(),
            expr: signature_bind::bound_value(&bound, &storage_name(var)),
            // The binder has checked the type.
            type_constraint: None,
            is_state: decl.is_state,
            is_our: decl.is_our,
            is_dynamic: decl.group_traits.is_dynamic,
            is_export: decl.group_traits.is_export,
            export_tags: decl.group_traits.export_tags.clone(),
            custom_traits: decl.group_traits.custom.clone(),
            has_initializer: false,
            constant: None,
            bind: is_scalar.then_some(crate::ast::bind_decl::BindKind::Scalar),
            where_constraint: None,
        };
        stmts.push(predeclare::bind_predeclared(declared, &predeclared));
        let binds_container = matches!(
            var.param_trait,
            Some(ParamTrait::Rw | ParamTrait::Raw | ParamTrait::Copy)
        ) || writable.contains(&var.name);
        if is_scalar && !binds_container {
            stmts.push(Stmt::MarkReadonly(
                var.name.clone(),
                crate::ast::ReadonlyKind::Alias,
            ));
        }
    }
    stmts
}

/// The key the binder stores `var` under ([`ParamDef::storage_name`]).
// Cost: O(|name|).
fn storage_name(var: &SignatureVar) -> String {
    if var.sigilless {
        crate::term_names::term_key(&var.name)
    } else {
        var.name.clone()
    }
}

/// The scalars among `params`, at any depth, that may be assigned: they bind the
/// argument's container or a copy.
// Cost: O(p), p = parameters at every depth.
fn writable_names(params: &[ParamDef]) -> Vec<String> {
    let mut names = Vec::new();
    let mut pending: Vec<&ParamDef> = params.iter().collect();
    while let Some(param) = pending.pop() {
        if param
            .traits
            .iter()
            .any(|t| matches!(t.as_str(), "rw" | "raw" | "copy"))
        {
            names.push(param.name.clone());
        }
        pending.extend(param.sub_signature.iter().flatten());
        pending.extend(param.outer_sub_signature.iter().flatten());
    }
    names
}
