//! A `for` loop parameter's `where` post-constraint (`for %h.kv -> $k, Int
//! $v where -127 .. 127 { ... }`, Imlib2).
//!
//! The loop binds its parameters itself (the VM for a single one, the
//! compiled bind prefix for several), and neither path evaluates a `where`.
//! Each constrained parameter is checked by re-binding its value to a one-
//! parameter pointy block carrying the constraint, so the check, its
//! smartmatch semantics and its `X::TypeCheck::Binding::Parameter` are the
//! signature binder's own.

use super::*;

impl Compiler {
    /// Append to `bind_stmts` one check per loop parameter that carries a
    /// `where` constraint, run after the parameters are bound.
    // Cost: O(p), p = loop parameters.
    pub(super) fn push_for_param_where_checks(
        param: &Option<String>,
        param_def: &Option<crate::ast::ParamDef>,
        params: &[String],
        params_def: &[crate::ast::ParamDef],
        bind_stmts: &mut Vec<Stmt>,
    ) {
        let single = param.as_ref().zip(param_def.as_ref());
        let multi = params.iter().zip(params_def.iter());
        for (name, def) in single.into_iter().chain(multi) {
            if def.where_constraint.is_some() {
                bind_stmts.push(Self::for_param_where_check(name, def));
            }
        }
    }

    /// `(-> <param> where <constraint> { })(<param>)` for the loop parameter
    /// `name`: only the constraint (and the type it refines) is kept, so the
    /// call binds nothing else and runs no default or trait.
    fn for_param_where_check(name: &str, def: &crate::ast::ParamDef) -> Stmt {
        let check_def = crate::ast::ParamDef {
            type_constraint: def.type_constraint.clone(),
            where_constraint: def.where_constraint.clone(),
            sigilless: def.sigilless,
            block_param: true,
            ..crate::ast::ParamDef::blank(def.name.clone())
        };
        let arg = match name.as_bytes().first() {
            Some(b'@') => Expr::ArrayVar(name[1..].to_string()),
            Some(b'%') => Expr::HashVar(name[1..].to_string()),
            _ => Expr::Var(name.to_string()),
        };
        Stmt::Expr(Expr::CallOn {
            target: Box::new(Expr::AnonSubParams {
                params: vec![name.to_string()],
                param_defs: vec![check_def],
                return_type: None,
                body: Vec::new(),
                is_rw: false,
                is_raw: false,
                custom_traits: Default::default(),
                is_whatever_code: false,
                declarator: crate::ast::RoutineDeclarator::Block,
            }),
            args: vec![arg],
        })
    }
}

/// The `$` parts of `param`'s sub-signature that capture a type (`-> (::T $a)`),
/// with the name each captures.
// Cost: O(p), p = the parts at any depth.
pub(super) fn part_captures(param: &crate::ast::ParamDef) -> Vec<(&str, &str)> {
    let mut found = Vec::new();
    for part in param.sub_signature.iter().flatten() {
        if let Some(captured) = &part.type_capture
            && !part.name.starts_with(['@', '%', '&'])
        {
            found.push((part.name.as_str(), captured.as_str()));
        }
        found.extend(part_captures(part));
    }
    found
}
