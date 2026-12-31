//! The code a signature's expressions compile to is kept in the parameters,
//! which every copy of the declaration shares. A compile of a routine apart
//! from the scopes around it (the prepass of the packages' routines, the
//! analysis of a type body's) works on parameters with slots of their own.

use crate::ast::{ParamDef, Stmt};
use crate::ast_visit::{Visit, VisitMut, walk_param, walk_param_mut};

/// Give `param_defs`, a copy of a routine's parameters, compiled code of their
/// own instead of the slots shared with the original.
// Cost: O(p), p = parameters, nested ones included.
fn drop_signature_code(param_defs: &mut [ParamDef]) {
    for pd in param_defs {
        pd.code = Default::default();
        if let Some(nested) = pd.sub_signature.as_mut() {
            drop_signature_code(nested);
        }
        if let Some((nested, _)) = pd.code_signature.as_mut() {
            drop_signature_code(nested);
        }
    }
}

/// A copy of `body` whose parameters have slots of their own, or `None` when no
/// signature in it has an expression to compile.
// Cost: O(n), n = nodes of the body; no copy for `None`.
pub fn body_with_own_signature_code(body: &[Stmt]) -> Option<Vec<Stmt>> {
    let mut found = HasSignatureCode(false);
    for stmt in body {
        found.visit_stmt(stmt);
    }
    if !found.0 {
        return None;
    }
    let mut own = body.to_vec();
    for stmt in &mut own {
        DropSignatureCode.visit_stmt_mut(stmt);
    }
    Some(own)
}

/// A copy of `stmt` whose parameters have slots of their own.
// Cost: O(n), n = nodes of the statement.
pub fn stmt_with_own_signature_code(stmt: &Stmt) -> Stmt {
    let mut own = stmt.clone();
    DropSignatureCode.visit_stmt_mut(&mut own);
    own
}

struct HasSignatureCode(bool);

impl<'ast> Visit<'ast> for HasSignatureCode {
    fn visit_param(&mut self, param: &'ast ParamDef) {
        self.0 |= param.default.is_some() || param.where_constraint.is_some();
        walk_param(self, param);
    }
}

struct DropSignatureCode;

impl VisitMut for DropSignatureCode {
    fn visit_param_mut(&mut self, param: &mut ParamDef) {
        drop_signature_code(std::slice::from_mut(param));
        walk_param_mut(self, param);
    }
}

/// A copy of `param_defs` with compiled code of their own.
// Cost: O(p), p = parameters, nested ones included.
pub fn params_with_own_signature_code(param_defs: &[ParamDef]) -> Vec<ParamDef> {
    let mut own = param_defs.to_vec();
    drop_signature_code(&mut own);
    own
}
