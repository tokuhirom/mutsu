//! The types a declaration captures (`my (::T $x) := (5,)`, `my ::T $x`): each
//! is a term of the scope that holds a type object.

use crate::ast::var_marks::{TermMark, VarMarks};
use crate::ast::{Expr, ParamDef, SignatureDecl, Stmt};

/// The type of a capture that nothing was bound to.
const UNBOUND: &str = "NQPMu";

/// The names `decl` captures types under, at any depth.
// Cost: O(p), p = parameters at every depth.
pub fn captured_names(decl: &SignatureDecl) -> Vec<String> {
    let mut names = Vec::new();
    let mut pending: Vec<&ParamDef> = decl.params.iter().flatten().collect();
    while let Some(param) = pending.pop() {
        names.extend(param.type_capture.clone());
        pending.extend(param.sub_signature.iter().flatten());
        pending.extend(param.outer_sub_signature.iter().flatten());
    }
    names
}

/// The declaration of the captured type `name` as the type object `value`.
// Cost: O(|name|).
pub(super) fn bound_capture(name: &str, value: Expr) -> Stmt {
    crate::ast::var_marks::bound_decl_group(Stmt::VarDecl {
        marks: VarMarks {
            sigilless_decl: true,
            term: TermMark::Bound,
            ..Default::default()
        },
        anonymous: false,
        name: name.to_string(),
        expr: value,
        // The scans of declared types know a capture by this spelling.
        type_constraint: Some(format!("::{name}")),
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
    })
}

/// The declaration of the captured type `name` where no value gives it one.
// Cost: O(|name|).
pub fn unbound_capture(name: &str) -> Stmt {
    let unbound = crate::ast::Literal::package(crate::symbol::Symbol::intern(UNBOUND));
    bound_capture(name, Expr::Literal(unbound))
}

/// [`unbound_capture`] for every type `decl` captures.
// Cost: O(p), p = parameters at every depth.
pub(super) fn unbound_captures(decl: &SignatureDecl) -> impl Iterator<Item = Stmt> {
    captured_names(decl)
        .into_iter()
        .map(|name| unbound_capture(&name))
}
