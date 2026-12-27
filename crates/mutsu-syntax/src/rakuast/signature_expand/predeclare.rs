//! The predeclared targets of an assigning signature declaration
//! (`my ($a, @b) = RHS`).
//!
//! In a signature declaration the new variables are already in scope on the
//! right-hand side and hold their defaults (`my $x = 5; { my ($x, $y) = $x, 2 }`
//! reads the new `$x`, i.e. `(Any)`), so the plain targets are declared before
//! the RHS runs. The element step then *assigns* into those containers rather
//! than declaring the targets again: a closure the RHS builds (`my ($a, $c) =
//! 5, { $a }`) captured the predeclared container, and a second declaration
//! would give the name a fresh one the closure never sees (#18414). This is
//! the same shape the BEGIN-prologue split (`runtime::begin_prologue::
//! destructure`) gives the whole expansion.

use crate::ast::var_marks::{DeclSite, VarMarks};
use crate::ast::{AssignOp, Expr, SignatureDecl, Stmt};

/// A target declared ahead of the RHS.
pub(super) struct Predeclared {
    name: String,
    type_constraint: Option<String>,
    /// Whether the type is written with the target, not ahead of the group.
    own_type: bool,
}

/// The targets [`predeclarations`] declares ahead of the RHS: plain,
/// unconstrained `my` targets of an assignment or a bind
/// (`my ($a, $b) := (1, { $a })`, #23615). A nameless `$` is not among them:
/// nothing can read it, and all of them have one name, so a second one would
/// be stored in the first one's container and checked against its type.
// Cost: O(v * c), v = targets of the declaration, c = types it captures.
pub(super) fn predeclared_names(decl: &SignatureDecl) -> Vec<Predeclared> {
    let marked = decl.group_traits.is_dynamic || decl.group_traits.is_export;
    if decl.is_state || decl.is_our || marked {
        return Vec::new();
    }
    let captured = super::captures::captured_names(decl);
    decl.vars
        .iter()
        .filter(|dvar| {
            dvar.literal_value.is_none()
                && !dvar.sigilless
                && dvar.where_constraint.is_none()
                && dvar.container_default.is_none()
                && dvar.complaint.is_none()
                && !dvar.is_slurpy
                && !crate::ast::is_anonymous_param_name(&dvar.name)
        })
        .map(|dvar| Predeclared {
            name: dvar.name.clone(),
            own_type: dvar.per_var_type_constraint.is_some(),
            type_constraint: dvar
                .per_var_type_constraint
                .clone()
                .or_else(|| decl.type_constraint.clone()),
        })
        // A typed container keeps its one declaration: its element type is
        // checked by the store that declares it.
        // A `:D` type has no default to declare the variable with, and a type
        // the signature captures (`my (::T $x, T $y)`) is known once it bound.
        .filter(|target| match &target.type_constraint {
            Some(ty) => {
                !target.name.starts_with(['@', '%', '&'])
                    && !ty.contains(":D")
                    && !names_any_of(ty, &captured)
            }
            None => true,
        })
        .collect()
}

/// Whether the type `ty` names one of `captured`, itself or in its arguments.
// Cost: O(|ty| * c), c = captured types.
fn names_any_of(ty: &str, captured: &[String]) -> bool {
    !captured.is_empty()
        && ty
            .split(|c: char| !(c.is_alphanumeric() || matches!(c, '_' | '-' | '\'')))
            .any(|word| captured.iter().any(|name| name == word))
}

/// The default-initialized declarations of `names`, run before the RHS, for
/// the group written at `declared_at`.
// Cost: O(v), v = names.
pub(super) fn predeclarations(
    targets: &[Predeclared],
    declared_at: DeclSite,
) -> impl Iterator<Item = Stmt> + '_ {
    targets.iter().map(move |target| {
        let name = &target.name;
        let expr = if name.starts_with('@') {
            Expr::ArrayLiteral(Vec::new())
        } else if name.starts_with('%') {
            Expr::Hash(Vec::new(), crate::ast::HashSpelling::Composer)
        } else if name.starts_with('&') {
            Expr::BareWord("Callable".to_string())
        } else {
            super::native_type_default(&target.type_constraint)
        };
        Stmt::VarDecl {
            marks: VarMarks {
                declared_at,
                signature_element: true,
                type_in_signature: target.own_type,
                ..Default::default()
            },
            anonymous: false,
            name: name.clone(),
            expr,
            type_constraint: target.type_constraint.clone(),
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
        }
    })
}

/// The element step of a predeclared target: `decl` (a plain re-declaration
/// of the target from its staged element) turned into an assignment into the
/// predeclared container. A declaration that carries more than the value (a
/// group `is default` trait) is kept as is.
// Cost: O(v), v = predeclared names.
pub(super) fn assign_into_predeclared(decl: Stmt, predeclared: &[Predeclared]) -> Stmt {
    match decl {
        Stmt::VarDecl {
            name,
            expr,
            bind: None,
            where_constraint: None,
            custom_traits,
            ..
        } if custom_traits.is_empty() && declares(predeclared, &name) => Stmt::Assign {
            name,
            expr,
            op: AssignOp::Assign,
            target_is_sigilless: false,
        },
        other => other,
    }
}

/// The element step of a target that binds its element: `decl` (a declaration
/// of the target) turned into a bind of the predeclared variable, or marked as
/// a bound declaration when the target is not predeclared.
// Cost: O(v), v = predeclared names.
pub(super) fn bind_predeclared(decl: Stmt, predeclared: &[Predeclared]) -> Stmt {
    match decl {
        Stmt::VarDecl { name, expr, .. } if declares(predeclared, &name) => Stmt::Assign {
            name,
            expr,
            op: AssignOp::Bind,
            target_is_sigilless: false,
        },
        other => crate::ast::var_marks::bound_decl_group(other),
    }
}

// Cost: O(v), v = predeclared targets.
fn declares(predeclared: &[Predeclared], name: &str) -> bool {
    predeclared.iter().any(|target| target.name == name)
}
