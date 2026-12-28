//! The parts of a type declaration a lifted BEGIN can safely repeat.

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{VisitMut, walk_stmt_mut};

/// Whether the type `decl`, declared in code, gets a shell in its package
/// (`crate::compiler::nested_type_decls`) that is all a BEGIN needs of it.
// Cost: O(1).
pub(super) fn has_full_shell(decl: &Stmt) -> bool {
    match decl {
        Stmt::ClassDecl {
            is_lexical, marks, ..
        }
        | Stmt::RoleDecl {
            is_lexical, marks, ..
        } => !*is_lexical && !marks.anon,
        // The shell of a subset has no `where` clause.
        Stmt::SubsetDecl {
            is_my, predicate, ..
        } => !*is_my && predicate.is_none(),
        _ => false,
    }
}

/// Whether `decl` declares a named type in full, and nothing else runs a copy
/// of it ahead of its scope: a type of its scope, or a class or role of a
/// package, whose shell the copy replaces.
// Cost: O(1).
pub(super) fn can_be_early(decl: &Stmt) -> bool {
    match decl {
        Stmt::ClassDecl {
            name_expr: None,
            is_unit: false,
            marks,
            body,
            // An exported one has a copy ahead of its scope already
            // (`begin_prologue::nested_exports`), and so has such an enum.
            export_tags: None,
            ..
        }
        | Stmt::RoleDecl { marks, body, .. } => {
            !marks.anon && !crate::compiler::Compiler::is_stub_class_body(body)
        }
        Stmt::SubsetDecl { name, is_my, .. }
        | Stmt::EnumDecl {
            name,
            is_my,
            is_export: false,
            ..
        } => *is_my && !name.as_str().is_empty(),
        _ => false,
    }
}

/// `decl` without its traits.
// Cost: O(n), n = size of `decl`.
pub(super) fn without_traits(decl: &Stmt) -> Stmt {
    let mut plain = decl.clone();
    if let Stmt::ClassDecl { custom_traits, .. }
    | Stmt::RoleDecl { custom_traits, .. }
    | Stmt::SubsetDecl { custom_traits, .. }
    | Stmt::EnumDecl { custom_traits, .. } = &mut plain
    {
        custom_traits.clear();
    }
    plain
}

/// The names a type or package declaration installs, or `None` when they are
/// not known statically (`class ::($name)`, a `unit` declarator).
pub(in crate::runtime::begin_prologue::nested) fn declared_names(decl: &Stmt) -> Option<Vec<String>> {
    let name = match decl {
        Stmt::ClassDecl {
            name,
            name_expr: None,
            is_unit: false,
            ..
        }
        | Stmt::RoleDecl { name, .. }
        | Stmt::SubsetDecl { name, .. }
        | Stmt::Package {
            name,
            is_unit: false,
            ..
        } => name,
        Stmt::EnumDecl { name, variants, .. } => {
            let mut names = vec![name.resolve()];
            names.extend(variants.iter().map(|(key, _)| key.clone()));
            return Some(names);
        }
        _ => return None,
    };
    Some(vec![
        name.resolve().trim_start_matches("GLOBAL::").to_string(),
    ])
}

/// Whether running `decl` once more, in the prologue, is unobservable: it only
/// declares, and runs no code of its own while doing so.
// ast-walkers: allow -- classifies the members of a type body; must not enter method bodies
pub(super) fn is_pure_declaration(decl: &Stmt) -> bool {
    match decl {
        Stmt::ClassDecl {
            body,
            custom_traits,
            ..
        }
        | Stmt::RoleDecl {
            body,
            custom_traits,
            ..
        } => !has_user_trait(custom_traits) && body.iter().all(is_pure_member),
        Stmt::Package { body, .. } => body.iter().all(is_pure_member),
        // A `where` predicate is a closure, run only by a type check.
        Stmt::SubsetDecl { .. } => true,
        Stmt::EnumDecl { variants, .. } => variants
            .iter()
            .all(|(_, value)| value.as_ref().is_none_or(|v| matches!(v, Expr::Literal(_)))),
        _ => false,
    }
}

/// What the prologue repeats for `decl`: the declaration itself when running
/// it once more is unobservable (a role's body runs only when it is composed),
/// otherwise (a class whose body runs code) its
/// declaration-only shell. The shell registers the same lexical type as the
/// in-place declaration (they share a `decl_id`, hence a storage name), which
/// later runs the body for real (#10471). `None` when neither is possible.
// Cost: O(n), n = size of the declaration's body.
pub(super) fn declaration_copy(decl: &Stmt) -> Option<Stmt> {
    if is_pure_declaration(decl) {
        return Some(decl.clone());
    }
    // A role's body runs when the role is composed, not when it is declared,
    // so declaring it once more runs none of it.
    if let Stmt::RoleDecl { custom_traits, .. } = decl {
        return (!has_user_trait(custom_traits)).then(|| decl.clone());
    }
    if !matches!(decl, Stmt::ClassDecl { .. }) {
        return None;
    }
    let mut shell = decl.clone();
    let mut shelling = Shelling { possible: true };
    shelling.visit_stmt_mut(&mut shell);
    shelling.possible.then_some(shell)
}

/// Reduces a class declaration to its declaration-only shell
/// ([`declaration_copy`]): the run-time statements of its body are dropped,
/// and a nested class is reduced the same way. A nested role is kept whole (its
/// body runs only when it is composed). The shell is not `possible` when a
/// class has a user trait or a nested type that can be neither.
struct Shelling {
    possible: bool,
}

impl VisitMut for Shelling {
    // Cost: O(n), n = size of the declaration's body.
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        let Stmt::ClassDecl {
            body,
            custom_traits,
            ..
        } = stmt
        else {
            return;
        };
        if has_user_trait(custom_traits) {
            self.possible = false;
            return;
        }
        body.retain(|member| {
            if is_pure_member(member) {
                return true;
            }
            match member {
                Stmt::ClassDecl { .. } => true,
                Stmt::RoleDecl { custom_traits, .. } => {
                    self.possible &= !has_user_trait(custom_traits);
                    true
                }
                // Any other nested type that runs code is not shelled: the
                // scope is left to the in-place handling.
                _ if declared_names(member).is_some() => {
                    self.possible = false;
                    true
                }
                // A run-time statement of the body runs in place.
                _ => false,
            }
        });
        // Reduce the nested classes the same way.
        walk_stmt_mut(self, stmt);
    }

    /// An expression of a kept member (an attribute default, a trait
    /// argument) is kept as written.
    fn visit_expr_mut(&mut self, _expr: &mut Expr) {}
}

/// A trait a user declared (`is foo`), which runs a `trait_mod` when the
/// declaration is composed. The parser's own markers start with `__`.
pub(super) fn has_user_trait(traits: &[(String, Option<Expr>)]) -> bool {
    traits.iter().any(|(t, _)| !t.starts_with("__"))
}

/// A member of a type or package body that only declares.
// ast-walkers: allow -- classifies the members of a type body; must not enter method bodies
fn is_pure_member(stmt: &Stmt) -> bool {
    match stmt {
        // A `use trace` hook prints; it declares nothing and runs no user code.
        Stmt::SetLine(..)
        | Stmt::Trace { .. }
        | Stmt::DoesDecl { .. }
        | Stmt::TrustsDecl { .. }
        | Stmt::TokenDecl { .. }
        | Stmt::RuleDecl { .. }
        | Stmt::ProtoToken { .. } => true,
        // An attribute's default is a thunk, run by `.new`; a class-level
        // `has my $x = ...` / `has our $x = ...` runs its initializer at once.
        Stmt::HasDecl {
            default,
            is_my,
            is_our,
            ..
        } => default.is_none() || !(*is_my || *is_our),
        Stmt::MethodDecl { custom_traits, .. } | Stmt::SubDecl { custom_traits, .. } => {
            !has_user_trait(custom_traits)
        }
        crate::ast::sequence!(inner) => inner.iter().all(is_pure_member),
        // The written-traits record (`ast::routine_trait`) is no code at all.
        stmt if stmt.is_routine_traits() => true,
        other => declared_names(other).is_some() && is_pure_declaration(other),
    }
}
