//! The argument of a variable's `is default(EXPR)` is a compile-time value
//! (#23988): `my $a is default(C)` means `my $a is default(BEGIN C)`. So every
//! entry of the scope shares one default, a variable it reads has no run-time
//! value yet, and a scope can declare the variable ahead of its `ENTER`
//! phasers.
//!
//! An argument that names what a `BEGIN` cannot reach here stays as written
//! and is evaluated where the declaration runs: the type parameters and type
//! captures of an open signature, `::?CLASS` in a role, a class that is not
//! composed yet, a sigilless variable, `self`, an attribute, and, in a routine
//! of a `module` or of a class declared in a block, what is no core name.

use super::{Expr, ParamDef, PhaserKind, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt};

/// What no `BEGIN` can read where the walk is.
pub(super) enum Unreachable {
    /// The name, and what it qualifies.
    Name(String),
    /// Every word and routine that is not a core one.
    Words,
}

/// Make each `is default(EXPR)` of `traits` a `BEGIN` value. `unreachable` are
/// the names no `BEGIN` standing here can read.
// Cost: O(n * u), n = size of the arguments, u = `unreachable`.
pub(super) fn wrap(traits: &mut [(String, Option<Expr>)], unreachable: &[Unreachable]) {
    for (name, value) in traits {
        if let Some(value) = value
            && name == "default"
            && needs_begin(value)
            && !names_unreachable(value, unreachable)
        {
            let written = std::mem::replace(value, Expr::Literal(super::Literal::NIL));
            // The value a variable has now, not its container, which the run
            // assigns.
            let written = match written {
                variable @ Expr::Var(_) => Expr::ZenSlice(Box::new(variable)),
                written => written,
            };
            *value = Expr::PhaserExpr {
                kind: PhaserKind::Begin,
                body: vec![Stmt::Expr(written)],
            };
        }
    }
}

/// Whether `value` may differ between two evaluations: not a literal, a core
/// type or a `BEGIN` already.
// Cost: O(1).
fn needs_begin(value: &Expr) -> bool {
    match value {
        Expr::PhaserExpr {
            kind: PhaserKind::Begin,
            ..
        } => false,
        Expr::BareWord(name) => !is_core_type(name),
        value => value.constant_literal().is_none(),
    }
}

/// The names the declaration `stmt` puts out of a `BEGIN`'s reach in its own
/// body: the package it is composing and its type parameters. `nested` says that
/// it stands in a block, whose `BEGIN`s do not enter the package.
// Cost: O(p), p = type parameters.
pub(super) fn opened_by(stmt: &Stmt, nested: bool, unreachable: &mut Vec<Unreachable>) {
    if nested && matches!(stmt, Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. }) {
        unreachable.push(Unreachable::Words);
    }
    match stmt {
        Stmt::ClassDecl { name, .. } => unreachable.push(Unreachable::Name(name.resolve())),
        Stmt::Package { .. } => unreachable.push(Unreachable::Words),
        Stmt::RoleDecl {
            name, type_params, ..
        } => {
            let of_role = ["::?CLASS", "::?ROLE", "?CLASS", "?ROLE"].map(String::from);
            unreachable.extend(
                [name.resolve()]
                    .into_iter()
                    .chain(type_params.iter().cloned())
                    .chain(of_role)
                    .map(Unreachable::Name),
            );
        }
        _ => {}
    }
}

/// The names the parameter `param` puts out of a `BEGIN`'s reach.
// Cost: O(1).
pub(super) fn opened_by_param(param: &ParamDef, unreachable: &mut Vec<Unreachable>) {
    unreachable.extend(param.type_capture.clone().map(Unreachable::Name));
    if param.sigilless {
        unreachable.push(Unreachable::Name(param.name.clone()));
    }
}

// Cost: O(n * u), n = size of `value`, u = `unreachable`.
fn names_unreachable(value: &Expr, unreachable: &[Unreachable]) -> bool {
    struct Find<'a> {
        unreachable: &'a [Unreachable],
        found: bool,
    }
    impl Find<'_> {
        // Cost: O(u).
        fn check(&mut self, name: &str, is_word: bool) {
            self.found |= name == "self"
                || name.starts_with(['!', '.'])
                || self.unreachable.iter().any(|known| match known {
                    Unreachable::Name(known) => name
                        .strip_prefix(known.as_str())
                        .is_some_and(|rest| rest.is_empty() || rest.starts_with("::")),
                    Unreachable::Words => {
                        is_word
                            && !is_core_type(name)
                            && !crate::core_routine_names::is_core_routine(name)
                            && !crate::builtin_functions::is_builtin_function(name)
                            && !crate::rakuast::frontend::is_setting_term(name)
                    }
                });
        }
    }
    impl<'ast> Visit<'ast> for Find<'_> {
        fn visit_name(&mut self, name: &str, kind: NameKind) {
            let is_word = matches!(
                kind,
                NameKind::Call | NameKind::UserRoutineCall | NameKind::CodeVar
            );
            self.check(name, is_word);
        }
        fn visit_expr(&mut self, expr: &'ast Expr) {
            match expr {
                Expr::BareWord(name) => self.check(name, true),
                // A declaration in the argument belongs to the scope around it.
                Expr::DoStmt(_) => self.found = true,
                _ => {}
            }
            if !self.found {
                walk_expr(self, expr);
            }
        }
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if !self.found {
                walk_stmt(self, stmt);
            }
        }
    }
    let mut find = Find {
        unreachable,
        found: false,
    };
    find.visit_expr(value);
    find.found
}

/// Whether `name` is a type of the core setting, or `Nil`.
// Cost: O(n), n = length of `name`.
fn is_core_type(name: &str) -> bool {
    name == "Nil" || crate::known_types::is_known_type_constraint(name)
}
