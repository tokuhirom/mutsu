//! `my $x will begin { ... }`: a declaration with `will PHASE` traits.
//!
//! The parser expands each trait into a phaser after the declaration whose body
//! runs the written block with `$_` bound to the container
//! (`parser::wrap_with_will_phasers`). Rakudo's tree keeps them as the
//! declaration's `Trait::Will(phase => "begin", block => Block)` entries
//! (measured on 2026.09); the parser keeps them that way (`ParsedStmt::WillDecl`).

use super::{PhaserKind, Stmt};

/// The lowered `will` declaration: `decl` followed by its trait phasers, in
/// source order. The one producer of [`Stmt::WillGroup`], so its readers below
/// can rely on the layout (ADR-21128).
// Cost: O(1).
pub(crate) fn group(decl: Stmt, phasers: Vec<Stmt>) -> Stmt {
    debug_assert!(phasers.iter().all(|s| matches!(s, Stmt::Phaser { .. })));
    let mut stmts = Vec::with_capacity(phasers.len() + 1);
    stmts.push(decl);
    stmts.extend(phasers);
    Stmt::WillGroup(stmts)
}

/// Whether `group`, a [`Stmt::WillGroup`]'s statements, declares a variable
/// (`my $x`, not an attribute) with a `begin` trait. Its `begin` phaser is a
/// BEGIN-time effect.
// Cost: O(s), s = statements.
pub(crate) fn has_begin(group: &[Stmt]) -> bool {
    matches!(group.first(), Some(Stmt::VarDecl { .. }))
        && group[1..].iter().any(|s| {
            matches!(
                s,
                Stmt::Phaser {
                    kind: PhaserKind::Begin,
                    ..
                }
            )
        })
}

/// Whether `stmt` is a `will` trait's exit phaser (`leave`, `keep`, `undo`),
/// which runs when the enclosing block exits.
// Cost: O(1).
fn is_exit(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::Phaser {
            kind: PhaserKind::Leave | PhaserKind::Keep | PhaserKind::Undo,
            ..
        }
    )
}

/// Whether `group`, a [`Stmt::WillGroup`]'s statements, declares a variable
/// with an exit trait (`will leave`, `will keep`, `will undo`).
// Cost: O(s), s = statements.
pub(crate) fn has_exit(group: &[Stmt]) -> bool {
    matches!(group.first(), Some(Stmt::VarDecl { .. })) && group[1..].iter().any(is_exit)
}

/// `group`, a [`Stmt::WillGroup`]'s statements, split into its exit phasers
/// and the rest (the declaration and the other phasers), each in source order.
// Cost: O(s), s = statements.
pub(crate) fn partition_exits(group: Vec<Stmt>) -> (Vec<Stmt>, Vec<Stmt>) {
    group.into_iter().partition(is_exit)
}

/// The `will` spelling of a phaser kind (`begin`, `leave`, ...).
// Cost: O(1).
pub(crate) fn phase_name(kind: &PhaserKind) -> &'static str {
    match kind {
        PhaserKind::Begin => "begin",
        PhaserKind::Check => "check",
        PhaserKind::Init => "init",
        PhaserKind::End => "end",
        PhaserKind::Enter => "enter",
        PhaserKind::Leave => "leave",
        PhaserKind::Keep => "keep",
        PhaserKind::Undo => "undo",
        PhaserKind::First => "first",
        PhaserKind::Next => "next",
        PhaserKind::Last => "last",
        PhaserKind::Pre => "pre",
        PhaserKind::Post => "post",
        PhaserKind::Quit => "quit",
        PhaserKind::Close => "close",
    }
}

/// The phaser kind a `will NAME` trait names, if it is one.
// Cost: O(1).
pub(crate) fn phase_kind(name: &str) -> Option<PhaserKind> {
    Some(match name {
        "begin" => PhaserKind::Begin,
        "check" => PhaserKind::Check,
        "init" => PhaserKind::Init,
        "end" => PhaserKind::End,
        "enter" => PhaserKind::Enter,
        "leave" => PhaserKind::Leave,
        "keep" => PhaserKind::Keep,
        "undo" => PhaserKind::Undo,
        "first" => PhaserKind::First,
        "next" => PhaserKind::Next,
        "last" => PhaserKind::Last,
        "pre" => PhaserKind::Pre,
        "post" => PhaserKind::Post,
        "quit" => PhaserKind::Quit,
        "close" => PhaserKind::Close,
        _ => return None,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::Expr;

    fn phaser(kind: PhaserKind) -> Stmt {
        Stmt::Phaser {
            spans: Default::default(),
            kind,
            body: Vec::new(),
            condition: None,
            end_index: None,
            bare: false,
            scope: 0,
        }
    }

    #[test]
    fn a_will_begin_group_is_recognised_by_its_reader() {
        let decl = crate::param_destructure::decl_stmt(
            "x".to_string(),
            Expr::Literal(crate::ast::Literal::from(crate::value::Value::NIL)),
        );
        let begins = |stmt: Stmt| match stmt {
            Stmt::WillGroup(stmts) => has_begin(&stmts),
            _ => panic!("var_will::group builds a Stmt::WillGroup"),
        };
        assert!(begins(group(decl.clone(), vec![phaser(PhaserKind::Begin)])));
        assert!(begins(group(
            decl.clone(),
            vec![phaser(PhaserKind::Leave), phaser(PhaserKind::Begin)]
        )));
        assert!(!begins(group(
            decl.clone(),
            vec![phaser(PhaserKind::Leave)]
        )));
        // An attribute's `will` traits are not a BEGIN-time effect.
        assert!(!begins(group(
            Stmt::Block(Vec::new()),
            vec![phaser(PhaserKind::Begin)]
        )));
    }
}
