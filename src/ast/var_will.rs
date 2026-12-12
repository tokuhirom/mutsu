//! `my $x will begin { ... }`: a declaration with `will PHASE` traits.
//!
//! The parser expands each trait into a phaser after the declaration whose body
//! runs the written block with `$_` bound to the container
//! (`parser::wrap_with_will_phasers`). Rakudo's tree keeps them as the
//! declaration's `Trait::Will(phase => "begin", block => Block)` entries
//! (measured on 2026.09); the parser keeps them that way (`ParsedStmt::WillDecl`).

use super::{PhaserKind, Stmt};

/// Whether `inner`, a `SyntheticBlock`'s statements, is a `will` expansion with
/// a `begin` trait: the declaration followed by its trait phasers, one of them
/// `Begin`. Its `begin` phaser is a BEGIN-time effect.
// Cost: O(s), s = statements.
pub(crate) fn is_will_begin_group(inner: &[Stmt]) -> bool {
    matches!(inner.first(), Some(Stmt::VarDecl { .. }))
        && inner
            .iter()
            .skip(1)
            .all(|s| matches!(s, Stmt::Phaser { .. }))
        && inner.iter().any(|s| {
            matches!(
                s,
                Stmt::Phaser {
                    kind: PhaserKind::Begin,
                    ..
                }
            )
        })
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
            Expr::Literal(crate::value::Value::NIL),
        );
        assert!(is_will_begin_group(&[
            decl.clone(),
            phaser(PhaserKind::Begin)
        ]));
        assert!(is_will_begin_group(&[
            decl.clone(),
            phaser(PhaserKind::Leave),
            phaser(PhaserKind::Begin)
        ]));
        assert!(!is_will_begin_group(&[
            decl.clone(),
            phaser(PhaserKind::Leave)
        ]));
        assert!(!is_will_begin_group(&[phaser(PhaserKind::Begin)]));
    }
}
