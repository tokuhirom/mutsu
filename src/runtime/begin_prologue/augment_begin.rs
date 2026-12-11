//! `augment` is a BEGIN-time declaration.
//!
//! Rakudo applies `augment class X { ... }` while it compiles the enclosing
//! code, so a statement that runs before the `augment` in source order already
//! sees the added methods and composed roles (`say "x".hi; { augment class Str
//! { method hi { ... } } }`). This pass wraps each `augment` statement of the
//! unit in a `BEGIN` block, wherever it stands; the BEGIN prologue then lifts
//! it ahead of the unit's run time like any other BEGIN, top-level or nested.
//!
//! An `augment` whose methods close over a lexical of an enclosing routine is
//! one the nested lift keeps in place, as it keeps such a BEGIN; the
//! `augment_site_id` memo already makes a site apply once, however often the
//! code around it runs.

use crate::ast::{PhaserKind, Stmt};
use crate::ast_visit::{VisitMut, walk_stmt_mut};

struct WrapAugments;

impl VisitMut for WrapAugments {
    // Cost: O(n), n = nodes of the statement.
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        match stmt {
            Stmt::AugmentClass { .. } => {
                let augment = std::mem::replace(stmt, Stmt::SetLine(0, Default::default()));
                *stmt = Stmt::Phaser {
                    kind: PhaserKind::Begin,
                    body: vec![augment],
                    condition: None,
                    end_index: None,
                    spans: None,
                    bare: false,
                    scope: 0,
                };
            }
            // Already BEGIN-time code.
            Stmt::Phaser {
                kind: PhaserKind::Begin,
                ..
            } => {}
            _ => walk_stmt_mut(self, stmt),
        }
    }
}

/// Wrap every `augment` statement of `stmts` in a `BEGIN` block.
// Cost: O(n), n = nodes of the unit.
pub(super) fn wrap_augments_in_begin(stmts: &mut [Stmt]) {
    for stmt in stmts {
        WrapAugments.visit_stmt_mut(stmt);
    }
}
