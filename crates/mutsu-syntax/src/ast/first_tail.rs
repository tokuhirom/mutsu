//! A `FIRST` phaser written as a block's last statement gives the block its
//! value on every pass, as rakudo does: `(^3).map({ FIRST ++$i })` is
//! `(1 1 1)` (#23004).
//!
//! The phaser still runs where a `FIRST` runs, at the start of the first
//! pass: it becomes the term form `(FIRST ...)` (which keeps its value, #22971)
//! bound to a hidden variable declared at the head of the body, and the
//! body's last statement reads that variable.

use super::{Expr, PhaserKind, Stmt};

/// Rewrite `stmts` when its last statement (markers aside) is a `FIRST`.
// Cost: O(n), n = number of statements.
pub fn hoist_tail_first(stmts: &mut Vec<Stmt>) {
    let Some(last) = stmts.iter().rposition(|s| !s.is_marker()) else {
        return;
    };
    if !matches!(
        &stmts[last],
        Stmt::Phaser {
            kind: PhaserKind::First,
            ..
        }
    ) {
        return;
    }
    static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let id = NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let name = format!("__mutsu_first_tail_{id}");
    let phaser = std::mem::replace(&mut stmts[last], Stmt::Expr(Expr::Var(name.clone())));
    stmts.insert(
        0,
        Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name,
            expr: Expr::DoStmt(Box::new(phaser)),
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: true,
            constant: None,
            bind: None,
            where_constraint: None,
        },
    );
}

/// [`hoist_tail_first`] for every block body below the unit's top-level
/// `stmts` (the top level itself has no value to give).
// Cost: O(n), n = size of the tree.
pub fn hoist_tail_first_below(stmts: &mut [Stmt]) {
    use crate::ast_visit::{VisitMut, walk_stmt_mut, walk_stmts_mut};
    struct Hoist;
    impl VisitMut for Hoist {
        fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
            hoist_tail_first(body);
            walk_stmts_mut(self, body);
        }
    }
    for stmt in stmts {
        walk_stmt_mut(&mut Hoist, stmt);
    }
}
