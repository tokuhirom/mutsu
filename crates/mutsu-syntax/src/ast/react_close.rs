//! The `CLOSE` phasers of a `react` block.
//!
//! One runs when the block is over, however it ends: after the last event, a
//! `done`, an exception or a `return` out of a `whenever`. That is a `LEAVE` of
//! a block around the `react`, except that the phaser sees the variables of the
//! `react` block. So
//!
//! ```raku
//! react { my $x = 5; whenever $s { ... }; CLOSE { say $x } }
//! ```
//!
//! compiles as
//!
//! ```raku
//! { my $close = -> { };
//!   LEAVE { $close() }
//!   react { my $x = 5; $close = { say $x }; whenever $s { ... } } }
//! ```

use super::body_local_names::collect_all_my_decl_names;
use super::prefix_phaser_decls::{fresh_name, mentions, var_decl};
use super::var_marks::VarMarks;
use super::{AssignOp, Expr, PhaserKind, Stmt, make_anon_sub};

fn is_close(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::Phaser {
            kind: PhaserKind::Close,
            ..
        }
    )
}

/// Whether the `react` block `body` has a `CLOSE` phaser of its own.
// Cost: O(s), s = statements of `body`.
pub fn has_close(body: &[Stmt]) -> bool {
    body.iter().any(is_close)
}

/// The block that runs `react BODY` and then its `CLOSE` phasers, the last
/// written first.
// Cost: O(c * s * n), c = `CLOSE` phasers, s = names the block declares, n = size
// of a phaser.
pub fn expand(body: &[Stmt]) -> Stmt {
    let mut around = Vec::new();
    // What each phaser is installed by, and the statement it goes before.
    let mut installs: Vec<(usize, Stmt)> = Vec::new();
    for (at, stmt) in body.iter().enumerate() {
        let Stmt::Phaser { body: close, .. } = stmt else {
            continue;
        };
        if !is_close(stmt) {
            continue;
        }
        let holder = fresh_name("close");
        around.push(var_decl(
            holder.clone(),
            make_anon_sub(Vec::new()),
            VarMarks::default(),
            None,
        ));
        around.push(leave(vec![Stmt::Expr(Expr::CallOn {
            target: Box::new(Expr::Var(holder.clone())),
            args: Vec::new(),
        })]));
        installs.push((
            first_place_in_scope(&body[..at], stmt),
            Stmt::Assign {
                name: holder,
                expr: make_anon_sub(close.clone()),
                op: AssignOp::Assign,
                target_is_sigilless: false,
            },
        ));
    }
    let mut inner = Vec::with_capacity(body.len());
    for (at, stmt) in body.iter().enumerate() {
        for (place, install) in &installs {
            if *place == at {
                inner.push(install.clone());
            }
        }
        if !is_close(stmt) {
            inner.push(stmt.clone());
        }
    }
    for (place, install) in installs {
        if place == body.len() {
            inner.push(install);
        }
    }
    around.push(Stmt::React {
        body: inner,
        blorst: false,
    });
    Stmt::Block(around)
}

/// Where among the statements `before` it the phaser `close` can be installed:
/// after the last one that declares a variable it names. As early as possible,
/// since a phaser runs also when the block dies before reaching it.
// Cost: O(s * n), s = names `before` declares, n = size of `close`.
fn first_place_in_scope(before: &[Stmt], close: &Stmt) -> usize {
    before
        .iter()
        .rposition(|stmt| {
            let mut names = std::collections::HashSet::new();
            collect_all_my_decl_names(std::slice::from_ref(stmt), &mut names);
            names.iter().any(|name| mentions(close, name))
        })
        .map_or(0, |at| at + 1)
}

fn leave(body: Vec<Stmt>) -> Stmt {
    Stmt::Phaser {
        kind: PhaserKind::Leave,
        body,
        condition: None,
        end_index: None,
        spans: None,
        bare: false,
        scope: 0,
    }
}
