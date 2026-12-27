//! `state $n = 0; ENTER $n++`: an `ENTER` runs with the value the `state`
//! variables of its block kept, before the block's first statement (#25139).
//!
//! The initializer runs at the declaration, on the first entry only. So the
//! declaration is made without it, ahead of the phasers
//! ([`is_enter_hoistable_decl`]), and `once $n = 0` stands in its place.

use super::prefix_phaser_decls::{is_enter_hoistable_decl, mentions, read_var};
use super::{AssignOp, Expr, HashSpelling, Literal, PhaserKind, Stmt};

/// Split the `state` declarations of `block` that one of its `ENTER` phasers
/// names from their initializers.
// ast-walkers: allow -- looks at the statements of one block only
// Cost: O(s), s = the statements of the block; O(d * m) more with an `ENTER`,
// d = its initialized `state` declarations, m = size of the phasers.
pub(super) fn split(block: &mut Vec<Stmt>) {
    let is_enter = |stmt: &Stmt| {
        matches!(
            stmt,
            Stmt::Phaser {
                kind: PhaserKind::Enter,
                ..
            }
        )
    };
    let named: Vec<usize> = block
        .iter()
        .enumerate()
        .filter_map(|(at, stmt)| match stmt {
            Stmt::VarDecl {
                name,
                is_state: true,
                anonymous: false,
                has_initializer: true,
                ..
            } if block.iter().any(|s| is_enter(s) && mentions(s, name)) => Some(at),
            _ => None,
        })
        .collect();
    for at in named.into_iter().rev() {
        let mut decl = block[at].clone();
        let Stmt::VarDecl {
            name,
            expr,
            has_initializer,
            ..
        } = &mut decl
        else {
            continue;
        };
        *has_initializer = false;
        let unset = if name.starts_with('%') {
            Expr::Hash(Vec::new(), HashSpelling::Composer)
        } else if name.starts_with('@') {
            Expr::Literal(Literal::empty_array())
        } else {
            Expr::Literal(Literal::NIL)
        };
        let name = name.clone();
        let value = std::mem::replace(expr, unset);
        if !is_enter_hoistable_decl(&decl) {
            continue;
        }
        let first = Stmt::Expr(Expr::Once {
            body: vec![Stmt::Assign {
                name: name.clone(),
                expr: value,
                op: AssignOp::Assign,
                target_is_sigilless: false,
            }],
        });
        // The declaration that ends a block answers its variable.
        let is_last = at + 1 == block.len();
        let read = is_last.then(|| Stmt::Expr(read_var(&name)));
        block.splice(at..=at, [decl, first].into_iter().chain(read));
    }
}
