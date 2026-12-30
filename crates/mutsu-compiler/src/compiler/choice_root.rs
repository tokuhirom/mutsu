//! A subscript chain or a method on what a conditional, a block or a statement
//! answers, where the program writes through it: `(do $r)<b> = 2`,
//! `($c ?? $r !! $s)<a><b> = 1`, `($r if $c).push(3)` (#25518).
//!
//! What the operand answers is a container, and one that holds nothing yet gets
//! its Array or Hash from the store. So the container is bound to a temporary,
//! and the chain written on that one is an ordinary chain on a scalar.

use super::Compiler;
use crate::ast::Expr;
use crate::ast::call_result::bind_chosen_root;

/// The first expression below the subscripts of `chain`, looking through no
/// parentheses.
// Cost: O(d), d = depth of the chain.
fn root_of(chain: &Expr) -> &Expr {
    let mut root = chain;
    while let Expr::Index { target, .. } | Expr::MultiDimIndex { target, .. } = root {
        root = target;
    }
    root
}

impl Compiler {
    /// Whether `expr` hands on the container that one of its operands or its
    /// last statement names.
    // Cost: O(a), a = arms of a conditional, plus the parentheses around `expr`.
    fn hands_on_container(&self, expr: &Expr) -> bool {
        self.is_container_choice(expr) || Self::is_block_argument(expr.peel_parens())
    }

    /// Bind what `choice` answers to a temporary, and answer the variable.
    /// `None`, with nothing emitted, for an expression that hands on no
    /// container.
    // Cost: O(n), n = nodes of `choice`.
    pub(super) fn hold_choice(&mut self, choice: &Expr) -> Option<Expr> {
        if !self.hands_on_container(choice) {
            return None;
        }
        let (decl, held) = bind_chosen_root(choice.clone());
        self.outside_container_position(|c| c.compile_stmt(&decl));
        Some(held)
    }

    /// `chain` written on a temporary that holds what its root answers
    /// ([`Self::hold_choice`]). `None`, with nothing emitted, when `chain` is no
    /// subscript of such a root.
    // Cost: O(n), n = nodes of `chain`.
    pub(super) fn hold_choice_root(&mut self, chain: &Expr) -> Option<Expr> {
        let chain = chain.peel_parens();
        if !matches!(chain, Expr::Index { .. } | Expr::MultiDimIndex { .. }) {
            return None;
        }
        let held = self.hold_choice(root_of(chain))?;
        let mut chain = chain.clone();
        let mut root = &mut chain;
        while let Expr::Index { target, .. } | Expr::MultiDimIndex { target, .. } = root {
            root = target;
        }
        *root = held;
        Some(chain)
    }
}
