//! The argument of `is default(...)`, evaluated and checked where Rakudo does
//! it: while the declaration is compiled (#24050, #24095).

use super::Walker;
use crate::ast::default_trait::{begin_argument, checked_argument};
use crate::ast::{Expr, PhaserKind, Stmt};

impl Walker<'_> {
    /// Lift the argument of an `is default(...)` the parse did not evaluate,
    /// as a `BEGIN` in its place would be (`ast::default_trait`). One that
    /// cannot be lifted stays, evaluated by the declaration.
    // Cost: O(n), n = size of `argument`, besides the lift.
    pub(super) fn lift_default_argument(&mut self, argument: &mut Expr) {
        if let Some(value) = begin_argument(argument) {
            self.lift_argument_value(argument, value);
        }
    }

    /// [`Self::lift_default_argument`] for the variable `name` declared with
    /// `constraint`, whose default has to be of that type: the value is
    /// checked in the same `BEGIN`, or by the declaration when that one
    /// cannot be lifted.
    // Cost: O(n), n = size of `argument`, besides the lift.
    pub(super) fn lift_variable_default(
        &mut self,
        name: &str,
        constraint: Option<&str>,
        argument: &mut Expr,
    ) {
        let check = |argument: &Expr, at_begin| {
            constraint.and_then(|constraint| checked_argument(name, constraint, argument, at_begin))
        };
        let Some(checked) = check(argument, true) else {
            return self.lift_default_argument(argument);
        };
        // A value that is the same at any time stays where it is written.
        let written = (begin_argument(argument).is_none()
            && !matches!(argument, Expr::PhaserExpr { .. }))
        .then(|| argument.clone());
        if self.lift_argument_value(argument, checked) {
            if let Some(written) = written {
                *argument = written;
            }
        } else if let Some(checked) = check(argument, false) {
            *argument = checked;
        }
    }

    /// Lift `value` as the `BEGIN` of `argument`; whether it was.
    // Cost: O(n), n = size of `value`, besides the lift.
    fn lift_argument_value(&mut self, argument: &mut Expr, value: Expr) -> bool {
        let mut begin = Expr::PhaserExpr {
            kind: PhaserKind::Begin,
            body: vec![Stmt::Expr(value)],
        };
        let halted = self.lifted.halted;
        self.lift_attribute_begin(&mut begin);
        let lifted = !matches!(begin, Expr::PhaserExpr { .. });
        if lifted {
            *argument = begin;
        } else {
            self.lifted.halted = halted;
        }
        lifted
    }
}
