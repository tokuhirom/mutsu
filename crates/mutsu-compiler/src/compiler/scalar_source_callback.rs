//! `map BLOCK, $x`, `grep BLOCK, %h<a>`, `first BLOCK, @a[0]`: the source is
//! one scalar, and the callback's topic is its container, so `$_++` writes to
//! it (#23413).
//!
//! Whether the scalar is one item or a list to run over (a `Seq` it holds, an
//! Array bound to it) is known at run time only, so the call passes the value
//! and a one-element list holding the container, and
//! `runtime::scalar_source_callback` picks one.

use crate::ast::Expr;
use crate::symbol::Symbol;

impl super::Compiler {
    /// The call that replaces `name(BLOCK, $x)`; `None` for any other call.
    // Cost: O(n), n = size of the arguments (they are cloned).
    pub(super) fn scalar_source_callback(name: &Symbol, args: &[Expr]) -> Option<Expr> {
        let [code, source] = args else {
            return None;
        };
        if !matches!(name.resolve().as_str(), "map" | "grep" | "first")
            || !Self::is_scalar_operand(source)
            || Self::is_junction_constructor(code)
        {
            return None;
        }
        Some(Expr::Call {
            name: Symbol::intern("__mutsu_scalar_source_callback"),
            args: vec![
                Expr::Literal(crate::ast::Literal::str(name.resolve())),
                code.clone(),
                source.clone(),
                Expr::Grouped(Box::new(Expr::ArrayLiteral(vec![source.clone()]))),
            ],
            listop: false,
        })
    }

    /// A `$` variable, or an element whose subscripts can be read twice: the
    /// call evaluates its source once as a value and once as a container.
    // Cost: O(d), d = depth of the subscripts.
    fn is_scalar_operand(expr: &Expr) -> bool {
        let mut operand = expr;
        while let Expr::Index { target, index, .. } = operand {
            let repeatable = matches!(index.as_ref(), Expr::Literal(lit)
                if lit.as_int().is_some() || lit.as_str().is_some());
            if !repeatable {
                return false;
            }
            if matches!(target.as_ref(), Expr::ArrayVar(_) | Expr::HashVar(_)) {
                return true;
            }
            operand = target;
        }
        matches!(operand, Expr::Var(_))
    }
}
