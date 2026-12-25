//! When the argument of `is default(...)` on a variable or an attribute is
//! evaluated.
//!
//! Rakudo applies the trait while it compiles the declaration, so the
//! argument is evaluated once, then: a variable the program fills later still
//! has its static value (`my $t = 5; has $.x is default($t)` gives `(Any)`),
//! and every object shares the one value (#24050). The parse evaluates it when
//! the compile-time loader takes it, and the BEGIN prologue otherwise.

use super::Expr;
use crate::ast_visit::{Visit, walk_expr};

/// Whether evaluating an expression now or later can differ: it reads a
/// variable or calls something, outside the closures it only creates.
struct TimeDependent(bool);

impl<'ast> Visit<'ast> for TimeDependent {
    // Cost: O(n), n = size of `expr`.
    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::Var(_)
            | Expr::ArrayVar(_)
            | Expr::HashVar(_)
            | Expr::Call { .. }
            | Expr::MethodCall { .. } => self.0 = true,
            Expr::AnonSub { .. } | Expr::AnonSubParams { .. } | Expr::Lambda { .. } => {}
            _ if self.0 => {}
            _ => walk_expr(self, expr),
        }
    }
}

/// What a `BEGIN` in the place of the trait's argument `expr` evaluates, or
/// `None` when the time makes no difference to it.
// Cost: O(n), n = size of `expr`.
pub fn begin_argument(expr: &Expr) -> Option<Expr> {
    if matches!(expr, Expr::PhaserExpr { .. }) {
        return None;
    }
    let mut depends = TimeDependent(false);
    depends.visit_expr(expr);
    depends.0.then(|| match expr {
        // The trait takes the value of a scalar, not its container.
        Expr::Var(_) => Expr::ZenSlice(Box::new(expr.clone())),
        _ => expr.clone(),
    })
}

/// The routine [`checked_argument`] calls: `(value, constraint, sigil, type)`.
pub const CHECK_DEFAULT_TYPE: &str = "__mutsu_check_default_type";

/// `argument` of an `is default(...)` on the variable `name`, wrapped in the
/// check that its value is of the declared type `constraint`. `None` when
/// there is nothing to check at compile time: a literal known to fit, a
/// coercion type, a native or parameterized one, or an anonymous subset.
/// With `at_begin` the call is to run in a `BEGIN` of its own, so an argument
/// that is one already gives its value.
// Cost: O(n), n = size of `argument`.
pub fn checked_argument(
    name: &str,
    constraint: &str,
    argument: &Expr,
    at_begin: bool,
) -> Option<Expr> {
    let base = constraint
        .rsplit_once(':')
        .filter(|(_, smiley)| matches!(*smiley, "D" | "U" | "_"))
        .map_or(constraint, |(base, _)| base);
    // `my Int %h{Str}` is declared with the constraint `Int{Str}`.
    let element = base.split_once('{').map_or(base, |(value, _)| value);
    let named = !element.is_empty()
        && !element.starts_with("__")
        && element
            .chars()
            .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\'' | ':'));
    if !named
        || crate::native_types::is_native_type_name(element)
        || (base == constraint && literal_fits(argument, element))
    {
        return None;
    }
    let text = |text: &str| Expr::Literal(crate::ast::Literal::str(text.to_string()));
    let sigil = &name[..name.starts_with(['@', '%', '&']) as usize];
    let value = match argument {
        Expr::PhaserExpr {
            kind: super::PhaserKind::Begin,
            body,
        } if at_begin => match body.as_slice() {
            [super::Stmt::Expr(value)] => value,
            _ => argument,
        },
        _ => argument,
    };
    Some(Expr::Call {
        name: crate::symbol::Symbol::intern(CHECK_DEFAULT_TYPE),
        args: vec![
            // `is default(a => 1)` is a Pair, not a named argument.
            Expr::PositionalPair(Box::new(
                begin_argument(value).unwrap_or_else(|| value.clone()),
            )),
            text(constraint),
            text(sigil),
            // Named as a term, so that the lift sees which type it needs.
            Expr::BareWord(element.to_string()),
        ],
        listop: false,
    })
}

/// Whether `argument` is a literal of the built-in type `constraint`.
// Cost: O(m), m = length of the literal type's MRO.
fn literal_fits(argument: &Expr, constraint: &str) -> bool {
    use super::LitView;
    let Expr::Literal(literal) = argument else {
        return false;
    };
    let own = match literal.view() {
        LitView::Str(_) => "Str",
        LitView::Int(_) => "Int",
        LitView::Num(_) => "Num",
        LitView::Rat(..) => "Rat",
        LitView::Bool(_) => "Bool",
        LitView::Nil => return matches!(constraint, "Mu" | "Any"),
        _ => return false,
    };
    crate::builtin_types::ancestry::builtin_type_is_a(own, constraint)
}
