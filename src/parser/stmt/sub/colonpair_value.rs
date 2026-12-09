//! The `:name(EXPR)` colon pair of an extended routine or rule name.
//!
//! A declaration name may end in colon pairs, and rakudo evaluates a
//! parenthesized value at compile time and spells it as `<value>` in the
//! canonical name: with `constant NAWS = "naws"`, `token data:sym(NAWS)` is the
//! rule `data:sym<naws>`, and `method w:a(1+2)` is the method `w:a<3>`. The
//! text is the value's `Str`: an `Int` enum value names its key, a `Str` enum
//! value its string.
//!
//! The parser names it only when the value is known now: a literal, a string
//! `constant`, or an expression the program's parse-time run takes. Any other
//! value leaves the parenthesis to the caller.

use super::*;
use crate::ast_visit::{Visit, walk_expr};
use crate::value::ValueView;

/// Read the `(EXPR)` value of a colon pair at `input` (which starts at the
/// `(`) and return what follows it with the value's canonical name text.
///
/// `None` leaves the parenthesis alone: it is not a colon-pair value the
/// parser can name, such as a signature (`method foo:bar($x)` names an
/// undeclared `$x` in rakudo, and the caller's diagnostics stay as they were)
/// or an expression the compile-time run does not take.
// Cost: O(n) besides a compile-time run of the value, n = the value's length.
pub(crate) fn parse_colonpair_paren_value(input: &str) -> Option<(&str, String)> {
    let inner = input.strip_prefix('(')?;
    let (r, _) = ws(inner).ok()?;
    let (r, expr) = expression(r).ok()?;
    let (r, _) = ws(r).ok()?;
    let rest = r.strip_prefix(')')?;
    let text = colonpair_value_text(expr)?;
    Some((rest, text))
}

/// The name text of a colon-pair value, when it is known at parse time.
// Cost: O(n) besides a compile-time run, n = size of `expr`.
fn colonpair_value_text(expr: Expr) -> Option<String> {
    match &expr {
        Expr::Literal(value) => return literal_text(value),
        Expr::BareWord(name) => {
            if let Some(value) = crate::parser::stmt::simple::lookup_compile_time_constant(name) {
                return Some(value);
            }
            if let Some(text) = crate::parser::stmt::simple::lookup_enum_value_text(name) {
                return Some(text);
            }
            if name == "True" || name == "False" {
                return Some(name.clone());
            }
        }
        _ => {}
    }
    if mentions_variable(&expr) {
        return None;
    }
    use crate::parser::stmt::simple::{UnitBeginValue, run_unit_begin_value};
    match run_unit_begin_value(&[Stmt::Expr(expr)], true) {
        UnitBeginValue::Ran(Expr::Literal(value)) => literal_text(&value),
        _ => None,
    }
}

/// The `Str` of a literal colon-pair value.
// Cost: O(len) of the value's text.
fn literal_text(value: &Value) -> Option<String> {
    match value.view() {
        ValueView::Str(s) => Some(s.to_string()),
        ValueView::Int(i) => Some(i.to_string()),
        ValueView::BigInt(i) => Some(i.to_string()),
        ValueView::Bool(b) => Some(if b { "True" } else { "False" }.to_string()),
        // An enum value's `Str`: the value of a `Str` enum, else the key.
        ValueView::Enum { key, value, .. } => match value {
            crate::value::EnumValue::Str(s) => Some(s.clone()),
            crate::value::EnumValue::Int(_) => Some(key.to_string()),
            crate::value::EnumValue::Generic(_) => None,
        },
        _ => None,
    }
}

/// Whether `expr` reads a variable anywhere: a signature-like `($x)` is never
/// run at parse time.
// Cost: O(n), n = size of `expr`.
fn mentions_variable(expr: &Expr) -> bool {
    struct Finder(bool);
    impl<'ast> Visit<'ast> for Finder {
        fn visit_expr(&mut self, expr: &'ast Expr) {
            if matches!(
                expr,
                Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::CodeVar(_)
            ) {
                self.0 = true;
                return;
            }
            walk_expr(self, expr);
        }
    }
    let mut finder = Finder(false);
    finder.visit_expr(expr);
    finder.0
}
