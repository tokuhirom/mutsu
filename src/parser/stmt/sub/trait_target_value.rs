//! A precedence trait whose argument names a routine through a term
//! (`is tighter(T)` with `my constant T = &infix:<*>`, #21262).
//!
//! rakudo evaluates the trait's argument at BEGIN time and reads the
//! routine's `prec` from the object. The parser keeps the argument as the
//! operator's source text, which only an operator spelling (`&infix:<*>`,
//! `[*]`) names directly; a term naming a routine is computed now, when the
//! compile-time loader takes it, as a computed `constant` is
//! (`constant_value_at_parse`), and the routine's name replaces the text.

use crate::ast::{Expr, Stmt};
use crate::value::ValueView;

/// The operator spelling (`&infix:<*>`) of the routine the precedence trait
/// argument `arg` evaluates to at parse time, when `arg` is a term rather
/// than an operator spelling. `None` for an operator spelling, an argument
/// the loader does not take (an analysis parse), or a value that is no
/// routine: the text then stands as written.
// Cost: O(|arg|) besides the parse-time run.
pub(super) fn evaluated_precedence_target(arg: &str) -> Option<String> {
    let text = arg.trim();
    let is_operator_spelling = text.is_empty()
        || text.starts_with(['&', '['])
        || text.contains(":<")
        || text.contains(":«");
    if is_operator_spelling {
        return None;
    }
    // A constant holding an operator's code reference names it
    // without a run, so an analysis parse (a module's export scan, which
    // has no loader) reads it too (#21549).
    if let Some(op) = crate::parser::stmt::simple::lookup_operator_constant(text) {
        return Some(op);
    }
    let (rest, expr) = super::expression(text).ok()?;
    if !rest.trim().is_empty() || matches!(expr, Expr::Literal(_)) {
        return None;
    }
    use crate::parser::stmt::simple::{
        UnitBeginValue, restore_unit_effects_seen, take_unit_effects_seen,
    };
    // A unit variable a parse-time `BEGIN` filled (`BEGIN my $t = &op`)
    // holds its value in the unit pad already.
    let value = if let Expr::Var(name) = &expr
        && let Some(value) = crate::parser::stmt::simple::unit_var_value_at_parse(name)
    {
        value
    } else {
        // A probe the loader declines is no prologue effect of the unit.
        let seen = take_unit_effects_seen();
        restore_unit_effects_seen(seen);
        crate::value::Value::from(
            match crate::parser::stmt::simple::run_unit_begin_value(&[Stmt::Expr(expr)], true) {
                UnitBeginValue::Ran(Expr::Literal(value)) => value,
                UnitBeginValue::Ran(_) | UnitBeginValue::Failed(_) | UnitBeginValue::Kept => {
                    restore_unit_effects_seen(seen);
                    return None;
                }
            },
        )
    };
    // A unit variable's pad value is its container.
    let value = value.deref_container();
    let name = match value.view() {
        ValueView::Routine { name, .. } => name,
        ValueView::Sub(data) => data.name,
        _ => return None,
    };
    let name = name.resolve();
    crate::op_prec::split_op_name(&name).map(|_| format!("&{name}"))
}
