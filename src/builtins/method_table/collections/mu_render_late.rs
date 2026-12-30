//! Late rows of `Mu` and `Cool` that were the last-resort arms of
//! `dispatch_instance_and_fallback` (ADR-11276 §9.138): `gist`, `raku`,
//! `perl`, `DUMP`, `isa`, `REPR`, `Str`, `Stringy`, `Int`, `Numeric`, `Real`
//! and `EVAL`, and the MOP macros a method call reaches (`WHAT`, `HOW`, `WHY`,
//! `VAR`; ADR-22082 D4; `WHO`'s row is `mu_who`'s).
//!
//! Each is `OWNER_ONLY`, registered behind any row of the same owner, name
//! and arity, and reached only by that cascade's own last step, which walks
//! the receiver's MRO for a late row (`invoke_mro_late`), after a user method,
//! a delegate, a `FALLBACK`, a class-level attribute and every other row
//! declined. `EVAL` is `Cool`'s and `RakuAST::Node`'s, so a receiver that is
//! neither (a `Blob`) has none, as in Rakudo.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

const LATE: RowFlags = RowFlags::OWNER_ONLY.or(RowFlags::TYPE_OBJECT_OK);

macro_rules! late {
    ($owner:literal, $name:literal, $arity:literal, $flags:expr, $handler:ident) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: $arity,
            handler: Handler::Interp($handler),
            flags: $flags,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    late!("Mu", "DUMP", 0, LATE, dump),
    late!("Mu", "gist", 0, LATE, gist),
    late!("Mu", "raku", 0, LATE, raku),
    late!("Mu", "perl", 0, LATE, perl),
    late!(
        "Mu",
        "isa",
        1,
        LATE.or(RowFlags::ANY_ARGS)
            .or(RowFlags::JUNCTION_ARGS)
            .or(RowFlags::MIXIN_SELF)
            .or(RowFlags::LAZY_OK),
        isa
    ),
    late!("Mu", "REPR", 0, LATE, repr),
    late!("Mu", "WHAT", 0, LATE.or(RowFlags::MIXIN_SELF), what),
    late!("Mu", "HOW", 0, LATE.or(RowFlags::MIXIN_SELF), how),
    late!("Mu", "WHY", 0, LATE.or(RowFlags::MIXIN_SELF), why),
    late!("Mu", "VAR", 0, LATE.or(RowFlags::MIXIN_SELF), var),
    late!("Mu", "Str", 0, LATE, str_),
    late!("Mu", "Stringy", 0, LATE, stringy),
    late!("Mu", "Int", 0, LATE, int),
    late!("Mu", "Numeric", 0, LATE, numeric),
    late!("Mu", "Real", 0, LATE, real),
    // `EVAL(*%opts)`: every named argument is the method's.
    late!("Cool", "EVAL", 0, LATE.or(RowFlags::ANY_NAMED), eval),
    late!(
        "RakuAST::Node",
        "EVAL",
        0,
        LATE.or(RowFlags::ANY_NAMED),
        eval
    ),
];

/// `Mu.WHAT` for a method call: a plain `.WHAT` compiles to the `MopMacro` op
/// and never gets here (ADR-22082), but a quoted, dynamic, hyper or qualified
/// call, `.^find_method('WHAT')` and `callsame` do, once the receiver's MRO
/// declared nothing closer.
// Cost: as `Interpreter::dispatch_what`.
fn what(interp: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(interp.dispatch_what(t, Vec::new()))
}

/// `Mu.HOW` for a method call (see [`what`]).
// Cost: as `Interpreter::dispatch_how`.
fn how(interp: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(interp.dispatch_how(t, &[]))
}

/// `Mu.WHY` of a receiver whose MRO declares nothing closer.
// Cost: as `Interpreter::dispatch_why`.
fn why(interp: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(interp.why_or_suggestion(t))
}

/// `Mu.VAR` for a method call: the call reaches the decontainerized
/// receiver, which is its own `.VAR`.
// Cost: O(1).
fn var(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(Ok(t.clone()))
}

// Cost: O(n), n = chars of the rendered string.
fn dump(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(Ok(Interpreter::mu_dump_late(t)))
}

// Cost: O(n), n = chars of the rendered string.
fn gist(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    // `Range.gist` is this, the `.raku` text: a Range with an object
    // endpoint, which the pure row declines, renders it through its own
    // `.raku` (#20925).
    if t.is_range() && crate::runtime::container_needs_raku_dispatch(t) {
        return i
            .raku_repr_with_dispatch(t)
            .transpose()
            .map(|text| text.map(Value::str));
    }
    // Rakudo's `Mu:D` gist is its `raku`: a code object Rakudo declares no
    // `gist` for (a `Block`) renders through its own `raku` row (§9.234).
    if !matches!(t.view(), ValueView::Package(_))
        && let Some(raku) = crate::builtins::method_table::code::answer(i, t, "raku", &[])
    {
        return Some(raku);
    }
    Some(Ok(Interpreter::mu_gist_late(t)))
}

// Cost: O(v) method calls for a junction, v = its values; O(n) otherwise.
fn raku(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(Ok(i.mu_raku_late(t)))
}

/// `Mu.perl` is `self.raku` (ADR-11276 §9.152): reached as the base candidate
/// of a user `perl`'s `callsame` and through `.^find_method('perl')`; every
/// other call to `perl` is resolved to `raku` at the call entries.
// Cost: one method call, `raku` on the receiver.
fn perl(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(i.call_method_with_values(t.clone(), "raku", Vec::new()))
}

// Cost: O(s + m), s = subset chain length, m = MRO length.
fn isa(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    let asked = args.first()?;
    if let Some(is_of) = i.code_is_of_type(t, asked) {
        return Some(Ok(Value::truth(is_of)));
    }
    // The same composition: `(C but R).isa(C but R)`.
    if matches!(
        (t.view(), asked.view()),
        (ValueView::Mixin(..), ValueView::Mixin(..))
    ) && t == asked
    {
        return Some(Ok(Value::TRUE));
    }
    // A mixin is never the bare role mixed into it.
    if let Some(isa) = i.types.mixin_isa(t, args.first()?) {
        return Some(Ok(isa));
    }
    // An enum type is its base type's subtype; a value asks for its own type
    // (`Order.isa(0)`).
    if let ValueView::Package(name) = t.view()
        && !asked.is_str_value()
        && let Some(mro) = i.enum_base_type_mro(name.as_str())
        && mro.contains(&crate::value::what_type_name(asked).as_str())
    {
        return Some(Ok(Value::TRUE));
    }
    if let Some(isa) = i.types.mu_isa_late(t, asked) {
        i.note_type_answer(crate::sym!("isa"), t, asked, isa.truthy());
        return Some(Ok(isa));
    }
    // A plain value (`5.isa(&abs.WHAT)`) is not of a composed type.
    matches!(asked.view(), ValueView::Mixin(..)).then_some(Ok(Value::FALSE))
}

// Cost: O(n), n = chars of a type-object name.
fn repr(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(Ok(i.mu_repr_late(t)))
}

// Cost: O(n), n = chars of the rendered string, plus a user `Str` call.
fn str_(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(i.mu_str_late(t, "Str"))
}

// Cost: O(n), n = chars of the rendered string, plus a user `Str` call.
fn stringy(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(i.mu_str_late(t, "Stringy"))
}

// Cost: O(1), plus a user coercion call.
fn int(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(i.mu_numeric_coercion(t, "Int"))
}

// Cost: O(1), plus a user coercion call.
fn numeric(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(i.mu_numeric_coercion(t, "Numeric"))
}

// Cost: O(1), plus a user coercion call.
fn real(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(i.mu_numeric_coercion(t, "Real"))
}

// Cost: O(c), c = cost of compiling and running the receiver's text.
fn eval(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(i.with_eval_through_caller(|i| i.call_function("EVAL", vec![t.clone()])))
}
