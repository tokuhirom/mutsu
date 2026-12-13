//! `Mu.WHAT`, `Mu.HOW` and `Mu.VAR` (ADR-22082 D4): the methods every form of
//! the call other than the plain macro dispatches to.
//!
//! An identifier, modifier-free, argument-less `.WHAT` / `.HOW` / `.VAR` is
//! compiled to `OpCode::MopMacro` and never reaches these rows. A quoted call
//! (`$x."WHAT"()`), a dynamic name (`$x."$n"()`), a qualified one
//! (`$x.Mu::WHAT`), a hyper call (`@a».WHAT`), `.^find_method('WHAT')` and
//! `callsame` are ordinary dispatch: a user method of the name wins by the MRO,
//! and these rows answer otherwise, as Rakudo's `Mu` methods do. The other
//! macros' rows (`DEFINITE`, `WHERE`, `WHO`, `REPR`) live with their families.

use crate::builtins::method_table::{Handler, MethodRow, Named, RowFlags};
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value};

type Answer = Option<Result<Value, RuntimeError>>;

macro_rules! row {
    ($name:literal, $handler:expr $(, $extra:expr)?) => {
        MethodRow {
            owner: "Mu",
            name: $name,
            arity: 0,
            handler: $handler,
            flags: RowFlags::TYPE_OBJECT_OK
                .or(RowFlags::LAZY_OK)
                .or(RowFlags::MIXIN_SELF)$(.or($extra))?,
            named: &[],
        }
    };
}

/// `VAR` is owner-only: a by-name `.VAR` on a variable is the variable's
/// container load (ADR-22082 D2), which a row reached by shape would preempt.
pub(super) static ROWS: &[MethodRow] = &[
    row!("WHAT", Handler::Interp(what)),
    row!("HOW", Handler::Interp(how)),
    row!("VAR", Handler::Pure(var), RowFlags::OWNER_ONLY),
];

/// `Mu.WHAT`: the receiver's type object (`Interpreter::dispatch_what`, which
/// the macro answers through too).
// Cost: as `Interpreter::dispatch_what`, O(1) for a built-in value.
fn what(interp: &mut Interpreter, target: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    Some(interp.dispatch_what(target, Vec::new()))
}

/// `Mu.HOW`: the receiver's meta-object (`Interpreter::dispatch_how`).
// Cost: as `Interpreter::dispatch_how`.
fn how(interp: &mut Interpreter, target: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    Some(interp.dispatch_how(target, &[]))
}

/// `Mu.VAR`: a method invocant is decontainerized, so the method's answer is
/// the receiver itself, as Rakudo's `Mu.VAR` (`method VAR(Mu \self) { self }`).
// Cost: O(1).
fn var(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(target.clone())
}
