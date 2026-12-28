//! `Mu.isa` (ADR-11276 slice 5, §9.104): whether the receiver's type is the
//! argument's or derives from it.
//!
//! Rakudo declares `isa(Mu \type)` and `isa(Str:D $name)` on `Mu`, so every
//! receiver reaches the row: a shape through its owners or the audited `Mu`
//! answers, a receiver with no shape through
//! [`crate::builtins::method_table::answer_shapeless`]. An instance of a
//! class with no shape, a type object and a mixin over an instance decline: a
//! user class hierarchy, a role and a subset are the interpreter's to read.

use crate::builtins::method_table::{Handler, MethodRow, RowFlags};
use crate::value::{RuntimeError, Value, ValueView};

pub(super) static ROWS: &[MethodRow] = &[MethodRow {
    owner: "Mu",
    name: "isa",
    arity: 1,
    handler: Handler::Narrow(isa),
    // The argument is a type object, a name or any value whose type is meant.
    // It is `Mu \type`, so a Junction binds as a value (its type is
    // `Junction`) instead of autothreading the call (#21338).
    flags: RowFlags::ANY_ARGS
        .or(RowFlags::JUNCTION_ARGS)
        .or(RowFlags::OBJECT_ARGS)
        .or(RowFlags::LAZY_OK),
    named: &[],
}];

/// `Mu.isa`: a type object or a `Str` names the type; any other value
/// stands for its own type (`3.5.isa(4)` asks for `Int`). A parameterized type
/// (`Array[Hash]`) is the typed container's own type.
// Cost: O(d), d = depth of the receiver's built-in type chain, plus O(n) for a
// parameterized name, n = chars.
fn isa(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    match target.view() {
        // A built-in class with a shape (`Date`) knows its own type chain.
        ValueView::Instance { .. } if target.dispatch_shape().is_none() => return None,
        ValueView::Package(_) | ValueView::ParametricRole { .. } => return None,
        // A Proxy subclass's class chain is the registry's (`mu_isa_late`).
        ValueView::Proxy {
            subclass: Some(_), ..
        } => return None,
        ValueView::Mixin(inner, _) if matches!(inner.view(), ValueView::Instance { .. }) => {
            return None;
        }
        _ => {}
    }
    let arg = args.first()?;
    // A Junction's parent is `Mu`: it is no `Any`.
    if target.is_junction_value() {
        return Some(Ok(Value::truth(matches!(
            isa_arg_name(arg).as_str(),
            "Junction" | "Mu"
        ))));
    }
    // A composed type (`Sub+{is-pure}`) is the interpreter's to read.
    if matches!(arg.view(), ValueView::Mixin(inner, _) if matches!(inner.view(), ValueView::Package(_)))
    {
        return None;
    }
    let type_name = isa_arg_name(arg);
    // The parent array supplies a view's element type, not its ancestry.
    if crate::value::shaped_array::is_row_view(target) {
        return Some(Ok(Value::truth(matches!(
            type_name.as_str(),
            crate::value::shaped_array::ROW_VIEW_TYPE | "Any" | "Mu"
        ))));
    }
    // A block is no routine, though both are the same kind of value here.
    if matches!(target.view(), ValueView::Sub(_))
        && crate::value::type_name::value_type_name(target) == "Block"
    {
        return Some(Ok(Value::truth(matches!(
            type_name.as_str(),
            "Block" | "Code" | "Any" | "Mu"
        ))));
    }
    if type_name.contains('[') {
        // A parameterized built-in class instance (`Buf[uint8]`) is its own type.
        let is_own_class = matches!(
            target.view(),
            ValueView::Instance { class_name, .. } if class_name.as_str() == type_name
        );
        return Some(Ok(Value::truth(
            is_own_class
                || crate::runtime::embedded_container_type_name(target).as_deref()
                    == Some(type_name.as_str()),
        )));
    }
    // The value alone answers for no ancestor of a built-in class (`Cool` of a
    // `Duration`); the type catalog does.
    if let ValueView::Instance { class_name, .. } = target.view()
        && crate::builtin_types::catalog::builtin_type_info(class_name.as_str())
            .is_some_and(|info| info.mro.contains(&type_name.as_str()))
    {
        return Some(Ok(Value::TRUE));
    }
    Some(Ok(Value::truth(target.isa_check(&type_name))))
}

/// The name of the type the argument of an `isa` call means.
// Cost: O(n), n = chars of the name.
fn isa_arg_name(arg: &Value) -> String {
    match arg.view() {
        ValueView::Package(name) => name.resolve(),
        ValueView::Str(name) => name.to_string(),
        ValueView::Instance { class_name, .. } => class_name.resolve(),
        ValueView::Hash(_) | ValueView::Array(..) => {
            crate::value::type_name::value_type_name(arg).to_string()
        }
        _ => crate::value::types::what_type_name(arg),
    }
}
