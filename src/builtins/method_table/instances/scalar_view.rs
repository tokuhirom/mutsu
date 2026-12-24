//! `Scalar`'s rows (ADR-21132 slice 5, D6): the methods of a reflected
//! container, `$x.VAR` (a `ContainerView` value).
//!
//! `.of` is the type the cell was declared with, `Mu` for an unconstrained one
//! (#15853): the cell's own `of`, not the `of` of the value it holds. `.name`
//! is the declared name of the variable the cell is the container of (#19967);
//! a cell no declaration named declines, and the call takes the generic lane.
//!
//! The rows are owner-only: a `ContainerView` has no dispatch shape, and the
//! VM's call-method ops reach them through `Scalar`, the owner a reflected
//! cell's receiver classification names, for any method.

use super::super::{Handler, MethodRow, RowFlags};
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

pub(super) static ROWS: &[MethodRow] = &[
    MethodRow {
        owner: "Scalar",
        name: "of",
        arity: 0,
        handler: Handler::Narrow(of),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "Scalar",
        name: "name",
        arity: 0,
        handler: Handler::Narrow(name),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "Scalar",
        name: "default",
        arity: 0,
        handler: Handler::Narrow(default),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "Scalar",
        name: "dynamic",
        arity: 0,
        handler: Handler::Narrow(dynamic),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
];

/// `Scalar.dynamic`: only a `$*` variable is dynamic by its name.
// Cost: O(1).
fn dynamic(target: &Value, _args: &[Value]) -> Answer {
    let ValueView::ContainerView(cell) = target.view() else {
        return None;
    };
    let name = cell.descriptor_name().map(|name| name.resolve());
    Some(Ok(Value::truth(name.is_some_and(|n| {
        n.trim_start_matches('$').starts_with('*')
    }))))
}

/// `Scalar.default`: the `is default` value, else the declared type.
// Cost: O(1).
fn default(target: &Value, _args: &[Value]) -> Answer {
    let ValueView::ContainerView(cell) = target.view() else {
        return None;
    };
    Some(Ok(cell.default_value().unwrap_or_else(|| {
        let of = crate::value::lookup_container_constraint(&cell);
        constraint_type_object(of.as_deref().unwrap_or("Any"))
    })))
}

/// `Scalar.of`.
// Cost: O(1).
fn of(target: &Value, _args: &[Value]) -> Answer {
    let ValueView::ContainerView(cell) = target.view() else {
        return None;
    };
    let of = crate::value::lookup_container_constraint(&cell).unwrap_or_else(|| "Mu".to_string());
    Some(Ok(constraint_type_object(&of)))
}

/// The type object a scalar's recorded constraint names. A `CORE::` pin only
/// keeps a check off a lexical type of the same spelling (#23111).
// Cost: O(n), n = length of `constraint`.
fn constraint_type_object(constraint: &str) -> Value {
    let name = constraint.strip_prefix("CORE::").unwrap_or(constraint);
    Value::package(Symbol::intern(name))
}

/// `Scalar.name`.
// Cost: O(1).
fn name(target: &Value, _args: &[Value]) -> Answer {
    let ValueView::ContainerView(cell) = target.view() else {
        return None;
    };
    Some(Ok(Value::str(cell.descriptor_name()?.resolve())))
}
