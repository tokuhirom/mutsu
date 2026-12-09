//! `Metamodel::Archetypes`' rows (ADR-11276 §9.228): the flags object a
//! metaobject's `archetypes` answers (`Int.HOW.archetypes.nominal`), and its
//! constructor (`Metamodel::Archetypes.new(:nominal)`, what a hand-written
//! HOW's `method archetypes` returns).
//!
//! Rakudo's class is an NQP one (`src/Perl6/Metamodel/Archetypes.nqp`): every
//! flag is a native `int` attribute, set to `1` by a true named argument of
//! `new`, and the three `...ish` methods combine a flag with its `...izable`
//! twin. The instance has an opaque dispatch shape, so every call entry
//! reaches these rows through the table; its class is
//! `Perl6::Metamodel::Archetypes`, an alias of the shape.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

/// The class an archetypes instance reports (`.^name`).
pub(crate) const CLASS: &str = "Perl6::Metamodel::Archetypes";

/// The flags `new` takes, each an attribute of the instance.
const FLAGS: [&str; 11] = [
    "nominal",
    "nominalizable",
    "inheritable",
    "inheritalizable",
    "composable",
    "composalizable",
    "generic",
    "parametric",
    "coercive",
    "definite",
    "augmentable",
];

macro_rules! flag {
    ($name:literal) => {
        MethodRow {
            owner: "Metamodel::Archetypes",
            name: $name,
            arity: 0,
            handler: Handler::Narrow(|target, _| flag(target, $name)),
            flags: RowFlags::NONE,
            named: &[],
        }
    };
}

macro_rules! either {
    ($name:literal, $flag:literal, $izable:literal) => {
        MethodRow {
            owner: "Metamodel::Archetypes",
            name: $name,
            arity: 0,
            handler: Handler::Narrow(|target, _| either(target, $flag, $izable)),
            flags: RowFlags::NONE,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    MethodRow {
        owner: "Metamodel::Archetypes",
        name: "new",
        arity: 0,
        handler: Handler::Named(new),
        flags: RowFlags::OWNER_ONLY
            .or(RowFlags::TYPE_OBJECT_OK)
            .or(RowFlags::CLASS_METHOD),
        named: &FLAGS,
    },
    flag!("nominal"),
    flag!("nominalizable"),
    flag!("inheritable"),
    flag!("inheritalizable"),
    flag!("composable"),
    flag!("composalizable"),
    flag!("generic"),
    flag!("parametric"),
    flag!("coercive"),
    flag!("definite"),
    flag!("augmentable"),
    either!("nominalish", "nominal", "nominalizable"),
    either!("inheritablish", "inheritable", "inheritalizable"),
    either!("composablish", "composable", "composalizable"),
];

/// An archetypes object with the flags `set` names true and every other one
/// `0`: what `Metamodel::Archetypes.new` builds, and what mutsu's `archetypes`
/// metamethod answers for a type.
// Cost: O(f), f = flags set.
pub(crate) fn make(set: &[(&str, bool)]) -> Value {
    let mut attrs = std::collections::HashMap::new();
    for (name, on) in set {
        attrs.insert((*name).to_string(), Value::int(i64::from(*on)));
    }
    Value::make_instance(Symbol::intern(CLASS), attrs)
}

/// `Metamodel::Archetypes.new(:nominal, ...)`: a flag is set by a true named
/// argument, and is `0` otherwise.
// Cost: O(f), f = flags.
fn new(_target: &Value, _: &[Value], named: Named<'_>) -> Answer {
    let set: Vec<(&str, bool)> = FLAGS
        .iter()
        .map(|name| (*name, named.get(name).is_some_and(Value::truthy)))
        .collect();
    Some(Ok(make(&set)))
}

/// The flag `name` of the receiver: `1` when set, `0` otherwise.
// Cost: O(1).
fn flag(target: &Value, name: &str) -> Answer {
    Some(Ok(Value::int(i64::from(is_set(target, name)?))))
}

/// `nominalish` / `inheritablish` / `composablish`: the flag or its
/// `...izable` twin.
// Cost: O(1).
fn either(target: &Value, flag: &str, izable: &str) -> Answer {
    let on = is_set(target, flag)? || is_set(target, izable)?;
    Some(Ok(Value::int(i64::from(on))))
}

/// Whether the receiver's flag `name` is set; `None` for a receiver that is no
/// archetypes instance.
// Cost: O(1).
fn is_set(target: &Value, name: &str) -> Option<bool> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    Some(attributes.as_map().get(name).is_some_and(Value::truthy))
}
