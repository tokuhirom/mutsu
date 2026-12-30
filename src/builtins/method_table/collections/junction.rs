//! `Junction`'s own rows (ADR-11276 §9.151): `gist`, `raku`, `Str` and `sink`.
//!
//! A junction has no dispatch shape (§9.66): a method it does not declare is
//! autothreaded over its values by the interpreter
//! (`Interpreter::should_autothread_method`). These are the methods Rakudo
//! declares on `Junction` itself, reached by owner from the by-name dispatch:
//!
//! - `gist` and `raku` render the junction (`any(1, 2)`), each value by its
//!   own `gist` (`Nil` for a `Nil`) or `raku`; `perl` is `raku`;
//! - `Str` threads (`any(1, "a").Str` is `any("1", "a")`, Rakudo's
//!   `self.THREAD(*.Str)`);
//! - `sink` is `Nil`: sinking a junction runs nothing per value;
//! - `ACCEPTS` collapses: `(1|2).ACCEPTS(2)` is `True`, each value's
//!   `ACCEPTS` of the topic combined by the junction's kind, and a junction
//!   topic is matched as a whole (Rakudo's `BOOLIFY-ACCEPTS`). It is the
//!   smartmatch `topic ~~ junction`, so the two cannot disagree;
//! - `map` takes the junction as one item instead of threading over its
//!   values (Rakudo's `map(Junction $:: |c)` is `(self,).map(|c)`), so
//!   `(1|2).map(*+1)` is a one-element `Seq` holding `any(2, 3)`; a junction
//!   of Callables autothreads the call over both junctions.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::value::{JunctionKind, RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

macro_rules! row {
    ($name:literal, $handler:expr) => {
        MethodRow {
            owner: "Junction",
            name: $name,
            arity: 0,
            handler: $handler,
            flags: RowFlags::OWNER_ONLY,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    row!("gist", Handler::Interp(gist)),
    row!("raku", Handler::Interp(raku)),
    row!("Str", Handler::Interp(str_thread)),
    row!("sink", Handler::Narrow(sink)),
    MethodRow {
        owner: "Junction",
        name: "ACCEPTS",
        arity: 1,
        handler: Handler::Interp(accepts),
        flags: RowFlags::OWNER_ONLY
            .or(RowFlags::ANY_ARGS)
            .or(RowFlags::OBJECT_ARGS)
            .or(RowFlags::JUNCTION_ARGS),
        named: &[],
    },
    MethodRow {
        owner: "Junction",
        name: "map",
        arity: 1,
        handler: Handler::Interp(map),
        flags: RowFlags::OWNER_ONLY
            .or(RowFlags::ANY_ARGS)
            .or(RowFlags::OBJECT_ARGS)
            .or(RowFlags::JUNCTION_ARGS),
        named: &[],
    },
];

/// The values of a junction receiver, with its kind's name.
// Cost: O(1).
fn parts(target: &Value) -> Option<(&'static str, Vec<Value>)> {
    let ValueView::Junction { kind, values } = target.view() else {
        return None;
    };
    let name = match kind {
        JunctionKind::Any => "any",
        JunctionKind::All => "all",
        JunctionKind::One => "one",
        JunctionKind::None => "none",
    };
    Some((name, values.to_vec()))
}

/// `kind(v1, v2, ...)`, each value rendered by `render`.
// Cost: O(v) render calls, v = values.
fn render(i: &mut Interpreter, target: &Value, render: &str) -> Answer {
    let (kind, values) = parts(target)?;
    let mut rendered = Vec::with_capacity(values.len());
    for value in values {
        if render == "gist" && value.is_nil() {
            rendered.push("Nil".to_string());
            continue;
        }
        match i.call_method_with_values(value, render, Vec::new()) {
            Ok(text) => rendered.push(text.to_string_value()),
            Err(err) => return Some(Err(err)),
        }
    }
    Some(Ok(Value::str(format!("{kind}({})", rendered.join(", ")))))
}

// Cost: O(v) render calls, v = values.
fn gist(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    render(i, t, "gist")
}

// Cost: O(v) render calls, v = values.
fn raku(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    render(i, t, "raku")
}

/// `Junction.Str`: a junction of each value's `Str`.
// Cost: O(v) `Str` calls, v = values.
fn str_thread(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    let ValueView::Junction { kind, values } = t.view() else {
        return None;
    };
    let mut strs = Vec::with_capacity(values.len());
    for value in values.iter() {
        let text = i.call_method_with_values(value.clone(), "Str", Vec::new());
        match i.settle_native_warning(text) {
            Ok(text) => strs.push(text),
            Err(err) => return Some(Err(err)),
        }
    }
    Some(Ok(Value::junction(kind, strs)))
}

// Cost: O(1).
fn sink(t: &Value, _: &[Value]) -> Answer {
    matches!(t.view(), ValueView::Junction { .. }).then_some(Ok(Value::NIL))
}

/// `Junction.ACCEPTS($topic)`: whether `$topic ~~ junction`, a `Bool`.
// Cost: O(v) `ACCEPTS` calls, v = values (times the topic's, for a junction
// topic).
fn accepts(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    if !matches!(t.view(), ValueView::Junction { .. }) {
        return None;
    }
    let topic = args.first()?;
    Some(i.try_smart_match(topic, t).map(Value::truth))
}

/// `Junction.map(&code)`: the junction mapped as one item.
///
/// A junction of Callables does not bind `&code`, so rakudo autothreads the
/// whole call: over the receiver's values first, then over the code junction,
/// each value mapped by each Callable (`(1|2).map(any(*+1, *+2))` is
/// `any(any((2), (3)), any((3), (4)))`).
// Cost: O(1) to build the `Seq`, plus one call of the code when it is pulled;
// for a code junction, O(v * c) `Seq`s, v = receiver values, c = Callables.
fn map(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    let ValueView::Junction { kind, values } = t.view() else {
        return None;
    };
    let Some(ValueView::Junction {
        kind: code_kind,
        values: codes,
    }) = args.first().map(Value::view)
    else {
        return Some(i.dispatch_map_method(t.clone(), args.to_vec()));
    };
    let mut threaded = Vec::with_capacity(values.len());
    for value in values.iter() {
        let mut per_code = Vec::with_capacity(codes.len());
        for code in codes.iter() {
            let mut call_args = args.to_vec();
            call_args[0] = code.clone();
            match i.dispatch_map_method(value.clone(), call_args) {
                Ok(mapped) => per_code.push(mapped),
                Err(e) => return Some(Err(e)),
            }
        }
        threaded.push(Value::junction(code_kind, per_code));
    }
    Some(Ok(Value::junction(kind, threaded)))
}
