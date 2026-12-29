//! The lazy step's refusals (ADR-13891): what a counting, ordering or
//! sampling method answers on a lazy receiver instead of reifying it.
//!
//! Rakudo checks `is-lazy` before it iterates, so these methods never run
//! the sequence. They answer a `Failure` of `X::Cannot::Lazy` naming the
//! method and the type it would have reified onto (`.sum` onto a `Seq`),
//! and `tail` and a counted `roll` die with it. A receiver that is not
//! lazy (a plain `gather`, a pipe over a finite source) goes on to the
//! reify rule (`lazy_pull::reification`) and is answered from its elements.

use crate::runtime::Interpreter;
use crate::runtime::utils::{cannot_lazy_exception, cannot_lazy_failure_onto};
use crate::symbol::Symbol;
use crate::value::{LazyList, RuntimeError, Value};
use std::sync::OnceLock;

type Answer = Option<Result<Value, RuntimeError>>;

/// A receiver-state refusal attached to a method name. These are checked
/// before the ordinary row on a lazy receiver, including when a method call
/// enters through the interpreter or a routine enters through the sub form.
struct RefusalRow {
    name: &'static str,
    /// How the message spells the action, and the type it reifies onto.
    onto: Option<(&'static str, &'static str)>,
}

static REFUSALS: &[RefusalRow] = &[
    RefusalRow {
        name: "Bag",
        onto: None,
    },
    RefusalRow {
        name: "BagHash",
        onto: None,
    },
    RefusalRow {
        name: "Mix",
        onto: None,
    },
    RefusalRow {
        name: "MixHash",
        onto: None,
    },
    RefusalRow {
        name: "Set",
        onto: None,
    },
    RefusalRow {
        name: "SetHash",
        onto: None,
    },
    RefusalRow {
        name: "categorize",
        onto: Some((".categorize", "Hash[Mu,Mu,Any]")),
    },
    RefusalRow {
        name: "classify",
        onto: Some(("classify", "Hash[Mu,Mu,Any]")),
    },
    RefusalRow {
        name: "combinations",
        onto: None,
    },
    RefusalRow {
        name: "max",
        onto: None,
    },
    RefusalRow {
        name: "min",
        onto: None,
    },
    RefusalRow {
        name: "minmax",
        onto: None,
    },
    RefusalRow {
        name: "permutations",
        onto: None,
    },
    RefusalRow {
        name: "sort",
        onto: None,
    },
];

/// The one indexed receiver-state decision for the eager methods that reject
/// an unbounded source. A non-lazy receiver does not need a name lookup.
// Cost: O(1) after the first name lookup per thread, plus one lazy-state probe.
pub(crate) fn error(method: &str, target: &Value) -> Option<RuntimeError> {
    if !Interpreter::is_lazy_for_coerce(target) {
        return None;
    }
    // A range knows its bounds without being read.
    if matches!(method, "min" | "max" | "minmax") && target.is_range() {
        return None;
    }
    let method = Symbol::intern(method);
    let name_index = super::table::name_index(method)?;
    static ROW_IDS: OnceLock<Vec<u8>> = OnceLock::new();
    let row_ids = ROW_IDS.get_or_init(|| {
        let mut ids = vec![u8::MAX; super::table_const::NAMES.len()];
        for (id, refusal) in REFUSALS.iter().enumerate() {
            if let Ok(index) = super::table_const::NAMES.binary_search(refusal.name) {
                ids[index] = id as u8;
            }
        }
        ids
    });
    let row = REFUSALS.get(*row_ids.get(name_index)? as usize)?;
    Some(match row.onto {
        Some((action, onto)) => RuntimeError::cannot_lazy_with_action(action, onto),
        None => for_method(row.name, target),
    })
}

/// The `X::Cannot::Lazy` a method that has to reify `target` dies with, in
/// rakudo's words: a QuantHash coercion names the type it builds, `sort` the
/// type it reifies onto, any other method only itself.
// Cost: O(1).
pub(crate) fn for_method(method: &str, target: &Value) -> RuntimeError {
    match method {
        "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash" => {
            RuntimeError::cannot_lazy_what(method)
        }
        "collate" => RuntimeError::cannot_lazy_action("sort"),
        "fmt" => RuntimeError::cannot_lazy_action(".fmt"),
        "Capture" => {
            RuntimeError::cannot_lazy_with_action("create a Capture from", list_type(target))
        }
        "sort" if target.is_range() => RuntimeError::cannot_lazy_action(method),
        "sort" => RuntimeError::cannot_lazy_with_action(".sort", list_type(target)),
        _ => RuntimeError::cannot_lazy(method),
    }
}

/// `.sort` of an endless ascending range is the range's own `Seq`, still lazy:
/// it is sorted already. `None` for any other receiver, and where a comparator
/// is given.
// Cost: O(1).
pub(crate) fn sorted_range(method: &str, target: &Value, args: &[Value]) -> Option<Value> {
    if method != "sort" || !target.is_range() || args.iter().any(|arg| arg.as_sub().is_some()) {
        return None;
    }
    let list = crate::runtime::unbounded_range::lazy_list(target)
        .or_else(|| crate::runtime::unbounded_range::without_first(target))?;
    Some(Value::lazy_list(crate::gc::Gc::new(list)))
}

/// The refusal of `rotate`, which `List` spells without the dot.
// Cost: O(1).
pub(crate) fn rotate(target: &Value) -> Option<RuntimeError> {
    if !Interpreter::is_lazy_for_coerce(target) {
        return None;
    }
    let what = reported_type(target);
    let action = if what == "List" { "rotate" } else { ".rotate" };
    Some(RuntimeError::cannot_lazy_with_action(action, what))
}

/// [`reported_type`] for a method that reads a `Seq` through its `.list`.
// Cost: O(1).
fn list_type(target: &Value) -> &'static str {
    match reported_type(target) {
        "Array" => "Array",
        _ => "List",
    }
}

/// The type a lazy receiver reports (`Seq`, `List` or `Array`), which
/// Rakudo names as the type the refused method would reify onto.
// Cost: O(1).
fn reported_type(target: &Value) -> &'static str {
    match crate::value::type_name::value_type_name(target) {
        "Array" => "Array",
        "List" => "List",
        _ => "Seq",
    }
}

/// `sum` and `reverse`: a `Failure` naming the receiver's own type.
/// `List.reverse` spells its action without the dot, as Rakudo's does.
// Cost: O(1).
pub(super) fn sum(
    _interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Answer {
    sum_reverse(target, list, args, "sum")
}

/// See [`sum`].
// Cost: O(1).
pub(super) fn reverse(
    _interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Answer {
    sum_reverse(target, list, args, "reverse")
}

/// The answer of [`sum`] and [`reverse`]; `None` for another method and for a
/// list that ends.
// Cost: O(1).
pub(crate) fn sum_reverse(target: &Value, list: &LazyList, args: &[Value], method: &str) -> Answer {
    if !matches!(method, "sum" | "reverse") || !args.is_empty() || !list.is_lazy_now() {
        return None;
    }
    let what = reported_type(target);
    let action = if method == "reverse" && what == "List" {
        "reverse".to_string()
    } else {
        format!(".{method}")
    };
    Some(Ok(cannot_lazy_failure_onto(&action, what)))
}

/// `pick` and `roll`: Rakudo reads a `Seq` through its `.list`, so the type
/// is `List` there. A counted `roll` dies with the exception instead.
// Cost: O(1).
pub(super) fn pick(
    _interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Answer {
    sample(target, list, args, "pick")
}

/// See [`pick`].
// Cost: O(1).
pub(super) fn roll(
    _interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Answer {
    sample(target, list, args, "roll")
}

// Cost: O(1).
fn sample(target: &Value, list: &LazyList, args: &[Value], method: &str) -> Answer {
    if args.len() > 1 || !list.is_lazy_now() {
        return None;
    }
    let what = list_type(target);
    let action = format!(".{method} from");
    if method == "roll" && !args.is_empty() {
        return Some(Err(RuntimeError::from_exception_value(
            cannot_lazy_exception(&action, what),
        )));
    }
    Some(Ok(cannot_lazy_failure_onto(&action, what)))
}

/// `elems`, and `Numeric`/`Int`, which count through `elems`.
// Cost: O(1).
pub(super) fn elems(
    _interp: &mut Interpreter,
    _target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Answer {
    // More permutations than Rakudo makes still have a number.
    if let Some(count) = list.refused_permutations().filter(|_| args.is_empty()) {
        return Some(Ok(count.clone()));
    }
    count(list, args, ".elems")
}

/// `end`: a `Seq`'s is a `Failure`; `List.end` is `self.elems - 1`, whose
/// arithmetic throws the `.elems` `Failure`, so a `List` or `Array` dies.
// Cost: O(1).
pub(super) fn end(
    _interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Answer {
    if reported_type(target) == "Seq" {
        return count(list, args, ".end");
    }
    (args.is_empty() && list.is_lazy_now()).then(|| {
        Err(RuntimeError::from_exception_value(cannot_lazy_exception(
            ".elems", "",
        )))
    })
}

// Cost: O(1).
fn count(list: &LazyList, args: &[Value], action: &str) -> Answer {
    (args.is_empty() && list.is_lazy_now()).then(|| Ok(cannot_lazy_failure_onto(action, "")))
}

/// `tail`, with or without a count, dies: Rakudo's `Cannot tail a lazy list`.
/// `.tail(*-2)` skips two instead (`Interpreter::lazy_stream`).
// Cost: O(1).
pub(super) fn tail(
    _interp: &mut Interpreter,
    _target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Answer {
    if args.len() > 1
        || !list.is_lazy_now()
        || matches!(args, [count] if matches!(count.view(), crate::value::ValueView::Sub(_)))
    {
        return None;
    }
    Some(Err(RuntimeError::from_exception_value(
        cannot_lazy_exception("tail", ""),
    )))
}
