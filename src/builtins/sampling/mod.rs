//! `pick`, `roll` and `pickpairs`: the one implementation of the sampling
//! methods (ADR-11276, remainder: the sampling methods).
//!
//! Rakudo declares `pick` and `roll` on `List`, `Range`, `Map`, `Bool`, `Any` and the
//! six quant hashes, and `pickpairs` on the quant hashes. The rows in
//! `method_table::collections::sampling` (which `method_table::answer_shapeless`
//! also reaches for a `Seq`, a lazy list or a shaped array) and the sub forms
//! call [`fn@pick`], [`fn@roll`] and [`fn@pickpairs`], so a count means the same
//! thing however the call arrives.
//!
//! The answer is random, so the table flags the rows `RANDOM`.

mod pick;
mod pickpairs;
pub(crate) mod range;
mod roll;

use crate::builtins::rng::builtin_rand;
use crate::value::{RuntimeError, Value, ValueView};

use num_traits::Signed;

/// Whether `arg` is the `Whatever` type object, which binds a count exactly as `*`
/// does (Rakudo's `multi method pick(Whatever)` takes both).
// Cost: O(1).
fn is_whatever_type(arg: &Value) -> bool {
    matches!(arg.view(), ValueView::Package(name) if name == crate::sym!("Whatever"))
}

/// Runs `f` on `arg`, with the `Whatever` type object replaced by `*` and a
/// list by its length.
// Cost: O(1) beyond `f` and [`list_count`].
fn with_count<T>(arg: &Value, f: impl FnOnce(&Value) -> T) -> T {
    if is_whatever_type(arg) {
        f(&Value::WHATEVER)
    } else if let Some(count) = list_count(arg) {
        f(&count)
    } else if let ValueView::Mixin(inner, _) = arg.view()
        && crate::value::types::is_built_in_number(inner)
    {
        // An allomorph (`.pick(<2>)`) or a number with a role.
        f(inner)
    } else {
        f(arg)
    }
}

/// The count a list-like `arg` stands for, its number of elements: a count is
/// coerced to `Int`, so `.pick(1..3)` picks three. `None` for any other count.
// Cost: O(1) (O(n) for a range of strings, n = its elements).
pub(crate) fn list_count(arg: &Value) -> Option<Value> {
    match arg.descalarize().view() {
        ValueView::Array(items, _) => Some(Value::int(items.len() as i64)),
        ValueView::Hash(map) => Some(Value::int(map.len() as i64)),
        _ if crate::builtins::is_infinite_range(arg) => Some(Value::num(f64::INFINITY)),
        _ if arg.is_range() => crate::builtins::method_table::numeric_range_elems(arg)
            .or_else(|| Some(Value::int(crate::runtime::value_to_list(arg).len() as i64))),
        _ => None,
    }
}

/// What `.pick` and `.roll` answer for a range without an end: there is no
/// even choice among its elements, so nothing is chosen. `None` for any other
/// receiver, and for a count that is code.
// Cost: O(1).
fn sample_of_endless_range(target: &Value, args: &[Value]) -> Option<Value> {
    if !target.is_range() {
        return None;
    }
    crate::value::flat::endless_range_number(target)?;
    match args {
        [] => Some(Value::NIL),
        [count] if !matches!(count.view(), ValueView::Sub(_) | ValueView::WeakSub(_)) => {
            Some(Value::seq(Vec::new()))
        }
        _ => None,
    }
}

/// `.pick` / `.pick($count)`; `None` declines (a Callable count, a receiver the
/// pure path cannot sample).
// Cost: see `pick::pick_one` and `pick::pick_n`.
pub(crate) fn pick(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let target = target.descalarize();
    if matches!(target.view(), ValueView::Bool(_)) {
        return Some(Err(bool_defined_error("pick", args.first())));
    }
    if let Some(nothing) = sample_of_endless_range(target, args) {
        return Some(Ok(nothing));
    }
    let result = match args {
        [] => pick::pick_one(target),
        [arg] => with_count(arg, |arg| pick::pick_n(target, arg)),
        _ => None,
    };
    // A picked Seq is not reproducible: its iterator is not deterministic.
    if let Some(Ok(picked)) = &result
        && let ValueView::Seq(body) = picked.view()
    {
        body.mark_nondeterministic();
    }
    result
}

/// `.roll` / `.roll($count)`; `None` declines.
// Cost: see `roll::roll_one` and `roll::roll_n`.
pub(crate) fn roll(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let target = target.descalarize();
    if matches!(target.view(), ValueView::Bool(_)) {
        return Some(Err(bool_defined_error("roll", args.first())));
    }
    if let Some(nothing) = sample_of_endless_range(target, args) {
        return Some(Ok(nothing));
    }
    match args {
        [] => roll::roll_one(target),
        [arg] => with_count(arg, |arg| roll::roll_n(target, arg)),
        _ => None,
    }
}

/// `.pickpairs` / `.pickpairs($count)` on a quant hash; `None` declines.
// Cost: see `pickpairs::pickpairs_one` and `pickpairs::pickpairs_n`.
pub(crate) fn pickpairs(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let target = target.descalarize();
    match args {
        [] => pickpairs::pickpairs_one(target),
        [arg] => with_count(arg, |arg| pickpairs::pickpairs_n(target, arg)),
        _ => None,
    }
}

/// One uniformly random element of `items`, `Nil` when there is none.
// Cost: O(1).
fn random_item(items: &[Value]) -> Value {
    if items.is_empty() {
        return Value::NIL;
    }
    let mut idx = (builtin_rand() * items.len() as f64) as usize;
    if idx >= items.len() {
        idx = items.len() - 1;
    }
    items[idx].clone()
}

/// One key of a `Mix`, chosen with probability proportional to its weight.
// Cost: O(n), n = elements.
pub(crate) fn sample_weighted_mix_key(items: &crate::value::MixData) -> Option<Value> {
    let mut total = 0.0;
    for weight in items.values() {
        if weight.is_finite() && *weight > 0.0 {
            total += weight.to_f64();
        }
    }
    if total <= 0.0 {
        return None;
    }
    let mut needle = builtin_rand() * total;
    for (key, weight) in items.iter() {
        if !weight.is_finite() || *weight <= 0.0 {
            continue;
        }
        if needle <= weight.to_f64() {
            return Some(items.typed_key(key));
        }
        needle -= weight.to_f64();
    }
    items
        .iter()
        .find_map(|(key, weight)| (*weight > 0.0).then(|| items.typed_key(key)))
}

/// One key of a `Bag`, chosen with probability proportional to its count.
// Cost: O(n), n = elements.
pub(crate) fn sample_weighted_bag_key(items: &crate::value::BagData) -> Option<Value> {
    use crate::runtime::utils::bigint_to_i128_sat;
    let mut total: i128 = 0;
    for count in items.values() {
        let count = bigint_to_i128_sat(count);
        if count > 0 {
            total = total.saturating_add(count);
        }
    }
    if total <= 0 {
        return None;
    }
    let needle_f = builtin_rand() * total as f64;
    let mut needle = needle_f as i128;
    if needle >= total {
        needle = total - 1;
    }
    for (key, count) in items.iter() {
        let count = bigint_to_i128_sat(count);
        if count <= 0 {
            continue;
        }
        if needle < count {
            return Some(items.typed_key(key));
        }
        needle -= count;
    }
    items
        .iter()
        .find_map(|(key, count)| count.is_positive().then(|| items.typed_key(key)))
}

/// `pick`/`roll` on a defined `Bool` has only `Bool:U` candidates in Rakudo.
// Cost: O(1).
fn bool_defined_error(method: &str, arg: Option<&Value>) -> RuntimeError {
    let arg_desc = arg.map_or(String::new(), |a| {
        format!("{}:D", crate::value::type_name::value_type_name(a))
    });
    crate::runtime::Interpreter::multi_no_match_exception(
        method,
        format!(
            "Cannot resolve caller {method}(Bool:D: {arg_desc}); none of these signatures matches:{}",
            crate::runtime::builtin_method_sigs::candidate_lines("Bool", method),
        ),
    )
}
