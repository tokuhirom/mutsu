//! The one body of the six binary set operators -- `(|)` `(&)` `(+)` `(.)`
//! `(-)` `(^)` -- shared by every form that exposes them: the `Set*`
//! opcodes and `apply_reduction_op` (`[op]`, `&infix:<op>`) (#9451).
//!
//! Each operator promotes both operands to the higher of their levels (Set <
//! Bag < Mix; `(+)` and `(.)` start at Bag), reads them there with the shared
//! operand coercions of `set_operand.rs`, combines them key by key, and then
//! gives the result the left operand's shape: its mutability, and its role
//! mixin when the result stayed at the left operand's own type.
use super::*;
use crate::value::{MixWeight, ValueMap};

/// A binary set operator.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SetOp {
    /// `(|)` / `∪`: the larger weight of each key.
    Union,
    /// `(&)` / `∩`: the smaller weight of each key both sides hold.
    Intersect,
    /// `(+)` / `⊎`: the sum of the weights.
    Addition,
    /// `(.)` / `⊍`: the product of the weights of each key both sides hold.
    Multiply,
    /// `(-)` / `∖`: the left weight less the right one.
    Diff,
    /// `(^)` / `⊖`: the distance between the weights.
    SymDiff,
}

impl SetOp {
    /// The operator an infix name spells, in either its ASCII or its Unicode
    /// form.
    pub(crate) fn from_op(op: &str) -> Option<Self> {
        Some(match op {
            "(|)" | "∪" => Self::Union,
            "(&)" | "∩" => Self::Intersect,
            "(+)" | "⊎" => Self::Addition,
            "(.)" | "⊍" => Self::Multiply,
            "(-)" | "∖" => Self::Diff,
            "(^)" | "⊖" => Self::SymDiff,
            _ => return None,
        })
    }

    /// The two routine names a user may override the operator under.
    pub(crate) fn routine_names(self) -> [&'static str; 2] {
        match self {
            Self::Union => ["infix:<(|)>", "infix:<∪>"],
            Self::Intersect => ["infix:<(&)>", "infix:<∩>"],
            Self::Addition => ["infix:<(+)>", "infix:<⊎>"],
            Self::Multiply => ["infix:<(.)>", "infix:<⊍>"],
            Self::Diff => ["infix:<(-)>", "infix:<∖>"],
            Self::SymDiff => ["infix:<(^)>", "infix:<⊖>"],
        }
    }

    /// The level the operator promotes to at the least.
    fn floor(self) -> SetLevel {
        match self {
            Self::Addition | Self::Multiply => SetLevel::Bag,
            _ => SetLevel::Set,
        }
    }

    /// The level `val` promotes this operator to. `(+)` alone also promotes
    /// on a QuantHash type object, which it then counts as an element
    /// (`Mix (+) Mix` is `mix(Mix, Mix)`); the other operators take the type
    /// object as a plain element (`(Bag) ∪ (Bag)` is `Set(Bag)`).
    fn operand_level(self, val: &Value) -> SetLevel {
        let level = set_level(val);
        match type_object_set_level(val) {
            Some(named) if self == Self::Addition => level.max(named),
            _ => level,
        }
    }

    /// The error for an operand that would have to reify an infinite list.
    /// `both_lists`: neither operand is a single item or a QuantHash.
    fn lazy_error(self, lazy_right: bool, both_lists: bool) -> RuntimeError {
        match self {
            Self::Addition | Self::Multiply => {
                RuntimeError::cannot_lazy_with_action("coerce", "Bag")
            }
            Self::Union if both_lists => {
                RuntimeError::cannot_lazy_with_action("union", "set")
            }
            Self::Diff if lazy_right => {
                RuntimeError::cannot_lazy_with_action("set difference", "Set")
            }
            _ => RuntimeError::cannot_lazy_with_action("coerce", "Set"),
        }
    }
}

/// Combine two key sets.
fn combine_sets(op: SetOp, a: HashSet<String>, b: HashSet<String>) -> HashSet<String> {
    match op {
        SetOp::Union | SetOp::Addition => {
            let mut a = a;
            a.extend(b);
            a
        }
        SetOp::Intersect | SetOp::Multiply => a.intersection(&b).cloned().collect(),
        SetOp::Diff => a.difference(&b).cloned().collect(),
        SetOp::SymDiff => a.symmetric_difference(&b).cloned().collect(),
    }
}

/// Combine two count maps; only positive counts survive.
fn combine_bags(
    op: SetOp,
    mut a: HashMap<String, BigInt>,
    b: HashMap<String, BigInt>,
) -> HashMap<String, BigInt> {
    match op {
        SetOp::Union => {
            for (k, v) in b {
                let e = a.entry(k).or_default();
                if v > *e {
                    *e = v;
                }
            }
        }
        SetOp::Addition => {
            for (k, v) in b {
                *a.entry(k).or_default() += v;
            }
        }
        SetOp::Intersect => a = keep_common(a, &b, |x, y| x.min(y).clone()),
        SetOp::Multiply => a = keep_common(a, &b, |x, y| x * y),
        SetOp::Diff => {
            for (k, v) in b {
                if let Some(e) = a.get_mut(&k) {
                    *e -= v;
                }
            }
        }
        SetOp::SymDiff => {
            for (k, v) in b {
                let e = a.entry(k).or_default();
                *e = (&*e - v).abs();
            }
        }
    }
    a.retain(|_, v| v.is_positive());
    a
}

/// Combine two weight maps; only non-zero weights survive.
fn combine_mixes(
    op: SetOp,
    mut a: HashMap<String, MixWeight>,
    b: HashMap<String, MixWeight>,
) -> HashMap<String, MixWeight> {
    use crate::builtins::mix_weight;
    match op {
        SetOp::Union => {
            for (k, v) in b {
                a.entry(k)
                    .and_modify(|e| *e = e.clone().max(v.clone()))
                    .or_insert(v);
            }
        }
        SetOp::Addition => {
            for (k, v) in b {
                let e = a.entry(k).or_insert(MixWeight::Int(0));
                *e = mix_weight::add(e.clone(), v);
            }
        }
        SetOp::Intersect => a = keep_common(a, &b, |x, y| x.clone().min(y.clone())),
        SetOp::Multiply => a = keep_common(a, &b, |x, y| mix_weight::mul(x.clone(), y.clone())),
        SetOp::Diff => {
            for (k, v) in b {
                let e = a.entry(k).or_insert(MixWeight::Int(0));
                *e = mix_weight::sub(e.clone(), v);
            }
        }
        SetOp::SymDiff => {
            for (k, v) in b {
                let e = a.entry(k).or_insert(MixWeight::Int(0));
                *e = mix_weight::sub(e.clone(), v);
            }
            for v in a.values_mut() {
                *v = v.clone().abs();
            }
        }
    }
    a.retain(|_, v| *v != 0.0);
    a
}

/// The keys both maps hold, weighed by `f` of the two weights.
fn keep_common<W>(
    a: HashMap<String, W>,
    b: &HashMap<String, W>,
    f: impl Fn(&W, &W) -> W,
) -> HashMap<String, W> {
    a.into_iter()
        .filter_map(|(k, x)| b.get(&k).map(|y| f(&x, y)).map(|w| (k, w)))
        .collect()
}

/// `left OP right` for a binary set operator, in every form.
// Cost: O(l + r), l/r = elements of the operands.
pub(crate) fn set_op_values(op: SetOp, left: &Value, right: &Value) -> Result<Value, RuntimeError> {
    let l = set_operand(left);
    let r = set_operand(right);
    crate::runtime::Interpreter::unhandled_failure_error(&l)?;
    crate::runtime::Interpreter::unhandled_failure_error(&r)?;
    let lazy_right = !is_lazy_set_operand(&l);
    if !lazy_right || is_lazy_set_operand(&r) {
        // Two lists are united element by element; any other pair is coerced.
        let is_list = |v: &Value| v.is_range() || is_lazy_set_operand(v) || v.as_list_items().is_some();
        return Err(op.lazy_error(lazy_right, is_list(&l) && is_list(&r)));
    }
    // A type object matches only the `Any:U` candidate of `(-)`, which takes
    // the difference of two Sets whatever the left operand is.
    if op == SetOp::Diff && crate::runtime::buf_elements::is_type_object(&right.deref_container()) {
        let mut originals = ValueMap::default();
        let a = coerce_to_set(&l, &mut originals);
        let b = coerce_to_set(&r, &mut originals);
        return Ok(Value::set_typed(combine_sets(op, a, b), originals));
    }
    // What is taken from a Mix is a Set, whatever weighs its pairs.
    let r = match op == SetOp::Diff && set_level(&l) == SetLevel::Mix {
        true => read_as_set(&r),
        false => r,
    };
    let level = op
        .operand_level(&l)
        .max(op.operand_level(&r))
        .max(op.floor());
    let mut originals = ValueMap::default();
    let result = match level {
        SetLevel::Set => {
            let a = coerce_to_set(&l, &mut originals);
            let taken = (op == SetOp::Diff)
                .then(|| items_taken_from_set(&r, &mut originals))
                .flatten();
            let b = taken.unwrap_or_else(|| coerce_to_set(&r, &mut originals));
            Value::set_typed(combine_sets(op, a, b), originals)
        }
        SetLevel::Bag => {
            let a = operand_bag_counts(&l, &mut originals)?;
            let b = operand_bag_counts(&r, &mut originals)?;
            Value::bag_typed_big(combine_bags(op, a, b), originals)
        }
        SetLevel::Mix => {
            let a = operand_mix_weights(&l, &mut originals)?;
            let b = operand_mix_weights(&r, &mut originals)?;
            Value::mix_with_original_keys(combine_mixes(op, a, b), originals)
        }
    };
    let mutable = if op == SetOp::SymDiff {
        set_sym_diff_mutability(&l, &r)
    } else {
        set_result_mutability(&l)
    };
    Ok(shape_result(op, left, &l, mutable, result))
}

/// `operand`, read as a Set where it is a list or a hash, beside a Bag or a Mix.
// Cost: O(1) for a QuantHash, else O(e), e = elements of the operand.
fn read_as_set(operand: &Value) -> Value {
    if set_level(operand) != SetLevel::Set || matches!(operand.view(), ValueView::Set(..)) {
        return operand.clone();
    }
    let mut originals = ValueMap::default();
    let elements = coerce_to_set(operand, &mut originals);
    // The elements go on into a Bag or a Mix, which holds them without a `$`.
    for elem in originals.values_mut() {
        *elem = elem.clone().deitemize_element();
    }
    Value::set_typed(elements, originals)
}

/// Whether `left OP ...` takes the items of a list as they are: `(-)` does from
/// what it reads as a Set, a nested list being one element. From a Bag or a Mix
/// it takes the elements of the nested lists too.
// Cost: O(1).
pub(crate) fn takes_items_whole(op: SetOp, left: &Value) -> bool {
    op == SetOp::Diff && set_level(&set_operand(left)) == SetLevel::Set
}

/// The operands of a chain as Rakudo reads them: a list or a hash is a Set
/// before a Bag or a Mix beside it raises the level, so what its pairs hold
/// only selects them. `infix:<(-)>(%(a => 5), <c>, bag(<x>))` is `Bag(a)`.
/// `(|)` and `(&)` go from left to right and weigh the pairs behind the first
/// Bag or Mix. `(+)`, `(.)` and the binary forms weigh all of them.
// Cost: O(k), k = operands, plus O(n) for the n elements of those read so.
fn read_as_sets_first(op: SetOp, operands: &[Value]) -> std::borrow::Cow<'_, [Value]> {
    let first_weighed = operands.iter().position(|v| set_level(v) != SetLevel::Set);
    let as_sets = match (op, first_weighed) {
        (SetOp::Addition | SetOp::Multiply, _) | (_, None) => 0,
        _ if operands.len() < 3 => 0,
        (SetOp::Union | SetOp::Intersect, Some(first)) => first,
        (SetOp::Diff | SetOp::SymDiff, Some(_)) => operands.len(),
    };
    if as_sets == 0 {
        return operands.into();
    }
    let read = |(at, operand): (usize, &Value)| match at < as_sets {
        true => read_as_set(operand),
        false => operand.clone(),
    };
    operands.iter().enumerate().map(read).collect()
}

/// A set operator over three or more operands, in every form: one call, not a
/// fold of its binary form. Every operand is read at the highest level among
/// them (see [`read_as_sets_first`] for one without weights of its own), and `(^)` takes the distance between the two largest weights of a key.
// Cost: O(n), n = elements of all operands.
pub(crate) fn set_op_chain(op: SetOp, args: &[Value]) -> Result<Value, RuntimeError> {
    debug_assert!(!args.is_empty());
    let operands: Vec<Value> = args.iter().map(set_operand).collect();
    for operand in &operands {
        crate::runtime::Interpreter::unhandled_failure_error(operand)?;
    }
    if operands.iter().any(is_lazy_set_operand) {
        return Err(op.lazy_error(false, false));
    }
    let read = read_as_sets_first(op, &operands);
    let result = if op == SetOp::SymDiff {
        set_sym_diff_multi(&read)?
    } else {
        let levels = operands.iter().map(|v| op.operand_level(v));
        let level = levels.max().unwrap_or(op.floor()).max(op.floor());
        let mut originals = ValueMap::default();
        match level {
            SetLevel::Set => {
                let sets = read.iter().map(|v| coerce_to_set(v, &mut originals));
                let set = sets.reduce(|a, b| combine_sets(op, a, b));
                Value::set_typed(set.unwrap_or_default(), originals)
            }
            SetLevel::Bag => {
                let bags: Vec<_> = read
                    .iter()
                    .map(|v| operand_bag_counts(v, &mut originals))
                    .collect::<Result<_, _>>()?;
                let bag = bags.into_iter().reduce(|a, b| combine_bags(op, a, b));
                Value::bag_typed_big(bag.unwrap_or_default(), originals)
            }
            SetLevel::Mix => {
                let mixes: Vec<_> = read
                    .iter()
                    .map(|v| operand_mix_weights(v, &mut originals))
                    .collect::<Result<_, _>>()?;
                let mix = mixes.into_iter().reduce(|a, b| combine_mixes(op, a, b));
                Value::mix_with_original_keys(mix.unwrap_or_default(), originals)
            }
        }
    };
    let first = &operands[0];
    let mutable = set_result_mutability(first);
    if matches!(op, SetOp::Diff | SetOp::SymDiff) {
        // The result is of a core type, and a mutable one only when the first
        // operand is: a subclass, a role or an element type is left behind.
        let of_core_type = crate::value::quanthash_render::quanthash_type_name(first)
            .is_some_and(|name| matches!(&*name, "SetHash" | "BagHash" | "MixHash"));
        return Ok(with_set_mutability(
            result,
            mutable && of_core_type && !args[0].descalarize().is_mixin_value(),
        ));
    }
    Ok(shape_result(op, &args[0], first, mutable, result))
}

/// Give a freshly built result the left operand's shape.
///
/// - **Mutability** follows the left operand (a SetHash on the left makes a
///   SetHash); `(^)` additionally demotes to an immutable Set when the right
///   operand is not a QuantHash (see [`set_sym_diff_mutability`]).
/// - **A role mixin** on the left operand carries over when the result is of
///   the left operand's own type: Rakudo builds that result by cloning the
///   left operand, so `SetHash+{R} ∪ set(3)` is a `SetHash+{R}`, while a
///   promotion (`SetHash+{R} ∪ bag(1)`) builds a fresh `BagHash`. The one
///   exception is `(+)` on a mutable Bag, which Rakudo always builds fresh.
/// - **A QuantHash subclass** on the left (`class Foo is Bag`, `class M is
///   Mix`) is the result's type whenever the result stays at the left
///   operand's level, whatever the right operand is: `M (.) mix(...)` is an
///   `M`, while `S (+) S` of a `Set` subclass promotes to a plain `Bag`
///   (rakudo; roast S02-types/bag.t, rakudo#5190; Clifford, #21554).
fn shape_result(
    op: SetOp,
    left: &Value,
    l: &Value,
    mutable: bool,
    result: Value,
) -> Value {
    let result = with_set_mutability(result, mutable);
    let level = set_level(&result);
    if let ValueView::Mixin(_, mixins) = left.descalarize().view()
        && mixins.keys().any(|k| k.starts_with("__mutsu_role__"))
        && is_quanthash_instance(l)
        && set_level(l) == level
        && set_result_mutability(l) == mutable
        && !(op == SetOp::Addition && mutable && level == SetLevel::Bag)
    {
        return Value::mixin_with_state(result, mixins.as_ref().clone());
    }
    if let ValueView::Instance {
        class_name: lc,
        attributes: la,
        ..
    } = left.descalarize().view()
        && la.contains_key(crate::symbol::wk::baggy_data())
        && set_level(l) == level
    {
        let mut attrs = HashMap::new();
        attrs.insert("__baggy_data__".to_string(), result);
        return Value::make_instance(lc, attrs);
    }
    result
}
