use super::*;
use crate::vm::vm_undefined_operands::is_undefined_operand;

impl Interpreter {
    /// Apply :k, :v, :kv, :p adverbs to min/max result.
    /// These return index/value/both/pair information about the extremum.
    pub(crate) fn apply_extrema_adverb(
        &self,
        args: &[Value],
        result: Value,
        _want_max: bool,
        adverb: Option<&str>,
    ) -> Result<Value, RuntimeError> {
        let adverb = match adverb {
            Some(a) => a,
            None => return Ok(result),
        };

        // Get the list items from the first positional arg. (Ranges are routed to
        // the Range-aware scalar path in `dispatch_min_max_method` /
        // `range_extrema_sub_form` and never reach here, so a plain List's
        // min/max with adverbs reports ALL matching indices as a list.)
        let positional: Vec<Value> = args
            .iter()
            .filter(|arg| {
                !matches!(arg.view(), ValueView::Pair(_, _))
                    && !matches!(arg.view(), ValueView::ValuePair(_, _))
            })
            .cloned()
            .collect();

        // A Hash is its Pairs (`%h.max(:k)` answers the key of the extremal
        // Pair, not an index); the :k/:v/:kv/:p answers then name keys.
        if positional.len() == 1
            && let ValueView::Hash(map) = positional[0].deref_container().view()
        {
            let pairs: Vec<(Value, Value)> = map
                .as_ref()
                .iter()
                .map(|(k, v)| (map.typed_key(k), v.clone()))
                .collect();
            // `result` is the extremal Pair; every Pair with an equal VALUE
            // is extremal as well (`%(a=>1, b=>5, c=>5).max(:k)` is `(b c)`).
            let extremal_value = match result.view() {
                ValueView::ValuePair(_, v) | ValueView::Pair(_, v) => (*v).clone(),
                _ => result.clone(),
            };
            let best: Vec<&(Value, Value)> = pairs
                .iter()
                .filter(|(_, v)| crate::runtime::compare_values(v, &extremal_value) == 0)
                .collect();
            let mut out = Vec::new();
            for (k, v) in best {
                match adverb {
                    "k" => out.push(k.clone()),
                    "v" => out.push(v.clone()),
                    "kv" => {
                        out.push(k.clone());
                        out.push(v.clone());
                    }
                    "p" => out.push(Value::value_pair(k.clone(), v.clone())),
                    _ => return Ok(result),
                }
            }
            return Ok(Value::array(out));
        }

        // Flatten list items
        let items: Vec<Value> = if positional.len() == 1 {
            if let Some(list) = positional[0].as_list_items() {
                list.to_vec()
            } else {
                positional
            }
        } else {
            positional
        };

        if items.is_empty() {
            return Ok(Value::array(vec![]));
        }

        // Find all indices matching the extremum
        let mut matching_indices = Vec::new();
        for (i, item) in items.iter().enumerate() {
            let cmp = crate::runtime::compare_values(item, &result);
            if cmp == 0 {
                matching_indices.push(i);
            }
        }

        match adverb {
            "k" => {
                let keys: Vec<Value> = matching_indices
                    .iter()
                    .map(|&i| Value::int(i as i64))
                    .collect();
                Ok(Value::array(keys))
            }
            "v" => {
                let vals: Vec<Value> = matching_indices.iter().map(|&i| items[i].clone()).collect();
                Ok(Value::array(vals))
            }
            "kv" => {
                let mut kvs = Vec::new();
                for &i in &matching_indices {
                    kvs.push(Value::int(i as i64));
                    kvs.push(items[i].clone());
                }
                Ok(Value::array(kvs))
            }
            "p" => {
                let pairs: Vec<Value> = matching_indices
                    .iter()
                    .map(|&i| Value::value_pair(Value::int(i as i64), items[i].clone()))
                    .collect();
                Ok(Value::array(pairs))
            }
            _ => Ok(result),
        }
    }




    /// Cost: O(e) comparisons (or `:by` calls), e = elements of the flattened
    /// arguments (a Range argument contributes its two endpoints).
    pub(super) fn builtin_minmax(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let by = args.iter().find_map(|arg| match arg.view() {
            ValueView::Pair(name, value) if name == "by" => Some(value.clone()),
            ValueView::ValuePair(key, value)
                if matches!(key.view(), ValueView::Str(name) if name.as_str() == "by") =>
            {
                Some(value.clone())
            }
            _ => None,
        });
        let mut positional: Vec<Value> = args
            .iter()
            .filter(|arg| {
                !matches!(arg.view(), ValueView::Pair(name, _) if name == "by")
                    && !matches!(arg.view(), ValueView::ValuePair(key, _) if matches!(key.view(), ValueView::Str(name) if name.as_str() == "by"))
            })
            .cloned()
            .collect();
        // A lone `Seq` is the list of the values, one of several is a value.
        if let [only] = positional.as_slice()
            && only.is_seq_value()
        {
            positional = Self::value_to_list(only);
        }

        // Resolve by-block arity before borrowing self mutably for the closure.
        let Some(by) = by else {
            return crate::runtime::minmax_bounds::minmax_of(positional.iter());
        };
        let by_arity = self.extrema_callable_arity(&by);
        minmax_by(&positional, &by, by_arity, |c, a| self.call_sub_value(c.clone(), a))
    }


}

/// Whether a value is a Range (any exclusivity) or GenericRange.
pub(crate) fn value_is_rangey(v: &Value) -> bool {
    matches!(
        v.view(),
        ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. }
    )
}

pub(crate) fn make_inclusive_range_value(left: Value, right: Value) -> Value {
    match (left.view(), right.view()) {
        (ValueView::Int(a), ValueView::Int(b)) => {
            crate::builtins::arith::range::int_range(a, b, false, false)
        }
        (ValueView::Int(a), ValueView::Num(b)) if b.is_infinite() && b.is_sign_positive() => {
            Value::range(a, i64::MAX)
        }
        (ValueView::Int(a), ValueView::Whatever) => Value::range(a, i64::MAX),
        (ValueView::Num(a), ValueView::Int(b)) if a.is_infinite() && a.is_sign_negative() => {
            Value::range(i64::MIN, b)
        }
        (ValueView::Str(a), ValueView::Str(b)) => Value::generic_range(
            Value::str_arc(a.clone()),
            Value::str_arc(b.clone()),
            false,
            false,
        ),
        (_, _) if left.is_numeric() && right.is_numeric() => {
            Value::generic_range(left.clone(), right.clone(), false, false)
        }
        (ValueView::Str(a), _) if right.is_numeric() => {
            Value::generic_range(Value::str_arc(a.clone()), right.clone(), false, false)
        }
        (_, ValueView::Str(b)) if left.is_numeric() => {
            Value::generic_range(left.clone(), Value::str_arc(b.clone()), false, false)
        }
        (_, ValueView::Sub(_)) | (ValueView::Sub(_), _) => {
            Value::generic_range(left, right, false, false)
        }
        // Other orderable endpoint types (notably Date) still form a
        // generic Raku Range. Returning Nil here made `minmax` silently
        // lose a valid result, and a subsequent assignment to a `Range:D`
        // variable reported a misleading missing-initializer error.
        _ => Value::generic_range(left, right, false, false),
    }
}

/// `minmax` with a `:by` block, which `call` runs: `by_arity` 1 is a sort-key
/// mapper, otherwise a comparator. Without one,
/// [`minmax_of`](crate::runtime::minmax_bounds::minmax_of) answers.
// Cost: O(e) calls of `by`, e = elements of the arguments, ranges included.
fn minmax_by<F>(
    positional: &[Value],
    by: &Value,
    by_arity: usize,
    mut call: F,
) -> Result<Value, RuntimeError>
where
    F: FnMut(&Value, Vec<Value>) -> Result<Value, RuntimeError>,
{
    let mut candidates = Vec::new();
    for arg in positional {
        if value_is_rangey(arg) {
            candidates.extend(crate::runtime::utils::value_to_list(arg));
        } else if let Some(items) = arg.as_list_items() {
            candidates.extend(items.iter().cloned());
        } else {
            candidates.push(arg.clone());
        }
    }
    candidates.retain(|value| !is_undefined_operand(value));
    let Some(first) = candidates.first() else {
        return crate::runtime::minmax_bounds::minmax_of(std::iter::empty());
    };
    let mut order = |left: &Value, right: &Value| -> Result<i32, RuntimeError> {
        if by_arity == 1 {
            let left = call(by, vec![left.clone()])?;
            let right = call(by, vec![right.clone()])?;
            Ok(crate::runtime::compare_values(&left, &right))
        } else {
            Ok(order_to_int(&call(by, vec![left.clone(), right.clone()])?))
        }
    };
    let (mut min, mut max) = (first, first);
    for value in &candidates[1..] {
        let below = order(value, min)?;
        let above = order(value, max)?;
        if below < 0 {
            min = value;
        }
        if above > 0 {
            max = value;
        }
    }
    crate::vm::vm_misc_typed_range::range_of_endpoints(min.clone(), max.clone(), false, false)
}

/// Convert an Order/Int/Num value from a comparator callback to an integer.
pub(super) fn order_to_int(result: &Value) -> i32 {
    match result.view() {
        ValueView::Int(n) => (n as i32).signum(),
        ValueView::Num(n) => {
            if n < 0.0 {
                -1
            } else if n > 0.0 {
                1
            } else {
                0
            }
        }
        ValueView::Enum {
            enum_type, value, ..
        } if enum_type.as_str() == "Order" => match value {
            crate::value::EnumValue::Int(n) => (*n as i32).signum(),
            _ => 0,
        },
        _ => result.to_f64() as i32,
    }
}
