use super::*;

impl Interpreter {
    /// `.min`/`.max` with one of `:k`, `:v`, `:kv`, `:p`: every place that
    /// holds the extremum, not only the first. `entries` are the candidates
    /// with their places: an index for a list, a key for an associative or a
    /// Pair, whose VALUES are what is compared.
    // Cost: O(e) comparisons (and `:by` calls), e = entries.
    pub(crate) fn extremum_places(
        &mut self,
        entries: Vec<(Value, Value)>,
        by: Option<&Value>,
        want_max: bool,
        adverb: &str,
    ) -> Result<Value, RuntimeError> {
        let maps_key = by.is_some_and(|by| self.extrema_callable_arity(by) == 1);
        let mut best_rank: Option<Value> = None;
        let mut best: Vec<(Value, Value)> = Vec::new();
        for (place, value) in entries {
            if !crate::runtime::types::value_is_defined(&value) {
                continue;
            }
            let rank = match by {
                Some(by) if maps_key => self.call_sub_value(by.clone(), vec![value.clone()])?,
                _ => value.clone(),
            };
            let order = match (&best_rank, by) {
                (None, _) => None,
                (Some(current), Some(by)) if !maps_key => {
                    let order =
                        self.call_sub_value(by.clone(), vec![rank.clone(), current.clone()])?;
                    Some(order_to_int(&order))
                }
                (Some(current), _) => {
                    if by.is_none()
                        && let Some(err) =
                            crate::runtime::cmp_candidate_tie::cmp_candidate_tie(&rank, current)
                    {
                        return Err(err);
                    }
                    Some(crate::runtime::compare_values(&rank, current))
                }
            };
            match order {
                Some(0) => best.push((place, value)),
                Some(order) if (order > 0) != want_max => {}
                _ => {
                    best_rank = Some(rank);
                    best.clear();
                    best.push((place, value));
                }
            }
        }
        let mut out = Vec::with_capacity(best.len());
        for (place, value) in best {
            match adverb {
                "k" => out.push(place),
                "v" => out.push(value),
                "kv" => out.extend([place, value]),
                _ => out.push(Value::value_pair(place, value)),
            }
        }
        Ok(Value::array(out))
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
        // `+args`: a lone list or Range is its elements, one in a `$` variable
        // is a value of its own, and a Range among others is its endpoints.
        let values = match &positional[..] {
            [one] if value_is_rangey(one) => crate::runtime::utils::value_to_list(one),
            [one] => match one.as_list_items() {
                Some(items) => items.to_vec(),
                None => positional,
            },
            _ => positional,
        };
        crate::runtime::minmax_bounds::minmax_by(values.iter(), &mut |left, right| {
            if by_arity == 1 {
                let left = self.call_sub_value(by.clone(), vec![left.clone()])?;
                let right = self.call_sub_value(by.clone(), vec![right.clone()])?;
                Ok(crate::runtime::compare_values(&left, &right))
            } else {
                let order = self.call_sub_value(by.clone(), vec![left.clone(), right.clone()])?;
                Ok(order_to_int(&order))
            }
        })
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
