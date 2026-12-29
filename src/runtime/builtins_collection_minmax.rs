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
                    match answered_order(&order) {
                        Some(order) => Some(order as i32),
                        None => continue,
                    }
                }
                (Some(current), _) => {
                    if by.is_none()
                        && let Some(err) =
                            crate::runtime::cmp_candidate_tie::cmp_candidate_tie(&rank, current)
                    {
                        return Err(err);
                    }
                    Some(self.order_by_cmp(&rank, current)?)
                }
            };
            match order {
                // A junction's order is one of orders, which is not `Same`.
                Some(0)
                    if best_rank.iter().chain([&rank]).any(
                        crate::runtime::default_order::is_junction,
                    ) => {}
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
        let (by, mut positional) = super::builtins_collection_extrema::split_by_argument(args);
        // A lone `Seq` is the list of the values, one of several is a value.
        if let [only] = positional.as_slice()
            && only.is_seq_value()
        {
            positional = Self::value_to_list(only);
        }

        // Resolve by-block arity before borrowing self mutably for the closure.
        let Some(by) = by else {
            return self.minmax_of(positional.iter());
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
        let mut order = ByOrder {
            interp: self,
            by,
            maps_key: by_arity == 1,
        };
        let range = crate::runtime::minmax_bounds::minmax_by(values.iter(), &mut order)?;
        self.thread_range_ends(range)
    }


}

/// The `:by` of a `minmax`: a sort key of one value, or a comparator of two.
struct ByOrder<'i> {
    interp: &'i mut Interpreter,
    by: Value,
    maps_key: bool,
}

impl crate::runtime::minmax_bounds::MinmaxOrder for ByOrder<'_> {
    fn key(&mut self, value: &Value) -> Result<Value, RuntimeError> {
        if self.maps_key {
            self.interp
                .call_sub_value(self.by.clone(), vec![value.clone()])
        } else {
            Ok(value.clone())
        }
    }

    fn compare(&mut self, left: &Value, right: &Value) -> Result<i32, RuntimeError> {
        if self.maps_key {
            return self.interp.order_by_cmp(left, right);
        }
        let order = self
            .interp
            .call_sub_value(self.by.clone(), vec![left.clone(), right.clone()])?;
        Ok(answered_order(&order).map_or(0, |order| order as i32))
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

/// What a comparator's answer says of its first argument. Only an `Order`
/// says anything: rakudo's `min` and `max` look for `Less`, `More` and
/// `Same`, so a number or a `Bool` picks neither value.
// Cost: O(1).
pub(super) fn answered_order(result: &Value) -> Option<std::cmp::Ordering> {
    result.with_deref(|answer| match answer.view() {
        ValueView::Enum {
            enum_type, value, ..
        } if enum_type == crate::sym!("Order") => Some(value.as_i64().cmp(&0)),
        _ => None,
    })
}
