use super::*;

impl Interpreter {
    /// Apply :k, :v, :kv, :p adverbs to min/max result.
    /// These return index/value/both/pair information about the extremum, and
    /// about every other element that compares the same (under `:by`, if any).
    // Cost: O(e) comparisons (or `:by` calls), e = elements.
    pub(crate) fn apply_extrema_adverb(
        &mut self,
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
        let by = args.iter().find_map(|arg| match arg.view() {
            ValueView::Pair(name, by) if name == "by" => Some(by.deref_container()),
            _ => None,
        });
        let maps_key = by
            .as_ref()
            .is_some_and(|by| self.extrema_callable_arity(by) == 1);
        let extremal_key = match &by {
            Some(by) if maps_key && crate::runtime::types::value_is_defined(&result) => {
                Some(self.call_sub_value(by.clone(), vec![result.clone()])?)
            }
            _ => None,
        };
        let mut matching_indices = Vec::new();
        for (i, item) in items.iter().enumerate() {
            let cmp = match (&by, &extremal_key) {
                // The fold leaves undefined elements out.
                (Some(_), _) if !crate::runtime::types::value_is_defined(item) => continue,
                (Some(by), Some(extremal)) => {
                    let key = self.call_sub_value(by.clone(), vec![item.clone()])?;
                    crate::runtime::compare_values(&key, extremal)
                }
                (Some(by), None) => {
                    let order =
                        self.call_sub_value(by.clone(), vec![item.clone(), result.clone()])?;
                    order_to_int(&order)
                }
                (None, _) => crate::runtime::compare_values(item, &result),
            };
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
