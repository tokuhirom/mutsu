use super::*;

impl Interpreter {
    /// `.minpairs` / `.maxpairs`: the receiver's `.pairs` whose value is the
    /// smallest / largest by `by` (default `cmp`), without the undefined ones.
    /// `by` is a comparator, or a sort key when it takes one argument.
    // Cost: O(p) comparisons or `by` calls, p = pairs of the receiver.
    pub(crate) fn dispatch_minmaxpairs(
        &mut self,
        target: Value,
        method: &str,
        by: Option<&Value>,
    ) -> Result<Value, RuntimeError> {
        // Every member of a `Setty` has the same value (`self.pairs`).
        let setty = match target.view() {
            ValueView::Set(..) => true,
            // A user class composing `Setty` answers its own `pairs`.
            ValueView::Instance { class_name, .. } => {
                by.is_none() && self.class_does_role(&class_name.resolve(), "Setty")
            }
            _ => false,
        };
        if setty {
            return self.call_method_with_values(target, "pairs", Vec::new());
        }
        // A lazy list that ends is read (`lazy_pull_whole`).
        if crate::builtins::methods_0arg::is_value_lazy(&target) {
            return Err(RuntimeError::cannot_lazy(method));
        }
        // A `Match` reads its positional captures, compared as the `Match`es
        // they are (#13195).
        let target = if target.is_match_instance() {
            self.call_method_with_values(target, "list", Vec::new())?
        } else {
            target
        };
        // The pairs of an `Array` or a `Hash` hold its element containers.
        let pairs = match self.try_element_container_producer(&target, "pairs", &[])? {
            Some(pairs) => pairs,
            None => self.call_method_with_values(target, "pairs", Vec::new())?,
        };
        let pairs = self.reify_or_consume_seq_target(pairs, "List")?;
        let by = by.map(|by| (by, self.extrema_callable_arity(by) == 1));
        let wanted = if method == "maxpairs" {
            std::cmp::Ordering::Greater
        } else {
            std::cmp::Ordering::Less
        };
        let mut best: Option<Value> = None;
        let mut out: Vec<Value> = Vec::new();
        for pair in crate::runtime::value_to_list(&pairs) {
            let value = match pair.view() {
                ValueView::Pair(_, value) | ValueView::ValuePair(_, value) => {
                    self.auto_fetch_proxy(&value.deref_container())?
                }
                _ => continue,
            };
            if !crate::runtime::types::value_is_defined(&value) {
                continue;
            }
            let key = match by {
                Some((by, true)) => self
                    .call_sub_value(by.clone(), vec![value])?
                    .deref_container(),
                _ => value,
            };
            let order = match (&best, by) {
                (None, _) => wanted,
                (Some(best), Some((by, false))) => {
                    let result =
                        self.call_sub_value(by.clone(), vec![key.clone(), best.clone()])?;
                    match crate::runtime::builtins_collection_minmax::answered_order(&result) {
                        Some(order) => order,
                        None => continue,
                    }
                }
                (Some(best), _) => super::sort::dispatched_cmp_ordering(self, &key, best)?,
            };
            if order == wanted {
                best = Some(key);
                out.clear();
                out.push(pair);
            } else if order == std::cmp::Ordering::Equal {
                out.push(pair);
            }
        }
        Ok(Value::array(out))
    }

    pub(in crate::runtime) fn dispatch_supply_running_extrema(
        &mut self,
        target: Value,
        method: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let ValueView::Instance { attributes, .. } = target.view() else {
            return Err(RuntimeError::new("Expected Supply instance"));
        };
        let values = if let Some(ValueView::Array(items, ..)) = attributes
            .as_map()
            .get(crate::sym!("values"))
            .map(Value::view)
        {
            items.to_vec()
        } else {
            Vec::new()
        };

        let build_supply = |vals: Vec<Value>| {
            let mut attrs = HashMap::new();
            attrs.insert("values".to_string(), Value::array(vals));
            attrs.insert("taps".to_string(), Value::array(Vec::new()));
            attrs.insert("live".to_string(), Value::FALSE);
            Value::make_instance(crate::sym!("Supply"), attrs)
        };

        let compare_or_key_fn = args.first().cloned();
        if let Some(ref fn_val) = compare_or_key_fn
            && !matches!(
                fn_val.view(),
                ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
            )
        {
            return Err(RuntimeError::new("must be code if specified"));
        }
        if values.is_empty() {
            return Ok(build_supply(Vec::new()));
        }

        // The running extremes are the per-tap state machine's, folded over
        // the values (#18579).
        let emitted = self.step_fold(method, args.to_vec(), values)?;
        Ok(build_supply(emitted))
    }
}
