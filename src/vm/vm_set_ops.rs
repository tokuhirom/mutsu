use super::*;
use crate::value::ValueMap;

impl Interpreter {
    pub(crate) fn is_failure_value(value: &Value) -> bool {
        crate::value::failure_class::is_failure_value(value)
    }

    fn hash_contains(&mut self, hash: &ValueMap, needle: &Value, whole: &Value) -> bool {
        if let Some(info) = self.types.container_type_metadata(whole)
            && let Some(key_type) = info.key_type
        {
            if key_type != "Any" && key_type != "Mu" && !self.type_matches_value(&key_type, needle)
            {
                return false;
            }
            // An object hash stores `.WHICH` keys: membership is by key
            // object identity, so `13 ∈ %objh` finds the Int key while
            // `"13"` does not.
            let which = self.which_key(needle);
            return hash.get(&which).is_some_and(|v| v.truthy());
        }
        if !matches!(needle.view(), ValueView::Str(_)) {
            // Plain Hash keys are Str by default.
            return false;
        }
        // A Hash coerces to a Set of the keys whose values are truthy (that is
        // how `.Set` and set membership treat it), so a key mapped to a falsy
        // value (`0`, `Nil`, `""`) is NOT a member: `%(:a, b => 0) ∋ "b"` is
        // False, matching `enum Foo «a b»; Foo.enums ∋ "a"` (a => 0).
        hash.get(&needle.to_string_value())
            .is_some_and(|v| v.truthy())
    }

    /// Cost: O(e) on a list/array RHS, e = its elements (a linear `===` scan that
    /// stops at the first hit, no Set is built); O(1) expected on a
    /// Set/Bag/Mix/Hash (one hash probe) or an integer Range.
    fn set_contains(&mut self, container: &Value, needle: &Value) -> bool {
        // ADR-0058: `"x" (elem) @xs.map({...})` tests membership in the MAPPED
        // elements, which `as_list_items` below reads through pure code.
        // Membership is a Bool, so a callback that throws here is reported as
        // "not a member" rather than propagated -- the same shape every other
        // pure predicate in this file uses.
        let _ = self.reify_map_grep_seq(container);
        // ADR-0040 slices 1-2: the container is the RECEIVER of this membership
        // test, so its own element-itemization is not part of the question --
        // `my @e = 2, 1..2` makes `@e[1]` a `Scalar(Range)`, and
        // `@e[0] (elem) @e[1]` must still decompose it as a Range. (The NEEDLE
        // is deliberately left alone: a `Set`'s members keep their itemization
        // in raku -- `Set.new($[1, 2])` -- so membership by `.WHICH` has to see
        // the value exactly as it was stored.)
        let container = container.descalarize();
        // A scalar-held aggregate share has both wrappers: the outer Scalar
        // carries itemization and the inner ContainerRef carries aliasing.
        // Membership must inspect the aggregate behind both, just as method
        // dispatch and indexed mutation do.
        let container = if container.is_container_ref() {
            container.deref_container()
        } else {
            container.clone()
        };
        // A role mixin wraps the container without replacing it, so `%h does R`
        // is a `Hash+{R}` whose membership test is still over the hash's keys.
        // Gated on the tag probe so the common non-mixin container pays nothing.
        let container = if container.is_mixin_value() {
            crate::runtime::utils::strip_quanthash_mixin(&container).clone()
        } else {
            container
        };
        // Set/Bag/Mix stores are `.WHICH`-keyed: membership is element
        // identity (`===`), so `<1> ∈ (1,).Set` is False (IntStr vs Int)
        // and `"1" ∈ (1,).Set` is False (Str vs Int) — matching Rakudo.
        // Stores are keyed by the element's `.WHICH`, so a user-defined `WHICH`
        // decides membership — resolve it before keying (`which_identity`).
        self.warm_which_identity(needle);
        let (key, _) = crate::runtime::utils::quanthash_elem_entry(needle);
        match container.view() {
            ValueView::Set(s, _) => s.contains(&key),
            ValueView::Bag(b, _) => b.get(&key).is_some_and(num_traits::Signed::is_positive),
            ValueView::Mix(m, _) => m.get(&key).is_some_and(|weight| *weight != 0.0),
            ValueView::Hash(h) => self.hash_contains(&h, needle, &container),
            _ if container.as_list_items().is_some() => container
                .as_list_items()
                .unwrap()
                .iter()
                // `∈`/`(elem)` coerces its RHS to a Set and tests membership by
                // `===` (object identity / `.WHICH`), NOT by stringification.
                // So `42 ∈ < 42 >` is False (Int vs the IntStr allomorph) and
                // `"1" ∈ (1,)` is False (Str vs Int) — matching Rakudo.
                .any(|item| crate::runtime::utils::values_identical(item, needle)),
            _ if container.is_range() => range_contains(&container, needle),
            // A non-Iterable, non-QuantHash RHS (a bare Str/Int/Num/...) still
            // coerces to a Set via `.Set` -- but as a Set of exactly that one
            // value, not of its characters/digits. `Any` (an undefined type
            // object) coerces to the empty Set instead, matching the
            // `union_insert_set_elem` seed rule above.
            _ if container.is_any_type_object() => false,
            _ => crate::runtime::utils::values_identical(&container, needle),
        }
    }

    pub(crate) fn eval_set_elem_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        if Self::is_failure_value(&left) || Self::is_failure_value(&right) {
            return Err(RuntimeError::new("Exception"));
        }
        let dispatch_left = left.clone();
        let dispatch_right = right.clone();
        for name in ["infix:<(elem)>", "infix:<∈>"] {
            if let Some(result) = self.try_user_infix(name, &dispatch_left, &dispatch_right)? {
                return Ok(result);
            }
        }
        refuse_lazy_collection(&right)?;
        let result = self.set_contains(&right, &left);
        Ok(Value::truth(result))
    }

    pub(crate) fn eval_set_cont_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        if Self::is_failure_value(&left) || Self::is_failure_value(&right) {
            return Err(RuntimeError::new("Exception"));
        }
        let dispatch_left = left.clone();
        let dispatch_right = right.clone();
        for name in ["infix:<(cont)>", "infix:<∋>"] {
            if let Some(result) = self.try_user_infix(name, &dispatch_left, &dispatch_right)? {
                return Ok(result);
            }
        }
        refuse_lazy_collection(&left)?;
        let result = self.set_contains(&left, &right);
        Ok(Value::truth(result))
    }

    /// Pop the two operands of a set operator, reifying a not-yet-read `Seq`
    /// source (`.map` / `.grep` run lazily) so the set coercion sees its
    /// elements instead of the empty prefix. Non-consuming, like `.cache`.
    // Cost: O(e) once per pending Seq operand, e = its elements; O(1) otherwise.
    pub(super) fn pop_set_operands(&mut self) -> Result<(Value, Value), RuntimeError> {
        let (left, right) = self.pop_set_operands_unwalked()?;
        self.walk_set_operands(left, right)
    }

    /// The two operands of a set operator as the program wrote them: popped,
    /// with a pending `.map`/`.grep` Seq run, but not yet read as element
    /// lists. A user override of the operator (ADR-0071) takes these.
    // Cost: O(e) once per pending Seq operand, e = its elements; O(1) otherwise.
    pub(super) fn pop_set_operands_unwalked(&mut self) -> Result<(Value, Value), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        for v in [&left, &right] {
            if let ValueView::Seq(body) = v.view()
                && body.needs_touch()
            {
                let body = std::sync::Arc::clone(&body);
                self.reify_seq_body(&body)?;
            }
        }
        Ok((left, right))
    }

    /// [`Self::pop_set_operands`] after the operands are popped: the operands
    /// read as the element lists the built-in operator walks.
    // Cost: O(e) for a list or a user `Iterable` instance, e = its elements; O(1) otherwise.
    pub(super) fn walk_set_operands(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<(Value, Value), RuntimeError> {
        // A user `Iterable` instance is a set operand through its elements.
        let left = self.iterable_instance_elements(left)?;
        let right = self.iterable_instance_elements(right)?;
        // A multi-dimensional shaped array is one through its leaves (#14308).
        let shaped =
            |v: Value| crate::value::shaped_array::shaped_array_leaves_list(&v).unwrap_or(v);
        let (left, right) = (shaped(left), shaped(right));
        // The members are the values of the `Proxy`s among the elements.
        let left = match self.list_with_proxies_fetched(&left) {
            Some(fetched) => fetched?,
            None => left,
        };
        let right = match self.list_with_proxies_fetched(&right) {
            Some(fetched) => fetched?,
            None => right,
        };
        // Every set operator walks its operands, and may run user code over
        // them (an element's `.WHICH`), so a shared Array/Hash operand is read
        // as a snapshot (ADR-0068 §20).
        Ok((
            crate::value::container_read::read_operand(left),
            crate::value::container_read::read_operand(right),
        ))
    }

    /// Cost: see `set_contains` -- O(e) on a list RHS, O(1) on a Set/Bag/Mix/Hash.
    pub(super) fn exec_set_elem_op(&mut self) -> Result<(), RuntimeError> {
        let (left, right) = self.pop_set_operands()?;
        let result = self.eval_binary_with_junctions(left, right, Self::eval_set_elem_values)?;
        self.stack.push(result);
        Ok(())
    }

    /// Cost: see `set_contains` -- O(e) on a list LHS, O(1) on a Set/Bag/Mix/Hash.
    pub(super) fn exec_set_cont_op(&mut self) -> Result<(), RuntimeError> {
        let (left, right) = self.pop_set_operands()?;
        let result = self.eval_binary_with_junctions(left, right, Self::eval_set_cont_values)?;
        self.stack.push(result);
        Ok(())
    }

    /// The six binary set opcodes (`SetUnion`, `SetIntersect`, `SetAddition`,
    /// `SetMultiply`, `SetDiff`, `SetSymDiff`): a user override of the
    /// operator first (ADR-0071), then the one body every form of the
    /// operator shares, `runtime::set_op_values`.
    // Cost: O(l + r), l/r = elements of the operands.
    pub(super) fn exec_set_binary_op(
        &mut self,
        op: runtime::SetOp,
        unicode: bool,
    ) -> Result<(), RuntimeError> {
        let (left, right) = self.pop_set_operands_unwalked()?;
        let name = op.routine_names()[usize::from(unicode)];
        // The override sees the operands themselves: an `Iterable` instance
        // (Red's `ResultSeq`) is not yet its elements.
        if let Some(result) = self.try_user_infix(name, &left, &right)? {
            self.stack.push(result);
            return Ok(());
        }
        let (left, right) = self.walk_set_operands(left, right)?;
        self.stack.push(runtime::set_op_values(op, &left, &right)?);
        Ok(())
    }
}

fn integral_bigint(value: &Value) -> Option<num_bigint::BigInt> {
    match value.view() {
        ValueView::Int(i) => Some(num_bigint::BigInt::from(i)),
        ValueView::BigInt(i) => Some((**i).clone()),
        ValueView::Num(n)
            if n.fract() == 0.0
                && n.is_finite()
                && n >= i64::MIN as f64
                && n <= i64::MAX as f64 =>
        {
            Some(num_bigint::BigInt::from(n as i64))
        }
        ValueView::Rat(n, d) if d != 0 && n % d == 0 => Some(num_bigint::BigInt::from(n / d)),
        _ => None,
    }
}

fn range_contains(range: &Value, needle: &Value) -> bool {
    match range.view() {
        ValueView::Range(start, end) => {
            if let Some(v) = integral_bigint(needle) {
                let min = num_bigint::BigInt::from(start);
                let max = num_bigint::BigInt::from(end);
                v >= min && v <= max
            } else {
                false
            }
        }
        ValueView::RangeExcl(start, end) => {
            if let Some(v) = integral_bigint(needle) {
                let min = num_bigint::BigInt::from(start);
                let max = num_bigint::BigInt::from(end);
                v >= min && v < max
            } else {
                false
            }
        }
        ValueView::RangeExclStart(start, end) => {
            if let Some(v) = integral_bigint(needle) {
                let min = num_bigint::BigInt::from(start);
                let max = num_bigint::BigInt::from(end);
                v > min && v <= max
            } else {
                false
            }
        }
        ValueView::RangeExclBoth(start, end) => {
            if let Some(v) = integral_bigint(needle) {
                let min = num_bigint::BigInt::from(start);
                let max = num_bigint::BigInt::from(end);
                v > min && v < max
            } else {
                false
            }
        }
        ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } => {
            if matches!(start.view(), ValueView::Str(_)) || matches!(end.view(), ValueView::Str(_))
            {
                let v = needle.to_string_value();
                let min = start.to_string_value();
                let max = end.to_string_value();
                let min_ok = if excl_start { v > min } else { v >= min };
                let max_ok = if excl_end { v < max } else { v <= max };
                min_ok && max_ok
            } else if matches!(
                (start.view(), end.view()),
                (
                    ValueView::Int(_) | ValueView::BigInt(_),
                    ValueView::Int(_) | ValueView::BigInt(_)
                )
            ) {
                let Some(v) = integral_bigint(needle) else {
                    return false;
                };
                let min = start.to_bigint();
                let max = end.to_bigint();
                let min_ok = if excl_start { v > min } else { v >= min };
                let max_ok = if excl_end { v < max } else { v <= max };
                min_ok && max_ok
            } else {
                let v = needle.to_f64();
                let min = start.to_f64();
                let max = end.to_f64();
                let min_ok = if excl_start { v > min } else { v >= min };
                let max_ok = if excl_end { v < max } else { v <= max };
                min_ok && max_ok
            }
        }
        _ => false,
    }
}

fn quant_hash_weights(value: &Value) -> HashMap<String, f64> {
    let coerced = runtime::coerce_value_to_quanthash(value);
    match coerced.view() {
        ValueView::Set(items, _) => items.iter().map(|k| (k.clone(), 1.0)).collect(),
        ValueView::Bag(items, _) => items
            .iter()
            .map(|(k, v)| (k.clone(), crate::runtime::utils::bigint_to_f64_sat(v)))
            .collect(),
        ValueView::Mix(items, _) => items.iter().map(|(k, v)| (k.clone(), v.to_f64())).collect(),
        _ => HashMap::new(),
    }
}

pub(super) fn quant_hash_subset(left: &Value, right: &Value) -> bool {
    let left_map = quant_hash_weights(left);
    let right_map = quant_hash_weights(right);
    let keys: std::collections::HashSet<String> =
        left_map.keys().chain(right_map.keys()).cloned().collect();
    keys.into_iter().all(|key| {
        let lv = left_map.get(&key).copied().unwrap_or(0.0);
        let rv = right_map.get(&key).copied().unwrap_or(0.0);
        lv <= rv
    })
}

pub(super) fn quant_hash_strict_subset(left: &Value, right: &Value) -> bool {
    let left_map = quant_hash_weights(left);
    let right_map = quant_hash_weights(right);
    let keys: std::collections::HashSet<String> =
        left_map.keys().chain(right_map.keys()).cloned().collect();
    let mut strictly_less = false;
    for key in keys {
        let lv = left_map.get(&key).copied().unwrap_or(0.0);
        let rv = right_map.get(&key).copied().unwrap_or(0.0);
        if lv > rv {
            return false;
        }
        if lv < rv {
            strictly_less = true;
        }
    }
    strictly_less
}

/// `(elem)` and `(cont)` look through a finite collection only; rakudo names
/// `(elem)` for both.
// Cost: O(1).
fn refuse_lazy_collection(collection: &Value) -> Result<(), RuntimeError> {
    if crate::runtime::Interpreter::is_lazy_for_coerce(collection.descalarize()) {
        return Err(RuntimeError::cannot_lazy_action("(elem)"));
    }
    Ok(())
}
