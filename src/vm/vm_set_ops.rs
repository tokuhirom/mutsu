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
        // An object of a list class is the list it holds.
        let container = container.list_subclass_storage().unwrap_or(container);
        let container = quant_hash_held_by(&container).unwrap_or(container);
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
        Self::unhandled_failure_error(&left)?;
        Self::unhandled_failure_error(&right)?;
        let dispatch_left = left.clone();
        let dispatch_right = right.clone();
        for name in ["infix:<(elem)>", "infix:<∈>"] {
            if let Some(result) = self.try_user_infix(name, &dispatch_left, &dispatch_right)? {
                return Ok(result);
            }
        }
        self.set_elem_core_values(left, right)
    }

    /// The core `(elem)`, once no declared candidate of it took the operands.
    // Cost: O(e) for a list operand, e = its elements; O(1) for a QuantHash.
    pub(crate) fn set_elem_core_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        self.refuse_outside_any("(elem)", &left, &right)?;
        refuse_setless_operand(None, &right)?;
        if let Some(failure) = lazy_collection_failure(&right) {
            return Ok(failure);
        }
        let right = self.walk_set_operand(right)?;
        let left = crate::value::container_read::read_operand(left);
        let result = self.set_contains(&right, &left);
        Ok(Value::truth(result))
    }

    pub(crate) fn eval_set_cont_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        Self::unhandled_failure_error(&left)?;
        Self::unhandled_failure_error(&right)?;
        let dispatch_left = left.clone();
        let dispatch_right = right.clone();
        for name in ["infix:<(cont)>", "infix:<∋>"] {
            if let Some(result) = self.try_user_infix(name, &dispatch_left, &dispatch_right)? {
                return Ok(result);
            }
        }
        self.set_cont_core_values(left, right)
    }

    /// The core `(cont)`, once no declared candidate of it took the operands.
    // Cost: O(e) for a list operand, e = its elements; O(1) for a QuantHash.
    pub(crate) fn set_cont_core_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        self.refuse_outside_any("(cont)", &left, &right)?;
        if let Some(failure) = lazy_collection_failure(&left) {
            return Ok(failure);
        }
        let left = self.walk_set_operand(left)?;
        let right = crate::value::container_read::read_operand(right);
        let result = self.set_contains(&left, &right);
        Ok(Value::truth(result))
    }

    /// The core `(==)`, once no declared candidate of it took the operands.
    // Cost: O(e), e = elements of both operands.
    pub(crate) fn set_equality_core_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<bool, RuntimeError> {
        self.refuse_outside_any("(==)", &left, &right)?;
        refuse_lazy_sets(&left, &right)?;
        self.run_unread_set_operands(&left, &right)?;
        let (left, right) = self.walk_set_operands(None, left, right)?;
        crate::runtime::apply_set_equality(&left, &right)
    }

    /// The two operands of a set operator as the program wrote them: popped,
    /// with a pending `.map`/`.grep` Seq run, but not yet read as element
    /// lists. A user override of the operator (ADR-0071) takes these.
    // Cost: O(e) once per pending Seq operand, e = its elements; O(1) otherwise.
    pub(super) fn pop_set_operands_unwalked(&mut self) -> Result<(Value, Value), RuntimeError> {
        let (left, right) = self.pop_fetched_operands()?;
        self.run_unread_set_operands(&left, &right)?;
        Ok((left, right))
    }

    /// Pull each operand that is a Seq nothing has read yet: a set operator
    /// reads the elements through pure code, which cannot run the Seq's source.
    // Cost: O(e) once per such operand, e = its elements; O(1) otherwise.
    pub(crate) fn run_unread_set_operands(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<(), RuntimeError> {
        for v in [left, right] {
            if let ValueView::Seq(body) = v.view()
                && body.needs_touch()
            {
                let body = std::sync::Arc::clone(&body);
                self.pull_seq_values(&body)?;
            }
        }
        Ok(())
    }

    /// [`Self::pop_set_operands_unwalked`]'s operands
    /// read as the element lists the built-in operator walks: `op` folds them,
    /// a comparison has none.
    // Cost: O(e) for a list or a user `Iterable` instance, e = its elements; O(1) otherwise.
    pub(super) fn walk_set_operands(
        &mut self,
        op: Option<runtime::SetOp>,
        left: Value,
        right: Value,
    ) -> Result<(Value, Value), RuntimeError> {
        Self::unhandled_failure_error(&left)?;
        Self::unhandled_failure_error(&right)?;
        for operand in [&left, &right] {
            refuse_setless_operand(op, operand)?;
            if let ValueView::Package(name) = operand.view()
                && let Some(refusal) = self.failure_type_refusal(name.as_str(), "Set")
            {
                return Err(refusal);
            }
        }
        let left = self.walk_set_operand(left)?;
        let right = self.walk_set_operand(right)?;
        // The set holds the elements, and shows them. The operator itself does
        // not read them: an element that dies when read is an element.
        for operand in [&left, &right] {
            if Self::holds_elements(operand) {
                self.reify_dropping_errors(operand);
            }
        }
        if op.is_some_and(|op| adds_lists_whole(op, &left, &right)) {
            return Ok((left, right));
        }
        let whole = op.is_some_and(|op| runtime::takes_items_whole(op, &left));
        let right = if whole {
            right
        } else {
            self.flat_set_operand(right)?
        };
        Ok((self.flat_set_operand(left)?, right))
    }

    /// The elements a set operator folds of the list `operand`: a list inside
    /// it contributes its own (`(1, (2, 3))` has three), except where it is in
    /// a Scalar, as every element of an `Array` is. Any other operand is
    /// itself.
    // Cost: O(e), e = elements, those of nested lists included; O(l), l = the
    // operand's own elements, when none is a list.
    pub(crate) fn flat_set_operand(&mut self, operand: Value) -> Result<Value, RuntimeError> {
        let nested = match operand.view() {
            ValueView::Array(_, kind) if kind.is_real_array() || kind.is_lazy() => false,
            ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_) => operand
                .as_list_items()
                .is_some_and(|items| items.iter().any(may_be_list)),
            _ => false,
        };
        if !nested {
            return Ok(operand);
        }
        let flat = self.builtin_flat(std::slice::from_ref(&operand))?;
        let items = flat.as_list_items().map(|items| items.to_vec());
        Ok(items.map_or(operand, Value::array))
    }

    /// One operand of [`Self::walk_set_operands`]; `(elem)` and `(cont)` read
    /// only their collection this way, their other operand is the element.
    // Cost: O(e) for a list or a user `Iterable` instance, e = its elements; O(1) otherwise.
    fn walk_set_operand(&mut self, operand: Value) -> Result<Value, RuntimeError> {
        // What `f()` hands back for `$x` is the variable's container (#24116).
        let operand = operand.into_deref();
        // A `.map`/`.grep` that has not run yet holds no elements to read.
        let operand = self.take_hyper_seq(operand)?;
        // An object whose class has its own `Set` is the set that makes.
        let operand = match operand.view() {
            ValueView::Instance { class_name, .. }
                if self.has_user_method(class_name.as_str(), "Set") =>
            {
                self.try_compiled_method_or_interpret(operand, "Set", Vec::new())?
            }
            _ => operand,
        };
        // An instance of a subclass of a built-in container is the container
        // it holds, unless its class iterates itself. One of a QuantHash stays
        // as it is: a folding operator's result is of its class.
        let operand = match self.subclass_container(&operand) {
            Some(container) => container,
            // A user `Iterable` instance is a set operand through its elements.
            None => self.iterable_instance_elements(operand)?,
        };
        // A multi-dimensional shaped array is one through its leaves (#14308).
        let operand =
            crate::value::shaped_array::shaped_array_leaves_list(&operand).unwrap_or(operand);
        // The members are the values of the `Proxy`s among the elements.
        let operand = match self.list_with_proxies_fetched(&operand) {
            Some(fetched) => fetched?,
            None => operand,
        };
        // A `Capture` is the list of its positionals.
        let operand = match operand.view() {
            ValueView::Capture { positional, .. } => Value::array(positional.to_vec()),
            _ => operand.clone(),
        };
        // A `Blob` or a `Uni` is the list of its numbers.
        let operand = crate::builtins::map_hash_coerce::number_string_items(&operand)
            .map_or(operand, Value::array);
        // Every set operator walks its operands, and may run user code over
        // them (an element's `.WHICH`), so a shared Array/Hash operand is read
        // as a snapshot (ADR-0068 §20).
        Ok(crate::value::container_read::read_operand(operand))
    }

    /// The built-in container an instance of a subclass of `Hash`, `Map`,
    /// `Array` or `List` holds. `None` for any other value, and for a
    /// class with its own `iterator`.
    // Cost: O(1).
    fn subclass_container(&mut self, value: &Value) -> Option<Value> {
        let value = value.descalarize();
        let value = if value.is_container_ref() {
            value.deref_container()
        } else {
            value.clone()
        };
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = value.descalarize().view()
        else {
            return None;
        };
        let container = {
            let attrs = attributes.as_map();
            attrs
                .get(crate::symbol::wk::hash_storage())
                .or_else(|| attrs.get(crate::symbol::wk::array_storage()))?
                .deref_container()
        };
        (!self.has_user_method(class_name.as_str(), "iterator"))
            .then(|| container.descalarize().clone())
    }

    /// Cost: see `set_contains` -- O(e) on a list RHS, O(1) on a Set/Bag/Mix/Hash.
    pub(super) fn exec_set_elem_op(&mut self) -> Result<(), RuntimeError> {
        let (left, right) = self.pop_set_operands_unwalked()?;
        let result = self.eval_counting_with_junctions(left, right, Self::eval_set_elem_values)?;
        self.stack.push(result);
        Ok(())
    }

    /// Cost: see `set_contains` -- O(e) on a list LHS, O(1) on a Set/Bag/Mix/Hash.
    pub(super) fn exec_set_cont_op(&mut self) -> Result<(), RuntimeError> {
        let (left, right) = self.pop_set_operands_unwalked()?;
        let result = self.eval_counting_with_junctions(left, right, Self::eval_set_cont_values)?;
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
        let (left, right) = self.walk_set_operands(Some(op), left, right)?;
        let result = runtime::set_op_values(op, &left, &right)?;
        let result = self.keep_set_element_type(op, &left, result)?;
        self.stack.push(result);
        Ok(())
    }

    /// A set operator over three or more operands ([`runtime::set_op_chain`]).
    /// `(-)` and `(^)` drop the element type of the first operand.
    // Cost: O(n), n = elements of all operands.
    pub(crate) fn set_op_chain(
        &mut self,
        op: runtime::SetOp,
        operands: &[Value],
    ) -> Result<Value, RuntimeError> {
        let result = runtime::set_op_chain(op, operands)?;
        if matches!(op, runtime::SetOp::Diff | runtime::SetOp::SymDiff) {
            return Ok(result);
        }
        self.keep_set_element_type(op, &operands[0], result)
    }

    /// Give a set operator's result the left operand's element type
    /// (`Set[Int] (|) set(2)` is a `Set[Int]`) when it is of the same base
    /// type; an element that does not fit is refused. `(+)` on a mutable Bag
    /// builds a plain `BagHash`.
    // Cost: O(1) without an element type, else one type check per element.
    fn keep_set_element_type(
        &mut self,
        op: runtime::SetOp,
        left: &Value,
        result: Value,
    ) -> Result<Value, RuntimeError> {
        use crate::value::quanthash_render::quanthash_type_name;
        let left = left.deref_container();
        let Some(name) = quanthash_type_name(left.descalarize()) else {
            return Ok(result);
        };
        let Some((base, of)) = Self::parse_parametric_type_name(&name) else {
            return Ok(result);
        };
        if quanthash_type_name(&result).as_deref() != Some(base.as_str())
            || (op == runtime::SetOp::Addition && base == "BagHash")
        {
            return Ok(result);
        }
        let elements = crate::builtins::associative_entries(&result)
            .unwrap_or_default()
            .into_iter()
            .map(|(element, _)| element)
            .collect();
        let of = Some(of);
        self.apply_quanthash_element_param(&of, elements)?;
        Ok(self.tag_quanthash_type(result, &name, &base, &of))
    }
}

/// Whether `op` is `(+)` over two lists, which counts their elements as they
/// are: `(1, (2, 3)) (+) (9,)` has three. Beside anything else each list is
/// coerced to a Bag or a Mix, which flattens it.
// Cost: O(1).
pub(crate) fn adds_lists_whole(op: runtime::SetOp, left: &Value, right: &Value) -> bool {
    let is_list = |value: &Value| {
        matches!(
            value.view(),
            ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_) | ValueView::Hash(_)
        ) || value.is_range()
    };
    op == runtime::SetOp::Addition && is_list(left) && is_list(right)
}

/// Whether `flat` could descend into the list element `item`.
// Cost: O(1).
fn may_be_list(item: &Value) -> bool {
    !item.is_scalar_leaf()
        && !matches!(
            item.view(),
            ValueView::Set(..)
                | ValueView::Bag(..)
                | ValueView::Mix(..)
                | ValueView::Pair(..)
                | ValueView::ValuePair(..)
        )
}

/// Whether `needle` is one of the elements a range counts through: its start
/// and the values a whole number of steps after it, so of the start's type
/// (`1.0` is no element of `1..5`, `50` none of `41.5..50`).
// Cost: O(1) for a numeric range; O(e) for any other, e = its elements.
fn range_contains(range: &Value, needle: &Value) -> bool {
    let (start, end, excl_start, excl_end) = match range.view() {
        ValueView::Range(a, b) => (Value::int(a), Value::int(b), false, false),
        ValueView::RangeExcl(a, b) => (Value::int(a), Value::int(b), false, true),
        ValueView::RangeExclStart(a, b) => (Value::int(a), Value::int(b), true, false),
        ValueView::RangeExclBoth(a, b) => (Value::int(a), Value::int(b), true, true),
        ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } => ((**start).clone(), (**end).clone(), excl_start, excl_end),
        _ => return false,
    };
    let is_integer = |v: &Value| matches!(v.view(), ValueView::Int(_) | ValueView::BigInt(_));
    if is_integer(&start) && end.is_numeric() {
        if !is_integer(needle) {
            return false;
        }
        let (value, first) = (needle.to_bigint(), start.to_bigint());
        let above = if excl_start {
            value > first
        } else {
            value >= first
        };
        if is_integer(&end) {
            let last = end.to_bigint();
            return above
                && if excl_end {
                    value < last
                } else {
                    value <= last
                };
        }
        let (value, last) = (needle.to_f64(), end.to_f64());
        return above
            && if excl_end {
                value < last
            } else {
                value <= last
            };
    }
    runtime::value_to_list(range)
        .iter()
        .any(|element| crate::runtime::utils::values_identical(element, needle))
}

/// The QuantHash an instance of a subclass of one holds.
// Cost: O(1).
fn quant_hash_held_by(value: &Value) -> Option<Value> {
    matches!(value.descalarize().view(), ValueView::Instance { attributes, .. }
        if runtime::instance_backing::InstanceBacking::Baggy.is_in(&attributes))
    .then(|| runtime::utils::set_operand(value))
}

fn quant_hash_weights(value: &Value) -> HashMap<String, f64> {
    let held = quant_hash_held_by(value);
    let coerced = runtime::coerce_value_to_quanthash(held.as_ref().unwrap_or(value));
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

/// Elements by their key, with what each weighs.
type Weights = HashMap<String, f64>;

/// The weights two operands of a set relation are compared by. Beside a Bag or
/// a Mix the other operand is read as one too, so a hash gives its values:
/// `%(a => 2) (<=) bag(<a>)` is False.
// Cost: O(e1 + e2), e = elements of each operand.
fn compared_weights(left: &Value, right: &Value) -> Result<(Weights, Weights), RuntimeError> {
    use runtime::utils::{SetLevel, operand_bag_counts, operand_mix_weights, set_level};
    let mut originals = ValueMap::default();
    let level = set_level(left).max(set_level(right));
    let mut weights = |operand: &Value| -> Result<Weights, RuntimeError> {
        match level {
            SetLevel::Mix => Ok(operand_mix_weights(operand, &mut originals)?
                .into_iter()
                .map(|(k, v)| (k, v.to_f64()))
                .collect()),
            SetLevel::Bag => Ok(operand_bag_counts(operand, &mut originals)?
                .into_iter()
                .map(|(k, v)| (k, runtime::utils::bigint_to_f64_sat(&v)))
                .collect()),
            SetLevel::Set => Ok(quant_hash_weights(operand)),
        }
    };
    Ok((weights(left)?, weights(right)?))
}

// Cost: O(e1 + e2), e = elements of each operand.
pub(super) fn quant_hash_subset(left: &Value, right: &Value) -> Result<bool, RuntimeError> {
    let (left, right) = compared_weights(left, right)?;
    Ok(left.keys().chain(right.keys()).all(|key| {
        let lv = left.get(key).copied().unwrap_or(0.0);
        lv <= right.get(key).copied().unwrap_or(0.0)
    }))
}

// Cost: O(e1 + e2), e = elements of each operand.
pub(super) fn quant_hash_strict_subset(left: &Value, right: &Value) -> Result<bool, RuntimeError> {
    let (left, right) = compared_weights(left, right)?;
    let mut strictly_less = false;
    for key in left.keys().chain(right.keys()) {
        let lv = left.get(key).copied().unwrap_or(0.0);
        let rv = right.get(key).copied().unwrap_or(0.0);
        if lv > rv {
            return Ok(false);
        }
        strictly_less |= lv < rv;
    }
    Ok(strictly_less)
}

/// `Err` for a type object that has no `.Set`: `Failure` declares it for a
/// value, `Mu` not at all. A comparison (no `op`) has no candidate for `Mu`,
/// which its caller judges.
// Cost: O(1).
fn refuse_setless_operand(op: Option<runtime::SetOp>, operand: &Value) -> Result<(), RuntimeError> {
    let ValueView::Package(name) = operand.view() else {
        return Ok(());
    };
    if name == crate::sym!("Failure") {
        return Err(crate::runtime::undefined_numeric::wants_defined(
            "Failure", "Failure", "Set",
        ));
    }
    if op.is_some() && name == crate::sym!("Mu") {
        return Err(
            crate::runtime::methods_signature_errors::make_method_not_found_error(
                "Set", "Mu", false,
            ),
        );
    }
    Ok(())
}

/// `(elem)` and `(cont)` look through a finite collection only; rakudo names
/// `(elem)` for both.
// Cost: O(1).
fn lazy_collection_failure(collection: &Value) -> Option<Value> {
    crate::runtime::Interpreter::is_lazy_for_coerce(collection.descalarize())
        .then(|| crate::runtime::utils::cannot_lazy_failure_onto("(elem)", ""))
}

/// Throws when an operand of a set relation is a list that `.is-lazy`: it has
/// no `.Set` to compare.
// Cost: O(1), plus the pipe stages of a lazy list.
pub(super) fn refuse_lazy_sets(left: &Value, right: &Value) -> Result<(), RuntimeError> {
    let lazy = |v: &Value| match v.view() {
        ValueView::ContainerRef(_) => {
            crate::runtime::Interpreter::is_lazy_for_coerce(v.deref_container().descalarize())
        }
        _ => crate::runtime::Interpreter::is_lazy_for_coerce(v.descalarize()),
    };
    if lazy(left) || lazy(right) {
        return Err(RuntimeError::cannot_lazy_what("Set"));
    }
    Ok(())
}
