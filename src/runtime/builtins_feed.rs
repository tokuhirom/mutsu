use super::*;

impl Interpreter {
    pub(super) fn builtin_feed_whatever(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let value = args.first().cloned().unwrap_or(Value::NIL);
        let list = crate::runtime::value_to_list(&value);
        let list_value = Value::array(list.clone());
        let mut hash_items = ValueMap::default();
        for chunk in list.chunks(2) {
            if let [k, v] = chunk {
                hash_items.insert(k.to_string_value(), v.clone());
            }
        }
        self.env.insert("$(*)".to_string(), value.clone());
        self.env.insert("@(*)".to_string(), list_value);
        self.env.insert("%(*)".to_string(), Value::hash(hash_items));
        Ok(value)
    }

    /// `@a Z= rhs` (zip metaoperator applied to `=`): element-wise assignment.
    /// `args[0]` is the current LHS container, `args[1]` the RHS list. Each
    /// `leaf[i]` is set to `rhs[i]` for `i < min(len(leaves), len(rhs))`;
    /// trailing leaves (no matching RHS element) keep their value. A shaped
    /// array keeps its shape/structure — `my int @a[2;3] Z= 0..5` fills the six
    /// leaves without flattening to a bare list (plain `=` to a shaped array is
    /// `X::Assignment::ToShaped` in raku, so `Z=` is the flat-fill path). The
    /// rebuilt container is returned; the outer assignment stores it back.
    pub(super) fn builtin_zip_assign(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let lhs = args.first().cloned().unwrap_or(Value::NIL);
        let rhs = args.get(1).cloned().unwrap_or(Value::NIL);
        let rhs_list = crate::runtime::value_to_list(&rhs);
        if crate::runtime::utils::is_shaped_array(&lhs) {
            let leaves = crate::runtime::utils::shaped_array_leaves(&lhs);
            let new_leaves: Vec<Value> = leaves
                .iter()
                .enumerate()
                .map(|(i, leaf)| rhs_list.get(i).cloned().unwrap_or_else(|| leaf.clone()))
                .collect();
            return Ok(crate::runtime::utils::replace_shaped_leaves(
                &lhs,
                &new_leaves,
            ));
        }
        let items = crate::runtime::value_to_list(&lhs);
        let new_items: Vec<Value> = items
            .iter()
            .enumerate()
            .map(|(i, it)| rhs_list.get(i).cloned().unwrap_or_else(|| it.clone()))
            .collect();
        Ok(Value::array(new_items))
    }

    /// `(TARGETS) X= RHS`: every pair of the cross assigns in turn, so each
    /// target ends with the last right value (an empty right side leaves the
    /// targets alone). The merged list is returned for the outer store.
    // Cost: O(n + m), n = target count, m = right-side length.
    pub(super) fn builtin_cross_assign(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let lhs = args.first().cloned().unwrap_or(Value::NIL);
        let rhs = args.get(1).cloned().unwrap_or(Value::NIL);
        let last = crate::runtime::value_to_list(&rhs).last().cloned();
        let items = crate::runtime::value_to_list(&lhs);
        let new_items = items
            .iter()
            .map(|it| last.clone().unwrap_or_else(|| it.clone()))
            .collect();
        Ok(Value::array(new_items))
    }

    /// The store of a hyper assignment whose right operand sets the length
    /// (`@a «=« (9, 8)`, `@a «+=« (10, 20)`): the assignment writes the elements
    /// the right side reaches and leaves the others alone, it does not replace
    /// the array by the result list. `args[0]` is the target's current value,
    /// `args[1]` the hyper op's result; the merged array is returned for the
    /// outer store.
    ///
    /// A result shorter than the target overwrites the target's head. A result
    /// longer than the target (the target is cycled) lands on slot `i % len`, the
    /// last write winning, so the array keeps its length. For a compound op
    /// (`args[2]` the right operand, `args[3]` the base op's name) each cycled
    /// step applies the op to the slot's already-updated value, as rakudo does:
    /// `@a «+=« (1, 2, 3)` over `[1, 2]` is `[5, 4]`.
    // Cost: O(n + m) plus one operator call per cycled element, n = target
    // length, m = result length.
    pub(crate) fn builtin_hyper_assign_merge(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let current = crate::runtime::value_to_list(args.first().unwrap_or(&Value::NIL));
        let result = crate::runtime::value_to_list(args.get(1).unwrap_or(&Value::NIL));
        if current.is_empty() || result.len() == current.len() {
            return Ok(Value::array(result));
        }
        let compound = match (args.get(2), args.get(3)) {
            (Some(right), Some(op)) => {
                let right = crate::runtime::value_to_list(right);
                (right.len() == result.len()).then(|| (right, op.to_string_value()))
            }
            _ => None,
        };
        let mut merged = current;
        let slots = merged.len();
        for (i, value) in result.into_iter().enumerate() {
            let slot = i % slots;
            merged[slot] = match &compound {
                Some((right, op)) if i >= slots => {
                    self.call_infix_routine(op, &[merged[slot].clone(), right[i].clone()])?
                }
                _ => value,
            };
        }
        Ok(Value::array(merged))
    }

    /// The value of a merged hyper assignment (`@a «+=« (1, 2, 3)`): the array's
    /// slots after the store, cycled to the length of the hyper op's result.
    /// `args[0]` is the array after the store, `args[1]` the hyper op's result.
    // Cost: O(m), m = result length.
    pub(crate) fn builtin_hyper_assign_view(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let slots = crate::runtime::value_to_list(args.first().unwrap_or(&Value::NIL));
        let result = crate::runtime::value_to_list(args.get(1).unwrap_or(&Value::NIL));
        if slots.is_empty() {
            return Ok(Value::array(result));
        }
        let n = slots.len();
        Ok(Value::array(
            (0..result.len()).map(|i| slots[i % n].clone()).collect(),
        ))
    }

    pub(super) fn builtin_feed_append(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.len() < 2 {
            return Err(RuntimeError::new(
                "__mutsu_feed_append expects sink and source values",
            ));
        }
        let mut out = crate::runtime::value_to_list(&args[0]);
        out.extend(crate::runtime::value_to_list(&args[1]));
        Ok(Value::array(out))
    }

    pub(super) fn builtin_feed_append_whatever(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let source = args.first().cloned().unwrap_or(Value::NIL);
        let current = self
            .env
            .get("@(*)")
            .cloned()
            .unwrap_or_else(|| Value::array(Vec::new()));
        let appended = self.builtin_feed_append(&[current, source])?;
        let list = crate::runtime::value_to_list(&appended);
        let mut hash_items = ValueMap::default();
        for chunk in list.chunks(2) {
            if let [k, v] = chunk {
                hash_items.insert(k.to_string_value(), v.clone());
            }
        }
        self.env.insert("$(*)".to_string(), appended.clone());
        self.env.insert("@(*)".to_string(), Value::array(list));
        self.env.insert("%(*)".to_string(), Value::hash(hash_items));
        Ok(appended)
    }

    pub(super) fn builtin_reverse_xx(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.len() != 2 {
            return Err(RuntimeError::new(
                "__mutsu_reverse_xx expects count and thunk",
            ));
        }
        let count = crate::runtime::to_int(&args[0]);
        if count <= 0 {
            return Ok(Value::seq(Vec::new()));
        }
        let thunk = args[1].clone();
        let mut values = Vec::with_capacity(count as usize);
        for _ in 0..count {
            values.push(self.eval_call_on_value(thunk.clone(), Vec::new())?);
        }
        Ok(Value::seq(values))
    }

    /// The elements of an Array as their own containers, read as the Array is
    /// iterated (`list_item_cells.rs` in the compiler emits the call under a
    /// `.map`, `.sort`, ... whose items may be written). Any value that has no
    /// such containers answers itself: a native array's `.sort` is a native
    /// array. With `as_list` the answer is a List.
    // Cost: O(1); with `as_list` O(n), n = elements.
    pub(super) fn builtin_array_cells(
        &mut self,
        mut args: Vec<Value>,
        as_list: bool,
    ) -> Result<Value, RuntimeError> {
        let list = args.pop().unwrap_or(Value::NIL);
        let is_list = matches!(list.view(), ValueView::Array(..) | ValueView::Seq(_));
        if !is_list || crate::builtins::method_table::native_array_result::is_native_array(&list) {
            return Ok(list);
        }
        let cells = if Self::promotable_array_len(&list).is_some()
            && !crate::value::shaped_array::shaped_array_has_rows(&list)
        {
            let mode = crate::value::PositionalMode::Values;
            Value::seq_list_gen(crate::value::ListGen::positional(list, mode, true), true)
        } else {
            self.call_method_with_values(list, "values", Vec::new())?
        };
        if as_list {
            return self.call_method_with_values(cells, "List", Vec::new());
        }
        Ok(cells)
    }

    pub(super) fn builtin_reverse_andthen(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() != 2 {
            return Err(RuntimeError::new(
                "__mutsu_reverse_andthen expects condition and thunk",
            ));
        }
        let cond = args[0].clone();
        if !crate::runtime::types::value_is_defined(&cond) {
            return Ok(cond);
        }
        let saved_topic = self.env.get("_").cloned();
        self.env.insert("_".to_string(), cond.clone());
        let result = self.eval_call_on_value(args[1].clone(), vec![cond]);
        match saved_topic {
            Some(value) => {
                self.env.insert("_".to_string(), value);
            }
            None => {
                self.env.remove("_");
            }
        }
        result
    }

    pub(super) fn builtin_andthen_finalize(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() != 2 {
            return Err(RuntimeError::new(
                "__mutsu_andthen_finalize expects lhs and rhs",
            ));
        }
        let lhs = args[0].clone();
        let rhs = args[1].clone();
        // The RHS of `andthen`/`orelse`/`notandthen` is invoked with the topic
        // only when it is actually callable. A plain instance (`$x orelse
        // Foo.new`) is a value, not a block — call it only if it is `Callable`
        // (has a `CALL-ME`), otherwise `Foo.new` would be mis-invoked as `Foo()`.
        let rhs_is_callable = match rhs.view() {
            ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. } => true,
            // `42 but role {...}` is a value; only a mixin over a code object
            // (`&f but role {...}`) is itself callable (#16939).
            ValueView::Mixin(inner, _) => matches!(
                inner.view(),
                ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
            ),
            ValueView::Instance { class_name, .. } => {
                let cn = class_name.resolve();
                self.types.class_has_method(&cn, "CALL-ME")
            }
            _ => false,
        };
        if rhs_is_callable {
            let saved_topic = self.env.get("_").cloned();
            self.env.insert("_".to_string(), lhs.clone());
            let result = self.eval_call_on_value(rhs, vec![lhs]);
            match saved_topic {
                Some(value) => {
                    self.env.insert("_".to_string(), value);
                }
                None => {
                    self.env.remove("_");
                }
            }
            result
        } else {
            Ok(rhs)
        }
    }

    pub(super) fn builtin_cross_shortcircuit(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() != 3 {
            return Err(RuntimeError::new(
                "__mutsu_cross_shortcircuit expects op, lhs, thunk",
            ));
        }
        let op = args[0].to_string_value();
        let left_values = if args[1].is_nil() {
            vec![Value::NIL]
        } else {
            crate::runtime::value_to_list(&args[1])
        };
        let thunk = args[2].clone();
        let mut out = Vec::new();
        let mut thunk_ran = false;
        for left in left_values {
            let needs_rhs = match op.as_str() {
                "and" | "&&" => left.truthy(),
                "or" | "||" => !left.truthy(),
                "andthen" => crate::runtime::types::value_is_defined(&left),
                "orelse" => !crate::runtime::types::value_is_defined(&left),
                _ => false,
            };
            if !needs_rhs {
                out.push(left);
                continue;
            }
            thunk_ran = true;
            let rhs_value = if op == "andthen" || op == "orelse" {
                let saved_topic = self.env.get("_").cloned();
                self.env.insert("_".to_string(), left.clone());
                let result = self.eval_call_on_value(thunk.clone(), vec![left.clone()]);
                match saved_topic {
                    Some(value) => {
                        self.env.insert("_".to_string(), value);
                    }
                    None => {
                        self.env.remove("_");
                    }
                }
                result?
            } else {
                self.eval_call_on_value(thunk.clone(), Vec::new())?
            };
            let rhs_values = crate::runtime::value_to_list(&rhs_value);
            for rhs in rhs_values {
                out.push(rhs);
            }
        }
        // The thunk (`X` short-circuit RHS, e.g. `Nil Xorelse ($t = $_,)`) is an
        // immediately-invoked closure, so escape analysis never boxes the outer
        // lexicals it captures-and-writes. Record its captured-outer writes so the
        // enclosing `__mutsu_cross_shortcircuit` call site drains them back into
        // the caller's locals (mirrors the lazy-map / gather / subst carriers,
        // slice 1.6) — without this they are lost once the blanket reconcile is
        // removed (docs/captured-outer-cell-sharing.md §7.2).
        if thunk_ran
            && let ValueView::Sub(data) = thunk.view()
            && let Some(code) = data.compiled_code.clone()
        {
            self.coherence.record_eager_block_free_var_writeback(&code, &data.params);
        }
        Ok(Value::array(out))
    }

    /// Zip with short-circuit semantics for and/&&/or/||/andthen/orelse.
    /// Args: [op_name, left_list, right_thunks]
    /// `right_thunks` is a list with one entry per right-hand element. Each entry
    /// is either a 0-arg thunk (from a literal list, so side effects only fire
    /// when the operator actually needs the right operand) or a plain value (from
    /// a pre-evaluated right operand). Zip is 1:1, so element `i` of the left list
    /// pairs with thunk `i`.
    pub(super) fn builtin_zip_shortcircuit(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() != 3 {
            return Err(RuntimeError::new(
                "__mutsu_zip_shortcircuit expects op, lhs, thunks",
            ));
        }
        let op = args[0].to_string_value();
        // For zip, treat scalars (including Nil) as single-element lists
        let left_values = if args[1].is_nil() {
            vec![Value::NIL]
        } else {
            let list = crate::runtime::value_to_list(&args[1]);
            if list.is_empty() {
                vec![args[1].clone()]
            } else {
                list
            }
        };
        let right_thunks = crate::runtime::value_to_list(&args[2]);
        let len = left_values.len().min(right_thunks.len());
        let mut out = Vec::with_capacity(len);
        let mut ran_thunks: Vec<Value> = Vec::new();
        for i in 0..len {
            let left = left_values[i].clone();
            let needs_rhs = match op.as_str() {
                "and" | "&&" => left.truthy(),
                "or" | "||" => !left.truthy(),
                "andthen" => crate::runtime::types::value_is_defined(&left),
                "orelse" => !crate::runtime::types::value_is_defined(&left),
                _ => false,
            };
            if !needs_rhs {
                out.push(left);
                continue;
            }
            let entry = right_thunks[i].clone();
            // A plain value (not a thunk) is used as-is; a thunk is evaluated now.
            let rhs_value = if !matches!(entry.view(), ValueView::Sub(_)) {
                entry
            } else if op == "andthen" || op == "orelse" {
                ran_thunks.push(entry.clone());
                let saved_topic = self.env.get("_").cloned();
                self.env.insert("_".to_string(), left.clone());
                let result = self.eval_call_on_value(entry, vec![left.clone()]);
                match saved_topic {
                    Some(value) => {
                        self.env.insert("_".to_string(), value);
                    }
                    None => {
                        self.env.remove("_");
                    }
                }
                result?
            } else {
                ran_thunks.push(entry.clone());
                self.eval_call_on_value(entry, Vec::new())?
            };
            out.push(rhs_value);
        }
        // Record each evaluated thunk's captured-outer writes so the call site
        // drains them into the caller's locals (carrier; see the topic variant
        // and slice 1.9 / docs §7.1i).
        for thunk in ran_thunks {
            if let ValueView::Sub(data) = thunk.view()
                && let Some(code) = data.compiled_code.clone()
            {
                self.coherence.record_eager_block_free_var_writeback(&code, &data.params);
            }
        }
        Ok(Value::array(out))
    }

    /// Zip with short-circuit semantics for `andthen`/`orelse`, which topicalize
    /// the right operand with the corresponding left value. Args: [op, lhs,
    /// whole_list_thunk]. The right operand is a single thunk over the whole
    /// list so that referencing `$_` inside resolves to the topic we set rather
    /// than an implicit block parameter.
    pub(super) fn builtin_zip_shortcircuit_topic(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() != 3 {
            return Err(RuntimeError::new(
                "__mutsu_zip_shortcircuit_topic expects op, lhs, thunk",
            ));
        }
        let op = args[0].to_string_value();
        let left_values = if args[1].is_nil() {
            vec![Value::NIL]
        } else {
            let list = crate::runtime::value_to_list(&args[1]);
            if list.is_empty() {
                vec![args[1].clone()]
            } else {
                list
            }
        };
        let thunk = args[2].clone();
        let mut out = Vec::new();
        let mut thunk_ran = false;
        for (i, left) in left_values.iter().enumerate() {
            let needs_rhs = match op.as_str() {
                "andthen" => crate::runtime::types::value_is_defined(left),
                "orelse" => !crate::runtime::types::value_is_defined(left),
                _ => false,
            };
            if !needs_rhs {
                out.push(left.clone());
                continue;
            }
            thunk_ran = true;
            let saved_topic = self.env.get("_").cloned();
            self.env.insert("_".to_string(), left.clone());
            let result = self.eval_call_on_value(thunk.clone(), vec![left.clone()]);
            match saved_topic {
                Some(value) => {
                    self.env.insert("_".to_string(), value);
                }
                None => {
                    self.env.remove("_");
                }
            }
            let rhs_value = result?;
            // The thunk returns the whole right list; pick element i (zip is 1:1).
            let rhs_items = crate::runtime::value_to_list(&rhs_value);
            out.push(rhs_items.into_iter().nth(i).unwrap_or(Value::NIL));
        }
        // Record the topicalizing thunk's captured-outer writes (`$x = $_`) so the
        // call site drains them into the caller's locals — same as the
        // `__mutsu_cross_shortcircuit` carrier (slice 1.9). Without this the write
        // is lost once the blanket reconcile is removed
        // (docs/captured-outer-cell-sharing.md §7.1i).
        if thunk_ran
            && let ValueView::Sub(data) = thunk.view()
            && let Some(code) = data.compiled_code.clone()
        {
            self.coherence.record_eager_block_free_var_writeback(&code, &data.params);
        }
        Ok(Value::array(out))
    }

    /// `<a b c> Zxx (0,1,0)` — zip with a per-element thunked left side.
    ///
    /// The left list arrives as one argument-less thunk per element (see
    /// `Compiler::per_element_thunks`). Element `i` is paired with count `i` and
    /// re-evaluated that many times, so a side effect in element `i` fires
    /// exactly as often as that element is repeated: `($v++, 5) Zxx (2,3)` is
    /// `((0,1), (5,5,5))` and leaves `$v` at 2, not 5.
    pub(super) fn builtin_zip_xx(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.len() != 2 {
            return Err(RuntimeError::new(
                "__mutsu_zip_xx expects right_list and left_thunks",
            ));
        }
        let counts = crate::runtime::value_to_list(&args[0]);
        let thunks = crate::runtime::value_to_list(&args[1]);
        let mut out = Vec::new();
        for (thunk, count_val) in thunks.iter().zip(counts.iter()) {
            out.push(self.repeat_xx_thunk(thunk, count_val)?);
        }
        Ok(Value::seq(out))
    }

    /// `<a b c> Xxx (2,3)` — cross with a per-element thunked left side.
    ///
    /// Left element outer, count inner, matching Rakudo's cross order: each
    /// element's thunk is re-evaluated once per repetition of each count, so
    /// `($t++, 5) Xxx (2,3)` is `((0,1), (2,3,4), (5,5), (5,5,5))`.
    pub(super) fn builtin_cross_xx(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.len() != 2 {
            return Err(RuntimeError::new(
                "__mutsu_cross_xx expects right_list and left_thunks",
            ));
        }
        let counts = crate::runtime::value_to_list(&args[0]);
        let thunks = crate::runtime::value_to_list(&args[1]);
        let mut out = Vec::with_capacity(thunks.len() * counts.len());
        for thunk in &thunks {
            for count_val in &counts {
                out.push(self.repeat_xx_thunk(thunk, count_val)?);
            }
        }
        Ok(Value::seq(out))
    }

    /// One `element xx count` under a cross/zip meta-op: the element's thunk run
    /// `count` times, its results collected into a `Seq`.
    fn repeat_xx_thunk(&mut self, thunk: &Value, count: &Value) -> Result<Value, RuntimeError> {
        let count = crate::runtime::to_int(count).max(0) as usize;
        let mut repeated = Vec::with_capacity(count);
        for _ in 0..count {
            repeated.push(self.eval_call_on_value(thunk.clone(), Vec::new())?);
        }
        Ok(Value::seq(repeated))
    }
}
