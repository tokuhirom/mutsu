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
        let current = crate::runtime::value_to_list_for_receiver(args.first().unwrap_or(&Value::NIL));
        let result = crate::runtime::value_to_list_for_receiver(args.get(1).unwrap_or(&Value::NIL));
        if current.is_empty() || result.len() == current.len() {
            return Ok(Value::array(result));
        }
        let compound = match (args.get(2), args.get(3)) {
            (Some(right), Some(op)) => {
                let right = crate::runtime::value_to_list_for_receiver(right);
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
        let slots = crate::runtime::value_to_list_for_receiver(args.first().unwrap_or(&Value::NIL));
        let result = crate::runtime::value_to_list_for_receiver(args.get(1).unwrap_or(&Value::NIL));
        if slots.is_empty() {
            return Ok(Value::real_array(result));
        }
        let n = slots.len();
        Ok(Value::real_array(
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

    /// The elements of an Array as their own containers, read as the Array is
    /// iterated (`list_item_cells.rs` in the compiler emits `OpCode::HeldCells` under a
    /// `.map`, `.sort`, ... whose items may be written). Any value that has no
    /// such containers answers itself: a native array's `.sort` is a native
    /// array. With `as_list` the answer is a List.
    // Cost: O(1); with `as_list` O(n), n = elements.
    pub(crate) fn builtin_array_cells(
        &mut self,
        list: Value,
        as_list: bool,
    ) -> Result<Value, RuntimeError> {
        let is_list = matches!(list.view(), ValueView::Array(..) | ValueView::Seq(_));
        if !is_list || crate::builtins::method_table::native_array_result::is_native_array(&list) {
            return Ok(list);
        }
        // An array with an unread tail (`my @a = 1..Inf`) makes the containers
        // of the elements that were not read yet as they are pulled.
        if !as_list && let Some(cells) = crate::vm::vm_array_lazy_tail::lazy_array_cells(&list) {
            return Ok(cells);
        }
        let cells = if let Some(view) = Self::lazy_array_view(&list) {
            view
        } else if Self::promotable_array_len(&list).is_some()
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

    /// The items of `list`, each in a new container that a write changes: what
    /// rakudo's `.sort(*.key)` hands a loop that writes them.
    // Cost: O(n), n = items.
    pub(super) fn builtin_item_copies(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let [list] = args else {
            return Ok(Value::NIL);
        };
        let ValueView::Seq(_) = list.view() else {
            return Ok(list.clone());
        };
        self.reify_map_grep_seq(list)?;
        let copies = crate::runtime::value_to_list(list)
            .into_iter()
            .map(|item| item.into_deref().into_container_ref())
            .collect();
        Ok(Value::seq_element_containers(copies))
    }

    /// `(by, list)`: `list`, which `.sort(by)` answered, for a loop that writes
    /// its items: the items themselves when `by` compares two of them, copies
    /// ([`Self::builtin_item_copies`]) when it maps one to its key.
    // Cost: O(n), n = items.
    pub(super) fn builtin_sorted_items(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let [by, list] = args else {
            return Ok(Value::NIL);
        };
        if self.sort_callable_arity(Some(&by.deref_container()))? >= 2 {
            return Ok(list.clone());
        }
        self.builtin_item_copies(std::slice::from_ref(list))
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
            return Ok(Value::slip(Vec::new()));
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

    pub(crate) fn builtin_andthen_finalize(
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
            // `42 andthen sub { 5 }`: a routine without parameters gets none.
            let count = self.code_arity_count(&rhs, crate::runtime::ArityCount::Count);
            let args = match count {
                Some(Ok(count)) if count.as_int() == Some(0) => Vec::new(),
                _ => vec![lhs],
            };
            let result = self.eval_call_on_value(rhs, args);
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

    /// `X` or `Z` over a short-circuiting operator (`X||`, `Zandthen`). Args:
    /// `[meta, op, lhs, rhs, thunked]`.
    ///
    /// A parenthesized literal list on the right arrives as one thunk per
    /// element (`thunked`), and a pair runs its thunk only when the left
    /// element does not decide the result: `(1, 0) X|| (f(), g())` calls `f`
    /// and `g` once, for the `0`. Any other right operand is a plain list,
    /// evaluated once. A left element that decides the result still makes one
    /// result per pair; under `andthen` an undefined one makes none (#23352).
    // Cost: O(n * m) for `X`, O(min(n, m)) for `Z`, plus the thunks run.
    pub(super) fn builtin_metaop_shortcircuit(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let [meta, op, lhs, rhs, thunked] = args else {
            return Err(RuntimeError::new(
                "__mutsu_metaop_shortcircuit expects meta, op, lhs, rhs, thunked",
            ));
        };
        let cross = meta.to_string_value() == "X";
        let op = op.to_string_value();
        let thunked = thunked.truthy();
        let left_values = if lhs.is_nil() {
            vec![Value::NIL]
        } else {
            crate::runtime::value_to_list(lhs)
        };
        let right = if rhs.is_nil() {
            vec![Value::NIL]
        } else {
            crate::runtime::value_to_list(rhs)
        };
        let mut out = Vec::new();
        let mut ran = vec![false; right.len()];
        for (i, left) in left_values.iter().enumerate() {
            let pairs = if cross {
                0..right.len()
            } else if i < right.len() {
                i..i + 1
            } else {
                break;
            };
            let needs_rhs = match op.as_str() {
                "and" | "&&" => left.truthy(),
                "or" | "||" => !left.truthy(),
                "andthen" => crate::runtime::types::value_is_defined(left),
                "orelse" | "//" | "notandthen" => !crate::runtime::types::value_is_defined(left),
                _ => false,
            };
            if !needs_rhs {
                if !matches!(op.as_str(), "andthen" | "notandthen") {
                    out.extend(pairs.map(|_| left.clone()));
                }
                continue;
            }
            let topic = matches!(op.as_str(), "andthen" | "orelse" | "notandthen").then_some(left);
            for at in pairs {
                if !thunked {
                    out.push(match topic {
                        Some(topic) => {
                            self.builtin_andthen_finalize(&[topic.clone(), right[at].clone()])?
                        }
                        None => right[at].clone(),
                    });
                    continue;
                }
                ran[at] = true;
                let value = self.eval_metaop_thunk(right[at].clone(), topic)?;
                // A code object among the values is called, as `andthen` does.
                let value = match topic {
                    Some(topic) => self.builtin_andthen_finalize(&[topic.clone(), value])?,
                    None => value,
                };
                match value.view() {
                    ValueView::Slip(items) => out.extend(items.iter().cloned()),
                    _ => out.push(value),
                }
            }
        }
        // The thunks are immediately-invoked closures, so escape analysis never
        // boxes the outer lexicals they write (`Nil Xorelse ($t = $_,)`).
        // Record those writes so the call site drains them back into the
        // caller's locals (docs/captured-outer-cell-sharing.md §7.2).
        for (thunk, _) in right.iter().zip(ran).filter(|(_, ran)| *ran) {
            if let ValueView::Sub(data) = thunk.view()
                && let Some(code) = data.compiled_code.clone()
            {
                self.coherence
                    .record_eager_block_free_var_writeback(&code, &data.params);
            }
        }
        Ok(Value::seq(out))
    }

    /// Run one operand thunk of a short-circuiting metaoperator, with `$_` set
    /// to `topic` when the operator topicalizes.
    // Cost: the thunk's own.
    fn eval_metaop_thunk(
        &mut self,
        thunk: Value,
        topic: Option<&Value>,
    ) -> Result<Value, RuntimeError> {
        let Some(topic) = topic else {
            return self.eval_call_on_value(thunk, Vec::new());
        };
        let saved_topic = self.env.get("_").cloned();
        self.env.insert("_".to_string(), topic.clone());
        let result = self.eval_call_on_value(thunk, vec![topic.clone()]);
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
