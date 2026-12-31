use super::*;
use crate::value::ValueMap;

impl Interpreter {
    #[allow(clippy::too_many_arguments)]
    // Cost: O(n * k + m), n = topic chars, k = expanded from-chars, and m =
    // source name bytes for a by-name topic mirror. Rakudo: O(n + k) -- see #9142.
    pub(super) fn exec_transliterate_op(
        &mut self,
        code: &CompiledCode,
        from_idx: u32,
        to_idx: u32,
        delete: bool,
        complement: bool,
        squash: bool,
        non_destructive: bool,
    ) -> Result<(), RuntimeError> {
        let from = crate::vm::vm_value_helpers::const_str(code, from_idx);
        let to = crate::vm::vm_value_helpers::const_str(code, to_idx);
        let target = self
            .env()
            .get("_")
            .cloned()
            .unwrap_or_else(super::vm_subst_exec::unset_topic);
        // If $_ is bound to a read-only topic, a destructive tr/// must throw
        // X::Assignment::RO. Two cases:
        //  1. A literal `with`/`given`/`for` topic routed through the `given`
        //     opcode (or a `for` loop) marks `$_` read-only by name in
        //     `readonly_vars()`.
        //  2. The legacy `__mutsu_topic_ro__` Mixin override carried on the
        //     topic value itself.
        //  3. A topic bound to a value (`$_ := 'cab'`) holds a cell that is
        //     read-only itself, which a closure sees as well.
        // A smartmatch RHS (`$x ~~ tr///`) writes through to the matched
        // variable, whose own mark `$_` carries for the match.
        if !non_destructive {
            let in_smartmatch = self.in_own_smartmatch_rhs();
            let mixin_ro = !in_smartmatch
                && matches!(
                    target.view(),
                    ValueView::Mixin(_, overrides) if overrides.contains_key("__mutsu_topic_ro__")
                );
            let bound_to_value = !in_smartmatch
                && matches!(
                    target.view(),
                    ValueView::ContainerRef(cell)
                        if matches!(cell.readonly_kind(), Some(kind) if kind != crate::ast::ReadonlyKind::Alias)
                );
            if mixin_ro || bound_to_value || self.lexicals.is_readonly("_") {
                let target = target.into_deref();
                if !mixin_ro
                    && !bound_to_value
                    && matches!(
                        self.lexicals.readonly_kind("_"),
                        Some(crate::ast::ReadonlyKind::Alias)
                    )
                {
                    return Err(RuntimeError::readonly_variable());
                }
                let type_name = match target.view() {
                    ValueView::Int(_) => "Int",
                    ValueView::Num(_) => "Num",
                    _ => "Str",
                };
                let mut attrs = ValueMap::default();
                attrs.insert(
                    "message".to_string(),
                    Value::str(format!(
                        "Cannot modify an immutable {} ({})",
                        type_name,
                        target.to_string_value()
                    )),
                );
                attrs.insert("value".to_string(), target);
                return Err(RuntimeError::typed("X::Assignment::RO", attrs));
            }
        }
        self.refuse_untranslatable(&target)?;
        // `.trans` is a method of `Str`, on its own characters: a string mixed
        // into the topic is not read, unlike in `s///`.
        let held = target.deref_container();
        let text = match held.view() {
            ValueView::Mixin(inner, _) if inner.is_str_value() => inner.to_string_value(),
            _ => self.subst_subject(&target)?,
        };

        // `tr/a..c/xy/` is `.trans("a..c" => "xy")` with the same adverbs.
        let mut args = vec![Value::value_pair(
            Value::str(from.to_string()),
            Value::str(to.to_string()),
        )];
        for (name, on) in [("d", delete), ("s", squash), ("c", complement)] {
            if on {
                args.push(Value::pair(name.to_string(), Value::TRUE));
            }
        }
        let translated_value = self.dispatch_trans(Value::str(text.clone()), &args)?;

        // tr/// (lowercase) always modifies $_. TR/// (uppercase) returns the
        // translated copy even when it appears as the RHS of smartmatch.
        if !non_destructive {
            let topic_cell = match self.env().get("_").map(Value::view) {
                Some(ValueView::ContainerRef(cell)) => Some(cell.clone()),
                _ => None,
            };
            let topic_proxy = self.proxy_of_topic();
            if let Some(proxy) = &topic_proxy {
                self.store_proxy_lvalue(proxy, translated_value.clone())?;
            } else if let Some(cell) = &topic_cell {
                let stored = self.coerce_container_cell_store(cell, translated_value.clone())?;
                crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                    "_", cell, &stored,
                );
            } else {
                self.env_mut()
                    .insert("_".to_string(), translated_value.clone());
                self.update_local_if_exists(code, "_", &translated_value);
            }
            self.coherence.note_caller_env_write("_");
            // The shared topic-source writer also updates an attribute's
            // actual cell, not only its env mirror (#19597).
            if !self.in_own_smartmatch_rhs() && topic_proxy.is_none() {
                self.write_topic_to_source_var(code, &translated_value);
            }
        }
        // Signal destructive tr/// to the smartmatch handler so it returns the
        // StrDistance result directly instead of comparing it.
        if self.in_own_smartmatch_rhs() && !non_destructive {
            self.topic_state.transliterate_in_smartmatch = true;
        }
        if self.in_own_smartmatch_rhs() && non_destructive {
            self.topic_state.copy_in_smartmatch = true;
        }
        // tr/// (destructive) returns a StrDistance object holding both the
        // original and the transliterated string; it stringifies to `after`.
        // TR/// (non-destructive) returns a plain Str with the translated text.
        let result = if non_destructive {
            translated_value
        } else {
            let mut sd_attrs = std::collections::HashMap::new();
            sd_attrs.insert("before".to_string(), Value::str(text));
            sd_attrs.insert("after".to_string(), translated_value);
            Value::make_instance(crate::sym!("StrDistance"), sd_attrs)
        };
        self.stack.push(result);
        Ok(())
    }

    /// Decompose a hyper-op operand into its elements, reifying a not-yet-read
    /// `Seq`/`LazyList` source (e.g. `.map`'s result) rather than peeking its
    /// cache.
    ///
    /// `Interpreter::value_to_list` is a side-effect-free peek: for a `Seq`
    /// backed by a deferred source (ADR-0034 -- `.map`/`.grep`'s pull-on-first-
    /// touch body) or a `LazyList` it reads whatever is ALREADY reified,
    /// defaulting to an EMPTY vec when nothing has touched it yet. Such a
    /// value is lazy until something forces it, so a hyper op reading a
    /// fresh, untouched `.map`/`.grep` result this way saw 0 elements even
    /// though the same value answers its true length once forced (`.elems`,
    /// `say`, ...) — issue #8533.
    pub(super) fn materialize_hyper_operand(
        &mut self,
        v: &Value,
    ) -> Result<Vec<Value>, RuntimeError> {
        let items = match v.view() {
            ValueView::Seq(body) if body.needs_touch() => {
                let body = std::sync::Arc::clone(&body);
                self.reify_seq_body(&body)?
            }
            ValueView::LazyList(ll) => self.force_lazy_list_vm(&ll)?,
            _ => Interpreter::value_to_list(v),
        };
        // The operator descends into an element that is a Seq.
        for item in items
            .iter()
            .filter(|item| item.with_deref(Value::holds_seq_body))
        {
            self.pull_argument_seq(&item.deref_container(), true)?;
        }
        Ok(items)
    }

    /// Whether `v` is an instance that is `Positional` but not `Iterable`.
    // Cost: O(1) type checks.
    pub(crate) fn is_positional_non_iterable_instance(&mut self, v: &Value) -> bool {
        let v = v.deref_container();
        let v = v.descalarize();
        matches!(v.view(), ValueView::Instance { .. } | ValueView::Mixin(..))
            && self.type_matches_value("Positional", v)
            && !self.type_matches_value("Iterable", v)
    }

    /// The elements of the hyper operand `value`, as a List, when `is_object`
    /// says that it is `Positional` and not `Iterable`; else `value`.
    // Cost: O(1), or the `.list` call.
    fn positional_object_list(
        &mut self,
        value: Value,
        is_object: bool,
    ) -> Result<Value, RuntimeError> {
        Ok(match is_object {
            true => self.hyper_unary_object_list(&value)?.unwrap_or(value),
            false => value,
        })
    }

    /// The hyper operands with any `Positional`-but-not-`Iterable` instance
    /// resolved: `X::Multi::Ambiguous` when the other operand is listy too (or
    /// is such an instance), else its `.list`.
    // Cost: O(1) type checks plus one `.list` call per such operand.
    fn hyper_positional_instance_operands(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<(Value, Value), RuntimeError> {
        let lp = self.is_positional_non_iterable_instance(&left);
        let rp = self.is_positional_non_iterable_instance(&right);
        if !lp && !rp {
            return Ok((left, right));
        }
        if (lp && (rp || is_listy(&right))) || (rp && is_listy(&left)) {
            let shown =
                |class: Symbol| crate::value::user_facing_type_name(class.as_str()).into_owned();
            let name = |v: &Value| {
                let v = v.deref_container();
                match v.view() {
                    ValueView::Instance { class_name, .. } => shown(class_name),
                    ValueView::Mixin(inner, _) => match inner.view() {
                        ValueView::Instance { class_name, .. } => shown(class_name),
                        _ => crate::value::types::what_type_name(&v),
                    },
                    _ => crate::value::types::what_type_name(&v),
                }
            };
            let msg = format!(
                "Ambiguous call to 'infix(Hyper: {}, {})'; these signatures all match:\n\
                 (Hyper $:: Positional:D \\left, \\right)\n\
                 (Hyper $:: \\left, Positional:D \\right)\n\
                 (Hyper $:: \\left, \\right)",
                name(&left),
                name(&right)
            );
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("message".to_string(), Value::str(msg.clone()));
            let mut err = RuntimeError::new(format!("X::Multi::Ambiguous: {msg}"));
            err.exception = Some(Box::new(Value::make_instance(
                crate::sym!("X::Multi::Ambiguous"),
                attrs,
            )));
            return Err(err);
        }
        let left = self.positional_object_list(left, lp)?;
        let right = self.positional_object_list(right, rp)?;
        Ok((left, right))
    }

    /// [`Self::hyper_op_on_items`], which answers a List for a Slip: the
    /// operand that gives the result its structure (the left when it is a
    /// list, else the right) makes it a Slip.
    // Cost: as the operator, plus O(e) for a Slip, e = elements.
    pub(super) fn exec_hyper_op(
        &mut self,
        op: Symbol,
        dwim_left: bool,
        dwim_right: bool,
        assigning: bool,
    ) -> Result<(), RuntimeError> {
        self.fetch_proxy_on_stack(0)?;
        if !assigning {
            self.fetch_proxy_on_stack(1)?;
        }
        let of_slip = self.stack_operand_is_slip(1)
            || self.stack_operand_is_slip(0)
                && self
                    .stack
                    .len()
                    .checked_sub(2)
                    .is_some_and(|left| !is_listy(&self.stack[left]));
        self.hyper_op_on_items(op, dwim_left, dwim_right, assigning)?;
        if of_slip {
            self.result_as_slip();
        }
        Ok(())
    }

    /// Cost: O(max(e_l, e_r)) operator applications, e = elements of each operand
    /// (nested structures recurse, so O(total leaves)); results built eagerly.
    fn hyper_op_on_items(
        &mut self,
        op: Symbol,
        dwim_left: bool,
        dwim_right: bool,
        assigning: bool,
    ) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap_or(Value::NIL);
        let left = self.stack.pop().unwrap_or(Value::NIL);
        // Another thread may be restructuring an operand: read a copy. An
        // operator that assigns reads the live elements it writes.
        let name = op.as_str();
        let assigns = assigning
            || name == "="
            || mutsu_syntax::rakuast::function_meta::is_assignment_op(name);
        let copied = |side: Value| match assigns {
            true => side,
            false => crate::value::container_read::read_operand(side),
        };
        let (left, right) = (copied(left), copied(right));
        // A multi-dimensional array is the list of its leaves.
        let (left, right) = if assigning {
            (left, right)
        } else {
            let leaves = |side: Value| {
                side.with_deref(crate::value::shaped_array::shaped_array_leaves_list)
                    .unwrap_or(side)
            };
            (leaves(left), leaves(right))
        };
        // The inner operator was interned by the compiler, so `as_str` is the
        // interner's own `&'static str` and this allocates nothing. Its shape
        // is decoded ONCE here: `hyper_op_pair` recurses per element (and per
        // nested Hash/Pair/list level), and each of those used to re-derive it.
        let op_shape = if assigning {
            crate::compiled_operator::InfixShape::lower_assigning(op.as_str())
        } else {
            crate::compiled_operator::InfixShape::lower(op.as_str())
        };
        let object = Self::hyper_class_donor(&left, &right);
        if object.is_none()
            && let Some(result) =
                self.hyper_numeric_lists(op_shape.as_ref(), &left, &right, dwim_left, dwim_right)
        {
            self.stack.push(result);
            return Ok(());
        }
        if object.is_none()
            && let Some(result) =
                self.hyper_numeric_items(op_shape.as_ref(), &left, &right, dwim_left, dwim_right)
        {
            self.stack.push(result);
            return Ok(());
        }
        // An object that is `Positional` but not `Iterable` (a NativeCall `CArray`)
        // ties rakudo's three `Hyper` candidates against any other listy operand
        // (`X::Multi::Ambiguous`); against a plain scalar it expands as its `.list`.
        let from_positional_object = self.is_positional_non_iterable_instance(&left)
            || self.is_positional_non_iterable_instance(&right);
        // A `Buf`/`Blob` operand rebuilds the result with its own type (#21538).
        let buf_class = crate::value::value_buf::buf_hyper_operand(&left)
            .or_else(|| crate::value::value_buf::buf_hyper_operand(&right))
            .map(|(class, _)| class);
        let (left, right) = self.hyper_positional_instance_operands(left, right)?;
        self.read_hyper_seq(&left, crate::value::HyperRead::Cache)?;
        self.read_hyper_seq(&right, crate::value::HyperRead::Cache)?;
        let left = self.types.mixed_in_elements(&left).unwrap_or(left);
        let right = self.types.mixed_in_elements(&right).unwrap_or(right);
        let left_itemized = is_itemized_operand(&left);
        let right_itemized = is_itemized_operand(&right);
        let right = deitemize_hyper_operand(&right);
        let left = deitemize_hyper_operand(&left);
        // The operator runs user code per element pair, so a shared Array/Hash
        // operand is walked as a snapshot (ADR-0068 §20) -- unless the operator
        // assigns (`@a >>+=>> 1`), which must write the live elements.
        let (left, right) = if !crate::value::container_lock::multi_mutator_threads_live() || {
            let name = op.as_str();
            name == "=" || mutsu_syntax::rakuast::function_meta::is_assignment_op(name)
        } {
            (left, right)
        } else {
            (
                crate::value::container_read::read_operand(left),
                crate::value::container_read::read_operand(right),
            )
        };
        let left = if matches!(left.view(), ValueView::Mixin(..))
            && self.types.mixin_composes_method(&left, "iterator")
        {
            Value::array(self.drive_user_iterator_items(&left)?)
        } else {
            left
        };
        let right = if matches!(right.view(), ValueView::Mixin(..))
            && self.types.mixin_composes_method(&right, "iterator")
        {
            Value::array(self.drive_user_iterator_items(&right)?)
        } else {
            right
        };
        // A user `Iterable` instance distributes per rakudo's `HYPER`
        // candidates (#21443, see `vm_hyper_iterable_instance`).
        let left_iterable = self.hyper_operand_is_iterable(&left);
        let right_iterable = self.hyper_operand_is_iterable(&right);
        let left = self.hyper_iterable_instance_operand(left, right_iterable)?;
        let right = self.hyper_iterable_instance_operand(right, left_iterable)?;
        // X::HyperOp::Infinite: when the result length is determined by an
        // infinite/lazy operand, the hyper op cannot produce a finite result.
        // Checked once at the top level (nested elements are already realized).
        let left_inf = is_listy(&left) && crate::builtins::methods_0arg::is_value_lazy(&left);
        let right_inf = is_listy(&right) && crate::builtins::methods_0arg::is_value_lazy(&right);
        if left_inf || right_inf {
            // A side determines the result length unless it is the *sole* dwim
            // (cycling) side: `!(dwim_x && !dwim_other)`.
            let left_determines = !dwim_left || dwim_right;
            let right_determines = !dwim_right || dwim_left;
            if (left_inf && left_determines) || (right_inf && right_determines) {
                let side = match (left_inf, right_inf) {
                    (true, true) => "both",
                    (true, false) => "left",
                    _ => "right",
                };
                return Err(hyperop_infinite_error(side));
            }
        }
        // The infinite operand is the sole dwim (cycling) side here, so the
        // finite side fixes the length: pull only that many elements of a lazy
        // list rather than reading whatever prefix it happens to have cached.
        let (left, right) = match (left_inf, right_inf) {
            (true, false) => (self.hyper_lazy_prefix(&left, &right)?, right),
            (false, true) => {
                let right = self.hyper_lazy_prefix(&right, &left)?;
                (left, right)
            }
            _ => (left, right),
        };
        let result = self.hyper_op_pair(op_shape.as_ref(), &left, &right, dwim_left, dwim_right)?;
        let result = match object {
            Some(object) => self.hyper_answer_of_class(&object, result, false),
            None => result,
        };
        if let Some(class) = buf_class {
            let items = crate::runtime::value_to_list(&result);
            self.stack
                .push(crate::value::value_buf::buf_hyper_result(class, items));
            return Ok(());
        }
        // The result inherits the itemization of the operand that donated its
        // structure (the left when listy, else the right): raku renders
        // `($a >>+<< (2,4,6)).raku` as `$(3, 6, 9)` for an itemized `$a`.
        let result =
            if from_positional_object || left_itemized || (!is_listy(&left) && right_itemized) {
                Self::itemize_value(result)
            } else {
                result
            };
        self.stack.push(result);
        Ok(())
    }

    /// The first `finite.elems` elements of the infinite hyper operand `inf`
    /// as a List, when `inf` is a lazy list; any other operand is returned
    /// unchanged (an infinite Range is walked by `hyper_op_pair` itself).
    // Cost: O(n) pulls, n = elements of the finite operand.
    fn hyper_lazy_prefix(&mut self, inf: &Value, finite: &Value) -> Result<Value, RuntimeError> {
        let ValueView::LazyList(ll) = inf.view() else {
            return Ok(inf.clone());
        };
        let n = match finite.view() {
            ValueView::LazyList(fl) => self.force_lazy_list_vm(&fl)?.len(),
            _ => runtime::value_to_list(finite).len(),
        };
        Ok(Value::array(self.force_lazy_list_vm_n(&ll, n)?))
    }

    /// Refuse a hyper operator between a List and an Associative, whose keys
    /// have no order to match the elements with.
    // Cost: O(1), plus one type check for an instance.
    pub(super) fn refuse_unordered_hyper(
        &mut self,
        left: &Value,
        right: &Value,
        op_name: &str,
        dwim_left: bool,
        dwim_right: bool,
    ) -> Result<(), RuntimeError> {
        let (l, r) = (
            deitemize_hyper_operand(left),
            deitemize_hyper_operand(right),
        );
        let unordered = if is_list_value(&l) && self.is_associative_operand(&r) {
            right
        } else if is_list_value(&r) && self.is_associative_operand(&l) {
            left
        } else {
            return Ok(());
        };
        let type_name = |v: &Value| {
            let v = v.deref_container();
            let name = crate::runtime::utils::value_type_name(&v);
            // The one name the static table does not have: a user class's.
            match v.view() {
                ValueView::Instance { class_name, .. } => {
                    crate::value::user_facing_type_name(&class_name.resolve()).to_string()
                }
                _ => name.to_string(),
            }
        };
        Err(RuntimeError::new(format!(
            "{} {}{op_name}{} {} can never work reliably: order of keys in {} is indeterminate",
            type_name(left),
            if dwim_left { "<<" } else { ">>" },
            if dwim_right { ">>" } else { "<<" },
            type_name(right),
            type_name(unordered),
        )))
    }

    /// Whether a hyper operand is matched by key.
    // Cost: O(1), plus one type check for an instance.
    fn is_associative_operand(&mut self, v: &Value) -> bool {
        match v.view() {
            ValueView::Hash(_)
            | ValueView::Set(..)
            | ValueView::Bag(..)
            | ValueView::Mix(..)
            | ValueView::Pair(..)
            | ValueView::ValuePair(..) => true,
            ValueView::Instance { .. } => self.type_matches_value("Associative", v),
            _ => false,
        }
    }

    /// The operand whose class the answer of a hyper operator has: the one that
    /// gives it its structure, when its class is derived from a container.
    // Cost: O(1).
    fn hyper_class_donor(left: &Value, right: &Value) -> Option<Value> {
        Self::hyper_container_object(left).or_else(|| {
            Self::hyper_container_object(right)
                .filter(|_| !is_listy(&deitemize_hyper_operand(left)))
        })
    }

    /// Apply a hyper binary op to a pair of values, recursing into nested
    /// Iterables so that e.g. `(1, {a=>2}, 4) <<~>> <a b c>` distributes the
    /// op into the hash element, yielding `("1a", {a=>"2b"}, "4c")`.
    ///
    /// The operand that gives the answer its structure, the left one unless
    /// only the right one is a list, gives it its class too, when that is one
    /// derived from a container (`vm_hyper_own_class`).
    pub(super) fn hyper_op_pair(
        &mut self,
        op: crate::compiled_operator::InfixRef<'_>,
        left: &Value,
        right: &Value,
        dwim_left: bool,
        dwim_right: bool,
    ) -> Result<Value, RuntimeError> {
        crate::guard_native_stack!(
            self,
            self.hyper_op_pair(op, left, right, dwim_left, dwim_right)
        );
        if let Some((crate::compiled_operator::MetaLayer::Store, inner)) = op.split_first() {
            return self.hyper_store_pair((op, inner), left, right, (dwim_left, dwim_right));
        }
        let object = Self::hyper_class_donor(left, right);
        let answer = self.hyper_op_pair_elements(op, left, right, dwim_left, dwim_right)?;
        Ok(match object {
            Some(object) => self.hyper_answer_of_class(&object, answer, false),
            None => answer,
        })
    }

    // Cost: as `hyper_op_pair`.
    pub(super) fn hyper_op_pair_elements(
        &mut self,
        op: crate::compiled_operator::InfixRef<'_>,
        left: &Value,
        right: &Value,
        dwim_left: bool,
        dwim_right: bool,
    ) -> Result<Value, RuntimeError> {
        let op_name = op.as_plain().unwrap_or("op");
        self.refuse_unordered_hyper(left, right, op_name, dwim_left, dwim_right)?;
        // Hyper descends through Scalar containers at every depth.
        let (left, right) = (
            &deitemize_hyper_operand(left),
            &deitemize_hyper_operand(right),
        );
        if let Some(result) = self.hyper_numeric_lists(op, left, right, dwim_left, dwim_right) {
            return Ok(result);
        }
        // A Junction with a list or a hash in it, or on the other side: the
        // operator works on each of its eigenstates.
        for (side, junction) in [left, right].into_iter().enumerate() {
            let other = if side == 0 { right } else { left };
            if let ValueView::Junction { kind, values } = junction.view()
                && (is_listy(other)
                    || values
                        .iter()
                        .any(|v| v.is_junction_value() || is_listy(&deitemize_hyper_operand(v))))
            {
                let states = values.to_vec();
                let mut results = Vec::with_capacity(states.len());
                for state in &states {
                    let (l, r) = if side == 0 {
                        (state, right)
                    } else {
                        (left, state)
                    };
                    results.push(self.hyper_op_pair(op, l, r, dwim_left, dwim_right)?);
                }
                return Ok(Value::junction(kind, results));
            }
        }
        // A Pair keeps its key and takes the operator on its value
        // (https://github.com/rakudo/rakudo/issues/4700): two Pairs of one key
        // meet value to value, two of different keys give `Nil`, and anything
        // else that is no list, a Hash included, is applied to the value whole.
        // ADR-0021 I2: data-minted pairs default positional. A Pair leaf is
        // just as likely to be the positional flavour here (e.g. `(a => 1)
        // »+» 1`, an expression-level pair, not a call argument), so match
        // both.
        match (as_pair_key_value(left), as_pair_key_value(right)) {
            (Some(_), Some(_)) if op.as_plain() == Some("=") => return Ok(right.clone()),
            (Some((lk, lv)), Some((rk, rv))) => {
                if !lk.eqv(&rk) {
                    return Ok(Value::NIL);
                }
                let v = self.hyper_op_pair(op, &lv, &rv, dwim_left, dwim_right)?;
                return Ok(Value::value_pair(lk, v));
            }
            (Some((k, v)), None) if !is_ordered_list(right) => {
                let v = self.hyper_op_pair(op, &v, right, dwim_left, dwim_right)?;
                return Ok(Value::value_pair(k, v));
            }
            (None, Some((k, v))) if !is_ordered_list(left) => {
                let v = self.hyper_op_pair(op, left, &v, dwim_left, dwim_right)?;
                return Ok(Value::value_pair(k, v));
            }
            _ => {}
        }
        // A Set/Bag/Mix operand is hypered as the Associative it is, at any
        // depth (`(set(1),) «∪» (set(3),)`), not walked as a list of Pairs.
        if let Some(v) = self.hyper_quanthash_pair(op, left, right, dwim_left, dwim_right)? {
            return Ok(v);
        }
        // Hyper op on two hashes: combine values key-by-key, with the dwim arrows
        // selecting the resulting key set. A key one side lacks reads what that
        // side's AT-KEY yields -- its `is default`, else its value type object
        // (`Any` for a plain Hash) -- as in rakudo: `{a=>1} »*« {b=>2}` is
        // `{a => 0, b => 0}`.
        if let (ValueView::Hash(la), ValueView::Hash(ra)) = (left.view(), right.view()) {
            let missing = [hash_absent_value(&la), hash_absent_value(&ra)];
            return self.hyper_hash_pair(
                op,
                &la,
                &ra,
                dwim_left,
                dwim_right,
                [&missing[0], &missing[1]],
            );
        }
        // Hyper op between a hash and a scalar: apply the op to each value with
        // the scalar broadcast over every key (`%h >>*>> 4`, `2 <<**<< %h`).
        // The key set is untouched, so object-hash / typed-hash identity
        // (`key_type`/`value_type`/`declared_type`/`original_keys`) carries
        // straight over from the source hash -- otherwise `%h{Any} >>op>> 3`
        // silently demotes to a plain Hash.
        if let ValueView::Hash(map) = left.view()
            && !is_listy(right)
        {
            if hash_refuses_scalar(map.len(), dwim_left, dwim_right) {
                return Err(hyperop_nondwim_error(map.len(), 1, op.leaf()));
            }
            let map = map.clone();
            let mut result = crate::value::user_key_map::with_capacity(map.len());
            for (key, value) in map.iter() {
                self.note_element_operands(op, [value, right], [left, right], [0, 0]);
                let v = self.hyper_op_pair(op, value, right, dwim_left, dwim_right);
                self.io.element_operand_names = None;
                // A stored result is the container of the target.
                let v = match op.split_first() {
                    Some((crate::compiled_operator::MetaLayer::Store, _)) => v?,
                    _ => Self::itemize_value_for_element_store(v?),
                };
                result.insert(key.clone(), v);
            }
            let mut data = crate::value::HashData::new(result);
            data.key_type = map.key_type.clone();
            data.value_type = map.value_type.clone();
            data.declared_type = map.declared_type.clone();
            data.original_keys = map.original_keys.clone();
            crate::vm::settle_answered_entries(&mut data);
            return Ok(Value::hash_with_data(Value::hash_arc(data)));
        }
        if let ValueView::Hash(map) = right.view()
            && !is_listy(left)
        {
            if hash_refuses_scalar(map.len(), dwim_right, dwim_left) {
                return Err(hyperop_nondwim_error(1, map.len(), op.leaf()));
            }
            let map = map.clone();
            let mut result = crate::value::user_key_map::with_capacity(map.len());
            for (key, value) in map.iter() {
                self.note_element_operands(op, [left, value], [left, right], [0, 0]);
                let v = self.hyper_op_pair(op, left, value, dwim_left, dwim_right);
                self.io.element_operand_names = None;
                result.insert(key.clone(), Self::itemize_value_for_element_store(v?));
            }
            let mut data = crate::value::HashData::new(result);
            data.key_type = map.key_type.clone();
            data.value_type = map.value_type.clone();
            data.declared_type = map.declared_type.clone();
            data.original_keys = map.original_keys.clone();
            crate::vm::settle_answered_entries(&mut data);
            return Ok(Value::hash_with_data(Value::hash_arc(data)));
        }
        // At least one side is a (non-hash) Iterable: distribute element-wise,
        // recursing so nested Iterables/Hashes are handled at every depth.
        if is_listy(left) || is_listy(right) {
            let mut left_list = self.materialize_hyper_operand(left)?;
            let mut right_list = self.materialize_hyper_operand(right)?;
            // A list literal ending in `*` (Whatever) is "infinitely extensible
            // by copying its last real element". Strip the trailing Whatever;
            // such a side adapts to the other side's length (like a dwim side)
            // but pads with its last real element instead of cycling.
            let left_ext = matches!(left_list.last().map(Value::view), Some(ValueView::Whatever));
            let right_ext = matches!(
                right_list.last().map(Value::view),
                Some(ValueView::Whatever)
            );
            if left_ext {
                left_list.pop();
            }
            if right_ext {
                right_list.pop();
            }
            let left_len = left_list.len();
            let right_len = right_list.len();
            // A side determines the result length only when it neither dwims nor
            // is `*`-extensible.
            let left_fixed = !dwim_left && !left_ext;
            let right_fixed = !dwim_right && !right_ext;
            // A non-dwimmy, non-extensible hyper requires equal lengths.
            if left_fixed && right_fixed && left_len != right_len {
                return Err(hyperop_nondwim_error(left_len, right_len, op.leaf()));
            }
            // A scalar leaf on the non-dwimmy side is a single element that cannot grow to
            // meet the other side, so `5 »*» (2..4)` is X::HyperOp::NonDWIM even though the
            // right dwims -- a dwim side adapts to the fixed side, and 1 is not 3. An empty
            // other side still yields an empty result (`True »+» ()` is `()`).
            let scalar_fixed_mismatch = |fixed: bool, is_scalar: bool, other_len: usize| {
                fixed && is_scalar && other_len != 0 && other_len != 1
            };
            if scalar_fixed_mismatch(left_fixed, !is_listy(left), right_len) {
                return Err(hyperop_nondwim_error(left_len, right_len, op.leaf()));
            }
            if scalar_fixed_mismatch(right_fixed, !is_listy(right), left_len) {
                return Err(hyperop_nondwim_error(left_len, right_len, op.leaf()));
            }
            // An empty operand cannot be cycled or padded to fill a dwim side, so
            // any empty side yields an empty result (`True »+» ()` is `()`, not a
            // `0`-padded `(1,)`). The fixed-length mismatch above already covers
            // the case where the empty side must raise X::HyperOp::NonDWIM.
            if left_len == 0 || right_len == 0 {
                return Ok(self.hyper_list_result(left, right, Vec::new()));
            }
            let result_len = if left_fixed {
                left_len
            } else if right_fixed {
                right_len
            } else {
                std::cmp::max(left_len, right_len)
            };
            // A `*`-extensible side pads with its last real element; an ordinary
            // dwim side cycles from the start.
            let l_index = |i: usize| {
                if left_ext {
                    i.min(left_len - 1)
                } else {
                    i % left_len
                }
            };
            let r_index = |i: usize| {
                if right_ext {
                    i.min(right_len - 1)
                } else {
                    i % right_len
                }
            };
            // Numbers out of a `.map` or a range, which only have to be
            // produced before the loop over plain lists can take them.
            if !left_ext
                && !right_ext
                && let Some(results) = self.hyper_numeric_elements(
                    op,
                    (&left_list, is_listy(left)),
                    (&right_list, is_listy(right)),
                    (dwim_left, dwim_right),
                )
            {
                return Ok(self.hyper_list_result(left, right, results));
            }
            // The elements of an Array are in containers of their own.
            let right_holds_items =
                matches!(right.view(), ValueView::Array(_, k) if k.is_real_array());
            let mut results = Vec::with_capacity(result_len);
            for i in 0..result_len {
                let l = &left_list[l_index(i)];
                let r = &right_list[r_index(i)];
                self.note_element_operands(op, [l, r], [left, right], [l_index(i), r_index(i)]);
                let result = self.hyper_op_pair(op, l, r, dwim_left, dwim_right);
                self.io.element_operand_names = None;
                let result = result?;
                // A list an operand held as one item stays one: the left one
                // decides, the right one beside a scalar.
                let is_item = is_itemized_operand(l)
                    || ((right_holds_items || is_itemized_operand(r))
                        && !r.is_scalar_leaf()
                        && !is_listy(l)
                        && is_listy(&deitemize_hyper_operand(r)));
                results.push(if is_item {
                    Self::itemize_value(result)
                } else {
                    result
                });
            }
            return Ok(self.hyper_list_result(left, right, results));
        }
        // Base case: both operands are scalars.
        let start;
        let (op, left) = match op.split_first() {
            Some((crate::compiled_operator::MetaLayer::Assign, inner)) => {
                start = self.assign_start(inner, left)?;
                (inner, &start)
            }
            _ => (op, left),
        };
        // A hyper assignment's leaf op yields its right operand: `@a »=» 7`
        // distributes 7 across @a's shape, and the old left value is simply
        // replaced. The distribution and the dwim rules are the ordinary hyper
        // ones, handled above; only the leaf is special.
        // Both are LEAF-only spellings: a `Z=`/`R~~` must not take them (the
        // meta layer decides what the leaf is applied to), so they are matched
        // on an operator that carries no layer at all.
        if op.as_plain() == Some("=") {
            return Ok(right.clone());
        }
        if op.as_plain() == Some("~~") {
            return self.match_element_value(left, right);
        }
        // Try user-defined infix dispatch first when either operand is an
        // instance, to avoid built-in ops silently coercing objects.
        if matches!(left.view(), ValueView::Instance { .. })
            || matches!(right.view(), ValueView::Instance { .. })
        {
            let infix_name = format!("infix:<{}>", op.leaf());
            if let Some(v) = self.try_user_infix(&infix_name, left, right)? {
                return Ok(v);
            }
        }
        if let Some(name @ ("min" | "max")) = op.as_plain() {
            let (left, right) = (left.deref_container(), right.deref_container());
            return self.min_max_values(name == "min", false, left, right);
        }
        // A hyper hands its elements to a routine, whose parameters thread a
        // junction even for the operators that take one whole when written out.
        if matches!(
            op.as_plain(),
            Some("&&" | "||" | "^^" | "//" | "and" | "or" | "xor" | "?&" | "?|" | "?^")
        ) && (matches!(left.view(), ValueView::Junction { .. })
            || matches!(right.view(), ValueView::Junction { .. }))
        {
            return self.eval_infix_with_junctions(op, left.clone(), right.clone());
        }
        self.eval_infix_shape(op, left, right)
    }

    /// Hyper `op` over two hashes, key by key, with the dwim arrows selecting
    /// the result's key set:
    ///   `>>op<<` (neither dwims) -> union; `<<op>>` (both) -> intersection;
    ///   `>>op>>` (right dwims) -> left's keys; `<<op<<` (left) -> right's keys.
    /// A key one side lacks reads that side's `missing` value (a plain Hash's
    /// [`crate::vm::vm_hyper_ops::hash_absent_value`]; a QuantHash's own absent weight, see
    /// `hyper_quanthash_pair`). Like rakudo's hash hyper, the combination is
    /// quiet: an `Any` operand does not warn "Use of uninitialized value".
    // Cost: O(k_l + k_r) operator applications, k = keys of each hash.
    pub(super) fn hyper_hash_pair(
        &mut self,
        op: crate::compiled_operator::InfixRef<'_>,
        la: &crate::value::HashData,
        ra: &crate::value::HashData,
        dwim_left: bool,
        dwim_right: bool,
        missing: [&Value; 2],
    ) -> Result<Value, RuntimeError> {
        // Key set by dwim direction:
        //   >>op<<  (neither dwims)  -> union
        //   <<op>>  (both dwim)      -> intersection
        //   >>op>>  (right dwims)    -> left's keys
        //   <<op<<  (left dwims)     -> right's keys
        let keys: Vec<String> = match (dwim_left, dwim_right) {
            (false, false) => {
                let mut ks: Vec<String> = la.keys().cloned().collect();
                for k in ra.keys() {
                    if !la.contains_key(k) {
                        ks.push(k.clone());
                    }
                }
                ks
            }
            (true, true) => la.keys().filter(|k| ra.contains_key(*k)).cloned().collect(),
            (false, true) => la.keys().cloned().collect(),
            (true, false) => ra.keys().cloned().collect(),
        };
        let mut result = crate::value::user_key_map::with_capacity(keys.len());
        // Object-hash identity (`{Any}`-keyed, `.WHICH`-stored) is per-key
        // metadata carried in `original_keys`, not derivable from the
        // `.WHICH`-string key alone — merge it from whichever side(s)
        // actually have it for each key surviving into the result.
        let mut original_keys: ValueMap = ValueMap::default();
        for key in keys {
            let l = la.get(&key).unwrap_or(missing[0]).clone();
            let r = ra.get(&key).unwrap_or(missing[1]).clone();
            self.push_warn_suppression();
            let v = self.hyper_op_pair(op, &l, &r, dwim_left, dwim_right);
            self.io.pop_warn_suppression();
            let v = v?;
            if let Some(ok) = la
                .original_keys
                .as_ref()
                .and_then(|m| m.get(&key))
                .or_else(|| ra.original_keys.as_ref().and_then(|m| m.get(&key)))
            {
                original_keys.insert(key.clone(), ok.clone());
            }
            result.insert(key, Self::itemize_value_for_element_store(v));
        }
        // Inherit object-hash / typed-value identity from whichever
        // operand carries it (`%a{Any} >>op<< %b` and `%a >>op<< %b{Any}`
        // must both come out an object hash), left preferred to match the
        // key-set precedence above.
        let mut data = crate::value::HashData::new(result);
        data.key_type = la.key_type.clone().or_else(|| ra.key_type.clone());
        data.value_type = la.value_type.clone().or_else(|| ra.value_type.clone());
        data.declared_type = la
            .declared_type
            .clone()
            .or_else(|| ra.declared_type.clone());
        if !original_keys.is_empty() {
            data.original_keys = Some(original_keys);
        }
        crate::vm::settle_answered_entries(&mut data);
        Ok(Value::hash_with_data(Value::hash_arc(data)))
    }
}

/// Check if a value is "listy" (array, hash, range, seq, etc.) for hyper op purposes.
/// Scalars return false, meaning the hyper result should not be wrapped in an array.
pub(super) fn is_listy(val: &Value) -> bool {
    matches!(
        val.view(),
        ValueView::Array(..)
            | ValueView::Seq(..)
            | ValueView::Hash(..)
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. }
            | ValueView::LazyList(..)
            | ValueView::Set(..)
            | ValueView::Bag(..)
            | ValueView::Mix(..)
            | ValueView::Slip(..)
    )
}

/// Whether `val` is a `List`: a List, an Array or a Slip, but no native array,
/// Range or Seq.
// Cost: O(1).
fn is_list_value(val: &Value) -> bool {
    match val.view() {
        ValueView::Array(items, _) => items.native_element_refusal().is_none(),
        ValueView::Slip(_) => true,
        _ => false,
    }
}

/// Whether `val` is a list whose elements have an order.
// Cost: O(1).
pub(super) fn is_ordered_list(val: &Value) -> bool {
    is_listy(val)
        && !matches!(
            val.view(),
            ValueView::Hash(_) | ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
        )
}

/// Build an `X::HyperOp::Infinite` exception carrying the `side` attribute
/// (`left` / `right` / `both`) identifying which operand(s) are infinite.
fn hyperop_infinite_error(side: &str) -> RuntimeError {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("side".to_string(), Value::str(side.to_string()));
    let msg = "Lists on both sides of non-dwimmy hyperop are not of the same length, \
               and at least one is lazy or infinite"
        .to_string();
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    let mut err = RuntimeError::new(format!("X::HyperOp::Infinite: {}", msg));
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::HyperOp::Infinite"),
        attrs,
    )));
    err
}

/// Whether a hyper operator refuses a hash of `keys` keys against a scalar:
/// the scalar is one element, which only a dwim arrow repeats for each key.
// Cost: O(1).
pub(super) fn hash_refuses_scalar(keys: usize, dwim_hash: bool, dwim_scalar: bool) -> bool {
    !dwim_scalar && keys != 1 && (keys != 0 || !dwim_hash)
}

/// Build an `X::HyperOp::NonDWIM` exception carrying `left-elems`,
/// `right-elems`, and `operator` attributes for a non-dwimmy hyper op length
/// mismatch. `op` is the infix source (e.g. `+`); `.operator` is exposed as
/// a routine handle named `infix:<+>` so `.operator.name` works.
// Cost: O(1).
pub(crate) fn hyperop_nondwim_error(
    left_elems: usize,
    right_elems: usize,
    op: &str,
) -> RuntimeError {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("left-elems".to_string(), Value::int(left_elems as i64));
    attrs.insert("right-elems".to_string(), Value::int(right_elems as i64));
    attrs.insert(
        "operator".to_string(),
        Value::routine_parts(
            crate::sym!("GLOBAL"),
            crate::symbol::Symbol::intern(&format!("infix:<{}>", op)),
            false,
        ),
    );
    let routine = match op.contains(['<', '>']) {
        true => format!("infix:«{op}»"),
        false => format!("infix:<{op}>"),
    };
    let msg = format!(
        "Lists on either side of non-dwimmy hyperop of {routine} are not of the same \
         length while recursing\nleft: {left_elems} elements, right: {right_elems} elements"
    );
    attrs.insert("recursing".to_string(), Value::TRUE);
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    let mut err = RuntimeError::new(format!("X::HyperOp::NonDWIM: {}", msg));
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::HyperOp::NonDWIM"),
        attrs,
    )));
    err
}

/// Strip ONE level of itemization from a hyper operand. Hyper ops descend
/// into itemized Arrays/Lists at every depth (raku: `$i >>+>> 10` with
/// `$i = [[1,2],[3,4]]` distributes into the nested arrays), so the Scalar
/// container is transparent here. Without this an itemized operand is
/// kept single by `value_to_list`, which mis-numifies it (func form) or
/// recurses forever (`hyper_op_pair` sees the same listy value again).
pub(super) fn deitemize_hyper_operand(v: &Value) -> Value {
    match v.view() {
        ValueView::Array(items, kind) if kind.is_itemized() => {
            Value::array_with_kind(items.clone(), kind.decontainerize())
        }
        ValueView::HyperSeq(_) | ValueView::RaceSeq(_) => {
            crate::vm::vm_gather_seq::hyper_seq_elements(v)
        }
        ValueView::Scalar(inner) => (*inner).clone(),
        // An Array element's own container (`@a.head`, `.tail`) hypers as
        // the value it holds (raku: `(1,2,3) <<*>> @a.head` is
        // element-wise, not a multiply by the list's `.elems`).
        ValueView::ContainerRef(_) => deitemize_hyper_operand(&v.deref_container()),
        // An `is Array` subclass instance hypers as its backing array
        // elements (`self »-« @vec` inside a Vector method): unwrap it to
        // the `__mutsu_array_storage` list so both sides line up by length.
        ValueView::Instance { .. } => {
            crate::vm::vm_storage_backed_instance::backing_container(v).unwrap_or_else(|| v.clone())
        }
        _ => v.clone(),
    }
}

/// Is this operand an itemized Array, List or Hash (Scalar-held container)?
pub(super) fn is_itemized_operand(v: &Value) -> bool {
    match v.view() {
        ValueView::Array(_, kind) => kind.is_itemized(),
        ValueView::Hash(_) => v.hash_is_itemized(),
        ValueView::Scalar(_) => true,
        // The container a List holds for `$x` or `@a[0]`.
        ValueView::ContainerRef(_) => matches!(
            v.deref_container().view(),
            ValueView::Array(..) | ValueView::Hash(_)
        ),
        ValueView::Instance { .. } => v.instance_is_itemized(),
        _ => false,
    }
}

/// A Pair's (key, value) regardless of flavour, as a `(Value, Value)`
/// key/value pair ready to feed back into `Value::value_pair`.
pub(super) fn as_pair_key_value(v: &Value) -> Option<(Value, Value)> {
    match v.view() {
        ValueView::Pair(k, val) => Some((Value::str(k.clone()), val.clone())),
        ValueView::ValuePair(k, val) => Some((k.clone(), val.clone())),
        _ => None,
    }
}

/// What a missing-key read of a Hash yields (its AT-KEY default): the
/// `is default(...)` value, else the value type object (`Int` for
/// `my Int %h`, `Any` for a plain Hash).
// Cost: O(1).
pub(super) fn hash_absent_value(map: &crate::value::HashData) -> Value {
    map.default.as_deref().cloned().unwrap_or_else(|| {
        Value::package(Symbol::intern(map.value_type.as_deref().unwrap_or("Any")))
    })
}
