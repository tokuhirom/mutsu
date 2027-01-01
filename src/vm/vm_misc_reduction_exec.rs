use super::vm_misc_ops::*;
use super::vm_undefined_operands::is_undefined_operand;
use super::*;

impl Interpreter {
    /// The reduction `[op] items` as a call of its routine: `&prefix:<[op]>`.
    /// A lone operand is the list it holds unless it is an item, as for the
    /// `+values` parameter of that routine.
    // Cost: as `exec_reduction_op`.
    pub(crate) fn reduce_operands(
        &mut self,
        op: &str,
        operands: &[Value],
    ) -> Result<Value, RuntimeError> {
        let operand = match operands {
            [only] => only.unwrap_varref().clone(),
            _ => Value::array(
                operands
                    .iter()
                    .map(|operand| operand.unwrap_varref().clone())
                    .collect(),
            ),
        };
        self.stack.push(operand);
        self.exec_reduction_op(
            None,
            crate::compiled_operator::ReductionSpec::lower(op),
            None,
        )?;
        Ok(self.stack.pop().unwrap_or(Value::NIL))
    }

    /// Whether the reduction operator `op`, an `R` in front of `inner`, is the
    /// reversed `inner`: `inner` is a callable (`&f`) or an operator the
    /// program declares, maybe reversed itself.
    // Cost: O(r) name lookups, r = `R`s in front of the operator.
    fn is_reversed_operator(&mut self, op: &str, inner: &str, code: Option<&CompiledCode>) -> bool {
        if inner.starts_with('&') {
            return self.reduction_callable_for_op(inner, code).is_some();
        }
        let declared = |vm: &Self, op: &str| vm.user_declares_routine(&format!("infix:<{op}>"));
        !inner.is_empty()
            && !declared(self, op)
            && (declared(self, inner)
                || inner
                    .strip_prefix('R')
                    .is_some_and(|next| self.is_reversed_operator(inner, next, code)))
    }

    /// What a scan with `min` or `max` starts with: `[\max] (1, 5), 3` hands
    /// out the 5 of its first list.
    // Cost: O(e), e = elements of `value`.
    pub(crate) fn extreme_of_one(&mut self, op: &str, value: Value) -> Result<Value, RuntimeError> {
        match value.view() {
            ValueView::Array(_, kind) if !kind.is_itemized() => self.reduce_operands(op, &[value]),
            _ if value.is_range() => self.reduce_operands(op, &[value]),
            _ => Ok(value),
        }
    }

    /// Cost: O(e) operator applications, e = elements of the operand (copied into
    /// a Vec first; a deferred `.map` operand is mapped whole), so `[+]`, `[*]`,
    /// `[max]`, `[,]` are O(e). The left fold of `~` moves its accumulator into
    /// each step, so the unshared accumulated `Str` grows in place and `[~] @a` is
    /// O(t) amortized in the result's chars t; `[\~]` keeps every prefix alive,
    /// so its steps join strands instead (ADR-0120), O(1) amortized per step.
    /// `[*]` of plain Ints is a balanced product (`int_product`), subquadratic
    /// in the result's length.
    ///
    /// `op_callable` is the routine an enclosing block's `use` bound the
    /// operator to (ADR-8751, `OpCode::LexImportMeta`), used instead of
    /// resolving the operator by name.
    pub(super) fn exec_reduction_op(
        &mut self,
        code: Option<&CompiledCode>,
        spec: crate::compiled_operator::ReductionSpec,
        op_callable: Option<Value>,
    ) -> Result<(), RuntimeError> {
        // Every marker the operator's spelling carried — the `[\op]` scan
        // form, the `[!op]` negation, the compiler's thunked short-circuit
        // form, the Unicode alias fold and the statically decidable `R`
        // prefixes — was decided once by `ReductionSpec::lower`. `base_str`
        // hands back the interner's own `&'static str`, so nothing below
        // allocates or re-parses the spelling.
        let crate::compiled_operator::ReductionSpec {
            scan,
            negate,
            shortcircuit,
            reverse,
            ..
        } = spec;
        let mut base_op: &str = spec.base_str();
        // The thunked short-circuit reduction the compiler produces for a
        // literal argument list: the operand is an array of thunks rather than
        // a list of values.
        if shortcircuit {
            let list_value = self.stack.pop().unwrap_or(Value::NIL);
            let thunks: Vec<Value> = runtime::value_to_list(&list_value);
            return self.exec_scan_shortcircuit_reduction(base_op, negate, scan, thunks);
        }
        self.settle_item_list_operands(1)?;
        // A Seq operand is iterated, consuming it; a gather under the
        // triangle form streams its coroutine list (ADR-11678).
        let list_value = self.stack.pop().unwrap_or(Value::NIL);
        // The container of a `$` variable, handed back by a closure or an
        // `is rw` accessor, is one item as the variable is (#24116).
        let item_operand = spec.item_operand || list_value.is_container_ref();
        let list_value = if list_value.is_container_ref() {
            Self::itemize_value(list_value.into_deref())
        } else {
            list_value
        };
        // `[+] |@lazy`: the elements of a lazy list that ends.
        let list_value = self.reify_lazy_slip_tail(list_value)?;
        // A lazy-tailed Array is reduced as its lazy view (ADR-19760).
        let list_value = Self::lazy_array_view(&list_value.deref_container()).unwrap_or(list_value);
        let list_value = self.reduction_operand(list_value, base_op, scan)?;
        // ADR-0058: `[+] (2..N).map({...})` folds over the mapped elements, so
        // a still-deferred `.map` operand has to run its callback first.
        self.reify_map_grep_seq(&list_value)?;
        let input_is_lazy = crate::builtins::methods_0arg::is_value_lazy(&list_value);
        // For scan (triangle reduce) on infinite/lazy inputs, handle lazily
        // to avoid materializing the entire infinite range.
        let unread = matches!(list_value.view(), ValueView::LazyList(ref list)
            if !list.is_genuinely_lazy() && list.draws_on_open_source());
        // An operator that folds from the right, or all its operands at once,
        // needs them all.
        let forward = !reverse
            || op_callable.is_none()
                && super::vm_misc_reduction_reversed::reversed_scan_goes_forward(base_op);
        if reverse && input_is_lazy && !(scan && forward) {
            return Err(RuntimeError::from_exception_value(
                runtime::utils::cannot_lazy_exception(".elems", ""),
            ));
        }
        let streams = if unread {
            forward && !matches!(base_op, "**" | "," | "=>" | "⇒")
        } else {
            input_is_lazy
        };
        if scan && streams {
            let callable = match op_callable {
                None if base_op.starts_with('&') => self.reduction_callable_for_op(base_op, code),
                callable => callable,
            };
            // The first value is read at once, as Rakudo reads it.
            if unread {
                self.pull_source_element(&list_value, 0)?;
            }
            let reversed;
            let stream_op = if reverse {
                reversed = format!("R{base_op}");
                reversed.as_str()
            } else {
                base_op
            };
            self.exec_lazy_scan_reduction(stream_op, negate, &list_value, callable)?;
            if unread && let Some(stage) = self.stack.pop() {
                self.stack
                    .push(Value::seq_deferred(crate::value::SeqSource::Gather(stage)));
            }
            return Ok(());
        }
        if !scan
            && !negate
            && !reverse
            && !item_operand
            && op_callable.is_none()
            && input_is_lazy
            && !self.user_declares_routine(&format!("infix:<{base_op}>"))
            && let Some(answer) = self.reduce_endless(base_op, &list_value)
        {
            self.stack.push(answer?);
            return Ok(());
        }
        let operand_is_buf = value_is_buf(&list_value);
        // Nor does a Set/SetHash/Bag/BagHash/Mix/MixHash — `Set ~~ Iterable`
        // is False in rakudo — so a QuantHash operand is likewise ONE operand
        // that the one-arg rule then coerces, not a list of its pairs.
        // `[~] Set.new("a","b")` is `~Set.new("a","b")` ("a b"), and
        // `[+] bag(1,1,2)` is `bag(1,1,2).Numeric` (3); mutsu used to fold over
        // the decomposed `:a`/`:b` pairs and answer `"a\tTrueb\tTrue"` / `0`.
        // The deref matters: a `$`-lexical read yields a `ContainerRef`, which
        // `is_quanthash_instance` (a view match) would not see through.
        let derefed_operand = list_value.deref_container();
        let operand_is_quanthash = runtime::is_quanthash_instance(&derefed_operand);
        let mut list = if matches!(list_value.view(), ValueView::Mixin(..))
            && self.types.mixin_composes_method(&list_value, "iterator")
        {
            // A role-punned Iterable stores its elements behind user code;
            // the pure value-to-list helper sees only the wrapper instance.
            // Reductions must consume the same iterator as `.map` and `for`.
            self.drive_user_iterator_items(&list_value)?
        } else if operand_is_buf {
            vec![list_value.clone()]
        } else if operand_is_quanthash {
            vec![derefed_operand]
        } else if let ValueView::LazyList(ll) = list_value.view() {
            self.force_lazy_list_vm(&ll)?
        } else if !item_operand
            && matches!(list_value.view(), ValueView::Instance { .. })
            && let Some(items) = self.try_iterable_instance_items(&list_value)?
        {
            // The single-argument rule: one non-itemized `Iterable` operand is
            // the list it iterates. That covers an `is Range` / `is Seq`
            // subclass (`[+] Q.new(1, 3)` is `1 + 2 + 3`, #15322) and a user
            // class that does `Iterable` with its own `iterator` or `list`
            // (`[+] Series.new(...)`, #21443). A `$`-variable operand is one
            // item (`item_operand`), as is a class that is not `Iterable`.
            items
        } else {
            runtime::value_to_list(&list_value)
        };
        if list.iter().any(|v| matches!(v.view(), ValueView::Slip(_))) {
            let mut flattened = Vec::new();
            for item in list {
                if let ValueView::Slip(items) = item.view() {
                    flattened.extend(items.iter().cloned());
                } else {
                    flattened.push(item);
                }
            }
            list = flattened;
        }
        // These compare whole operands, or answer one of them.
        if matches!(base_op, "max" | "min" | "minmax") {
            for operand in &list {
                self.read_unread_seq(operand)?;
            }
        }
        if matches!(base_op, "x" | "xx") {
            for count in list.iter().skip(usize::from(!reverse)) {
                self.read_unread_seq(count)?;
            }
        }
        // A `CArray` / native-array element read inside the operand list
        // (`[*] @carray[0..1]`, `[*] (@c[0], @c[1])`) is a native reference
        // (a Proxy), as an accessor may answer one. A reduction folds VALUES, and the numeric
        // operators read a Proxy as 0 (`[*] @dims[0..*-2]` was `0`, #17010).
        for item in &mut list {
            if item.is_proxy_value() {
                *item = self.auto_fetch_proxy(item)?;
            }
        }
        // Nor is an element that is not there (`[max] f()` of
        // `sub f { %h<a c> }`) a value yet.
        super::vm_hyper_source::read_missing_elements(&mut list);
        // ADR-0040 slices 1-2: a reduction's operands are the element VALUES of
        // the source list, so an element that is itemized *because it is an
        // element* is handed to the operator decontainerized. Measured on raku:
        // `my @m = [1,2],[3,4]; [Z] @m` is `((1, 3), (2, 4))` while the explicit
        // `@m[0] Z @m[1]` is `(($[1, 2], $[3, 4]),)` — the reduction reads the
        // values, the explicit infix receives the elements themselves.
        //
        // Only when the operand list was actually DECOMPOSED out of a container:
        // if `list_value` IS the single operand (`[+] @m[0]`, where
        // `value_to_list` keeps the itemized array whole), its own itemization
        // is not an element property and must survive — the same
        // receiver-vs-element distinction `value_to_list_for_receiver` draws.
        // The `len() > 1` guard keeps the one-arg rule below (which deliberately
        // does NOT flatten an itemized single operand) working unchanged.
        let decomposed = matches!(
            list_value.view(),
            ValueView::Array(_, kind) if !kind.is_itemized()
        ) || matches!(
            list_value.view(),
            ValueView::Seq(_) | ValueView::Slip(_) | ValueView::LazyList(_)
        );
        // The prefixes of a scan hand the elements out as they are:
        // `[\,] [1, [2, 3]]` is `((1,), (1, $[2, 3]))`.
        let hands_out = scan
            && matches!(
                base_op,
                "," | "~" | "+" | "x" | "=>" | "min" | "max" | "&&" | "||" | "//" | "^^"
            );
        if decomposed && list.len() > 1 && !hands_out {
            list = list.into_iter().map(Value::deitemize_element).collect();
        }
        // One element left is one value, a list included: the single-argument
        // rule already read the operand's elements above, and it applies once
        // (`[+] ((1, 2),)` is 2, #23470). An operator that takes a list itself
        // reads that one value's elements: `[max] ((1, 5),)` is 5.
        if !scan
            && let [only] = list.as_slice()
            && op_callable.is_none()
            && operator_reads_one_list(base_op)
        {
            let items = match only.view() {
                ValueView::Array(_, kind) if !kind.is_itemized() => {
                    Some(runtime::value_to_list(only))
                }
                ValueView::Seq(_) => Some(runtime::value_to_list(only)),
                ValueView::LazyList(ll) => Some(self.force_lazy_list_vm(&ll)?),
                _ if only.is_range() && !input_is_lazy => Some(runtime::value_to_list(only)),
                _ => None,
            };
            if let Some(items) = items {
                list = items;
            }
        }
        // A Range in a `$` is one value, whose number is how many elements it
        // has (`[+] $range`); `[~]` slurps its one operand flat, so it joins
        // the elements of a Range or a list object, as `[~] $list` does.
        if !scan
            && op_callable.is_none()
            && let [only] = list.as_slice()
        {
            if only.descalarize().is_range() {
                let range = only.descalarize().clone();
                list = if base_op == "~" && !input_is_lazy {
                    runtime::value_to_list(&range)
                } else {
                    vec![range]
                };
            } else if base_op == "~"
                && let Some(storage) = only.list_subclass_storage()
            {
                list = runtime::value_to_list(&storage);
            }
        }
        // The `R` (reverse) metaop on a reduction reverses the entire fold:
        // `[R op] @list` == `[op] @list.reverse` (and likewise for the scan form
        // `[\R op]`). Reversing the operand list and stripping the `R` yields the
        // correct result for non-commutative / non-associative ops (`-`, `/`),
        // where the per-step operand swap done by `eval_infix_shape`
        // would instead compute `[op]` right-folded (e.g. `[R/] 100,10,2` is
        // `2/10/100` = 0.002, not `100/(10/2)` = 20).
        //
        // `ReductionSpec::lower` already folded the prefixes whose inner is a
        // builtin operator into `spec.reverse` (an even count cancels), so for
        // those only the operand reversal is left here.
        if reverse && scan && forward {
            let rows = self.reversed_prefix_reductions(
                code,
                spec,
                &list,
                runtime::is_chain_comparison_op(base_op),
            )?;
            self.stack.push(Value::seq(rows));
            return Ok(());
        }
        if reverse {
            list.reverse();
        }
        // An explicit `&callable` inner (`[R[&f]]`) reverses too, and that one
        // is NOT decidable at compile time: whether `&foo` names a callable is
        // a runtime question. It is matched separately from the builtin table
        // because a bare identifier after `R` is ambiguous — a user may have
        // declared `infix:<Rfoo>` as well as `infix:<foo>` — while the `&`
        // sigil cannot be part of an operator name, so there is nothing to
        // confuse it with. A `&`-named inner cannot itself begin with `R`, so
        // one strip is all the old loop could ever do here.
        //
        // An operator the program declares (`[Rxy]`) is reversed the same way,
        // unless it declares an `infix:<Rxy>` too.
        while let Some(inner) = base_op.strip_prefix('R')
            && self.is_reversed_operator(base_op, inner, code)
        {
            if scan
                && let assoc @ (ReductionAssoc::Chain | ReductionAssoc::List) =
                    self.reduction_op_associativity(inner)
            {
                let spec = crate::compiled_operator::ReductionSpec {
                    base: Symbol::intern(inner),
                    reverse: true,
                    ..spec
                };
                let chains = matches!(assoc, ReductionAssoc::Chain);
                let rows = self.reversed_prefix_reductions(code, spec, &list, chains)?;
                self.stack.push(Value::seq(rows));
                return Ok(());
            }
            list.reverse();
            base_op = inner;
        }
        // `[max] a, b` is `a max b`; more operands are one list, where the
        // first of two equal values is the answer.
        if matches!(base_op, "min" | "max") && !scan && !negate && op_callable.is_none() {
            match <[Value; 2]>::try_from(list) {
                Ok([left, right]) => {
                    let value = self.min_max_values(base_op == "min", false, left, right)?;
                    self.stack.push(value);
                    return Ok(());
                }
                Err(operands) => list = operands,
            }
        }
        if base_op == "," {
            if scan {
                let mut out = Vec::with_capacity(list.len());
                let mut prefix = Vec::new();
                for item in list {
                    prefix.push(item);
                    out.push(Value::array(prefix.clone()));
                }
                self.stack.push(Value::seq(out));
            } else {
                self.stack.push(Value::array(list));
            }
            return Ok(());
        }
        // `[...] a, b, c` is the one list-associative sequence `a ... b ... c`,
        // whose waypoints `infix:<...>` takes all at once; `[\...]` makes one
        // per prefix. One waypoint is the one-element `Seq` for `...` and too
        // few arguments for `...^`, as in Rakudo.
        if matches!(
            base_op,
            "..." | "...^" | "…" | "…^" | "^..." | "^...^" | "^…" | "^…^"
        ) && !negate
            && op_callable.is_none()
            && !list.is_empty()
        {
            let exclusive = base_op.ends_with('^');
            // `^...` leaves out the first waypoint (#22991).
            let skip_first = base_op.starts_with('^');
            let mut sequence = |items: &[Value]| -> Result<Value, RuntimeError> {
                match items {
                    [_] if skip_first => Ok(Value::seq(Vec::new())),
                    [_] if exclusive && !skip_first => Err(RuntimeError::new(
                        "Too few positionals passed; expected 2 arguments but got 1",
                    )),
                    [only] => Ok(Value::seq(runtime::value_to_list(only))),
                    _ => {
                        let op = match (skip_first, exclusive) {
                            (false, false) => "...",
                            (false, true) => "...^",
                            (true, false) => "^...",
                            (true, true) => "^...^",
                        };
                        self.call_infix_routine(op, items)
                    }
                }
            };
            let value = if scan {
                let rows = (1..=list.len())
                    .map(|n| sequence(&list[..n]))
                    .collect::<Result<Vec<_>, _>>()?;
                Value::seq(rows)
            } else {
                sequence(&list)?
            };
            self.stack.push(value);
            return Ok(());
        }
        // One operand on its own is the list of operands, also when it is the
        // item of an array: `[Z] @rows` with a single row.
        if !scan
            && op_callable.is_none()
            && (matches!(base_op, "X" | "Z") || self.list_meta_of_reduction(base_op).is_some())
            && let [only] = list.as_slice()
            && let held = only.deref_container()
            && matches!(held.view(), ValueView::Array(_, kind) if kind.is_itemized())
        {
            list = runtime::value_to_list(&held.deitemize_element());
        }
        // `[X] a, b, c` / `[Z] a, b, c` is the one list-associative call
        // `a X b X c`: hand the operands to it, so a lazy or gather operand,
        // an infinite one and a user `infix:<X>` behave as they do there.
        if matches!(base_op, "X" | "Z")
            && !scan
            && !negate
            && op_callable.is_none()
            && list.len() >= 2
        {
            let kind = if base_op == "X" {
                crate::compiled_operator::MetaKind::Cross
            } else {
                crate::compiled_operator::MetaKind::Zip
            };
            let count = list.len() as u32;
            self.stack.extend(list);
            return self.exec_meta_op_nary(kind, crate::sym!(""), count);
        }
        // `[Zop] a, b, c` / `[Xop] a, b, c` is the one list-associative call
        // `a Zop b Zop c`, and the scan makes one per prefix.
        if op_callable.is_none()
            && !negate
            && let Some(kind) = self.list_meta_of_reduction(base_op)
        {
            if list.is_empty() {
                self.stack.push(Value::seq(Vec::new()));
                return Ok(());
            }
            let inner = Symbol::intern(&base_op[1..]);
            if !scan {
                let count = list.len() as u32;
                self.stack.extend(list);
                return self.exec_meta_op_nary(kind, inner, count);
            }
            let mut rows = Vec::with_capacity(list.len());
            for n in 1..=list.len() {
                // One list on its own is the list of operands.
                let operands = match list[0].view() {
                    ValueView::Array(..) if n == 1 => {
                        runtime::value_to_list(&list[0].clone().deitemize_element())
                    }
                    ValueView::Seq(_) if n == 1 => runtime::value_to_list(&list[0]),
                    _ => list[..n].to_vec(),
                };
                let count = operands.len() as u32;
                if count == 0 {
                    rows.push(Value::seq(Vec::new()));
                    continue;
                }
                self.stack.extend(operands);
                self.exec_meta_op_nary(kind, inner, count)?;
                rows.push(self.stack.pop().unwrap_or(Value::NIL));
            }
            self.stack.push(Value::seq(rows));
            return Ok(());
        }
        let mut callable = match op_callable {
            Some(callable) => Some(callable),
            None => self.reduction_callable_for_op(base_op, code),
        };
        // `my &op = &[+]; [[&op]] 5` is still a reduction with `infix:<+>`'s
        // identity, so unwrap a callable that merely names a builtin operator
        // back into that operator before any of the arity/associativity/
        // identity decisions below are taken.
        if let Some(op) = callable
            .as_ref()
            .and_then(|c| self.reduction_builtin_op_for_callable(c))
        {
            base_op = op.as_str();
            callable = None;
            // Rakudo folds a routine named by a variable pair by pair; only
            // the operator itself compares its operands as a list.
            if matches!(base_op, "min" | "max") && !scan && !negate && list.len() > 2 {
                let mut extreme = list[0].deref_container();
                for item in &list[1..] {
                    let item = item.deref_container();
                    extreme = self.min_max_values(base_op == "min", false, extreme, item)?;
                }
                self.stack.push(extreme);
                return Ok(());
            }
        }
        // `infix:<div>` and `infix:<mod>` have binary candidates only.
        if callable.is_none() && !scan && list.len() < 2 && matches!(base_op, "div" | "mod") {
            return Err(RuntimeError::new(format!(
                "Too few positionals passed; expected 2 arguments but got {}",
                list.len()
            )));
        }
        // `base_op` is final from here on (the `R&callable` strip and the
        // builtin-callable unwrap above are the last things that can change
        // it), so its shape is decoded ONCE — the fold, scan and chain loops
        // below apply the operator once per element and each of those used to
        // re-derive it.
        let op_shape = crate::compiled_operator::InfixShape::lower(base_op);
        // The variable's array whose elements are folded: a warning about an
        // undefined one names it.
        let structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, &list_value);
        let named_source = match list_value.view() {
            ValueView::Array(items, kind)
                if kind.is_real_array()
                    && items.descriptor_name.is_some()
                    && items.len() == list.len() =>
            {
                Some(&list_value)
            }
            _ => None,
        };
        drop(structure);
        let count = list.len();
        // Where the elements `idx - 1` and `idx` of the fold are in the array.
        let element_at = |idx: usize| match reverse {
            true => [count - idx, count - 1 - idx],
            false => [idx - 1, idx],
        };
        let arity = callable
            .as_ref()
            .map(|c| self.reduction_callable_arity(c))
            .unwrap_or(2);
        let step = arity.saturating_sub(1).max(1);
        let assoc = if matches!(base_op, "=>" | "⇒") {
            ReductionAssoc::Right
        } else if runtime::is_chain_comparison_op(base_op) {
            ReductionAssoc::Chain
        } else {
            self.reduction_op_associativity(base_op)
        };

        // Computed before the scan branch: `[\(|)] <a>, <a>`'s FIRST element is
        // `[(|)]("a")`, i.e. the same one-arg coercion the fold form applies.
        let is_set_op = crate::vm::vm_misc_reduction_setop::is_set_reduction_op(base_op);
        // `[|] 5` is `infix:<|>(5)`: a junction of the one value.
        let junction_kind = match base_op {
            _ if callable.is_some() || negate => None,
            "|" => Some(crate::value::JunctionKind::Any),
            "&" => Some(crate::value::JunctionKind::All),
            "^" => Some(crate::value::JunctionKind::One),
            _ => None,
        };
        if let Some(kind) = junction_kind {
            let list: Vec<Value> = list.iter().map(|v| v.clone().deitemize_element()).collect();
            if scan && !list.is_empty() {
                let prefixes = (1..=list.len())
                    .map(|n| Value::junction(kind, list[..n].to_vec()))
                    .collect();
                self.stack.push(Value::seq(prefixes));
                return Ok(());
            }
            // `infix:<|>(+values)` takes the whole list: `[|] 1, 2, 3` is
            // `any(1, 2, 3)`, not a junction of junctions.
            // A candidate of the program folds two or more values as usual.
            if !list.is_empty()
                && (list.len() == 1 || !self.user_infix_override(&format!("infix:<{base_op}>")))
            {
                self.stack.push(Value::junction(kind, list));
                return Ok(());
            }
        }
        if scan {
            if list.is_empty() {
                // A chain of no comparisons holds.
                let holds = runtime::is_chain_comparison_op(base_op);
                self.stack.push(Value::seq(match holds {
                    true => vec![Value::TRUE],
                    false => Vec::new(),
                }));
                return Ok(());
            }
            if list.len() == 1 {
                let is_chain = matches!(assoc, ReductionAssoc::Chain);
                let val = if is_chain {
                    Value::TRUE
                } else if is_set_op && callable.is_none() {
                    self.set_reduction_one_arg(base_op, list[0].clone())?
                } else if base_op == "minmax" && callable.is_none() {
                    self.minmax_of(std::iter::once(&list[0]))?
                } else if matches!(base_op, "min" | "max") && callable.is_none() {
                    self.extreme_of_one(base_op, list[0].clone())?
                } else {
                    list[0].clone()
                };
                self.stack.push(Value::seq(vec![val]));
                return Ok(());
            }
            // Each prefix is one call of an operator declared `is assoc<list>`.
            if matches!(assoc, ReductionAssoc::List)
                && let Some(c) = &callable
            {
                let mut out = Vec::with_capacity(list.len());
                for n in 1..=list.len() {
                    let v = self.reduction_step_with_args(
                        op_shape.as_ref(),
                        Some(c),
                        list[..n].to_vec(),
                    )?;
                    out.push(if negate { Value::truth(!v.truthy()) } else { v });
                }
                self.stack.push(Value::seq(out));
                return Ok(());
            }
            if matches!(base_op, "min" | "max") && callable.is_none() && !negate {
                let mut out = self.extreme_prefixes(base_op == "min", &list)?;
                if let Some(first) = out.first_mut() {
                    *first = self.extreme_of_one(base_op, first.clone())?;
                }
                self.stack.push(Value::seq(out));
                return Ok(());
            }
            let out = match assoc {
                ReductionAssoc::Right => {
                    let mut out = Vec::new();
                    let mut acc = list.last().cloned().unwrap_or(Value::NIL);
                    out.push(acc.clone());
                    let mut right_edge = list.len().saturating_sub(1);
                    while right_edge >= step {
                        let start = right_edge - step;
                        let mut call_args = list[start..right_edge].to_vec();
                        call_args.push(acc);
                        let v = self.reduction_step_with_args(
                            op_shape.as_ref(),
                            callable.as_ref(),
                            call_args,
                        )?;
                        acc = if negate { Value::truth(!v.truthy()) } else { v };
                        out.push(acc.clone());
                        right_edge = start;
                    }
                    out
                }
                _ => {
                    let is_chain = matches!(assoc, ReductionAssoc::Chain);
                    let is_xor = matches!(base_op, "^^" | "xor");
                    let mut out = Vec::new();
                    if is_chain {
                        // Chain comparison scan: first element is always True
                        // (vacuously true), then each subsequent element is the
                        // AND of all pairwise comparisons so far.
                        out.push(Value::TRUE);
                        let mut all_true = true;
                        for i in 0..list.len() - 1 {
                            if all_true {
                                let v = self.reduction_chain_step(
                                    op_shape.as_ref(),
                                    callable.as_ref(),
                                    &list[i],
                                    &list[i + 1],
                                )?;
                                let truthy = if negate { !v.truthy() } else { v.truthy() };
                                all_true = truthy;
                            }
                            out.push(Value::truth(all_true));
                        }
                    } else if is_xor {
                        // [\^^] and [\xor] scan: each element is the xor-reduce
                        // of the prefix up to that point.
                        let mut found: Option<Value> = None;
                        let mut multiple = false;
                        for item in &list {
                            if item.truthy() {
                                if found.is_some() {
                                    multiple = true;
                                }
                                if !multiple {
                                    found = Some(item.clone());
                                }
                            }
                            let result = if multiple {
                                Value::NIL
                            } else if let Some(ref v) = found {
                                v.clone()
                            } else {
                                item.clone()
                            };
                            out.push(result);
                        }
                    } else {
                        let mut acc = list[0].clone();
                        // For certain operators, the first scan element should be
                        // the result of applying [op] to a single element, not the
                        // element itself:
                        //   minmax: [minmax](x) = x..x not x
                        if callable.is_none() {
                            if is_set_op {
                                acc = self.set_reduction_one_arg(base_op, acc)?;
                            } else if base_op == "minmax" {
                                // [minmax](x) = x..x for scalars,
                                // or min(x)..max(x) for array/list x.
                                acc = self.minmax_of(std::iter::once(&acc))?;
                            }
                        }
                        // The fold goes on with the first list itself.
                        out.push(match base_op {
                            "min" | "max" if callable.is_none() => {
                                self.extreme_of_one(base_op, acc.clone())?
                            }
                            _ => acc.clone(),
                        });
                        let mut idx = 1usize;
                        while idx + step <= list.len() {
                            // Sized for the accumulator plus the step: `vec![acc]` has
                            // capacity 1, so the extend reallocated once per fold step.
                            let mut call_args = Vec::with_capacity(1 + step);
                            call_args.push(acc);
                            call_args.extend(list[idx..idx + step].iter().cloned());
                            let v = self.reduction_fold_step(
                                op_shape.as_ref(),
                                callable.as_ref(),
                                call_args,
                                named_source,
                                element_at(idx),
                            )?;
                            acc = if negate { Value::truth(!v.truthy()) } else { v };
                            // `notandthen` ends with the first defined value,
                            // as the plain reduction below does.
                            if base_op == "notandthen"
                                && matches!(acc.view(), ValueView::Slip(s) if s.is_empty())
                            {
                                break;
                            }
                            out.push(acc.clone());
                            idx += step;
                        }
                    }
                    out
                }
            };
            self.stack.push(Value::seq(out));
            return Ok(());
        }
        // A user infix declared `is assoc<list>` takes the whole list in one
        // call: `[op] 0, 1, 2` is `op(0, 1, 2)` (OneSeq's `[>>>] @a, @b`
        // chains iterables). The empty list keeps the zero-argument call below.
        if matches!(assoc, ReductionAssoc::List)
            && !list.is_empty()
            && let Some(c) = callable.clone()
        {
            let v = self.reduction_step_with_args(op_shape.as_ref(), Some(&c), list.clone())?;
            let result = if negate { Value::truth(!v.truthy()) } else { v };
            self.stack.push(result);
            return Ok(());
        }
        // [^^] and [xor] are list-associative: they check that exactly one element
        // is truthy.  Returns:
        //   - the truthy value if exactly one is truthy
        //   - Nil if more than one is truthy (short-circuits)
        //   - the last element if all are falsy
        if matches!(base_op, "^^" | "xor") {
            if list.is_empty() {
                self.stack.push(runtime::reduction_identity(base_op));
                return Ok(());
            }
            let mut found: Option<Value> = None;
            let mut multiple = false;
            let mut last = Value::NIL;
            for item in &list {
                last = item.clone();
                if item.truthy() {
                    if found.is_some() {
                        multiple = true;
                        break;
                    }
                    found = Some(item.clone());
                }
            }
            let result = if multiple {
                Value::NIL
            } else if let Some(v) = found {
                v
            } else {
                last
            };
            self.stack.push(result);
            return Ok(());
        }
        // A set operator classifies its operands by their Set/Bag/Mix type, so it
        // must see the VALUE a `$`-lexical holds, not the container. The
        // `deitemize_element` pass above strips a `Scalar`, but a plain lexical
        // read yields a `ContainerRef`, which it leaves alone -- so
        // `[(^)] $b1, $b2` classified both Bags as level 0 and returned
        // `Set.new(Bag, Bag)` (each Bag treated as one opaque element) where the
        // very same `$b1 (^) $b2` was correct, because the infix opcode receives
        // an already-dereferenced stack value.
        if is_set_op {
            for item in &mut list {
                *item = item.deref_container();
            }
            // The operator is list-associative: a candidate of the program for
            // more than two operands takes them all at once (#24729).
            if list.len() > 2
                && callable.is_none()
                && let Some(v) =
                    self.try_user_list_infix(&format!("infix:<{base_op}>"), list.clone())?
            {
                let result = if negate { Value::truth(!v.truthy()) } else { v };
                self.stack.push(result);
                return Ok(());
            }
            if list.len() > 1 && callable.is_none() {
                // The first step of a `(+)` may take two lists as they are, and
                // the only one of a `(-)` its second operand.
                let set_op = crate::runtime::SetOp::from_op(base_op);
                let added = set_op.is_some_and(|op| {
                    crate::vm::vm_set_ops::adds_lists_whole(op, &list[0], &list[1])
                });
                let taken = list.len() == 2
                    && set_op.is_some_and(|op| crate::runtime::takes_items_whole(op, &list[0]));
                for (at, item) in list.iter_mut().enumerate() {
                    if (added && at < 2) || (taken && at == 1) {
                        continue;
                    }
                    *item = self.flat_set_operand(std::mem::replace(item, Value::NIL))?;
                }
            }
            // The one-arg rule: `[(|)] $x` is `infix:<(|)>($x)`, which for
            // every set operator is a coercion (`[(|)] 3` is `Set.new(3)`,
            // `[(+)] Set.new("a")` is `("a"=>1).Bag`) -- not the bare operand
            // mutsu used to hand back.
            if list.len() == 1 && callable.is_none() {
                let coerced = self.set_reduction_one_arg(base_op, list[0].clone())?;
                self.stack.push(coerced);
                return Ok(());
            }
        }
        if list.len() > 2
            && callable.is_none()
            && let Some(op) = runtime::SetOp::from_op(base_op)
        {
            let result = self.set_op_chain(op, &list)?;
            self.stack.push(result);
            return Ok(());
        }
        if list.is_empty() && matches!(assoc, ReductionAssoc::Chain) && callable.is_some() {
            // A chain of no comparisons holds; the routine is not called.
            self.stack.push(Value::TRUE);
        } else if list.is_empty() {
            // A user-supplied operator has no identity element, so rakudo does
            // not answer an empty reduction from a table: it CALLS the routine
            // with no arguments and lets the binder complain ("Too few
            // positionals passed; expected 2 arguments but got 0"). Only
            // identity-bearing BUILTINS short-circuit -- and a callable that is
            // really a builtin was already unwrapped above.
            if let Some(c) = callable.clone() {
                let v = self.reduction_step_with_args(op_shape.as_ref(), Some(&c), Vec::new())?;
                let result = if negate { Value::truth(!v.truthy()) } else { v };
                self.stack.push(result);
                return Ok(());
            }
            self.stack.push(
                runtime::reduction_identity_opt(base_op)
                    .unwrap_or_else(|| runtime::no_zero_arg_meaning_failure(base_op)),
            );
        } else {
            // Chain-associative operators (built-in comparisons and user-defined
            // `is assoc<chain>` infixes) reduce as a conjunction of pairwise
            // applications, not a left-fold.
            let is_comparison =
                runtime::is_chain_comparison_op(base_op) || matches!(assoc, ReductionAssoc::Chain);
            if is_comparison {
                let mut result = true;
                for i in 0..list.len() - 1 {
                    let v = self.reduction_chain_step(
                        op_shape.as_ref(),
                        callable.as_ref(),
                        &list[i],
                        &list[i + 1],
                    )?;
                    let truthy = if negate { !v.truthy() } else { v.truthy() };
                    if !truthy {
                        result = false;
                        break;
                    }
                }
                self.stack.push(Value::truth(result));
            } else {
                // The same rule for one element: `[myop] 5` is
                // `infix:<myop>(5)` (which dies on arity), and an arity-1
                // routine legitimately succeeds -- `[[&one]] 5` is `one(5)`.
                // mutsu used to hand back the lone element for EVERY operator,
                // which is only correct for the identity-bearing builtins
                // handled further down.
                if list.len() == 1
                    && let Some(c) = callable.clone()
                {
                    let v = self.reduction_step_with_args(
                        op_shape.as_ref(),
                        Some(&c),
                        vec![list[0].clone()],
                    )?;
                    let result = if negate { Value::truth(!v.truthy()) } else { v };
                    self.stack.push(result);
                    return Ok(());
                }
                if base_op == "o" {
                    let mut acc = list[0].clone();
                    for item in &list[1..] {
                        acc = self.compose_operands(acc, item.clone())?;
                    }
                    self.stack.push(acc);
                    return Ok(());
                }
                // Single-element reduction with a numeric/coercing operator:
                // apply op(identity, element) so that coercions (e.g. numification
                // for `+`) happen and type errors (e.g. X::Str::Numeric for
                // `[+] "hello"`) are raised.  This matches Raku semantics where
                // `[+] "2"` returns Int 2 (not Str "2").
                // The bitwise operators' one-argument candidates: `[+|] x` is
                // `x` as it is, `[~|] x` its Str, `[?|] x` its Bool (rakudo).
                if list.len() == 1 && callable.is_none() {
                    let one = match base_op {
                        "min" if is_undefined_operand(&list[0]) => Some(Value::num(f64::INFINITY)),
                        "max" if is_undefined_operand(&list[0]) => {
                            Some(Value::num(f64::NEG_INFINITY))
                        }
                        "minmax" => Some(self.minmax_of(std::iter::once(&list[0]))?),
                        "%%" => Some(Value::TRUE),
                        "+|" | "+&" | "+^" | "&&" | "||" | "//" | "and" | "or" => {
                            Some(Self::itemize_value(list[0].clone()))
                        }
                        "x" => Some(Value::str(self.stringify_value(list[0].clone())?)),
                        "~|" | "~&" | "~^" if !value_is_buf(&list[0]) => {
                            Some(Value::str(self.stringify_value(list[0].clone())?))
                        }
                        "?|" | "?&" | "?^" => Some(Value::truth(list[0].truthy())),
                        _ => None,
                    };
                    if let Some(v) = one {
                        let result = if negate { Value::truth(!v.truthy()) } else { v };
                        self.stack.push(result);
                        return Ok(());
                    }
                }
                if list.len() == 1
                    && callable.is_none()
                    && matches!(base_op, "+" | "-" | "*" | "/" | "%" | "**" | "gcd" | "lcm")
                {
                    // `infix:<+>(\a)` is `a.Numeric`: an undefined one warns.
                    if is_undefined_operand(&list[0]) {
                        let v = self.numify_lone_operand(base_op, list[0].clone())?;
                        let result = if negate { Value::truth(!v.truthy()) } else { v };
                        self.stack.push(result);
                        return Ok(());
                    }
                    // An object that does `Real` is its own `.Numeric`; `gcd`
                    // and `lcm` take Ints.
                    if self.is_real_role_object(&list[0]) {
                        let coercion = match base_op {
                            "gcd" | "lcm" => "Int",
                            _ => "Numeric",
                        };
                        let v = self.try_compiled_method_or_interpret(
                            list[0].clone(),
                            coercion,
                            Vec::new(),
                        )?;
                        let result = if negate { Value::truth(!v.truthy()) } else { v };
                        self.stack.push(result);
                        return Ok(());
                    }
                    // Validate: non-numeric strings must throw X::Str::Numeric
                    if let ValueView::Str(s) = list[0].view()
                        && crate::runtime::str_numeric::parse_raku_str_to_numeric(&s).is_none()
                    {
                        self.stack
                            .push(crate::builtins::methods_0arg::str_numeric_failure(&s));
                        return Ok(());
                    }
                    // Coerce Instance values via Numeric()/Bridge() so that
                    // user-defined numeric types work (e.g. `[*] CustomNumify.new`).
                    // A Range's number is how many elements it has.
                    let elem = if list[0].descalarize().is_range() {
                        self.try_compiled_method_or_interpret(
                            list[0].descalarize().clone(),
                            "Numeric",
                            Vec::new(),
                        )?
                    } else {
                        self.coerce_numeric_bridge_value(list[0].clone())?
                    };
                    // A single-element reduction returns the element *numified*,
                    // NOT `op(identity, element)`. The latter is only correct for
                    // the commutative `+`/`*` (where `0 + x == x`); for `-`/`/`/
                    // `**`/`%` it would wrongly compute `0 - 5`, `1 / 5`, etc.
                    // Numify via the additive identity so `[+] "2"` is Int 2,
                    // `[-] 5` is 5, and `[/] 5` is 5 (matching Rakudo).
                    let v = self.reduction_step_with_args(
                        crate::compiled_operator::InfixShape::lower("+").as_ref(),
                        None,
                        vec![Value::int(0), elem],
                    )?;
                    let result = if negate { Value::truth(!v.truthy()) } else { v };
                    self.stack.push(result);
                    return Ok(());
                }
                // `[~] x` is `infix:<~>(x)`: see `reduce_concat_single`.
                if list.len() == 1
                    && callable.is_none()
                    && base_op == "~"
                    && let Some(v) = self.reduce_concat_single(&mut list)?
                {
                    let result = if negate { Value::truth(!v.truthy()) } else { v };
                    self.stack.push(result);
                    return Ok(());
                }
                let acc = match assoc {
                    ReductionAssoc::Right => {
                        let mut acc = list.last().cloned().unwrap_or(Value::NIL);
                        let mut right_edge = list.len().saturating_sub(1);
                        while right_edge >= step {
                            let start = right_edge - step;
                            let mut call_args = Vec::with_capacity(step + 1);
                            call_args.extend(list[start..right_edge].iter().cloned());
                            call_args.push(acc);
                            let v = self.reduction_step_with_args(
                                op_shape.as_ref(),
                                callable.as_ref(),
                                call_args,
                            )?;
                            acc = if negate { Value::truth(!v.truthy()) } else { v };
                            right_edge = start;
                        }
                        acc
                    }
                    // `[*]` of plain Ints with the built-in `*`.
                    _ if base_op == "*"
                        && callable.is_none()
                        && !negate
                        && !self.user_infix_override("infix:<*>")
                        && let Some(product) = crate::builtins::arith::int_product(&list) =>
                    {
                        product
                    }
                    _ => {
                        let mut acc = list[0].clone();
                        let mut idx = 1usize;
                        while idx + step <= list.len() {
                            let mut call_args = Vec::with_capacity(1 + step);
                            call_args.push(acc);
                            call_args.extend(list[idx..idx + step].iter().cloned());
                            let v = self.reduction_fold_step(
                                op_shape.as_ref(),
                                callable.as_ref(),
                                call_args,
                                named_source,
                                element_at(idx),
                            )?;
                            acc = if negate { Value::truth(!v.truthy()) } else { v };
                            // `notandthen` short-circuits to Empty once a defined LHS
                            // produced it: the empty Slip is absorbing, so stop folding
                            // (a plain pairwise fold would wrongly resume, because an
                            // empty Slip is undefined and the next `notandthen` would
                            // pass its RHS through).
                            if base_op == "notandthen"
                                && matches!(acc.view(), ValueView::Slip(s) if s.is_empty())
                            {
                                break;
                            }
                            idx += step;
                        }
                        acc
                    }
                };
                self.stack.push(acc);
            }
        }
        Ok(())
    }
}

/// Whether the one-argument form of the infix `op` reads the elements of a list
/// given to it, as the setting's `max`, `Z` and set operators and the
/// `andthen` family do; `infix:<+>` and the like take it as one value.
// Cost: O(k), k = length of `op`.
fn operator_reads_one_list(op: &str) -> bool {
    let base = op.strip_prefix('R').unwrap_or(op);
    matches!(
        base,
        "max" | "min" | "minmax" | "andthen" | "orelse" | "notandthen"
    ) || base.starts_with(['Z', 'X'])
        || crate::vm::vm_misc_reduction_setop::is_set_reduction_op(base)
}

/// Whether `v` is a `Buf`/`Blob` instance. A `Blob` does NOT do `Iterable`
/// in rakudo, so a reduction keeps it whole (`[~] $blob` IS the blob) even
/// though list coercion (`for`, `.rotor`, `.list`) yields its bytes.
pub(super) fn value_is_buf(v: &Value) -> bool {
    matches!(
        v.view(),
        ValueView::Instance { attributes, .. }
            if crate::value::value_buf::has_buf_elems(&attributes)
    )
}
