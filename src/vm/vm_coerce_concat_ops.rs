//! Coercion, slip, boolean, string concatenation, and Buf-value ops.
use super::*;
use crate::runtime::instance_backing::InstanceBacking;
use std::sync::Arc;

impl Interpreter {
    pub(super) fn exec_decont_op(&mut self) {
        // Strips a SINGLE level of `Scalar` itemization for slurpy flattening.
        // This is intentionally non-recursive and distinct from the recursive
        // Value::descalarize (see the decont family note in value/mod.rs §3).
        let val = self.stack.pop().unwrap();
        let new_val = match val.view() {
            ValueView::Scalar(inner) => inner.clone(),
            _ => val,
        };
        self.stack.push(new_val);
    }

    /// Snapshot a list's elements to plain VALUES (see `OpCode::DecontListElems`).
    /// Reads each element through its `ContainerRef` cell and descalarizes it, so
    /// a list-assignment RHS is fully decontainerized into a value buffer before
    /// any LHS container is written. A `Proxy` element (a `Buf` element or a
    /// QuantHash weight a list literal took by reference, #23213) is FETCHed
    /// for the same reason: `($b[0], $b[1]) = ($b[1], $b[0])` swaps.
    // Cost: O(e), e = elements, plus the FETCH of each Proxy.
    pub(super) fn exec_decont_list_elems_op(&mut self) -> Result<(), RuntimeError> {
        let val = self.stack.pop().unwrap_or(Value::NIL);
        let mut items = crate::runtime::value_to_list(&val);
        for item in &mut items {
            let value = std::mem::replace(item, Value::NIL)
                .into_deref()
                .into_descalarized();
            *item = if value.is_proxy_value() {
                self.auto_fetch_proxy(&value)?
            } else {
                value
            };
        }
        self.stack.push(Value::real_array(items));
        Ok(())
    }

    /// `SlipPositionals`: what `|x` passes to a routine that ignores named
    /// arguments. A hash or a pair is nothing but named arguments, a capture
    /// or a match has both kinds, and any other value passes its elements.
    // Cost: O(p), p = the positionals of a capture or match; else O(1).
    pub(super) fn exec_slip_positionals_op(&mut self) {
        let Some(top) = self.stack.last() else {
            return;
        };
        let value = top.deref_container();
        let positionals = match value.view() {
            ValueView::Hash(_) | ValueView::Pair(..) | ValueView::ValuePair(..) => Vec::new(),
            ValueView::Capture { positional, .. } => positional.to_vec(),
            _ if value.is_match_instance() => {
                let captures = value.match_list();
                captures
                    .as_ref()
                    .map(crate::runtime::value_to_list)
                    .unwrap_or_default()
            }
            // `MakeSlip` looks through the container itself.
            _ => return,
        };
        self.stack.pop();
        self.stack.push(Value::slip(positionals));
    }

    /// `MakeSlip` on the entry `depth` below the stack top (`MakeSlipAt`).
    // Cost: O(e + d), e = elements slipped, d = depth.
    pub(super) fn exec_make_slip_at_op(&mut self, depth: usize) -> Result<(), RuntimeError> {
        let at = self.stack.len() - 1 - depth;
        let above = self.stack.split_off(at + 1);
        self.exec_make_argument_slip_op()?;
        self.stack.extend(above);
        Ok(())
    }

    /// `MakeSlip`: the `|EXPR` of an argument list. An argument list has no
    /// lazy tail, so a lazy list that ends gives one argument per element
    /// (`f(|@lazy)`, #24083). One that may not end stays one lazy item, which
    /// a slurpy parameter reads on demand.
    // Cost: O(e), e = elements slipped, plus producing those of a lazy list.
    pub(super) fn exec_make_argument_slip_op(&mut self) -> Result<(), RuntimeError> {
        self.fetch_proxy_on_stack(0)?;
        if let Some(operand) = self.stack.pop() {
            let operand = operand.into_deref().into_descalarized();
            if let Some(slip) = Self::plain_array_slip(&operand) {
                self.stack.push(slip);
                return Ok(());
            }
            // The general slip reads through the same containers.
            self.stack.push(operand.clone());
            self.reify_ending_lazy_array(&operand)?;
        }
        self.exec_make_slip_op()?;
        if self.stack.last().is_some_and(Value::is_lazy_tail_slip)
            && let Some(slip) = self.stack.pop()
        {
            let slip = self.reify_lazy_slip_tail(slip)?;
            self.stack.push(slip);
        }
        Ok(())
    }

    /// `MakeListSlip`: a slip whose pairs are items, not named arguments.
    // Cost: O(e + d), e = elements slipped, d = depth.
    pub(super) fn exec_make_list_slip_op(&mut self, depth: usize) -> Result<(), RuntimeError> {
        self.fetch_proxy_on_stack(depth)?;
        let at = self.stack.len() - 1 - depth;
        let operand = self.stack[at].clone().into_deref().into_descalarized();
        if let ValueView::Junction { kind, values } = operand.view() {
            // `|(1|2)` is the Junction of two Slips.
            let slips = values
                .iter()
                .map(|v| Value::slip(vec![v.clone()]))
                .collect();
            self.stack[at] = Value::junction(kind, slips);
        } else if operand.is_any_pair_value() {
            self.stack[at] = Value::slip(vec![Self::containerize_pair_item(operand)]);
        } else if let Some(pairs) = operand.hash_pairs() {
            self.stack[at] = Value::slip(pairs);
        } else if depth == 0 {
            self.exec_make_slip_op()?;
        } else {
            self.exec_make_slip_at_op(depth)?;
        }
        // `|%h` slips the Pairs of the hash as items, which bind positionally.
        let items = match self.stack[at].view() {
            ValueView::Slip(items)
                if items
                    .iter()
                    .any(|item| matches!(item.view(), ValueView::Pair(..))) =>
            {
                Some(
                    items
                        .iter()
                        .cloned()
                        .map(Self::containerize_pair_item)
                        .collect(),
                )
            }
            _ => None,
        };
        if let Some(items) = items {
            self.stack[at] = Value::slip(items);
        }
        Ok(())
    }

    /// The Array `depth` entries below the stack top becomes the List of its
    /// elements' containers
    /// (`OpCode::ArrayElementCells`).
    // Cost: O(e), e = elements.
    pub(super) fn exec_array_element_cells_op(&mut self, depth: usize) {
        let at = self.stack.len() - 1 - depth;
        let operand = self.stack[at].clone().into_deref().into_descalarized();
        // An `is Array` instance's elements are its storage's.
        let operand =
            crate::vm::vm_storage_backed_instance::storage_backed_step_target(&operand, true)
                .unwrap_or(operand);
        if let Some(cells) = crate::vm::vm_array_lazy_tail::lazy_array_cells(&operand) {
            self.stack[at] = cells;
        } else if let Some(cells) = Self::array_element_cells(&operand) {
            self.stack[at] = Value::array(cells);
        }
    }

    /// `OpCode::CaptureSlipCells`. An Array of native elements has no containers
    /// to hand over.
    // Cost: O(e), e = elements.
    #[inline(never)]
    pub(super) fn exec_capture_slip_cells_op(&mut self) -> Result<(), RuntimeError> {
        let Some(operand) = self.stack.last() else {
            return Ok(());
        };
        let operand = operand.clone().into_deref().into_descalarized();
        let cells = match operand.view() {
            ValueView::Array(data, _)
                if data
                    .value_type
                    .as_deref()
                    .is_some_and(crate::native_types::is_native_type_name) =>
            {
                None
            }
            ValueView::Array(..) => Self::array_element_cells(&operand).map(Value::array),
            // A named argument is the entry's container, too.
            ValueView::Hash(map) if !operand.is_immutable_map() && !map.has_typed_keys() => operand
                .hash_element_cells(|key, cell| Value::pair(key.to_string(), cell))
                .map(Value::slip),
            _ => None,
        };
        if let (Some(cells), Some(top)) = (cells, self.stack.last_mut()) {
            let slipped = matches!(cells.view(), ValueView::Slip(_));
            *top = cells;
            if slipped {
                return Ok(());
            }
        }
        self.exec_make_slip_op()
    }

    /// `OpCode::SlipArgCells`: the operand of a `|EXPR` argument gives its
    /// elements' containers to a callee that binds containers. An element that
    /// is a Pair stays a value, which the spread keeps positional.
    // Cost: the callee lookup, plus O(e) for such a callee, e = elements.
    #[inline(never)]
    pub(super) fn exec_slip_arg_cells_op(
        &mut self,
        code: &CompiledCode,
        slip: &crate::opcode::SlipArgMark,
    ) -> Result<(), RuntimeError> {
        let at = self.stack.len() - 1 - slip.depth as usize;
        // Most callees bind no container: an array then stays as it is.
        let is_array =
            self.stack[at].with_deref(|operand| matches!(operand.view(), ValueView::Array(..)));
        if is_array && !self.rw_arg_callee_binds_container(code, &slip.mark) {
            return Ok(());
        }
        let operand = self.stack[at].clone().into_deref().into_descalarized();
        // The elements of a native array are in no Scalar.
        let holds_natives = matches!(operand.view(), ValueView::Array(data, _)
            if data.value_type.as_deref().is_some_and(crate::native_types::is_native_type_name));
        if holds_natives || matches!(operand.view(), ValueView::Capture { .. }) {
            return Ok(());
        }
        if let ValueView::Hash(data) = operand.view() {
            let named = crate::opcode::RwArgCalleeMark {
                positional: crate::opcode::RWARG_NAMED,
                ..slip.mark.clone()
            };
            // The keys of an object hash are not the names it passes, and the
            // values of a `Map` are in no container.
            if !data.has_typed_keys()
                && !data.bare_values
                && !operand.is_immutable_map()
                && (self.rw_arg_callee_binds_container(code, &slip.mark)
                    || self.rw_arg_callee_binds_container(code, &named))
            {
                let pairs = operand
                    .hash_element_cells(|key, cell| Value::pair(key.to_string(), cell))
                    .unwrap_or_default();
                self.stack[at] = Value::slip(pairs);
            }
            return Ok(());
        }
        if !is_array && !self.rw_arg_callee_binds_container(code, &slip.mark) {
            return Ok(());
        }
        self.reify_ending_lazy_array(&operand)?;
        // The elements still to come have no container yet.
        if Self::lazy_array_view(&operand).is_some() {
            return Ok(());
        }
        let operand =
            crate::vm::vm_storage_backed_instance::storage_backed_step_target(&operand, true)
                .unwrap_or(operand);
        if let Some(cells) = Self::array_element_cells(&operand) {
            let items = cells.into_iter().map(|cell| {
                let value = cell.deref_container();
                if value.is_any_pair_value() {
                    value
                } else {
                    cell
                }
            });
            self.stack[at] = Value::array(items.collect());
        }
        Ok(())
    }

    /// `|@a` of an Array or List that is its elements and nothing more: no
    /// lazy tail, no dimensions to walk, and no other thread that may
    /// restructure it meanwhile. `None` leaves `val` to the general slip,
    /// whose `Array` arm says why a Pair element becomes a positional one.
    // Cost: O(n), n = elements.
    pub(super) fn plain_array_slip(val: &Value) -> Option<Value> {
        let ValueView::Array(items, kind) = val.view() else {
            return None;
        };
        if kind.is_shaped()
            || items.lazy_tail.is_some()
            || crate::value::container_lock::multi_mutator_threads_live()
        {
            return None;
        }
        Some(Value::slip(
            items
                .iter()
                .map(|item| Self::containerize_pair_item(item.clone()))
                .collect(),
        ))
    }

    /// What `|$x` slips for a value with a role or a value mixed in (`@list but
    /// R`): the list, hash, Capture, ... below the mixin, or else what a `list`
    /// method of the role or of the object's class gives. Every other value is
    /// itself.
    // Cost: O(1), a tag probe, unless a `list` method runs.
    fn mixed_in_slip_operand(&mut self, val: Value) -> Result<Value, RuntimeError> {
        if !val.is_mixin_value() {
            return Ok(val);
        }
        let inner = crate::value::rat_parts::unwrap_mixin(val.clone())
            .into_deref()
            .into_descalarized();
        let supplies_list = match inner.view() {
            ValueView::Array(..)
            | ValueView::Seq(_)
            | ValueView::Slip(_)
            | ValueView::LazyList(_)
            | ValueView::Hash(_)
            | ValueView::Set(..)
            | ValueView::Bag(..)
            | ValueView::Mix(..)
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Capture { .. } => return Ok(inner),
            _ if inner.is_range() => return Ok(inner),
            ValueView::Instance { class_name, .. } => {
                self.has_user_method(class_name.as_str(), "list")
            }
            _ => false,
        };
        if supplies_list || self.types.mixin_composes_method(&val, "list") {
            return Ok(self
                .try_compiled_method_or_interpret(val, "list", Vec::new())?
                .into_deref()
                .into_descalarized());
        }
        Ok(val)
    }

    /// Replaces the operand `depth` places below the top of the stack, when it
    /// is a `Proxy`, by what it FETCHes: a list operator works on that value.
    // Cost: O(1), plus the FETCH.
    pub(super) fn fetch_proxy_on_stack(&mut self, depth: usize) -> Result<(), RuntimeError> {
        let Some(at) = self.stack.len().checked_sub(depth + 1) else {
            return Ok(());
        };
        if self.stack[at].is_proxy_value() {
            let proxy = self.stack[at].clone();
            self.stack[at] = self.auto_fetch_proxy(&proxy)?;
        }
        Ok(())
    }

    pub(super) fn exec_make_slip_op(&mut self) -> Result<(), RuntimeError> {
        self.fetch_proxy_on_stack(0)?;
        let val = self.stack.pop().unwrap();
        // Slipping (`|EXPR`) always flattens through containers/itemization, e.g.
        // `|$_` where the topic is an itemized Seq element must expand the Seq's
        // values (`($seq,).map(|*)`), not wrap the Seq as a single slip item.
        let val = val.into_deref().into_descalarized();
        if let Some(slip) = Self::plain_array_slip(&val) {
            self.stack.push(slip);
            return Ok(());
        }
        // `|$f` is `$f.Slip`, and a Failure answers that method call by
        // throwing its exception, handled or not (rakudo), instead of being
        // wrapped as one slip item (#19958).
        crate::vm::vm_var_ops::throw_if_failure(&val)?;
        let val = self.mixed_in_slip_operand(val)?;
        let val = crate::value::lazy_iterator_use::own_lazy_seq(val)?;
        // A lazy-tailed Array slips as its lazy view (ADR-19760).
        let val = Self::lazy_array_view(&val).unwrap_or(val);
        // `|$member` of a `my Array enum` slips its base value's elements.
        let val = Self::enum_aggregate_base(&val, "list").unwrap_or(val);
        // A Range with an endpoint object doing `Real` slips the elements it
        // lists through the object's `.Bridge` (`|^$obj`, #20925).
        let val = if Self::is_object_endpoint_range(&val) {
            self.object_endpoint_range_list(&val)?.unwrap_or(val)
        } else {
            val
        };
        // `|$obj` is `$obj.Slip`, which `Any` derives from `self.list`: an
        // instance whose class supplies `list` (and no `Slip` of its own)
        // slips that list's elements, not itself as one item. The `list`
        // and `iterator` calls dispatch through the compiled resolver.
        if let ValueView::Instance { class_name, .. } = val.view() {
            let cn = class_name.resolve();
            // A `Range`/`Seq`/`List` subclass with its own `iterator` (and no
            // `list`/`Slip`) slips what that iterator yields: a lazy iterator rides the Slip as one lazy
            // list (as an unbounded Range does below) instead of being drained,
            // so `|$naturals` of a never-ending `Range` subclass does not hang.
            if crate::builtins::native_base::has_iterable_payload(&val)
                && self.has_user_method(&cn, "iterator")
                && !self.has_user_method(&cn, "list")
                && !self.has_user_method(&cn, "Slip")
            {
                let iterator =
                    self.try_compiled_method_or_interpret(val.clone(), "iterator", Vec::new())?;
                if self.is_lazy_user_iterator(&iterator)? {
                    self.stack.push(Value::slip(vec![
                        crate::vm::vm_user_iterator_lazy::lazy_list_over_user_iterator(iterator),
                    ]));
                } else {
                    let (items, _) = self.drive_iterator_value_items(iterator)?;
                    self.stack.push(Value::slip(
                        items
                            .into_iter()
                            .map(Self::containerize_pair_item)
                            .collect(),
                    ));
                }
                return Ok(());
            }
            // A `Seq` or `Range` subclass slips the elements of the value it
            // carries (its inherited `list`).
            // A `Supply` slips what it delivers (`Any.Slip` is
            // `self.list.Slip`), which waits for its end.
            if (self.has_user_method(&cn, "list")
                || matches!(cn.as_str(), "Supply")
                || crate::builtins::native_base::has_iterable_payload(&val)
                || crate::builtins::native_base::quanthash_payload(&val).is_some())
                && !self.has_user_method(&cn, "Slip")
            {
                let list =
                    self.try_compiled_method_or_interpret(val.clone(), "list", Vec::new())?;
                if !matches!(list.view(), ValueView::Instance { .. }) {
                    self.stack.push(list);
                    return self.exec_make_slip_op();
                }
            }
        }
        if let ValueView::Channel(channel) = val.view() {
            self.stack.push(Self::channel_list(&channel));
            return self.exec_make_slip_op();
        }
        // A `Stash` is a `Map` of its symbols, so `|$pkg.WHO` slips the
        // symbol pairs exactly as `|%h` does (UML::Translators builds
        // `($name => $pkg, |$pkg.WHO)` to walk a namespace).
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = val.view()
            && crate::value::types::is_stash_class_name(class_name.as_str())
            && let Some(symbols) = attributes.as_map().get(crate::sym!("symbols")).cloned()
        {
            self.stack.push(symbols);
            return self.exec_make_slip_op();
        }
        // An `is Hash` / `is Array` subclass instance is its storage, so
        // `|$obj` slips what `|%h` / `|@a` would: pairs (named arguments, in
        // an argument list) or elements.
        if let ValueView::Instance { attributes, .. } = val.view()
            && let Some(storage) = {
                let attrs = attributes.as_map();
                attrs
                    .get(crate::symbol::wk::hash_storage())
                    .or_else(|| attrs.get(crate::symbol::wk::array_storage()))
                    .cloned()
            }
        {
            self.stack.push(storage);
            return self.exec_make_slip_op();
        }
        // An object of a class derived from `Pair` slips as the Pair it is.
        if let Some(pair) = crate::builtins::map_hash_coerce::subclass_pair(&val) {
            self.stack.push(pair);
            return self.exec_make_slip_op();
        }
        // A gather, or a sequence generated as it is read, may never end.
        if let Some(slip) = self.gather_slip(&val, true)? {
            self.stack.push(slip);
            return Ok(());
        }
        // A deferred Seq (`Seq.new($iterator)`, `IO::Handle.lines`) must first
        // pull all elements from its source (ADR-0034), else `|$seq` yields
        // nothing. `|EXPR` steals the source like `.iterator`/`.list` (a
        // second `|$seq` on the same Seq must not silently re-slip nothing).
        if let ValueView::Seq(body) = val.view()
            && body.needs_touch()
        {
            let body = Arc::clone(&body);
            let (pulled, _) = self.take_seq_body(&body)?;
            self.stack.push(Value::slip(pulled));
            return Ok(());
        }
        // A `gather`-sourced `LazyList` slipped with `|` must run its body: a
        // plain `gather` is FORCED now (side effects included) and yields its
        // taken values; the `match` arm below only read the still-empty cache, so
        // `|(gather { $x++; take … })` slipped nothing and never ran `$x++`. An
        // explicitly-`lazy` gather (`|(lazy gather …)`) stays lazy so its side
        // effects fire only on later reification (`@a.eager`) — pushing the
        // `LazyList` value itself preserves that deferred tail. Non-gather lazy
        // lists get the same treatment: a genuinely lazy one (an infinite
        // `[\*] 1..*` scan, `1...*`, `(1..*).map(...)`) rides the Slip as ONE
        // item, which the list constructor (`exec_make_array_op`) turns into a
        // lazy tail. Forcing a prefix here instead reified up to 200,000
        // elements -- a factorial scan ran out of memory (Math::Handy).
        // An on-demand pull list (`IO::CatHandle.lines`, `Channel.list`) is
        // finite and has nothing cached until pulled, so it is forced too.
        if let ValueView::LazyList(ll) = val.view()
            && (ll.is_from_gather() || ll.renders_lazy_placeholder() || ll.is_cat_pull())
        {
            if ll.renders_lazy_placeholder() {
                self.stack.push(Value::slip(vec![val.clone()]));
            } else {
                let pulled = self.force_lazy_list_vm(&ll)?;
                self.stack.push(Value::slip(pulled));
            }
            return Ok(());
        }
        // An unbounded Range (`|(1..*)`, `|("a"..*)`) rides the Slip the same
        // way, as its `.succ`-stepping LazyList: flattening it here reified a
        // 1M-element prefix and made `(0, |(1..*))` a finite, non-lazy list
        // (#10862).
        if let Some(ll) = crate::runtime::unbounded_range::lazy_list(&val) {
            let ll = Value::lazy_list(crate::gc::Gc::new(ll));
            self.stack.push(Value::slip(vec![ll]));
            return Ok(());
        }
        // The arms below walk an Array/Hash's backing node; another thread
        // sharing it can restructure it meanwhile, so read a copy taken under
        // its stripe (ADR-0068 §16, #13079).
        let val = crate::value::container_read::shared_snapshot(&val).unwrap_or(val);
        let val = if val.holds_seq_body() && !val.is_seq_value() {
            self.take_hyper_seq(val.descalarize().clone())?
        } else {
            val
        };
        let items = match val.view() {
            // ADR-0021 I4: `|@l` / `|$list` produce POSITIONAL arguments even
            // when an element happens to be a Pair (e.g. a literal `x => 1`
            // sitting in an array, which mints the named flavour today absent
            // an argument-position boundary to erase it). Containerize each
            // element here, at the one place that knows these came from a
            // positional container, rather than trying to recover that
            // context later in `append_slip_item`.
            // A multi-dimensional shaped array slips its leaves (#14248).
            ValueView::Array(items, ..) => {
                crate::value::shaped_array::shaped_array_iteration_leaves(&val)
                    .unwrap_or_else(|| items.to_vec())
                    .into_iter()
                    .map(Self::containerize_pair_item)
                    .collect()
            }
            // A nested Slip's items were already finalized by the
            // `exec_make_slip_op` call that built it (positional-source
            // elements containerized, a bare-Pair/Hash source promoted to
            // named) — re-processing here would re-flip an already-correct
            // named item back to positional. Pass through unchanged.
            ValueView::Slip(items) => (*items).to_vec(),
            ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => items
                .iter()
                .cloned()
                .map(Self::containerize_pair_item)
                .collect(),
            ValueView::Capture { positional, named } => {
                // I5: a Capture's lanes are already classified by the call
                // site that built it; replay them verbatim by lane rather
                // than reclassifying by value flavour (positional stays
                // positional, named stays named).
                let mut items: Vec<Value> = positional
                    .iter()
                    .cloned()
                    .map(Self::containerize_pair_item)
                    .collect();
                for (k, v) in named.iter() {
                    items.push(Value::pair(k.clone(), v.clone()));
                }
                items
            }
            ValueView::Instance { .. } if val.is_match_instance() => {
                // A Match is Capture-like when slipped directly: its
                // positional captures become positional arguments and its
                // named captures become named arguments. Treating it as an
                // ordinary scalar loses every capture and passes the whole
                // Match as one argument (`|$/.list` is not this operation).
                let mut items = val
                    .match_list()
                    .map(|list| {
                        let captures = list
                            .as_list_items()
                            .map(<[Value]>::to_vec)
                            .unwrap_or_else(|| crate::runtime::value_to_list(&list));
                        captures
                            .into_iter()
                            .map(Self::containerize_pair_item)
                            .collect::<Vec<_>>()
                    })
                    .unwrap_or_default();
                if let Some(ValueView::Hash(named)) = val.match_named().as_ref().map(Value::view) {
                    for (key, value) in named.iter() {
                        items.push(Value::pair(key.clone(), value.clone()));
                    }
                }
                items
            }
            // typed_pair decodes an object hash's `.WHICH` store keys back to
            // the original key objects (plain hashes get `Pair(str_key, v)`).
            // I4: `|%h` is always named, so promote every entry here rather
            // than leaving it to `append_slip_item` to guess.
            ValueView::Hash(map) => {
                // A plain (non-object) hash's keys are `Str`, so the general
                // route below -- `typed_pair` mints a `ValuePair(Str, v)` and
                // `namify_pair_item` immediately throws it away and rebuilds it
                // as `Pair(String, v)` -- pays for a discarded `Arc<String>`,
                // a discarded `ValuePair`, and a second stringification of the
                // key, per entry. `|%h` on a 6-key hash is the single largest
                // allocation site in `benchmarks/bench-ctor.raku` (#7561), so
                // build the named Pair once when the key is known to be a Str.
                let typed = map.has_typed_keys();
                map.iter()
                    .map(|(k, v)| {
                        // A hash stores each value in its own `Scalar`; a named
                        // argument carries the bare value, so built-in methods
                        // that match `:p(True)` by value see it (#17293).
                        let v = v.clone().into_descalarized();
                        if typed {
                            crate::vm::vm_call_helpers::namify_pair_item(map.typed_pair(k, v))
                        } else {
                            Value::pair(k.clone(), v)
                        }
                    })
                    .collect()
            }
            // A QuantHash's `.Slip` is its `.list`, i.e. its Pairs, as positional
            // items (`%b = |$counts.BagHash` refills a BagHash from them; CRDT).
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
                crate::runtime::utils::value_to_list(&val)
                    .into_iter()
                    .map(Self::containerize_pair_item)
                    .collect()
            }
            ValueView::LazyList(ll) => {
                let items = ll.cache.lock().unwrap().clone().unwrap_or_default();
                items
                    .into_iter()
                    .map(Self::containerize_pair_item)
                    .collect()
            }
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => crate::runtime::utils::value_to_list(&val),
            // A `Buf`/`Blob` is Positional, so `|$buf` slips its ELEMENTS, at the
            // buffer's own width — `|blob32.new(7, 8)` is `slip(7, 8)`, not a
            // one-item slip holding the buffer. `Digest::RIPEMD` ends with
            // `map |*.polymod(256 xx 3), |$reduced_blob32`, which fed the
            // WhateverCode the whole Blob and digested a numified 0.
            // A type object (`|Buf`) carries no element storage and stays one
            // item, as in Rakudo.
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if crate::runtime::utils::is_buf_or_blob_class(class_name.as_str())
                && crate::value::value_buf::has_buf_elems(&attributes) =>
            {
                crate::value::value_buf::buf_elems_or_empty(&attributes)
            }
            // An `is Array`/`is List` subclass instance is Positional, so
            // `|$vec` slips its ELEMENTS, not a one-item slip holding the
            // instance (rakudo: `|SortedArray.new(3,2,1,4)` is
            // `slip(3, 2, 1, 4)`). The elements are the backing storage even
            // when the class overrides `iterator` -- measured: the override
            // does NOT reach `|`, only the Iterable-protocol methods.
            ValueView::Instance { attributes, .. }
                if attributes.contains_key(crate::symbol::wk::array_storage()) =>
            {
                let storage = attributes
                    .as_map()
                    .get(crate::symbol::wk::array_storage())
                    .cloned()
                    .unwrap_or_else(|| Value::real_array(Vec::new()));
                crate::runtime::utils::value_to_list(&storage)
                    .into_iter()
                    .map(Self::containerize_pair_item)
                    .collect()
            }
            // Slipping a bare value (`|$pair`, `|Pair.new(...)`) always
            // produces a NAMED argument regardless of the Pair's own stored
            // flavour (I4) — this is the one case where the value itself,
            // not a container it lives in, decides named-ness by being
            // slipped directly.
            // An `Iterable` object is one item of the slip, no longer held in a
            // `$`: a `*@a` parameter takes the elements of `f(|$obj)`.
            ValueView::Instance { .. } if val.instance_is_itemized() => {
                vec![val.with_instance_itemized(false)]
            }
            _ => vec![crate::vm::vm_call_helpers::namify_pair_item(val)],
        };
        self.stack.push(Value::slip(items));
        Ok(())
    }

    pub(super) fn exec_not_op(&mut self) -> Result<(), RuntimeError> {
        // A plain `True`/`False` (a comparison's result) is its own truth: the
        // NaN-box word answers, as `pop_loop_condition` reads it (#18034).
        if let Some(top) = self.stack.last_mut() {
            let word = top.nanbox_bits();
            if word == Value::TRUE.nanbox_bits() {
                *top = Value::FALSE;
                return Ok(());
            }
            if word == Value::FALSE.nanbox_bits() {
                *top = Value::TRUE;
                return Ok(());
            }
        }
        let val = self.stack.pop().unwrap();
        if self.is_plain_lazy_match(&val) {
            self.stack.push(Value::truth(!val.truthy()));
            return Ok(());
        }
        let val = val.hllize_operand();
        // Boolifying a Failure marks it as handled
        val.mark_failure_handled();
        let t = self.eval_truthy_result(&val)?;
        self.stack.push(Value::truth(!t));
        Ok(())
    }

    /// `Not` applied to every eigenstate of a Junction (recursively), keeping
    /// its kind.
    pub(super) fn exec_not_threaded_op(&mut self) {
        let val = self.stack.pop().unwrap();
        let out = self.not_threaded(&val);
        self.stack.push(out);
    }

    fn not_threaded(&mut self, val: &Value) -> Value {
        if let ValueView::Junction { kind, values } = val.view() {
            let negated = values.iter().map(|v| self.not_threaded(v)).collect();
            return Value::junction(kind, negated);
        }
        val.mark_failure_handled();
        Value::truth(!self.eval_truthy(val))
    }

    // Cost: O(1) for most values; O(1) amortized more for an instance whose
    // type declares `^find_method` (the user metamethod runs).
    pub(super) fn exec_bool_coerce_op(&mut self) -> Result<(), RuntimeError> {
        let val = self.stack.pop().unwrap();
        if self.is_plain_lazy_match(&val) {
            self.stack.push(Value::truth(val.truthy()));
            return Ok(());
        }
        // `?(True but R)` is the value itself, as `.Bool` of a Bool is.
        if crate::value::mixin_identity::prefix_coercion_keeps_mixin(&val, "Bool")
            && !self.types.mixin_composes_method(&val, "Bool")
        {
            self.stack.push(val);
            return Ok(());
        }
        let out = match val.view() {
            ValueView::Regex(_)
            | ValueView::RegexWithAdverbs { .. }
            | ValueView::Routine { is_regex: true, .. } => {
                // The IMPLICIT topic of a bare regex coerces quietly -- see
                // `quiet_topic_for_regex_match`.
                Value::truth(self.regex_bool(&val, true)?)
            }
            // A type with a user `^find_method` answers `.Bool` itself, as
            // `?$obj` is `$obj.Bool` (Object::Trampoline).
            ValueView::Instance { .. }
                if let Some(r) = self.try_user_find_method_dispatch(&val, "Bool", &[]) =>
            {
                Value::truth(self.eval_truthy_result(&r?)?)
            }
            _ => {
                // Boolifying a Failure marks it as handled
                val.mark_failure_handled();
                let truth = match self.truth_by_own_defined(&val) {
                    Some(truth) => truth?,
                    None => self.eval_truthy_result(&val)?,
                };
                Value::truth(truth)
            }
        };
        self.stack.push(out);
        Ok(())
    }

    // Cost: see `concat_values`.
    pub(crate) fn exec_concat_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.infix_concat(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// Infix `~` on two owned operands: junction threading, the `.Stringy`
    /// coercion of each operand, then `concat_values`. The one implementation
    /// behind the `~` opcode and the builtin `.reduce(&[~])` fold. Taking the
    /// operands by value is what lets an unshared left `Str` grow in place.
    // Cost: see `concat_values`.
    pub(crate) fn infix_concat(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        // Plain `Str`/`Int`/`Num` operands, the common `~`: no BOOT box to
        // hllize, no junction to thread, no `.Stringy`/`.Str` to dispatch
        // (`coerce_stringy_operand` answers all three unchanged) and no Blob,
        // so only a user `infix:<~>` could answer
        // differently. Each step below declines such operands one probe at a
        // time (~800 Ir per `~`).
        if plain_concat_operand(&left)
            && plain_concat_operand(&right)
            && !self.user_infix_override("infix:<~>")
        {
            return Ok(crate::builtins::str_prim::concat(left, &right));
        }
        // A raw BOOT scalar box is its high-level value at an operator (#12881).
        let left = left.hllize_operand();
        let right = right.hllize_operand();
        // Thread over junctions — concat uses left-first threading
        // (unlike arithmetic/comparison which uses right-first for tighter
        // junctions). When both operands are junctions and the right is
        // tighter, we thread left first and swap the junction kinds.
        let threads = |operand: &Value| matches!(operand.view(), ValueView::Junction { .. });
        if threads(&left) || threads(&right) {
            // An undefined value beside a junction is text ahead of the
            // threading, so it warns once (#25063).
            if !self.user_infix_override("infix:<~>") {
                let undefined = |operand: &Value| {
                    crate::vm::vm_undefined_operands::is_undefined_operand(
                        &operand.deref_container(),
                    )
                };
                if undefined(&left) {
                    let text = self.concat_operand(left)?;
                    return self.eval_concat_with_junctions(text, right);
                }
                if undefined(&right) {
                    let text = self.concat_operand(right)?;
                    return self.eval_concat_with_junctions(left, text);
                }
            }
            return self.eval_concat_with_junctions(left, right);
        }
        // A user `infix:<~>` candidate sees the operands before they are
        // stringified: one the unit declares or imports, or one a block-scoped
        // `use` bound for this op (ADR-8751 stage 2). `$x ~= $y` and the
        // reductions over `~` come here too (#13791).
        if let Some(value) = self.try_user_concat(&left, &right)? {
            return Ok(value);
        }
        // Infix `~` stringifies an operand via `.Stringy` (falling back to `.Str`),
        // so an operand whose class defines a user `Stringy`/`Str` must dispatch it
        // — the pure `concat_values` only knows `.gist` (rendering `Foo()`). This is
        // an internal redispatch with no surrounding CallMethod op, so drain any
        // captured-outer writeback into the caller's slot (Slice 1b render pattern).
        let caller_code = self.current_code;
        // A user `^find_method` is asked for `.Str`, as rakudo's infix `~`
        // does (`find_method_intercept`).
        let left = match self.user_find_method_stringify(&left, "Str") {
            Some(r) => r?,
            None => self.concat_operand(left)?,
        };
        let right = match self.user_find_method_stringify(&right, "Str") {
            Some(r) => r?,
            None => self.concat_operand(right)?,
        };
        self.reconcile_caller_after_internal_dispatch(caller_code);
        Self::concat_values(left, right)
    }

    /// An operand of infix `~` as its text: [`Self::coerce_stringy_operand`],
    /// but an object that is a number (`class V is Int`) is read through its
    /// `Str`, past any `Stringy` it declares, as rakudo's `Real` candidates do.
    // Cost: as `coerce_stringy_operand`.
    pub(crate) fn concat_operand(&mut self, operand: Value) -> Result<Value, RuntimeError> {
        if let Some(class) = operand.plain_instance_class()
            && self.has_user_method(class.as_str(), "Stringy")
            && crate::value::numeric_payload::numeric_subclass_payload(&operand).is_some()
        {
            let text = self.try_compiled_method_or_interpret(operand, "Str", Vec::new())?;
            return self.coerce_stringy_operand(text);
        }
        self.coerce_stringy_operand(operand)
    }

    /// Whether a string context (`~`, interpolation, `eq`) may probe `.Stringy`
    /// on an instance of `class_name` before `.Str`. Rakudo stringifies via
    /// `.Str`, so a class whose only catch-all is `FALLBACK` must not have a
    /// `Stringy` call reach it (CSS::Writer's `FALLBACK($name, $val, |c)`).
    // Cost: O(1) amortized, two memoized `has_user_method` probes.
    pub(crate) fn probes_stringy_before_str(&mut self, class_name: &str) -> bool {
        self.has_user_method(class_name, "Stringy") || !self.has_user_method(class_name, "FALLBACK")
    }

    /// Coerce an operand whose class defines a `Stringy`/`Str` to its
    /// string value (Raku infix `~` uses `.Stringy`, falling back to `.Str`;
    /// the string comparators `eq`/`lt`/… use `.Str`). Plain values and
    /// instances without a stringifier pass through unchanged (the pure
    /// `concat_values` / `to_str_context` handle those, including built-in
    /// `.gist`/`.Str`). Shared by infix `~` and the string-comparison ops.
    // Cost: O(1) for a plain `Str`; otherwise O(1) probes plus the operand's
    // own stringifier (a user method, a Seq reify, a list's elements).
    pub(crate) fn coerce_stringy_operand(&mut self, v: Value) -> Result<Value, RuntimeError> {
        self.coerce_stringy_operand_named(v, None)
    }

    /// [`Self::coerce_stringy_operand`] for the operand the source calls
    /// `name`, which the warning about a type object repeats.
    // Cost: as `coerce_stringy_operand`.
    pub(crate) fn coerce_stringy_operand_named(
        &mut self,
        v: Value,
        name: Option<&str>,
    ) -> Result<Value, RuntimeError> {
        // A plain `Str` is its own `.Stringy`: none of the steps below (a
        // Proxy FETCH, a Seq reify, a Failure, Nil's warning, a mixin's,
        // subclass's or object's own stringifier) applies to one, and every
        // one of them answers it unchanged. Infix `~`, `eq` and the other
        // string operators coerce two operands per call, so this skips a
        // dozen probes on their most common operand.
        //
        // A plain `Int` or `Num` is answered unchanged for the same reason:
        // it is not an `Instance`, `Package`, Proxy, Seq, Failure, Rational,
        // Nil, Code, mixin or list, so every probe below declines it and the
        // last match returns it as is (the pure `concat_values` renders it).
        if matches!(
            v.view(),
            ValueView::Str(_) | ValueView::Int(_) | ValueView::Num(_)
        ) {
            return Ok(v);
        }
        // A Junction operand is coerced per eigenstate, as the operator it
        // feeds autothreads over them: `any($obj) eq 'x'` compares `$obj`'s
        // own `.Str`, not the pure stringifier's `Cls<id>` fallback.
        if v.is_junction_value()
            && let ValueView::Junction { kind, values } = v.view()
        {
            let values = values.clone();
            let mut coerced = Vec::with_capacity(values.len());
            for item in values.iter() {
                coerced.push(self.coerce_stringy_operand(item.clone())?);
            }
            return Ok(Value::junction(kind, coerced));
        }
        // An exact `ObjAt` / `ValueObjAt` instance (`.WHICH`) is its identity
        // text unless the program gave the class a stringifier. None of the
        // probes below (Proxy, Seq, Failure, Nil, mixin, list, subclass) can
        // claim one, so it is answered before them: Monad keys its type cache
        // by `M.WHICH ~ '|' ~ T.WHICH`, two of these per key (#17331).
        if let ValueView::Instance { class_name, .. } = v.view()
            && (class_name == crate::sym!("ObjAt") || class_name == crate::sym!("ValueObjAt"))
        {
            let cn = class_name.as_str();
            if !self.has_user_method(cn, "Stringy")
                && !self.has_user_method(cn, "Str")
                && let Some(text) = crate::builtins::method_table::objat_str(&v)
            {
                return Ok(text);
            }
        }
        // A Range with a `Real`-object endpoint renders its elements.
        let v = self.object_endpoint_range_for_str(v)?;
        // ADR-0058: a string context renders a Seq's elements, so a
        // still-deferred `.map` must run its callback first.
        self.reify_nested_for_text(&v)?;
        // A string context is a READ, so a `Proxy` operand FETCHes: `"x" ~ $p`
        // is `x5`, not `xProxy`. Every other value context already FETCHed
        // (arithmetic via `eval_binary_with_junctions`, `say`/`print`/`note`,
        // method dispatch, coercion); `~` and the string comparators were the
        // hole. Tag-probed: this coercion runs on every `~`/`eq` operand, so the
        // common non-`Proxy` case must not even clone the value.
        //
        // Top-level only, deliberately: a `Proxy` nested inside a rendered
        // container is resolved further down, by the same
        // `list_str_needs_interpreter` scan that already runs here for an
        // `Instance` element (ADR-0040 §9.2), so it costs no second traversal.
        let v = if v.is_proxy_value() {
            self.auto_fetch_proxy(&v)?
        } else {
            v
        };
        // ...and so does one inside a rendered `Pair`/`Hash` (#15772).
        let v = self.fetch_nested_proxies_for_str(v)?;
        // A user `^find_method` answers `.Stringy` (`find_method_intercept`).
        if let Some(r) = self.user_find_method_stringify(&v, "Stringy") {
            return r;
        }
        // Unhandled Failure throws in string context (infix `~`, `eq`/…),
        // matching Rakudo: `(sub { ... }).() ~ ""` dies with X::StubCode.
        if let Some(err) = self.failure_to_runtime_error_if_unhandled(&v) {
            return Err(err);
        }
        if let Some(text) = crate::builtins::method_table::failure::handled_text(&v) {
            return Ok(text);
        }
        // So does a zero-denominator Rational: `"a" ~ 1/0` and `1/0 eq "x"`
        // die like `(1/0).Str` (GH #9621).
        crate::runtime::utils::check_str_coercion_zero_denominator(&v)?;
        // A Nil operand in a string context (infix `~`, `eq`/`lt`/… string
        // comparisons) warns and resumes with the empty string, matching
        // Rakudo — once per Nil operand (so `Nil ~ Nil` warns twice).
        if v.is_nil() {
            return self.raise_resumable_warning(
                "Use of Nil in string context",
                Value::str(String::new()),
            );
        }
        // A `Regex` in string context warns and yields the empty string, not
        // its source text -- see `regex_str_coercion`.
        if let Some(coerced) = self.code_str(&v) {
            return coerced;
        }
        // An unpulled `Seq` reifies for the string context
        // (`reify_unpulled_seq_for_str`).
        //
        // The reified value FALLS THROUGH to the element-stringifier resolution
        // below rather than being returned here: a `Seq` of objects that define
        // their own `.Str` needs both steps, and returning early gave the pure
        // stringifier a Seq of `Instance`s it cannot call `.Str` on. That made
        // `@objs.Seq eq "p1 p2"` False where the identical `@objs eq "p1 p2"`
        // (an Array, which never took this early return) was True — and, in the
        // vendored `Test.rakumod`, made `is @sorted, @people.sort(...)` fail on
        // two values whose diagnostics printed identically
        // (roast/integration/advent2009-day20.t).
        let v = self.reify_unpulled_seq_for_str(v)?;
        // A role-mixed value is NOT an `Instance` view, so it used to fall
        // straight through to the `_` arm below and lose its composed
        // `Stringy`/`Str` (see `mixin_user_stringifier`).
        // ...except a mixin over a `Str` (`"foo" but R`), which already is one.
        if let Some(payload) = crate::runtime::str_mixin_payload(&v) {
            return Ok(payload);
        }
        if let Some(r) = self.mixin_user_stringifier(&v) {
            return Ok(Value::str(r?.to_string_value()));
        }
        // A list element that is an Instance may define its own `Str`, which
        // the pure stringifier the caller falls back to cannot call -- resolve
        // those first, the same way `.Str` / prefix `~` / interpolation do
        // (`runtime/list_element_stringify.rs`). `is @list, 'text'` in the
        // vendored Test module lands here through infix `eq`.
        if Self::quanthash_needs_element_dispatch(&v) {
            return self.resolve_quanthash_element_stringifiers(&v, "Str");
        }
        if Self::list_str_needs_interpreter(&v) {
            return self.resolve_list_element_stringifiers(&v);
        }
        // A `Str` subclass is already a `Str`: the native string operators
        // read its payload, past any `Str`/`Stringy` it declares (#11026).
        if let Some(payload) = crate::runtime::str_subclass_payload(&v) {
            return Ok(payload);
        }
        let (cn, is_type_object) = match v.view() {
            ValueView::Instance { class_name, .. } => (class_name.resolve(), false),
            ValueView::Package(name) => (name.resolve(), true),
            _ => return Ok(v),
        };
        // An `ObjAt` (`.WHICH`) is its identity text, read by the same
        // function its `Str` row answers with, unless the program gave the
        // class a stringifier of its own. Monad keys its type cache by
        // `M.WHICH ~ '|' ~ T.WHICH`, which took a full method dispatch per
        // operand (#17331).
        if !is_type_object
            && matches!(cn.as_str(), "ObjAt" | "ValueObjAt")
            && !self.has_user_method(&cn, "Stringy")
            && !self.has_user_method(&cn, "Str")
            && let Some(text) = crate::builtins::method_table::objat_str(&v)
        {
            return Ok(text);
        }
        // A `does Sequence` class stringifies through its own iterator.
        if !is_type_object
            && !self.has_user_method(&cn, "Stringy")
            && !self.has_user_method(&cn, "Str")
            && let Some(r) = self.try_sequence_role_delegate(&v, crate::sym!("Str"), &[])
        {
            return Ok(Value::str(r?.to_string_value()));
        }
        // A Date/DateTime `:formatter` is user code the pure stringifier
        // cannot run.
        if self.has_user_method(&cn, "Stringy")
            || (self.is_native_method(&cn, "Stringy") && self.probes_stringy_before_str(&cn))
            || crate::builtins::methods_0arg::temporal::carries_formatter(&v)
        {
            let r = self.try_compiled_method_or_interpret(v, "Stringy", Vec::new())?;
            return Ok(Value::str(crate::runtime::unbox_str_answer(&r)?));
        }
        // A subclass of `Array`/`Hash`/a QuantHash stringifies its backing
        // storage through the `Str` its built-in ancestor declares (#14016);
        // the pure stringifier only sees the instance (`A<19>`).
        let storage_backed = !is_type_object
            && matches!(v.view(), ValueView::Instance { attributes, .. }
                if [InstanceBacking::Array, InstanceBacking::Hash, InstanceBacking::Baggy]
                    .into_iter()
                    .any(|backing| backing.is_in(&attributes)));
        if storage_backed
            || self.has_user_method(&cn, "Str")
            || self.is_native_method(&cn, "Str")
            // An exception's inherited `Str` is its message.
            || self.types.value_is_exception_instance(&v)
            || (!is_type_object
                && crate::builtins::method_table::composed_roles::role_declares(
                    self,
                    &cn,
                    crate::symbol::wk::str_method(),
                ))
        {
            let r = self.try_compiled_method_or_interpret(v, "Str", Vec::new())?;
            return Ok(Value::str(crate::runtime::unbox_str_answer(&r)?));
        }
        // A bare type object without a user stringifier warns and resumes with
        // the empty string, matching Rakudo (`"a" ~ Int`, `Int eq "x"`). An
        // Instance without one passes through to the pure stringifier unchanged.
        if is_type_object {
            return self.warn_type_object_string_context_named(&cn, name, false);
        }
        Ok(v)
    }

    fn eval_concat_with_junctions(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        // Auto-FETCH and decontainerize
        let left = self
            .auto_fetch_proxy(&left)
            .unwrap_or(left)
            .descalarize()
            .clone();
        let right = self
            .auto_fetch_proxy(&right)
            .unwrap_or(right)
            .descalarize()
            .clone();
        // Both junctions of the SAME kind thread into ONE flat junction over
        // their cross product (`(1|3) ~ (2|4)` => `any(13,14,33,34)` shaped
        // combinations), not a junction of junctions — the same flattening
        // `eval_binary_with_junctions` applies for arithmetic/comparison
        // operators. A mismatched kind falls through to the existing
        // thread-left-then-swap path below, which Rakudo keeps genuinely
        // nested (`(1|2) ~ (3&4)` is `all(any(...), any(...))`, not flat)
        // because the two kinds' short-circuit semantics cannot collapse.
        if let (
            ValueView::Junction {
                kind: lk,
                values: lv,
            },
            ValueView::Junction {
                kind: rk,
                values: rv,
            },
        ) = (left.view(), right.view())
            && lk == rk
        {
            let mut results = Vec::with_capacity(lv.len() * rv.len());
            for l in lv.iter() {
                for r in rv.iter() {
                    results.push(self.eval_concat_with_junctions(l.clone(), r.clone())?);
                }
            }
            return Ok(Value::junction(lk, results));
        }
        // Both junctions of mismatched kinds: thread left first, swap kinds
        // if right is tighter.
        if let (ValueView::Junction { kind: lk, .. }, ValueView::Junction { kind: rk, .. }) =
            (left.view(), right.view())
        {
            let need_swap = crate::vm::vm_helpers_lazy::thread_right_first(&lk, &rk);
            if let ValueView::Junction { kind, values } = left.view() {
                let values = values.clone();
                let results = values
                    .iter()
                    .cloned()
                    .map(|v| self.eval_concat_with_junctions(v, right.clone()))
                    .collect::<Result<Vec<_>, _>>()?;
                let mut result = Value::junction(kind, results);
                if need_swap {
                    result = swap_junction_kinds(result, &rk, &lk);
                }
                return Ok(result);
            }
        }
        if let ValueView::Junction { kind, values } = left.view() {
            let values = values.clone();
            let results = values
                .iter()
                .cloned()
                .map(|v| self.eval_concat_with_junctions(v, right.clone()))
                .collect::<Result<Vec<_>, _>>()?;
            return Ok(Value::junction(kind, results));
        }
        if let ValueView::Junction { kind, values } = right.view() {
            let values = values.clone();
            let results = values
                .iter()
                .cloned()
                .map(|v| self.eval_concat_with_junctions(left.clone(), v))
                .collect::<Result<Vec<_>, _>>()?;
            return Ok(Value::junction(kind, results));
        }
        // Each eigenstate pair is an ordinary `~`: it asks the user candidates
        // again, as the threaded arithmetic ops do, and coerces each operand
        // through its own `.Stringy`/`.Str` (`any($obj) ~ 'x'`).
        self.infix_concat(left, right)
    }

    /// String/Buf concatenation (`~`). This is the single authoritative impl,
    /// shared by the Interpreter's `~` op and the interpreter's reduction-operator path
    /// (`apply_reduction_op` delegates here). It uses no Interpreter state, so it is a
    /// plain associated function callable as `crate::runtime::Interpreter::concat_values(...)`.
    // Cost: amortized O(n2), n2 = chars of the right operand, for a plain `Str`
    // left operand held by nothing else (its buffer is grown in place); O(1) when
    // the result is built as strands (ADR-0120: a result of at least
    // `STRAND_MIN_BYTES` whose join cannot compose); O(n1 + n2) otherwise (a
    // small result, or a join that is renormalized over a bounded window).
    pub(crate) fn concat_values(left: Value, right: Value) -> Result<Value, RuntimeError> {
        // Only an `Instance` (a Blob) or a holder around one takes the Buf
        // branches below; two operands that are neither go straight to the
        // string join, skipping four Blob probes per `~`.
        if !may_hold_buf(&left) && !may_hold_buf(&right) {
            return Ok(crate::builtins::str_prim::concat(left, &right));
        }
        // `$blob.item` / `$sock.read(..).item` hands `~` a Scalar around the Blob;
        // rakudo decontainerizes it, so the byte-concatenation branch below must
        // see the Blob itself (LWP::Simple's `($status, $h, $content) = ...item`).
        let left = peel_scalar_around_buf(left);
        let right = peel_scalar_around_buf(right);
        // Buf ~ Buf → byte concatenation. Rakudo types the result by whether the
        // two operands have the *same* type: `Blob[uint8] ~ Blob[uint8]` stays
        // `Blob[uint8]` and `utf8 ~ utf8` stays `utf8`, but any mismatch widens to
        // the plain mutable `Buf` — so `Blob[uint8] ~ Buf[uint8]` is a `Buf`, which
        // is what lets `my Buf $x = $blob-typed-var` type-check after an append
        // (HTTP::UserAgent accumulates `Blob[uint8] ~= <recv Buf>` and then binds
        // the result to a `Buf`). Preserving the LHS type instead kept it a Blob.
        if Self::is_buf_value(&left) && Self::is_buf_value(&right) {
            let left_class = match left.view() {
                ValueView::Instance { class_name, .. } => Some(class_name),
                _ => None,
            };
            let right_class = match right.view() {
                ValueView::Instance { class_name, .. } => Some(class_name),
                _ => None,
            };
            let result_class = match (left_class, right_class) {
                (Some(l), Some(r)) if l == r => l,
                _ => crate::sym!("Buf"),
            };
            // Two buffers of one type keep whole elements; a mixed pair becomes
            // a `Buf` of the low byte of each.
            if left_class == right_class {
                let mut bytes = Self::extract_buf_raw_bytes(&left);
                bytes.extend(Self::extract_buf_raw_bytes(&right));
                return Ok(crate::value::value_buf::make_buf_from_raw_bytes(
                    result_class,
                    bytes,
                ));
            }
            let mut bytes = Self::extract_buf_bytes(&left);
            bytes.extend(Self::extract_buf_bytes(&right));
            return Ok(crate::value::value_buf::make_buf_from_bytes(
                result_class,
                &bytes,
            ));
        }
        // Buf ~ non-Buf or non-Buf ~ Buf: the Blob side is stringified with
        // `.Stringy`, which only `utf8` has (it decodes); any other Blob dies
        // with `X::Buf::AsStr` rather than contributing its bytes.
        if Self::is_buf_value(&left) || Self::is_buf_value(&right) {
            // rakudo reaches the Blob through `.Stringy` when the other side is
            // a Str (`$blob ~ "a"`) and through `.Str` for anything else
            // (`$blob ~ 1`, `$blob ~ []`); only the exception's wording shows it.
            let method = if matches!(left.view(), ValueView::Str(_))
                || matches!(right.view(), ValueView::Str(_))
            {
                "Stringy"
            } else {
                "Str"
            };
            let left = concat_operand_stringy_via(left, method)?;
            let right = concat_operand_stringy_via(right, method)?;
            return Ok(crate::builtins::str_prim::concat(left, &right));
        }
        Ok(crate::builtins::str_prim::concat(left, &right))
    }

    pub fn is_buf_value(val: &Value) -> bool {
        if let ValueView::Instance { class_name, .. } = val.view() {
            crate::runtime::utils::is_buf_or_blob_class(class_name.as_str())
        } else {
            false
        }
    }

    pub(crate) fn buf_class_name(val: &Value) -> Option<String> {
        match val.view() {
            ValueView::Instance { class_name, .. }
                if crate::runtime::utils::is_buf_or_blob_class(class_name.as_str()) =>
            {
                Some(class_name.resolve())
            }
            _ => None,
        }
    }

    /// The one `X::Buf::AsStr` constructor: every place a Blob is asked for a
    /// string throws through here, so the exception carries rakudo's
    /// `object` / `method` attributes and its `.message` comes from the
    /// exception-message table (a stored `message` attribute would shadow it).
    /// `method` is the method that wanted a Str: `Stringy` for `~` and the
    /// string comparators, `Str`, or the Str method called on the Blob.
    pub(crate) fn buf_as_str_error(val: &Value, method: &str) -> RuntimeError {
        let mut probe = crate::value::AttrMap::new();
        probe.insert("method", Value::str(method.to_string()));
        probe.insert("object", val.clone());
        let message =
            crate::value::exception_message::format_exception_message("X::Buf::AsStr", &probe)
                .unwrap_or_default();
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("method".to_string(), Value::str(method.to_string()));
        attrs.insert("object".to_string(), val.clone());
        let mut err = RuntimeError::new(message);
        err.exception = Some(Box::new(Value::make_instance(
            crate::sym!("X::Buf::AsStr"),
            attrs,
        )));
        err
    }

    /// The bytes a buffer is written to a file as: all of each element's,
    /// where [`Self::extract_buf_bytes`] keeps only its low one.
    // Cost: O(b), b = the buffer's bytes.
    pub fn extract_buf_raw_bytes(val: &Value) -> Vec<u8> {
        if let ValueView::Instance { attributes, .. } = val.view() {
            return crate::value::value_buf::buf_raw_bytes_or_empty(&attributes);
        }
        Vec::new()
    }

    /// How `cmp`, `eq` and `~~` order two buffers ([`value_buf::buf_order`]);
    /// a value that is no instance counts as an empty buffer.
    ///
    /// [`value_buf::buf_order`]: crate::value::value_buf::buf_order
    // Cost: O(n), n = the elements of the shorter buffer.
    pub(crate) fn buf_order(l: &Value, r: &Value) -> std::cmp::Ordering {
        match (l.view(), r.view()) {
            (
                ValueView::Instance { attributes: l, .. },
                ValueView::Instance { attributes: r, .. },
            ) => crate::value::value_buf::buf_order(&l, &r),
            _ => std::cmp::Ordering::Equal,
        }
    }

    pub fn extract_buf_bytes(val: &Value) -> Vec<u8> {
        if let ValueView::Instance { attributes, .. } = val.view() {
            return crate::value::value_buf::buf_bytes_or_empty(&attributes);
        }
        Vec::new()
    }
}

fn swap_junction_kinds(
    value: Value,
    new_outer: &crate::value::JunctionKind,
    new_inner: &crate::value::JunctionKind,
) -> Value {
    if let ValueView::Junction { values, .. } = value.view() {
        let swapped: Vec<Value> = values
            .iter()
            .map(|v| {
                if let ValueView::Junction { values: inner, .. } = v.view() {
                    Value::junction(*new_inner, inner.to_vec())
                } else {
                    v.clone()
                }
            })
            .collect();
        Value::junction(*new_outer, swapped)
    } else {
        value
    }
}

/// A `Str`, `Int` or `Num`, or an unforced plain `Match` (a capture
/// variable such as a substitution block's `$0`): an operand every
/// preparation step of infix `~` leaves unchanged. A Match stringifies to
/// its matched text without being materialized (`to_string_value`).
// Cost: O(1) — a tag probe, plus one view for a non-`Str`.
pub(super) fn plain_concat_operand(v: &Value) -> bool {
    if v.is_str_value() {
        return true;
    }
    if v.is_unforced_plain_match() {
        return true;
    }
    matches!(v.view(), ValueView::Int(_) | ValueView::Num(_))
}

/// Whether `v` is a Blob or a holder that may wrap one: the only values
/// the Buf branches of [`crate::runtime::Interpreter::concat_values`] act on.
// Cost: O(1) — one tag view.
fn may_hold_buf(v: &Value) -> bool {
    matches!(
        v.view(),
        ValueView::Instance { .. } | ValueView::Scalar(_) | ValueView::ContainerRef(_)
    )
}

/// A Scalar/container holder around a Blob, peeled; anything else unchanged.
// Cost: O(1) — one view match and, for a holder, one clone of the inner handle.
fn peel_scalar_around_buf(v: Value) -> Value {
    match v.view() {
        ValueView::Scalar(inner) if crate::runtime::Interpreter::is_buf_value(inner) => {
            (*inner).clone()
        }
        ValueView::ContainerRef(cell) => {
            let inner = cell.load();
            if crate::runtime::Interpreter::is_buf_value(&inner) {
                inner
            } else {
                v
            }
        }
        _ => v,
    }
}

/// A value as `.Stringy` sees it when it may be a Blob: the one rule for
/// `~` with a Blob on one side, prefix `~` and `"$blob"` interpolation.
/// Only `utf8` and `utf16` stringify (they decode); any other Blob dies
/// with `X::Buf::AsStr` (method `Stringy`).
pub(crate) fn concat_operand_stringy(v: Value) -> Result<Value, RuntimeError> {
    concat_operand_stringy_via(v, "Stringy")
}

/// [`concat_operand_stringy`] naming `method` (`Stringy` or `Str`) in
/// the `X::Buf::AsStr` it throws for a Blob that is no encoded string.
// Cost: O(1) for a non-Blob value, O(n) to decode a `utf8`/`utf16` Blob, n = its bytes.
pub(crate) fn concat_operand_stringy_via(v: Value, method: &str) -> Result<Value, RuntimeError> {
    if !crate::runtime::Interpreter::is_buf_value(&v) {
        return Ok(Value::str(crate::runtime::utils::coerce_to_str(&v)));
    }
    if let Some(decoded) = crate::builtins::decode_encoded_string(&v) {
        return decoded;
    }
    Err(crate::runtime::Interpreter::buf_as_str_error(&v, method))
}
