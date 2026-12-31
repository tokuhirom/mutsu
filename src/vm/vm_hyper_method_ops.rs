use super::vm_call_method_ops::MethodName;
use super::vm_hyper_modified_call::{
    ModifiedCall, is_nested_iterable, is_nested_range, nested_range_list,
};
use super::vm_hyper_source::hyper_source_items;
use super::*;
use crate::opcode::HyperTargetVar;
use crate::runtime::quanthash_map::{
    quanthash_hyper_kind, rebuild_quanthash_hyper, split_quanthash_items,
};
use crate::symbol::Symbol;
use crate::value::ValueMap;
use crate::value::container_lock::ContainerStructGuard;
use crate::value::container_read::{shared_snapshot, shared_snapshot_after};

/// Rebuild a Hash after a hyper operation without dropping its object-hash or
/// typed-container metadata. The stored map keys may be `.WHICH` strings, so
/// losing `original_keys` exposes implementation keys such as `Str|1` to Raku
/// code instead of the original logical keys.
// Cost: O(n), n = entries.
fn replaced_hash(source: &Value, mut map: ValueMap) -> Option<Value> {
    let ValueView::Hash(source_data) = source.view() else {
        return None;
    };
    if !source_data.bare_values && !source.is_immutable_map() {
        let vacant = vacant_element(source_data.value_type.as_deref());
        for value in map.values_mut().filter(|value| value.is_nil()) {
            *value = vacant.clone();
        }
    }
    let mut data = crate::value::HashData::new(map);
    data.value_type = source_data.value_type.clone();
    data.key_type = source_data.key_type.clone();
    data.declared_type = source_data.declared_type.clone();
    data.original_keys = source_data.original_keys.clone();
    data.default = source_data.default.clone();
    data.descriptor_name = source_data.descriptor_name.clone();
    data.bare_values = source_data.bare_values;
    settle_answered_entries(&mut data);
    Some(Value::hash_with_data(crate::gc::Gc::new(data)))
}

impl Interpreter {
    /// The hash a hyper operation answers for `source`: `map` with the types
    /// of `source`, whose value type every new value must have.
    // Cost: O(n), n = entries; a type check for each one of a typed hash.
    fn hash_with_replaced_map(
        &mut self,
        source: Option<&Value>,
        map: ValueMap,
    ) -> Result<Value, RuntimeError> {
        let answer = source.and_then(|source| replaced_hash(source, map));
        let Some(answer) = answer else {
            return Err(RuntimeError::new("Hash hyper source disappeared"));
        };
        if let ValueView::Hash(data) = answer.view()
            && let Some(of) = data.value_type.as_deref()
        {
            self.check_mapped_values(of, data.map.values())?;
        }
        Ok(answer)
    }
}

/// Give the entries a hyper operation computed what assigning them would: the
/// entries of a `Hash` are containers, those of a `Map` are the values.
// Cost: O(n), n = entries.
pub(crate) fn settle_answered_entries(data: &mut crate::value::HashData) {
    if data.bare_values || data.declared_type.as_deref() == Some("Map") {
        return;
    }
    for value in data.map.values_mut() {
        if !value.is_container_ref() {
            *value = std::mem::replace(value, Value::NIL).itemize_for_hash_element();
        }
    }
}

/// What an element of type `of` holds after `Nil` was stored in it.
// Cost: O(k), k = length of the type's name.
pub(crate) fn vacant_element(of: Option<&str>) -> Value {
    Value::package(Symbol::intern(
        of.filter(|of| !of.is_empty()).unwrap_or("Any"),
    ))
}

/// The routine a hyper calls on each element (`@a>>.&f(1)`).
struct HyperCallee<'a> {
    callable: &'a Value,
    /// The arguments after the element.
    args: &'a [Value],
    /// The `.?` / `.+` / `.*` of the hyper.
    modifier: Option<&'a str>,
    /// It may write the element, so it gets its container.
    writes: bool,
    /// An element without a container refuses the write.
    refuses_bare: bool,
    /// The written named arguments are in no container.
    bare_named: bool,
}

/// Whether a hyper subscript index is a *slice* (a Range or multi-element list),
/// as opposed to a single scalar key/position. Shared with ordinary subscript
/// dispatch; an itemized list remains a single key.
pub(super) fn hyper_subscript_index_is_slice(v: &Value) -> bool {
    match v.view() {
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. }
        | ValueView::Seq(..)
        | ValueView::Slip(..) => true,
        // A bare list `{1,2}` is a slice; an *itemized* list or array — `$(1,2)`,
        // or the `['b']` a `$`-variable holds — is a single key (matching
        // `exec_index_op_with_positional`'s itemization rule).
        ValueView::Array(_, kind) => !kind.is_itemized(),
        _ => false,
    }
}

/// Extracts the callable name from a "method value" used as a dynamic hyper
/// target (`».$var`, `>>.&$var`), if `v` is one of the shapes that IS a
/// callable rather than a plain method-name string. ADR-0019 Phase F box F1
/// made `.^lookup`/`.^find_method` return a Method/Submethod `Instance`
/// instead of a `Sub`/`Routine` (`todo/tickets/classhow-lookup-returns-sub-
/// not-method-instance.md`), so this must recognize that shape too — reading
/// its `__mutsu_lookup_method` attribute (falling back to the display `name`
/// attribute, stripping the `!` private-method prefix) the same way `.wrap`
/// already does. `None` means "not callable, stringify as a method name" (the
/// pre-existing path for a plain `Str`/`Symbol` method-name value).
fn method_value_callable_name(v: &Value) -> Option<String> {
    match v.view() {
        ValueView::Sub(data) => Some(data.name.resolve()),
        ValueView::WeakSub(weak) => weak.upgrade().map(|d| d.name.resolve()),
        ValueView::Routine { name, .. } => Some(name.resolve()),
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if crate::sym_in!(class_name, "Method" | "Submethod" | "Regex") => {
            let am = attributes.as_map();
            am.get("__mutsu_lookup_method")
                .map(|v| v.to_string_value())
                .or_else(|| {
                    am.get("name")
                        .map(|v| v.to_string_value().trim_start_matches('!').to_string())
                })
        }
        _ => None,
    }
}

/// Whether a method/routine name is *nodal* — natively defined on the list type
/// so a hyper applies it at the node level instead of descending to the leaves.
/// Raku marks these routines `is nodal`; this is mutsu's approximation of that
/// set, shared by the method-hyper path and the `>>.&nodal-builtin` path.
///
/// Nodality decides two things at once: whether `>>` descends into an Iterable
/// element, and (in `exec_hyper_method_call_op`'s `result_kind`) whether the
/// result is a `List` rather than an `Array`. So a name wrongly listed here is
/// doubly wrong — `my @a = (1,2),(3,); @a>>.Str` must descend and give
/// `[("1", "2"), ("3",)]`, not stringify each node into `("1 2", "3")`.
///
/// **Coercers and introspectors are NOT nodal** (`.Str`, `.gist`, `.raku`,
/// `.Int`, `.Bool`, `.defined`, …): Rakudo marks only the genuinely
/// list-shaped routines `is nodal`. They used to be listed here, which is why
/// `@a>>.Str` returned a `List` where raku returns an `Array`.
///
/// Rakudo decides it by the method the receiver's own type finds
/// (`@a.can($name)[0].?nodal`). Every method that is nodal on `Array`,
/// `List`, `Seq`, `Hash` and `Range` alike in rakudo 2026.11 is listed
/// (`invert` was missing, so `@pairs».invert` was an `Array`, #21272);
/// `eager` is not, as it is nodal only on `Seq`, `Hash` and `Range`.
///
/// The metaobject introspectors (`.WHAT`/`.WHO`/`.HOW`/`.DEFINITE`/`.WHERE`)
/// are not nodal either: rakudo 2026.11 hypers them per element like any
/// method (`(1,2)».WHAT` is `((Int) (Int))`, #21487).
pub(super) fn is_nodal_list_method(name: &str) -> bool {
    matches!(
        name,
        "join"
            | "elems"
            | "end"
            | "sort"
            | "reverse"
            | "unique"
            | "squish"
            | "pick"
            | "roll"
            | "head"
            | "tail"
            | "first"
            | "min"
            | "max"
            | "minmax"
            | "sum"
            | "flat"
            | "List"
            | "Array"
            | "Seq"
            | "Slip"
            | "Supply"
            | "Set"
            | "SetHash"
            | "Bag"
            | "BagHash"
            | "Mix"
            | "MixHash"
            | "hash"
            | "Hash"
            | "kv"
            | "keys"
            | "values"
            | "tree"
            | "pairs"
            | "antipairs"
            | "invert"
            | "serial"
            | "slice"
            | "classify"
            | "categorize"
            | "map"
            | "grep"
            | "reduce"
            | "produce"
            | "combinations"
            | "permutations"
            | "rotate"
            | "batch"
            | "rotor"
            | "repeated"
            | "snip"
            | "list"
            | "AT-POS"
            | "AT-KEY"
            | "postcircumfix:<[ ]>"
            | "postcircumfix:<{ }>"
            | "EXISTS-POS"
            | "EXISTS-KEY"
            | "DELETE-POS"
            | "DELETE-KEY"
            | "ASSIGN-POS"
            | "ASSIGN-KEY"
            | "BIND-POS"
            | "BIND-KEY"
            | "push"
            | "pop"
            | "shift"
            | "unshift"
            | "append"
            | "prepend"
            | "splice"
            | "all"
            | "any"
            | "one"
            | "none"
            | "duckmap"
            | "deepmap"
            | "nodemap"
            | "flatmap"
            | "pairup"
    )
}

/// Push one element's hyper result, flattening a `Slip` into the result list.
///
/// A hyper is built on `deepmap`, so a method that returns a `Slip` (`slip(...)`
/// or `make @x.Slip`) contributes its *elements* to the result, exactly as it
/// would from `map` — `@objs>>.made` over methods returning `slip('a', %h)` is
/// `["a", %h, ...]`, not `[slip("a", %h), ...]`. Keeping the Slip nested also
/// corrupted the values downstream: `.flat` then descended into it and
/// decomposed a contained Hash into its Pairs (Template::Mustache's parse tree).
/// An empty Slip contributes nothing, which is what `Empty` means.
fn push_hyper_result(results: &mut Vec<Value>, result: Value) {
    if let ValueView::Slip(elems) = result.view() {
        results.extend(elems.iter().cloned());
    } else {
        results.push(result);
    }
}

/// Whether `new` holds exactly the values of `old`, each in its own place.
// Cost: O(e), e = elements.
fn same_elements<'a>(new: &[Value], old: impl ExactSizeIterator<Item = &'a Value>) -> bool {
    new.len() == old.len()
        && new
            .iter()
            .zip(old)
            .all(|(new, old)| new.nanbox_bits() == old.nanbox_bits())
}

/// Itemize the hyper result of an element the hyper *descended into*.
///
/// Rakudo's `deepmap` (which non-nodal `>>.foo` is built on) recurses into an
/// element that is `Iterable` and itemizes what comes back, but applies the
/// method directly to a leaf and leaves that result alone. So `((1,),)>>.succ`
/// is `($(2,),)` while `(1,2)>>.Array` stays `([1], [2])` — the deciding factor
/// is the *source* element's shape, not the result's.
fn itemize_if_descended(source: &Value, result: Value) -> Value {
    let descended = source.with_deref(|source| {
        matches!(
            source.view(),
            ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_) | ValueView::Hash(_)
        ) || is_nested_range(source)
    });
    if !descended {
        return result;
    }
    match result.view() {
        ValueView::Array(items, kind) => Value::array_with_kind(items.clone(), kind.itemize()),
        _ => Value::scalar(result.clone()),
    }
}

impl Interpreter {
    /// `@a>>++` / `@a>>--` of the element `proxy`: FETCH, step, STORE. Answers
    /// the old value.
    // Cost: O(1), plus the FETCH and STORE bodies.
    fn step_hyper_proxy(&mut self, proxy: &Value, method: &str) -> Result<Value, RuntimeError> {
        let old = Self::normalize_incdec_source(self.auto_fetch_proxy(proxy)?);
        let new_val = if method == "postfix:<++>" {
            self.increment_value_smart(&old)?
        } else {
            self.decrement_value_smart(&old)?
        };
        self.store_proxy_lvalue(proxy, new_val)?;
        Ok(old)
    }

    /// Write a mutating hyper's result back to its *named* `@`/`%` target
    /// variable precisely. If the variable is bound (holds a shared
    /// `ContainerRef` cell, e.g. `$b := @a`), write through the cell so all
    /// aliases observe the change; otherwise replace the binding (COW-detach) so
    /// a copy (`my @x = @a`) keeps its own backing and is not corrupted. This is
    /// the lvalue-precise alternative to the Arc-identity binding scan, which
    /// cannot tell a bound alias from a COW copy.
    fn write_back_hyper_target_var(
        &mut self,
        code: &CompiledCode,
        var: &str,
        slot: Option<u32>,
        new_val: Value,
    ) {
        let slot = slot
            .map(|slot| slot as usize)
            .filter(|&slot| slot < self.locals.len())
            .or_else(|| self.find_local_slot(code, var));
        if let Some(ValueView::ContainerRef(cell)) = self.env().get(var).map(Value::view) {
            cell.store(new_val);
            return;
        }
        if let Some(slot) = slot
            && let ValueView::ContainerRef(cell) = self.locals[slot].view()
        {
            cell.store(new_val);
            return;
        }
        // ADR-0039 slice 2: otherwise write THROUGH the existing container
        // node. The old fallback was `set_env_with_main_alias` plus
        // `locals_set_by_name`, and the latter is a `position` search over
        // `code.locals` — so under a same-named shadow (a file-scope `my @r;`
        // plus a block's own `my @r = (1,2,3)`) it wrote the OUTER slot and
        // `@r»++` answered `1 2 3`. Copying the result into the node the
        // binding already holds reaches every holder — the slot, a by-value
        // capture, a `:=` alias. The slot is the one the compiler resolved, for
        // the same reason: the outer variable may be the bound one.
        //
        // Restricted to an `@`/`%` target on purpose. A scalar-held QuantHash
        // (`my $b := <a b>.BagHash; $b>>--`) must keep its node: the hyper
        // RETURNS the original QuantHash, and that return value shares the very
        // node an in-place overwrite would rewrite (`t/hyper-postfix-quanthash.t`
        // "returns the original").
        if var.starts_with(['@', '%'])
            // A parameter that nothing captures is in its slot alone.
            && let Some(current) = self
                .loop_source_aggregate(code, var)
                .or_else(|| self.locals.get(slot?).cloned())
            && Self::container_rebuild_in_place(&current.into_deref(), &new_val).is_some()
        {
            return;
        }
        self.set_env_with_main_alias(var, new_val.clone());
        if let Some(slot) = slot {
            self.locals[slot] = new_val;
        }
    }

    /// Cost: O(e) method calls, e = elements (leaves, for nested input) of the
    /// invocant; results built eagerly.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_hyper_method_call_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        target: Option<HyperTargetVar>,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        self.exec_hyper_method_call_named_op(
            code,
            MethodName::from_const(code, name_idx, quoted),
            arity,
            modifier_idx,
            target,
            arg_sources_idx,
        )
    }

    /// The container behind the `is rw` accessor `method` of the object `item`.
    // Cost: as [`Self::rw_accessor_container`].
    fn hyper_accessor_cell(&mut self, item: &Value, method: &str) -> Option<Value> {
        let object = item.deref_container();
        let ValueView::Instance { class_name, .. } = object.view() else {
            return None;
        };
        let class_name = class_name.resolve();
        self.rw_accessor_container(&object, &class_name, method)
    }

    /// Put the elements of the hyper operand `below` places under the top of
    /// the stack in its place, when it is an object of a class derived from a
    /// container, and answer that object (`vm_hyper_own_class`).
    // Cost: O(1) for any other operand; else O(m), m = classes in the MRO.
    fn take_hyper_object(&mut self, below: usize) -> Option<Value> {
        let at = self.stack.len().checked_sub(below + 1)?;
        let object = Self::hyper_container_object(&self.stack[at])?;
        self.stack[at] = self.hyper_container_elements(&object)?;
        Some(object)
    }

    /// Make the hyper's answer on the stack top one of the class of `object`.
    // Cost: O(m), m = classes in the MRO.
    fn answer_hyper_object(&mut self, object: Option<Value>, nodal: bool) {
        if let Some(object) = object
            && let Some(answer) = self.stack.pop()
        {
            let answer = self.hyper_answer_of_class(&object, answer, nodal);
            self.stack.push(answer);
        }
    }

    /// [`Self::hyper_method_call_on_items`], which answers a List for a Slip:
    /// the results are the Slip that rakudo makes of them.
    // Cost: as the call, plus O(e) for a Slip, e = elements.
    pub(super) fn exec_hyper_method_call_named_op(
        &mut self,
        code: &CompiledCode,
        name: MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        target: Option<HyperTargetVar>,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        if let Some(at) = self.stack.len().checked_sub(arity as usize + 1)
            && self.stack[at].is_junction_value()
        {
            return self.hyper_method_call_on_eigenstates(
                code,
                name,
                arity,
                modifier_idx,
                arg_sources_idx,
            );
        }
        if let Some(at) = self.stack.len().checked_sub(arity as usize + 1) {
            let array = self.stack[at].deref_container();
            if crate::vm::has_lazy_tail(&array) {
                self.reify_ending_lazy_array(&array)?;
            }
        }
        let of_slip = self.stack_operand_is_slip(arity as usize);
        let object = self.take_hyper_object(arity as usize);
        let nodal = object.is_some() && hyper_name_is_nodal(name);
        self.hyper_method_call_on_items(
            code,
            name,
            arity,
            modifier_idx,
            // The object keeps its elements where the step wrote them.
            target.filter(|_| object.is_none()),
            arg_sources_idx,
        )?;
        self.answer_hyper_object(object, nodal);
        if of_slip {
            self.result_as_slip();
        }
        Ok(())
    }

    /// `$junction».method`: the hyper call on each eigenstate, and a junction
    /// of the Lists they answer. Stack as [`Self::hyper_method_call_on_items`].
    // Cost: O(e) hyper calls, e = eigenstates.
    fn hyper_method_call_on_eigenstates(
        &mut self,
        code: &CompiledCode,
        name: MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let args = self.stack.split_off(self.stack.len() - arity as usize);
        let target = self.stack.pop().unwrap_or(Value::NIL);
        let ValueView::Junction { kind, values } = target.view() else {
            return Err(RuntimeError::new("hyper call on no junction"));
        };
        let mut results = Vec::with_capacity(values.len());
        for eigenstate in values.iter() {
            self.stack.push(eigenstate.clone());
            self.stack.extend(args.iter().cloned());
            self.exec_hyper_method_call_named_op(
                code,
                name,
                arity,
                modifier_idx,
                None,
                arg_sources_idx,
            )?;
            results.extend(self.stack.pop());
        }
        self.stack.push(Value::junction(kind, results));
        Ok(())
    }

    /// Whether the operand `below` places under the top of the stack is a Slip.
    // Cost: O(1).
    pub(super) fn stack_operand_is_slip(&self, below: usize) -> bool {
        self.stack
            .len()
            .checked_sub(below + 1)
            .is_some_and(|at| matches!(self.stack[at].descalarize().view(), ValueView::Slip(_)))
    }

    /// Make the List on top of the stack a Slip.
    // Cost: O(e), e = elements.
    pub(super) fn result_as_slip(&mut self) {
        if let Some(result) = self.stack.pop() {
            self.stack
                .push(crate::runtime::builtins_collection_deepmap::list_as_slip(
                    result,
                ));
        }
    }

    /// The `HyperMethodCall` body for an already-resolved method name;
    /// `HyperMethodCallDynamic` delegates a run-time method name here and owns
    /// only the Callable form (#9454). Stack: `[.., target, args...]`.
    fn hyper_method_call_on_items(
        &mut self,
        code: &CompiledCode,
        name: MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        target: Option<HyperTargetVar>,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        // Read before anything below can make another call.
        let bare_args = self.dispatch.call_site_bare_args;
        // The compiler asks for the elements' containers where the results are
        // written (`@a»[0]»++`, `list_item_cells.rs`).
        let (method_raw, wants_cells) = match name.raw.strip_prefix("__mutsu_cells:") {
            Some(subscript) => (subscript, true),
            None => (name.raw, false),
        };
        let quoted = name.quoted;
        let target_slot = target.and_then(|var| var.slot);
        let target_var: Option<String> = target
            .map(|var| crate::vm::vm_value_helpers::const_str(code, var.name_idx).to_string());
        let modifier = modifier_idx.map(|idx| crate::vm::vm_value_helpers::const_str(code, idx));
        let arity = arity as usize;
        if self.stack.len() < arity + 1 {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in HyperMethodCall",
            ));
        }
        let start = self.stack.len() - arity;
        let raw_args: Vec<Value> = self.stack.drain(start..).collect();
        // ADR-0054 S3: spread only the `|EXPR` positions.
        let decoded = self.decode_arg_sources(code, arg_sources_idx);
        let (args, arg_sources) = crate::vm::vm_call_helpers::spread_call_args_by_syntax(
            code,
            raw_args,
            arg_sources_idx,
            decoded,
        );
        // Every element's method gets the caller's variables themselves.
        let takes_containers = self.method_name_takes_containers(name.sym);
        let args = self.hyper_call_args(args, arg_sources, takes_containers);
        let target = self.stack.pop().ok_or_else(|| {
            RuntimeError::new("Interpreter stack underflow in HyperMethodCall target")
        })?;
        let target = self.auto_fetch_proxy(&target)?;
        let (target, target_was_itemized) = hyper_target(target);
        let target = self.types.mixed_in_elements(&target).unwrap_or(target);
        self.reify_hyper_stage(&target)?;
        if arity == 0 && !quoted && method_raw == "__mutsu_hyper_zen" {
            let items = hyper_source_items(&target);
            let result = items.into_iter().map(Value::deitemize_element).collect();
            self.stack.push(Value::array(result));
            return Ok(());
        }
        let target = self.hyper_self_list(target)?;
        let stream = super::vm_hyper_source::StepSource::take(&target, method_raw);
        if stream.is_none() {
            self.consume_hyper_seq_target(&target)?;
        }
        // A not-yet-forced lazy list (`gather { take 1 }`, a finite `.map` pipe,
        // or an explicitly `lazy`-marked but finite list) carries an EMPTY
        // cache, and `hyper_source_items` below is a static reader that cannot
        // run the VM -- so it read zero elements and the whole hyper silently
        // answered `()`. Force it here first. Only a genuinely infinite /
        // unreifiable list (`is_lazy_infinite()`: an infinite sequence spec, an
        // endpoint-less closure sequence, or a pipe over an infinite source) is
        // left unforced, so it cannot hang -- it falls through to
        // `hyper_source_items` and downstream raises `X::Cannot::Lazy`.
        let target = match target.view() {
            ValueView::LazyList(ll) if !ll.is_lazy_infinite() => {
                Value::seq(self.force_lazy_list_vm(&ll)?)
            }
            _ => target,
        };
        // `$b>>++` / `$b>>--` on a Bag/Mix/Set applies the postfix op to each
        // *weight* (treating the QuantHash like a Hash of weights): it returns
        // the *original* QuantHash and writes the in/decremented weights back to
        // the source variable. Handled here because the generic value_to_list path
        // below expands a QuantHash to its elements, not its keyed weights.
        if matches!(method_raw, "postfix:<++>" | "postfix:<-->")
            && matches!(
                target.view(),
                ValueView::Bag(..) | ValueView::Mix(..) | ValueView::Set(..)
            )
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "hypermethodcall",
                "quant-postfix",
            );
            let old = crate::vm::vm_hyper_quanthash::quanthash_copy(&target);
            crate::vm::vm_hyper_quanthash::step_quanthash_weights(&target, method_raw)?;
            self.stack.push(old);
            return Ok(());
        }
        // `$buf>>++` steps the elements where they are stored.
        let target = if matches!(method_raw, "postfix:<++>" | "postfix:<-->")
            && let Some(elements) = self.element_reference(&target, &Value::WHATEVER, true)
        {
            elements
        } else {
            target
        };
        // `$x>>++` on one item hands the step its value, not its container.
        if matches!(method_raw, "postfix:<++>" | "postfix:<-->") {
            let item = if target.is_hash_entry_ref_value() {
                target.hash_entry_read()
            } else {
                target.deref_container()
            };
            let item = item.descalarize();
            if is_single_item(item) {
                return Err(
                    crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
                        method_raw,
                        Some(item),
                    ),
                );
            }
            // The values of a hash are stepped where they are stored.
            if matches!(item.view(), ValueView::Hash(_)) {
                let method = Symbol::intern(method_raw);
                let old = self.hyper_step_nested(item, method_raw, method, false)?;
                self.stack.push(old);
                return Ok(());
            }
        }
        // Hyper method/postfix on a Hash applies to each *value*, preserving the
        // keys: `%h>>.uc` and `%h>>!` yield a Hash, not a list of pairs.
        // Another thread may restructure the container meanwhile: what this
        // reads is a copy taken under its lock, and only stores reach the
        // container itself (ADR-0068 §16).
        let snapshot = shared_snapshot(&target);
        let source = snapshot.as_ref().unwrap_or(&target);
        let hash_source = if matches!(source.view(), ValueView::Hash(..)) {
            Some(source.clone())
        } else {
            None
        };
        let hash_keys: Option<Vec<String>> = if let ValueView::Hash(map) = source.view() {
            Some(map.keys().cloned().collect())
        } else {
            None
        };
        // For Buf/Blob instances, expand to individual byte values for hyper dispatch
        let mut items = if stream.is_some() {
            Vec::new()
        } else if let Some(keys) = &hash_keys {
            if let ValueView::Hash(map) = source.view() {
                keys.iter()
                    .map(|k| map.get(k).cloned().unwrap_or(Value::NIL))
                    .collect()
            } else {
                Vec::new()
            }
        } else if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
            && crate::runtime::utils::is_buf_or_blob_class(class_name.as_str())
        {
            crate::value::value_buf::buf_elems_or_empty(&attributes)
        } else if crate::value::value_buf::buf_target(&target).is_some() {
            // A buffer-backed positional (upstream NativeCall's `CArray[T]`, an
            // instance of its composed class or a mixin over a `CArray`) is
            // `Positional`: hyper over the elements
            // its `.list` reads, not over the CArray as one item.
            // Cost: O(n) to materialize the elements, n = elements.
            let list = self.try_compiled_method_or_interpret(target.clone(), "list", vec![])?;
            hyper_source_items(&list)
        } else if let Some(elems) = if matches!(
            target.view(),
            ValueView::Instance { .. } | ValueView::Mixin(..)
        ) {
            // A user class that composes `Iterable` is walked through its
            // `iterator` (rakudo's `deepmap` reads `self.iterator`):
            // `$seqy>>.id` calls `.id` on each element, not on the object.
            // Cost: O(n) iterator pulls, n = elements.
            self.hyper_unary_object_list(&target)?
                .map(|list| hyper_source_items(&list))
        } else {
            None
        } {
            elems
        } else {
            hyper_source_items(source)
        };
        for item in items.iter_mut().filter(|item| item.is_container_ref()) {
            super::vm_hyper_source::unwrap_slice_entry(item);
        }
        // A missing element of a slice gets its Array first.
        if crate::builtins::method_table::appends_elements(method_raw) {
            for item in items.iter_mut() {
                if item.is_hash_entry_ref_value() {
                    *item = self.vivify_element_array(item.clone())?;
                }
            }
        }
        // A subscript whose results are written makes it; any other method is
        // called on what a read of it answers (`».defined`).
        let keeps_missing = matches!(method_raw, "postfix:<++>" | "postfix:<-->")
            || wants_cells
                && matches!(
                    method_raw,
                    "postcircumfix:<[ ]>" | "postcircumfix:<{ }>"
                );
        if !keeps_missing {
            super::vm_hyper_source::read_missing_elements(&mut items);
        }
        // A QuantHash target hypers over its *weights*, keeping the elements
        // aside to rebuild the same QuantHash type below (see `QuantHashHyper`).
        let quant_kind = quanthash_hyper_kind(&target);
        let quant_elems = quant_kind.map(|kind| {
            let (elems, weights) = split_quanthash_items(kind, &items);
            items = weights;
            elems
        });
        let mut results = Vec::with_capacity(items.len());
        // A "nodal" hyper method (one natively defined on the list type, e.g.
        // .reverse/.sort/.elems) operates on each node rather than recursing to
        // leaves, and its hyper result is a List rather than an Array.
        let mut method_is_nodal = false;
        // A per-element native method may raise a *resumable* warn (e.g.
        // `.indent(-N)` when asked to outdent more than exists). We cannot
        // suspend the Rust loop to let an enclosing `CONTROL { .resume }` resume
        // mid-iteration, so for the plain Array/List result path we collect the
        // first such warn, use each element's carried resume value, and re-raise
        // once after the loop with the *whole* result as the resume value. That
        // lets the outer CONTROL (or the default warn handler) resume the entire
        // hyper expression instead of aborting it. Container targets
        // (Hash/Set/Bag/Mix) take their own early-return paths, so we leave their
        // warns propagating as before.
        let collect_warns = hash_keys.is_none() && quant_kind.is_none();
        let mut pending_warn: Option<RuntimeError> = None;
        // One spelling for the whole target: rewrite and intern it once, not
        // per element (#8998).
        let method = crate::vm::vm_call_helpers::rewrite_method_name(method_raw, modifier);
        // The name says that `».!m` calls a private method; the call is that of
        // `».m`, one answer for each element.
        let modifier = modifier.filter(|modifier| *modifier != "!");
        let method_sym = if method == name.raw {
            name.sym
        } else {
            Symbol::intern(&method)
        };
        // `>>++` / `>>--` steps each element's container (#23155).
        let steps_container = matches!(method.as_str(), "postfix:<++>" | "postfix:<-->");
        let bare_elements = steps_container
            && hash_keys.is_none()
            && (holds_bare_elements(&target)
                || matches!(target.view(), ValueView::Instance { .. })
                    && crate::value::value_buf::buf_target(&target).is_none());
        // An Array of the results has containers of its own.
        let wants_accessors = wants_cells
            && args.is_empty()
            && !matches!(target.view(), ValueView::Array(_, kind) if kind.is_real_array());
        let plain_call = args.is_empty()
            && modifier.is_none()
            && !quoted
            && !wants_cells
            && !method.starts_with("postfix:<")
            && quant_kind.is_none();
        let nodal_name = plain_call && is_nodal_list_method(method.as_str());
        for idx in 0.. {
            // The call of the element before may have left its own.
            self.dispatch.call_site_bare_args = bare_args;
            let mut pulled;
            let item = if let Some(source) = &stream {
                let Some(value) = source.pull(self, idx)? else {
                    break;
                };
                pulled = value;
                super::vm_hyper_source::unwrap_slice_entry(&mut pulled);
                &mut pulled
            } else if let Some(item) = items.get_mut(idx) {
                item
            } else {
                break;
            };
            if plain_call && let Some(val) = self.hyper_object_step(item, method_sym) {
                let val = val?;
                self.reify_map_grep_seq(&val)?;
                method_is_nodal |= nodal_name;
                if nodal_name {
                    results.push(val);
                } else {
                    push_hyper_result(&mut results, val);
                }
                continue;
            }
            if wants_accessors && let Some(cell) = self.hyper_accessor_cell(item, &method) {
                results.push(cell);
                continue;
            }
            // A missing element (`@a»[2]»++`): the step creates it.
            if steps_container && item.is_hash_entry_ref_value() {
                results.push(self.step_missing_element(item, &method)?);
                continue;
            }
            // ADR-0058: an element that is itself a `.map` / `.grep` Seq
            // (`(<a b>, <c>).map({ $_.grep(...) })».join`) has not run its
            // callback; the method sees (and the recursion below walks) the
            // elements, so run it first; so is a gather, and a Seq a variable
            // or an attribute holds (`($s, 1)».elems`).
            if item.with_deref(Value::holds_seq_body) {
                self.pull_argument_seq(&item.deref_container(), true)?;
            }
            // Special case: CALL-ME on callable items (from >>.(args) syntax).
            // Instead of method dispatch, invoke the item directly as a callable.
            // A Junction of callables is called as `$j(args)` is: the call
            // autothreads over it (#20447).
            // A cell among the elements (a loop over the array bound `$_` to it)
            // stands for the callable it holds.
            if method == "CALL-ME"
                && let callable = item.deref_container()
                && matches!(
                    callable.view(),
                    ValueView::Sub(..)
                        | ValueView::WeakSub(..)
                        | ValueView::Routine { .. }
                        | ValueView::Mixin(..)
                        | ValueView::Junction { .. }
                )
            {
                crate::vm::vm_stats::record_dispatch_entry_intercept("hypermethodcall", "call-me");
                let val = self.vm_call_on_value(callable, args.clone(), None)?;
                // `{ $j++; $j }` answers `$j`; the element is what it held.
                results.push(if wants_cells {
                    val
                } else {
                    val.deref_container()
                });
                continue;
            }
            // Special case: user-defined postfix:<...> operators applied via hyper (>>op / >>op).
            // These are function calls, not method calls.
            // Exclude built-in postfix operators (++, --) which are handled by method dispatch.
            if method.starts_with("postfix:<")
                && !matches!(method.as_str(), "postfix:<++>" | "postfix:<-->")
            {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "hypermethodcall",
                    "user-postfix-op",
                );
                let empty_fns = CompiledFns::default();
                let val = self.hyper_apply_leaves(item, false, &mut |vm, leaf| {
                    let mut call_args = vec![leaf.clone()];
                    call_args.extend(args.iter().cloned());
                    vm.call_function_compiled_first(&method, call_args, &empty_fns)
                })?;
                push_hyper_result(&mut results, itemize_if_descended(item, val));
                continue;
            }
            // Built-in postfix `++`/`--` on a shared `ContainerRef` element (e.g.
            // `@a.grep(...)>>++`, whose matched elements alias @a's slots): mutate
            // the inner value THROUGH the cell so the source array observes it, and
            // return the pre-increment value (postfix semantics). The cell is left
            // in place, so the source aliasing survives. A plain (non-cell) element
            // falls through to the ordinary in-place method dispatch below.
            if matches!(method.as_str(), "postfix:<++>" | "postfix:<-->")
                && let ValueView::ContainerRef(cell) = item.view()
            {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "hypermethodcall",
                    "containerref-postfix",
                );
                let inner = cell.load();
                // `@a[0] := $proxy` shares the cell that holds the Proxy.
                if inner.is_proxy_value() {
                    results.push(self.step_hyper_proxy(&inner, &method)?);
                    continue;
                }
                // An element that is a list or a hash is descended into.
                let inner = inner.deref_container();
                if steps_in_place(&inner) {
                    let old = self.hyper_step_nested(&inner, &method, method_sym, false)?;
                    results.push(itemize_if_descended(&inner, old));
                    continue;
                }
                let inner = Self::normalize_incdec_source(inner);
                let new_val = if method == "postfix:<++>" {
                    self.increment_value_smart(&inner)?
                } else {
                    self.decrement_value_smart(&inner)?
                };
                let new_val = self.coerce_container_cell_store(&cell, new_val)?;
                Self::store_weight_of_cell(&cell, &new_val)?;
                cell.lock().unwrap().clone_from(&new_val);
                results.push(inner);
                continue;
            }
            // The same for an element of a `Buf`, whose container is a Proxy.
            if steps_container && item.is_proxy_value() {
                results.push(self.step_hyper_proxy(item, &method)?);
                continue;
            }
            // A shared `ContainerRef` element (a `.grep` rw alias / `:=`-bound
            // slot) flowing through a hyper method call (`@a.grep(...)>>.made`):
            // dispatch on the inner value, then write any in-place mutation back
            // THROUGH the cell so the source array observes it and the result
            // array keeps its source aliasing.
            // Tag-probed: this runs per element, and a `view()` would
            // materialize a lazy Match just to see it is not a cell.
            let hyper_cell = if item.is_container_ref()
                && let ValueView::ContainerRef(cell) = item.view()
            {
                let cell = cell.clone();
                let held = cell.load();
                let word = item.clone();
                *item = held.deref_container();
                Some((cell, word, item.clone()))
            } else {
                None
            };
            // A user method of the element's class shadows the native one. A
            // hyper call is ordinary dispatch, also for a MOP macro's name
            // (`(C.new,)».WHAT` calls a user `method WHAT`, ADR-22082 D4).
            let mut skip_native = method == "VAR";
            // Nil's FALLBACK must not absorb a method augmented onto one of
            // its ancestors, just as the scalar MethodCall path checks.
            if item.is_nil() && !skip_native {
                skip_native = self.user_shadows_builtin(item, method_sym, &args)?;
            }
            // Set when the element is an object whose class declares the
            // method: see the leaf dispatch below.
            let mut user_method_on_instance = false;
            // Set when the element ran on that dispatch (it cannot rebind it).
            let mut element_untouched = false;
            if !skip_native {
                let class_name = if item.is_lazy_match_value() {
                    // Lazy Match: read the cursor class off the node (a grammar
                    // cursor reports the grammar's own type) — no materialization.
                    Some(item.match_dispatch_class().to_string())
                } else {
                    match item.view() {
                        ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
                        ValueView::Package(name) => Some(name.resolve()),
                        _ => None,
                    }
                };
                if let Some(cn) = class_name
                    && self.has_user_method(&cn, &method)
                {
                    skip_native = true;
                    // An element held in a shared cell (an attribute read
                    // `$!l, $!r`, a `.grep` rw alias) is the invocant by value
                    // all the same; the cell is only re-wrapped below.
                    user_method_on_instance = !item.is_lazy_match_value()
                        && matches!(item.view(), ValueView::Instance { .. });
                }
            }
            let item_args = args.clone();
            match modifier {
                // `».?m`, `».+m` and `».*m` descend into the lists and hashes
                // among the elements, as `».m` does.
                Some(modifier) => {
                    let call = ModifiedCall {
                        method: &method,
                        method_sym,
                        args: &item_args,
                        modifier,
                        idx,
                    };
                    let nodal =
                        is_nodal_list_method(crate::qualified::last_segment(method_sym).as_str());
                    method_is_nodal |= nodal;
                    let val = if !nodal && is_nested_iterable(item) {
                        let val = self.hyper_apply_leaves(item, false, &mut |vm, leaf| {
                            let skip_native = vm.has_own_method(leaf, &method);
                            vm.hyper_modified_call(&mut leaf.clone(), &call, skip_native)
                        })?;
                        itemize_if_descended(item, val)
                    } else {
                        self.hyper_modified_call(item, &call, skip_native)?
                    };
                    results.push(val);
                }
                // `>>.[1;0]` reads each element as `.[1;0]` does.
                None if item_args.len() > 1
                    && method == "AT-POS"
                    && !matches!(item.view(), ValueView::Instance { .. }) =>
                {
                    let ndims = item_args.len() as u32;
                    self.stack.push(item.clone());
                    self.stack.extend(item_args);
                    self.exec_multi_dim_index_op(ndims, true)?;
                    results.push(self.stack.pop().unwrap_or(Value::NIL));
                    method_is_nodal = true;
                }
                None if item_args.len() == 1
                    && matches!(
                        method.as_str(),
                        "postcircumfix:<[ ]>" | "postcircumfix:<{ }>"
                    ) =>
                {
                    // Apply the subscript operator to each element, including
                    // user candidates. Explicit AT-POS/AT-KEY calls stay methods.
                    crate::vm::vm_stats::record_dispatch_entry_intercept(
                        "hypermethodcall",
                        "subscript",
                    );
                    let is_positional = method == "postcircumfix:<[ ]>";
                    self.stack.push(item.clone());
                    self.stack.push(item_args[0].clone());
                    // Over a hash, the results are the values of a new hash.
                    if wants_cells && hash_keys.is_none() {
                        self.exec_index_autovivify_lazy_op_raw_list_elem(
                            true,
                            is_positional,
                            true,
                        )?;
                    } else {
                        self.exec_index_op_with_positional(is_positional)?;
                    }
                    results.push(self.stack.pop().unwrap_or(Value::NIL));
                    // AT-POS/AT-KEY are nodal: the hyper result is a List even
                    // over an Array target (see `result_kind` below).
                    method_is_nodal = true;
                }
                _ => {
                    // Hyper method dispatch on nested list/array/seq items.
                    // Raku's >> descends into Iterable structures, but stops
                    // if the method is natively defined on the list type
                    // (e.g., .join, .elems, .sort, .reverse, .unique, .squish).
                    // (Lazy-Match gate: a `view()` here would materialize a
                    // lazy Match per `».method` element just to see it is not
                    // an Iterable.)
                    let is_iterable_item = is_nested_iterable(item);
                    // A qualified dispatch (`».Any::elems`) still names a
                    // plain list-native method once the owner prefix is
                    // stripped, so nodality is decided on the unqualified tail.
                    let unqualified_method = crate::qualified::last_segment(method_sym).as_str();
                    let is_list_native_method = is_nodal_list_method(unqualified_method);
                    if is_list_native_method {
                        method_is_nodal = true;
                    }
                    // A user class composing `Iterable` descends through its
                    // `iterator`, as a nested List would.
                    let iterable_instance = if !is_iterable_item
                        && !is_list_native_method
                        && !item.is_lazy_match_value()
                        && matches!(
                            item.view(),
                            ValueView::Instance { .. } | ValueView::Mixin(..)
                        ) {
                        self.try_iterable_instance_items(item)?
                    } else {
                        None
                    };
                    if !is_list_native_method
                        && !item.is_lazy_match_value()
                        && let Some(object) = Self::hyper_container_object(item)
                        && let Some(elements) = self.hyper_container_elements(&object)
                    {
                        let result = if steps_container {
                            self.hyper_step_nested(&elements, &method, method_sym, false)?
                        } else {
                            self.hyper_method_apply_recursive(
                                &elements, &method, method_sym, &item_args, false,
                            )?
                            .0
                        };
                        results.push(self.hyper_answer_of_class(&object, result, false));
                    } else if let Some(elems) = iterable_instance {
                        let list = iterable_instance_list(elems);
                        let (sub_result, _) = self.hyper_method_apply_recursive(
                            &list,
                            &method,
                            method_sym,
                            &item_args,
                            skip_native,
                        )?;
                        results.push(itemize_if_descended(&list, sub_result));
                    } else if steps_container && steps_in_place(item) {
                        let result =
                            self.hyper_step_nested(item, &method, method_sym, skip_native)?;
                        results.push(itemize_if_descended(item, result));
                    } else if bare_elements && !is_iterable_item {
                        return Err(
                            crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
                                &method,
                                Some(item),
                            ),
                        );
                    } else if is_iterable_item && !is_list_native_method {
                        crate::vm::vm_stats::record_dispatch_entry_intercept(
                            "hypermethodcall",
                            "descend-recursive",
                        );
                        // Hyper methods descend recursively through nested
                        // Iterables (and Hash values) down to the leaves, and
                        // any in-place leaf mutation (e.g. `@a>>++` on nested
                        // arrays) is written back through every level.
                        let (sub_result, sub_mutated) = self.hyper_method_apply_recursive(
                            item,
                            &method,
                            method_sym,
                            &item_args,
                            skip_native,
                        )?;
                        let sub_result = itemize_if_descended(item, sub_result);
                        *item = sub_mutated;
                        results.push(sub_result);
                    } else if !skip_native
                        && item.is_nil()
                        && let Some((step, answer)) = self.nil_protocol_step(
                            &method,
                            &item_args,
                            crate::vm::vm_dispatch_protocol::NilSteps::VerdictsAndAbsorb,
                        )
                    {
                        // The `Nil` protocol steps (ADR-21132 D2), as on the
                        // scalar call: `(Nil,)».chars` is `Nil`'s own row,
                        // `(Nil,)».ast` is `Nil.FALLBACK`'s `Nil` -- grammar
                        // actions doing `@<op>».ast` over an absent capture
                        // rely on it (99problems P47).
                        crate::vm::vm_stats::record_dispatch_entry_intercept(
                            "hypermethodcall",
                            step.name(),
                        );
                        results.push(answer?);
                    } else {
                        // The method of an object derived from a container that
                        // its class does not declare is that of its elements.
                        let elements = if is_list_native_method && !skip_native {
                            Self::hyper_container_object(item)
                                .and_then(|object| self.hyper_container_elements(&object))
                        } else {
                            None
                        };
                        let val = if !skip_native {
                            let operand = if item.is_package_value() && item_args.is_empty() {
                                super::vm_hyper_source::coercion_name(
                                    &target,
                                    idx,
                                    hyper_cell.as_ref().map(|(cell, ..)| &**cell),
                                    method_sym,
                                )
                            } else {
                                None
                            };
                            self.with_hyper_operand(operand, |vm| {
                                if let Some(native_result) = vm.try_wrapped_or_native_method(
                                    elements.as_ref().unwrap_or(item),
                                    method_sym,
                                    &item_args,
                                ) {
                                    crate::vm::vm_stats::record_dispatch_entry_outcome(
                                        "hypermethodcall",
                                        "native",
                                    );
                                    match native_result {
                                        Ok(v) => Ok(v),
                                        // Resumable warn from a per-element native
                                        // method: use its carried resume value and
                                        // remember the warn to re-raise after the loop.
                                        Err(e) if collect_warns && e.is_warn() => {
                                            let rv = e.return_value.clone().unwrap_or(Value::NIL);
                                            if pending_warn.is_none() {
                                                pending_warn = Some(e);
                                            }
                                            Ok(rv)
                                        }
                                        Err(e) => Err(e),
                                    }
                                } else {
                                    crate::vm::vm_stats::record_dispatch_entry_outcome(
                                        "hypermethodcall",
                                        "user",
                                    );
                                    vm.note_native_method_args(&name, item_args.len());
                                    let (v, updated) = vm.call_method_mut_with_temp_target(
                                        item, &method, item_args, idx,
                                    )?;
                                    *item = updated;
                                    Ok(v)
                                }
                            })?
                        } else if user_method_on_instance {
                            // A user method on an object: the element is the
                            // invocant by value -- the method cannot rebind the
                            // element, and its attribute writes land in the
                            // object's shared attribute cell -- so dispatch it
                            // as `CallMethod` does a value receiver, without
                            // parking the element in a temp env binding for a
                            // write-back that cannot happen.
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "hypermethodcall",
                                "user",
                            );
                            element_untouched = true;
                            // A call without arguments replays the receiver's
                            // method-call plan, as `$obj.m` does.
                            let planned = if item_args.is_empty() {
                                self.try_internal_method_plan_call(method_sym, item)
                            } else {
                                None
                            };
                            self.note_native_method_args(&name, item_args.len());
                            match planned {
                                Some(result) => result?,
                                None => self.try_compiled_method_or_interpret_sym(
                                    item.clone(),
                                    method_sym,
                                    item_args,
                                )?,
                            }
                        } else {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "hypermethodcall",
                                "user",
                            );
                            self.note_native_method_args(&name, item_args.len());
                            let (v, updated) = self
                                .call_method_mut_with_temp_target(item, &method, item_args, idx)?;
                            *item = updated;
                            v
                        };
                        // A *nodal* method's result is that node's own value and
                        // stays one element: `(1, (2,3), (4,[5,6]))>>.Slip` is
                        // `((2 3) (4 [5 6]))`, not a flattened `(2 3 4 [5 6])`
                        // (roast S03-metaops/hyper.t "`.Slip` is nodal"). Only a
                        // leaf application slips.
                        // ADR-0058: a per-element `.map`/`.grep` hands back a
                        // Seq whose callback has not run; the result vector is
                        // read by pure code (`.gist`, the writeback below), so
                        // pull it here (`[[2,3],[4,[5,6]]]».map(* + 1)`,
                        // `roast/S03-metaops/hyper.t` ".map is nodal").
                        self.reify_map_grep_seq(&val)?;
                        if is_list_native_method {
                            results.push(val);
                        } else {
                            push_hyper_result(&mut results, val);
                        }
                    }
                }
            }
            // Re-wrap the element in its shared cell after writing any in-place
            // mutation back through it, so `existing.items` keeps the source
            // aliasing for the writeback below.
            // A user method on an object cannot rebind the element, so its
            // cell keeps whatever the method itself stored there.
            if let Some((cell, word, held)) = hyper_cell {
                if !element_untouched && item.nanbox_bits() != held.nanbox_bits() {
                    Self::store_weight_of_cell(&cell, item)?;
                    cell.lock().unwrap().clone_from(item);
                }
                // The element keeps its word: one that shares a variable's
                // Array (`@b[0] = @a`) is not bound to that variable.
                *item = word;
            }
        }
        if let ValueView::Array(existing, kind) = target.view()
            && let ValueView::Array(held, _) = source.view()
        {
            // No element changed (a pure method such as `@a».WHICH`): the
            // target already holds exactly these elements, so a writeback
            // would only swap in an equal copy of the array.
            let rows = crate::value::shaped_array::shaped_array_has_rows(source);
            // `uint8` elements wrap where they are stored.
            Self::wrap_native_elements(held.value_type.as_deref(), &mut items)?;
            let untouched = !rows && same_elements(&items, held.iter());
            let refused = if untouched {
                None
            } else {
                self.check_rewritten_elements(&target, held.iter(), &mut items)?
            };
            // The leaves of a shaped array go back into their rows.
            let shaped = crate::value::shaped_array::is_shaped_array(&target)
                .then(|| crate::value::shaped_array::replace_shaped_leaves(&target, &items));
            if untouched {
            } else if let Some(var) = target_var
                .as_ref()
                .filter(|v| v.starts_with('@') || v.starts_with('%'))
            {
                // Precise writeback to the *named* `@`-variable's binding only.
                // A bound variable holds a shared `ContainerRef` cell (e.g.
                // `$b := @a`): write the new array through the cell so aliases
                // observe it. A plain array binding is replaced (COW-detach), so
                // a copy `my @x = @a` keeps its own Arc and is NOT corrupted —
                // unlike the Arc-identity scan, which over-reaches COW copies.
                // The array is the same one after it: it keeps its declared
                // type and its default.
                let new_arr = shaped.unwrap_or_else(|| {
                    let mut data = (**held).clone();
                    data.replace_items_raw(items.clone());
                    Value::array_with_kind(crate::gc::Gc::new(data), kind)
                });
                self.write_back_hyper_target_var(code, var, target_slot, new_arr);
            } else if let Some(shaped) = shaped {
                if let ValueView::Array(new, _) = shaped.view() {
                    let _guard = ContainerStructGuard::acquire_for(None, &target);
                    // SAFETY: as below.
                    unsafe {
                        crate::value::gc_contents_mut(&existing).replace_items_raw(new.to_vec());
                    }
                }
            } else {
                // Non-variable target (`@b[0]>>++`, `(1,2,3)>>.uc`): write back
                // in place through the target's `crate::gc::Gc<ArrayData>` so a hyper
                // mutation on a *nested* element reaches it (the read shares the
                // inner Arc with the slot holding it), plus the by-identity scan
                // for any top-level binding that COW-detached.
                {
                    let _guard = ContainerStructGuard::acquire_for(None, &target);
                    // SAFETY: aliased in-place mutation of a shared container;
                    // see `gc_contents_mut`. No borrow into this ArrayData is
                    // live across the write.
                    unsafe {
                        crate::value::gc_contents_mut(&existing).replace_items_raw(items.clone());
                    }
                }
                loan_env!(
                    self,
                    overwrite_array_items_by_identity_for_vm(&existing, items.clone(), kind,)
                );
            }
            if let Some(refused) = refused {
                return Err(refused);
            }
        }
        // Hash target: write any in-place per-value mutation back to the
        // original variable (e.g. `%h>>++` increments the stored values). The
        // returned hash (built from `results` below) carries the method return
        // values, which for postfix `++`/`--` differ from the new stored values.
        if let ValueView::Hash(existing) = target.view()
            && let ValueView::Hash(read) = source.view()
            && let Some(keys) = &hash_keys
            && !keys.iter().zip(items.iter()).all(|(key, new)| {
                read.get(key)
                    .is_some_and(|old| old.nanbox_bits() == new.nanbox_bits())
            })
        {
            let held = keys.iter().filter_map(|key| read.get(key));
            let refused = self.check_rewritten_elements(&target, held, &mut items)?;
            let mut map = crate::value::user_key_map::with_capacity(keys.len());
            for (key, item) in keys.iter().zip(items.iter()) {
                map.insert(key.clone(), item.clone());
            }
            let new_hash = self.hash_with_replaced_map(hash_source.as_ref(), map)?;
            if let Some(var) = target_var
                .as_ref()
                .filter(|v| v.starts_with('@') || v.starts_with('%'))
            {
                // Precise writeback to the named `%`-variable (see the Array
                // arm); avoids corrupting a COW copy `my %g = %h`.
                self.write_back_hyper_target_var(code, var, target_slot, new_hash);
            } else if target_was_itemized && let Some(var) = target_var.as_ref() {
                // A scalar-held container (`my $q = %p.item; $q>>++`): the
                // identity scan below only sees plain-Hash bindings, so it would
                // miss the `Scalar`-wrapped one and the increment would be lost.
                // Write it back by name, re-itemized — `$q` stays a `${...}`.
                self.write_back_hyper_target_var(code, var, target_slot, new_hash.item());
            } else {
                self.overwrite_hash_bindings_by_identity(&existing, new_hash);
            }
            if let Some(refused) = refused {
                return Err(refused);
            }
        }
        // Preserve the container type of the target for QuantHash types: pair
        // the elements set aside above with the per-weight results.
        if let (Some(kind), Some(elems)) = (quant_kind, &quant_elems) {
            self.stack
                .push(rebuild_quanthash_hyper(kind, elems, &results));
            return Ok(());
        }
        // Hash target: rebuild a Hash pairing the original keys with the
        // per-value results.
        if let Some(keys) = hash_keys {
            let mut map = crate::value::user_key_map::with_capacity(keys.len());
            for (key, value) in keys.into_iter().zip(results) {
                map.insert(key, value);
            }
            let hash = self.hash_with_replaced_map(hash_source.as_ref(), map)?;
            self.stack.push(hash);
            return Ok(());
        }
        // A `Buf`/`Blob` keeps its type when every result is storable (#21517).
        if !method_is_nodal
            && pending_warn.is_none()
            && let ValueView::Instance { class_name, .. } = target.view()
            && crate::runtime::utils::is_buf_or_blob_class(class_name.as_str())
            && let Some(buf) = crate::value::value_buf::buf_from_hyper_results(class_name, &results)
        {
            self.stack.push(buf);
            return Ok(());
        }
        // Preserve the container type of the target: Array->Array, List->List.
        // Nodal methods (applied at the node level) always yield a List, even
        // when hypered over an Array (e.g. `[[2,3],[4,5]]>>.reverse` is a List).
        let result = self.hyper_array_answer(&target, results, method_is_nodal)?;
        // `@objects».size` is an Array of its own: a store in it leaves the
        // attributes alone.
        let result = if wants_cells {
            result.own_element_containers()
        } else {
            result
        };
        // A per-element native method raised a resumable warn: re-raise it once,
        // carrying the whole hyper result as the resume value, so an enclosing
        // `CONTROL { .resume }` (or the default warn handler) resumes the entire
        // expression. The HyperMethodCall opcode records the resume point.
        if let Some(mut warn) = pending_warn {
            warn.return_value = Some(result);
            return Err(warn);
        }
        self.stack.push(result);
        Ok(())
    }

    /// Recursively apply a (non-nodal) hyper method to a value, descending into
    /// nested Iterables and Hash values down to the leaves. Returns
    /// `(result, mutated)`: `result` mirrors the structure with the method
    /// return values, while `mutated` mirrors the structure with any in-place
    /// leaf mutations (e.g. `>>++`) applied at every level so the caller can
    /// write the changes back to the original container.
    fn hyper_method_apply_recursive(
        &mut self,
        item: &Value,
        method: &str,
        method_sym: Symbol,
        args: &[Value],
        skip_native: bool,
    ) -> Result<(Value, Value), RuntimeError> {
        // The descent follows the structure, so a list that contains itself
        // recurses without end: refuse with a catchable exception before the
        // native stack runs out (docs/security.md).
        if crate::native_stack::headroom_exhausted() {
            return Err(RuntimeError::new(
                crate::native_stack::DEEP_RECURSION_MESSAGE,
            ));
        }
        // An element that is an array slot's cell (`($x[0], $x[1])`, an
        // element read off a `Match`'s capture array) is dispatched on what it
        // holds, as the top-level loop does: handing the cell itself to the
        // leaf lookup left a `Match` unable to find `.made` / `.ast` / `.from`
        // (Net::NetRC's `...map({ ... })».made`). An in-place mutation of the
        // leaf (`@a>>++`) is written back through the cell. Tag-probed: this
        // runs per element.
        if item.is_container_ref()
            && let ValueView::ContainerRef(cell) = item.view()
        {
            let cell = cell.clone();
            let inner = cell.load();
            let (result, updated) =
                self.hyper_method_apply_recursive(&inner, method, method_sym, args, skip_native)?;
            if !crate::value::identity::values_identical(&updated, &inner) {
                Self::store_weight_of_cell(&cell, &updated)?;
                crate::value::Value::store_through_cell(&cell, &updated);
            }
            return Ok((result, item.clone()));
        }
        // An element of a nested list that is not there is read.
        if item.is_hash_entry_ref_value() && !matches!(method, "postfix:<++>" | "postfix:<-->") {
            let read = item.hash_entry_read();
            let (result, _) =
                self.hyper_method_apply_recursive(&read, method, method_sym, args, skip_native)?;
            return Ok((result, item.clone()));
        }
        if let Some(list) = nested_range_list(item) {
            let (result, _) =
                self.hyper_method_apply_recursive(&list, method, method_sym, args, skip_native)?;
            return Ok((result, item.clone()));
        }
        match item.view() {
            ValueView::Array(elems, kind) => {
                // Walked on a copy, as the outermost container is.
                let snapshot = shared_snapshot(item);
                let ValueView::Array(held, _) = snapshot.as_ref().unwrap_or(item).view() else {
                    return Err(RuntimeError::new("Array hyper source disappeared"));
                };
                let mut results = Vec::with_capacity(held.len());
                let mut mutated = Vec::with_capacity(held.len());
                for sub in held.iter() {
                    let (r, m) = self.hyper_method_apply_recursive(
                        sub,
                        method,
                        method_sym,
                        args,
                        skip_native,
                    )?;
                    push_hyper_result(&mut results, itemize_if_descended(sub, r));
                    mutated.push(m);
                }
                // The array keeps its node, which others may hold; elements
                // the method changed are stored in it.
                let unchanged = same_elements(&mutated, held.iter());
                let mutated = if unchanged {
                    item.clone()
                } else {
                    let data = crate::gc::Gc::new(crate::value::ArrayData::new(mutated));
                    let _guard = ContainerStructGuard::acquire_for(None, item);
                    Self::array_inplace_reassign_inheriting_meta(&elems, &data, kind)
                };
                Ok((self.hyper_nested_answer(item, results)?, mutated))
            }
            ValueView::Seq(elems) => {
                let mut results = Vec::with_capacity(elems.len());
                let mut mutated = Vec::with_capacity(elems.len());
                for sub in elems.iter() {
                    let (r, m) = self.hyper_method_apply_recursive(
                        sub,
                        method,
                        method_sym,
                        args,
                        skip_native,
                    )?;
                    push_hyper_result(&mut results, itemize_if_descended(sub, r));
                    mutated.push(m);
                }
                Ok((
                    Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                        ArrayKind::List,
                    ),
                    Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(mutated)),
                        ArrayKind::List,
                    ),
                ))
            }
            ValueView::Slip(elems) => {
                let mut results = Vec::with_capacity(elems.len());
                let mut mutated = Vec::with_capacity(elems.len());
                for sub in elems.iter() {
                    let (r, m) = self.hyper_method_apply_recursive(
                        sub,
                        method,
                        method_sym,
                        args,
                        skip_native,
                    )?;
                    push_hyper_result(&mut results, itemize_if_descended(sub, r));
                    mutated.push(m);
                }
                Ok((
                    Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                        ArrayKind::List,
                    ),
                    Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(mutated)),
                        ArrayKind::List,
                    ),
                ))
            }
            ValueView::Hash(_) => {
                let snapshot = shared_snapshot(item);
                let source = snapshot.as_ref().unwrap_or(item);
                let ValueView::Hash(map) = source.view() else {
                    return Err(RuntimeError::new("Hash hyper source disappeared"));
                };
                let keys: Vec<String> = map.keys().cloned().collect();
                let mut res_map = crate::value::user_key_map::with_capacity(keys.len());
                let mut mut_map = crate::value::user_key_map::with_capacity(keys.len());
                for k in keys {
                    let v = map.get(&k).cloned().unwrap_or(Value::NIL);
                    let (r, m) = self.hyper_method_apply_recursive(
                        &v,
                        method,
                        method_sym,
                        args,
                        skip_native,
                    )?;
                    res_map.insert(k.clone(), itemize_if_descended(&v, r));
                    mut_map.insert(k, m);
                }
                let result_hash = self.hash_with_replaced_map(Some(source), res_map)?;
                // As for an array: the hash keeps its node.
                if mut_map.iter().all(|(k, new)| {
                    map.get(k)
                        .is_some_and(|old| old.nanbox_bits() == new.nanbox_bits())
                }) {
                    return Ok((result_hash, item.clone()));
                }
                let mutated_hash = self.hash_with_replaced_map(Some(source), mut_map)?;
                let _guard = ContainerStructGuard::acquire_for(None, item);
                let kept = Self::container_rebuild_in_place(item, &mutated_hash);
                Ok((result_hash, kept.unwrap_or(mutated_hash)))
            }
            ValueView::Instance { .. }
                if !is_nodal_list_method(crate::qualified::last_segment(method_sym).as_str())
                    && let Some(elements) = Self::hyper_container_object(item)
                        .and_then(|object| self.hyper_container_elements(&object)) =>
            {
                let (result, _) =
                    self.hyper_method_apply_recursive(&elements, method, method_sym, args, false)?;
                Ok((
                    self.hyper_answer_of_class(item, result, false),
                    item.clone(),
                ))
            }
            ValueView::Instance { .. } | ValueView::Mixin(..)
                if !is_nodal_list_method(crate::qualified::last_segment(method_sym).as_str())
                    && let Some(elems) = self.try_iterable_instance_items(item)? =>
            {
                // A user class that composes `Iterable` is walked through its
                // `iterator`, like any nested list (`$adam.kids>>.kids>>.value`
                // over Red's `ResultSeq`). The instance itself is not mutated.
                let list = iterable_instance_list(elems);
                let (result, _) = self.hyper_method_apply_recursive(
                    &list,
                    method,
                    method_sym,
                    args,
                    skip_native,
                )?;
                Ok((result, item.clone()))
            }
            _ => {
                // Leaf: apply the method, mirroring the non-recursive leaf path.
                // Nil absorbs methods it does not define (Raku's `Nil.FALLBACK`);
                // see the matching branch in `exec_hyper_method_call_op`.
                if !skip_native
                    && item.is_nil()
                    && let Some((_, answer)) = self.nil_protocol_step(
                        method,
                        args,
                        crate::vm::vm_dispatch_protocol::NilSteps::VerdictsAndAbsorb,
                    )
                {
                    return Ok((answer?, item.clone()));
                }
                if !skip_native
                    && let Some(native_result) =
                        self.try_wrapped_or_native_method(item, method_sym, args)
                {
                    let v = native_result?;
                    // Native methods do not mutate the receiver: the mutated
                    // value is the original leaf unchanged.
                    return Ok((v, item.clone()));
                }
                let (v, updated) =
                    self.call_method_mut_with_temp_target(item, method, args.to_vec(), 0)?;
                Ok((v, updated))
            }
        }
    }

    /// Store `val` as the weight `cell` stands for, when it is a cell of a
    /// mutable QuantHash's `.values` (#20890).
    // Cost: O(1) expected.
    fn store_weight_of_cell(
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        val: &Value,
    ) -> Result<(), RuntimeError> {
        if cell.may_have_side_edges()
            && let Some(weight) = crate::value::quanthash_weight_ref(cell)
        {
            Self::quanthash_set_weight_in_cell(&weight.source, &weight.key, val)?;
        }
        Ok(())
    }

    /// `++` / `--` on the element `item`, which is not there: the step creates
    /// it. Answers the value before.
    // Cost: O(p), p = the entry's path, plus the step.
    fn step_missing_element(&mut self, item: &Value, method: &str) -> Result<Value, RuntimeError> {
        let old = Self::normalize_incdec_source(item.hash_entry_read());
        let new = if method == "postfix:<++>" {
            self.increment_value_smart(&old)?
        } else {
            self.decrement_value_smart(&old)?
        };
        self.write_missing_element(item, new)?;
        Ok(old)
    }

    /// `>>++` / `>>--` below the top level: step the containers `item`'s
    /// elements live in and answer the old values. An element with no
    /// container is refused, as rakudo's `rw` candidates refuse it.
    // Cost: O(e), e = leaves below `item`.
    fn hyper_step_nested(
        &mut self,
        item: &Value,
        method: &str,
        method_sym: Symbol,
        skip_native: bool,
    ) -> Result<Value, RuntimeError> {
        // As in `hyper_method_apply_recursive`: a list that contains itself.
        if crate::native_stack::headroom_exhausted() {
            return Err(RuntimeError::new(
                crate::native_stack::DEEP_RECURSION_MESSAGE,
            ));
        }
        if let Some(object) = Self::hyper_container_object(item)
            && let Some(elements) = self.hyper_container_elements(&object)
        {
            let old = self.hyper_step_nested(&elements, method, method_sym, skip_native)?;
            return Ok(self.hyper_answer_of_class(&object, old, false));
        }
        if item.is_container_ref()
            && let ValueView::ContainerRef(cell) = item.view()
        {
            let inner = cell.load();
            if inner.is_hash_entry_ref_value() {
                return self.step_missing_element(&inner, method);
            }
            // An Array that is shared with a variable is in a cell of its own.
            let inner = inner.deref_container();
            if steps_in_place(&inner) {
                return self.hyper_step_nested(&inner, method, method_sym, skip_native);
            }
            let (old, updated) =
                self.hyper_method_apply_recursive(item, method, method_sym, &[], skip_native)?;
            drop(updated);
            return Ok(old);
        }
        if item.is_hash_entry_ref_value() {
            return self.step_missing_element(item, method);
        }
        let elements = match item.view() {
            ValueView::Array(elements, _) => match Self::array_element_cells(item) {
                Some(cells) => cells,
                None => elements.to_vec(),
            },
            ValueView::Seq(elements) => elements.to_vec(),
            ValueView::Slip(elements) => elements.to_vec(),
            ValueView::Hash(map) => {
                // The elements of a `Map` have no containers.
                let cells = if item.is_immutable_map() {
                    map.iter().map(|(k, v)| (k.clone(), v.clone())).collect()
                } else {
                    item.hash_element_cells(|key, cell| (key.to_string(), cell))
                        .unwrap_or_default()
                };
                let of = self.bound_container_element_constraint(Some(item));
                let mut old = crate::value::user_key_map::with_capacity(cells.len());
                for (key, cell) in cells {
                    let value = self.hyper_step_nested(&cell, method, method_sym, skip_native)?;
                    self.settle_stepped_cell(item, of.as_deref(), &cell, &value)?;
                    old.insert(key, itemize_if_descended(&cell, value));
                }
                return self.hash_with_replaced_map(Some(item), old);
            }
            _ => {
                return Err(
                    crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
                        method,
                        Some(item),
                    ),
                );
            }
        };
        let of = self.bound_container_element_constraint(Some(item));
        let mut results = Vec::with_capacity(elements.len());
        for element in &elements {
            let old = self.hyper_step_nested(element, method, method_sym, skip_native)?;
            self.settle_stepped_cell(item, of.as_deref(), element, &old)?;
            push_hyper_result(&mut results, itemize_if_descended(element, old));
        }
        self.hyper_nested_answer(item, results)
    }

    /// Apply a *callable* (`>>.&sub` / `>>.&{block}`) that is not nodal to
    /// the leaves of `item`.
    // Cost: O(n) calls, n = the leaves of `item`.
    fn hyper_sub_apply_recursive(
        &mut self,
        callee: &HyperCallee<'_>,
        item: &Value,
    ) -> Result<Value, RuntimeError> {
        self.hyper_apply_leaves(item, callee.writes, &mut |vm, leaf| {
            vm.hyper_callable_leaf(callee, leaf)
        })
    }

    /// Give every element of the Array or Hash `held` a container of its own,
    /// which a callback may write.
    // Cost: O(n), n = elements; recursion as deep as the dimensions.
    fn give_elements_containers(held: &Value) {
        if held.is_immutable_map() {
            return;
        }
        if Self::array_element_cells(held).is_some() {
            return;
        }
        match held.view() {
            // The rows of a shaped array of several dimensions.
            ValueView::Array(rows, _) if rows.shape.as_ref().is_some_and(|s| s.len() > 1) => {
                for row in rows.iter() {
                    Self::give_elements_containers(row);
                }
            }
            _ => {
                held.hash_element_cells(|_, _| ());
            }
        }
    }

    /// What a hyper call of a routine reads `held` from: a copy once other
    /// threads may restructure it. With `writes`, its elements, and so those of
    /// the copy, are given containers of their own first.
    // Cost: O(n), n = elements; O(1) without `writes` and other threads.
    pub(super) fn hyper_read_copy(held: Value, writes: bool) -> Value {
        let copy = shared_snapshot_after(&held, || {
            if writes {
                Self::give_elements_containers(&held);
            }
        });
        copy.unwrap_or(held)
    }

    /// Call the routine of `callee` with `item` as the first argument, under
    /// the `.?` / `.+` / `.*` of the hyper.
    // Cost: O(a) besides the call, a = the other arguments.
    fn hyper_callable_leaf(
        &mut self,
        callee: &HyperCallee<'_>,
        item: &Value,
    ) -> Result<Value, RuntimeError> {
        let mut call_args = Vec::with_capacity(callee.args.len() + 1);
        call_args.push(item.clone());
        call_args.extend_from_slice(callee.args);
        // An element of a List has no container to write.
        let bare = callee.refuses_bare && !item.is_container_ref();
        let site = super::vm_closure_dispatch::TopicArgSite {
            bare,
            bare_slurpy: crate::opcode::BareArgs {
                positional: bare,
                named: callee.bare_named,
            },
            ..Default::default()
        };
        let result = self
            .vm_call_on_value_at(callee.callable.clone(), call_args, None, site)
            .map(|v| crate::runtime::callback_containers::kept_result(callee.callable, v))
            // The answer holds the value of an element, not its container.
            .map(|v| if callee.writes { v.into_deref() } else { v });
        match callee.modifier {
            Some("?") => Ok(result.unwrap_or(Value::NIL)),
            Some("+") => Ok(iterable_instance_list(vec![result?])),
            Some("*") => Ok(iterable_instance_list(result.into_iter().collect())),
            _ => result,
        }
    }

    /// Apply `leaf` to the leaves of `item`, descending into nested Iterables
    /// and Hash values. Mirrors `hyper_method_apply_recursive`'s
    /// descend/itemize rules. With `writes`, `leaf` gets the containers of the
    /// elements.
    // Cost: O(n) calls of `leaf`, n = the leaves of `item`.
    fn hyper_apply_leaves(
        &mut self,
        item: &Value,
        writes: bool,
        leaf: &mut dyn FnMut(&mut Self, &Value) -> Result<Value, RuntimeError>,
    ) -> Result<Value, RuntimeError> {
        // A list that contains itself recurses without end (docs/security.md).
        if crate::native_stack::headroom_exhausted() {
            return Err(RuntimeError::new(
                crate::native_stack::DEEP_RECURSION_MESSAGE,
            ));
        }
        if let Some(object) = Self::hyper_container_object(item)
            && let Some(elements) = self.hyper_container_elements(&object)
        {
            let answer = self.hyper_apply_leaves(&elements, writes, leaf)?;
            return Ok(self.hyper_answer_of_class(&object, answer, false));
        }
        // An element a reference was taken of is a container around its value.
        let held = item.deref_container();
        let held = Self::hyper_read_copy(held, writes);
        if let Some(list) = nested_range_list(&held) {
            return self.hyper_apply_leaves(&list, false, leaf);
        }
        let elems: Vec<Value> = match held.view() {
            ValueView::Array(elems, _) => elems.iter().cloned().collect(),
            ValueView::Seq(elems) => elems.iter().cloned().collect(),
            ValueView::Slip(elems) => elems.iter().cloned().collect(),
            ValueView::Hash(map) => {
                let keys: Vec<String> = map.keys().cloned().collect();
                let mut res_map = crate::value::user_key_map::with_capacity(keys.len());
                for k in keys {
                    let v = map.get(&k).cloned().unwrap_or(Value::NIL);
                    let r = self.hyper_apply_leaves(&v, writes, leaf)?;
                    res_map.insert(k, itemize_if_descended(&v, r));
                }
                return self.hash_with_replaced_map(Some(&held), res_map);
            }
            _ => return leaf(self, item),
        };
        let mut results = Vec::with_capacity(elems.len());
        for sub in &elems {
            let r = self.hyper_apply_leaves(sub, writes, leaf)?;
            push_hyper_result(&mut results, itemize_if_descended(sub, r));
        }
        self.hyper_nested_answer(&held, results)
    }

    /// `OpCode::HyperMethodCallDynamic` (`@a>>."$name"()`, `@a>>.&f`). Owns
    /// only the name resolution: a method name dispatches through the
    /// `HyperMethodCall` body with the run-time spelling (as a quoted name --
    /// a run-time name is never a compile-time macro), so the two cannot
    /// drift (#9454); a Callable is applied here. Stack: `[.., target, name,
    /// args...]`.
    pub(super) fn exec_hyper_method_call_dynamic_op(
        &mut self,
        code: &CompiledCode,
        arity: u32,
        modifier_idx: Option<u32>,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let Some(name_pos) = self
            .stack
            .len()
            .checked_sub(arity as usize + 1)
            .filter(|&p| p >= 1)
        else {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in HyperMethodCallDynamic",
            ));
        };
        let name_val = self.stack[name_pos].clone();
        if let Some(callable_name) = self.types.hyper_dynamic_callable_name(&name_val) {
            let object = self.take_hyper_object(arity as usize + 1);
            let nodal = object.is_some() && self.callable_is_nodal(&name_val, &callable_name);
            let hidden = self.dispatch.enter_method_call();
            let called = self.exec_hyper_callable_call(
                code,
                callable_name,
                arity,
                modifier_idx,
                arg_sources_idx,
            );
            self.dispatch.leave_method_call(hidden);
            called?;
            self.answer_hyper_object(object, nodal);
            return Ok(());
        }
        self.stack.remove(name_pos);
        let method = name_val.to_string_value();
        self.exec_hyper_method_call_named_op(
            code,
            MethodName::dynamic(&method),
            arity,
            modifier_idx,
            None,
            arg_sources_idx,
        )
    }

    /// The target of a hyper, a `Supply` or a `Channel` being the list of
    /// what it emits or receives.
    // Cost: O(1) for any other target; else as its `.list`.
    fn hyper_self_list(&mut self, target: Value) -> Result<Value, RuntimeError> {
        if crate::builtins::method_table::receiver_step::is_supply(&target)
            || matches!(target.view(), ValueView::Channel(_))
        {
            return self.try_compiled_method_or_interpret(target, "list", vec![]);
        }
        Ok(target)
    }

    /// Whether a hyper hands `callable` whole elements: a routine declared
    /// `is nodal`, or a core routine that is.
    // Cost: O(1).
    fn callable_is_nodal(&self, callable: &Value, name: &str) -> bool {
        match callable.view() {
            ValueView::Routine { .. } if is_nodal_list_method(name) => true,
            _ => self
                .declared_trait_answer(callable, crate::runtime::TraitQuery::Nodal)
                .is_some(),
        }
    }

    /// `@a>>.&callable(args)`: apply a Callable to each element (deepmap, or
    /// node level for a nodal callable). Stack: `[.., target, callable,
    /// args...]`.
    fn exec_hyper_callable_call(
        &mut self,
        code: &CompiledCode,
        callable_name: String,
        arity: u32,
        modifier_idx: Option<u32>,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        // Read before anything below can make another call.
        let bare_named = self.dispatch.call_site_bare_args.named;
        let modifier = modifier_idx.map(|idx| crate::vm::vm_value_helpers::const_str(code, idx));
        let arity = arity as usize;
        if self.stack.len() < arity + 2 {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in HyperMethodCallDynamic",
            ));
        }
        let start = self.stack.len() - arity;
        // A junction threads the call, as `».method` on one does.
        if let ValueView::Junction { kind, values } = self.stack[start - 2].clone().view() {
            let operands = self.stack.split_off(start - 1);
            self.stack.pop();
            let mut results = Vec::with_capacity(values.len());
            for eigenstate in values.iter() {
                self.stack.push(eigenstate.clone());
                self.stack.extend(operands.iter().cloned());
                self.exec_hyper_callable_call(
                    code,
                    callable_name.clone(),
                    arity as u32,
                    modifier_idx,
                    arg_sources_idx,
                )?;
                results.extend(self.stack.pop());
            }
            self.stack.push(Value::junction(kind, results));
            return Ok(());
        }
        let raw_args: Vec<Value> = self.stack.drain(start..).collect();
        // ADR-0054 S3: spread only the `|EXPR` positions (see the matching
        // comment in `exec_hyper_method_call_op`). Previously this opcode
        // never spread a slip argument at all -- neither `|EXPR` nor a value
        // merely evaluating to a Slip -- so this also fixes the former
        // under-flattening of `@a>>.$method(|@x)`.
        let decoded = self.decode_arg_sources(code, arg_sources_idx);
        let (args, arg_sources) = crate::vm::vm_call_helpers::spread_call_args_by_syntax(
            code,
            raw_args,
            arg_sources_idx,
            decoded,
        );
        let name_val = self.stack.pop().ok_or_else(|| {
            RuntimeError::new("Interpreter stack underflow in HyperMethodCallDynamic name")
        })?;
        let takes_containers = !args.is_empty()
            && self.code_value_takes_container_at(
                &name_val,
                crate::opcode::RWARG_POSITIONAL_UNKNOWN as usize,
            );
        let args = self.hyper_call_args(args, arg_sources, takes_containers);
        let target = self.stack.pop().ok_or_else(|| {
            RuntimeError::new("Interpreter stack underflow in HyperMethodCallDynamic target")
        })?;
        let (target, _target_was_itemized) = hyper_target(target);
        let target = self.types.mixed_in_elements(&target).unwrap_or(target);
        let target = self.hyper_self_list(target)?;
        self.consume_hyper_seq_target(&target)?;
        // Force a not-yet-cached lazy list before reading its items (mirrors
        // the non-dynamic `exec_hyper_method_call_op`; see its comment).
        let target = match target.view() {
            ValueView::LazyList(ll) if !ll.is_genuinely_lazy() || ll.pipe_bottoms_out_finite() => {
                Value::seq(self.force_lazy_list_vm(&ll)?)
            }
            _ => target,
        };
        let writes =
            crate::runtime::callback_containers::hyper_callback_takes_containers(&name_val);
        // Read from a copy, as `hyper_method_call_on_items` does.
        let target = Self::hyper_read_copy(target, writes);
        // Hyper on a Hash applies to each *value*, preserving the keys, and
        // yields a Hash (mirrors the non-dynamic `exec_hyper_method_call_op`).
        let hash_source = if matches!(target.view(), ValueView::Hash(..)) {
            Some(target.clone())
        } else {
            None
        };
        let hash_keys: Option<Vec<String>> = if let ValueView::Hash(map) = target.view() {
            Some(map.keys().cloned().collect())
        } else {
            None
        };
        let mut items = if let (Some(keys), ValueView::Hash(map)) = (&hash_keys, target.view()) {
            keys.iter()
                .map(|k| map.get(k).cloned().unwrap_or(Value::NIL))
                .collect()
        } else if matches!(target.view(), ValueView::Instance { .. })
            && let Some(list) = self.hyper_unary_object_list(&target)?
        {
            hyper_source_items(&list)
        } else {
            hyper_source_items(&target)
        };
        if !writes {
            super::vm_hyper_source::read_missing_elements(&mut items);
        }
        // A QuantHash target hypers over its *weights* (mirrors the non-dynamic
        // `exec_hyper_method_call_op`); see `QuantHashHyper`.
        let quant_kind = quanthash_hyper_kind(&target);
        let quant_elems = quant_kind.map(|kind| {
            let (elems, weights) = split_quanthash_items(kind, &items);
            items = weights;
            elems
        });
        let callable_is_nodal = self.callable_is_nodal(&name_val, &callable_name);
        let callee = HyperCallee {
            callable: &name_val,
            args: &args,
            modifier,
            writes,
            // The weights of a bag and native elements are no containers here.
            refuses_bare: writes
                && quant_kind.is_none()
                && !matches!(target.view(), ValueView::Array(data, _)
                    if data.native_storage_node().is_some()),
            bare_named,
        };
        let mut results = Vec::with_capacity(items.len());
        for item in &items {
            // A `>>.&callable` hyper descends to the leaves (deepmap) unless the
            // callable is nodal (`>>.&elems`), which takes each element whole.
            if callable_is_nodal {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "hypermethodcalldynamic",
                    "callable-nodal",
                );
                results.push(self.hyper_callable_leaf(&callee, item)?);
                continue;
            }
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "hypermethodcalldynamic",
                "callable-descend",
            );
            let r = self.hyper_sub_apply_recursive(&callee, item)?;
            push_hyper_result(&mut results, itemize_if_descended(item, r));
        }
        // Preserve the container type of the target for QuantHash types
        if let (Some(kind), Some(elems)) = (quant_kind, &quant_elems) {
            self.stack
                .push(rebuild_quanthash_hyper(kind, elems, &results));
            return Ok(());
        }
        // A Hash target reassembles into a Hash, pairing each key with its result.
        if let Some(keys) = hash_keys {
            let mut map = crate::value::user_key_map::with_capacity(keys.len());
            for (key, value) in keys.into_iter().zip(results) {
                map.insert(key, value);
            }
            let hash = self.hash_with_replaced_map(hash_source.as_ref(), map)?;
            self.stack.push(hash);
            return Ok(());
        }
        // A `Buf`/`Blob` keeps its type when every result is storable (#21517).
        if !callable_is_nodal
            && let ValueView::Instance { class_name, .. } = target.view()
            && crate::runtime::utils::is_buf_or_blob_class(class_name.as_str())
            && let Some(buf) = crate::value::value_buf::buf_from_hyper_results(class_name, &results)
        {
            self.stack.push(buf);
            return Ok(());
        }
        // Preserve the container type of the target: Array->Array, List->List
        let result = self.hyper_array_answer(&target, results, callable_is_nodal)?;
        self.stack.push(result);
        Ok(())
    }

    /// Checks the value that `»++` left in `cell`, an element of `container`,
    /// against the element type `of`. A refused one gives way to `old`.
    // Cost: O(1) for an untyped container; else one type check.
    fn settle_stepped_cell(
        &mut self,
        container: &Value,
        of: Option<&str>,
        cell: &Value,
        old: &Value,
    ) -> Result<(), RuntimeError> {
        let Some(of) =
            of.filter(|of| !crate::runtime::native_types::is_native_array_element_type(of))
        else {
            return Ok(());
        };
        let ValueView::ContainerRef(held) = cell.view() else {
            return Ok(());
        };
        let new = held.load();
        // (The elements of a nested list were checked against its own type.)
        if steps_in_place(&new) {
            return Ok(());
        }
        if !self.declared_type_accepts(of, &new)? {
            held.lock()
                .unwrap_or_else(|e| e.into_inner())
                .clone_from(old);
            return Err(self.element_refusal(Some(container), None, of, &new, false, None));
        }
        let new = self.coerced_element(of, new)?;
        held.lock()
            .unwrap_or_else(|e| e.into_inner())
            .clone_from(&new);
        Ok(())
    }

    /// Checks the elements that a hyper method changed against the element type
    /// of the container `target` they go back into, and converts those of a
    /// coercion type. `held` lists what the container holds now.
    ///
    /// Answers the refusal of the first element that has the wrong type. That
    /// element and the ones after it are then as `held`: the caller stores
    /// `items`, whose first elements were stepped, and dies.
    // Cost: O(1) for an untyped container; else O(n) and one type check per
    // changed element, n = elements.
    pub(crate) fn check_rewritten_elements<'v>(
        &mut self,
        target: &Value,
        held: impl Iterator<Item = &'v Value>,
        items: &mut [Value],
    ) -> Result<Option<RuntimeError>, RuntimeError> {
        let Some(ty) = self
            .bound_container_element_constraint(Some(target))
            .filter(|ty| !crate::runtime::native_types::is_native_array_element_type(ty))
        else {
            return Ok(None);
        };
        let held: Vec<&Value> = held.collect();
        for at in 0..items.len() {
            let item = &items[at];
            let kept = held
                .get(at)
                .is_some_and(|old| old.nanbox_bits() == item.nanbox_bits());
            if kept || item.is_container_ref() || item.is_nil() {
                continue;
            }
            if !self.declared_type_accepts(&ty, item)? {
                let refused = self.element_refusal(Some(target), None, &ty, item, false, None);
                for (item, old) in items.iter_mut().zip(&held).skip(at) {
                    item.clone_from(old);
                }
                return Ok(Some(refused));
            }
            items[at] = self.coerced_element(&ty, items[at].clone())?;
        }
        Ok(None)
    }

    /// `items` as the elements of an array whose element type is `of`: a
    /// native integer narrower than the value keeps its low bits. Any other
    /// type leaves them alone.
    // Cost: O(1) unless `of` is a native integer type, then O(n), n = elements.
    pub(crate) fn wrap_native_elements(
        of: Option<&str>,
        items: &mut [Value],
    ) -> Result<(), RuntimeError> {
        let Some(of) = of.filter(|of| crate::native_types::is_native_int_type(of)) else {
            return Ok(());
        };
        for item in items {
            *item = Self::wrap_native_int_by_constraint(of, item.deref_container())?;
        }
        Ok(())
    }

    /// [`Self::hyper_array_answer`] for the list `source` below the operand. A
    /// shaped array of several dimensions answers one list of its leaves.
    // Cost: as `hyper_array_answer`.
    pub(crate) fn hyper_nested_answer(
        &mut self,
        source: &Value,
        mut results: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if crate::value::shaped_array::shaped_array_has_rows(source) {
            results = results
                .iter()
                .flat_map(|row| row.as_list_items().unwrap_or_default().to_vec())
                .collect();
        }
        self.hyper_array_answer(source, results, false)
    }

    /// The list of `results` a hyper over `target` answers: an Array for an
    /// Array, a List for a List, a shaped array or a `nodal` call. An
    /// `Array[T]` or a native array gives one of its own type when that can
    /// hold every result, and a List otherwise.
    // Cost: O(1) for an untyped target; else O(n) type checks, n = results.
    pub(crate) fn hyper_array_answer(
        &mut self,
        target: &Value,
        mut results: Vec<Value>,
        nodal: bool,
    ) -> Result<Value, RuntimeError> {
        if let ValueView::Array(source, kind) = target.view()
            && kind.is_real_array()
            && !nodal
            && !crate::value::shaped_array::is_shaped_array(target)
            // A native array has no element for a missing value.
            && !source.value_type.as_deref().is_some_and(crate::native_types::is_native_array_element_type)
        {
            for result in results.iter_mut().filter(|result| result.is_nil()) {
                *result = vacant_element(source.value_type.as_deref());
            }
        }
        let mut data = crate::value::ArrayData::new(results);
        let kind = match target.view() {
            ValueView::Array(source, kind)
                if kind.is_real_array()
                    && !nodal
                    && !crate::value::shaped_array::is_shaped_array(target) =>
            {
                match source.value_type.as_deref() {
                    Some(of) => {
                        let mut fits = true;
                        for result in data.iter() {
                            fits = fits
                                && self.declared_type_accepts(of, &result.deref_container())?;
                        }
                        if fits {
                            if crate::native_types::is_native_int_type(of) {
                                let mut wrapped = data.to_vec();
                                Self::wrap_native_elements(Some(of), &mut wrapped)?;
                                data = crate::value::ArrayData::new(wrapped);
                            }
                            data.value_type = source.value_type.clone();
                            data.declared_type = source.declared_type.clone();
                            ArrayKind::Array
                        } else {
                            ArrayKind::List
                        }
                    }
                    None => ArrayKind::Array,
                }
            }
            _ => ArrayKind::List,
        };
        Ok(Value::array_with_kind(crate::gc::Gc::new(data), kind))
    }
}

/// The container a hyper walks, with any itemization stripped.
///
/// Itemization is a property of the container a value *sits in*, not of the
/// thing `>>` is walking, so Rakudo hypers straight through it: `$g>>.Str`
/// on `my $g = ${a => 1, b => 2}` is a Hash of stringified values, exactly
/// as `%h>>.Str` is. mutsu itemizes a non-Array container by wrapping it in
/// a `Scalar` (`Value::item`), which no container gate below matches — the
/// Hash-keys gate missed, the QuantHash arms missed, and the target fell
/// through to the generic element path, where an itemized value is a single
/// element. So the whole hash was stringified and wrapped in a one-element
/// list.
///
/// The itemized-*list* twin needs nothing here: an itemized Array carries a
/// kind flag rather than a wrapper, and `hyper_source_items` already asks for
/// its own elements. Per-element itemization is likewise untouched —
/// `itemize_if_descended` restores it on each result.
/// Returns the unwrapped container and whether it *was* itemized, which a
/// mutating hyper needs to restore when it writes the result back to a
/// scalar-held target (`$q>>++` leaves `$q` itemized).
///
/// A `Match` is the list of its positional captures (`$/».Str`).
fn hyper_target(target: Value) -> (Value, bool) {
    if target.is_match_instance() {
        return (target.match_list_view(), false);
    }
    // The container of a hash's element (`$pair.value`) holds the item.
    let target = if crate::vm::vm_value_binding::cell_holds_item(&target) {
        target.deref_container()
    } else {
        target
    };
    let was_itemized = matches!(target.view(), ValueView::Scalar(..));
    let target = target.into_descalarized();
    if was_itemized && target.is_match_instance() {
        return (target.match_list_view(), true);
    }
    (target, was_itemized)
}

/// The elements an `Iterable` instance's `iterator` produced, as a List.
// Cost: O(n), n = elements.
pub(super) fn iterable_instance_list(elems: Vec<Value>) -> Value {
    Value::array_with_kind(
        crate::gc::Gc::new(crate::value::ArrayData::new(elems)),
        crate::value::ArrayKind::List,
    )
}

impl crate::runtime::type_state::TypeState {
    /// Whether a dynamic hyper call's name operand is a Callable (`>>.&f`,
    /// `>>.$code`, a `CALL-ME` instance) rather than a method name, and the
    /// callable's name when it is (empty for an anonymous one).
    fn hyper_dynamic_callable_name(&mut self, name_val: &Value) -> Option<String> {
        method_value_callable_name(name_val).or_else(|| {
            // An instance that provides CALL-ME is callable even though it has
            // no Sub/Routine name to extract. Keep it on the callable hyper
            // path instead of stringifying the instance into a method name.
            let ValueView::Instance { class_name, .. } = name_val.view() else {
                return None;
            };
            let class_name = class_name.resolve();
            self.class_has_method(&class_name, "CALL-ME")
                .then(String::new)
        })
    }
}

/// Whether an element of `target` that is not a cell has no container: a List,
/// a Range or a Seq holds bare values, an Array does not.
// Cost: O(1).
fn holds_bare_elements(target: &Value) -> bool {
    match target.view() {
        ValueView::Array(_, kind) => matches!(kind, ArrayKind::List | ArrayKind::ItemList),
        ValueView::Seq(_) | ValueView::Slip(_) => true,
        _ => target.is_range(),
    }
}

/// Whether a hyper over `value` runs on the value itself: a plain scalar value
/// or a type object.
// Cost: O(1).
fn is_single_item(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
            | ValueView::Nil
            | ValueView::Package(_)
    )
}

/// Whether `>>++` descends into `item` through its elements' own containers: a
/// nested List, Seq, Array or Hash, but not one with native or
/// multi-dimensional storage, whose elements have no cells to hand out.
// Cost: O(1).
fn steps_in_place(item: &Value) -> bool {
    match item.view() {
        ValueView::Array(_, ArrayKind::List | ArrayKind::ItemList)
        | ValueView::Seq(_)
        | ValueView::Slip(_)
        | ValueView::Hash(_) => true,
        ValueView::Instance { .. } => Interpreter::hyper_container_object(item).is_some(),
        ValueView::Array(..) => Interpreter::promotable_array_len(item).is_some(),
        // Its elements are values, which the step refuses.
        _ => is_nested_range(item),
    }
}

/// Whether the hyper method call `name` hands each element over whole, so that
/// its answer is a List whatever the operand is.
// Cost: O(1) amortized.
fn hyper_name_is_nodal(name: MethodName<'_>) -> bool {
    let raw = name.raw.strip_prefix("__mutsu_cells:").unwrap_or(name.raw);
    matches!(
        raw,
        "AT-POS" | "AT-KEY" | "postcircumfix:<[ ]>" | "postcircumfix:<{ }>" | "__mutsu_hyper_zen"
    ) || is_nodal_list_method(crate::qualified::last_segment(Symbol::intern(raw)).as_str())
}
