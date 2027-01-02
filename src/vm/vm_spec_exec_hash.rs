//! The ops of a method body that copies its named arguments into a hash and
//! fills it in place (ADR-22989 N0), as Math::NIntegrate's `transform`
//! family spells it (`vm_spec_body_hash`): `is copy` and aliased named
//! parameters, `my %r = :@p, :$j`, `%r<p>[$i] = e`, `%r<j> = e`,
//! `%h.values.flat(:hammer).any ~~ T` and the arguments of `@code[$i](...)`.

use super::vm_spec_exec::{SpecRun, SpecStack};
use super::vm_spec_run::SpecStores;
use super::*;
use crate::value::container_lane::LaneGuard;
use crate::value::container_lock::container_node_addr;

impl Interpreter {
    /// The value parameter `idx` (`spec_seed_ok`) binds, as the frame's own fast binder
    /// binds it (`bind_named_param_fast`): a fresh copy for `is copy`.
    /// `None` when that value sits in a container only a frame can alias.
    // Cost: O(a) plus O(n) for an `@` copy, a = arguments, n = elements.
    pub(super) fn spec_seed_param(&mut self, run: &SpecRun<'_>, idx: usize) -> Option<Value> {
        let def = run.target.def;
        let pd = def.param_defs.get(idx)?;
        if !pd.named {
            let inv = usize::from(def.param_defs.iter().any(|pd| pd.is_invocant));
            // A named argument written before it shifts it (`SOp::Param`).
            let upto = run.args.get(..=idx.checked_sub(inv)?)?;
            if upto.iter().any(Value::is_string_pair_value) {
                return None;
            }
            let arg = upto.last()?;
            return super::vm_light_aggregate_params::copied_array_arg_admitted(arg)
                .then(|| super::vm_light_aggregate_params::copied_array_value(arg.clone()));
        }
        let (v, outcome) =
            self.bind_named_param_fast(run.target.owner, def, idx, pd, run.args, None);
        if !matches!(outcome, super::vm_named_param_bind::NamedParamBind::Plain)
            || v.is_varref()
            || v.is_proxy_value()
            || v.is_container_ref()
        {
            return None;
        }
        Some(v)
    }

    /// The value `$p = v` puts into `is copy` parameter `idx`: a plain value
    /// or object its type admits. `None` for any other, `Nil` included (it
    /// resets the parameter to its default).
    // Cost: O(1).
    pub(super) fn spec_seed_store(
        &self,
        run: &SpecRun<'_>,
        idx: usize,
        v: &Value,
    ) -> Option<Value> {
        let v = v.deref_container();
        let plain = v.is_inert_scalar_store_payload() || v.plain_instance_class().is_some();
        (plain
            && !v.is_nil()
            && run
                .target
                .def
                .named_fast(idx)
                .is_none_or(|plan| plan.accepts(&v)))
        .then_some(v)
    }

    /// `@x = |src` into the run's own Array `target`: the elements of a plain
    /// List or Array, none of which the slip or the store would change.
    // Cost: O(n), n = elements.
    pub(super) fn spec_slip_refill(&self, target: &Value, src: &Value) -> Option<()> {
        let old = super::vm_array_reassign_lane::plain_array_node(target)?;
        let src = src.deref_container();
        let ValueView::Array(new, _) = src.view() else {
            return None;
        };
        let same = crate::gc::Gc::ptr_eq(&new, &old);
        let new = super::vm_list_assign_contents::private_source(&new);
        if new.is_lazy()
            || new.composition.is_composed()
            || !new
                .iter()
                .all(|v| v.is_inert_scalar_store_payload() && !v.is_nil())
            || !super::vm_list_assign_contents::list_assign_plain(&new, Some(&old))
        {
            return None;
        }
        if !same {
            drop(crate::vm::vm_var_assign_ops::array_inplace_reassign(
                &old,
                &new,
                crate::value::ArrayKind::Array,
            ));
        }
        Some(())
    }

    /// A call of the values chain at body op `at` (`values_chain`) through
    /// the collection lanes the frame's call asks first. `None`, with the
    /// receiver on the stack as the frame expects it, when they decline.
    // Cost: as the lane's (`try_collection_call_lane`).
    pub(super) fn spec_values_chain(
        &mut self,
        body: &CompiledCode,
        stack: &mut SpecStack,
        (at, arity): (u16, u8),
    ) -> Option<Result<(), RuntimeError>> {
        let (OpCode::CallMethod { name_idx, .. } | OpCode::CallMethodMut { name_idx, .. }) =
            body.ops.get(usize::from(at))?
        else {
            return None;
        };
        let n = usize::from(arity);
        let name = super::vm_call_method_ops::MethodName::from_const(body, *name_idx, false);
        let base = self.stack.len();
        self.stack.extend(stack.top(n + 1)?.iter().cloned());
        let r = self.try_collection_call_lane(body, name, u32::from(arity), None, false, None);
        let Some(r) = r else {
            // The lane may have consumed the Seq before it declined.
            let receiver = self.stack.get(base).cloned();
            self.stack.truncate(base);
            if n == 0
                && let Some(v) = receiver
            {
                stack.set_top(v)?;
            }
            return None;
        };
        self.stack.truncate(base);
        Some(match r {
            Ok(v) => {
                stack.truncate(stack.len.checked_sub(n + 1)?);
                stack.push(v)?;
                Ok(())
            }
            Err(e) => Err(e),
        })
    }

    /// Whether the code value `callee` binds no positional argument to its
    /// caller's container, neither by a parameter nor as a bare block's topic.
    // Cost: O(p), p = the callee's parameters.
    pub(super) fn spec_takes_plain_args(callee: &Value) -> Option<()> {
        let ValueView::Sub(sub) = callee.view() else {
            return None;
        };
        let raw = sub.param_defs.iter().any(|pd| {
            !pd.named && (pd.sigilless || pd.traits.iter().any(|t| t == "rw" || t == "raw"))
        });
        // (A block that reads `@_` takes values, but only its body tells.)
        let topic = sub.is_bare_block
            && sub.param_defs.is_empty()
            && !sub.params.iter().any(|p| p != "_" && !p.starts_with(':'));
        (!raw && !topic).then_some(())
    }

    /// `@a[$i]` as argument of the code value `offset` arguments below it:
    /// the element itself, since none of that callee's parameters binds its
    /// caller's container.
    // Cost: O(p), p = the callee's parameters.
    pub(super) fn spec_index_arg_code(&self, stack: &mut SpecStack, offset: u8) -> Option<()> {
        Self::spec_takes_plain_args(stack.peek(usize::from(offset) + 2)?)?;
        let v = self.spec_index(stack.peek(1)?, stack.peek(0)?, true)?;
        stack.pop()?;
        stack.set_top(v)
    }

    /// `k => v` of a hash declaration's list, or as a body's value: the Pair of
    /// a string or `Int` key and a plain value, a plain Array or a
    /// container.
    // Cost: O(c), c = the chain's import sets.
    pub(super) fn spec_list_pair(
        &self,
        body: &CompiledCode,
        stack: &mut SpecStack,
        import: (u32, u32),
    ) -> Option<()> {
        self.spec_no_infix_import(body, import)?;
        let [left, right] = stack.top(2)? else {
            return None;
        };
        // (A container is an `AttrCell`'s.)
        let plain = (right.is_inert_scalar_store_payload()
            || right.is_container_ref()
            || right.is_inert_instance_store_payload()
            || matches!(right.view(), ValueView::Array(items, ArrayKind::Array)
                if !items.is_lazy()))
            && !right.is_nil();
        if !plain || !matches!(left.view(), ValueView::Str(_) | ValueView::Int(_)) {
            return None;
        }
        let right = stack.pop()?;
        let left = stack.pop()?;
        stack.push(Value::value_pair(left, right))
    }

    /// `my %h = k => v, ...` of the `n` Pairs on the stack into the body's
    /// `my` `k`.
    // Cost: O(n).
    pub(super) fn spec_hash_decl_list(
        &self,
        run: &SpecRun<'_>,
        stack: &mut SpecStack,
        (k, n): (u8, u8),
    ) -> Option<Value> {
        let pairs = stack.top(usize::from(n))?.to_vec();
        let hash = self.spec_hash_of_pairs(run, k, pairs)?;
        stack.truncate(stack.len.checked_sub(usize::from(n))?);
        Some(hash)
    }

    /// The Hash of `pairs`, which `spec_list_pair` made, for the body's `my`
    /// `k`.
    // Cost: O(n), n = `pairs`.
    pub(super) fn spec_hash_of_pairs(
        &self,
        run: &SpecRun<'_>,
        k: u8,
        mut pairs: Vec<Value>,
    ) -> Option<Value> {
        let name = self.spec_hash_decl_name(run, k)?;
        // A Hash keeps the text of a key.
        for pair in &mut pairs {
            let text = match pair.view() {
                ValueView::ValuePair(key, value) => key
                    .as_int()
                    .map(|i| Value::value_pair(Value::str(i.to_string()), value.clone())),
                _ => return None,
            };
            if let Some(text) = text {
                *pair = text;
            }
        }
        let mut hash = crate::runtime::utils::coerce_to_hash(Value::array(pairs));
        hash.stamp_descriptor_name(name);
        Some(hash)
    }

    /// Whether an element store may write a node in place: the lean lanes'
    /// program-wide conditions (`lean_store_preamble`). A store into an array
    /// also asks about a user `[ ]` ([`Self::spec_store_elem`]).
    // Cost: O(1).
    pub(super) fn spec_element_store_ok(&self) -> bool {
        !(self.attr_container_may_be_shared() || self.user_subscript_routine_may_answer(false))
    }

    /// `%h{key} = v` (key, value on the stack) into the body's own hash,
    /// leaving the stored value.
    // Cost: O(1) expected, plus O(k) to copy a new key, k = key bytes.
    pub(super) fn spec_hash_store(&self, stack: &mut SpecStack, hash: &Value) -> Option<()> {
        let [key, val] = stack.top(2)? else {
            return None;
        };
        if !self.spec_element_store_ok() || !storable(val) {
            return None;
        }
        let result = self.spec_store_hash_entry(hash, key, val.clone())?;
        stack.pop()?;
        stack.set_top(result)
    }

    /// Store `val` at `key` of the ordinary untyped Hash `hash` and answer
    /// the stored value. The caller has asked `spec_element_store_ok` and
    /// [`storable`].
    // Cost: O(1) expected, plus O(k) to copy a new key, k = key bytes.
    pub(super) fn spec_store_hash_entry(
        &self,
        hash: &Value,
        key: &Value,
        val: Value,
    ) -> Option<Value> {
        let node = container_node_addr(hash)?;
        if super::vm_var_assign_element_lean::stores_itself(&val, node) {
            return None;
        }
        let guard = LaneGuard::node(node)?;
        let map = plain_hash_node(hash)?;
        super::vm_decimal_key::with_plain_key_text(key, |key| {
            let present = match map.map.get(key) {
                Some(e) if is_cell(e) => return None,
                e => e.is_some(),
            };
            super::vm_var_assign_element_lean::lean_hash_commit(
                guard,
                &map,
                present,
                key,
                None,
                val.clone(),
            )
            .into()
        })
    }

    /// `%h{key}[$i] = v` (value, index, key on the stack) into an existing
    /// element of the Array that the body's own hash holds, leaving the
    /// stored value. The Array may be the caller's, so this is an effect:
    /// buffered stores are committed first.
    // Cost: O(1) expected.
    pub(super) fn spec_hash_row_store(
        &mut self,
        run: &SpecRun<'_>,
        stack: &mut SpecStack,
        hash: &Value,
        (stores, effected): (&mut SpecStores, &mut bool),
    ) -> Option<()> {
        let [val, index, key] = stack.top(3)? else {
            return None;
        };
        if !self.spec_element_store_ok() || !storable(val) {
            return None;
        }
        let i = usize::try_from(index.as_int()?).ok()?;
        let val = Self::itemize_value(val.clone());
        let guard = LaneGuard::node(container_node_addr(hash)?)?;
        let map = plain_hash_node(hash)?;
        let row = {
            let key = key.view();
            let ValueView::Str(key) = &key else {
                return None;
            };
            map.map.get(key.as_str())?.clone()
        };
        drop(guard);
        self.spec_store_elem(run, &row, (i, val.clone()), (stores, effected))?;
        stack.pop()?;
        stack.pop()?;
        stack.set_top(val)
    }

    /// `%!h{key} = v` (key, value on the stack) into the receiver's own `%`
    /// attribute behind local slot `idx`, leaving the stored value: an
    /// effect, made after the buffered stores.
    // Cost: O(1) expected, plus O(k) to copy a new key, k = key bytes.
    pub(super) fn spec_attr_hash_store(
        &mut self,
        run: &SpecRun<'_>,
        idx: u32,
        stack: &mut SpecStack,
        (stores, effected): (&mut SpecStores, &mut bool),
    ) -> Option<()> {
        // A store the frame has to make is left to it before anything is
        // committed.
        if !self.spec_element_store_ok() || !storable(stack.peek(0)?) {
            return None;
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        let hash = self.spec_attr_read(run, idx as usize)?;
        self.spec_hash_store(stack, &hash)
    }

    /// `@!a[$i] = v` (index, value on the stack) into an existing element of
    /// the receiver's own `@` attribute behind local slot `idx`, leaving the
    /// stored value: an effect, as [`Self::spec_hash_row_store`].
    // Cost: O(1) expected.
    pub(super) fn spec_attr_elem_store(
        &mut self,
        run: &SpecRun<'_>,
        idx: u32,
        stack: &mut SpecStack,
        ends: (&mut SpecStores, &mut bool),
    ) -> Option<()> {
        let (i, val) = self.spec_elem_store_operands(stack)?;
        let row = self.spec_attr_read(run, idx as usize)?;
        self.spec_store_elem(run, &row, (i, val.clone()), ends)?;
        stack.pop()?;
        stack.set_top(val)
    }

    /// The index and the value to store of an element store with both on top
    /// of `stack`, where they stay.
    // Cost: O(1).
    pub(super) fn spec_elem_store_operands(&self, stack: &SpecStack) -> Option<(usize, Value)> {
        let [index, val] = stack.top(2)? else {
            return None;
        };
        if !self.spec_element_store_ok() || !storable(val) {
            return None;
        }
        let i = usize::try_from(index.as_int()?).ok()?;
        Some((i, Self::itemize_value(val.clone())))
    }

    /// Store `val` in place at the existing element `i` of the ordinary
    /// untyped Array `row`, after committing the body's buffered stores. The
    /// caller has asked `spec_element_store_ok`.
    // Cost: O(1) beyond the commit.
    pub(super) fn spec_store_elem(
        &mut self,
        run: &SpecRun<'_>,
        row: &Value,
        (i, val): (usize, Value),
        (stores, effected): (&mut SpecStores, &mut bool),
    ) -> Option<()> {
        if self.user_subscript_routine_may_answer(true)
            && self.plain_list_skips_user_subscript(row) != Some(true)
        {
            return None;
        }
        // Other threads stay out of the node while it is looked at, and again
        // for the write: committing the stores in between takes other locks.
        let node = container_node_addr(row)?;
        if super::vm_var_assign_element_lean::stores_itself(&val, node) {
            return None;
        }
        let look = LaneGuard::node(node)?;
        let items = match row.view() {
            ValueView::Array(items, ArrayKind::Array | ArrayKind::ItemArray)
                if !items.composition.is_composed()
                    && !items.has_type_meta()
                    && !items.has_native_backing()
                    && items.default.is_none()
                    && items.shape.is_none()
                    && !items.is_lazy()
                    && !items.row_view
                    && !items.bound_slice =>
            {
                items.clone()
            }
            _ => return None,
        };
        if items.items().get(i).is_none_or(is_cell) {
            return None;
        }
        drop(look);
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        // Available as it was above: this thread took no other guard since.
        let guard = LaneGuard::node(node);
        debug_assert!(guard.is_some(), "the node's guard was available above");
        // SAFETY: audited aliased in-place container write (see
        // `value::aliased_mut`), as `try_fast_nested_element_assign` makes
        // it. No borrow into this node is live across the write: `items` is a
        // `Gc` handle, the views it came from are dropped, and `guard`
        // excludes every other thread from the node.
        let data: &mut crate::value::ArrayData = unsafe { crate::value::gc_contents_mut(&items) };
        // The value the store replaces is released after the guard.
        let displaced = data.items().get(i).cloned();
        // In range, so nothing is resized (`autoviv_resize_tracking` then
        // only settles a tracked hole), unless another thread has shortened
        // the array since the look: the store then grows it back.
        Self::autoviv_resize_tracking(data, i, Self::native_fill_for_constraint(None)).ok()?;
        data.assign_elem_through_raw(i, val);
        drop(guard);
        drop(displaced);
        Some(())
    }
}

/// An element the store must write through, or that only a frame resolves.
// Cost: O(1).
fn is_cell(e: &Value) -> bool {
    matches!(
        e.view(),
        ValueView::ContainerRef(_)
            | ValueView::Scalar(_)
            | ValueView::Proxy { .. }
            | ValueView::VarRef { .. }
            | ValueView::HashEntryRef { .. }
            | ValueView::Pair(..)
    )
}

/// A value an element store keeps as it is.
// Cost: O(1).
pub(super) fn storable(v: &Value) -> bool {
    use super::vm_var_assign_element_lean as lean;
    lean::lean_store_value_is_plain(v)
        || lean::lean_store_value_is_object(v)
        || lean::lean_store_value_is_aggregate(v)
}

/// The node of an ordinary untyped Hash.
// Cost: O(1).
pub(super) fn plain_hash_node(v: &Value) -> Option<crate::gc::Gc<crate::value::HashData>> {
    match v.view() {
        ValueView::Hash(map)
            if !map.composition.is_composed()
                && !map.has_type_meta()
                && !map.has_typed_keys()
                && map.default.is_none()
                && !map.bare_values
                && !map.storage_cells
                && !map.pseudo_stash_6e =>
        {
            Some(map.clone())
        }
        _ => None,
    }
}
