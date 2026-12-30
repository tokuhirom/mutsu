//! In-place writes to a receiver's `@` attribute from a compiled body
//! (ADR-22739 S3): `@!a.push($v)` and `@!a = []`, as the
//! numerical-integration rule's step collects its values.
//!
//! The checks are the lean local push's (`vm_data_push_lean`): no thread
//! clone, atomic lane, second mutator thread or shared-vars lane; an
//! ordinary `Array` node with no role composed in, native backing, default,
//! shape, row view or bound slice; a plain value, which a typed array
//! (`has Field @.fields`) accepts (`spec_push_type_ok`). The
//! node is the attribute's own (the frame's `@!a` is that node too), so the
//! write is what the frame's `ArrayPush` / list assignment makes. Anything
//! else leaves the op to the frame.

use super::vm_spec_body::SOp;
use super::vm_spec_exec::{SpecRun, SpecStack};
use super::vm_spec_run::SpecStores;
use super::*;
use crate::value::container_lane::LaneGuard;

/// Whether the argument sources at constant `idx` of `code` spread nothing
/// (no `|EXPR`) and name no attribute or other twigilled variable: a callee
/// that binds such sources only names its aggregate parameters' containers
/// after them (`finish_light_aggregate_binds`), which a container a `my`
/// declaration stamped already carries. `false` when there is no decode.
// Cost: O(a), a = arguments; the decode is memoized per constant.
fn arg_sources_plain_locals(code: &CompiledCode, idx: u32) -> bool {
    super::vm_call_helpers::decoded_arg_sources(code, idx).is_some_and(|decode| {
        !decode.has_slip
            && decode.names.iter().flatten().all(|name| {
                let mut chars = name.chars();
                matches!(chars.next(), Some('$' | '@' | '%'))
                    && chars.next().is_some_and(|c| c.is_alphabetic() || c == '_')
            })
    })
}

impl Interpreter {
    /// Run `AttrPush` / `AttrClear`; `None`, with nothing changed, when a
    /// check fails. Both are effects: buffered stores are committed first.
    // Cost: O(1) amortized for a push; O(n) for a clear, n = elements dropped.
    pub(super) fn spec_attr_array_op(
        &mut self,
        run: &SpecRun<'_>,
        op: SOp,
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<()> {
        let (idx, push, keep) = match op {
            SOp::AttrPush(idx) => (idx, true, false),
            SOp::AttrPushValue(idx) => (idx, true, true),
            SOp::AttrClear(idx) => (idx, false, false),
            _ => return None,
        };
        if self.attr_container_may_be_shared() {
            return None;
        }
        if push {
            let v = stack.peek(0)?;
            if !(crate::vm::vm_var_assign_element_lean::lean_store_value_is_plain(v)
                || super::vm_data_push_lean::lean_push_value_is_plain_instance(v))
            {
                return None;
            }
        }
        let array = self.spec_attr_read(run, idx as usize)?;
        // Other threads stay out of the node while it is looked at, and again
        // for the write: committing the stores in between takes other locks.
        let node = crate::value::container_lock::container_node_addr(&array)?;
        let look = LaneGuard::node(node)?;
        let items = match array.view() {
            ValueView::Array(items, crate::value::ArrayKind::Array)
                if !items.composition.is_composed()
                    && (!items.has_type_meta() || push)
                    && !items.has_native_backing()
                    && items.default.is_none()
                    && items.shape.is_none()
                    && !items.row_view
                    && !items.bound_slice =>
            {
                items.clone()
            }
            _ => return None,
        };
        if push
            && items.has_type_meta()
            && !self.spec_push_type_ok(run, idx as usize, &items, stack.peek(0)?)
        {
            return None;
        }
        drop(look);
        if push && self.native_lever_a_user_override_sym(&array, crate::sym!("push")) {
            return None;
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        // Available as it was above: this thread took no other guard since.
        let guard = LaneGuard::node(node);
        debug_assert!(guard.is_some(), "the node's guard was available above");
        // SAFETY: audited aliased in-place container write (see
        // `value::aliased_mut`), as `try_lean_local_array_push` makes it. No
        // borrow into this node is live across the write: `items` is a `Gc`
        // handle, the view it came from is dropped, and `guard` excludes
        // every other thread from the node.
        let data: &mut crate::value::ArrayData = unsafe { crate::value::gc_contents_mut(&items) };
        if push {
            let v = stack.pop()?;
            data.push(Self::itemize_value(v));
            if keep {
                stack.push(array)?;
            }
        } else {
            data.truncate(0);
        }
        Some(())
    }

    /// Run `AttrTake`: the last (or `first`) element of the Array on top of
    /// `stack`, the attribute's own, removed and left in its place. `None`,
    /// with nothing changed, for an empty Array, an element that is a
    /// container or a list, or when a check of `spec_attr_array_op` fails.
    // Cost: O(1) for the last element; O(n) for the first, n = elements.
    pub(super) fn spec_attr_take(
        &mut self,
        run: &SpecRun<'_>,
        (idx, first): (u32, bool),
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<()> {
        // (A store the body still holds back is of another Array.)
        if self.attr_container_may_be_shared() || stores.get(idx).is_some() {
            return None;
        }
        let array = stack.peek(0)?.clone();
        let node = crate::value::container_lock::container_node_addr(&array)?;
        let look = LaneGuard::node(node)?;
        let items = match array.view() {
            ValueView::Array(items, crate::value::ArrayKind::Array)
                if !items.composition.is_composed()
                    && !items.has_native_backing()
                    && items.default.is_none()
                    && items.shape.is_none()
                    && !items.row_view
                    && !items.bound_slice =>
            {
                items.clone()
            }
            _ => return None,
        };
        let taken = if first { items.first() } else { items.last() }?;
        if !(crate::vm::vm_var_assign_element_lean::lean_store_value_is_plain(taken)
            || super::vm_data_push_lean::lean_push_value_is_plain_instance(taken))
        {
            return None;
        }
        drop(look);
        let name = if first {
            crate::sym!("shift")
        } else {
            crate::sym!("pop")
        };
        if self.types.wrap_chains_may_reach(&array)
            || self.native_lever_a_user_override_sym(&array, name)
        {
            return None;
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        let guard = LaneGuard::node(node);
        debug_assert!(guard.is_some(), "the node's guard was available above");
        // SAFETY: as in `spec_attr_array_op`: no borrow into the node is live
        // across the write, and `guard` excludes every other thread from it.
        let data: &mut crate::value::ArrayData = unsafe { crate::value::gc_contents_mut(&items) };
        let taken = if first && !data.is_empty() {
            data.remove(0)
        } else {
            data.pop()?
        };
        stack.set_top(taken)
    }

    /// Whether the typed Array `items` of the receiver's attribute behind
    /// local slot `idx` takes `v` as it is: a plain nominal element type
    /// (`Field`, `CSV::Field`, `Str`) that `v` matches. A native element
    /// type, an object hash's key type, a subset, a coercion and a value of
    /// another type are the frame's, which wraps, coerces or reports.
    // Cost: O(n) for an object of the element type itself, n = bytes of the
    // type's name; else as `attr_elem_type_matches`.
    fn spec_push_type_ok(
        &mut self,
        run: &SpecRun<'_>,
        idx: usize,
        items: &crate::gc::Gc<crate::value::ArrayData>,
        v: &Value,
    ) -> bool {
        let (Some(constraint), None, None) =
            (&items.value_type, &items.key_type, &items.declared_type)
        else {
            return false;
        };
        if v.plain_instance_class()
            .is_some_and(|class| class.as_str() == constraint)
        {
            return true;
        }
        if !constraint.starts_with(|c: char| c.is_ascii_uppercase())
            || constraint.contains(['(', '[', '{', ' '])
            || self
                .types
                .registry()
                .subsets
                .contains_key(constraint.as_str())
        {
            return false;
        }
        let class = run.receiver.plain_instance_class();
        let Some((attr, ..)) = run.body.local_attr_key(idx) else {
            return false;
        };
        let mut memo = Default::default();
        matches!(
            self.attr_elem_type_matches(class, attr.as_str(), constraint, v, &mut memo),
            Ok(true)
        )
    }

    /// The lean frame of `plan` may read the sources of the arguments of
    /// the call at body op `at` (its aggregate parameters name their
    /// containers after them) but nothing else: no container parameter, and
    /// sources that are plain variables (`arg_sources_plain_locals`). The
    /// body passes no sources; a `my @x` container is already named. A
    /// call whose arguments name no source at all binds as the frame's. So
    /// does a full frame whose parameters bind values (`binds_values_only`).
    // Cost: O(a), a = arguments.
    pub(super) fn spec_arg_sources_ok(
        &self,
        body: &CompiledCode,
        at: u16,
        plan: &super::vm_method_call_plan::MethodCallPlan,
    ) -> bool {
        let idx = match body.ops.get(usize::from(at)) {
            Some(
                OpCode::CallMethodMut {
                    arg_sources_idx: Some(idx),
                    ..
                }
                | OpCode::CallMethod {
                    arg_sources_idx: Some(idx),
                    ..
                },
            ) => *idx,
            // No argument names a source: the frame's call passes none
            // either.
            Some(OpCode::CallMethodMut { .. } | OpCode::CallMethod { .. }) => {
                return plan.lean || plan.lean_but_slurpy || binds_values_only(&plan.def);
            }
            _ => return false,
        };
        (plan.lean || plan.lean_but_slurpy || binds_values_only(&plan.def))
            && !plan.container_params
            && arg_sources_plain_locals(body, idx)
    }

    /// The fresh Array `my @x = v` stores in the body's `my` `k`, as the
    /// declaration lane (`exec_set_local_decl_array_fast`) and the general
    /// store make it: one item for a plain scalar, the elements of a plain
    /// `Array`/`List` of plain scalars or rows, stamped with the variable's name.
    /// `None` for any other value, or when the lane's dynamic checks fail.
    // Cost: O(n), n = elements.
    pub(super) fn spec_array_decl(&self, run: &SpecRun<'_>, k: u8, v: &Value) -> Option<Value> {
        let name = self.spec_array_decl_name(run, k)?;
        let plain = |e: &Value| e.is_inert_scalar_store_payload() && !e.is_nil();
        let items = match v.view() {
            ValueView::Array(
                gc,
                crate::value::ArrayKind::Array | crate::value::ArrayKind::List,
            ) => {
                // Another thread may restructure the source meanwhile.
                let source = super::vm_list_assign_contents::private_source(&gc);
                if source.iter().all(plain) {
                    source.iter().cloned().collect()
                } else {
                    // Rows (`my @r = @rows`) are kept as they are.
                    let contents = super::vm_spec_exec_array_decl::plain_list_contents(v, None)?;
                    contents.as_list_items()?.to_vec()
                }
            }
            _ if plain(v) => vec![v.clone()],
            _ => return None,
        };
        let mut array = Value::real_array(items);
        array.stamp_descriptor_name(name);
        Some(array)
    }

    /// The name of the body's `my @` `k`, when its declaration's dynamic
    /// checks (the declaration lane's) pass.
    // Cost: O(1).
    pub(super) fn spec_array_decl_name<'c>(&self, run: &SpecRun<'c>, k: u8) -> Option<&'c str> {
        let slot = *run.spec.local_slots.get(usize::from(k))? as usize;
        let body = run.body;
        let name = body.locals.get(slot)?;
        let sym = body.locals_sym.get(slot).copied()?;
        // `env_free_array_decl_slot`'s checks but the frame's own: this
        // declaration has no frame.
        let bits = run.body.env_free_decl_static(slot);
        if bits & (crate::opcode::ENV_FREE_DECL_ARRAY | crate::opcode::ENV_FREE_DECL_CELLED) == 0
            || !self.env_free_name_checks(
                run.body,
                name,
                slot,
                (bits & crate::opcode::ENV_FREE_DECL_LEAN_TERM != 0, false),
            )
            || (crate::symbol::maybe_env_key(sym)
                && if bits & crate::opcode::ENV_FREE_DECL_ARRAY_SYNCED != 0 {
                    self.env()
                        .get_for(name, Some(sym))
                        .is_some_and(Value::is_container_ref)
                } else {
                    self.env().contains_key_sym(sym)
                })
        {
            return None;
        }
        Some(name)
    }
}

/// Whether every parameter of `def` binds the value it gets, whatever variable
/// that came from: positional, with no trait (`is rw`, `is raw`, `is copy`),
/// slurpy, capture, sigilless name, sub-signature or `where`. A full frame of
/// such a method (one that declares a `sub`, say) needs no argument sources.
// Cost: O(p), p = parameters.
fn binds_values_only(def: &crate::runtime::MethodDef) -> bool {
    !def.has_container_params()
        && def.param_defs.iter().all(|pd| {
            pd.is_invocant
                || (pd.slurpy && pd.name == "%_")
                || (!pd.named
                    && !pd.slurpy
                    && !pd.double_slurpy
                    && !pd.sigilless
                    && pd.traits.is_empty()
                    && pd.sub_signature.is_none()
                    && pd.where_constraint.is_none()
                    && !pd.name.starts_with(['|', '&', '%']))
        })
}
