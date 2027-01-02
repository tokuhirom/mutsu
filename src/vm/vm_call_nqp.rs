use super::*;
use crate::core_ext::NqpAttrCSiteNqpAttrExt;
use crate::core_ext::NqpAttrConvNqpAttrExt;
use crate::core_ext::NqpAttrSiteNqpAttrExt;

impl Interpreter {
    /// `OpCode::CallFunc` whose callee is an `nqp::` op.
    ///
    /// `nqp::` is a RESERVED namespace: no user routine can be declared there,
    /// so none of the machinery `exec_call_func_op` runs for an ordinary call
    /// — the increment/NativeCall/empty-proto gates, the light-call and OTF
    /// cache probes, `normalize_call_args_for_target`'s registry probes,
    /// `decode_arg_sources` — can ever change what the op table answers. The
    /// op table already sat at the end of that chain (it was reached only after
    /// every cache had missed); this entry, keyed on the callee symbol's
    /// memoized `flags::NQP_OP` bit, takes it first. The vendored `Test.rakumod`
    /// runs five `nqp::` ops per assertion (`nqp::time` twice, `nqp::join` /
    /// `nqp::split` twice each, `nqp::iseq_i`), and each paid ~4k instructions
    /// of call-dispatch overhead for a ~1k op
    /// (vendor-real-test-module-flip, #7554).
    ///
    /// The arguments are prepared exactly as the general path prepared them
    /// before it reached the op table, so the ops see the same values:
    ///
    /// * `|EXPR` positions spread (`spread_call_args_by_syntax`);
    /// * a `VarRef` capture unwraps to its value — the general path did this
    ///   through `normalize_call_args_for_target`, whose registry probes all
    ///   miss for an unregistered name, so it always chose the plain arguments
    ///   (`nqp::eqaddr(Int, Int)` depends on it);
    /// * the synthetic callsite-line marker is stripped and recorded;
    /// * `Proxy` arguments are FETCHed (`nqp::` is not in
    ///   `callee_takes_arg_containers`, and lvalue-assignment context never
    ///   targets an nqp op).
    ///
    /// The rw-source descriptor is NOT decoded: an `nqp::` op binds no `is rw`
    /// parameter, so it never contributes a writeback source, and the
    /// companion slot map is repopulated (cleared first) by the next call that
    /// does decode it.
    pub(super) fn exec_nqp_call_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let arity = arity as usize;
        if self.stack.len() < arity {
            return Err(RuntimeError::new("Interpreter stack underflow in CallFunc"));
        }
        let start = self.stack.len() - arity;
        let raw_args: Vec<Value> = self.stack.drain(start..).collect();
        let (args, _) = crate::vm::vm_call_helpers::spread_call_args_by_syntax(
            code,
            raw_args,
            arg_sources_idx,
            None,
        );
        let args: Vec<Value> = args
            .into_iter()
            .map(crate::vm::vm_call_helpers::unwrap_var_ref_value)
            .collect();
        // Unconditional, exactly as the general path: a `None` here clears a
        // marker line a preceding call left pending.
        let (args, callsite_line) = self.sanitize_call_args_owned(args);
        loan_env!(self, set_pending_callsite_line(callsite_line));
        let args = self.auto_fetch_proxy_args(args)?;
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let op = name
            .strip_prefix(crate::symbol::NQP_OP_PREFIX)
            .expect("exec_nqp_call_op reached with a non-nqp:: callee");
        let result = self.dispatch_nqp_op(op, &args)?;
        self.stack.push(result);
        Ok(())
    }

    /// `OpCode::NqpOp` — an `nqp::` VALUE op whose identity and operand count
    /// the compiler already settled (`try_compile_nqp_value_op`).
    ///
    /// This is the same work `exec_nqp_call_op` above does, with everything
    /// that was re-deriving a compile-time fact removed. Each step it drops is
    /// dropped because the compiler only emits this opcode for the shape that
    /// makes the step a no-op, not because the step was found unnecessary in
    /// practice:
    ///
    /// * `spread_call_args_by_syntax` — a `|EXPR` position keeps the
    ///   `CallFunc` path, so `arity` operands on the stack ARE the operands;
    /// * `sanitize_call_args_owned` — that scan looks for the synthetic
    ///   callsite-line `Pair` the test-assertion lowering injects, and no nqp
    ///   op site carries one. Clearing a line a PRECEDING call left pending is
    ///   still done unconditionally, exactly as before: rakudo's own
    ///   `Test.rakumod` runs several nqp ops per assertion, so this opcode
    ///   sits between a test call and the next one;
    /// * the `Vec`s — the operands move into a buffer reused across ops
    ///   (`nqp_arg_scratch`), and the `VarRef` unwrap and `Proxy` FETCH happen
    ///   in place in it rather than each rebuilding the list;
    /// * the callee-string lookup and the walk down the table chain — the id
    ///   names the op and its owning table (`dispatch_nqp_op_by_id`).
    ///
    /// The enclosing call's literal-argument mask does not reach whatever an
    /// op dispatches into (an `AT-KEY` override reached through
    /// `nqp::atkey`): it travels in that call's [`CallSite`](crate::runtime::call_site::CallSite)
    /// parameter, which an nqp op does not receive.
    pub(super) fn exec_nqp_op(&mut self, id: u16, arity: usize) -> Result<(), RuntimeError> {
        if self.stack.len() < arity {
            return Err(RuntimeError::new("Interpreter stack underflow in NqpOp"));
        }
        if arity == 3 && self.exec_nqp_attr_slot_test(id) {
            return Ok(());
        }
        if self.exec_nqp_pure_op(id, arity) {
            return Ok(());
        }
        if self.exec_nqp_identity_op(id, arity) {
            return Ok(());
        }
        if arity == 1 && self.exec_nqp_unbox_op(id) {
            return Ok(());
        }
        if self.exec_nqp_istype_op(id, arity) {
            return Ok(());
        }
        if self.exec_nqp_hash_key_op(id, arity) {
            return Ok(());
        }
        if self.exec_nqp_push_typed_op(id, arity)? {
            return Ok(());
        }
        if self.exec_nqp_list_op(id, arity) {
            return Ok(());
        }
        if self.exec_nqp_uniprop_op(id, arity) {
            return Ok(());
        }
        let mut args = std::mem::take(&mut self.nqp_arg_scratch);
        args.clear();
        let start = self.stack.len() - arity;
        args.extend(
            self.stack
                .drain(start..)
                .map(crate::vm::vm_call_helpers::unwrap_var_ref_value),
        );
        loan_env!(self, set_pending_callsite_line(None));
        // Keep the `MUTSU_VM_STATS` dispatch tally comparable across this
        // change: an nqp op used to reach `exec_call_func_op_inner`, which
        // counted it here.
        crate::vm::vm_stats::record_function_dispatch();
        let fetched = if Interpreter::nqp_op_keeps_proxy_operands(id) {
            Ok(())
        } else {
            self.fetch_nqp_proxy_operands(&mut args)
        };
        let result = fetched.and_then(|()| self.dispatch_nqp_op_by_id(id, &args));
        args.clear();
        self.nqp_arg_scratch = args;
        self.stack.push(result?);
        Ok(())
    }

    /// The direct form of [`Self::exec_nqp_op`] for the `nqp::` ops that are
    /// pure functions of native operands — `add_i`, `iseq_i`, `bitand_i`,
    /// `add_n`, ... (`crate::runtime::nqp_pure`).
    ///
    /// `true` means the op ran and its result is on the stack. `false` means
    /// this is not one of those ops, or its operands are not already native,
    /// and the caller keeps the general path.
    ///
    /// Everything the general path does around the op body is dropped here,
    /// and each one because the op's OWN definition makes it a no-op rather
    /// than because it was found unnecessary in practice:
    ///
    /// * the argument list — the operands are read where the caller's opcodes
    ///   left them, on the stack, and a pure op keeps no reference to them;
    /// * the `VarRef` unwrap, the container deref and the `Proxy` FETCH —
    ///   `try_eval_native` declines every one of those operand shapes, so the
    ///   general path is still the only place they are normalized.
    ///
    /// What is NOT dropped is `set_pending_callsite_line(None)`. The marker is
    /// a ONE-SHOT line a preceding call left for the next reader, and clearing
    /// it on every nqp op is what makes it one-shot; skipping the clear would
    /// let a stale marker survive an nqp op and reach a later test assertion.
    /// The JIT's inline form of these same ops (`emit_nqp_int_binop` in
    /// `vm_jit_tier_b.rs`, ADR-0004 J4) stores the `None` by hand for exactly
    /// that reason — this path is its interpreter counterpart and owes the
    /// same store. The `MUTSU_VM_STATS` dispatch
    /// tally is bumped too, so the counter stays comparable across this
    /// change.
    fn exec_nqp_pure_op(&mut self, id: u16, arity: usize) -> bool {
        let Some(op) = crate::runtime::nqp_pure::pure_op(id) else {
            return false;
        };
        let start = self.stack.len() - arity;
        let Some(result) = crate::runtime::nqp_pure::try_eval_native(op, &self.stack[start..])
        else {
            return false;
        };
        loan_env!(self, set_pending_callsite_line(None));
        crate::vm::vm_stats::record_function_dispatch();
        self.stack.truncate(start);
        self.stack.push(result);
        true
    }

    /// `nqp::getuniprop_int` / `nqp::getuniprop_bool` on two exact `Int`
    /// operands: the table arm's answer (`uniprop_int_direct`) without the
    /// argument vector and the name-keyed text table, ~700 instructions per
    /// call (Red's `property-ranges` asks it of all 1.1M code points per
    /// property, #18034). An unsupported property handle declines, so the
    /// general path raises its error. As [`Self::exec_nqp_pure_op`], the
    /// one-shot callsite-line clear and the dispatch tally are kept.
    // Cost: as `uniprop_int_direct`.
    fn exec_nqp_uniprop_op(&mut self, id: u16, arity: usize) -> bool {
        static IDS: std::sync::OnceLock<(Option<u16>, Option<u16>)> = std::sync::OnceLock::new();
        let (int_id, bool_id) = *IDS.get_or_init(|| {
            (
                crate::runtime::nqp_op_ids::nqp_op_id("getuniprop_int"),
                crate::runtime::nqp_op_ids::nqp_op_id("getuniprop_bool"),
            )
        });
        if arity != 2 || (Some(id) != int_id && Some(id) != bool_id) {
            return false;
        }
        let n = self.stack.len();
        let (Some(cp), Some(code)) = (self.stack[n - 2].as_int(), self.stack[n - 1].as_int())
        else {
            return false;
        };
        let Some(value) =
            crate::runtime::nqp_ops_unicode::uniprop_int_direct(Some(id) == bool_id, cp, code)
        else {
            return false;
        };
        loan_env!(self, set_pending_callsite_line(None));
        crate::vm::vm_stats::record_function_dispatch();
        self.stack.truncate(n - 2);
        self.stack.push(Value::int(value));
        true
    }

    /// `nqp::istype` / `nqp::istype_nd` on operands that need no
    /// normalization beyond a container deref (no `VarRef`, no `Proxy`): the
    /// table arm's answer (`nqp_istype_answer`, the one implementation),
    /// without the argument vector, the name-keyed table walk and the
    /// per-op bookkeeping the generic path wraps around every op. A type
    /// dispatcher asks it of every value it sees: JSON::Fast's `jsonify`
    /// runs up to fifteen in a row per value it writes. Like
    /// [`Self::exec_nqp_pure_op`], the one-shot callsite-line clear and the
    /// dispatch tally are kept.
    // Cost: O(1) expected on a type-check memo hit; O(d) otherwise, d = depth
    // of the value's MRO/role closure.
    fn exec_nqp_istype_op(&mut self, id: u16, arity: usize) -> bool {
        static IDS: std::sync::OnceLock<(Option<u16>, Option<u16>)> = std::sync::OnceLock::new();
        let (istype_id, istype_nd_id) = *IDS.get_or_init(|| {
            (
                crate::runtime::nqp_op_ids::nqp_op_id("istype"),
                crate::runtime::nqp_op_ids::nqp_op_id("istype_nd"),
            )
        });
        if arity != 2 || (Some(id) != istype_id && Some(id) != istype_nd_id) {
            return false;
        }
        let n = self.stack.len();
        let (v, ty) = (&self.stack[n - 2], &self.stack[n - 1]);
        if v.as_varref().is_some()
            || ty.as_varref().is_some()
            || v.is_proxy_value()
            || ty.is_proxy_value()
        {
            return false;
        }
        // The generic path decontainerizes every operand at the table's
        // boundary (`call_nqp_op`); so does this one.
        let v = if v.is_container_ref() || v.is_hash_entry_ref_value() {
            v.deref_container()
        } else {
            v.clone()
        };
        let ty = if ty.is_container_ref() || ty.is_hash_entry_ref_value() {
            ty.deref_container()
        } else {
            ty.clone()
        };
        let answer = self.nqp_istype_answer(&v, &ty);
        loan_env!(self, set_pending_callsite_line(None));
        crate::vm::vm_stats::record_function_dispatch();
        self.stack.truncate(n - 2);
        self.stack.push(Value::int(i64::from(answer)));
        true
    }

    /// `nqp::push_s` / `push_i` / `push_n` on operands that need no
    /// normalization (no `VarRef`, no `Proxy`): the REPR check and the table
    /// arm's body (`nqp_push_typed`, the one implementation), without the
    /// argument vector and the name-keyed table walk. JSON::Fast's encoder
    /// builds its output with three or more `push_s` per value it writes.
    /// Like [`Self::exec_nqp_pure_op`], the one-shot callsite-line clear and
    /// the dispatch tally are kept. `Ok(false)` means "not this op, or not
    /// these operands": the generic path runs.
    // Cost: O(1) amortized, plus the coercion's own cost (see
    // `nqp_push_typed`).
    fn exec_nqp_push_typed_op(&mut self, id: u16, arity: usize) -> Result<bool, RuntimeError> {
        static IDS: std::sync::OnceLock<[Option<u16>; 3]> = std::sync::OnceLock::new();
        let ids = IDS.get_or_init(|| {
            ["push_s", "push_i", "push_n"].map(crate::runtime::nqp_op_ids::nqp_op_id)
        });
        let Some(which) = ids.iter().position(|i| *i == Some(id)) else {
            return Ok(false);
        };
        if arity != 2 {
            return Ok(false);
        }
        let n = self.stack.len();
        let operands = &self.stack[n - 2..];
        if operands
            .iter()
            .any(|v| v.as_varref().is_some() || v.is_proxy_value())
        {
            return Ok(false);
        }
        loan_env!(self, set_pending_callsite_line(None));
        crate::vm::vm_stats::record_function_dispatch();
        if which == 0 && self.push_s_onto_list_store() {
            return Ok(true);
        }
        crate::runtime::nqp_repr_check::check_operand(self, id, &self.stack[n - 2..])?;
        let op = ["push_s", "push_i", "push_n"][which];
        let pushed = crate::runtime::nqp_ops_text::nqp_push_typed(
            op,
            &self.stack[n - 2],
            &self.stack[n - 1],
        )?;
        self.stack.truncate(n - 2);
        self.stack.push(pushed);
        Ok(true)
    }

    /// The common `nqp::push_s`
    /// ([`crate::runtime::nqp_ops_text::push_s_onto_str_array`]), off the stack.
    /// The value moves off the stack and into the target's slot as the op's
    /// result, instead of both operands being dropped and a clone of the value
    /// pushed. `false` (stack untouched) for any other operands.
    // Cost: O(1) amortized.
    fn push_s_onto_list_store(&mut self) -> bool {
        let n = self.stack.len();
        if !crate::runtime::nqp_ops_text::push_s_onto_str_array(
            &self.stack[n - 2],
            &self.stack[n - 1],
        ) {
            return false;
        }
        if let Some(val) = self.stack.pop() {
            self.stack[n - 2] = val;
        }
        true
    }

    /// `nqp::null` and `nqp::eqaddr` on operands that need no normalization
    /// (no `VarRef`, no `Proxy`): what their table arms answer, without the
    /// argument vector and the table walk. A `while` loop's `nqp::null` body
    /// and its `nqp::eqaddr($cmp, Order::Less)` test run once per step of a
    /// binary search. Like [`Self::exec_nqp_pure_op`], the one-shot
    /// callsite-line clear and the dispatch tally are kept.
    // Cost: O(1).
    /// The attribute-slot form of a container test (`nqp::iscont($!a)`'s
    /// first try, #18832) without the general path's argument vector and
    /// by-name dispatch; `Nil` sends the compiled code to its `.VAR` form.
    /// `false` when op `id` is not that form.
    // Cost: O(1) expected, see `nqp_attr_slot_container_test`.
    fn exec_nqp_attr_slot_test(&mut self, id: u16) -> bool {
        let op = crate::runtime::nqp_op_ids::nqp_op_name(id);
        if !matches!(
            op,
            "iscont" | "iscont_i" | "iscont_n" | "iscont_s" | "isrwcont"
        ) {
            return false;
        }
        let n = self.stack.len();
        if !matches!(self.stack[n - 1].view(), ValueView::Str(s)
            if s.as_str() == crate::compiler::nqp_container_test::ATTR_SLOT_OPERAND)
        {
            return false;
        }
        let args = [self.stack[n - 3].clone(), self.stack[n - 2].clone()];
        self.stack.truncate(n - 3);
        loan_env!(self, set_pending_callsite_line(None));
        crate::vm::vm_stats::record_function_dispatch();
        let result = self
            .nqp_attr_slot_container_test(op, &args)
            .map_or(Value::NIL, |b| Value::int(i64::from(b)));
        self.stack.push(result);
        true
    }

    fn exec_nqp_identity_op(&mut self, id: u16, arity: usize) -> bool {
        static IDS: std::sync::OnceLock<(Option<u16>, Option<u16>)> = std::sync::OnceLock::new();
        let (null_id, eqaddr_id) = *IDS.get_or_init(|| {
            (
                crate::runtime::nqp_op_ids::nqp_op_id("null"),
                crate::runtime::nqp_op_ids::nqp_op_id("eqaddr"),
            )
        });
        let result = if Some(id) == null_id && arity == 0 {
            crate::runtime::nqp_hash_key::vm_null()
        } else if Some(id) == eqaddr_id && arity == 2 {
            let n = self.stack.len();
            let (a, b) = (&self.stack[n - 2], &self.stack[n - 1]);
            if a.as_varref().is_some()
                || b.as_varref().is_some()
                || a.is_proxy_value()
                || b.is_proxy_value()
            {
                return false;
            }
            Value::int(i64::from(crate::runtime::utils::values_same_object(a, b)))
        } else {
            return false;
        };
        loan_env!(self, set_pending_callsite_line(None));
        crate::vm::vm_stats::record_function_dispatch();
        let start = self.stack.len() - arity;
        self.stack.truncate(start);
        self.stack.push(result);
        true
    }

    /// `nqp::decont`, and `nqp::unbox_i` / `nqp::unbox_n` on an operand that
    /// already is the native type's box (an `Int`, a `Num`): the table arm's
    /// answer without the argument vector, the `Proxy` normalization and the
    /// name-keyed table walk. NativeCall's `CArray` methods are bodies of
    /// exactly these ops (`nqp::bindpos(self, nqp::unbox_i($pos),
    /// nqp::decont(value))`), run once per element store. An `unbox_*`
    /// operand of any other shape (a `Proxy`, a subclass instance, a
    /// `Pointer`, a type object) declines, so the general path still owes it
    /// its coercion or its error. As [`Self::exec_nqp_pure_op`], the one-shot
    /// callsite-line clear and the dispatch tally are kept.
    // Cost: O(1).
    fn exec_nqp_unbox_op(&mut self, id: u16) -> bool {
        static IDS: std::sync::OnceLock<(Option<u16>, Option<u16>, Option<u16>)> =
            std::sync::OnceLock::new();
        let (decont_id, unbox_i_id, unbox_n_id) = *IDS.get_or_init(|| {
            (
                crate::runtime::nqp_op_ids::nqp_op_id("decont"),
                crate::runtime::nqp_op_ids::nqp_op_id("unbox_i"),
                crate::runtime::nqp_op_ids::nqp_op_id("unbox_n"),
            )
        });
        let Some(top) = self.stack.last() else {
            return false;
        };
        let result = if Some(id) == decont_id {
            // The general path hands `decont` its operand unFETCHed
            // (`nqp_op_keeps_proxy_operands`), so a `Proxy` is answered here too.
            crate::runtime::nqp_positional_read::nqp_decont(top.clone())
        } else if Some(id) == unbox_i_id || Some(id) == unbox_n_id {
            if top.is_proxy_value() {
                return false;
            }
            let v = crate::runtime::nqp_positional_read::nqp_decont(top.clone());
            match v.view() {
                ValueView::Int(i) if Some(id) == unbox_i_id => Value::int(i),
                ValueView::Num(n) if Some(id) == unbox_n_id => Value::num(n),
                _ => return false,
            }
        } else {
            return false;
        };
        loan_env!(self, set_pending_callsite_line(None));
        crate::vm::vm_stats::record_function_dispatch();
        let last = self.stack.len() - 1;
        self.stack[last] = result;
        true
    }

    /// `OpCode::NqpAttrC` — an attribute op whose name the compiler already
    /// resolved. The operands are normalized as [`Self::exec_nqp_op`]
    /// normalizes them (`VarRef` unwrap, `Proxy` FETCH, the one-shot
    /// callsite-line clear, the dispatch tally); only the name operand and the
    /// op-table walk are gone. A bareword class operand is resolved here,
    /// through its site's memo — after a bind's value operand rather than
    /// before it. Only its effect is owed, and resolving a bareword runs no
    /// user code, so the order is not observable.
    pub(super) fn exec_nqp_attr_op(
        &mut self,
        code: &CompiledCode,
        csite: &crate::runtime::nqp_attr::NqpAttrCSite,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let site = csite.site;
        let on_stack = csite.stack_operands();
        if self.stack.len() < on_stack {
            return Err(RuntimeError::new("Interpreter stack underflow in NqpAttrC"));
        }
        let start = self.stack.len() - on_stack;
        let mut ops = [Value::NIL, Value::NIL, Value::NIL];
        // With a folded class operand the stack holds `obj [val]`; slot 1 is
        // left for the class either way.
        let slots: &[usize] = if csite.class.is_some() {
            &[0, 2]
        } else {
            &[0, 1, 2]
        };
        for (&slot, v) in slots.iter().zip(self.stack.drain(start..)) {
            ops[slot] = crate::vm::vm_call_helpers::unwrap_var_ref_value(v);
        }
        if let Some(class) = &csite.class {
            // Only its effect is owed: a name that resolves to nothing fails.
            self.trir_class_operand(class, compiled_fns)?;
            self.apply_pending_rw_writeback(code);
        }
        loan_env!(self, set_pending_callsite_line(None));
        crate::vm::vm_stats::record_function_dispatch();
        // An attribute op takes its operands as they are. A `Proxy` operand is
        // the object whose attribute is read or written (`nqp::getattr($proxy,
        // AttrProxy, '$!is-set')`), or the value a bind stores as the
        // attribute's container (AttrX::Mooish's `AttrProxy`): neither is
        // FETCHed.
        let [obj, class, val] = ops;
        let val = (site.operands() == 3).then_some(val);
        if site.name.code_do
            && let Some(done) = self.nqp_code_do_attr(&obj, site.name.name.as_str(), val.as_ref())
        {
            let result = match site.kind {
                crate::runtime::nqp_attr::NqpAttrSiteKind::Get => {
                    done.map(|b| site.conv.read(Some(b)))
                }
                crate::runtime::nqp_attr::NqpAttrSiteKind::Bind => done,
                crate::runtime::nqp_attr::NqpAttrSiteKind::BindInvres => done.map(|_| obj),
            };
            self.stack.push(result?);
            return Ok(());
        }
        // A Scalar's own `'$!value'`, for which the compiler hands over the
        // container itself: what it holds is replaced, unchecked.
        if site.name.name == crate::sym!("$!value")
            && let (ValueView::ContainerRef(cell), Some(new)) = (obj.view(), &val)
            && csite.class.as_ref().map_or_else(
                || matches!(class.view(), ValueView::Package(c) if c == crate::sym!("Scalar")),
                |c| c.name == crate::sym!("Scalar"),
            )
        {
            cell.store(new.clone());
            self.stack.push(match site.kind {
                crate::runtime::nqp_attr::NqpAttrSiteKind::BindInvres => obj,
                _ => new.clone(),
            });
            return Ok(());
        }
        let result = site.run(obj, val);
        self.stack.push(result?);
        Ok(())
    }

    /// `OpCode::NqpCreateC` — `nqp::create` whose class operand is a bareword
    /// the site resolves, through its memo. The bookkeeping is
    /// [`Self::exec_nqp_op`]'s (the one-shot callsite-line clear, the
    /// dispatch tally); a type object has no
    /// `VarRef` or `Proxy` to normalize.
    pub(super) fn exec_nqp_create_op(
        &mut self,
        code: &CompiledCode,
        site: &crate::trir::class_operand::ClassOperandSite,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let ty = self.trir_class_operand(site, compiled_fns)?;
        self.apply_pending_rw_writeback(code);
        loan_env!(self, set_pending_callsite_line(None));
        crate::vm::vm_stats::record_function_dispatch();
        let result = self.nqp_create(ty);
        self.stack.push(result?);
        Ok(())
    }

    /// FETCH any `Proxy` operand in place. The general call path rebuilt the
    /// whole argument list to do this (`auto_fetch_proxy_args`); an nqp op's
    /// operands are almost never `Proxy`, so probe and only write back the
    /// ones that are.
    ///
    /// A decontainerized Proxy is the Proxy object itself (its `.VAR`, and
    /// what FETCH and STORE receive), not a container to read: an op takes
    /// it as it is. AttrX::Mooish's FETCH does `nqp::decont($proxy)` and then
    /// reads the proxy's own attributes; fetching it there recursed forever.
    fn fetch_nqp_proxy_operands(&mut self, args: &mut [Value]) -> Result<(), RuntimeError> {
        for arg in args {
            if matches!(
                arg.view(),
                ValueView::Proxy {
                    decontainerized: false,
                    ..
                }
            ) {
                let fetched = loan_env!(self, auto_fetch_proxy(arg))?;
                *arg = fetched;
            }
        }
        Ok(())
    }
}

/// Whether op `id` is one of `nqp::bindlex{,_i,_n,_s}`, which writes a
/// lexical of the running frame by name.
// Cost: O(1).
pub(super) fn nqp_op_binds_lexical(id: u16) -> bool {
    matches!(
        crate::runtime::nqp_op_ids::nqp_op_name(id),
        "bindlex" | "bindlex_i" | "bindlex_n" | "bindlex_s"
    )
}
