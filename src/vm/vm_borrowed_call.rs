//! A method call that borrows its local operands (ADR-19599 D1).
//!
//! `$p1.distance-to($p2)` reads `$p1` and `$p2` onto the operand stack as
//! clones, and the call drops both clones once it has its answer. For an
//! object each clone and drop is ~150 instructions and four atomic
//! read-modify-writes, and when the answer comes from a method kernel or a
//! generated accessor nothing keeps the operand: the clone exists only because
//! the stack owns its values.
//!
//! At a `GetLocal` that starts a borrowable call shape
//! ([`CompiledCode::borrow_call_site`]) and reads an instance, the
//! interpreter asks the call site's inline cache for the answer first, with
//! the operands moved out of their slots and lent to the lane as `&[Value]`,
//! then moved back. No count is touched and no reference into the slots is
//! held across the lane. When any condition fails, the `GetLocal` runs as
//! itself and so does the rest of the sequence.
//!
//! # Why the borrowed call answers what the sequence would
//!
//! * **The values.** Every operand slot passes the `GetLocal` fast path's own
//!   test ([`Interpreter::get_local_reads_plain_clone`]), so the sequence
//!   would have pushed exactly a clone of each slot word; `ContainerizePair`
//!   is the identity on the instances both lanes require. No slot repeats, so
//!   moving one operand out never empties another.
//! * **The order.** Nothing but the operand reads lies between the receiver's
//!   `GetLocal` and the call, so the call sees the slots as the sequence would.
//! * **The layers in front of the site cache.** `CallMethodMut`'s scalar row
//!   front, out-of-band named arguments and lazy named arguments all decline
//!   an instance receiver whose arguments are instances and that has no named
//!   argument specs: the only calls that get here.
//! * **The lanes.** Only two answers lend the operands: the method kernel
//!   (`method_site_ic_kernel_value`) and the generated-accessor read
//!   (`method_site_ic_accessor_value`), the same functions the stack-based
//!   site cache runs, with the same gates. Neither runs user code, resolves a
//!   name or writes a caller slot, so nothing can observe a slot while its
//!   value is lent out (it reads `Nil` meanwhile). Their exit bookkeeping is
//!   the stack lanes', and it runs after the operands are back.
//!
//! Memory safety does not depend on the lane list: the lane gets `&Value`, so
//! keeping an operand would mean cloning it, which counts the new handle.

use super::vm_method_site_ic::MethodSiteIcAction;
use super::*;
use crate::opcode::MAX_BORROWED_OPERANDS;

/// Which lane answered a borrowed call: their exit bookkeeping differs.
enum BorrowedAnswer {
    Accessor(Value),
    Kernel(Value),
}

impl Interpreter {
    /// The borrowed call at the `GetLocal(idx)` at `code.ops[ip]`: `Some(next)`
    /// when the call ran here and its value is on the stack (execution
    /// continues at `next`, past the `CallMethodMut`); `None` when nothing
    /// changed and the `GetLocal` runs as itself.
    // Cost: O(1) to refuse a non-instance slot or a `GetLocal` that starts no
    // shape; otherwise O(a) plus the lane, a = operands.
    #[inline(always)]
    pub(super) fn try_borrowed_call(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        idx: u32,
    ) -> Option<usize> {
        if !code.borrow_call_sites().starts_at(ip) {
            return None;
        }
        let receiver = self.locals.frame_slot(idx as usize)?;
        if receiver.is_instance_value() {
            return self.borrowed_call(code, ip);
        }
        // A zero-argument built-in method on an `@`/`%` local
        // (`vm_builtin_site_call`, #8888).
        if receiver.is_array_or_hash_node() {
            return self.builtin_site_call(code, ip, idx);
        }
        None
    }

    // Cost: O(a) plus the lane, a = operands.
    #[inline(never)]
    pub(super) fn borrowed_call(&mut self, code: &CompiledCode, ip: usize) -> Option<usize> {
        if self.caches.method_site_ic.is_empty() {
            return None;
        }
        let shape = code.borrow_call_site(ip)?;
        let slots = shape.slots();
        let (method, arity) = (shape.method, shape.arity());
        // A call with arguments borrows only through a kernel: with kernels
        // off (the JIT off, a profiler armed) it cannot borrow at all.
        if arity > 0 && !super::vm_method_kernel_run::kernels_on() {
            return None;
        }
        let call_ip = shape.call_ip as usize;
        // Decide the lane before anything moves: a site whose answer does not
        // borrow (no kernel to run, a plan replay, an unplanned call) must
        // cost the sequence only these probes, and once it has been seen not
        // borrowing for this receiver class, only the memo's compare.
        let class_name = self.locals[slots[0] as usize].as_instance()?.class_name;
        let method_generation = self.types.registry().method_generation;
        if shape.declined_for(class_name, method_generation) {
            return None;
        }
        let key = super::vm_method_site_ic::site_key(code, call_ip);
        let (action, write_generation) = self.method_site_ic_borrowing_entry(
            shape,
            key,
            class_name,
            (method, arity),
            method_generation,
        )?;
        for (k, &slot) in slots.iter().enumerate() {
            if slots[..k].contains(&slot) || !self.get_local_reads_plain_clone(code, slot as usize)
            {
                return None;
            }
        }
        let mut operands: [Value; MAX_BORROWED_OPERANDS] = std::array::from_fn(|_| Value::NIL);
        for (operand, &slot) in operands.iter_mut().zip(slots) {
            std::mem::swap(operand, &mut self.locals[slot as usize]);
        }
        let answer = self.borrowed_call_answer(
            code,
            call_ip,
            (key, class_name, method, arity),
            (action, write_generation),
            &operands[..slots.len()],
        );
        for (operand, &slot) in operands.iter_mut().zip(slots) {
            debug_assert!(
                self.locals[slot as usize].is_nil(),
                "a borrowing lane wrote operand slot {slot} while it was lent out"
            );
            // A swap, not an assignment: the slot's `Nil` needs no drop.
            std::mem::swap(&mut self.locals[slot as usize], operand);
        }
        // Every element is `Nil` again (a tag constant that owns nothing), so
        // the array needs no element drops.
        std::mem::forget(operands);
        let answer = answer?;
        self.caches.method_site_ic_site = None;
        // The value, HLL-ized as the `CallMethodMut` arm does after the site
        // (a method kernel's or an accessor's answer is a plain value, which
        // no exit step reads), then the stack lane's exit bookkeeping.
        match answer {
            BorrowedAnswer::Accessor(value) => {
                self.stack.push(Self::hllize_value(value));
                self.method_site_ic_accessor_exit(true);
            }
            BorrowedAnswer::Kernel(value) => {
                self.stack.push(Self::hllize_value(value));
                self.method_site_ic_kernel_exit(code);
            }
        }
        Some(call_ip + 1)
    }

    /// The entry the site `key` holds for a receiver of class `class_name`,
    /// when its answer is one that borrows: an accessor read of an arity-0
    /// call, or a plan whose kernel may run now. Read in place, so a site
    /// that does not borrow clones nothing. Otherwise as
    /// `method_site_ic_entry`.
    ///
    /// An entry that answers for this receiver but cannot borrow for a reason
    /// that lasts while it does (an unplanned call, a plan with no kernel or
    /// a disabled one, kernels off for the process) is noted on `shape`, so
    /// the next call at the site skips this probe.
    // Cost: O(1): one hash probe and the generation and gate reads.
    pub(super) fn method_site_ic_borrowing_entry(
        &self,
        shape: &crate::opcode::BorrowCallShape,
        key: (usize, u32),
        class_name: Symbol,
        (method, arity): (Symbol, usize),
        method_generation: u64,
    ) -> Option<(MethodSiteIcAction, u64)> {
        let entry = self
            .caches
            .method_site_ic
            .get(&(key.0, key.1, class_name))?;
        if entry.class != class_name
            || entry.method != method
            || entry.method_generation != method_generation
        {
            return None;
        }
        let borrows = match &entry.action {
            MethodSiteIcAction::Accessor(_) => arity == 0,
            // `borrowed_call` has already found kernels on for a call with
            // arguments.
            MethodSiteIcAction::Plan { plan, .. } => {
                plan.kernel
                    .as_ref()
                    .is_some_and(|k| !k.disabled.load(std::sync::atomic::Ordering::Relaxed))
                    && (arity > 0 || super::vm_method_kernel_run::kernels_on())
            }
            MethodSiteIcAction::Unplanned | MethodSiteIcAction::ProxyVar => false,
        };
        if !borrows {
            // An armed profiler turns kernels off only while it runs, so a
            // live kernel declined for that reason is not noted.
            let transient = crate::vm::vm_poll::profiler_armed()
                && matches!(&entry.action, MethodSiteIcAction::Plan { plan, .. }
                if plan.kernel.as_ref().is_some_and(|k| {
                    !k.disabled.load(std::sync::atomic::Ordering::Relaxed)
                }));
            if !transient {
                shape.note_declined(class_name, method_generation);
            }
            return None;
        }
        if !self.method_site_ic_gates_clear() {
            return None;
        }
        Some((entry.action.clone(), entry.write_generation))
    }

    /// The borrowing lane's answer for the call at `code.ops[call_ip]` on
    /// `operands` (the receiver, then the arguments), given the site entry
    /// `method_site_ic_borrowing_entry` found. `None`: the lane declined, and
    /// nothing the sequence depends on changed.
    // Cost: O(a) plus the lane, a = arguments.
    fn borrowed_call_answer(
        &mut self,
        code: &CompiledCode,
        call_ip: usize,
        (key, class_name, method, arity): ((usize, u32), Symbol, Symbol, usize),
        (action, write_generation): (MethodSiteIcAction, u64),
        operands: &[Value],
    ) -> Option<BorrowedAnswer> {
        let receiver = operands.first()?;
        match action {
            MethodSiteIcAction::Accessor(slot) => self
                .method_site_ic_accessor_value(
                    code,
                    call_ip,
                    (key, class_name),
                    slot,
                    (method, arity),
                    receiver,
                )
                .map(BorrowedAnswer::Accessor),
            MethodSiteIcAction::Plan { arg_keys, plan } => {
                if !self
                    .types
                    .method_site_ic_plan_current(class_name, method, write_generation)
                {
                    return None;
                }
                self.method_site_ic_kernel_value(arity, &arg_keys, &plan, operands)
                    .map(BorrowedAnswer::Kernel)
            }
            MethodSiteIcAction::Unplanned | MethodSiteIcAction::ProxyVar => None,
        }
    }

    /// The name-decided half of the `GetLocal` fast path's condition (#8332,
    /// `exec_get_local_op_inner`): the process latches, the chunk's static
    /// `local_read_plain` verdict and, once an atomic variable exists, the
    /// slot's own name. `unspoiled` is `vm_jit::local_read_unspoiled()`,
    /// which the caller has already loaded.
    // Cost: O(1) (an atomic-name probe only once an atomic exists).
    #[inline(always)]
    pub(super) fn local_fast_read_name_ok(
        &self,
        code: &CompiledCode,
        idx: usize,
        unspoiled: bool,
    ) -> bool {
        (unspoiled || crate::vm::vm_jit::local_read_unspoiled_by_any_name())
            && code.local_read_plain(idx)
            && (unspoiled
                || code
                    .locals
                    .get(idx)
                    .is_some_and(|name| !crate::runtime::atomic_names::atomic_name_possible(name)))
    }

    /// Whether `GetLocal(idx)` in `code` would push exactly a clone of the
    /// slot's word: none of the arms in front of its fast path applies (a
    /// slot frame's attribute read, an rw-return context, a sigilless
    /// parameter shadowing a captured name), the fast path's condition holds,
    /// and the word is not a cell (which the fast path reads through).
    // Cost: O(1).
    pub(super) fn get_local_reads_plain_clone(&self, code: &CompiledCode, idx: usize) -> bool {
        self.get_local_fast_slot(code, idx)
            .is_some_and(|val| val.is_plain_local_read())
    }

    /// The slot `GetLocal(idx)` in `code` reads through its scalar fast path:
    /// none of the arms in front of that path applies, its condition holds,
    /// and the word is either pushed as a clone (`is_plain_local_read`) or is
    /// a cell whose value is pushed (`push_slot_cell_read`). `None` when the
    /// read takes any other arm.
    // Cost: O(1).
    pub(super) fn get_local_fast_slot(&self, code: &CompiledCode, idx: usize) -> Option<&Value> {
        if (code.slot_frame_body && super::vm_method_slot_frame::slot_attr_read(code, idx))
            || self.rw_return_context
            || code.local_sym(idx).is_some_and(|sym| {
                code.forced_free_var_syms.contains(&sym) && code.param_locals.contains(&sym)
            })
        {
            return None;
        }
        let unspoiled = crate::vm::vm_jit::local_read_unspoiled();
        if !self.local_fast_read_name_ok(code, idx, unspoiled) {
            return None;
        }
        self.locals
            .get(idx)
            .filter(|val| val.is_plain_local_read() || val.is_container_ref())
    }

    /// The `Array` / `Hash` node a plain `@` / `%` local's `GetLocal(idx)`
    /// would push a clone of: the aggregate fast path's conditions (#19286,
    /// `exec_get_local_op_inner`) hold and the slot is not a cell. A caller
    /// that only reads the node borrows it instead of cloning.
    // Cost: O(1).
    #[cfg(feature = "jit")]
    pub(super) fn get_local_plain_aggregate(
        &self,
        code: &CompiledCode,
        idx: usize,
    ) -> Option<&Value> {
        if (code.slot_frame_body && super::vm_method_slot_frame::slot_attr_read(code, idx))
            || self.rw_return_context
            || code.local_sym(idx).is_some_and(|sym| {
                code.forced_free_var_syms.contains(&sym) && code.param_locals.contains(&sym)
            })
        {
            return None;
        }
        let unspoiled = crate::vm::vm_jit::local_read_unspoiled();
        if !(unspoiled || crate::vm::vm_jit::local_read_unspoiled_by_any_name())
            || !code.local_read_plain_aggregate(idx)
            || crate::runtime::shared_store::atomic_lane_entries_exist()
            || self.io.is_thread_clone()
            || !(unspoiled
                || code
                    .locals
                    .get(idx)
                    .is_none_or(|name| !crate::runtime::atomic_names::atomic_name_possible(name)))
        {
            return None;
        }
        self.locals
            .get(idx)
            .filter(|val| val.is_array_view_value() || val.is_hash_view_value())
    }
}
