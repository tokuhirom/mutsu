//! `extern "C"` opcode helper shims called from JIT-compiled code (Tier A).
//!
//! Each shim executes exactly one `exec_one` dispatch arm, by calling the same
//! function the arm calls (`vm_call_site_ops.rs` holds the bodies shared with
//! a dedicated shim), so a shim has no opcode logic of its own. Values travel on
//! `Interpreter::stack` as in interpreted execution, so no `Value` crosses the
//! FFI boundary; errors are parked in `Interpreter::jit_error` and signalled
//! by a nonzero status (see `vm_jit::JIT_STATUS_*`).
//!
//! Safety contract for every shim: `interp`, `code` and `fns` are the live
//! `&mut Interpreter` / `&CompiledCode` / `&HashMap` the JIT entry wrapper
//! (`vm_jit::try_enter`) received, valid and unaliased for the duration of
//! the native call.
//!
//! Panic boundary: a Rust panic raised by interpreter machinery (index OOB,
//! capacity overflow, ...) must not unwind through a shim's `extern "C"`
//! frame — that is `panic_cannot_unwind`, an instant abort. Every shim that
//! delegates to fallible interpreter machinery therefore runs its body under
//! [`panic_boundary`], which parks the payload and returns
//! `JIT_STATUS_PANIC`; the generated code returns any nonzero status straight
//! up, and `vm_jit::try_enter*` resumes the unwind on the Rust side of the
//! native frame, so the panic reaches the same run-loop / worker
//! `catch_unwind` boundaries as interpreted execution (pinned by
//! t/hyper-race-panic-boundary.t under MUTSU_JIT_THRESHOLD=2). Residual gap:
//! the void shims (`load_const`, ...) and the 0/1-returning jump-condition
//! shims below cannot signal a status, so a panic there still aborts — their
//! bodies only touch infallible stack/clone machinery.

use super::vm_jit::{
    JIT_STATUS_ERR, JIT_STATUS_HALT, JIT_STATUS_OK, JIT_STATUS_PANIC, JIT_STATUS_SKIP,
    JIT_STATUS_TAKEN, park_panic,
};
use super::*;

/// Run a shim body under a catch-all panic boundary (see the module doc):
/// a caught payload is parked for `vm_jit::try_enter*` to resume and
/// `JIT_STATUS_PANIC` is returned in place of the body's status.
#[inline]
pub(super) fn panic_boundary(f: impl FnOnce() -> u32) -> u32 {
    match std::panic::catch_unwind(std::panic::AssertUnwindSafe(f)) {
        Ok(status) => status,
        Err(payload) => {
            park_panic(payload);
            JIT_STATUS_PANIC
        }
    }
}

/// `OpCode::LoadConst`
pub(super) unsafe extern "C" fn load_const(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    idx: u32,
) {
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    interp.stack.push(code.constants[idx as usize].clone());
}

/// `OpCode::ContainerizePair`
pub(super) unsafe extern "C" fn containerize_pair(interp: *mut Interpreter) {
    let interp = unsafe { &mut *interp };
    let val = interp.stack.pop().unwrap();
    let containerized = match val.view() {
        ValueView::Pair(k, v) => Value::value_pair(Value::str(k.clone()), v.clone()),
        _ => val,
    };
    interp.stack.push(containerized);
}

/// GC-only VM poll emitted on native backedges (ADR-0004 §2.4).  The JIT
/// selects this one-argument ABI while the profiler is disarmed, preserving
/// the zero-cost native backedge promised by ADR-0106 Slice 1.
pub(super) unsafe extern "C" fn safepoint(_interp: *mut Interpreter) {
    crate::vm::vm_poll::poll(crate::gc::SafepointKind::Backedge, 0);
}

/// Location-carrying VM poll emitted on native backedges while profiling is
/// armed.  The code pointer is the live compiled chunk received by the JIT
/// entry, and `site` is the compile-time bytecode ip.
pub(super) unsafe extern "C" fn profile_safepoint(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    site: u32,
) {
    // Same safety contract as every other shim: `interp` is the live
    // interpreter the JIT entry wrapper received. The sampler only reads its
    // Raku frame stack.
    let (interp, code) = unsafe { (&*interp, &*code) };
    crate::vm::vm_poll::poll_code(
        crate::gc::SafepointKind::Backedge,
        site,
        code,
        interp,
        false,
    );
    // `site` is the jump's own ip, not its target: the target block's
    // `profile_line` hook records the line control arrives at, so end the
    // current visit here and let that hook count it even on the same line
    // (#8737; the interpreter passes `arrival` at the target instead). This
    // shim is only emitted while the profiler is armed.
    crate::profile::end_line_visit(interp.routine_stack().len());
}

/// Exact line-entry hook emitted at native basic-block boundaries while the
/// profiler is armed.  It records counts without becoming another GC poll.
pub(super) unsafe extern "C" fn profile_line(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    site: u32,
) {
    let (interp, code) = unsafe { (&*interp, &*code) };
    crate::vm::vm_poll::record_line(code, site, interp);
}

/// Mark a `Failure` at the current top of stack as handled. The Tier B
/// `JumpIfFalse` fast path calls this on the branch-taken path only,
/// mirroring the interpreter arm's post-pop `mark_failure_handled_on_stack`.
pub(super) unsafe extern "C" fn mark_failure_top(interp: *mut Interpreter) {
    let interp = unsafe { &mut *interp };
    Interpreter::mark_failure_handled_on_stack(&mut interp.stack);
}

/// Park `e` in the interpreter's JIT error slot and report error status.
#[inline]
pub(super) fn park_err(interp: &mut Interpreter, e: RuntimeError) -> u32 {
    interp.jit_error = Some(e);
    JIT_STATUS_ERR
}

/// [`park_err`] for an error of the op at `op_idx`, located there with the
/// frames that are live now, as `exec_one` leaves it.
// Cost: as `finish_op_result`'s error path.
#[cold]
pub(super) fn park_op_err(
    interp: &mut Interpreter,
    code: &CompiledCode,
    op_idx: u32,
    e: RuntimeError,
) -> u32 {
    match interp.finish_op_result(code, op_idx as usize, Err(e)) {
        Ok(()) => JIT_STATUS_OK,
        Err(e) => park_err(interp, e),
    }
}

/// `OpCode::GetLocal`
pub(super) unsafe extern "C" fn get_local(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    idx: u32,
) -> u32 {
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    panic_boundary(|| match interp.exec_get_local_op(code, idx) {
        Ok(()) => JIT_STATUS_OK,
        Err(e) => park_err(interp, e),
    })
}

/// `OpCode::GetLocal` at `op_idx`, the receiver read of a borrowable call
/// shape (ADR-19599 D1): [`JIT_STATUS_SKIP`] when the call ran here on the
/// borrowed slots (the generated code continues after its `CallMethodMut`),
/// otherwise the `GetLocal` itself.
pub(super) unsafe extern "C" fn get_local_or_borrowed_call(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
) -> u32 {
    // SAFETY: the generated code passes the live interpreter and the chunk it
    // was compiled from, exactly as for every other `(interp, code, u32)` shim.
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    panic_boundary(|| {
        let ip = op_idx as usize;
        let Some(&OpCode::GetLocal(idx)) = code.ops.get(ip) else {
            return JIT_STATUS_ERR;
        };
        if interp.try_borrowed_call(code, ip, idx).is_some() {
            return JIT_STATUS_SKIP;
        }
        match interp.exec_get_local_op(code, idx) {
            Ok(()) => JIT_STATUS_OK,
            Err(e) => park_err(interp, e),
        }
    })
}

/// `OpCode::GetLexFree` at `op_idx`, the start of a `push_s` run onto a
/// captured `str` array (`vm_push_s_lexfree`): [`JIT_STATUS_SKIP`] when the
/// whole run was answered here (the generated code continues after its
/// `NqpOp`), otherwise the `GetLexFree` itself, as `step` runs it.
pub(super) unsafe extern "C" fn get_lex_free_or_push_s(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    // SAFETY: the generated code passes the live interpreter, the chunk it was
    // compiled from and its function table, exactly as for `step`.
    let (interp, code, fns) = unsafe { (&mut *interp, &*code, &*fns) };
    panic_boundary(|| {
        let mut ip = op_idx as usize;
        let Some(&OpCode::GetLexFree { slot, name_idx, .. }) = code.ops.get(ip) else {
            return JIT_STATUS_ERR;
        };
        interp.current_code = code as *const CompiledCode as usize;
        if interp
            .try_push_s_lexfree(code, slot, name_idx, ip)
            .is_some()
        {
            return JIT_STATUS_SKIP;
        }
        let r = interp.exec_one_single(
            code,
            &mut ip,
            fns,
            crate::vm::vm_poll::DispatchPolls::enter(code),
        );
        interp.current_code = code as *const CompiledCode as usize;
        match r {
            Ok(()) => JIT_STATUS_OK,
            Err(e) => park_err(interp, e),
        }
    })
}

/// The METAOP_ASSIGN identity seed of `OpCode::MetaAssignIdentity` and of the
/// fused `OpCode::GetLocalMetaAssign`, for the two *infallible* identities
/// (`Zero` / `One`) — the overwhelmingly common ones, and the reason this is a
/// void shim: the caller then needs no status check or error block around it.
/// `identity` is the `MetaAssignIdentity` discriminant; the `code` pointer is
/// unused (the signature is shared with the other `(interp, code, u32)` shims).
pub(super) unsafe extern "C" fn meta_assign_identity(
    interp: *mut Interpreter,
    _code: *const CompiledCode,
    identity: u32,
) {
    let interp = unsafe { &mut *interp };
    let _ = interp
        .exec_meta_assign_identity_op(crate::token_kind::MetaAssignIdentity::from_u32(identity));
}

/// `OpCode::MarkArrayShareSource` — infallible, so a void shim with no status
/// check, instead of a generic `step` through `exec_one` (#10955).
pub(super) unsafe extern "C" fn mark_array_share_source(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    name_idx: u32,
) {
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    interp.exec_mark_array_share_source_op(code, name_idx);
}

/// `OpCode::CheckReadOnly` at `op_idx` — a dedicated shim instead of a generic
/// `step`: it runs on every whole-variable assignment (#10955). The result goes
/// through the same [`Interpreter::finish_op_result`] `exec_one` applies, so an
/// error is located and backtraced exactly as on the interpreter path.
pub(super) unsafe extern "C" fn check_read_only(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    name_idx: u32,
) -> u32 {
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    panic_boundary(|| {
        match interp.exec_check_read_only_op(code, name_idx) {
            // `finish_op_result` would return this `Ok` unchanged: it only acts
            // on an error.
            Ok(()) => JIT_STATUS_OK,
            r => match interp.finish_op_result(code, op_idx as usize, r) {
                Ok(()) => JIT_STATUS_OK,
                Err(e) => park_err(interp, e),
            },
        }
    })
}

/// [`check_read_only`] for a read-modify-write's target (#18986).
pub(super) unsafe extern "C" fn check_read_only_modify(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    name_idx: u32,
) -> u32 {
    // SAFETY: the JIT passes the live interpreter and the code it compiled,
    // as for `check_read_only`.
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    panic_boundary(
        || match interp.exec_check_read_only_modify_op(code, name_idx) {
            Ok(()) => JIT_STATUS_OK,
            r => match interp.finish_op_result(code, op_idx as usize, r) {
                Ok(()) => JIT_STATUS_OK,
                Err(e) => park_err(interp, e),
            },
        },
    )
}

/// The fallible half: `/=` and `%=` have no zero-argument meaning, so seeding an
/// undefined container throws.
pub(super) unsafe extern "C" fn meta_assign_identity_fallible(
    interp: *mut Interpreter,
    _code: *const CompiledCode,
    identity: u32,
) -> u32 {
    let interp = unsafe { &mut *interp };
    panic_boundary(|| {
        match interp
            .exec_meta_assign_identity_op(crate::token_kind::MetaAssignIdentity::from_u32(identity))
        {
            Ok(()) => JIT_STATUS_OK,
            Err(e) => park_err(interp, e),
        }
    })
}

/// `OpCode::SetLocal`
///
/// Publishes to the `state` store on the same terms as the interpreter's
/// `SetLocal` dispatch arm (`vm_exec_dispatch.rs`) — `publish_state_local` is
/// a free `is_empty` check for the overwhelmingly common state-free
/// `CompiledCode`, now that `scoped_state_key` is a Copy tuple rather than a
/// `format!`ed `String` (see `todo/tickets/state-write-through-is-skipped-in-a-jit-compiled-range.md`).
pub(super) unsafe extern "C" fn set_local(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    idx: u32,
) -> u32 {
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    panic_boundary(|| match interp.exec_set_local_op(code, idx) {
        Ok(()) => {
            interp.publish_state_local(code, idx);
            JIT_STATUS_OK
        }
        Err(e) => park_err(interp, e),
    })
}

/// `OpCode::SetLocal` at a site whose static store facts are clear
/// (`vm_lean_store_slot::LeanStoreSlot`): the scalar fast path's dynamic
/// questions inlined here, then [`set_local`]'s path when one declines. A
/// `state` slot never gets this shim, so there is nothing to publish.
// Cost: O(1) on the lean path; otherwise as `set_local`.
pub(super) unsafe extern "C" fn set_local_lean(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    idx: u32,
) -> u32 {
    // SAFETY: the JIT passes the live interpreter and the code it compiled,
    // as for `set_local`.
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    panic_boundary(|| {
        if interp.exec_set_local_scalar_lean(code, idx as usize) {
            return JIT_STATUS_OK;
        }
        match interp.exec_set_local_op(code, idx) {
            Ok(()) => JIT_STATUS_OK,
            Err(e) => park_err(interp, e),
        }
    })
}

/// `OpCode::SetLocalRaw` — a compiler temporary's raw slot store.
pub(super) unsafe extern "C" fn set_local_raw(
    interp: *mut Interpreter,
    _code: *const CompiledCode,
    idx: u32,
) -> u32 {
    // SAFETY: the JIT passes the live interpreter it was entered from.
    let interp = unsafe { &mut *interp };
    panic_boundary(|| {
        interp.exec_set_local_raw_op(idx);
        JIT_STATUS_OK
    })
}

/// `OpCode::ConcatAssignLocal` — the fused `$local ~= rhs` (#8695). Listed so
/// a hot loop that happens to contain one keeps its JIT body: without a shim
/// the opcode would reject the whole range.
pub(super) unsafe extern "C" fn concat_assign_local(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    slot: u32,
) -> u32 {
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    panic_boundary(|| match interp.exec_concat_assign_local_op(code, slot) {
        Ok(()) => JIT_STATUS_OK,
        Err(e) => park_err(interp, e),
    })
}

/// `OpCode::ConcatAssignLocal(_, false)` — the fused `$local = $local ~ rhs`
/// (#9141); same shim as `concat_assign_local`, without the `''` seed.
pub(super) unsafe extern "C" fn concat_reassign_local(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    slot: u32,
) -> u32 {
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    panic_boundary(|| match interp.exec_concat_reassign_local_op(code, slot) {
        Ok(()) => JIT_STATUS_OK,
        Err(e) => park_err(interp, e),
    })
}

/// `OpCode::SetLocalDecl` — the fused `my $x = <expr>` store (ADR-0006 §2.3).
/// `marks` is 1 when the declaration had an explicit initializer.
/// See `set_local` above for why the `publish_state_local` call is free.
pub(super) unsafe extern "C" fn set_local_decl(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    idx: u32,
    flags: u32,
) -> u32 {
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    // bit 0: explicit initializer; bit 1: already type-checked.
    panic_boundary(|| {
        match interp.exec_set_local_decl_op(code, idx, flags & 1 != 0, flags & 2 != 0) {
            Ok(()) => JIT_STATUS_OK,
            Err(e) => park_err(interp, e),
        }
    })
}

/// Dedicated shims for the payload-free fallible opcodes (arith / compare /
/// string): each delegates to the interpreter's own `exec_*_op`, skipping the
/// dispatch match entirely. These are the hot loop-body opcodes, so they get
/// a direct shim instead of the generic `step` below.
macro_rules! fallible_noarg_shims {
    ($($shim:ident => $method:ident),+ $(,)?) => {$(
        #[doc = concat!("Shim delegating to `", stringify!($method), "`.")]
        pub(super) unsafe extern "C" fn $shim(interp: *mut Interpreter) -> u32 {
            let interp = unsafe { &mut *interp };
            panic_boundary(|| match interp.$method() {
                Ok(()) => JIT_STATUS_OK,
                Err(e) => park_err(interp, e),
            })
        }
    )+};
}

/// `OpCode::Mod` / `IntDiv` / `IntMod`: by zero they answer a Failure, which
/// records the op's own line, so the shim knows which op it runs.
// Cost: as the op's interpreter arm.
pub(super) unsafe extern "C" fn division(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    _fns: *const CompiledFns,
) -> u32 {
    // SAFETY: the JIT passes the live interpreter it was entered from and the
    // chunk it compiled, both alive for the whole native run.
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    let ip = op_idx as usize;
    panic_boundary(|| {
        let r = match &code.ops[ip] {
            OpCode::Mod => interp.exec_mod_op(),
            OpCode::IntDiv => interp.exec_int_div_op(),
            _ => interp.exec_int_mod_op(),
        };
        match r {
            Ok(()) => {
                interp.stamp_failures_of_op(code, ip);
                JIT_STATUS_OK
            }
            Err(e) => park_err(interp, e),
        }
    })
}

fallible_noarg_shims! {
    add => exec_add_op,
    sub => exec_sub_op,
    mul => exec_mul_op,
    div => exec_div_op,
    pow => exec_pow_op,
    negate => exec_negate_op,
    num_lt => exec_num_lt_op,
    num_le => exec_num_le_op,
    num_gt => exec_num_gt_op,
    num_ge => exec_num_ge_op,
    num_eq => exec_num_eq_op,
    num_ne => exec_num_ne_op,
    concat => exec_concat_op,
    str_eq => exec_str_eq_op,
    str_ne => exec_str_ne_op,
    bit_and => exec_bit_and_op,
    bit_or => exec_bit_or_op,
    bit_xor => exec_bit_xor_op,
    bit_shift_left => exec_bit_shift_left_op,
    bit_shift_right => exec_bit_shift_right_op,
    int_bit_neg => exec_int_bit_neg_op,
}

/// Dedicated shims for the four ordering string comparisons (`lt` `gt` `le`
/// `ge`), which share one interpreter body taking the comparison kind.
/// Without them a loop body holding one fell outside the JIT's tables and
/// the whole loop ran interpreted (Raku++'s `streq` kernel).
macro_rules! str_cmp_shims {
    ($($shim:ident => $kind:ident),+ $(,)?) => {$(
        #[doc = concat!("Shim for `StrCmp::", stringify!($kind), "`.")]
        pub(super) unsafe extern "C" fn $shim(interp: *mut Interpreter) -> u32 {
            let interp = unsafe { &mut *interp };
            panic_boundary(|| match interp.exec_str_cmp_op(StrCmp::$kind) {
                Ok(()) => JIT_STATUS_OK,
                Err(e) => park_err(interp, e),
            })
        }
    )+};
}

str_cmp_shims! {
    str_lt => Lt,
    str_gt => Gt,
    str_le => Le,
    str_ge => Ge,
}

/// Generic single-opcode step for straight-line opcodes without a dedicated
/// shim: runs the interpreter's own dispatch arm at `op_idx` via `exec_one`,
/// so the arm's full behavior (resume-point recording, rw writeback, ...) is
/// reproduced verbatim. Only opcodes on the `step_supported` whitelist
/// (vm_jit_compile.rs) are emitted through here — each is verified to always
/// leave `ip == op_idx + 1` on Ok (no control flow), so the native caller's
/// fall-through to the next opcode matches the interpreter exactly.
/// `current_code` is restored afterwards: a re-entrant arm (CallMethod, ...)
/// overwrites it, and unlike the interpreter loop the following native
/// opcodes do not reset it per step.
pub(super) unsafe extern "C" fn step(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    let (interp, code, fns) = unsafe { (&mut *interp, &*code, &*fns) };
    panic_boundary(|| {
        let mut ip = op_idx as usize;
        let r = interp.exec_one_single(
            code,
            &mut ip,
            fns,
            crate::vm::vm_poll::DispatchPolls::enter(code),
        );
        interp.current_code = code as *const CompiledCode as usize;
        match r {
            Ok(()) => {
                debug_assert_eq!(
                    ip,
                    op_idx as usize + 1,
                    "non-straight-line opcode on the Tier A step whitelist"
                );
                if interp.control.is_halted() {
                    JIT_STATUS_HALT
                } else {
                    JIT_STATUS_OK
                }
            }
            Err(e) => park_err(interp, e),
        }
    })
}

/// The status of a branch condition: [`JIT_STATUS_TAKEN`] when the jump must be
/// taken, [`JIT_STATUS_OK`] to fall through, or an error status when the test
/// itself raised.
#[inline]
fn condition_status(interp: &mut Interpreter, taken: Result<bool, RuntimeError>) -> u32 {
    match taken {
        Ok(true) => JIT_STATUS_TAKEN,
        Ok(false) => JIT_STATUS_OK,
        Err(e) => park_err(interp, e),
    }
}

/// `OpCode::JumpIfFalse` condition (`Interpreter::try_jump_if_false_taken`):
/// pops the tested value. An error status is its own `Bool`'s exception.
pub(super) unsafe extern "C" fn jump_if_false_cond(interp: *mut Interpreter) -> u32 {
    // SAFETY: the JIT passes the live interpreter it runs on, and nothing else
    // holds a reference to it for the duration of the call.
    let interp = unsafe { &mut *interp };
    panic_boundary(|| {
        let taken = interp.try_jump_if_false_taken();
        condition_status(interp, taken)
    })
}

/// `OpCode::JumpIfTrue` condition (`Interpreter::try_jump_if_true_taken`): PEEKS
/// the tested value. An error status as for [`jump_if_false_cond`].
pub(super) unsafe extern "C" fn jump_if_true_cond(interp: *mut Interpreter) -> u32 {
    // SAFETY: as for `jump_if_false_cond`.
    let interp = unsafe { &mut *interp };
    panic_boundary(|| {
        let taken = interp.try_jump_if_true_taken();
        condition_status(interp, taken)
    })
}

/// `OpCode::JumpIfNotNil` condition (`Interpreter::jump_if_not_nil_taken`):
/// PEEKS the tested value; returns [`JIT_STATUS_TAKEN`] when the jump must be
/// taken, [`JIT_STATUS_OK`] to fall through, or an error status: a `Proxy`
/// operand is tested through its FETCH, which can throw (#19611).
pub(super) unsafe extern "C" fn jump_if_not_nil_cond(interp: *mut Interpreter) -> u32 {
    // SAFETY: the JIT passes the live interpreter it runs on, and nothing else
    // holds a reference to it for the duration of the call.
    let interp = unsafe { &mut *interp };
    panic_boundary(|| {
        let taken = interp.jump_if_not_nil_taken();
        condition_status(interp, taken)
    })
}

/// `OpCode::StateVarInitGuard` condition
/// (`Interpreter::state_var_init_guard_step`), keyed on the opcode's own
/// `key_idx` rather than a stack value: returns `GUARD_RUN_INIT` (0) to fall
/// through and run the RHS initializer, `GUARD_TO_INIT` (1) to jump to the
/// `StateVarInit`, and -- only from [`state_var_init_guard_cond3`] --
/// `GUARD_PAST_INIT` (2) to jump past it.
pub(super) unsafe extern "C" fn state_var_init_guard_cond(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
) -> u32 {
    // SAFETY: the JIT passes the live interpreter and the code it compiled.
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    let OpCode::StateVarInitGuard(key_idx, jump_to) = &code.ops[op_idx as usize] else {
        unreachable!("jit state_var_init_guard shim on a non-StateVarInitGuard opcode")
    };
    interp.state_var_init_guard_step(code, *key_idx, *jump_to as usize, false)
}

/// [`state_var_init_guard_cond`] for a guard whose emission has a block for
/// the op after its `StateVarInit`, so it may answer `GUARD_PAST_INIT`.
pub(super) unsafe extern "C" fn state_var_init_guard_cond3(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
) -> u32 {
    // SAFETY: the JIT passes the live interpreter and the code it compiled.
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    let OpCode::StateVarInitGuard(key_idx, jump_to) = &code.ops[op_idx as usize] else {
        unreachable!("jit state_var_init_guard shim on a non-StateVarInitGuard opcode")
    };
    interp.state_var_init_guard_step(code, *key_idx, *jump_to as usize, true)
}

/// `OpCode::Return` (`Interpreter::exec_return_site`). Status OK means a
/// rebound `&return` ran and execution continues at the next opcode;
/// otherwise the return signal (or the rebound call's error) is parked and
/// reported as ERR.
/// `_op_idx` is unused; it only lets the shim share the `s_code_u32` ABI.
pub(super) unsafe extern "C" fn ret(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    _op_idx: u32,
) -> u32 {
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    panic_boundary(|| match interp.exec_return_site(code) {
        Ok(()) => JIT_STATUS_OK,
        Err(e) => park_err(interp, e),
    })
}

/// Adapt a call site's result (`Interpreter::exec_call_*_site`) to a shim
/// status. Restores `current_code`: the callee's dispatch overwrote it, and
/// unlike the interpreter loop the following native opcodes do not reset it
/// per step. Native code runs no per-op line update, which is why every call
/// site body starts with `sync_source_line`.
#[inline]
pub(super) fn call_site_status(
    interp: &mut Interpreter,
    code: &CompiledCode,
    r: Result<(), RuntimeError>,
) -> u32 {
    interp.current_code = code as *const CompiledCode as usize;
    match r {
        Ok(()) if interp.control.is_halted() => JIT_STATUS_HALT,
        Ok(()) => JIT_STATUS_OK,
        Err(e) => park_err(interp, e),
    }
}

/// [`call_site_status`] for the call op at `op_idx` itself: an error goes
/// through what `exec_one` does with a failed op, so it carries the frames of
/// the call and a handler can resume after it (#23921).
// Cost: O(1) on success; else as `exec_one_failed`.
#[inline]
fn call_op_status(
    interp: &mut Interpreter,
    code: &CompiledCode,
    op_idx: u32,
    r: Result<(), RuntimeError>,
) -> u32 {
    let r = match r {
        Ok(()) => {
            interp.stamp_failures_of_op(code, op_idx as usize);
            Ok(())
        }
        r => {
            interp.current_code = code as *const CompiledCode as usize;
            let mut ip = op_idx as usize;
            interp.exec_one_failed(code, ip, &mut ip, r)
        }
    };
    call_site_status(interp, code, r)
}

/// `OpCode::CallMethod` (`Interpreter::exec_call_method_site`). `op_idx`
/// addresses the opcode in `code.ops` so the payload is read in place.
pub(super) unsafe extern "C" fn call_method(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
) -> u32 {
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    panic_boundary(|| {
        let r = interp.exec_call_method_site(code, op_idx as usize);
        // As the interpreter arm does: method call sites HLL-ize the result.
        if r.is_ok() {
            interp.hllize_method_return();
        }
        call_op_status(interp, code, op_idx, r)
    })
}

/// `OpCode::CallMethodMut` (`Interpreter::exec_call_method_mut_site`).
pub(super) unsafe extern "C" fn call_method_mut(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
) -> u32 {
    let (interp, code) = unsafe { (&mut *interp, &*code) };
    panic_boundary(|| {
        let r = interp.exec_call_method_mut_site(code, op_idx as usize);
        if r.is_ok() {
            interp.hllize_method_return();
        }
        call_op_status(interp, code, op_idx, r)
    })
}

/// `OpCode::LexImportCall` (`Interpreter::exec_lex_import_call_site`, or
/// `exec_lex_import_term_site` for a bare word): [`JIT_STATUS_SKIP`] when the
/// op at `op_idx + 1` was run here (the generated code continues at
/// `op_idx + 2`), [`JIT_STATUS_OK`] when no set binds the name and the op at
/// `op_idx + 1` runs as itself. The compiler admits the op only when
/// `op_idx + 1` is one of the four ops those sites consume.
pub(super) unsafe extern "C" fn lex_import_call(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    let (interp, code, fns) = unsafe { (&mut *interp, &*code, &*fns) };
    panic_boundary(|| {
        let ip = op_idx as usize;
        let Some(OpCode::LexImportCall { chain_idx }) = code.ops.get(ip) else {
            return JIT_STATUS_ERR;
        };
        let consumed = if interp
            .exec_lex_import_term_site(code, ip, *chain_idx)
            .is_some()
        {
            Ok(true)
        } else {
            interp.exec_lex_import_call_site(code, ip, *chain_idx, fns)
        };
        match consumed {
            Ok(true) => match call_site_status(interp, code, Ok(())) {
                JIT_STATUS_OK => JIT_STATUS_SKIP,
                other => other,
            },
            Ok(false) => call_site_status(interp, code, Ok(())),
            Err(e) => call_site_status(interp, code, Err(e)),
        }
    })
}

/// `OpCode::LexImportBuiltinOp` (`Interpreter::exec_lex_import_builtin_op_site`):
/// [`JIT_STATUS_SKIP`] when the operator op at `op_idx + 1` was run here with
/// the bound user candidates in scope (the generated code continues at
/// `op_idx + 2`), [`JIT_STATUS_OK`] when no set binds the operator and the op
/// at `op_idx + 1` runs as itself.
// Cost: as `exec_lex_import_builtin_op_site`.
pub(super) unsafe extern "C" fn lex_import_builtin_op(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    let (interp, code, fns) = unsafe { (&mut *interp, &*code, &*fns) };
    let ip = op_idx as usize;
    let Some(OpCode::LexImportBuiltinOp {
        chain_idx,
        name_idx,
    }) = code.ops.get(ip)
    else {
        return JIT_STATUS_ERR;
    };
    // Known unbound here: the op at `ip + 1` runs as itself, nothing to unwind.
    if interp
        .module
        .lex_import_site_known_absent(code, *chain_idx, *name_idx)
    {
        return call_site_status(interp, code, Ok(()));
    }
    panic_boundary(|| {
        match interp.exec_lex_import_builtin_op_site(code, ip, *chain_idx, *name_idx, fns) {
            Ok(next_ip) if next_ip == ip + 1 => call_site_status(interp, code, Ok(())),
            Ok(_) => match call_site_status(interp, code, Ok(())) {
                JIT_STATUS_OK => JIT_STATUS_SKIP,
                other => other,
            },
            Err(e) => call_site_status(interp, code, Err(e)),
        }
    })
}

/// `OpCode::CallFunc` / `OpCode::CallFuncNamed`
/// (`Interpreter::exec_call_func_site`).
pub(super) unsafe extern "C" fn call_func(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    let (interp, code, fns) = unsafe { (&mut *interp, &*code, &*fns) };
    panic_boundary(|| {
        let r = interp.exec_call_func_site(code, op_idx as usize, fns);
        call_op_status(interp, code, op_idx, r)
    })
}
