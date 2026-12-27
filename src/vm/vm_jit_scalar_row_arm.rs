//! JIT scalar-row arms: a zero-argument `CallMethod`/`CallMethodMut` site in
//! JIT code whose method-site lane answered a pure method-table row for an
//! inert scalar receiver (`$d.bark().chars`, `$s.chars`) calls that row's
//! handler straight from the native code (#19537).
//!
//! The generic helpers (`vm_jit_helpers::call_method{,_mut}`) re-enter the
//! site, whose first step is the same answer (`vm_scalar_row_front`): decode
//! the opcode, read the site's static verdict, take the receiver's shape,
//! lock the site memo and compare its generation, look the row up again,
//! re-check the shape in `invoke_on_inert_scalar`, and then HLL-ize the
//! result. Of the ~830 instructions a temporary's `.chars` cost, about 170
//! were the count itself.
//!
//! # Why an arm answers what the front would
//!
//! An arm is a snapshot, taken when the chunk is compiled, of what the front
//! reads that only a registry write can change: the site's static verdict (a
//! property of the opcode), and the memo's row for the site's method, which
//! the lane filled for one receiver shape under one registry write
//! generation. A call replays the row only when the front would have:
//!
//! * the receiver has the arm's shape;
//! * the registry write generation is the snapshot's, so the memo would
//!   still hold this row (the lane's augment probe and row resolution are
//!   functions of the registry);
//! * the front's per-call guard holds: no pending rw writeback or
//!   caller-local update, no user `^find_method`, no wrap chain that may
//!   reach the receiver (an accessor-ref marker is consumed, as the front
//!   consumes it for an inert scalar);
//! * the handler answers a value, not a warning or an error.
//!
//! Anything else runs the generic helper's path from the unchanged stack, so
//! a stale arm is never wrong, only slower. No code is patched and no
//! deoptimization is needed: every guard comes before any effect of the
//! call (ADR-19537 §3). The arm reads no process-wide latch the spec gate
//! epoch folds (ADR-19537 §D2a); it re-asks the front's own guard instead.
//!
//! A built-in scalar answer is left as it is: HLL-izing touches only a BOOT
//! scalar box and a VM collection. Any other answer is HLL-ized as the
//! generic helper does.
//!
//! # Threads (ADR-12814)
//!
//! An arm is immutable once built and leaked, so every thread running the
//! chunk reads the same words; `JitScalarRowArm` is `Send + Sync` (asserted
//! below). A thread whose registry write generation differs simply misses.

use super::vm_method_site_lane::{payload_matches, payload_row};
use super::*;
use crate::builtins::method_table::{self, Handler, Receiver};
use crate::value::DispatchShape;

/// One site's scalar-row arm.
#[derive(Debug)]
pub(super) struct JitScalarRowArm {
    /// The receiver shape the memoized row answers for.
    shape: DispatchShape,
    /// The row's pure handler.
    handler: fn(&Value, &[Value]) -> Result<Value, RuntimeError>,
    /// The registry write generation the memo held the row under.
    write_generation: u64,
}

const _: fn() = || {
    fn send_sync<T: Send + Sync>() {}
    send_sync::<JitScalarRowArm>();
};

impl Interpreter {
    /// The scalar-row arm for the site at `code.ops[ip]`, as the address of
    /// a leaked [`JitScalarRowArm`] the emitted code passes to
    /// [`call_scalar_row_arm`]; `None` when the front would not answer it
    /// from the memo as it stands.
    // Cost: O(1); once per site per JIT compilation.
    pub(super) fn jit_scalar_row_arm(&self, code: &CompiledCode, ip: usize) -> Option<usize> {
        let name_idx = crate::vm::vm_scalar_row_front::scalar_row_front_name(&code.ops[ip])?;
        if !crate::vm::vm_method_site_static::method_site_static_ok(code, ip) {
            return None;
        }
        let generation = self.types.registry_write_generation();
        let payload =
            code.method_sites
                .cached(code.constants.len(), name_idx as usize, generation)?;
        let shape = SCALAR_SHAPES
            .iter()
            .copied()
            .find(|&shape| payload_matches(payload, Receiver::instance(shape), 0))?;
        let Handler::Pure(handler) = method_table::row(payload_row(payload)?).handler() else {
            return None;
        };
        let arm: &'static JitScalarRowArm = Box::leak(Box::new(JitScalarRowArm {
            shape,
            handler,
            write_generation: generation,
        }));
        Some(arm as *const JitScalarRowArm as usize)
    }

    /// Replay `arm` for the call at `code.ops[ip]`: `true` when it answered
    /// (the result is in place of the receiver, HLL-ized), `false` with
    /// nothing changed otherwise.
    // Cost: O(1) plus the row's handler.
    fn try_jit_scalar_row_arm(&mut self, code: &CompiledCode, arm: &JitScalarRowArm) -> bool {
        let Some(receiver) = self.stack.last() else {
            return false;
        };
        let shape_ok = match arm.shape {
            DispatchShape::Str => receiver.is_str_value(),
            shape => receiver.dispatch_shape() == Some(shape),
        };
        if !shape_ok
            || self.types.registry_write_generation() != arm.write_generation
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || self.types.wrap_chains_may_reach(receiver)
        {
            return false;
        }
        let value = match crate::value::render_guard::check_render((arm.handler)(receiver, &[])) {
            Ok(value) => value,
            // A warning settles, and an error reports, on the lane's path;
            // the row is pure, so running it again there changes nothing.
            Err(_) => return false,
        };
        let value = if value.is_builtin_scalar() {
            value
        } else {
            Self::hllize_value(value)
        };
        self.finish_scalar_row_front(code, value);
        true
    }
}

/// The shapes a scalar-row arm (and `vm_scalar_row_front`) answers for.
const SCALAR_SHAPES: [DispatchShape; 7] = [
    DispatchShape::Str,
    DispatchShape::Int,
    DispatchShape::Num,
    DispatchShape::Rat,
    DispatchShape::FatRat,
    DispatchShape::Complex,
    DispatchShape::Bool,
];

/// `OpCode::CallMethod`/`CallMethodMut` at a site with a scalar-row arm: the
/// arm, then the generic site path of `call_method`/`call_method_mut`.
pub(super) unsafe extern "C" fn call_scalar_row_arm(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    arm: *const JitScalarRowArm,
) -> u32 {
    // SAFETY: the JIT passes the live interpreter it was entered from, the
    // chunk it compiled, and the address of an arm `jit_site_arms` leaked
    // for this chunk: it is never freed or written after it was built.
    let (interp, code, arm) = unsafe { (&mut *interp, &*code, &*arm) };
    super::vm_jit_helpers::panic_boundary(|| {
        let ip = op_idx as usize;
        if interp.try_jit_scalar_row_arm(code, arm) {
            interp.stamp_failures_of_op(code, ip);
            return super::vm_jit_helpers::call_site_status(interp, code, Ok(()));
        }
        let r = if matches!(code.ops[ip], OpCode::CallMethod { .. }) {
            interp.exec_call_method_site(code, ip)
        } else {
            interp.exec_call_method_mut_site(code, ip)
        };
        // As the generic helpers do: method call sites HLL-ize the result.
        if r.is_ok() {
            interp.hllize_method_return();
        }
        interp.stamp_failures_of_op(code, ip);
        super::vm_jit_helpers::call_site_status(interp, code, r)
    })
}
