//! The method-table lane at the very front of the `CallMethodMut` and
//! `CallMethod` sites for an inert scalar receiver (`$s.chars`, `$i.abs`;
//! #19293), and for one an inline expression produced (`$d.bark().chars`).
//!
//! `vm_method_site_lane` answers such a call from its row, but only after the
//! site's own preamble: the out-of-band named-argument and lazy-named-argument
//! steps, the method-site
//! IC's arming, the ctor front, the `.VAR` check, and then the lane's guard
//! re-deciding what this front decides once. For a receiver that is a `Str`,
//! `Int`, `Num`, `Rat`, `FatRat`, `Complex` or `Bool` and a call with no
//! arguments (positional or out-of-band named), the preamble's steps all
//! decline: there are no arguments to take Pairs for or to be lazy, the IC
//! answers only an instance receiver, the ctor front only a type object, and
//! `.VAR` is a name the site's static verdict excludes.
//!
//! The plain `CallMethod` (`vm_call_method_site_lane`) reaches the same lane
//! after the IC's arming and its own admission checks. Its full path differs
//! by name (`.perl`, `.throw`, ...), which the static verdict already excludes
//! for an inline receiver, and by retyping a native array's answer, which a
//! scalar receiver never is. So the same front answers it, before the IC.
//!
//! The front answers only from the site's existing memo
//! (`CompiledCode::method_sites`, filled by the lane under the current
//! registry write generation) and only a `Handler::Pure` row, through
//! `method_table::invoke_on_inert_scalar`, the lane's own call for such a
//! receiver. It checks the lane's per-call guard (no
//! pending rw writeback or caller-local update, no user `^find_method`, no
//! wrap chain that may reach the receiver) and the site's static verdict. A
//! row answer that is a warning or an error is left to the lane, which
//! settles or reports it: the row is pure, so running it again there changes
//! nothing. Any miss leaves the stack untouched.

use super::vm_method_site_lane::{payload_matches, payload_row};
use super::*;
use crate::builtins::method_table::{self, Receiver};

impl Interpreter {
    /// The value the memoized pure row answers for the 0-arg `CallMethodMut`
    /// or `CallMethod` at `code.ops[ip]` on an inert scalar receiver, written in place of the
    /// receiver; `None` with the stack untouched otherwise.
    // Cost: O(1) plus the row's handler.
    pub(super) fn try_scalar_row_front(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<Result<(), RuntimeError>> {
        let row = self.scalar_row_front_row(code, ip, self.stack.last()?)?;
        let receiver = self.stack.last()?;
        let value = match method_table::invoke_on_inert_scalar(row, receiver, &[])? {
            Ok(value) => value,
            // A warning settles, and an error reports, on the lane's path.
            Err(_) => return None,
        };
        self.finish_scalar_row_front(code, value);
        Some(Ok(()))
    }

    /// The row the site at `code.ops[ip]` remembers for the inert scalar
    /// `receiver`, when the front may answer the call with it.
    // Cost: O(1).
    pub(super) fn scalar_row_front_row(
        &self,
        code: &CompiledCode,
        ip: usize,
        receiver: &Value,
    ) -> Option<method_table::RowId> {
        use crate::value::DispatchShape as S;
        let name_idx = scalar_row_front_name(code.ops.get(ip)?)?;
        let shape = receiver.dispatch_shape()?;
        if !matches!(
            shape,
            S::Str | S::Int | S::Num | S::Rat | S::FatRat | S::Complex | S::Bool
        ) {
            return None;
        }
        if !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || !crate::vm::vm_method_site_static::method_site_static_ok(code, ip)
            || self.types.wrap_chains_may_reach(receiver)
        {
            return None;
        }
        let payload = code.method_sites.cached(
            code.constants.len(),
            name_idx as usize,
            self.types.registry_write_generation(),
        )?;
        if !payload_matches(payload, Receiver::instance(shape), 0) {
            return None;
        }
        payload_row(payload)
    }

    /// The answer to a 0-argument TRIR method call (`TrOp::MethodGen`) on an
    /// inert scalar receiver, from the method-table row the site remembers
    /// (#18209): the same row, guards and call as this front's, with the
    /// memo filled the way the VM's method-site lane fills its own
    /// (`resolve_method_site_lane`) instead of by a VM site. `None` leaves the
    /// call to TRIR's own lanes and the general dispatch, unchanged.
    ///
    /// `memo` is the chunk's `method_sites`, `sites` its method-site count and
    /// `idx` this site's index.
    // Cost: O(1) plus the row's handler; a memo miss adds one table lookup and
    // the memoized augment probe.
    pub(crate) fn trir_scalar_row_lane(
        &mut self,
        memo: &crate::value::MethodSiteCaches,
        sites: usize,
        idx: usize,
        target: &Value,
        method_sym: crate::symbol::Symbol,
    ) -> Option<Result<Value, RuntimeError>> {
        self.scalar_row_with_args(memo, (sites, idx), (target, &[]), method_sym)
    }

    /// [`Self::trir_scalar_row_lane`] for a call with `args`, each an inert
    /// scalar too (`$s.substr($i, 1)`, `$s.index($c, $i)`), at most
    /// `MAX_LANE_ARITY` of them.
    // Cost: as `trir_scalar_row_lane`, plus O(a) to admit a arguments.
    fn scalar_row_with_args(
        &mut self,
        memo: &crate::value::MethodSiteCaches,
        (sites, idx): (usize, usize),
        (target, args): (&Value, &[Value]),
        method_sym: crate::symbol::Symbol,
    ) -> Option<Result<Value, RuntimeError>> {
        let arity = args.len();
        if !is_inert_scalar_receiver(target)
            || arity > super::vm_method_site_static::MAX_LANE_ARITY
            || !args.iter().all(is_inert_scalar_receiver)
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || self.types.wrap_chains_may_reach(target)
        {
            return None;
        }
        let receiver = Receiver::of(target)?;
        let generation = self.types.registry_write_generation();
        let row = match memo.cached(sites, idx, generation) {
            Some(payload) if payload_matches(payload, receiver, arity) => payload_row(payload)?,
            _ => {
                let method = method_sym.as_str();
                let row = if crate::vm::vm_call_method_mut_ops::scalar_early_lane_skips(method)
                    || crate::vm::vm_call_method_mut_prenative::dispatch_branches_before_native_probe(method)
                    || self.native_lever_a_user_override_sym(target, method_sym)
                {
                    None
                } else {
                    method_table::resolve(receiver, method_sym, arity)
                };
                if self.dispatch.native_base_bypass.is_none() {
                    memo.remember(
                        sites,
                        idx,
                        generation,
                        super::vm_method_site_lane::pack(receiver, arity, row),
                    );
                }
                row?
            }
        };
        if arity > 0
            && (!method_table::admits(row, args)
                || method_table::row(row).name_facts() & method_table::name_fact::READS_COUNTS != 0
                    && crate::runtime::count_argument::call_must_read(method_sym, args))
        {
            return None;
        }
        // The pure half of a row that may need the interpreter, as the VM's
        // call-site lane asks it.
        let answer = match method_table::row(row).handler() {
            method_table::Handler::InterpPureFirst(pure_first, _) if target.is_str_value() => {
                pure_first(target, args)
            }
            _ => method_table::invoke_on_inert_scalar(row, target, args),
        };
        match answer? {
            // A Failure records the frames it was made in, which the tiers
            // that ask this row may not have pushed: the general path makes it.
            Ok(_) if crate::value::failure_class::any_new_failure() => {
                crate::value::failure_class::take_new_failures();
                None
            }
            Ok(value) => {
                crate::vm::vm_stats::record_method_dispatch();
                self.dispatch.method_dispatch_pure = true;
                Some(Ok(value))
            }
            // A warning settles, and an error reports, on the general path;
            // the row is pure, so running it again there changes nothing.
            Err(_) => None,
        }
    }

    /// The answer to the 0-argument call of `method_sym` at `code.ops[ip]` on
    /// the inert scalar `target`, for the specializing tier (ADR-22739),
    /// whose stack holds the receiver: [`Self::trir_scalar_row_lane`] on the
    /// site's own memo, which the frame's run of the site fills the same way.
    /// `None` leaves the call to its caller.
    // Cost: as `trir_scalar_row_lane`.
    pub(super) fn spec_scalar_row(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        target: &Value,
        method_sym: crate::symbol::Symbol,
    ) -> Option<Value> {
        let site = scalar_row_front_name(code.ops.get(ip)?)? as usize;
        if !crate::vm::vm_method_site_static::method_site_static_ok(code, ip) {
            return None;
        }
        self.trir_scalar_row_lane(
            &code.method_sites,
            code.constants.len(),
            site,
            target,
            method_sym,
        )?
        .ok()
    }

    /// [`Self::spec_scalar_row`] for the call at `code.ops[ip]` on `operands`,
    /// the receiver and its positional arguments.
    // Cost: as `scalar_row_with_args`.
    // Out of line: its buffers would sit in every level of a recursive call.
    #[inline(never)]
    pub(super) fn spec_scalar_row_args(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        operands: &[Value],
        method_sym: crate::symbol::Symbol,
    ) -> Option<Value> {
        let (target, args) = operands.split_first()?;
        let (OpCode::CallMethodMut {
            name_idx,
            arity,
            modifier_idx: None,
            quoted: false,
            named_spec_idx: None,
            ..
        }
        | OpCode::CallMethod {
            name_idx,
            arity,
            modifier_idx: None,
            quoted: false,
            ..
        }) = code.ops.get(ip)?
        else {
            return None;
        };
        if *arity as usize != args.len()
            || !crate::vm::vm_method_site_static::method_site_static_ok(code, ip)
        {
            return None;
        }
        self.scalar_row_with_args(
            &code.method_sites,
            (code.constants.len(), *name_idx as usize),
            (target, args),
            method_sym,
        )?
        .ok()
    }

    /// Complete a call the front (or a JIT scalar-row arm) answered with
    /// `value`: the bookkeeping the full path performs for a native answer,
    /// then `value` in place of the receiver.
    // Cost: O(1) while no caller-var writeback is pending.
    #[inline]
    pub(super) fn finish_scalar_row_front(&mut self, code: &CompiledCode, value: Value) {
        crate::vm::vm_stats::record_method_dispatch();
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.call_arg_source_slots.clear();
        self.caches.ctor_lane_candidate = None;
        self.caches.method_site_ic_site = None;
        self.dispatch.method_dispatch_pure = true;
        // The accessor-ref request, if any, is consumed: see
        // [`Self::is_inert_scalar_receiver`].
        self.accessor_ref().set(false);
        if let Some(top) = self.stack.last_mut() {
            *top = value;
        }
        // As `finish_method_site_lane`: caller-var writebacks still pending
        // from earlier calls are claimed here, as the full path's post-call
        // drain claims them.
        self.apply_pending_caller_var_writeback(code);
    }
}

/// Whether `receiver` is an inert scalar: a plain `Str`, `Int`, `Num`,
/// `Rat`, `FatRat`, `Complex` or `Bool` value, not a mixin, allomorph,
/// container or instance (the shapes the front answers for).
///
/// A call on one ignores a pending accessor-ref request (an argument
/// bound to a sigilless or `is rw` parameter: `str-escape(.key.Str)`).
/// The request asks a user accessor, a wrapped accessor or a native
/// struct field for its container (`try_fast_accessor_read`,
/// `try_wrapped_accessor_container`), and a built-in row of an inert
/// scalar is none of those: the full path, too, consumes the request and
/// answers the row's value. A user method that replaces the row (an
/// augment) is a different row, which the site memo's registry write
/// generation rules out, and a wrap is asked separately
/// (`wrap_chains_may_reach`).
// Cost: O(1).
#[inline]
pub(super) fn is_inert_scalar_receiver(receiver: &Value) -> bool {
    use crate::value::DispatchShape as S;
    matches!(
        receiver.dispatch_shape(),
        Some(S::Str | S::Int | S::Num | S::Rat | S::FatRat | S::Complex | S::Bool)
    )
}

/// The method-name constant of a call the front may answer: a 0-arg
/// `CallMethodMut` or `CallMethod` with no modifier, no quoting and no
/// argument sources or out-of-band named arguments.
// Cost: O(1).
#[inline]
pub(super) fn scalar_row_front_name(op: &OpCode) -> Option<u32> {
    match *op {
        OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
            named_spec_idx: None,
            ..
        }
        | OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        } => Some(name_idx),
        _ => None,
    }
}
