//! ADR-11276 §2.4/§2.5: the method-table lane in front of `CallMethodMut`.
//!
//! A built-in method call on a variable (`@a.elems`, `$r.numerator`) compiles
//! to `CallMethodMut`, whose full path runs a chain of probes before it ever
//! reaches the native dispatch: accessor and constructor lanes, user
//! `find_method`, Proxy and lazy-Seq handling, Failure explosion, the lever-A
//! augment gate, the receiver writeback around the call. For a plain receiver
//! of a [`DispatchShape`] whose method has a row
//! in the built-in method table, every one of those probes answers "no", and
//! the row answers the call. Measured before this lane (ADR-11276 §9), the
//! probes were ~4,700 of the ~6,300 instructions an `@a.elems` cost.
//!
//! # The guard
//!
//! The lane answers only when all of these hold, and otherwise leaves the call
//! to the full path untouched:
//!
//! - the site is static-eligible: at most two arguments, all positional (its
//!   argument-source descriptor names no named argument and no `|` spread),
//!   no `.^`/`.!` modifier, not a quoted name, and on an `@!`/`%!` attribute
//!   the method only reads it (a writeback runs around any other call);
//! - every argument is a plain scalar (`method_table::plain_args`): a
//!   `Junction` must autothread, a `Failure` may have to explode under
//!   `use fatal`, a lazy `Seq` must be reified, and the full path does each
//!   of those before its native probe;
//! - the method name is none the full path inspects by name before its native
//!   probe (`scalar_early_lane_skips`, `dispatch_branches_before_native_probe`);
//! - no accessor-ref marker is pending, no user `find_method` exists anywhere,
//!   and no rw writeback is pending (the full path would drain it at this
//!   call); the retain-on-miss caller-var writebacks are drained after the
//!   answer instead, as the full path drains them (`finish_method_site_lane`);
//! - the receiver has a `DispatchShape` (a `$`-held hash is classified as its
//!   plain `Hash` first, `vm_method_site_receiver`) and the table has a row for
//!   `(shape, method, arity)`, whose handler binds these arguments (a
//!   `Handler::Narrow` row may decline them);
//! - a row of `.sort(&by)` or of a method that consumes a `Seq` answers only
//!   the receivers `vm_callback_row_lane` lists;
//! - user code has not `augment`ed the receiver's type with the method
//!   (`native_lever_a_user_override_sym`, the same gate the full path applies).
//!
//! # The inline cache
//!
//! The last two checks are what cost: a hash lookup and the registry probe.
//! Both depend only on the receiver's shape, the argument count, the method
//! and the registry, so the site's memo (`CompiledCode::method_sites`, keyed
//! by the method name's constant) remembers `(shape, arity, row)` for one
//! registry write generation. It remembers a miss the same way: a name with a
//! row for another shape or arity (`$i.chars` once `Str.chars` has a row,
//! `$s.index($n, $from)` beside the one-needle row) would otherwise repeat the
//! lookup on every call. A hit is one lock, a generation compare and a
//! shape-and-arity compare, then the handler.
//! The memo is never filled while a `native_base_bypass` is active, because
//! that makes the augment gate answer "no" for the duration of one deferral.
//!
//! # The maintenance net
//!
//! In debug builds the lane's answer is not used: the full path runs as before
//! and its answer must agree with the lane's (`check_method_site_lane`), so
//! CI's `debug-tap` job checks every lane hit over the whole TAP suite. A probe
//! added to the full path later that claims one of these calls fails there.
//! A row that needs the interpreter (`Handler::Interp`) is the exception: its
//! handler has effects, so it is answered once, by the lane, in every build.

use super::vm_callback_row_lane::{callback_row, is_callback_row};
use super::*;
use crate::builtins::method_table::{self, Receiver, RowId};
use crate::value::DispatchShape;

/// A lane answer: the row's result, the row it came from, and the number of
/// arguments above the receiver on the stack.
pub(super) struct SiteLaneAnswer {
    pub(super) result: Result<Value, RuntimeError>,
    pub(super) row: RowId,
    pub(super) arity: usize,
    /// Whether the handler is pure, so the debug cross-check may re-run the
    /// call through the full path. An interpreter row has effects and was
    /// answered once, here.
    #[cfg_attr(not(debug_assertions), allow(dead_code))]
    pub(super) pure: bool,
}

impl SiteLaneAnswer {
    /// The answer of an interpreter row (it has effects, so it is not re-run
    /// by the debug cross-check).
    // Cost: O(1).
    #[cfg_attr(debug_assertions, allow(dead_code))]
    pub(super) fn interpreter_row(
        result: Result<Value, RuntimeError>,
        row: RowId,
        arity: usize,
    ) -> Self {
        SiteLaneAnswer {
            result,
            row,
            arity,
            pure: false,
        }
    }
}

impl Interpreter {
    /// The answer the method table gives the `CallMethodMut` at `code.ops[ip]`,
    /// or `None` to run the full path. Leaves the stack untouched.
    // Cost: O(1) on a memo hit (one lock and a few compares) plus the row's
    // handler; a miss adds one table lookup and the memoized augment probe.
    pub(super) fn try_method_site_lane(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<SiteLaneAnswer> {
        let OpCode::CallMethodMut {
            name_idx,
            arity,
            target_name_idx,
            modifier_idx: None,
            quoted: false,
            ..
        } = code.ops[ip]
        else {
            return None;
        };
        self.site_lane_answer(code, ip, name_idx, arity, Some(target_name_idx))
    }

    /// The lane's answer for a call of constant `name_idx` with `arity`
    /// arguments at `code.ops[ip]`, whose receiver is the variable named by
    /// constant `target_name_idx` (`CallMethodMut`) or an inline expression
    /// (`None`, the plain `CallMethod`). Leaves the stack untouched.
    // Cost: as `try_method_site_lane`.
    pub(super) fn site_lane_answer(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        name_idx: u32,
        arity: u32,
        target_name_idx: Option<u32>,
    ) -> Option<SiteLaneAnswer> {
        let arity = arity as usize;
        // Everything a property of the call site alone decides: the name,
        // the arity, the receiver variable and the argument sources.
        if !crate::vm::vm_method_site_static::method_site_static_ok(code, ip) {
            return None;
        }
        if !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
        {
            return None;
        }
        let base = self.stack.len().checked_sub(arity + 1)?;
        // An accessor-ref request asks an accessor for its container; an
        // inert scalar's row has none to give (`vm_scalar_row_front`), nor
        // has a plain collection's (`ignores_accessor_ref`), so only another
        // receiver keeps the full path for it.
        if self.accessor_ref().get()
            && !crate::vm::vm_scalar_row_front::is_inert_scalar_receiver(&self.stack[base])
            && !super::vm_call_method_site_lane::ignores_accessor_ref(
                &self.stack[base],
                crate::vm::vm_value_helpers::const_str(code, name_idx),
            )
        {
            return None;
        }
        // A wrapped built-in method runs its wrapper, not the row (#12506).
        // A user `^find_method` answers every name of its class.
        if self.types.wrap_chains_may_reach(&self.stack[base])
            || self.types.find_method_for(&self.stack[base])
        {
            return None;
        }
        // An aggregate `does` composed roles onto answers through its roles
        // first, which the full call path's receiver view serves (#21224).
        if Self::aggregate_current_view(&self.stack[base]).is_some() {
            return None;
        }
        // Receiver classification (`vm_method_site_receiver`): a `$`-held
        // hash answers through its plain `Hash`.
        let super::vm_method_site_receiver::SiteReceiver { shape, decont } =
            self.classify_site_receiver(code, name_idx, arity, base)?;
        let Some(receiver) = shape else {
            // A receiver with no shape: a type object or instance of a user
            // class, a role type object, `Any` (`vm_shapeless_site_lane`).
            if arity != 0 {
                return None;
            }
            let row = self.shapeless_site_lane_row(code, name_idx, target_name_idx, base)?;
            let target = &self.stack[base];
            let result = method_table::invoke_pure_half(row, target, &[])?;
            return Some(SiteLaneAnswer {
                result,
                row,
                arity,
                pure: true,
            });
        };
        let sites = code.constants.len();
        let idx = name_idx as usize;
        let generation = self.types.registry_write_generation();
        let row = match code.method_sites.cached(sites, idx, generation) {
            // The memo is keyed by the method name, which sites calling it
            // with another arity share, so the arity is part of the payload.
            // A hit for this receiver shape implies the shape has the row (or
            // a remembered miss), so the table probe below runs on a miss
            // only.
            Some(payload) if payload_matches(payload, receiver, arity) => payload_row(payload)?,
            _ => {
                if !method_table::shape_has_row(receiver, code.const_sym(name_idx))
                    && callback_row(receiver, code.const_sym(name_idx), arity).is_none()
                {
                    return None;
                }
                let resolved = self.resolve_method_site_lane(code, name_idx, receiver, arity);
                let row = match resolved {
                    Resolved::Row(row) => Some(row),
                    Resolved::Miss => None,
                    Resolved::Skip => return None,
                };
                if self.dispatch.native_base_bypass.is_none() {
                    code.method_sites
                        .remember(sites, idx, generation, pack(receiver, arity, row));
                }
                row?
            }
        };
        // The receiver step takes some methods of these shapes away from the
        // row, by the receiver's value (`(1..*).values`).
        if matches!(receiver.shape, DispatchShape::Range | DispatchShape::Uni)
            && !receiver.type_object
            && method_table::receiver_step::claims(
                &self.stack[base],
                code.const_sym(name_idx).as_str(),
            )
        {
            return None;
        }
        // After the row is known: a call that misses (a remembered miss
        // above) never pays for the argument checks.
        if arity > 0 && !method_table::admits(row, &self.stack[base + 1..]) {
            return None;
        }
        if arity == 1 && is_callback_row(receiver.shape, row) {
            if !self.callback_receiver_ok(base) {
                return None;
            }
            // `.sort` compares its elements: a Seq among them is read first.
            if code.const_sym(name_idx) == crate::sym!("sort") {
                let target = self.stack[base].clone();
                if let Err(error) = self.reify_nested_for_method(&target, "sort") {
                    return Some(SiteLaneAnswer::interpreter_row(Err(error), row, arity));
                }
            }
        }
        // A count that is no `Real` is read as one first, by the full path
        // (`.head("2")`, `count_argument`).
        if arity > 0
            && method_table::row(row).name_facts() & method_table::name_fact::READS_COUNTS != 0
            && crate::runtime::count_argument::call_must_read(
                code.const_sym(name_idx),
                &self.stack[base + 1..],
            )
        {
            return None;
        }
        // A row that takes the text of a list finds its elements read.
        if arity > 0
            && let Some(Err(error)) = self.reify_text_args_on_stack(base)
        {
            return Some(SiteLaneAnswer {
                result: Err(error),
                row,
                arity,
                pure: false,
            });
        }
        // A native renderer stands in for the per-element `.Str`/`.gist`/`.raku`
        // call Rakudo would make, so a `Proxy` among the receiver's elements
        // (`(a => @buf[0])` with a bound Proxy) owes its FETCH, which only the
        // full path runs (ADR-0040 §9.2; #15772). So does a method that
        // computes with the elements' values (#23277).
        if crate::runtime::proxy_store::row_owes_element_fetch(
            method_table::row(row).name_facts(),
            &self.stack[base],
        ) {
            return None;
        }
        // A row with effects is not re-run by the debug cross-check.
        let pure = method_table::row(row).is_pure()
            && !method_table::row(row)
                .flags
                .contains(method_table::RowFlags::EFFECTS);
        // A row with a pure fast path answers its common forms on a `Str`
        // receiver with the arguments where they sit: no interpreter, no
        // copies, and (in debug builds) the same cross-check as a pure row.
        // Only a `Str`: `dispatch::call` may read a shared container receiver
        // through a snapshot, which this bypasses.
        if let method_table::Handler::InterpPureFirst(pure_first, _) =
            method_table::row(row).handler()
            && self.stack[base].is_str_value()
        {
            let (target, args) = self.stack[base..].split_first()?;
            if let Some(result) = pure_first(target, args) {
                return Some(SiteLaneAnswer {
                    result,
                    row,
                    arity,
                    pure: true,
                });
            }
        }
        let result = if pure {
            let (target, args) = self.stack[base..].split_first()?;
            let target = decont.as_ref().unwrap_or(target);
            method_table::invoke_on_inert_scalar(row, target, args)
                .or_else(|| method_table::invoke(row, target, args))?
        } else {
            // An interpreter row may observe the line (a deprecation notice
            // names the call site): adopt it here, as the full path does.
            self.sync_source_line(code, ip);
            // An interpreter row may call back into the VM, which owns the
            // stack the receiver and arguments sit on: it gets copies, in a
            // fixed buffer (at most `MAX_LANE_ARITY` of them) rather than a
            // heap vector per call.
            let target = decont.unwrap_or_else(|| self.stack[base].clone());
            let mut buf = [Value::NIL; super::vm_method_site_static::MAX_LANE_ARITY];
            for (slot, arg) in buf.iter_mut().zip(&self.stack[base + 1..]) {
                *slot = arg.clone();
            }
            let args = &buf[..arity];
            let method = code.const_sym(name_idx);
            let cells = self.elements_for_storing_callback(&target, method, args);
            let target = cells.as_ref().unwrap_or(&target);
            self.in_method_call(|vm| method_table::invoke_in(row, vm, target, args))?
        };
        Some(SiteLaneAnswer {
            result,
            row,
            arity,
            pure,
        })
    }

    /// The memo-miss half of [`Self::try_method_site_lane`]: every check whose
    /// answer the memo remembers, and the one it cannot.
    // Cost: O(1) amortized: a name match, one table lookup and the memoized
    // augment probe.
    fn resolve_method_site_lane(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        receiver: Receiver,
        arity: usize,
    ) -> Resolved {
        let method = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if (crate::vm::vm_call_method_mut_ops::scalar_early_lane_skips(method)
            && !lists_match_captures(receiver, method))
            || crate::vm::vm_call_method_mut_prenative::dispatch_branches_before_native_probe(
                method,
            )
        {
            return Resolved::Miss;
        }
        let method_sym = code.const_sym(name_idx);
        let Some(row) = method_table::resolve(receiver, method_sym, arity)
            .or_else(|| callback_row(receiver, method_sym, arity))
        else {
            return Resolved::Miss;
        };
        let Some(base) = self.stack.len().checked_sub(arity + 1) else {
            return Resolved::Skip;
        };
        let target = self.stack[base].clone();
        if self.native_lever_a_user_override_sym(&target, method_sym) {
            return Resolved::Miss;
        }
        Resolved::Row(row)
    }

    /// Complete the `CallMethodMut` at `code.ops[ip]` with the lane's answer:
    /// the bookkeeping the full path performs for a native answer to a call
    /// with no argument sources left pending, then the result in place of the
    /// receiver and its arguments.
    // Cost: O(1).
    // Debug builds keep the full path's answer for a pure row instead (see
    // the module docs).
    pub(super) fn finish_method_site_lane(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        answer: SiteLaneAnswer,
    ) -> Result<(), RuntimeError> {
        self.method_site_lane_entry_bookkeeping(answer.row);
        // The one way the lane runs user code: settling a warning runs a
        // CONTROL handler inline.
        let warned = matches!(&answer.result, Err(e) if e.is_warn());
        match self.settle_native_warning(answer.result) {
            Ok(value) => {
                let base = self.stack.len() - answer.arity - 1;
                self.stack.truncate(base);
                self.stack.push(value);
                if warned {
                    // What the handler wrote to the caller's lexicals reaches
                    // their slots the way the full path's post-call drains put
                    // it there (`call_method_mut_site_around`); the entry guard
                    // (no pending writeback) says nothing about what the
                    // handler leaves behind. Without this, `$seen++` in
                    // `CONTROL { when CX::Warn { $seen++; .resume } }` was lost
                    // around a `@list.contains(...)` in release builds.
                    self.apply_pending_rw_writeback(code);
                    self.drain_pending_local_updates_after_call(code);
                } else {
                    // The caller-var writebacks still pending from earlier
                    // calls are claimed here exactly as the full path's
                    // post-call drain claims them (`apply_pending_rw_writeback`
                    // in `call_method_mut_site_around`). The list is
                    // retain-on-miss and keeps names no live frame owns (a
                    // module-scope `my` written from a closure), so declining
                    // the lane while it is non-empty turned the lane off for
                    // the rest of the process (#17331).
                    self.apply_pending_caller_var_writeback(code);
                }
                Ok(())
            }
            Err(e) => {
                self.sync_source_line(code, ip);
                self.record_call_resume_point(code, ip, &e);
                Err(e)
            }
        }
    }

    /// What every lane answer does before its result is settled: no argument
    /// sources left pending, an accessor-ref request consumed (an inert
    /// scalar receiver answered under one consumes it, as the full path
    /// does), and the call recorded as a pure native dispatch. Shared with
    /// `vm_builtin_site_call`, which answers a lane row without the stack.
    // Cost: O(1).
    #[inline]
    pub(super) fn method_site_lane_entry_bookkeeping(&mut self, row: RowId) {
        crate::vm::vm_stats::record_method_dispatch();
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.call_arg_source_slots.clear();
        self.accessor_ref().set(false);
        self.caches.ctor_lane_candidate = None;
        self.dispatch.method_dispatch_pure = true;
        if crate::vm::vm_stats::enabled() {
            self.record_method_site_lane_stats(row);
        }
    }

    /// The `MUTSU_VM_STATS` counters the full path's native completion records.
    #[cold]
    #[cfg_attr(debug_assertions, allow(dead_code))]
    fn record_method_site_lane_stats(&mut self, _row: RowId) {
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "native");
    }

    /// Debug builds: run the full path for the `CallMethodMut` at
    /// `code.ops[ip]` and assert it reaches the lane's answer (see the module
    /// docs). The full path's outcome is the one kept.
    #[cfg(debug_assertions)]
    pub(super) fn check_method_site_lane(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        answer: SiteLaneAnswer,
        full: Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        // A random answer (`rand`) differs between the two runs by design, and
        // rendering a lazy view of the receiver would reify it.
        if method_table::row(answer.row).flags.skips_cross_check() {
            return full;
        }
        let render = |r: Result<&Value, &RuntimeError>| match r {
            // The answer can be the receiver's own live node (`%(%x)`), which
            // another thread may restructure while this renders it (#13079).
            Ok(v) => {
                let _read =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, v);
                format!("ok:{}", crate::runtime::gist_value(v))
            }
            Err(e) => format!("err:{}", e.message),
        };
        // A row may answer with a resumable warning (`List.contains`, `.index`)
        // instead of a value: that is not an outcome yet, it settles at the
        // raise site (`settle_native_warning`, which `finish_method_site_lane`
        // and the full path both run). The full path has settled it by now, so
        // compare the value the warning resumes with. A CONTROL handler may
        // divert the settled call into an error; that is the handler's doing,
        // not a dispatch difference, and there is nothing to compare it with.
        let resumed = match &answer.result {
            Err(e) if e.is_warn() => e.return_value.as_ref(),
            _ => None,
        };
        let lane = resumed.map_or_else(|| render(answer.result.as_ref()), |v| render(Ok(v)));
        let full_rendered = match &full {
            Ok(()) => self
                .stack
                .last()
                .map_or_else(|| "<empty stack>".to_string(), |v| render(Ok(v))),
            Err(e) => render(Err(e)),
        };
        let diverted_by_handler = resumed.is_some() && full.is_err();
        // The two runs read the receiver twice. Once a second VM mutator thread
        // exists, another thread may change a shared container between them
        // (`@x.elems` while a sibling pushes, #11210): a different answer is
        // then the program's race, not a dispatch difference.
        let raced = crate::value::container_lock::multi_mutator_threads_live();
        debug_assert!(
            diverted_by_handler || raced || lane == full_rendered,
            "the method-table lane disagrees with the full call path for .{} \
             (row owner {}) at ip {ip} -- a probe the lane skips now claims this call\n  \
             lane: {lane:?}\n  full: {full_rendered:?}",
            method_table::row(answer.row).name(),
            method_table::row(answer.row).owner(),
        );
        let _ = code;
        full
    }
}

/// What the memo-miss half of the lane decided.
enum Resolved {
    /// The row that answers; remembered.
    Row(RowId),
    /// No row answers this method for this shape and arity in this registry
    /// generation; remembered, so later calls skip the lookup.
    Miss,
    /// Not answered at this site, for a reason of the site's own; not
    /// remembered.
    Skip,
}

/// The row bits a memo payload holds for a remembered miss.
const MISS_ROW_BITS: u16 = u16::MAX;

/// The memo payload: the row (or a miss) for a `receiver` called with `arity`
/// arguments.
pub(super) fn pack(receiver: Receiver, arity: usize, row: Option<RowId>) -> u32 {
    let row = row.map_or(MISS_ROW_BITS, RowId::to_bits);
    // `arity` is at most `MAX_LANE_ARITY`.
    (u32::from(arity as u8) << 24) | (u32::from(receiver.to_bits()) << 16) | u32::from(row)
}

/// Whether a memo payload was filled for `receiver` and `arity`.
pub(super) fn payload_matches(payload: u32, receiver: Receiver, arity: usize) -> bool {
    payload >> 16 == (u32::from(arity as u8) << 8) | u32::from(receiver.to_bits())
}

/// The row a memo payload remembers, `None` for a remembered miss.
pub(super) fn payload_row(payload: u32) -> Option<RowId> {
    let bits = payload as u16;
    (bits != MISS_ROW_BITS).then(|| RowId::from_bits(bits))
}

/// Whether `method` on `receiver` lists a `Match`'s captures. The branches
/// that inspect these names ahead of the native probe hand out the containers
/// of an array or a hash; a match has none, so its row is the full path's
/// answer.
// Cost: O(1).
fn lists_match_captures(receiver: Receiver, method: &str) -> bool {
    !receiver.type_object
        && matches!(receiver.shape, crate::value::DispatchShape::Match)
        && matches!(method, "values" | "kv" | "pairs" | "antipairs" | "list")
}
