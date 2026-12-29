//! The plain call front (ADR-23021): a positional `CallFunc` whose callee's
//! direct-mapped dispatch slot carries a plain verdict runs the callee's
//! native kernel, TRIR body or light bind without re-asking the ordinary
//! path's probe chain. A body the name-keyed cache owns (compiled on the fly: a
//! sub that `MAIN` or a callback calls) has a slot with no address
//! ([`CallIcSlot::CACHE_OWNED`]), and the front takes it from that cache.
//!
//! The verdict is name-keyed (ADR-23021 D2): the ordinary path records it in
//! the `call_ic` slot right after it ran the call that way itself
//! ([`Interpreter::note_plain_call_verdict`]), so every probe that depends
//! only on the name (an `nqp::` op or atomic helper, a qualified name, an
//! increment operator, `callsame`/`nextsame`, the index-assign name, the
//! unit-scoped routine sets) answered "nothing special" then. It stays valid
//! while the slot's epoch (bumped by every resolution change) and the two
//! world generations it recorded hold. What the verdict cannot vouch for is
//! asked here on every call: the site's own facts (owed arguments, named or
//! slipped arguments, a lexical routine of the name in the site's code), the
//! running frame (a frame-activation `&name`, a parked task), the world-wide
//! sets and latches that are not folded into the epoch, and the arguments.
//! Any "no" returns `None` with nothing touched, and the call takes the
//! ordinary path.

use super::*;
use crate::opcode::{CallIcSlot, StaticArgTypes};
use crate::runtime::StaticCallSite;
use crate::runtime::call_site::CallSite;
use crate::symbol::Symbol;

/// What a plain verdict rests on ([`Interpreter::plain_call_stamp`]).
#[derive(Clone, Copy)]
pub(super) struct PlainStamp {
    fns_id: u64,
    epoch: u64,
    world_gen: u64,
}

/// Whether the front may run (`MUTSU_PLAIN_CALL=off` turns it off).
// Cost: O(1).
#[inline]
fn plain_call_front_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| {
        !crate::opcode::frame_needs::full_frames()
            && !matches!(std::env::var("MUTSU_PLAIN_CALL").ok().as_deref(), Some(v)
            if v == "0" || v.eq_ignore_ascii_case("off"))
    })
}

impl Interpreter {
    /// The world stamp a plain verdict holds (ADR-23021 D2): the module
    /// visibility, unit-private names and wrap tables generations. Each only
    /// grows, so their sum is unchanged exactly when none of them changed.
    // Cost: O(1), three atomic loads.
    #[inline]
    pub(super) fn plain_call_world_gen(&self) -> u64 {
        self.module
            .world
            .module_visibility
            .generation()
            .wrapping_add(self.module.world.unit_private_names.generation())
            .wrapping_add(self.dispatch.wraps.generation())
    }

    /// What a plain verdict about to be earned under the table `fns_id` rests
    /// on: that table (or [`CallIcSlot::CACHE_OWNED`]), the dispatch cache's
    /// epoch and the world stamp.
    // Cost: O(1), three atomic loads.
    #[inline]
    pub(super) fn plain_call_stamp(&self, fns_id: u64) -> PlainStamp {
        PlainStamp {
            fns_id,
            epoch: self.pos_light_ic_epoch,
            world_gen: self.plain_call_world_gen(),
        }
    }

    /// Record that the call of `name` under `pkg` just ran its callee as
    /// `kind` on the ordinary path, every name-keyed probe having answered
    /// "nothing special" (ADR-23021 D2) while `stamp` held. Nothing is
    /// recorded when the body changed what the stamp holds, or when the slot
    /// of a table's body no longer has that resolution.
    // Cost: O(1).
    #[inline]
    pub(super) fn note_plain_call_verdict(
        &mut self,
        name: Symbol,
        pkg: Symbol,
        stamp: PlainStamp,
        kind: u8,
    ) {
        // A name the ordinary path answers per site rather than per name is
        // never plain: a qualified name's visibility depends on where the
        // call is, and the other names are claimed by the probes ahead of
        // the cache (`light_cache_callee` refuses the same set).
        if crate::qualified::is_qualified(name)
            || name.flags()
                & (crate::symbol::flags::NQP_OP | crate::symbol::flags::NATIVE_ATOMIC_HELPER)
                != 0
            || name == crate::symbol::wk::callsame()
            || name == crate::symbol::wk::nextsame()
            || crate::runtime::native_increment_dispatch::IncrementOp::from_routine_name(
                name.as_str(),
            )
            .is_some()
        {
            return;
        }
        let PlainStamp {
            fns_id,
            epoch,
            world_gen,
        } = stamp;
        if epoch != self.pos_light_ic_epoch || world_gen != self.plain_call_world_gen() {
            return;
        }
        let slot = &mut self.call_ic[CallIcSlot::way(name)];
        if fns_id == CallIcSlot::CACHE_OWNED {
            *slot = CallIcSlot {
                epoch,
                fns_id,
                target: 0,
                name: name.id(),
                pkg: pkg.id(),
                plain: kind,
                world_gen,
            };
        } else if slot.epoch == epoch
            && slot.fns_id == fns_id
            && slot.name == name.id()
            && slot.pkg == pkg.id()
        {
            slot.plain = kind;
            slot.world_gen = world_gen;
        }
    }

    /// Run a positional `CallFunc` through its plain verdict (ADR-23021 D3).
    /// `None`: the front declined and changed nothing.
    // Cost: O(a) checks plus the callee's body, a = arguments.
    pub(super) fn try_plain_call_front(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        arg_sources_idx: Option<u32>,
        static_arg_types: StaticArgTypes,
        compiled_fns: &CompiledFns,
    ) -> Option<Result<(), RuntimeError>> {
        if !(code.lexical_routines.is_empty() && code.block_lexical_routines.is_empty())
            && plain_call_front_enabled()
            && let Some(done) = self.try_frame_lexical_front(
                code,
                name_idx,
                arity,
                arg_sources_idx,
                static_arg_types,
                compiled_fns,
            )
        {
            return Some(done);
        }
        let name_sym = code.const_sym(name_idx);
        let way = CallIcSlot::way(name_sym);
        if self.call_ic[way].plain == CallIcSlot::PLAIN_NONE
            || self.call_ic[way].name != name_sym.id()
            || !plain_call_front_enabled()
            // Site facts the verdict cannot vouch for.
            || static_arg_types.owed_arg_consumer()
            || static_arg_types.owed_arg_result()
            || !self.async_state.task_park.active.is_empty()
        {
            return None;
        }
        // The world changes the ordinary path would see first.
        self.sync_world_wraps();
        self.sync_world_tokens();
        if self.caches.pos_light_call_cache_gen != self.caches.fn_resolve_gen {
            self.bump_pos_light_ic_epoch();
            self.caches.pos_light_call_cache_gen = self.caches.fn_resolve_gen;
            return None;
        }
        let slot = self.call_ic[way];
        let pkg_sym = self.current_package_sym();
        if slot.epoch != self.pos_light_ic_epoch
            || (slot.fns_id != compiled_fns.id() && slot.fns_id != CallIcSlot::CACHE_OWNED)
            || slot.pkg != pkg_sym.id()
            || slot.world_gen != self.plain_call_world_gen()
        {
            return None;
        }
        // World-wide sets and latches outside the epoch.
        if code.may_declare_static_view_routine()
            || self.name_caches_skipped(name_sym)
            || (!self.dispatch.empty_sig_proto_names.is_empty()
                && self.dispatch.empty_sig_proto_names.contains(&name_sym))
        {
            return None;
        }
        // The site's own shape, and the running frame.
        let kinds = crate::vm::vm_call_helpers::stack_arg_kinds(code, arg_sources_idx);
        let arity = arity as usize;
        if kinds.named
            || kinds.slip
            || self.stack.len() < arity
            || code.lexical_routine_at(name_idx).is_some()
            || (self.env().chain_has_static_link()
                && self.env().frame_activation_binds_routine(
                    crate::vm::vm_value_helpers::const_str(code, name_idx),
                ))
        {
            return None;
        }
        let owned;
        let cf: &Arc<CompiledFunction> = if slot.fns_id == CallIcSlot::CACHE_OWNED {
            // The body may be dropped from the cache while it runs.
            let generation = self.caches.fn_resolve_gen;
            owned = match self
                .caches
                .pos_light_call_cache
                .get(generation, &(name_sym, pkg_sym))
            {
                Some(crate::runtime::PosLightTarget::Otf { cf }) => Arc::clone(cf),
                _ => return None,
            };
            &owned
        } else {
            // SAFETY: the slot's `fns_id` equals this table's (checked above,
            // and it is not `CACHE_OWNED`), which proves the address was taken
            // from this very table and that the table has not been mutated
            // since (every mutating entry point re-draws the id), as at
            // `call_ic_hit`'s use in `exec_call_func_op_inner`. The referent
            // lives as long as the borrow of `compiled_fns`.
            unsafe {
                super::vm_call_func_ops::ic_target(
                    compiled_fns,
                    slot.target as *const Arc<CompiledFunction>,
                )
            }
        };
        self.debug_check_plain_front(code, name_idx, arg_sources_idx, compiled_fns, cf);
        // A body compiled on the fly declares the subs nested in it from its
        // own table, which the caller's does not hold.
        let compiled_fns = match cf.compiled_fns.as_deref() {
            Some(own) if slot.fns_id == CallIcSlot::CACHE_OWNED => own,
            _ => compiled_fns,
        };
        let result = match slot.plain {
            CallIcSlot::PLAIN_KERNEL => self.plain_front_kernel(cf, name_sym, pkg_sym, arity)?,
            CallIcSlot::PLAIN_TRIR => self.plain_front_trir(code, cf, arity, compiled_fns)?,
            CallIcSlot::PLAIN_LIGHT => {
                let site = CallSite::of_op(
                    StaticCallSite::of(code, static_arg_types),
                    arg_sources_idx,
                    kinds,
                    // Only multi-candidate ranking reads the literal mask.
                    0,
                );
                self.plain_front_light(code, (cf, name_sym), arity, &site, compiled_fns)?
            }
            _ => return None,
        };
        crate::vm::vm_stats::record_function_dispatch();
        match result {
            Ok(value) => {
                self.stack.push(value);
                self.drain_and_reconcile_after_cached_call(code);
                Some(Ok(()))
            }
            Err(e) => Some(Err(e)),
        }
    }

    /// The kernel half of the front: [`Self::kernel_for_call`]'s guards that
    /// a call can change, then the native run.
    // Cost: O(a) argument unboxing plus the native run.
    #[cfg(feature = "jit")]
    fn plain_front_kernel(
        &mut self,
        cf: &CompiledFunction,
        name_sym: Symbol,
        pkg_sym: Symbol,
        arity: usize,
    ) -> Option<Result<Value, RuntimeError>> {
        use std::sync::atomic::Ordering::Relaxed;
        if !super::vm_kernel::kernels_enabled() {
            return None;
        }
        let kslot = &cf.code.jit.kernel;
        if kslot.disabled.load(Relaxed) {
            return None;
        }
        let Some(Some(info)) = kslot.info.get() else {
            return None;
        };
        let info = *info;
        if info.arity as usize != arity
            || crate::vm::vm_jit::user_infix_declared()
            // A wrap of the callee, or a scope routine prototype, moves the
            // wrap tables' generation, which the verdict's world stamp holds.
            || crate::runtime::wrap_tables::inlined_routine_rewrapped()
            || info
                .self_name
                .is_some_and(|s| s != name_sym || cf.package_sym() != pkg_sym)
        {
            return None;
        }
        self.enter_kernel_with(cf, info, arity).map(Ok)
    }

    #[cfg(not(feature = "jit"))]
    fn plain_front_kernel(
        &mut self,
        _cf: &CompiledFunction,
        _name_sym: Symbol,
        _pkg_sym: Symbol,
        _arity: usize,
    ) -> Option<Result<Value, RuntimeError>> {
        None
    }

    /// The TRIR half of the front: the ordinary path's TRIR admission (its
    /// scope-prototype check is the wrap tables' generation in the verdict's
    /// world stamp), with
    /// a junction (auto-threading) or a Pair (a callsite-line marker, or an
    /// argument the ordinary path inspects first) sending the call there.
    // Cost: O(a) checks plus the TRIR body.
    fn plain_front_trir(
        &mut self,
        code: &CompiledCode,
        cf: &CompiledFunction,
        arity: usize,
        compiled_fns: &CompiledFns,
    ) -> Option<Result<Value, RuntimeError>> {
        // A kernel not yet known absent may still compile: the ordinary path
        // counts the calls that make it hot, so it keeps the call until then.
        if cf.trir.is_none()
            || !Self::kernel_known_absent(cf)
            || (cf.param_defs.is_empty() && !crate::vm::vm_call_zero_param::zero_param_trir_ok(cf))
        {
            return None;
        }
        let start = self.stack.len() - arity;
        if self.stack[start..]
            .iter()
            .any(|v| v.passes_junction() || v.is_any_pair_value())
        {
            return None;
        }
        self.try_call_trir(cf, start, Some(code), compiled_fns)
    }

    /// The light half of the front: the ordinary path's light admission, for a
    /// routine with neither a kernel nor a TRIR body, which that path tries
    /// first. A junction or a Pair sends the call there.
    // Cost: O(a) checks plus the light call.
    fn plain_front_light(
        &mut self,
        code: &CompiledCode,
        (cf, name_sym): (&CompiledFunction, Symbol),
        arity: usize,
        site: &CallSite,
        compiled_fns: &CompiledFns,
    ) -> Option<Result<Value, RuntimeError>> {
        if cf.trir.is_some() || !Self::kernel_known_absent(cf) || cf.param_defs.is_empty() {
            return None;
        }
        let start = self.stack.len() - arity;
        if self.stack[start..].iter().any(|v| {
            v.passes_junction()
                || v.is_any_pair_value()
                || super::vm_call_helpers::bound_proxy(v).is_some()
        }) || !self.cached_light_args_admitted(code, cf, start, false)
        {
            return None;
        }
        Some(self.call_compiled_function_positional_light_at(
            cf,
            start,
            compiled_fns,
            (name_sym.as_str(), name_sym),
            Some(code),
            site,
        ))
    }

    /// What the light bind of a cached body `cf` still has to ask of each
    /// call's own arguments `stack[start..]`, the last of them a callsite-line
    /// marker when `marker`. The cache is keyed by name, so one entry serves
    /// every arity and argument shape its call sites use. Each question is one
    /// bool test for a routine it does not concern.
    // Cost: O(a), a = arguments.
    #[inline]
    pub(super) fn cached_light_args_admitted(
        &self,
        code: &CompiledCode,
        cf: &CompiledFunction,
        start: usize,
        marker: bool,
    ) -> bool {
        use crate::vm::{
            vm_call_eligibility as eligibility, vm_light_aggregate_params as aggregate,
        };
        let args = &self.stack[start..];
        // A default the const-fill precompute could not represent: the light
        // bind has no value for the parameter a shorter call omits.
        (!cf.light_full_arity_only
            || eligibility::positional_light_full_arity_call(cf, args.len() - marker as usize, args))
            // ADR-0109: an `is rw` parameter's alias-capability.
            && eligibility::positional_light_rw_args_admitted(cf, args)
            // A plain `@x`/`%x` parameter's argument shape.
            && aggregate::positional_light_aggregate_args_admitted(cf, args)
            // A sigilless `\x` parameter's (`vm_call_light_sigilless.rs`).
            && self.positional_light_sigilless_args_admitted(cf, args, Some(code))
            // A user-typed parameter's (`vm_call_light_nominal.rs`, ADR-22584).
            && self.light_nominal_args_admitted(cf, args, true)
    }

    /// ADR-23021 D4: in debug builds, a front hit re-derives the probes the
    /// front skipped (`light_cache_callee` asks the whole name-keyed chain)
    /// and checks that the ordinary path would reach the same body.
    // Cost: O(1) in release; the ordinary probe chain in debug builds.
    #[inline]
    fn debug_check_plain_front(
        &mut self,
        _code: &CompiledCode,
        _name_idx: u32,
        _arg_sources_idx: Option<u32>,
        _compiled_fns: &CompiledFns,
        _cf: &Arc<CompiledFunction>,
    ) {
        #[cfg(debug_assertions)]
        {
            let name_sym = _code.const_sym(_name_idx);
            assert!(
                super::vm_index_assign_method_site::index_assign_method_form(name_sym).is_none(),
                "ADR-23021: plain call front taken for the index-assign builtin",
            );
            #[cfg(feature = "jit")]
            {
                let ordinary =
                    self.light_cache_callee(_code, _name_idx, _arg_sources_idx, _compiled_fns);
                assert!(
                    ordinary
                        .as_ref()
                        .is_some_and(|(cf, _, _)| Arc::ptr_eq(cf, _cf)),
                    "ADR-23021: plain call front for `{}` reached a body the ordinary path would not",
                    name_sym.as_str(),
                );
            }
        }
    }
}
