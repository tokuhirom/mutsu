//! Remembered `is native` routines: a `CallFunc` site whose name resolved to
//! one goes to its built call without walking the call ladder again.
//!
//! Upstream NativeCall binds a native routine's `$!do`, so mutsu finds it as
//! a wrapped routine near the end of `exec_call_func_op_general`, behind every
//! name cache and lookup a call by name can need, and ADR-22471's intrinsic
//! ([`Interpreter::try_native_call_intrinsic`]) then does the call itself. The
//! way there cost as many instructions as the call (#22471).
//!
//! The site remembers the routine for one registry write generation, in the
//! word a builtin's route uses (`CompiledCode::native_call_sites`). That word
//! is shared by every thread running the code, and a thread starts at its
//! parent's generation (`runtime/registry_gen.rs`), while the routine value is
//! each interpreter's own. So the word holds an id no other site of the
//! process has, and each interpreter files the routine it reached itself under
//! that id: a thread that has not called the site yet finds nothing and takes
//! the general path once.
//!
//! What the name reaches can only change with that generation, except through what is
//! re-checked on each hit:
//!
//! - the package the code runs in;
//! - a lexical `&name`: a site whose code has a local or captured one is never
//!   remembered, and one in `env` must hold the remembered routine;
//! - the wrap chain, which must still be the single `$!do` body;
//! - an lvalue context and a pending `callsame` into the routine itself.
//!
//! Only a routine whose parameters are plain positionals is remembered, so
//! the arguments are the values themselves. A Junction (autothreading), a
//! Proxy and a Pair go down the general path, and so does whatever the
//! intrinsic declines (a wrong argument count, a callback, a return check).

use super::*;
use crate::runtime::dispatch_key;
use crate::value::routine_cell::DO_BODY_HANDLE;
use rustc_hash::FxHashMap;
use std::sync::atomic::{AtomicU32, Ordering};

/// The first site payload that names a native routine; those below it are the
/// builtin routes of `vm_native_call_site.rs`.
pub(super) const ROUTE_NATIVE_ROUTINE: u32 = 16;

/// The next unused site id.
static NEXT_SITE_ID: AtomicU32 = AtomicU32::new(ROUTE_NATIVE_ROUTINE);

/// A site payload no other site of this process has, or `None` once they have
/// run out (an id is never used again: a stale one would name another site's
/// routine).
// Cost: O(1), one atomic update.
fn next_site_id() -> Option<u32> {
    NEXT_SITE_ID
        .try_update(Ordering::Relaxed, Ordering::Relaxed, |id| id.checked_add(1))
        .ok()
}

/// Bound on remembered routines, for a program that keeps making new ones
/// without a declaration (`nativecast` signatures in a loop have no name).
const MAX_TARGETS: usize = 4096;

/// The routines native call sites of this interpreter reached, under one
/// registry write generation, by site id.
#[derive(Default)]
pub(crate) struct NativeRoutineTargets {
    generation: u64,
    targets: FxHashMap<u32, NativeRoutineTarget>,
}

#[derive(Clone)]
struct NativeRoutineTarget {
    /// The routine value a call by name reached, its role mixins included.
    routine: Value,
    /// The package the calling code ran in.
    package: Symbol,
}

impl Interpreter {
    /// Answer a `CallFunc` whose site remembers a native routine, or `None`
    /// (with the stack untouched) to take the general path.
    // Cost: O(a + r) besides the FFI call, a = arguments, r = role attributes
    // of the routine; O(1) on a site that remembers none.
    pub(super) fn try_native_routine_site(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
    ) -> Option<Result<(), RuntimeError>> {
        let generation = self.types.registry_write_generation();
        let site_id = code
            .native_call_sites
            .cached(code.constants.len(), name_idx as usize, generation)
            .filter(|payload| *payload >= ROUTE_NATIVE_ROUTINE)?;
        let memo = &self.caches.native_routine_targets;
        if memo.generation != generation {
            return None;
        }
        let NativeRoutineTarget { routine, package } = memo.targets.get(&site_id)?.clone();
        let name_sym = code.const_sym(name_idx);
        if self.in_lvalue_assignment
            || self.dispatch.wrap_skip_once.is_some()
            || self.current_package_sym() != package
            || !self.env_amp_is_routine(name_sym, &routine)
        {
            return None;
        }
        let start = self.stack.len().checked_sub(arity as usize)?;
        let args = self.plain_call_args(code, name_sym, self.stack[start..].to_vec());
        if args.iter().any(|arg| {
            arg.is_any_pair_value()
                || arg.is_proxy_value()
                || super::vm_call_autothread::unwrap_junction_value(arg).is_some()
        }) {
            return None;
        }
        let chain = {
            let inner = crate::value::peel_mixins(&routine).0;
            let ValueView::Sub(data) = inner.view() else {
                return None;
            };
            self.wrap_chain_of(&data)?
        };
        let [(DO_BODY_HANDLE, body)] = chain.as_slice() else {
            return None;
        };
        if let Err(error) = self.reify_map_grep_seq_args(&args) {
            self.stack.truncate(start);
            return Some(Err(error));
        }
        loan_env!(self, set_pending_callsite_line(None));
        self.dispatch.set_pending_call_arg_sources(None);
        let result = self.try_native_call_intrinsic(&routine, body, &args)?;
        self.stack.truncate(start);
        Some(result.map(|value| {
            self.apply_pending_rw_writeback(code);
            self.stack.push(value);
        }))
    }

    /// Remember that the `CallFunc` of constant `name_idx` reached the wrapped
    /// routine `routine`, when it is a native routine a later call of the site
    /// can go to directly. `generation` is the registry write generation read
    /// before the call, so a call that itself declared something is not
    /// remembered.
    // Cost: O(p + v), p = parameters of the routine, v = free variables of
    // `code`; paid by calls the site has no memo for.
    pub(super) fn note_native_routine_site(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        routine: Value,
        generation: u64,
    ) {
        if self.types.registry_write_generation() != generation {
            return;
        }
        // A site that holds a memo keeps it: its call was one the memo does
        // not take (a callback, another package). Only a routine another
        // thread remembered is still to be filed here, under the site's id.
        let known_id =
            code.native_call_sites
                .cached(code.constants.len(), name_idx as usize, generation);
        let memo = &self.caches.native_routine_targets;
        if known_id.is_some_and(|id| {
            id < ROUTE_NATIVE_ROUTINE
                || (memo.generation == generation && memo.targets.contains_key(&id))
        }) {
            return;
        }
        let name_sym = code.const_sym(name_idx);
        let amp_sym = dispatch_key::amp_sym(name_sym);
        let routine = routine.into_descalarized();
        let direct = {
            let inner = crate::value::peel_mixins(&routine).0;
            let ValueView::Sub(data) = inner.view() else {
                return;
            };
            matches!(
                self.wrap_chain_of(&data).as_deref(),
                Some([(DO_BODY_HANDLE, _)])
            ) && data.param_defs.iter().all(|pd| {
                !pd.named
                    && !pd.slurpy
                    && !pd.double_slurpy
                    && !pd.sigilless
                    && !pd.traits.iter().any(|t| t == "rw" || t == "raw")
            })
        };
        if !direct
            || !code.local_slots_of(amp_sym).is_empty()
            || code.free_var_syms.contains(&amp_sym)
            || !self.env_amp_is_routine(name_sym, &routine)
        {
            return;
        }
        let package = self.current_package_sym();
        let memo = &mut self.caches.native_routine_targets;
        if memo.generation != generation {
            memo.generation = generation;
            memo.targets.clear();
        }
        if memo.targets.len() >= MAX_TARGETS {
            return;
        }
        let Some(site_id) = known_id.or_else(next_site_id) else {
            return;
        };
        memo.targets
            .insert(site_id, NativeRoutineTarget { routine, package });
        if known_id.is_none() {
            code.native_call_sites.remember(
                code.constants.len(),
                name_idx as usize,
                generation,
                site_id,
            );
        }
    }

    /// Whether `env` binds `&name` to `routine` itself, or not at all.
    // Cost: O(1), one env probe.
    fn env_amp_is_routine(&self, name: Symbol, routine: &Value) -> bool {
        let Some(bound) = self.env().get_sym(dispatch_key::amp_sym(name)) else {
            return true;
        };
        let bound = crate::value::peel_mixins(&bound.deref_container()).0;
        let routine = crate::value::peel_mixins(routine).0;
        match (bound.view(), routine.view()) {
            (ValueView::Sub(bound), ValueView::Sub(routine)) => bound.id == routine.id,
            _ => false,
        }
    }
}
