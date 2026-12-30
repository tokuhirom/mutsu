//! The method a compiled body's call site last called (ADR-22989 N4): the
//! next call with the same receiver class and argument types goes to it
//! without asking the site cache, the wrap tables and the plan table again.
//!
//! An entry holds what those answers depend on. The registry write
//! generation covers every declaration, mixin and `.wrap` on any thread
//! (`registry_write_generation`), and its values are never reused, so an
//! entry of an older registry cannot match. Under one generation the plan
//! follows from the receiver's class, the method and the argument types,
//! which are compared. What the plan asks of the site itself (no named
//! argument, sources it may read) was asked when the entry was made, and a
//! site's key is never reused.

use super::vm_method_call_plan::MethodCallPlan;
use super::vm_spec_exec::SpecStack;
use super::*;
use std::sync::Arc;

/// Sets of the table; a site whose entries another one took asks in full.
const SETS: usize = 128;

/// Entries of a set, latest first: a recursive method often alternates
/// between two argument tuples (a node and the type object that ends the
/// chain).
const WAYS: usize = 2;

/// The positional arguments an entry can hold the types of.
const MAX_ARGS: usize = 3;

/// The table, empty until the first entry.
#[derive(Debug, Default)]
pub(crate) struct SpecCallMemo {
    entries: Vec<Option<SpecCallMemoEntry>>,
}

#[derive(Debug, Clone)]
pub(super) struct SpecCallMemoEntry {
    /// The site (the caller's `SpecBody::id`, body op).
    site: (u64, u16),
    pub(super) generation: u64,
    pub(super) class: Symbol,
    method: Symbol,
    arity: u8,
    arg_keys: [Option<Symbol>; MAX_ARGS],
    /// The kinds (`spec_profile::observed_kind`) of the arguments the entry
    /// was made for, and whether they passed the frame's argument gate.
    #[cfg(feature = "jit")]
    arg_kinds: [u32; MAX_ARGS],
    #[cfg(feature = "jit")]
    args_ok: bool,
    pub(super) plan: Arc<MethodCallPlan>,
}

#[cfg(feature = "jit")]
impl SpecCallMemoEntry {
    /// The arguments' type keys, one per argument.
    // Cost: O(1).
    pub(super) fn arg_keys(&self) -> &[Option<Symbol>] {
        &self.arg_keys[..usize::from(self.arity)]
    }

    /// The arguments' kinds, when they passed the frame's argument gate.
    // Cost: O(1).
    pub(super) fn passed_kinds(&self) -> Option<&[u32]> {
        self.args_ok
            .then(|| &self.arg_kinds[..usize::from(self.arity)])
    }
}

/// The first entry of the site's set.
// Cost: O(1).
#[inline]
fn set_of((body, at): (u64, u16)) -> usize {
    (body as usize)
        .wrapping_mul(37)
        .wrapping_add(usize::from(at))
        % SETS
        * WAYS
}

impl Interpreter {
    /// The plan the site `site` last called through, when it is still the
    /// plan of `method` on the operands on top of `stack` (the receiver under
    /// `n` arguments).
    // Cost: O(n), at most `WAYS` entries compared.
    #[inline]
    pub(super) fn spec_call_memo_get(
        &self,
        site: (u64, u16),
        method: Symbol,
        n: usize,
        stack: &SpecStack,
    ) -> Option<Arc<MethodCallPlan>> {
        let first = set_of(site);
        let set = self
            .caches
            .spec_call_memo
            .entries
            .get(first..first + WAYS)?;
        let class = stack.peek(n)?.plain_instance_class()?;
        let args = stack.top(n)?;
        let entry =
            set.iter().flatten().find(|entry| {
                entry.site == site
                    && entry.method == method
                    && usize::from(entry.arity) == n
                    && entry.class == class
                    && entry.arg_keys.iter().zip(args).all(|(key, arg)| {
                        super::vm_method_site_ic::site_ic_simple_arg_key(arg) == *key
                    })
            })?;
        let current = self.types.registry_write_generation() == entry.generation
            && self.method_site_ic_gates_clear_for_replay();
        current.then(|| Arc::clone(&entry.plan))
    }

    /// What the table would hold for a call of `method` on `target` with
    /// `args` through `plan`. `None` for a plan that asks more of each call
    /// than its operands' types (a `where`).
    // Cost: O(a), a = arguments.
    pub(super) fn spec_call_memo_entry(
        &mut self,
        site: (u64, u16),
        method: Symbol,
        target: &Value,
        args: &[Value],
        plan: &Arc<MethodCallPlan>,
    ) -> Option<SpecCallMemoEntry> {
        if args.len() > MAX_ARGS
            || plan.where_guard.is_some()
            || plan.per_call_args
            || Self::renders_receiver_elements(method.as_str())
        {
            return None;
        }
        let class = target.plain_instance_class()?;
        let mut arg_keys = [None; MAX_ARGS];
        for (key, arg) in arg_keys.iter_mut().zip(args) {
            *key = Some(super::vm_method_site_ic::site_ic_simple_arg_key(arg)?);
        }
        #[cfg(feature = "jit")]
        let arg_kinds = {
            let mut kinds = [crate::opcode::spec_profile::KIND_OTHER; MAX_ARGS];
            for (kind, arg) in kinds.iter_mut().zip(args) {
                *kind = crate::opcode::spec_profile::observed_kind(arg);
            }
            kinds
        };
        Some(SpecCallMemoEntry {
            site,
            generation: self.types.registry_write_generation(),
            class,
            method,
            arity: args.len() as u8,
            arg_keys,
            #[cfg(feature = "jit")]
            arg_kinds,
            #[cfg(feature = "jit")]
            args_ok: self.lean_args_ok(&plan.def, plan.arg_types(), args),
            plan: Arc::clone(plan),
        })
    }

    /// The entry the site `site` of a call of `method` with `n` arguments last
    /// used, when it is of the present registry.
    // Cost: O(1).
    #[cfg(feature = "jit")]
    pub(super) fn spec_call_memo_settled(
        &self,
        site: (u64, u16),
        method: Symbol,
        n: usize,
    ) -> Option<&SpecCallMemoEntry> {
        let first = set_of(site);
        let set = self
            .caches
            .spec_call_memo
            .entries
            .get(first..first + WAYS)?;
        set.iter().flatten().find(|entry| {
            entry.site == site
                && entry.method == method
                && usize::from(entry.arity) == n
                && entry.generation == self.types.registry_write_generation()
        })
    }

    /// Remember `entry` for its site.
    // Cost: O(1); the first entry allocates the table.
    pub(super) fn spec_call_memo_set(&mut self, entry: SpecCallMemoEntry) {
        let entries = &mut self.caches.spec_call_memo.entries;
        if entries.is_empty() {
            entries.resize(SETS * WAYS, None);
        }
        let first = set_of(entry.site);
        entries.swap(first, first + 1);
        entries[first] = Some(entry);
    }
}
