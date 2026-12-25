//! The answers a method-call site inline cache entry (`vm_method_site_ic`)
//! gives, shared by the stack lanes, which read the receiver and arguments
//! from the operand stack, and the borrowed call (`vm_borrowed_call`,
//! ADR-19599 D1), which reads them from their local slots.
//!
//! Each function takes the operands as `&Value`/`&[Value]` and keeps none of
//! them, so either caller may lend operands it owns elsewhere.

use super::vm_method_site_ic::MethodSiteIcAction;
#[cfg(feature = "jit")]
use super::vm_method_site_ic::{KernelSiteEntry, site_shape};
use super::*;

impl Interpreter {
    /// The entries of the sites at `code.ops[start..end]` that answer with a
    /// planned call whose plan carries a method kernel, current under the
    /// registry generations now: what a JIT arm may replay.
    // Cost: O(t), t = site-table entries (at most METHOD_SITE_IC_CAPACITY);
    // once per JIT compilation.
    #[cfg(feature = "jit")]
    pub(super) fn method_site_ic_kernel_entries(
        &self,
        code: &CompiledCode,
        start: usize,
        end: usize,
    ) -> Vec<KernelSiteEntry> {
        let addr = code as *const CompiledCode as usize;
        let method_generation = self.types.registry().method_generation;
        let write_generation = self.types.registry_write_generation();
        let mut out = Vec::new();
        for (&(site, ip, _), entry) in &self.caches.method_site_ic {
            let at = ip as usize;
            if site != addr
                || at < start
                || at >= end
                || entry.method_generation != method_generation
                || entry.write_generation != write_generation
            {
                continue;
            }
            if let MethodSiteIcAction::Plan { arg_keys, plan } = &entry.action
                && (plan.kernel.is_some() || plan.spec.may_become_leaf())
                // A JIT arm replays on the type keys alone, past no guard.
                && plan.where_guard.is_none()
                && !plan.per_call_args
                && site_shape(code, at).is_some_and(|(method, _, _)| method == entry.method)
            {
                out.push(KernelSiteEntry {
                    ip,
                    class: entry.class,
                    method_generation,
                    write_generation,
                    arg_keys: std::sync::Arc::clone(arg_keys),
                    plan: std::sync::Arc::clone(plan),
                });
            }
        }
        out
    }

    /// The entry the site `key` holds for a receiver of class `class_name`
    /// calling `method`, with the registry write generation it was recorded
    /// under, when the process gates and the method generation still let it
    /// answer. Shared by the stack lanes and the borrowed call
    /// (`vm_borrowed_call`).
    // Cost: O(1): one hash probe and two generation reads.
    pub(super) fn method_site_ic_entry(
        &self,
        key: (usize, u32),
        class_name: Symbol,
        method: Symbol,
    ) -> Option<(MethodSiteIcAction, u64)> {
        let entry = self
            .caches
            .method_site_ic
            .get(&(key.0, key.1, class_name))?;
        if entry.class != class_name || entry.method != method {
            return None;
        }
        // A replayed plan or an accessor read (`method_site_ic_gates_clear_for_replay`);
        // the borrowed call and the proxy lane test the full gate first.
        if !self.method_site_ic_gates_clear_for_replay()
            || self.types.registry().method_generation != entry.method_generation
        {
            return None;
        }
        Some((entry.action.clone(), entry.write_generation))
    }

    /// The value an `Accessor` entry answers for `receiver` at the call at
    /// `code.ops[ip]` (whose site key and receiver class are `entry_key`).
    /// `None`: the lane declines, and only the entry's lane slot may have
    /// been filled in.
    // Cost: O(1): at most one lane probe and one slot read.
    pub(super) fn method_site_ic_accessor_value(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        entry_key: ((usize, u32), Symbol),
        slot: Option<(u32, u32)>,
        (method, arity): (Symbol, usize),
        receiver: &Value,
    ) -> Option<Value> {
        if arity != 0 || self.types.method_wrapped_on(entry_key.1, method) {
            return None;
        }
        self.sync_source_line(code, ip);
        let (layout_id, lane_entry) = match slot {
            Some(slot) => slot,
            None => {
                // First hit: keep the lane's entry with the site.
                let slot = self.accessor_lane_entry_of(method, receiver)?;
                let ((site, op), class) = entry_key;
                if let Some(entry) = self.caches.method_site_ic.get_mut(&(site, op, class)) {
                    entry.action = MethodSiteIcAction::Accessor(Some(slot));
                }
                slot
            }
        };
        self.accessor_lane_read(receiver, layout_id, lane_entry)
    }

    /// The exit bookkeeping of an answered `Accessor` entry.
    // Cost: O(1).
    pub(super) fn method_site_ic_accessor_exit(&mut self, mutating: bool) {
        self.dispatch.set_pending_call_arg_sources(None);
        if mutating {
            self.dispatch.call_arg_source_slots.clear();
        }
        self.caches.ctor_lane_candidate = None;
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether a `Plan` entry recorded under `write_generation` may still be
    /// replayed for `method` on a receiver of class `class`.
    // Cost: O(1).
    pub(super) fn method_site_ic_plan_current(
        &self,
        class: Symbol,
        method: Symbol,
        write_generation: u64,
    ) -> bool {
        self.registry_write_generation() == write_generation
            && !self.method_wrapped_on(class, method)
    }
}
