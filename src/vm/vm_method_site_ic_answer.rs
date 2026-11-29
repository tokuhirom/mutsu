//! The answers a method-call site inline cache entry (`vm_method_site_ic`)
//! gives, shared by the stack lanes, which read the receiver and arguments
//! from the operand stack, and the borrowed call (`vm_borrowed_call`,
//! ADR-19599 D1), which reads them from their local slots.
//!
//! Each function takes the operands as `&Value`/`&[Value]` and keeps none of
//! them, so either caller may lend operands it owns elsewhere.

use super::vm_method_site_ic::MethodSiteIcAction;
use super::*;

impl Interpreter {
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
        if !self.method_site_ic_gates_clear()
            || self.registry().method_generation != entry.method_generation
        {
            return None;
        }
        Some((entry.action.clone(), entry.write_generation))
    }

    /// Whether a `Plan` entry recorded under `write_generation` may still be
    /// replayed for `method`.
    // Cost: O(1).
    pub(super) fn method_site_ic_plan_current(
        &self,
        method: Symbol,
        write_generation: u64,
    ) -> bool {
        self.registry_write_generation() == write_generation
            && !self.registry().method_name_ever_wrapped(method.as_str())
    }

    /// The value an `Accessor` entry answers for `receiver` at the call at
    /// `code.ops[ip]` (whose site key and receiver class are `entry_key`).
    /// `None`: the lane declines, and only the entry's lane slot may have
    /// been filled in.
    // Cost: O(1): at most one lane probe and one slot read.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn method_site_ic_accessor_value(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        entry_key: ((usize, u32), Symbol),
        slot: Option<(u32, u32)>,
        method: Symbol,
        arity: usize,
        receiver: &Value,
    ) -> Option<Value> {
        if arity != 0 || self.has_any_wrap_chains() {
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
        self.set_pending_call_arg_sources(None);
        if mutating {
            self.pending_call_arg_source_slots.clear();
        }
        self.caches.ctor_lane_candidate = None;
    }
}
