//! `Class.new(k => v, ...)` in a specialized body (ADR-22739 S3): the
//! construction the call site's own lanes make, replayed from the body's
//! value stack.
//!
//! The Pair-free lane (`try_ctor_lane_kv_at_site`) answers a class whose
//! construction runs no BUILD or TWEAK; the default-constructor lane
//! (`run_ctor_lane`, the early form's replay) answers one that does, from
//! the Pairs the site would build. Either is the call's whole work once its
//! memo holds, and either runs the same native construction the full
//! `CallMethodMut` chain ends in. A miss stops the run, and the frame runs
//! the op itself, which records the memos for the next call.

use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_run::SpecStores;
use super::*;

impl Interpreter {
    /// The construction at body op `at` with `arity` named values on
    /// `stack` under the class. `None` before it ran.
    // Cost: O(a + n) beyond any BUILD/TWEAK, a = arguments, n = attributes.
    pub(super) fn spec_new(
        &mut self,
        run: &SpecRun<'_>,
        (at, arity): (u16, u8),
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        let n = usize::from(arity);
        let body = run.body;
        let OpCode::CallMethodMut { named_spec_idx, .. } = *body.ops.get(usize::from(at))? else {
            return None;
        };
        // `Class.new` has no named-argument spec: no keys, no entries.
        let (keys, entries): (&[Symbol], &[_]) = match named_spec_idx {
            Some(spec_idx) => {
                let spec = body.named_arg_specs.get(spec_idx as usize)?;
                (&spec.keys, &spec.entries)
            }
            None if n == 0 => (&[], &[]),
            None => return None,
        };
        let ValueView::Package(class) = stack.peek(n)?.view() else {
            return None;
        };
        // The early form's gates (`try_ctor_early_lane`).
        if self.caches.ctor_lane.is_empty()
            || self.accessor_ref().get()
            || crate::runtime::find_method_intercept::any_user_find_method()
            || self.types.registry().method_name_ever_wrapped("new")
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
        {
            return None;
        }
        if !*effected && !self.commit_spec_stores(body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        self.sync_source_line(body, usize::from(at));
        let values = stack.top(n)?;
        let mut answer = self.try_ctor_lane_kv_at_site(
            super::vm_method_site_ic::site_key(body, usize::from(at)),
            class,
            keys,
            values,
            false,
        );
        if answer.is_none() {
            let pairs: Vec<Value> = entries
                .iter()
                .zip(values)
                .map(|(e, v)| Value::pair_str_key(&body.constants[e.key_idx as usize], v.clone()))
                .collect();
            let scan = crate::vm::vm_ctor_arg_scan::ctor_early_args_scan(&pairs, false)?;
            if scan.may_hold_lazy || !self.ctor_lane_hit(class) {
                return None;
            }
            self.caches.ctor_lane_candidate = None;
            self.caches.plain_method_lane_candidate = None;
            self.dispatch.call_arg_source_slots.clear();
            self.dispatch.set_pending_call_arg_sources(None);
            answer = self.run_ctor_lane(class, &pairs);
        }
        let value = match answer? {
            Ok(v) => v,
            Err(e) => return Some(Step::Err(e)),
        };
        stack.pop_n(n + 1)?;
        stack.push(value)?;
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.call_arg_source_slots.clear();
        if !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
        {
            return Some(Step::Drain);
        }
        Some(Step::Next)
    }
}
