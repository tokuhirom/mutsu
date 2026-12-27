//! GC Level 1a root enumeration (ADR-0001 / ADR-0002,
//! `docs/gc-level1-detailed-design.md` §2.2 / §11 step 1).
//!
//! [`Interpreter::visit_roots`] is the single place that walks every `Value`
//! this interpreter's own execution/dispatch state can directly reach. It
//! exists ahead of any `Gc<T>` / candidate-buffer machinery (those land in
//! later steps of the design doc's implementation order) so root enumeration
//! is never duplicated at a future collector call site.
//!
//! The process-global supply/async registries (`supplier_state_map`,
//! `supplier_subscriptions_map`, `promise_combinator_map`, `supply_taps_map`,
//! the whenever-done/zip state maps) are enumerated by
//! [`Interpreter::visit_supply_registries`] — §11 step 7 first wave.
//!
//! Deliberately out of scope for this pass (see the design doc for why each is
//! sequenced later):
//! - `LazyList` internals (`env`/`cache`/coroutine/lazy-pipe state) — §11 step
//!   10 (third wave). A root that merely *points at* a `LazyList` (e.g.
//!   `ForLoopResumeState::LazyGather`) is noted but not traced through yet.
//! - `Value`s embedded in compiled bytecode constant pools (`CompiledCode`) —
//!   these are compile-time literals, not part of the mutable runtime object
//!   graph that can form a reference cycle.

use crate::gc::{RootVisitor, visit_map_values, visit_opt, visit_slice};
use crate::value::ForLoopResumeState;

use super::Interpreter;

impl Interpreter {
    /// Visit every `Value` reachable from this interpreter's own root set.
    ///
    /// Only exercised by this module's tests for now (GC Level 1a step 1);
    /// becomes a live production caller once the collector (step 4) lands.
    #[allow(dead_code)]
    pub(crate) fn visit_roots(&self, visitor: &mut dyn RootVisitor) {
        self.visit_vm_registers(visitor);
        self.visit_lexical_envs(visitor);
        self.visit_dispatch_state(visitor);
        self.visit_persistent_caches(visitor);
        self.visit_supply_registries(visitor);
    }

    /// Process-global supply/async registries (design doc §3.4 / §11 step 7).
    ///
    /// Unlike the per-interpreter roots above, these registries live in
    /// process-global statics (`state`/`state_supplier` modules) and are shared
    /// across every thread's interpreter — the same reason §6.2 mandates a
    /// global collect. They are root *containers*, never GC-managed nodes: the
    /// collector must see the `Value`s / async nodes they keep reachable (tap
    /// callbacks, done/quit/close phasers, emitted values, pending & combinator
    /// promises, channel sinks) so a supply-held closure/`Promise`/`Channel`
    /// isn't misjudged garbage. Enumerating them from any interpreter's
    /// `visit_roots` is correct (visiting a root twice is harmless), mirroring
    /// how `shared_vars` — also cross-thread `Arc`-shared — is already visited.
    fn visit_supply_registries(&self, visitor: &mut dyn RootVisitor) {
        crate::runtime::native_methods::state::visit_supply_state_roots(visitor);
        crate::runtime::native_methods::state_supplier::visit_supplier_subscription_roots(visitor);
        crate::runtime::native_methods::state_supply_child_taps::visit_supply_child_tap_roots(
            visitor,
        );
    }

    /// Former `VM` struct fields (CP-3 collapse) — the live bytecode
    /// execution registers.
    fn visit_vm_registers(&self, visitor: &mut dyn RootVisitor) {
        visit_slice(visitor, &self.stack);
        // Every frame's slots, not just the executing window (ADR-0077):
        // suspended callers below `base` hold live values too.
        visit_slice(visitor, self.locals.all_slots());
        // The TRIR frame stacks' boxed halves (ADR-0110). Their native halves
        // hold raw words and no references, so the collector never sees them;
        // the boxed slots, operand stack, resolved free variables and the
        // codepoint memo's strings are reachable ONLY from here while a TRIR
        // body is running, and a generic call inside one can reach a
        // safepoint.
        for v in self.trir.boxed_slots() {
            visitor.visit_value(v);
        }
        for v in &self.upvalues {
            visit_opt(visitor, v);
        }
        visit_opt(visitor, &self.topic_state.last_topic_value);
        visit_slice(visitor, &self.topic_state.topic_save_stack);
        for scope in &self.topic_state.inline_given_scopes {
            if let Some(saved) = &scope.mirror {
                visit_opt(visitor, saved);
            }
        }
        visit_slice(visitor, &self.topic_state.given_pointy_topic_values);
        visit_opt(visitor, &self.topic_state.element_topic_cell);
        if let Some((_, path)) = &self.topic_state.element_source {
            for (v, _) in path {
                visitor.visit_value(v);
            }
        }
        for entry in &self.topic_state.for_param_restore_stack {
            visit_opt(visitor, &entry.saved);
            if let Some((_, v, _)) = &entry.alias {
                visit_opt(visitor, v);
            }
        }
        for frame in &self.call_frames {
            frame.saved_env.visit_values(visitor);
            for v in frame.saved_upvalues() {
                visit_opt(visitor, v);
            }
        }
        visit_opt(visitor, &self.eval.last_value);
        for (_, v) in &self.coherence.pending_local_updates {
            visitor.visit_value(v);
        }
        visit_slice(visitor, &self.enter_result_stack);
        visit_opt(visitor, &self.async_state.rw_map_topic_capture);
        visit_opt(visitor, &self.regex_state.action_made);
        visit_opt(visitor, &self.regex_state.current_grammar_actions);
        // ForLoopResumeState::LazyGather holds an `crate::gc::Gc<LazyList>`, not a bare
        // `Value` — LazyList's internal Value graph is traced starting in the
        // third wave (design doc §11 step 10); revisit once
        // `LazyList::visit_gc_children` exists.
        // Walk the whole nested-resume chain: any level may be a List holding
        // Values (see ForLoopResumeState::inner_state).
        visit_slice(visitor, &self.async_state.gather_resume_body_stack);
        for value in self.async_state.gather_resume_kept.values() {
            visitor.visit_value(value);
        }
        for scope in &self.async_state.suspended_loop_scopes {
            for hidden in &scope.hidden {
                visit_opt(visitor, &hidden.value);
            }
        }
        if let Some(collected) = &self.async_state.gather_resume_collected {
            visit_slice(visitor, collected);
        }
        visit_opt(visitor, &self.async_state.gather_take_return);
        let mut cur = self.async_state.gather_for_loop_resume.as_ref();
        while let Some(state) = cur {
            match state {
                ForLoopResumeState::List {
                    items,
                    live,
                    body_stack,
                    collected,
                    ..
                } => {
                    visit_opt(visitor, live);
                    visit_slice(visitor, items);
                    visit_slice(visitor, body_stack);
                    visit_slice(visitor, collected);
                }
                ForLoopResumeState::IntRange { body_stack, .. } => {
                    visit_slice(visitor, body_stack);
                }
                ForLoopResumeState::TryCatch {
                    body_stack, kept, ..
                } => {
                    visit_slice(visitor, body_stack);
                    for value in kept.values() {
                        visitor.visit_value(value);
                    }
                }
                _ => {}
            }
            cur = state.inner_state();
        }
    }

    /// Lexical environments: the live `env`, saved snapshots on assorted
    /// stacks, and closure-capture overrides.
    fn visit_lexical_envs(&self, visitor: &mut dyn RootVisitor) {
        self.env.visit_values(visitor);
        for phaser in &self.control.end_phasers {
            phaser.env.visit_values(visitor);
        }
        for code in self.attached_leave_phasers() {
            visitor.visit_value(code);
        }
        for env in self.caller_envs() {
            env.visit_values(visitor);
        }
        // ADR-0078: `all_frames()`, not the `Deref` window — the window is the
        // executing call's scope frames, and every suspended caller below it
        // holds live values in its own loop-local saves. Reading through the
        // window would free them while the program still needs them.
        for map in self.topic_state.loop_local_saved_env.all_frames() {
            // A `None` entry is a removal marker (the name did not exist before
            // the loop), so it roots nothing.
            for v in map.values().flatten() {
                visitor.visit_value(v);
            }
        }
        for vec in &self.outer_scope_locals {
            visit_slice(visitor, vec);
        }
    }

    /// Multi/method dispatch stacks and wrap chains — all hold live invocants
    /// and arguments for a dispatch in progress.
    fn visit_dispatch_state(&self, visitor: &mut dyn RootVisitor) {
        // Blocks queued by a recursive `Lock::Async
        // .protect-or-queue-on-recursion` and not yet drained by the outer
        // frame (see `runtime::lock_async_recursion`).
        for (_, block, _) in &self.threads.lock_async_deferred {
            visitor.visit_value(block);
        }
        for (_, _, args, _, _) in &self.dispatch.multi_dispatch_stack {
            visit_slice(visitor, args);
        }
        for frame in &self.dispatch.method_dispatch_stack {
            visitor.visit_value(&frame.invocant);
            visit_slice(visitor, &frame.args);
            if let Some(lazy) = &frame.lazy_tail {
                visitor.visit_value(lazy.root());
            }
            // ADR-0019 E9b-1: a `Wrapper` entry carries a live callable Value;
            // no builder emits one yet (E9b-2), but tracing it now means the
            // cutover never has to remember to add this.
            for entry in &frame.remaining {
                if let super::DeferralEntry::Wrapper(v) = entry {
                    visitor.visit_value(v);
                }
            }
        }
        for (invocant, args) in self
            .dispatch
            .pending_method_dispatch
            .iter()
            .map(|p| p.roots())
        {
            visitor.visit_value(invocant);
            visit_slice(visitor, args);
        }
        for ctx in &self.dispatch.samewith_context_stack {
            visit_opt(visitor, &ctx.invocant);
            visit_opt(visitor, &ctx.callable);
            if let Some(args) = &ctx.args {
                visit_slice(visitor, args);
            }
        }
        {
            // The shared wrap tables are a root of every interpreter that
            // holds them (ADR-17216): visiting them from each is an over-
            // approximation, never a miss.
            let wraps = self.dispatch.wraps.read();
            for cell in wraps.wrapped_cells.values() {
                for (_, v) in cell.wrappers().unwrap_or_default() {
                    visitor.visit_value(&v);
                }
                if let Some(kept) = cell.do_call_target() {
                    visitor.visit_value(&kept);
                }
            }
            for kept in wraps.handle_routines.values() {
                visitor.visit_value(kept);
            }
            for prototype in wraps.site_prototypes.values() {
                for (_, v) in &prototype.wrappers {
                    visitor.visit_value(v);
                }
                for dispatchee in &prototype.dispatchees {
                    visitor.visit_value(&dispatchee.code);
                }
            }
        }
        for frame in &self.dispatch.wrap_dispatch_stack {
            visit_slice(visitor, &frame.remaining);
            visit_slice(visitor, &frame.args);
        }
        // Method wrap chains live on cells (ADR-21055 M1): a declaration's,
        // or its method entry's for a dispatcher or a built-in method.
        for entry in self.types.registry().method_entries.values() {
            let cells = entry
                .user_candidates
                .iter()
                .map(|def| &def.routine_cell)
                .chain(entry.dispatcher_wraps.iter())
                .chain(entry.builtin_wraps.iter());
            for cell in cells {
                for (_, v) in cell.wrappers().unwrap_or_default() {
                    visitor.visit_value(&v);
                }
                if let Some(kept) = cell.do_call_target() {
                    visitor.visit_value(&kept);
                }
            }
        }
        for prototypes in self.types.registry().method_value_prototypes.values() {
            for prototype in prototypes.values() {
                if let Some(wrappers) = prototype.wrappers() {
                    for (_, value) in wrappers { visitor.visit_value(value); }
                }
            }
        }
        for def in self.types.registry().subsets.values() {
            visit_opt(visitor, &def.predicate_closure);
            visit_opt(visitor, &def.refinement);
        }
        for block in self.types.registry().type_complaints.values() {
            visitor.visit_value(block);
        }
        for block in self.types.registry().attribute_complaints.values() {
            visitor.visit_value(block);
        }
        for fallbacks in self.types.method_fallbacks.values() {
            for (cond, calc) in fallbacks {
                visitor.visit_value(cond);
                visitor.visit_value(calc);
            }
        }
        for frame in &self.dispatch.proto_dispatch_stack {
            visit_slice(visitor, &frame.args);
            if let Some(ctx) = &frame.method_ctx {
                visitor.visit_value(&ctx.invocant);
            }
        }
    }

    /// Name-keyed persistent stores and per-run caches that hold live
    /// `Value`s across statements/calls (as opposed to pure metadata).
    fn visit_persistent_caches(&self, visitor: &mut dyn RootVisitor) {
        visit_map_values(visitor, &self.declarator_docs.why_cache);
        visit_map_values(visitor, &self.declarator_docs.why_object_cache);
        for inner in self.types.type_metadata.values() {
            visit_map_values(visitor, inner);
        }
        for gather in &self.async_state.gathers {
            visit_slice(visitor, &gather.items);
            gather.puller.env.visit_values(visitor);
            for upvalue in gather.puller.upvalues.iter().flatten().flatten() {
                visitor.visit_value(upvalue);
            }
        }
        for frame in &self.block_stack {
            frame.visit_roots(visitor);
        }
        for entry in self.types.predictive_seq_iters.values() {
            visitor.visit_value(&entry.iterator);
        }
        visit_opt(visitor, &self.module.current_distribution);
        visit_map_values(visitor, &self.module.world.package_distributions.read());
        for inner in self.module.world.exported_sub_values.read().values() {
            visit_map_values(visitor, inner);
        }
        for names in self.module.world.export_tag_values.read().values() {
            for (_, value) in names.values().flatten() {
                visitor.visit_value(value);
            }
        }
        visit_opt(visitor, &self.types.trait_capture.value);
        visit_opt(visitor, &self.types.trait_capture.attr_value);
        for value in self.lexicals.our_table().values() {
            visitor.visit_value(value);
        }
        visitor.visit_value(&self.lexicals.our_var_pin);
        visitor.visit_value(&self.lexicals.unit_lexical_pin);
        for inner in self.lexicals.package_lexicals.read().values() {
            visit_map_values(visitor, inner);
        }
        for inner in self.module.world.module_scope_lexicals.read().values() {
            visit_map_values(visitor, inner);
        }
        for inner in self.lexicals.unit_lexicals.read().values() {
            visit_map_values(visitor, inner);
        }
        for cells in self.lexicals.escaped_our_lexical_cells.values() {
            visit_map_values(visitor, cells);
        }
        visit_map_values(visitor, &self.lexicals.state_vars);
        self.control
            .once_values
            .visit_done_values(|v| visitor.visit_value(v));
        visit_map_values(visitor, &self.types.attr_var_defaults);
        for save in &self.control.let_saves {
            visitor.visit_value(&save.value);
            if let Some((container, key)) = &save.elem {
                visitor.visit_value(container);
                visitor.visit_value(key);
            }
        }
        for frame in &self.async_state.supply_emit_buffer {
            visit_slice(visitor, frame);
            if let Some(quit) = &frame.quit {
                visitor.visit_value(quit);
            }
        }
        // A marker queued here holds the whenever's source Supply and its
        // callbacks, and it is the ONLY thing holding them between the nested
        // `whenever` running and the drive loop's next round.
        visit_slice(visitor, &self.async_state.pending_react_subscriptions);
        for pre in self.async_state.prerun_on_demand.values() {
            visit_slice(visitor, &pre.emitted);
            if let Ok(v) = &pre.result {
                visitor.visit_value(v);
            }
        }
        for vec in &self.async_state.supply_emit_timed_buffer {
            for (v, _) in vec {
                visitor.visit_value(v);
            }
        }
        for consumer in &self.async_state.supply_stream_consumers {
            visitor.visit_value(&consumer.consumer_cb);
            visit_slice(visitor, &consumer.last_callbacks);
        }
        // `shared_vars` is genuinely live-shared across threads (not a
        // per-thread snapshot — see `spawn_clone`), so a `Promise`/
        // `Channel`/container stored under a shared key is reachable from
        // every interpreter whose lineage reaches it. Walk the WHOLE chain
        // (ADR-0010): an ancestor lineage's entries are just as reachable from
        // here as this one's, and missing them would under-approximate the root
        // set — i.e. collect live data.
        for value in self.threads.shared_vars.chain_values() {
            visitor.visit_value(&value);
        }
        visit_map_values(visitor, &self.types.rebless_map);
        self.types.sc.visit_roots(visitor);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::value::Value;

    struct CountingVisitor {
        count: usize,
    }

    impl RootVisitor for CountingVisitor {
        fn visit_value(&mut self, _value: &Value) {
            self.count += 1;
        }
    }

    #[test]
    fn visit_roots_finds_vm_stack_and_locals() {
        let mut interp = Interpreter::new();
        interp.stack.push(Value::int(1));
        interp.stack.push(Value::int(2));
        interp.locals.resize_slots(1);
        interp.locals[0] = Value::int(3);

        let mut visitor = CountingVisitor { count: 0 };
        interp.visit_roots(&mut visitor);

        assert!(
            visitor.count >= 3,
            "expected at least the 3 pushed values, saw {}",
            visitor.count
        );
    }

    #[test]
    fn visit_roots_finds_env_and_shared_vars() {
        let interp = Interpreter::new();
        interp.threads.shared_vars.set("@*x", Value::int(42));

        let mut visitor = CountingVisitor { count: 0 };
        interp.visit_roots(&mut visitor);

        assert!(visitor.count >= 1, "expected to see the shared_vars entry");
    }

    #[test]
    fn visit_roots_does_not_panic_on_a_freshly_run_program() {
        let mut interp = Interpreter::new();
        interp
            .run("my @a = 1, 2, 3; my %h = a => 1; say @a.elems;")
            .unwrap();

        let mut visitor = CountingVisitor { count: 0 };
        interp.visit_roots(&mut visitor);
        // No assertion on the exact count — this just proves the traversal
        // is sound (no panics/deadlocks) against real post-execution state.
    }

    #[test]
    fn visit_roots_does_not_deadlock_over_supply_registries() {
        // Exercise the process-global supply/promise registries populated by a
        // real supply/react program, proving `visit_supply_registries` neither
        // panics nor deadlocks against live registry state.
        let mut interp = Interpreter::new();
        interp
            .run(
                "my $s = Supplier.new; my @got; \
                 $s.Supply.tap(-> $v { @got.push($v) }); \
                 $s.emit(1); $s.emit(2); $s.done; say @got.elems;",
            )
            .unwrap();

        let mut visitor = CountingVisitor { count: 0 };
        interp.visit_roots(&mut visitor);
    }
}
