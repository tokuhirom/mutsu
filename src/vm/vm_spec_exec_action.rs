//! The ops of a grammar action's compiled body (ADR-22739): `$<key>` and
//! `make` on the action's `$/` parameter, and `.made` of a capture.
//!
//! An action method (`method name_100s($/) { make $<unit>.made * 100 }`)
//! is entered through its method-call plan (`vm_action_plan`), so its
//! compiled body runs with the reduced node as its one argument. The ops
//! read and write that node the way the frame's own ops do: `$<key>` as
//! `GetCaptureVar` reads a frame's own `$/` (`match_capture_at_key`),
//! `.made` as the built-in `Match.made` row answers it, and `make` as the
//! built-in `make` writes its caller's `$/` (`builtin_make` and
//! `attach_made_to_match_topic`).

use super::vm_method_kernel_value::KV;
use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_run::SpecStores;
use super::*;

impl Interpreter {
    /// `$<key>` (the constant `idx`, spelled `<key>`) on the body's `$/`.
    // Cost: O(1) average: one `AT-KEY` override probe and one map probe.
    pub(super) fn spec_capture(&mut self, run: &SpecRun<'_>, idx: u32) -> Option<Value> {
        let topic = run.args.first()?;
        if !topic.is_match_instance() {
            return None;
        }
        let name = crate::vm::vm_value_helpers::const_str(run.body, idx);
        let key = name.strip_prefix('<')?.strip_suffix('>')?;
        Some(self.match_capture_at_key(topic.clone(), key))
    }

    /// `.made` of `v`: a `Match` whose dispatch class declares no `made` of
    /// its own, read as the built-in row reads it.
    // Cost: O(1) amortized (the shadow probe is memoized per class).
    pub(super) fn spec_made(&mut self, v: &Value) -> Option<Value> {
        if !v.is_match_instance()
            || !matches!(
                self.user_shadows_builtin(v, crate::sym!("made"), &[]),
                Ok(false)
            )
        {
            return None;
        }
        Some(crate::builtins::method_table::regex_match::made(v))
    }

    /// The truth of `v` for a branch: a kernel value's, or a `Match`'s whose
    /// class declares no `Bool` (it matched unless it is a failed
    /// `.subparse`), or a plain Array's or Hash's. `None` for anything else.
    // Cost: O(1) amortized.
    pub(super) fn spec_truthy(&mut self, v: &Value) -> Option<bool> {
        // A Match first: `KV::of` views the value, which materializes a lazy
        // Match's capture tree.
        if v.is_match_instance() {
            return matches!(
                self.user_shadows_builtin(v, crate::sym!("Bool"), &[]),
                Ok(false)
            )
            .then(|| !v.match_is_failed());
        }
        if v.is_junction_value() {
            return super::vm_spec_scan_ops::junction_truth(v);
        }
        if let Some(kv) = KV::of(v) {
            return self.kernel_truthy(&kv);
        }
        // An Array, List or Hash is true when it has elements.
        let plain = match v.view() {
            ValueView::Array(items, _) => !items.composition.is_composed(),
            ValueView::Hash(items) => !items.composition.is_composed(),
            _ => false,
        };
        if !plain || self.native_lever_a_user_override_sym(v, crate::sym!("Bool")) {
            return None;
        }
        let _guard = crate::value::container_lock::ContainerStructGuard::acquire_for(None, v);
        Some(v.truthy())
    }

    /// `make` of the top value at body op `at`: the built-in's effects on
    /// the body's `$/` (its `.made`, the walk's `action_made`, the env's
    /// `made`). The value stays as the call's result. `None` before it ran.
    // Cost: O(1) plus the user-`make` probe.
    pub(super) fn spec_make(
        &mut self,
        run: &SpecRun<'_>,
        (at, chain): (u16, u32),
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        let topic = run.args.first()?;
        let value = stack.peek(0)?;
        // A user `make` (a routine of the program, or a lexical `&make`)
        // takes the call from the built-in, and a Pair is a named argument.
        if !topic.is_match_instance()
            || value.is_any_pair_value()
            || self.env().get_sym(crate::sym!("&make")).is_some()
            || !self.spec_make_is_builtin(run, chain)
        {
            return None;
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        self.sync_source_line(run.body, usize::from(at));
        let value = value.clone();
        topic.set_match_ast_in_place(value.clone());
        self.env_mut()
            .insert_sym(crate::symbol::wk::made(), value.clone());
        self.regex_state.action_made = Some(value);
        Some(Step::Next)
    }

    /// `.values[k]` of a Match no user method `values` shadows: the
    /// built-in `Capture.values` row's element `k`. `None` past the end.
    // Cost: O(n), n = the Match's positional and named captures.
    pub(super) fn spec_match_value(&mut self, v: &Value, k: u16) -> Option<Value> {
        if !v.is_match_instance()
            || !matches!(
                self.user_shadows_builtin(v, crate::sym!("values"), &[]),
                Ok(false)
            )
        {
            return None;
        }
        crate::builtins::method_table::capture_value_at(v, usize::from(k))
    }

    /// No routine of the program and no lexical import of the call site
    /// (`chain`, `u32::MAX` for none) takes `make` from the built-in. The
    /// answer is kept under the routine-table and lexical-import
    /// generations it was found under: the routine probe walks the bare-name
    /// packages (~6k Ir).
    // Cost: O(1) while both generations hold; else the probes.
    fn spec_make_is_builtin(&self, run: &SpecRun<'_>, chain: u32) -> bool {
        use std::sync::atomic::Ordering::Relaxed;
        let gens = [
            self.types.routines().functions_version(),
            self.module.lexical_imports.generation(),
            u64::from(chain),
        ];
        let gate = &run.spec.make_gate;
        if gate.iter().zip(gens).all(|(g, v)| g.load(Relaxed) == v) {
            return true;
        }
        let imported = run
            .body
            .lexical_import_chains
            .get(chain as usize)
            .is_some_and(|c| {
                self.lexical_import_operator_binding(c, crate::sym!("make"))
                    .is_some()
            });
        if imported || self.has_function("make") {
            return false;
        }
        for (g, v) in gate.iter().zip(gens) {
            g.store(v, Relaxed);
        }
        true
    }
}
