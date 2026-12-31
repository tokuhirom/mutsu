//! Pieces of `~~` shared by the general smartmatch op
//! (`vm_smartmatch_ops.rs`) and its pure-regex-literal lane
//! (`vm_smartmatch_pure_regex.rs`).
use super::*;

impl Interpreter {
    /// Write a topic the RHS modified (`$x ~~ s///`, or a regex code block
    /// assigning `$_`) back into the LHS variable `var_name`.
    // Cost: O(1) for a slot-backed or cell-backed variable; O(l) for the
    // by-name fallback, l = the frame's locals (`update_local_if_exists`).
    pub(super) fn smartmatch_lhs_writeback(
        &mut self,
        code: &CompiledCode,
        var_name: &str,
        lhs_slot: Option<u32>,
        topic_cell: Option<crate::gc::Gc<crate::value::ContainerCell>>,
        modified_topic: Value,
        lhs_is_topic: bool,
    ) -> Result<(), RuntimeError> {
        if !lhs_is_topic {
            self.check_topic_source_type(var_name, &modified_topic)?;
        }
        // An aliasing topic keeps its binding: write the modified value into
        // the cell rather than replacing the binding with a plain value, and
        // leave the local slot alone (it holds that same cell).
        if let Some(arc) = topic_cell {
            crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                var_name,
                &arc,
                &modified_topic,
            );
        } else if let Some(container) = lhs_slot.and_then(|slot| self.bound_element(slot)) {
            // `my $t := @a[0]`, an `is rw` parameter given an element, a
            // `Proxy`: the variable is another name of that container.
            self.assign_through_rw_result(container, modified_topic.clone())?;
        } else if let Some(cell) = lhs_slot
            .is_none()
            .then(|| self.lexsub_frame_cell_of(code, crate::symbol::Symbol::intern(var_name)))
            .flatten()
            .cloned()
        {
            // The variable of the routine around the running sub: the env may
            // hold a calling routine's parameter of its name (#24036).
            self.assign_through_rw_result(cell, modified_topic.clone())?;
        } else if let Some(cell) = lhs_slot
            .is_none()
            .then(|| self.store_scalar_cell_of(code, crate::symbol::Symbol::intern(var_name)))
            .flatten()
        {
            // A package's own variable: the env need not show it.
            self.assign_through_rw_result(cell, modified_topic.clone())?;
        } else if let Some(ValueView::ContainerRef(cell)) = self
            .env()
            .get(var_name)
            .filter(|_| {
                // The routine's own variable is in its slot: what the env
                // shows of the name is the caller's.
                lhs_slot.is_none()
                    || !code.is_routine
                    || self
                        .env()
                        .overlay_get_sym(crate::symbol::Symbol::intern(var_name))
                        .is_some()
            })
            .map(Value::view)
        {
            // A variable a closure captured is bound through its shared
            // cell: store into it, so the declaring frame and every other
            // closure see the substitution (ADR-12529 §3, slice 33).
            // Replacing the env entry would cut this closure loose.
            let cell = Self::value_cell_of(&cell);
            crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                var_name,
                &cell,
                &modified_topic,
            );
        } else {
            self.env_mut()
                .insert(var_name.to_string(), modified_topic.clone());
            // Reverse write-through: if the lhs alias names a compiled local
            // slot, mirror the (possibly substitution-modified) topic into it
            // so the caller sees it without an O(locals)
            // sync_locals_from_env pull. §1.5: prefer the compile-time-baked
            // `lhs_slot` (scope-correct even once a name occupies several
            // slots) over the by-name resolution; the by-name fallback stays
            // for a `None` slot (global LHS, or an EVAL / carrier where the
            // var is an outer lexical with no current-frame slot).
            match lhs_slot {
                Some(slot) if (slot as usize) < self.locals.len() => {
                    self.locals[slot as usize] = modified_topic.clone();
                }
                _ => self.update_local_if_exists(code, var_name, &modified_topic),
            }
        }
        // The env insert above bypasses `set_env_with_main_alias`, and
        // `update_local_if_exists` only touches the *current* frame's slot —
        // when `$x ~~ s///` runs inside an EVAL/carrier, `var_name` is an outer
        // lexical with no current-frame slot, so flag it for the reverse sync
        // (carrier log + env_dirty). Otherwise a carrier dropping its blanket
        // net loses the `~~ s///` writeback (Slice C', open-question #2).
        self.coherence.note_caller_env_write(var_name);
        // A scalar-attribute LHS (`$!query ~~ s/...//`) lives in self's
        // shared attribute cell, not just the env copy — mirror the
        // substitution result there so the mutation persists past the
        // method frame.
        if var_name.starts_with('!') || var_name.starts_with('.') {
            self.write_self_attr_cell(var_name, modified_topic.clone());
        }
        // When the topic itself was modified (`$_ ~~ s///` inside a
        // `given $x` / `with $x` block), `$_` aliases the source scalar
        // variable, so the in-place substitution must propagate back to it —
        // mirroring the whole-topic writeback the `$_ = ...` assign path does.
        if lhs_is_topic
            && let Some(ref source_var) = self.topic_state.topic_source_var
            && !source_var.starts_with('@')
            && !source_var.starts_with('%')
        {
            let sv = source_var.clone();
            self.set_env_with_main_alias(&sv, modified_topic.clone());
            self.update_local_if_exists(code, &sv, &modified_topic);
        }
        Ok(())
    }

    /// The container of another variable, element or `Proxy` that the local
    /// `slot` is bound to, when only the slot knows it.
    // Cost: O(c), c = binding cells in front of the container.
    fn bound_element(&self, slot: u32) -> Option<Value> {
        let held = self.locals.get(slot as usize)?;
        matches!(
            held.view(),
            ValueView::ContainerRef(_) | ValueView::HashEntryRef { .. } | ValueView::Proxy { .. }
        )
        .then(|| self.bound_call_result(slot))
    }

    /// The end of every `~~`: write the match variables (and anything a
    /// regex code block wrote by name) through to the caller's slots, unless
    /// the match was side-effect free. `side_effect_free_rhs` is a plain
    /// regex literal that ran no `s///` / `tr///`.
    // Cost: O(1) for a side-effect-free match; otherwise O(w + l), w = names
    // the match wrote, l = the frame's locals.
    pub(super) fn finish_smartmatch(&mut self, code: &CompiledCode, side_effect_free_rhs: bool) {
        // Slice 6.3 step 2 — precise env_dirty for smartmatch. Skip the
        // O(caller-locals) re-sync only when this was a side-effect-free match:
        //   * a plain `Regex` value literal (rhs_pure_regex) — excludes
        //     RegexWithAdverbs (`:pos`/`:g` carry state), named/Sub regexes, and
        //     value smartmatch, all of which can write caller state by name;
        //   * not a substitution / transliteration (those mutate the topic alias);
        //   * the match ran no embedded `{ }` code block that wrote a caller
        //     variable (the regex engine logs those in `pending_local_updates`);
        //   * `$/` is not itself a compiled local slot here (`my $/` — e.g.
        //     continued matching reads it back across calls).
        // A plain regex match otherwise only writes `$/`/captures, which are
        // special vars read by name, never a caller local slot, so no pull.
        let wrote_caller_via_code = !self.coherence.pending_local_updates.is_empty();
        let match_var_is_local = !code
            .local_slots_of(crate::symbol::wk::match_var())
            .is_empty();
        let pure = side_effect_free_rhs && !wrote_caller_via_code && !match_var_is_local;
        // Slice F: a match writes caller lexicals straight into `env` — the match
        // variable `$/`, numbered captures (`$0`/`$1`/…), and an embedded `{ }` /
        // `:my` / `:let` block's writes (logged in `pending_local_updates`). Write
        // those through to the caller's local slots here so the slot stays
        // coherent without the reverse `sync_locals_from_env` pull. `env_dirty`
        // below is kept as a net (reverse-sync ON behaves identically); with it
        // OFF this write-through is what keeps the value correct.
        if !pure {
            let written: std::collections::HashSet<String> = self
                .coherence
                .pending_local_updates
                .iter()
                .map(|(n, _)| n.clone())
                .collect();
            self.writeback_match_locals(code, &written);
            // env_dirty substrate (docs/captured-outer-cell-sharing.md §10): an
            // embedded `{ }` / `:my` / `:let` block writes a caller lexical that is
            // NOT a slot of *this* frame — e.g. a regex run inside `sub do-match { … }`
            // mutates a lexical captured from the sub's caller. `writeback_match_locals`
            // only reaches this frame's slots, and the owning slot lives one or more
            // frames up, so record those names for the retain-on-miss caller-var
            // writeback; the call site that returns to the owning frame drains them
            // (`apply_pending_caller_var_writeback`). This is what keeps the slot
            // coherent once the blanket/precise reconcile is gone (double-OFF). Only
            // armed under boxing; the default build's blanket reconcile covers it.
            for name in &written {
                let is_match_name =
                    name == "/" || (!name.is_empty() && name.bytes().all(|b| b.is_ascii_digit()));
                if is_match_name || self.find_local_slot(code, name).is_some() {
                    continue;
                }
                self.record_caller_var_writeback(name);
            }
        }
        self.coherence.pending_local_updates.clear();
        // env_dirty substrate (docs/captured-outer-cell-sharing.md §10): a custom
        // HOW `type_check`/`accepts_type`/`find_method` invoked by this smartmatch
        // (`$obj ~~ $custom-type`) may mutate a captured-outer caller scalar (e.g.
        // `++$counter`); the slow HOW dispatch records those names into the
        // retain-on-miss caller-var writeback but never sets `env_dirty`. Drain it
        // here so the owning slot is refreshed before the next statement reads it
        // (critical for the read-modify-write `++$counter`). No-op in default
        // builds (the recording is gated on cell_boxing_active); cross-frame
        // names recorded by the regex path above are retained for the caller.
        self.apply_pending_caller_var_writeback(code);
    }
}
