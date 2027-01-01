//! An `is rw` / `is raw` parameter binds the caller's container
//! (ADR-19693 D1, stage 3a): the general binder promotes the calling frame's
//! slot of the argument's source variable to a shared cell in place, through
//! the call-frame record, and binds the parameter to that cell. Nothing is
//! written back by name at exit: the callee writes the cell, and the caller
//! reads it on its next `GetLocal`.
//!
//! The binder is reached from many call paths, not all of which push a call
//! frame record for the call being bound. So the record is trusted only when
//! everything it says about the argument agrees (see
//! [`Interpreter::caller_slot_promotable`]); otherwise the binder keeps the
//! by-name route.

use super::*;

impl Interpreter {
    /// The absolute slot-stack index of the calling frame's slot `slot` of
    /// its local `source`, when the innermost call-frame record verifiably
    /// describes the frame `arg` was taken from:
    ///
    /// - the record names a caller code whose local `slot` is `source`;
    /// - the record's region is exactly that code's frame (so the record is
    ///   the frame directly below the executing one, not an older call's);
    /// - the slot holds the very binding the argument carries (`same_binding`
    ///   on the `VarRef`'s value: a cell is the same cell, a plain value the
    ///   same bits, and a slot already holding a cell may also be handed over
    ///   as the value in it);
    /// - the slot is slot-only in the caller (`needs_env_sync` is false), or
    ///   it and its env mirror already hold the same shared cell; and the
    ///   caller's reads of it take the slot-only fast path, so no by-name
    ///   reader of the caller sees a stale mirror.
    // Cost: O(1).
    fn caller_slot_index(&self, source: &str, slot: u32, arg: &Value) -> Option<usize> {
        // The caller reads its slot back through `GetLocal`'s slot-only fast
        // path only while none of the process-wide latches that path checks
        // is set (the same test as the slot frame's `slot_frame_entry_ok`): a
        // started thread or an atomic sends the read through the name-keyed
        // lanes, which a cell promoted without its env mirror does not reach.
        // An atomic variable is a fact of its name, which `GetLocal` and the
        // JIT's inline read ask (`crate::local_read_names`).
        // So one atomic elsewhere in the program (Cro's `cas` counters) does
        // not send every other variable down the by-name route.
        if slot == u32::MAX
            || crate::local_read_names::possible(source)
            || self.threads.shared_vars_dirty_any()
        {
            return None;
        }
        let frame = self.call_frames.last()?;
        if frame.caller_code == 0 {
            return None;
        }
        // SAFETY: `caller_code` is the address of the `CompiledCode` the
        // caller was running when it pushed this frame; that caller is
        // suspended until the frame pops, so its code is alive while the
        // frame is on `call_frames` (as in `caller_slot_cell`).
        let caller = unsafe { &*(frame.caller_code as *const crate::opcode::CompiledCode) };
        let slot = slot as usize;
        if caller.locals.get(slot).map(String::as_str) != Some(source) {
            return None;
        }
        let mirrored = caller.needs_env_sync.get(slot).copied().unwrap_or(true);
        let base = frame.saved_locals_base.as_ref()?.base();
        if self.locals.base().checked_sub(base)? != caller.locals.len() {
            return None;
        }
        let index = base + slot;
        let current = self.locals.all_slots().get(index)?;
        // A variable with an env mirror (a closure captured it, or a bare
        // block's restore reads it) is bound only when no by-name reader can
        // go stale: its slot and its mirror already hold one shared cell
        // (binding that cell changes neither), or the mirror is the caller's
        // own in-sync copy, which the promotion replaces with the same cell
        // (see [`Self::caller_mirror_in_sync`]).
        if mirrored
            && !(current.is_container_ref()
                && self
                    .env
                    .get_sym_in_caller_frame(crate::symbol::Symbol::intern(source))
                    .is_some_and(|mirror| mirror.same_binding(current)))
            && !caller_mirror_in_sync(frame, source, current)
        {
            return None;
        }
        let carried = crate::runtime::types::unwrap_varref_value(arg.clone());
        // A slot already holding a cell (an earlier rw bind promoted it)
        // hands its argument over as the cell, or as the value it holds.
        let same = current.same_binding(&carried)
            || (current.is_container_ref() && current.deref_container().same_binding(&carried));
        same.then_some(index)
    }


    /// The missing element the calling frame's `source` is bound to
    /// (`my $v := %h<x>`), when its slot `slot` holds the deferred token and
    /// `arg` is what the token reads as: a method argument carries the value
    /// only, and an `is rw` parameter binds the element (#24468).
    // Cost: O(1), plus the token's walk to its element.
    pub(crate) fn caller_slot_token(&self, source: &str, slot: u32, arg: &Value) -> Option<Value> {
        let frame = self.call_frames.last()?;
        if frame.caller_code == 0 || slot == u32::MAX {
            return None;
        }
        // SAFETY: `caller_code` is the address of the `CompiledCode` the
        // caller was running when it pushed this frame; that caller is
        // suspended until the frame pops, so its code is alive while the
        // frame is on `call_frames` (as in `caller_slot_cell`).
        let caller = unsafe { &*(frame.caller_code as *const crate::opcode::CompiledCode) };
        let slot = slot as usize;
        if caller.locals.get(slot).map(String::as_str) != Some(source) {
            return None;
        }
        let base = frame.saved_locals_base.as_ref()?.base();
        if self.locals.base().checked_sub(base)? != caller.locals.len() {
            return None;
        }
        let token = self.locals.all_slots().get(base + slot)?;
        (token.hash_entry_ref_denotes_container()
            && token.hash_entry_read().same_binding(arg.unwrap_varref()))
        .then(|| token.clone())
    }

    /// Whether [`Self::caller_slot_promote`] will bind `arg`'s source slot.
    // Cost: O(1).
    pub(crate) fn caller_slot_promotable(&self, source: &str, slot: u32, arg: &Value) -> bool {
        self.caller_slot_index(source, slot, arg).is_some_and(|index| {
            !matches!(
                self.locals.all_slots()[index].view(),
                ValueView::Proxy { .. } | ValueView::HashEntryRef { .. }
            )
        })
    }

    /// Whether the calling frame's slot of `source` already holds a shared
    /// cell (see [`Self::caller_slot_index`]). A sigilless term owns no
    /// Scalar of its own, so its slot is bound only when it already holds
    /// the container the term was bound to (a light-bound `\c` parameter
    /// relaying its caller's cell); it is never promoted.
    // Cost: O(1).
    pub(crate) fn caller_slot_holds_cell(&self, source: &str, slot: u32, arg: &Value) -> bool {
        self.caller_slot_index(source, slot, arg)
            .is_some_and(|index| self.locals.all_slots()[index].is_container_ref())
    }

    /// The caller's container for an alias-binding argument (a `*@a is raw`
    /// element, a `|c` capture element) whose source is the plain caller local
    /// `source`, carried with its slot by `arg`'s `VarRef`: the slot promoted
    /// in place ([`Self::caller_slot_promote`]), named after the caller's
    /// variable. `slot` is the source's slot in the caller
    /// ([`Self::arg_source_slot`]). `None` (the by-name route) for the topic,
    /// a dynamic, a sigilless term or an argument whose frame the record does
    /// not verifiably describe.
    // Cost: O(1).
    pub(crate) fn caller_slot_rw_cell(
        &mut self,
        source: &str,
        arg: &Value,
        slot: Option<u32>,
    ) -> Option<Value> {
        if source == "_"
            || source.starts_with('*')
            || source.starts_with(crate::runtime::term_names::TERM_PREFIX)
        {
            return None;
        }
        let slot = slot?;
        if !self.caller_slot_promotable(source, slot, arg) {
            return None;
        }
        let cell = self.caller_slot_promote(source, slot, arg)?;
        crate::value::name_container_cell(&cell, source);
        // A write through the element checks the caller variable's type,
        // which the `VarRef` resolved in the caller's own frame (ADR-13757):
        // this runs in the callee's, where the name is not the caller's. A
        // method argument carries no `VarRef`; its type is looked up as the
        // general binder looks up an `is rw` source's (`source_type_constraint`).
        // TODO: read the slot's declared type from `(caller code, slot)`
        // (ADR-19693 D1) once the compiler records it, instead of by name.
        let declared = match arg.varref_declared() {
            Some(crate::value::VarRefDeclared::Resolved(_)) => {
                self.caller_source_type(source, slot, arg)
            }
            _ => self
                .caller_source_type(source, slot, arg)
                .or_else(|| self.var_type_constraint(source)),
        };
        if let Some(constraint) = declared
            && let ValueView::ContainerRef(c) = cell.view()
        {
            crate::value::register_container_constraint_named(
                &c,
                &constraint,
                &format!("${source}"),
            );
        }
        Some(cell)
    }

    /// The declared type of the caller's scalar `source`, passed as `arg`:
    /// what the argument's `VarRef` resolved in the caller's frame, else what
    /// the caller's own slot was compiled with (a baked slot writes no record,
    /// ADR-21148 stage 2). `None` also when neither says.
    // Cost: O(1) expected.
    fn caller_source_type(&self, source: &str, slot: u32, arg: &Value) -> Option<String> {
        if let Some(crate::value::VarRefDeclared::Resolved(declared)) = arg.varref_declared() {
            return match declared?.view() {
                ValueView::Str(constraint) => Some(constraint.as_str().to_owned()),
                _ => None,
            };
        }
        let code_addr = self.call_frames.last()?.caller_code;
        if slot != u32::MAX && code_addr != 0 {
            // SAFETY: as in `caller_slot_index`: the suspended caller's code
            // is alive while its frame is pushed.
            let code = unsafe { &*(code_addr as *const crate::opcode::CompiledCode) };
            let idx = slot as usize;
            if code.locals.get(idx).map(String::as_str) == Some(source)
                && code.declares_slot(idx)
                && let Some(baked) = self.baked_slot_constraint(code, idx)
            {
                return baked.as_str().map(str::to_owned);
            }
        }
        self.caller_baked_scalar_type(source)
    }

    /// The caller slot of an argument's source variable: the slot its
    /// `WrapVarRef` tag resolved, else the call site's slot map entry for
    /// `source` (a method call's arguments carry no `VarRef` slot, but its
    /// descriptor bakes one for a caller local). Only a hint: every user
    /// re-verifies it against the call-frame record
    /// ([`Self::caller_slot_index`]).
    // Cost: O(1) expected (one intern and one map probe when the tag has none).
    pub(crate) fn arg_source_slot(
        arg: &Value,
        source: Option<&str>,
        slots: &rustc_hash::FxHashMap<crate::symbol::Symbol, u32>,
    ) -> Option<u32> {
        arg.varref_slot().filter(|slot| *slot != u32::MAX).or_else(|| {
            if slots.is_empty() {
                return None;
            }
            slots
                .get(&crate::symbol::Symbol::intern(source?))
                .copied()
        })
    }

    /// The calling frame's slot of `source` as a shared cell, promoted in
    /// place when it holds a plain value (ADR-0018's cell, without the env
    /// mirror). `None` when the record does not verifiably describe the
    /// argument's frame (see [`Self::caller_slot_index`]).
    // Cost: O(1).
    pub(crate) fn caller_slot_promote(
        &mut self,
        source: &str,
        slot: u32,
        arg: &Value,
    ) -> Option<Value> {
        let index = self.caller_slot_index(source, slot, arg)?;
        let current = self.locals.all_slots()[index].clone();
        match current.view() {
            ValueView::ContainerRef(_) => Some(current),
            ValueView::Proxy { .. } | ValueView::HashEntryRef { .. } => None,
            // `f() [&g]= 5` where `f` answers an Array: the temporary is no
            // Scalar, and the assignment stores into the Array itself.
            ValueView::Array(..) | ValueView::Hash(_)
                if crate::ast::call_result::is_call_result_name(source) =>
            {
                None
            }
            _ => {
                let mirror_in_sync = self
                    .call_frames
                    .last()
                    .is_some_and(|frame| caller_mirror_in_sync(frame, source, &current));
                let old = mirror_in_sync.then(|| current.clone());
                let cell = current.into_container_ref();
                // A cell minted for a caller variable that never had one tells
                // an integer atomic that the variable was untyped (#12007).
                self.mark_fresh_cell_declared_untyped(&cell, source);
                self.carry_caller_descriptor(&cell, source, Some(slot), arg);
                *self.locals.absolute_slot_mut(index) = cell.clone();
                // A mirrored local's env copy becomes the same cell, so the
                // caller's by-name readers (a bare block's exit, a closure
                // made after the call) read what the callee writes, as a
                // captured variable's slot and mirror do (ADR-0018). So does
                // the callee, when it closes over the variable it is passed.
                if let Some(old) = old
                    && let Some(frame) = self.call_frames.last_mut()
                {
                    self.env.box_caller_binding(
                        crate::symbol::Symbol::intern(source),
                        &old,
                        &cell,
                        &mut frame.saved_env,
                    );
                }
                Some(cell)
            }
        }
    }

    /// Put the `is default(...)` and the declared type of the caller's scalar
    /// `source` on the cell just made for it, so a `Nil` the callee stores
    /// decays to them.
    // Cost: O(1) expected.
    pub(crate) fn carry_caller_descriptor(
        &self,
        cell: &Value,
        source: &str,
        slot: Option<u32>,
        arg: &Value,
    ) {
        if let ValueView::ContainerRef(held) = cell.view()
            && let Some(default) = self.caller_var_default(source)
        {
            held.set_default(default);
        }
        if let ValueView::ContainerRef(held) = cell.view()
            && crate::value::lookup_container_constraint(&held).is_none()
            && let Some(constraint) = self
                .caller_source_type(source, slot.unwrap_or(u32::MAX), arg)
                // A `&` variable holds nothing but code.
                .or_else(|| source.starts_with('&').then(|| "Callable".to_string()))
        {
            let display = if source.starts_with('&') {
                source.to_string()
            } else {
                format!("${source}")
            };
            crate::value::register_container_constraint_named(&held, &constraint, &display);
        }
    }

    /// The calling frame's slot-closed `for` topic slot `slot` (ADR-19613
    /// D1) as a shared cell, for a `$_` argument bound rw: the cell the slot
    /// already holds (the element's own container), or the slot's plain,
    /// writable value promoted to a cell in place. The loop reads the slot
    /// back after its body as it does after a light call's exit write, so
    /// the callee's write reaches the element with no by-name writeback of
    /// `_` (ADR-19693 D1's `Slot` source). `None` keeps the by-name route: a
    /// record that does not describe the argument's frame, a read-only topic
    /// value, a `Proxy` or a hash-entry token.
    // Cost: O(1), plus one readonly probe of `_`.
    pub(crate) fn caller_topic_slot_cell(&mut self, slot: u32) -> Option<Value> {
        if let Some(cell) = self.caller_slot_cell("_", Some(slot)) {
            return Some(cell);
        }
        let frame = self.call_frames.last()?;
        if frame.caller_code == 0 || slot == u32::MAX {
            return None;
        }
        // SAFETY: `caller_code` is the address of the `CompiledCode` the
        // caller was running when it pushed this frame; that caller is
        // suspended until the frame pops, so its code is alive while the
        // frame is on `call_frames` (as in `caller_slot_cell`).
        let caller = unsafe { &*(frame.caller_code as *const crate::opcode::CompiledCode) };
        let slot = slot as usize;
        if caller.locals_sym.get(slot).copied() != Some(crate::symbol::wk::for_topic()) {
            return None;
        }
        let base = frame.saved_locals_base.as_ref()?.base();
        if self.locals.base().checked_sub(base)? != caller.locals.len() {
            return None;
        }
        let index = base + slot;
        let current = self.locals.all_slots().get(index)?;
        if current.is_proxy_value()
            || current.is_varref()
            || matches!(current.view(), ValueView::HashEntryRef { .. })
            || self.lexicals.is_readonly("_")
        {
            return None;
        }
        let cell = current.clone().into_container_ref();
        *self.locals.absolute_slot_mut(index) = cell.clone();
        Some(cell)
    }
}

/// Whether the env mirror of the caller's local `source` is the caller's
/// own binding, in step with its slot `current`: the saved caller env
/// (the one every return path restores) binds the name in its innermost
/// tier, to the very value or cell the slot holds. Only then can the
/// promotion swap the mirror for the slot's cell in that one tier
/// ([`crate::runtime::Interpreter::caller_slot_promote`]); a mirror inherited from an enclosing
/// tier, or one out of step with its slot, keeps the by-name route.
// Cost: O(1).
fn caller_mirror_in_sync(
    frame: &crate::vm::VmCallFrame,
    source: &str,
    current: &Value,
) -> bool {
    frame.saved_env.contains_key_own_tier(source)
        && frame
            .saved_env
            .get(source)
            .is_some_and(|mirror| mirror.same_binding(current))
}
