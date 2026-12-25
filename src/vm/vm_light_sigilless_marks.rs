//! The readonly verdicts of a frame's sigilless parameters, kept per slot in
//! the frame's own record instead of as env markers (#19455, ADR-19693 D2).
//!
//! A sigilless parameter (`\v`) bound to a value is a readonly term; bound to
//! a container it writes through. The general binder records the verdict as
//! the env key `__mutsu_sigilless_readonly::<name>`, and every reader asks the
//! env by name. On the positional-light path that write was the frame's first
//! by-name write, so it made the frame's born-empty env overlay allocate (and
//! then drop) on every call.
//!
//! The verdicts live in the executing frame's [`SlotVerdicts`](crate::runtime::locals::SlotVerdicts) record, which
//! the slot stack saves and restores with every frame (`Locals::push_frame` /
//! `pop_frame`). For a parameter slot that only the routine's own ops can name
//! ([`CompiledCode::lean_sigilless_param_slot`]) the light binder records the
//! verdict there instead of writing the env marker, and the readers those ops
//! reach ask [`Interpreter::light_sigilless_slot_mark`] (or its by-name form)
//! before the env: the assignment check (`CheckReadOnly`, the `SetLocal`
//! refusal and its `STORE`/aggregate pass-through), `++`/`--`/`OP=`,
//! `WrapVarRef` (a readonly term passes its value, so a callee binds it
//! readonly and an `is rw` parameter refuses it), `.VAR`, and the bind-source
//! test of `my \b = v`. The record also answers for a writable parameter,
//! which shadows a same-named marker an outer frame left visible without
//! writing one.
//!
//! Every binder records its frame's verdicts here too (the general closure,
//! function and method binders, after the frame's slots are seeded), so a call
//! site's decode (`decode_arg_sources_shared`) drops a readonly parameter's
//! source by the slot's bit alone, with no name probe.

use super::*;

impl Interpreter {
    /// The readonly verdict of the sigilless variable `name` of `code` (the
    /// executing body) when the executing frame's record keeps it
    /// (`Some(true)` readonly, `Some(false)` writable), or `None` when the env
    /// marker is the answer. For a reader that has only the name: the slots
    /// the record keeps are searched for it.
    // Cost: O(k), k = slots whose verdict the record keeps (at most 64).
    #[inline]
    pub(crate) fn light_sigilless_sym_mark(
        &self,
        code: &CompiledCode,
        name: Symbol,
    ) -> Option<bool> {
        let marks = self.locals.verdicts();
        if marks.known == 0 || marks.code != code as *const CompiledCode as usize {
            return None;
        }
        let mut bits = marks.known;
        while bits != 0 {
            let slot = bits.trailing_zeros() as usize;
            bits &= bits - 1;
            if code.locals_sym.get(slot) == Some(&name) {
                return Some(marks.readonly & (1u64 << slot) != 0);
            }
        }
        None
    }

    /// [`Self::light_sigilless_sym_mark`] for `code`'s local `slot`, which
    /// must also be the recorded frame's own body.
    // Cost: O(1).
    #[inline]
    pub(crate) fn light_sigilless_slot_mark(
        &self,
        code: &CompiledCode,
        slot: usize,
    ) -> Option<bool> {
        self.locals
            .verdicts()
            .slot(code as *const CompiledCode as usize, slot)
    }

    /// Whether the executing frame keeps a readonly parameter in its record:
    /// the gate in front of the readers that otherwise skip every sigilless
    /// question while no env marker was ever written.
    // Cost: O(1).
    #[inline]
    pub(crate) fn light_sigilless_readonly_live(&self) -> bool {
        self.locals.verdicts().readonly != 0
    }
    /// Whether `code`'s local `slot` is a sigilless binding marked readonly:
    /// the light frame's record when it keeps the slot, else the slot's env
    /// marker (`code.readonly_sym(slot)` set to `True`).
    // Cost: O(1), plus one env probe once any marker exists.
    #[inline]
    pub(crate) fn sigilless_slot_readonly_marked(&self, code: &CompiledCode, slot: usize) -> bool {
        if let Some(readonly) = self.light_sigilless_slot_mark(code, slot) {
            return readonly;
        }
        code.local_sym(slot)
            .is_none_or(crate::symbol::maybe_decl_cleared_meta)
            && code.readonly_sym(slot).is_some_and(|key| {
                crate::symbol::maybe_env_key(key)
                    && matches!(
                        self.env().get_sym(key).map(Value::view),
                        Some(ValueView::Bool(true))
                    )
            })
    }

    /// Record, in the executing frame's record, the verdict of the sigilless
    /// parameter slot `slot` of `code` (the frame's own body). `false` when
    /// the record cannot keep it (a slot past [`SlotVerdicts::CAPACITY`](crate::runtime::locals::SlotVerdicts::CAPACITY)), so
    /// the caller writes the env marker instead.
    // Cost: O(1).
    #[inline]
    pub(super) fn record_sigilless_slot_verdict(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        readonly: bool,
    ) -> bool {
        self.locals
            .verdicts_mut()
            .record(code as *const CompiledCode as usize, slot, readonly)
    }

    /// Record, after a general binder bound `code`'s parameters `params` and
    /// the frame's slots were seeded, the readonly verdict of each sigilless
    /// parameter the binder marked readonly in this frame's own env overlay.
    /// The call sites of the body then drop such a source by the slot's bit
    /// (`decode_arg_sources_shared`), as they do for a light frame's.
    // Cost: O(s), s = sigilless parameters of `params` (O(1) when none).
    pub(super) fn record_bound_sigilless_verdicts(
        &mut self,
        code: &CompiledCode,
        params: &[crate::ast::ParamDef],
    ) {
        if !crate::env::sigilless_readonly_keys_possible() {
            return;
        }
        for &(slot, key) in code.sigilless_param_slots(params) {
            if matches!(
                self.env().overlay_get_sym(key).map(Value::view),
                Some(ValueView::Bool(true))
            ) {
                self.record_sigilless_slot_verdict(code, slot as usize, true);
            }
        }
    }
}
