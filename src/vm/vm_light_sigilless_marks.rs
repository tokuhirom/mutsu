//! The readonly verdicts of a positional-light frame's sigilless parameters,
//! kept per slot instead of as env markers (#19455).
//!
//! A sigilless parameter (`\v`) bound to a value is a readonly term; bound to
//! a container it writes through. The general binder records the verdict as
//! the env key `__mutsu_sigilless_readonly::<name>`, and every reader asks the
//! env by name. On the positional-light path that write was the frame's first
//! by-name write, so it made the frame's born-empty env overlay allocate (and
//! then drop) on every call.
//!
//! For a parameter slot that only the routine's own ops can name
//! ([`CompiledCode::lean_sigilless_param_slot`]) the light binder records the
//! verdict in [`LightSigillessMarks`] instead, and the readers those ops reach
//! ask [`Interpreter::light_sigilless_slot_mark`] (or its by-name form) before the env: the
//! assignment check (`CheckReadOnly`, the `SetLocal` refusal and its
//! `STORE`/aggregate pass-through), `++`/`--`/`OP=`, `WrapVarRef` (a readonly
//! term passes its value, so a callee binds it readonly and an `is rw`
//! parameter refuses it), `.VAR`, and the bind-source test of `my \b = v`.
//! The record also answers for a writable parameter, which shadows a
//! same-named marker an outer frame left visible without writing one.

use super::*;
use crate::runtime::lexical_state::LightSigillessMarks;

impl Interpreter {
    /// The readonly verdict of the sigilless variable `name` when the
    /// executing frame is a light frame whose record keeps it (`Some(true)`
    /// readonly, `Some(false)` writable), or `None` when the env marker is the
    /// answer. For a reader that has only the name: while the light frame is
    /// live, any code running at its base is its own body.
    // Cost: O(1).
    #[inline]
    pub(crate) fn light_sigilless_sym_mark(&self, name: Symbol) -> Option<bool> {
        let marks = &self.lexicals.light_sigilless_marks;
        if marks.len == 0 || marks.base != self.locals.base() {
            return None;
        }
        marks.verdict(name)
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
        let marks = &self.lexicals.light_sigilless_marks;
        if marks.len == 0
            || marks.base != self.locals.base()
            || marks.code != code as *const CompiledCode as usize
        {
            return None;
        }
        marks.verdict(*code.locals_sym.get(slot)?)
    }

    /// Whether the executing frame keeps a readonly parameter in its record:
    /// the gate in front of the readers that otherwise skip every sigilless
    /// question while no env marker was ever written.
    // Cost: O(1).
    #[inline]
    pub(crate) fn light_sigilless_readonly_live(&self) -> bool {
        let marks = &self.lexicals.light_sigilless_marks;
        marks.readonly != 0 && marks.base == self.locals.base()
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
        crate::env::sigilless_readonly_keys_possible()
            && code.readonly_sym(slot).is_some_and(|key| {
                crate::symbol::maybe_env_key(key)
                    && matches!(
                        self.env().get_sym(key).map(Value::view),
                        Some(ValueView::Bool(true))
                    )
            })
    }

    /// Install `marks` as the record of the light frame just opened for `cf`,
    /// returning the record it replaces, which
    /// [`Self::close_light_sigilless_marks`] puts back when the frame closes.
    // Cost: O(1).
    pub(super) fn open_light_sigilless_marks(
        &mut self,
        cf: &CompiledFunction,
        mut marks: LightSigillessMarks,
    ) -> LightSigillessMarks {
        marks.base = self.locals.base();
        marks.code = std::sync::Arc::as_ptr(&cf.code) as usize;
        std::mem::replace(&mut self.lexicals.light_sigilless_marks, marks)
    }

    /// Put back the record [`Self::open_light_sigilless_marks`] replaced, as
    /// the light frame closes.
    // Cost: O(1).
    #[inline]
    pub(super) fn close_light_sigilless_marks(&mut self, saved: Option<LightSigillessMarks>) {
        if let Some(saved) = saved {
            self.lexicals.light_sigilless_marks = saved;
        }
    }
}
