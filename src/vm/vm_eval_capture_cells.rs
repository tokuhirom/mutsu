//! A closure an `EVAL` creates over a lexical of the code that called it
//! (ADR-12529 §3, slice 28).
//!
//! ```raku
//! sub run(&c) { c() }
//! my $h;
//! my $handle = EVAL '{ $h ~= "x" }';
//! run { $handle() };
//! say $h;   # x
//! ```
//!
//! The `EVAL`'d unit is compiled on its own, so the caller's `$h` is not one
//! of its locals: the unit reads and writes it by name, on the env it runs
//! on, which is the caller's. A closure the unit creates captured the plain
//! value from there, and its write reached `$h` only when the call that ran
//! it returned and each frame's return merge copied it back. Now the
//! closure's capture promotes such a binding to a shared cell in the env
//! instead, and logs the name for the `EVAL` carrier, whose call site then
//! moves the cell into the caller's slot (`writeback_carrier_writes`): the
//! caller, the closure and its siblings share one container from then on.

use super::*;

impl Interpreter {
    /// Promote every name the closure `cc` writes that the creating `code`
    /// has no slot for, and that the running env binds to a plain user
    /// lexical, to a shared cell in that env. Only inside an `EVAL`'d unit,
    /// whose free names are the calling code's lexicals.
    // Cost: O(w), w = names `cc` writes; O(1) outside an `EVAL`.
    pub(super) fn cell_eval_captured_caller_lexicals(
        &mut self,
        code: &CompiledCode,
        cc: &CompiledCode,
    ) {
        if cc.free_var_writes.is_empty()
            || !self
                .env()
                .get("__mutsu_in_eval")
                .is_some_and(|v| v.truthy())
        {
            return;
        }
        for sym in &cc.free_var_writes {
            if code.locals_sym.contains(sym) || !sym.with_str(crate::env::is_plain_user_lexical) {
                continue;
            }
            let Some(cur) = self.env().get_sym(*sym) else {
                continue;
            };
            if cur.is_container_ref() || !Self::is_writeback_safe_scalar(cur) {
                continue;
            }
            let cell = cur.clone().into_container_ref();
            self.mark_boxed_env_term(*sym, &cell);
            self.env_mut().insert_sym(*sym, cell);
            sym.with_str(|name| self.coherence.note_caller_env_write(name));
        }
    }

    /// The binding cell for a rebind, inside an `EVAL`'d unit, of the scalar
    /// `name` of the code that called the `EVAL` (`:($x) := \(4)`, the one bind
    /// rakudo allows there). The cell the variable already shares with a
    /// closure becomes the binding cell, so that the closure sees the new
    /// binding; a container another variable is bound to stays that variable's,
    /// and `name` gets a cell of its own. The carrier log then hands the cell
    /// to the caller's slot (`writeback_carrier_writes`).
    // Cost: O(1) outside an `EVAL`; O(e) in one, e = entries of the env.
    pub(super) fn eval_caller_rebind_cell(
        &mut self,
        code: &CompiledCode,
        name: Symbol,
    ) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
        if !self
            .env()
            .get("__mutsu_in_eval")
            .is_some_and(|v| v.truthy())
            || code.locals_sym.contains(&name)
            || !name.with_str(|n| {
                crate::env::is_plain_user_lexical(n) && !n.starts_with(['@', '%', '&'])
            })
        {
            return None;
        }
        let current = self.env().get_sym(name)?.clone();
        name.with_str(|n| self.coherence.note_caller_env_write(n));
        let shared = match current.view() {
            ValueView::ContainerRef(cell)
                if !self.env().iter().any(|(other, value)| {
                    *other != name
                        && matches!(value.view(), ValueView::ContainerRef(c)
                            if crate::gc::Gc::ptr_eq(&c, &cell))
                }) =>
            {
                Some(cell.clone())
            }
            _ => None,
        };
        Some(shared.unwrap_or_else(|| {
            crate::gc::Gc::new(crate::value::ContainerCell::new(current.into_deref()))
        }))
    }
}
