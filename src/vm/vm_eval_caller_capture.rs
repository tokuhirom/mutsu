//! The variables around an `EVAL` call, captured by a routine the `EVAL`'d
//! unit declares (#24184).
//!
//! `my &g = { my $x = 5; EVAL q[sub m { $x }; m] }` declares `m` in a frame
//! that owns no slot of `$x`: the variable is the caller's, bound by name in
//! the env the unit runs in. A closure of the unit takes it from there when it
//! is created; a named routine or a method takes it when it is declared, so
//! that it does not depend on who calls it.

use super::*;

impl Interpreter {
    /// The caller's variable `sym` that a routine declared here, at the top
    /// level of the `EVAL` unit `code`, closes over: its shared cell,
    /// which a variable without one gets now.
    /// `None` when this is no such place, when the unit declares the name
    /// itself, and for a name that is not a variable of the caller.
    // Cost: O(l + d), l = `code`'s locals, d = env tiers probed.
    pub(super) fn eval_caller_capture(
        &mut self,
        code: &CompiledCode,
        sym: Symbol,
    ) -> Option<Value> {
        if !self.at_eval_unit_top_level()
            || self.module.eval_unit_capture_key.is_none()
            || self.module.module_load_active()
            || self.io.is_thread_clone()
        {
            return None;
        }
        let name = sym.as_str();
        if !crate::env::is_user_variable_key(name)
            || crate::qualified::is_qualified(sym)
            || code.locals.iter().any(|local| local == name)
        {
            return None;
        }
        let value = self.env().get_sym(sym)?.clone();
        if value.is_nil() {
            return None;
        }
        if value.is_container_ref() || name.starts_with('\\') {
            return Some(value);
        }
        // The key of the scalar `$Local` is that of a type `Local` too.
        if let ValueView::Package(ty) = value.view()
            && ty.with_str(|ty| {
                ty.split('\u{0}')
                    .next()
                    .is_some_and(|ty| ty == name || ty.rsplit("::").next() == Some(name))
            })
        {
            return None;
        }
        Some(self.box_eval_caller_variable(sym, value))
    }

    /// Give the variable `sym` of the code that called the running `EVAL`,
    /// which holds the plain `value`, a shared cell in the env.
    // Cost: O(1) expected: one env write, and the probes for its type.
    pub(crate) fn box_eval_caller_variable(&mut self, sym: Symbol, value: Value) -> Value {
        let name = sym.as_str();
        let cell = value.into_container_ref();
        if let ValueView::ContainerRef(inner) = cell.view() {
            // The type of a slot of the calling code is in that code only.
            let constraint = (!name.starts_with(['@', '%']))
                .then(|| {
                    self.declared_scalar_type(name)
                        .or_else(|| self.caller_baked_scalar_type(name))
                })
                .flatten();
            self.seed_container_cell_constraint(&inner, name, constraint);
        }
        self.env_mut().insert_sym(sym, cell.clone());
        // The call site of the `EVAL` moves the cell into the caller's slot
        // (`writeback_carrier_writes`), keeping the env and the slot of one
        // mind (ADR-0097 §15, #20858).
        self.coherence.note_caller_env_write(name);
        cell
    }
}
