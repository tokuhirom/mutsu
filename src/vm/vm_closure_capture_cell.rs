//! A closure body's own captured `$` variable, reached through the entry the
//! call made for it in the frame's env tier (ADR-23784, #17497).
//!
//! `{ $k = $y }`, `{ $k++ }` and `{ $k }` use `$k` by name: the store needs
//! the readonly and type checks, and a body that ends with the variable hands
//! out its container. Both closure calls (`vm_closure_light_call`,
//! `call_compiled_closure_in_unit`) put the captured cell into the frame's own
//! tier under that name, where a by-name access finds it first. These lanes
//! take it from there without the by-name cascade, and decline whenever some
//! other table could answer for the name.

use super::*;

impl Interpreter {
    /// The captured cell of `name_idx`, a variable the running closure body
    /// writes (`LightClosureShape::written_captures`).
    // Cost: O(w), w = the captured variables the body writes; O(1) for any
    // other code.
    #[inline]
    pub(super) fn closure_capture_cell(
        &self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<&Value> {
        let shape = code.light_closure_shape.get()?.as_ref()?;
        if shape.written_captures.is_empty() {
            return None;
        }
        let sym = code.const_sym(name_idx);
        if !shape.written_captures.contains(&sym) {
            return None;
        }
        self.env()
            .overlay_get_sym(sym)
            .filter(|v| v.is_container_ref())
    }

    /// The `WrapVarRef; CaptureVarCell` after the read of a captured variable,
    /// which hands out the variable's container as the body's value. Leaves on
    /// the stack what `CaptureVarCell` then passes through: the captured cell,
    /// the value itself of a readonly variable, or a cell of its own for one
    /// captured by value. `false`, with nothing touched, for a value that is
    /// not a plain scalar and for a name some other table may answer for.
    // Cost: O(c), c = the captured variables the body names.
    pub(super) fn hand_out_captured_tail_scalar(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        upvalue: u32,
    ) -> bool {
        let sym = code.const_sym(name_idx);
        let Some(Some(shape)) = code.light_closure_shape.get() else {
            return false;
        };
        if !shape.named_captures.contains(&sym)
            || !self
                .stack
                .last()
                .is_some_and(Value::is_inert_scalar_store_payload)
            || !self
                .captured_name_is_plain(crate::vm::vm_value_helpers::const_str(code, name_idx), sym)
        {
            return false;
        }
        let Some(held) = self.env().overlay_get_sym(sym) else {
            return false;
        };
        // The name shows another variable than the one the read answered: a
        // module's `my $z` beside the main file's.
        if let Some(Some(captured)) = self.upvalues.get(upvalue as usize)
            && !Self::bound_container(captured.clone())
                .same_binding(&Self::bound_container(held.clone()))
        {
            return false;
        }
        let readonly = self.lexicals.readonly_kind_sym(sym).is_some();
        if let ValueView::ContainerRef(cell) = held.view() {
            if readonly
                || cell.readonly_kind().is_some()
                || held.container_ref_is_itemized()
                || !held.deref_clone().is_inert_scalar_store_payload()
            {
                return false;
            }
            let cell = held.clone();
            #[cfg(debug_assertions)]
            if let ValueView::ContainerRef(arc) = cell.view() {
                self.debug_assert_upvalue_cell_is_binding(&sym.resolve(), sym, &arc);
            }
            // `$q := @a[0]`: the element's container, not the binding cell the
            // closure shares with the frame that declares `$q`.
            let bound = Self::bound_container(cell);
            if matches!(bound.view(), ValueView::ContainerRef(c) if c.readonly_kind().is_some()) {
                return false;
            }
            if let Some(top) = self.stack.last_mut() {
                *top = bound;
            }
            return true;
        }
        if !held.is_inert_scalar_store_payload() {
            return false;
        }
        if !readonly && let Some(value) = self.stack.pop() {
            self.stack.push(value.into_container_ref());
        }
        true
    }

    /// Whether no by-name metadata that a store or a container read acts on
    /// can belong to `name`: an escaping `our` capture, a package `our`
    /// scalar, a pending alias bind, an atomic variable, a type constraint, a
    /// sigilless alias or readonly marker, or a recorded alias.
    // Cost: O(1).
    pub(super) fn captured_name_is_plain(&self, name: &str, sym: Symbol) -> bool {
        !crate::runtime::runtime_var_meta::env_type_constraint_seen_for(sym)
            && self.captured_name_is_plain_but_for_type(name, sym)
    }

    /// [`Self::captured_name_is_plain`] for a name that may carry a type
    /// constraint: the caller has the variable's cell, which records its own.
    // Cost: O(1).
    pub(super) fn captured_name_is_plain_but_for_type(&self, name: &str, sym: Symbol) -> bool {
        self.lexicals.escaping_our_lexical_names.is_empty()
            && self.coherence.pending_alias_bind_names.is_empty()
            && !crate::runtime::atomic_names::atomic_name_possible(name)
            && !crate::sigilless_alias_index::alias_key_possible(
                crate::meta_ns::MetaNs::SigillessAlias.key(sym),
            )
            && !(crate::env::sigilless_readonly_keys_possible()
                && crate::sigilless_alias_index::alias_key_possible(
                    crate::meta_ns::MetaNs::SigillessReadonly.key(sym),
                ))
            && crate::sigilless_alias_index::aliases_of(sym).is_empty()
            // A package `our $x` a module routine names bare: its by-name
            // store finds the package cell (`vm_our_package_vars`), which the
            // closure's frozen entry need not be (an `EVAL`'d unit captures
            // the loading script's same-named lexical).
            && (self.lexicals.our_scalar_cell_names.is_empty()
                || !self.lexicals.our_scalar_cell_names.contains(name))
    }
}
