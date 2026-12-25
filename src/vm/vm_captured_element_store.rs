//! The lean element store for a captured `@` or `%` variable (#17497).
//!
//! `-> $i { @a[$i] = 1 }` compiles to `IndexAssignExprNamed`: the closure's
//! code declares no `@a`, so the store finds the container by name. When the
//! code has a light closure shape, the shape lists the variables the body uses
//! as captured cells (`LightClosureShape::captured_receivers`), and the capture
//! holds each as the cell its declaring scope shares. The store then has the
//! one place `vm_var_assign_element_lean` needs, and takes that lane.

use super::vm_var_assign_element_lean::LeanStorePlace;
use super::*;

impl Interpreter {
    /// Store the value on the stack into the element of the captured variable
    /// that the index on the stack names. `true` = stored, `false` = declined
    /// with the stack untouched, as `try_lean_local_element_store`.
    // Cost: O(1) amortized, plus O(c) for the body's captured containers c,
    // the env probe, and O(k) to copy a new hash key, k = key bytes.
    pub(super) fn try_lean_captured_element_store(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_positional: bool,
        index_first: bool,
    ) -> bool {
        let Some(place) = self.captured_store_place(code, name_idx) else {
            return false;
        };
        if is_positional {
            self.try_lean_array_store(code, &place, name_idx, index_first)
        } else {
            self.try_lean_hash_store(code, &place, name_idx, index_first)
        }
    }

    /// The place of the captured `@`/`%` variable named by constant
    /// `name_idx`; `None` when the lean lanes cannot tell it.
    // Cost: O(c) for the body's captured containers c, plus the env probe.
    pub(super) fn captured_store_place(
        &self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<LeanStorePlace> {
        let shape = code.light_closure_shape.get()?.as_ref()?;
        let sym = code.const_sym(name_idx);
        if !shape.captured_receivers.contains(&sym) {
            return None;
        }
        self.captured_container_cell(sym)
            .map(LeanStorePlace::Captured)
    }

    /// The cell the env binds `sym` to, when no store of variables by name
    /// that a read or the general store asks first has the name too: a package
    /// block's lexicals, an `our` container, or a compunit's file-scope cell
    /// other than this one.
    // Cost: O(1) expected, plus the env probe.
    fn captured_container_cell(&self, sym: Symbol) -> Option<Value> {
        let bound = self.env().get_sym(sym)?;
        let ValueView::ContainerRef(cell) = bound.view() else {
            return None;
        };
        let name = sym.as_str();
        if (!self.lexicals.package_lexicals.read().is_empty()
            && self.lexicals.package_lexicals.read().contains_name(name))
            || self.our_package_container_key(name).is_some()
            || self
                .unit_lexical_container_cell(name)
                .is_some_and(|unit| !crate::gc::Gc::ptr_eq(&unit, &cell))
        {
            return None;
        }
        Some(bound.clone())
    }
}
