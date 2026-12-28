//! `Pair.new(key, value)` on the built-in `Pair` type object.
//!
//! The general `CallMethod` / `CallMethodMut` path reached the native `Pair`
//! constructor (`build_native_pair_value`) only after the plain-method lane
//! key, the native method probe, the Seq / lazy / storage-delegate receiver
//! gates and the compiled-method dispatch had each declined the type object
//! (~25k instructions per call; `Math::SparseMatrix::CSR.rules` builds one
//! `Pair` per stored value). This lane answers the plain two-positional form
//! directly, for the same arguments that constructor would see.

use super::*;

impl Interpreter {
    /// `Pair.new(k, v)` with the receiver and both arguments on the stack top,
    /// answered as the native constructor would. Declines unless the receiver
    /// is the built-in `Pair` (no user class of that name, no user or
    /// augmented `new`, no `.wrap` of a `new`, no user `^find_method`), and
    /// unless both arguments are plain values: a built-in scalar or a
    /// non-lazy, non-itemized `Array` / `List`, or the element container of a
    /// scalar (`Pair.new($k, @a[$i])`), which the pair's value keeps and its
    /// key reads. A variable passed as the value (`Pair.new($k, $v)`, tagged by
    /// `WrapVarRef`) gives the pair its container; only the op that compiles
    /// such a tag takes one (`variables`). A `Pair` (a named argument), a
    /// `Seq`, a `Junction` or anything else keeps the general path, which
    /// reads, binds or rejects it.
    // Cost: O(1) to decide; one `Pair` allocation, and for a variable its
    // container's capture: O(1) with a slot, O(l) by name, l = frame locals.
    pub(super) fn try_pair_new_lane(
        &mut self,
        code: &CompiledCode,
        method_sym: crate::symbol::Symbol,
        arity: u32,
        modifier: bool,
        quoted: bool,
        variables: bool,
    ) -> Option<Result<(), RuntimeError>> {
        if arity != 2
            || modifier
            || quoted
            || method_sym != crate::symbol::wk::new_method()
            || self.accessor_ref().get()
        {
            return None;
        }
        let target_idx = self.stack.len().checked_sub(3)?;
        if self.stack[target_idx].package_symbol() != Some(crate::sym!("Pair")) {
            return None;
        }
        let (key, value) = (&self.stack[target_idx + 1], &self.stack[target_idx + 2]);
        let plain_value = match value.view() {
            ValueView::VarRef { value, .. } => variables && plain_pair_part(value),
            _ => plain_pair_part(value),
        };
        if !plain_value || !plain_pair_part(key) {
            return None;
        }
        if self.types.find_method_on(crate::sym!("Pair"))
            || self.types.registry().method_name_ever_wrapped("new")
            || self.types.user_declared_classes.contains("Pair")
            || self.has_user_method_sym("Pair", crate::symbol::wk::new_method())
        {
            return None;
        }
        let mut value = self.stack.pop()?;
        if let ValueView::VarRef {
            name, value: inner, ..
        } = value.view()
        {
            let captured =
                self.capture_rw_arg_cell(code, name.as_str(), inner.clone(), value.varref_slot());
            value = captured;
        }
        // As `build_native_pair_value`: the key goes without its container.
        let mut key = self.stack.pop()?;
        if key.is_container_ref() {
            key = key.deitemize_element();
        }
        self.stack.pop();
        // The bookkeeping the full path's argument decode performs for a call
        // without argument sources.
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.method_dispatch_pure = true;
        // ADR-0021 I2: a data constructor's result is positional-flavour.
        self.stack.push(Value::value_pair(key, value));
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "pair-new");
        Some(Ok(()))
    }
}

/// Whether `value` reaches the native `Pair` constructor unchanged from the
/// general path: a built-in scalar, or a plain (non-lazy, non-shaped,
/// non-itemized) `Array` / `List`, or a container holding such a scalar.
// Cost: O(1).
fn plain_pair_part(value: &Value) -> bool {
    if value.is_builtin_scalar() {
        return true;
    }
    match value.view() {
        ValueView::Array(_, kind) => matches!(kind, ArrayKind::Array | ArrayKind::List),
        ValueView::ContainerRef(cell) => cell.load().is_builtin_scalar(),
        _ => false,
    }
}
