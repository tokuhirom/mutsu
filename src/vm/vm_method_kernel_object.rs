//! What a method kernel (`vm_method_kernel`) answers about objects: the truth
//! and `.defined` of a plain object or user type object, and the attribute
//! stores a phase-step kernel buffers (ADR-22710).

use super::vm_method_kernel::MAX_KERNEL_STORES;
use super::vm_method_kernel_value::KV;
use super::*;

/// The attribute stores a phase-step kernel has buffered (ADR-22710 D2), in
/// body order: `(local slot, value)`.
pub(super) struct StoreBuf {
    pub(super) len: usize,
    pub(super) items: [(u32, KV); MAX_KERNEL_STORES],
}

impl StoreBuf {
    pub(super) fn new() -> Self {
        Self {
            len: 0,
            items: std::array::from_fn(|_| (u32::MAX, KV::I(0))),
        }
    }

    /// The value buffered for local slot `idx`, if the body stored it.
    // Cost: O(s), s = stores so far (at most `MAX_KERNEL_STORES`).
    pub(super) fn get(&self, idx: u32) -> Option<&KV> {
        self.items[..self.len]
            .iter()
            .find(|(slot, _)| *slot == idx)
            .map(|(_, v)| v)
    }
}

impl Interpreter {
    /// A kernel value's truth as `eval_truthy` answers it: a built-in
    /// value's own ([`KV::truthy`]), and a plain object's through
    /// [`Self::kernel_object_answer`]. A class's `defined` does not decide its
    /// truth (rakudo's instances boolify through `Bool` alone).
    // Cost: O(1); an object adds one memoized probe.
    pub(super) fn kernel_truthy(&mut self, v: &KV) -> Option<bool> {
        match v {
            KV::O(object) => self.kernel_object_answer(object, crate::symbol::wk::bool_method()),
            _ => v.truthy(),
        }
    }

    /// `object.Bool` or `object.defined` (`method`) for a plain object whose
    /// class cannot resolve `method` to a method of its own: no level of its
    /// MRO declares it and no composed built-in role answers it
    /// (`class_may_declare_method`, the probe `instance_truthy` skips its
    /// resolution on). Then both are `Mu`'s: the object's raw truth, as
    /// `instance_truthy` answers it there, and `True`. `None` (a bail) for a
    /// class that may declare it, and for a `Failure`, whose answers are its
    /// own.
    // Cost: O(1) on the probe memo's hit.
    pub(super) fn kernel_object_answer(&mut self, object: &Value, method: Symbol) -> Option<bool> {
        let Some(class) = object.plain_instance_class() else {
            // A code object (no mixin: that is another value) answers as
            // `Mu`: defined and true.
            if matches!(object.view(), ValueView::Sub(_)) {
                return Some(true);
            }
            return self.kernel_type_object_answer(object, method);
        };
        if crate::value::failure_class::is_failure_class(class) {
            return None;
        }
        // A mixin type composed on another thread is registered first, as
        // `instance_truthy` does before its probe.
        self.adopt_published_mixin(class.as_str());
        if self.class_may_declare_method(class, method) {
            return None;
        }
        Some(method == crate::sym!("defined") || object.truthy())
    }

    /// [`Self::kernel_object_answer`] for a user type object: undefined and
    /// false unless its class can resolve `method` to a method of its own (a
    /// role's type object boolifies through `Mu` whatever the role declares,
    /// as `eval_truthy` answers it).
    // Cost: O(1) on the probe memo's hit.
    fn kernel_type_object_answer(&mut self, object: &Value, method: Symbol) -> Option<bool> {
        let ValueView::Package(name) = object.view() else {
            return None;
        };
        if name.with_str(|s| s.contains("+{")) {
            return None;
        }
        let is_role = self.types.registry().roles.contains_key(name.as_str());
        if is_role && method != crate::sym!("defined") {
            return Some(false);
        }
        self.adopt_published_mixin(name.as_str());
        if self.class_may_declare_method(name, method) {
            return None;
        }
        Some(false)
    }

    /// `.elems` of the receiver's `@`/`%` attribute behind local slot `idx`
    /// of `body` (`KOp::AttrElems`), as the built-in row answers it: the
    /// length of a reified, unshaped Array or of a Hash, neither with a role
    /// composed in. `None` (a bail) for anything else, and whenever a user
    /// could have changed what `.elems` means for the value: a wrapped
    /// built-in `elems`, or a user override of it
    /// (`native_lever_a_user_override_sym`).
    // Cost: O(1): one attribute-site load, the value's tag and the override
    // probes.
    pub(super) fn kernel_attr_elems(
        &mut self,
        body: &CompiledCode,
        idx: usize,
        receiver: &Value,
    ) -> Option<KV> {
        let (layout_id, slot) = body.attr_sites.cached(body.attr_site_words(), idx)?;
        let ValueView::Instance { attributes, .. } = receiver.view() else {
            return None;
        };
        let value = attributes.peek(|map| {
            if map.layout()?.id() != layout_id || map.has_undeclared() {
                return None;
            }
            map.slot_vivify(slot).cloned()
        })?;
        Some(KV::I(
            self.builtin_aggregate_len(&value, crate::sym!("elems"))?,
        ))
    }

    /// The length of a reified, unshaped Array or of a Hash, neither with a
    /// role composed in, when the built-in `method` (`elems`, `Bool`) answers
    /// for it: `None` for anything else, a wrapped built-in, or a user
    /// override of `method` (`native_lever_a_user_override_sym`).
    // Cost: O(1): the value's tag and the override probes.
    pub(super) fn builtin_aggregate_len(&mut self, value: &Value, method: Symbol) -> Option<i64> {
        let len = match value.view() {
            // Another thread may be shrinking the node: its length is read
            // under its stripe (ADR-0068).
            ValueView::Array(node, kind)
                if !kind.is_lazy()
                    && !node.composition.is_composed()
                    && !crate::value::shaped_array::is_shaped_array(value) =>
            {
                let _structure =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, value);
                node.len()
            }
            ValueView::Hash(node) if !node.composition.is_composed() => {
                let _structure =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, value);
                node.len()
            }
            _ => return None,
        };
        if self.types.wrap_chains_may_reach(value)
            || self.native_lever_a_user_override_sym(value, method)
        {
            return None;
        }
        i64::try_from(len).ok()
    }
}
