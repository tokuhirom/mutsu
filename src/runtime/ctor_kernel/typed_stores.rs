//! What a construction kernel stores itself beyond plain values: native
//! scalars and `%` attributes with a nominal element type.

use super::CtorKernel;
use crate::runtime::{Interpreter, NativeCtorPlan};
use crate::value::{AttrMap, Value, ValueView};

/// The native scalar kind a kernel stores without the general path.
#[derive(Clone, Copy)]
pub(super) enum NativeKind {
    Str,
    Num,
    Int,
}

impl NativeKind {
    /// The kind a native attribute constraint names, for the three the kernel
    /// stores (a sized `int8`/`uint16`/... wraps, which it leaves alone).
    // Cost: O(1).
    pub(super) fn of(tc: &str) -> Option<Self> {
        match tc {
            "str" => Some(Self::Str),
            "num" | "num64" => Some(Self::Num),
            "int" | "int64" => Some(Self::Int),
            _ => None,
        }
    }

    /// Whether `value` is a plain value of this kind.
    // Cost: O(1).
    pub(super) fn admits(self, value: &Value) -> bool {
        match self {
            Self::Str => matches!(value.view(), ValueView::Str(_)),
            Self::Num => matches!(value.view(), ValueView::Num(_)),
            Self::Int => matches!(value.view(), ValueView::Int(_)),
        }
    }
}


impl Interpreter {
    /// Seeds each `%` attribute with a nominal element type that no argument
    /// provides with its own empty hash, finalized as the general path
    /// finalizes it. `None` hands the construction back to the general path.
    // Cost: O(fresh typed attributes).
    pub(super) fn seed_fresh_typed_hashes(
        &mut self,
        plan: &NativeCtorPlan,
        kernel: &CtorKernel,
        attrs: &mut AttrMap,
    ) -> Option<()> {
        for &(attr_idx, slot) in kernel.fresh_typed.iter() {
            let tc = plan.attr_constraints[attr_idx as usize].as_deref()?;
            let name = &plan.class_attrs[attr_idx as usize].name;
            let empty = Value::hash(crate::value::ValueMap::default());
            let seeded = self
                .finalize_typed_container_attr(
                    plan.class_attrs[attr_idx as usize].declaring_package,
                    name,
                    '%',
                    tc,
                    empty,
                )
                .ok()?;
            match slot {
                Some(slot) => attrs.insert_seed_at_slot(slot as usize, seeded),
                None => attrs.insert_seed(plan.attr_syms[attr_idx as usize], seeded),
            }
        }
        Some(())
    }
}
