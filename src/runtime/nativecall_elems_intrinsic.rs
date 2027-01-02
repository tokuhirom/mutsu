//! ADR-22471 amendment 2, D7: `.elems` on a `CArray` instance answers
//! `nqp::elems(self)` without the method frame.
//!
//! The pinned `NativeCall/Types.rakumod` declares, in class `CArray`,
//! `method elems(::?CLASS:D:) { nqp::elems(self) }`. When that candidate is
//! the one an argument-less `.elems` reaches on a concrete instance (the first
//! class of the receiver's MRO declaring `elems` is the pinned `CArray`, and
//! every `elems` candidate it declares comes from the pinned file), the call
//! runs the `nqp::elems` op on the receiver: the same Rust function, with the
//! same operand, so the answer (and the error of an unmanaged C array) is the
//! method's. The class check is remembered per receiver class for the
//! registry write generation (an `augment` or a `^add_method` writes the
//! registry). `MUTSU_NATIVECALL_INTRINSICS=0` turns it off.

use super::*;
use crate::runtime::nativecall_intrinsic::{
    CARRAY_CLASS, is_pinned_nativecall_types_source, nativecall_intrinsics_enabled,
};

impl Interpreter {
    /// What a `CArray` of `num` elements stores for `value`, which its
    /// `ASSIGN-POS` takes as `$value.Num`: a Num itself, or the built-in `.Num`
    /// of an Int or a rational. `None` for any other value, and when the
    /// program gives those types a `Num` of its own.
    // Cost: O(1) for word-sized numbers, O(b) for b bits.
    pub(super) fn carray_num_element(&mut self, value: Value) -> Option<Value> {
        match value.view() {
            ValueView::Num(_) => return Some(value),
            ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..) => {}
            _ => return None,
        }
        if self.types.wrap_chains_may_reach(&value)
            || self.native_lever_a_user_override_sym(&value, crate::sym!("Num"))
        {
            return None;
        }
        crate::builtins::method_table::scalars::coerce::num_of(&value)
    }

    /// The `CallMethod` / `CallMethodMut` site form: an argument-less,
    /// unmodified, unquoted `.elems` whose receiver (the stack top) is a
    /// pinned `CArray` instance is replaced on the stack by its answer.
    /// `None` leaves the stack untouched for the method dispatch.
    // Cost: O(1) to refuse; else as `try_carray_elems_intrinsic`.
    pub(crate) fn try_carray_elems_site(
        &mut self,
        name: Symbol,
        arity: u32,
        modified: bool,
        quoted: bool,
    ) -> Option<Result<(), RuntimeError>> {
        if arity != 0 || modified || quoted || name != crate::sym!("elems") {
            return None;
        }
        let receiver = self.stack.last()?;
        receiver.plain_instance_class()?;
        let receiver = receiver.clone();
        let result = self.try_carray_elems_intrinsic(&receiver)?;
        Some(result.map(|value| {
            self.stack.pop();
            self.stack.push(value);
        }))
    }

    /// `$c.elems` for an instance `receiver` of a `CArray` class whose
    /// `elems` is the pinned candidate (module docs). `None` leaves the call
    /// to the method dispatch, untouched.
    // Cost: O(1) expected on a remembered class: a generation read, one hash
    // probe, then the op; a class not seen this generation adds O(m + c),
    // m = its MRO, c = `elems` candidates checked.
    pub(crate) fn try_carray_elems_intrinsic(
        &mut self,
        receiver: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if !nativecall_intrinsics_enabled() {
            return None;
        }
        let class = receiver.plain_instance_class()?;
        if !self.carray_elems_is_pinned(class) {
            return None;
        }
        // A managed array: the length the `nqp::elems` op reads, without the
        // op lookup (an unmanaged view keeps the op and its error).
        if crate::runtime::CArrayView::of(receiver).is_none()
            && let Some((_, attributes)) = crate::value::value_buf::buf_target(receiver)
            && let Some(len) = crate::value::value_buf::buf_len(&attributes)
        {
            return Some(Ok(Value::int(len as i64)));
        }
        let id = crate::nqp_op_ids::nqp_op_id("elems")?;
        Some(self.dispatch_nqp_op_by_id(id, std::slice::from_ref(receiver)))
    }

    /// Whether `.elems` on an instance of `class` reaches the pinned `CArray`
    /// candidate, remembered for the registry write generation.
    // Cost: O(1) expected when remembered; else O(m + c) as above.
    fn carray_elems_is_pinned(&mut self, class: Symbol) -> bool {
        let generation = self.types.registry_write_generation();
        if let Some(&(seen, pinned)) = self.caches.carray_elems_pinned.get(&class)
            && seen == generation
        {
            return pinned;
        }
        let pinned = self.carray_elems_resolves_to_pinned(class);
        self.caches
            .carray_elems_pinned
            .insert(class, (generation, pinned));
        pinned
    }

    // Cost: O(m + c), m = `class`'s MRO, c = the owner's `elems` candidates.
    fn carray_elems_resolves_to_pinned(&mut self, class: Symbol) -> bool {
        let elems = crate::sym!("elems");
        let mro = self.types.class_mro(class.as_str());
        let registry = self.types.registry();
        let Some(owner) = mro
            .iter()
            .copied()
            .find(|cn| registry.user_method_overloads_sym(*cn, elems).is_some())
        else {
            return false;
        };
        owner.as_str() == CARRAY_CLASS
            && registry
                .user_method_overloads_sym(owner, elems)
                .is_some_and(|defs| {
                    !defs.is_empty()
                        && defs.iter().all(|def| {
                            def.source_file
                                .as_deref()
                                .is_some_and(is_pinned_nativecall_types_source)
                        })
                })
    }
}
