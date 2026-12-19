//! The `is IterationBuffer` storage questions of `nqp::create` and `.new`
//! (#17627, #17930): split from `nqp_create.rs` to keep that file small.

use super::*;

impl Interpreter {
    /// An `is IterationBuffer` `VMArray` class keeps its elements in a
    /// reserved array attribute, which nqp code (`nqp::push(self, ...)`) writes
    /// into from the first statement of a method. `nqp::create` seeds it
    /// ([`Self::create_instance`]), so `.new` / `.bless` do as well; a
    /// P6opaque subclass gets none (#17627, #17930).
    // Cost: O(d), d = MRO depth of `class`.
    pub(crate) fn seed_iteration_buffer_storage(
        &self,
        class: &str,
        attrs: &mut crate::value::AttrMap,
        class_mro: &[Symbol],
    ) {
        let items = super::nqp_ops_list::iteration_buffer_items_key();
        if class_mro.iter().any(|name| *name == crate::symbol::wk::iteration_buffer_class())
            && !attrs.contains_key(items)
            && !self.is_opaque_iteration_buffer_class(class)
        {
            attrs.insert(items, Value::real_array(Vec::new()));
        }
    }

    /// Whether `class` inherits from `IterationBuffer` without declaring
    /// `is repr('VMArray')`, which leaves it `P6opaque` as in Rakudo: the
    /// `VMArray` representation is not inherited (#17627).
    // Cost: O(d), d = MRO depth of `class`.
    pub(crate) fn is_opaque_iteration_buffer_class(&self, class: &str) -> bool {
        self.is_opaque_iteration_buffer_class_sym(Symbol::intern(class))
    }

    /// [`Self::is_opaque_iteration_buffer_class`] for a class already held
    /// as a symbol, memoized for the last class asked
    /// (`opaque_iteration_buffer_memo`): every positional `nqp::` op on an
    /// instance asks it, and the MRO walk re-hashed the class name each time.
    // Cost: O(1) on a memo hit; O(d) otherwise, d = MRO depth of `class`.
    pub(crate) fn is_opaque_iteration_buffer_class_sym(&self, class: Symbol) -> bool {
        let generation = self.types.registry_decl_generation();
        if let Some((built, memo_class, answer)) = self.caches.opaque_iteration_buffer_memo.get()
            && built == generation
            && memo_class == class
        {
            return answer;
        }
        let answer = class != crate::symbol::wk::iteration_buffer_class()
            && !self
                .types.registry()
                .vmarray_classes
                .contains(crate::qualified::unqualified_part(class).as_str())
            && self
                .types.mro_syms_readonly(class.as_str())
                .iter()
                .any(|name| *name == crate::symbol::wk::iteration_buffer_class());
        self.caches
            .opaque_iteration_buffer_memo
            .set(Some((generation, class, answer)));
        answer
    }
}
