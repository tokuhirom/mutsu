//! The containers a construction kernel gives each instance of its own: empty,
//! or a copy of what a constant default builds.

use super::FreshAttr;
use crate::runtime::{ClassAttributeDef, Interpreter};
use crate::symbol::Symbol;
use crate::value::{AttrMap, Value, ValueView};

impl FreshAttr {
    /// A new container for one instance.
    // Cost: O(e), e = elements of the default.
    pub(super) fn container(&self) -> Value {
        match self.contents.as_ref().map(Value::view) {
            Some(ValueView::Array(items, kind)) => {
                Value::array_with_kind(crate::gc::Gc::new((**items).clone()), kind)
            }
            Some(ValueView::Hash(map)) => {
                let copy = crate::gc::Gc::new((**map).clone());
                Value::hash_with_data_itemized(copy, self.sigil == '$')
            }
            _ if self.sigil == '@' => Value::real_array(Vec::new()),
            _ => Value::hash(crate::value::ValueMap::default()),
        }
    }

    /// Store `own` as the attribute's first value: what a default gives, or
    /// the seed of an attribute without one.
    // Cost: O(1).
    pub(super) fn store(&self, attrs: &mut AttrMap, own: Value) {
        match (self.slot, self.contents.is_some()) {
            (Some(slot), true) => {
                attrs.insert_at_slot(slot as usize, own);
            }
            (Some(slot), false) => attrs.insert_seed_at_slot(slot as usize, own),
            (None, true) => {
                attrs.insert(self.sym, own);
            }
            (None, false) => attrs.insert_seed(self.sym, own),
        }
    }
}

impl Interpreter {
    /// The container the default `arg` of `attr` builds for an instance of
    /// `class`, as the general path stores it, when it is made of compile-time
    /// constants alone (`has @.l = 1, 2`). `None` for any other default, one
    /// with nested containers included: a copy would share them.
    // Cost: O(n + e), n = ops of the default, e = elements it builds.
    pub(super) fn constant_attr_container(
        &mut self,
        class: Symbol,
        attr: &ClassAttributeDef,
        arg: &crate::opcode::DeclTraitArg,
    ) -> Option<Value> {
        let crate::opcode::DeclTraitArg::Compiled(chunk) = arg else {
            return None;
        };
        if !matches!(attr.sigil, '$' | '@' | '%') || !chunk.builds_constant_container() {
            return None;
        }
        // The chunk reads neither `self` nor an attribute.
        let built = self
            .eval_attr_default_expr(
                class.as_str(),
                class,
                arg,
                &Value::package(class),
                &AttrMap::default(),
                crate::runtime::attr_build_defaults::AttrDeclScope::of(attr),
            )
            .ok()?;
        let held = self
            .attr_initial_value(class.as_str(), &attr.name, attr.sigil, built)
            .ok()?;
        let held = Self::itemize_attr_store_value(attr.sigil, held);
        let flat = |item: &Value| item.is_builtin_scalar();
        match held.view() {
            ValueView::Array(items, kind)
                if attr.sigil != '%'
                    && !kind.is_shaped()
                    && !items.is_lazy()
                    && items.iter().all(flat) => {}
            ValueView::Hash(map) if attr.sigil != '@' => {
                // The value of a lone pair (`= a => 1`) is still in the
                // pair's container, which the copies must not share.
                let mut data = (**map).clone();
                for value in data.map.values_mut() {
                    *value = value.deref_container();
                }
                if !data.map.values().all(flat) {
                    return None;
                }
                let data = crate::gc::Gc::new(data);
                return Some(Value::hash_with_data_itemized(data, attr.sigil == '$'));
            }
            _ => return None,
        }
        Some(held)
    }
}
