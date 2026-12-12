//! The role composition an `Array`/`Hash` node carries after `does`
//! (ADR-20967 §3.1).
//!
//! In Rakudo `@a does R` reblesses the aggregate object itself, so every
//! holder of that object sees the role. mutsu's aggregate object is the
//! `Gc<ArrayData>` / `Gc<HashData>` node that every holder shares, so the
//! composition lives on the node, in this slot. `None` is a plain aggregate of
//! the node's declared kind.
//!
//! ## The slot follows the node's identity
//!
//! The composition belongs to one Raku object, exactly as the node's
//! [`WhichId`](super::which_id::WhichId) does, and it is copied by exactly the
//! same rule:
//!
//! - Rust `Clone` of the node yields an empty slot, as `WhichId::clone` yields
//!   a fresh identity. Every `ArrayData`/`HashData` clone is a new Raku object:
//!   a list assignment into a fresh container, a coercion that returns a new
//!   object (`.Array`, `.List`, `.Hash`), a slice, a `Gc::make_mut`
//!   copy-on-write rebuild (which `.WHICH` already reports as a new object).
//!   None of them may inherit the role.
//! - A copy that keeps the node's identity keeps its composition: the
//!   `adopt_state_from` assignment into an existing container
//!   (`@!a = ...` through an accessor) keeps the destination's identity and
//!   so the destination's composition, as `@a = ...` keeps `@a`'s role in
//!   Rakudo.
//! - Raku's `.clone` is the same kind of object with the same type, so it
//!   carries the composition on deliberately: the `.clone` method sets it on
//!   the copy, not Rust `Clone`.
//!
//! The collector traces the slot as an ordinary edge of the node
//! (`impl Trace for ArrayData` / `HashData`).

use std::sync::Arc;

use crate::gc::Gc;
use crate::value::{MixinOverrides, Value};

/// See the module docs. One pointer-sized word: the layers live behind a box
/// that only a composed node allocates.
#[derive(Debug, Default)]
pub(crate) struct NodeComposition(Option<Box<Layers>>);

/// The layers of a composed node, innermost first. Boxed behind the slot so a
/// plain node pays one null word.
#[derive(Debug)]
struct Layers(Vec<Gc<MixinOverrides>>);

impl NodeComposition {
    /// The compositions on this node, innermost first (the layout of
    /// [`super::peel_mixins`]); empty for a plain node. More than one only
    /// when a role was composed over a composition that already does it
    /// (`Array+{R}+{R}`, as `RoutineCell`'s layers, #20004).
    // Cost: O(1).
    #[inline]
    pub(crate) fn layers(&self) -> &[Gc<MixinOverrides>] {
        self.0.as_deref().map_or(&[], |layers| layers.0.as_slice())
    }

    /// Whether `does` composed anything onto this node.
    // Cost: O(1).
    #[inline]
    pub(crate) fn is_composed(&self) -> bool {
        self.0.is_some()
    }

    /// Store the node's compositions, innermost first (ADR-20967 §3.2). An
    /// empty list clears the slot.
    // Cost: O(1).
    pub(crate) fn set(&mut self, layers: Vec<Gc<MixinOverrides>>) {
        self.0 = (!layers.is_empty()).then(|| Box::new(Layers(layers)));
    }

    /// `inner` (a value holding this node) viewed with the node's
    /// compositions around it, the way ADR-11827 §2.2 views a composed
    /// routine; `None` for a plain node.
    // Cost: O(l), l = layers (almost always 1).
    pub(crate) fn view(&self, inner: Value) -> Option<Value> {
        let layers = self.0.as_deref()?;
        let mut view = inner;
        for layer in &layers.0 {
            view = Value::mixin_parts(Arc::new(view), layer.clone());
        }
        Some(view)
    }

    /// The composition a Raku `.clone` of the node carries: the same layers,
    /// each a fresh copy (`MixinOverrides::clone` deep-copies the role
    /// cell), so the clone's role attributes are its own (ADR-20967 §3.1).
    // Cost: O(l * (m + a)), l = layers, m = markers, a = role attributes.
    pub(crate) fn copy_for_clone(&self) -> Self {
        let Some(layers) = self.0.as_deref() else {
            return Self(None);
        };
        Self(Some(Box::new(Layers(
            layers.0.iter().map(|l| Gc::new((**l).clone())).collect(),
        ))))
    }

    /// Drop the composition: the collector breaking the edges, or a node
    /// reused as a plain aggregate.
    // Cost: O(1).
    #[inline]
    pub(crate) fn clear(&mut self) {
        self.0 = None;
    }
}

/// A clone of the node is a new Raku object: it never inherits the role. See
/// the module docs.
impl Clone for NodeComposition {
    fn clone(&self) -> Self {
        Self(None)
    }
}

#[cfg(test)]
mod tests {
    use super::NodeComposition;
    use crate::value::{ArrayData, HashData, MixinOverrides, ValueMap};

    fn composed() -> NodeComposition {
        NodeComposition(Some(Box::new(super::Layers(vec![crate::gc::Gc::new(
            MixinOverrides::new(ValueMap::default()),
        )]))))
    }

    #[test]
    fn the_slot_is_one_word() {
        assert_eq!(std::mem::size_of::<NodeComposition>(), 8);
    }

    #[test]
    fn a_clone_of_the_node_is_a_new_plain_object() {
        let mut array = ArrayData::new(Vec::new());
        array.composition = composed();
        assert!(!array.composition.layers().is_empty());
        assert!(array.clone().composition.layers().is_empty());

        let hash = HashData {
            composition: composed(),
            ..Default::default()
        };
        assert!(hash.clone().composition.layers().is_empty());
    }

    #[test]
    fn adopting_state_keeps_the_destinations_composition() {
        let mut dst = ArrayData::new(Vec::new());
        dst.composition = composed();
        dst.adopt_state_from(&ArrayData::new(vec![crate::value::Value::int(1)]));
        assert!(!dst.composition.layers().is_empty());
        assert_eq!(dst.len(), 1);

        let mut plain = ArrayData::new(Vec::new());
        let mut src = ArrayData::new(Vec::new());
        src.composition = composed();
        plain.adopt_state_from(&src);
        assert!(plain.composition.layers().is_empty());

        let mut hdst = HashData {
            composition: composed(),
            ..Default::default()
        };
        hdst.adopt_state_from(&HashData::default());
        assert!(!hdst.composition.layers().is_empty());
    }
}
