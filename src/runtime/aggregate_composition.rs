//! `does` on an Array or Hash reblesses the shared node (ADR-20967).
//!
//! The composition lives on the aggregate node
//! ([`crate::value::node_composition`]), which every holder of the array or
//! hash shares: a `$s = @c` copy of the reference, a caller's variable reached
//! through a parameter, an attribute, a captured closure variable. A value
//! holding a composed node is viewed as `Mixin(aggregate, composition)` where
//! it is dispatched on or role-checked, the way ADR-11827 views a composed
//! routine, so the existing Mixin code serves it unchanged.

use super::*;
use crate::gc::Gc;
use crate::value::MixinOverrides;

/// The node a value holds when it is an aggregate `does` can rebless: an
/// Array or a Hash, possibly under Mixin layers.
enum AggregateNode {
    Array(Gc<crate::value::ArrayData>),
    Hash(Gc<crate::value::HashData>),
}

impl AggregateNode {
    // Cost: O(1).
    fn of(value: &Value) -> Option<Self> {
        match value.view() {
            ValueView::Array(node, _) => Some(Self::Array(node.clone())),
            ValueView::Hash(node) => Some(Self::Hash(node.clone())),
            _ => None,
        }
    }

    // Cost: O(1).
    fn layers(&self) -> &[Gc<MixinOverrides>] {
        match self {
            Self::Array(node) => node.composition.layers(),
            Self::Hash(node) => node.composition.layers(),
        }
    }

    // Cost: O(l), l = layers.
    fn view(&self, inner: Value) -> Option<Value> {
        match self {
            Self::Array(node) => node.composition.view(inner),
            Self::Hash(node) => node.composition.view(inner),
        }
    }

    /// Store `layers` as the node's composition. Written through the same
    /// exclusive path as a structural store into the node (ADR-20967 §3.4).
    // Cost: O(1), plus the node's stripe once a second mutator exists.
    fn store(&self, holder: &Value, layers: Vec<Gc<MixinOverrides>>) {
        let _guard = crate::value::container_lock::ContainerStructGuard::acquire_for(None, holder);
        match self {
            // SAFETY: the node's stripe is held on the exclusive side (when a
            // second mutator exists; before that no other thread can reach
            // the node), which excludes every other structural write and
            // locked read of it, as for `push`. No other borrow of the node
            // is dereferenced on this thread while the `&mut` lives: it is
            // used for this one field store only.
            Self::Array(node) => unsafe { crate::value::gc_contents_mut(node) }
                .composition
                .set(layers),
            // SAFETY: as for the array arm.
            Self::Hash(node) => unsafe { crate::value::gc_contents_mut(node) }
                .composition
                .set(layers),
        }
    }

    // Cost: O(1).
    fn same_node(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Array(a), Self::Array(b)) => Gc::ptr_eq(a, b),
            (Self::Hash(a), Self::Hash(b)) => Gc::ptr_eq(a, b),
            _ => false,
        }
    }
}

impl Interpreter {
    /// `value` as its aggregate currently is: `Mixin(aggregate, composition)`
    /// when `does` composed roles onto the node and `value` does not already
    /// carry exactly that composition. `None` for a non-aggregate, a plain
    /// node and a value that is already current.
    // Cost: O(1) for a plain node (one null check); O(l) otherwise, l = layers.
    pub(crate) fn aggregate_current_view(value: &Value) -> Option<Value> {
        // A lazy Match is no aggregate, and viewing it would build the
        // attribute map it defers (a `$0` sunk or passed along in an action
        // method paid ~3.7k instructions for that).
        // Only an Array, a Hash or a Mixin over one can carry a composition:
        // answer every other kind from the tag (ADR-22594).
        if !(value.is_array_view_value() || value.is_hash_view_value() || value.is_mixin_value()) {
            return None;
        }
        // The plain node reads its composition through the typed peeks (the
        // arms below).
        if let Some((node, _)) = value.as_array() {
            return node
                .composition
                .is_composed()
                .then(|| node.composition.view(value.clone()))
                .flatten();
        }
        if let Some(node) = value.as_hash() {
            return node
                .composition
                .is_composed()
                .then(|| node.composition.view(value.clone()))
                .flatten();
        }
        match value.view() {
            // The plain node, by far the common case, answers before the
            // receiver is cloned: the clone and its drop were most of what
            // this probe cost on every builtin method call on an Array (#8888).
            ValueView::Array(node, _) if node.composition.is_composed() => {
                node.composition.view(value.clone())
            }
            ValueView::Hash(node) if node.composition.is_composed() => {
                node.composition.view(value.clone())
            }
            ValueView::Array(..) | ValueView::Hash(_) => None,
            ValueView::Mixin(mut inner, _) => {
                // Find the core without allocating: most Mixin receivers are
                // not aggregates (`1 but R`, a composed instance).
                while let ValueView::Mixin(next, _) = inner.view() {
                    inner = next;
                }
                let composed = match inner.view() {
                    ValueView::Array(node, _) => node.composition.is_composed(),
                    ValueView::Hash(node) => node.composition.is_composed(),
                    _ => false,
                };
                if !composed {
                    return None;
                }
                let (inner, layers) = crate::value::peel_mixins(value);
                let node = AggregateNode::of(&inner)?;
                let current = node.layers();
                if current.is_empty() {
                    return None;
                }
                let same = layers.len() == current.len()
                    && layers.iter().zip(current).all(|(a, b)| Gc::ptr_eq(a, b));
                if same {
                    return None;
                }
                node.view((*inner).clone())
            }
            _ => None,
        }
    }

    /// `value` as its routine or aggregate currently is: the view every
    /// dispatch and role check takes (ADR-11827, ADR-20967).
    // Cost: O(1) unless the value's identity carries a composition.
    pub(crate) fn composed_current_view(value: &Value) -> Option<Value> {
        Self::routine_current_view(value).or_else(|| Self::aggregate_current_view(value))
    }

    /// `left does ...` when `left` holds an Array or Hash node: compose onto
    /// the node's current composition and store the result on the node, so
    /// every holder sees it. Answers the node's current view. `None` when `left` is not an aggregate (or the
    /// composition did not produce a Mixin over the same node), leaving the
    /// caller's other paths in place.
    // Cost: the composition itself, plus O(m + a) to rebase onto an earlier
    // composition (m = markers, a = role attributes).
    pub(crate) fn does_on_aggregate(
        &mut self,
        left: &Value,
        compose: impl FnOnce(&mut Self, Value) -> Result<Value, RuntimeError>,
    ) -> Option<Result<Value, RuntimeError>> {
        let (inner, _) = crate::value::peel_mixins(left);
        let node = AggregateNode::of(&inner)?;
        let earlier = node.layers().first().cloned();
        let view = node
            .view((*inner).clone())
            .unwrap_or_else(|| (*inner).clone());
        let composed = match compose(self, view) {
            Ok(composed) => composed,
            Err(err) => return Some(Err(err)),
        };
        let (composed_inner, mut layers) = crate::value::peel_mixins(&composed);
        let same = AggregateNode::of(&composed_inner).is_some_and(|n| n.same_node(&node));
        if !same || layers.is_empty() {
            return Some(Ok(composed));
        }
        // The object is the same, so an earlier composition's role attribute
        // values stay live through the new one (as for routines, ADR-11827).
        if let Some(earlier) = &earlier
            && !Gc::ptr_eq(earlier, &layers[0])
        {
            layers[0] = Gc::new(layers[0].rebased_on(earlier));
        }
        node.store(&composed_inner, layers);
        // The result is the node's current view, the value of the `does`
        // expression. No binding is replaced (ADR-20967 §3.2, #21224):
        // `exec_does_var_op` leaves the variable on the plain node, and every
        // holder sees the role through the node.
        Some(Ok(node.view((*composed_inner).clone()).unwrap_or(composed)))
    }

    /// The plain aggregate a view of a composed node wraps, for a binding:
    /// a variable keeps holding the node, which carries the composition
    /// (ADR-20967 §3.2, #21224). `None` for any other value.
    // Cost: O(l), l = layers.
    pub(crate) fn composed_aggregate_node_value(value: &Value) -> Option<Value> {
        let ValueView::Mixin(..) = value.view() else {
            return None;
        };
        let (inner, layers) = crate::value::peel_mixins(value);
        let node = AggregateNode::of(&inner)?;
        let current = node.layers();
        let same = !current.is_empty()
            && layers.len() == current.len()
            && layers.iter().zip(current).all(|(a, b)| Gc::ptr_eq(a, b));
        same.then(|| (*inner).clone())
    }


    /// The array or hash the `.VAR` of an `@` or `%` variable stands for: that
    /// container is the aggregate itself, so a role mixed into it is the
    /// aggregate's.
    // Cost: O(1) expected.
    pub(crate) fn aggregate_of_reflection(&self, target: &Value) -> Option<Value> {
        let ValueView::Instance { attributes, .. } = target.view() else {
            return None;
        };
        let of_aggregate = matches!(
            attributes.as_map().get("__mutsu_var_target").map(Value::view),
            Some(ValueView::Str(name)) if name.starts_with(['@', '%'])
        );
        let held = of_aggregate
            .then(|| self.var_meta_contained_value(target))
            .flatten()?;
        let (inner, _) = crate::value::peel_mixins(&held);
        AggregateNode::of(&inner).map(|_| held.clone())
    }

    /// `left but ...` when `left` holds an Array or Hash node: rakudo's
    /// `left.clone.does(...)`. The copy is a fresh node (the original keeps
    /// its own elements and type) that starts with the original's
    /// composition, and the role is composed onto it in place (ADR-20967
    /// slice 3). `None` when `left` is not an aggregate.
    // Cost: O(n) to copy the elements, plus the composition.
    pub(crate) fn but_on_aggregate(
        &mut self,
        left: &Value,
        compose: impl FnOnce(&mut Self, Value) -> Result<Value, RuntimeError>,
    ) -> Option<Result<Value, RuntimeError>> {
        let (inner, _) = crate::value::peel_mixins(left);
        AggregateNode::of(&inner)?;
        let copy = crate::builtins::method_table::collection_clone::container_clone(&inner)?;
        self.does_on_aggregate(&copy, compose)
    }
}

/// `.clone` of a view of a composed aggregate: the aggregate's own
/// `.clone`, which carries the node's composition (ADR-20967 §3.1).
/// Rakudo's `Array.clone`/`Hash.clone` takes no attribute twiddles, so
/// none are applied. A `List` has only `Mu.clone`: its copy gets attribute
/// slots of its own, and `args` may set them (#25505). `None` for any other
/// receiver.
// Cost: O(n + l * a), n = elements copied, l = layers, a = role attributes.
pub(crate) fn clone_composed_aggregate(target: &Value, args: &[Value]) -> Option<Value> {
    let ValueView::Mixin(..) = target.view() else {
        return None;
    };
    let (inner, _) = crate::value::peel_mixins(target);
    if AggregateNode::of(&inner)?.layers().is_empty() {
        return None;
    }
    let copy = crate::builtins::method_table::collection_clone::container_clone(&inner)?;
    if let ValueView::Array(node, kind) = copy.view()
        && kind.is_immutable_list()
    {
        let layers: Vec<Gc<MixinOverrides>> = node
            .composition
            .layers()
            .iter()
            .map(|layer| Gc::new((**layer).clone()))
            .collect();
        for arg in args {
            if let ValueView::Pair(name, value) = arg.view() {
                for layer in &layers {
                    layer.set_role_attribute_by_name(name, value.clone());
                }
            }
        }
        AggregateNode::Array(node.clone()).store(&copy, layers);
    }
    Some(copy)
}
