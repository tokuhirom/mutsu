//! The shape of a closure capture: what an inline loop plan reads from it
//! (ADR-22833 Amendment 1, A1).
//!
//! The per-capture half of an inline map/grep plan (`InlineLoopPlan::captures`)
//! reads, from a layered closure capture ([`Env::layered_capture`]), the names
//! the capture answers for and, for each, whether its value is a container
//! cell. Those depend only on:
//!
//! - the keys of the capture's own overlay, each with its `ContainerRef` bit,
//!   and its tombstones;
//! - the fallback layers: each a tier behind an `Arc` that nobody writes while
//!   a second owner holds it, plus the names the layer hides and its two flags;
//! - the dynamic base, also an `Arc`.
//!
//! Two closures created by two calls of one method agree on all of these, so a
//! plan built for one is the plan of the other. A [`CaptureShape`] records
//! them. It keeps the layers and the base as `Weak` pointers: an equal pointer
//! is the same allocation, which a `Weak` keeps from being reused, and no
//! value of a captured tier is kept alive by the shape (a plan memo on a
//! `CompiledCode` must not hold a frame's captured closures, which would hold
//! that `CompiledCode` back).

use std::sync::{Arc, Weak};

use super::{DynBase, Env};
use crate::env_tier::Tier;
use crate::symbol::Symbol;

/// One fallback layer as a [`CaptureShape`] records it.
#[derive(Debug, Clone)]
struct LayerShape {
    tier: Weak<Tier>,
    /// The layer's hidden names, sorted by symbol id. Compared by content: a
    /// closure creation builds its hidden set afresh.
    hidden: Box<[Symbol]>,
    shared: bool,
    above_base: bool,
}

impl PartialEq for LayerShape {
    fn eq(&self, other: &Self) -> bool {
        Weak::ptr_eq(&self.tier, &other.tier)
            && self.hidden == other.hidden
            && self.shared == other.shared
            && self.above_base == other.above_base
    }
}

/// What an inline loop plan reads from a layered closure capture; see the
/// module docs.
#[derive(Debug, Clone)]
pub struct CaptureShape {
    /// The overlay's keys with their `ContainerRef` bit, sorted by symbol id.
    own: Box<[(Symbol, bool)]>,
    /// The overlay's tombstones, sorted by symbol id.
    tombstones: Box<[Symbol]>,
    layers: Box<[LayerShape]>,
    base: Option<Weak<DynBase>>,
}

impl PartialEq for CaptureShape {
    fn eq(&self, other: &Self) -> bool {
        self.own == other.own
            && self.tombstones == other.tombstones
            && self.layers == other.layers
            && match (&self.base, &other.base) {
                (None, None) => true,
                (Some(a), Some(b)) => Weak::ptr_eq(a, b),
                _ => false,
            }
    }
}

fn sorted_syms(it: impl Iterator<Item = Symbol>) -> Box<[Symbol]> {
    let mut v: Vec<Symbol> = it.collect();
    v.sort_unstable_by_key(Symbol::id);
    v.into_boxed_slice()
}

impl Env {
    /// The shape of this env when it is a layered closure capture (a capture
    /// fallback and no parent chain); `None` for any other env.
    // Cost: O(k log k + l * h), k = the overlay's own keys, l = fallback
    // layers, h = hidden names per layer (all a handful).
    pub fn capture_shape(&self) -> Option<CaptureShape> {
        let fallback = self.fallback.as_ref()?;
        if self.parent.is_some() {
            return None;
        }
        let mut own: Vec<(Symbol, bool)> = self
            .inner
            .iter()
            .map(|(k, v)| (*k, v.is_container_ref()))
            .collect();
        own.sort_unstable_by_key(|(k, _)| k.id());
        let tombstones = match &self.tombstones {
            Some(t) => sorted_syms(t.iter().copied()),
            None => Box::default(),
        };
        let layers = fallback
            .layers()
            .iter()
            .map(|layer| LayerShape {
                tier: Arc::downgrade(&layer.tier),
                hidden: layer
                    .hidden
                    .as_ref()
                    .map(|h| sorted_syms(h.iter().copied()))
                    .unwrap_or_default(),
                shared: layer.shared,
                above_base: layer.above_base,
            })
            .collect();
        Some(CaptureShape {
            own: own.into_boxed_slice(),
            tombstones,
            layers,
            base: self.dyn_base.as_ref().map(Arc::downgrade),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::env_capture_view::{CaptureView, Layer};
    use crate::env_tier::SymMap;
    use crate::value::Value;

    fn capture(own: &[(&str, Value)], layer: &Arc<Tier>) -> Env {
        let mut env = Env::new();
        for (k, v) in own {
            env.insert_sym(Symbol::intern(k), v.clone());
        }
        env.set_capture_fallback(Arc::new(CaptureView::new(vec![Layer::shared(
            Arc::clone(layer),
            None,
            true,
        )])));
        env
    }

    #[test]
    fn two_captures_of_one_shape_agree() {
        let layer = Arc::new(Tier::new(SymMap::default()));
        let a = capture(&[("x", Value::int(1)), ("self", Value::int(2))], &layer);
        let b = capture(&[("self", Value::int(7)), ("x", Value::int(9))], &layer);
        assert_eq!(a.capture_shape(), b.capture_shape());
        assert!(a.capture_shape().is_some());
    }

    #[test]
    fn another_layer_or_key_differs() {
        let layer = Arc::new(Tier::new(SymMap::default()));
        let other = Arc::new(Tier::new(SymMap::default()));
        let a = capture(&[("x", Value::int(1))], &layer);
        assert_ne!(
            a.capture_shape(),
            capture(&[("x", Value::int(1))], &other).capture_shape()
        );
        assert_ne!(
            a.capture_shape(),
            capture(&[("y", Value::int(1))], &layer).capture_shape()
        );
    }

    #[test]
    fn a_flat_env_has_no_shape() {
        assert!(Env::new().capture_shape().is_none());
    }
}
