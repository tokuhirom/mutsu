//! A closure capture viewed as a stack of shared tiers rather than one copied
//! map (#9170).
//!
//! A closure capture keeps the closure's free variables plus every visible
//! *system name* — types, constants, dynamics, `__mutsu_*` metadata (ADR-0094
//! §4). Built as one flat map, that made every closure creation cost
//! O(system names in scope): a file that declares a thousand classes paid for
//! all of them on each `-> { }` it evaluated, whether or not the closure named
//! one.
//!
//! The system names of a wide tier change rarely, so each tier memoizes them
//! once ([`crate::env_tier::Tier::capture_sys`]) and a capture refers to that
//! memo instead of copying it. What a capture copies is only what is its own:
//! the free variables, the volatile names (the topic, `$/`, `$!`), and the
//! system names of the narrow frame tiers it was created in. The result is a
//! [`CaptureView`]: that own tier first, then the shared layers in the order
//! of the scopes they came from.
//!
//! A layer can carry a *hidden* set: names the layer must not answer for. The
//! closure's own parameters and locals shadow any enclosing system name of the
//! same spelling (a WhateverCode's `_`, a block's `@_`), which the flat
//! capture expressed by leaving them out of the copy. The layers are shared, so
//! the closure instead hides those names from every layer below its own tier.
//!
//! See ADR-9170.

use std::sync::{Arc, OnceLock};

use rustc_hash::FxHashSet;

use crate::env_tier::{SymMap, Tier};
use crate::symbol::Symbol;
use crate::value::Value;

/// One tier of a [`CaptureView`].
#[derive(Clone)]
pub struct Layer {
    pub tier: Arc<Tier>,
    /// Names this layer must not answer for — see the module docs. A lookup
    /// that finds such a name here moves on to the next layer.
    pub hidden: Option<Arc<FxHashSet<Symbol>>>,
    /// True for a tier's memoized system names
    /// ([`crate::env_tier::CaptureSys::sys`]): holds nothing but system names,
    /// so a nested capture can take it over as it is. False for a capture's
    /// own tier, which also holds that closure's free variables.
    pub shared: bool,
    /// True for a layer that resolves ABOVE the base tiers ([`GLOBAL_BASE`],
    /// the built-in dynamics) when the capture is looked up as itself: the
    /// creating chain's system names, which the flat copy held in its own map.
    /// False for a layer that was already a capture fallback when this capture
    /// was built, which resolves below them -- the precedence the call-time
    /// fallback gives every captured name (ADR-0092). [`CaptureView::over`]
    /// clears it, since a frame consults its whole capture below the base.
    ///
    /// [`GLOBAL_BASE`]: crate::env
    pub above_base: bool,
}

impl Layer {
    /// A capture's own tier, answering for every name it holds.
    pub fn open(tier: Arc<Tier>) -> Self {
        Self {
            tier,
            hidden: None,
            shared: false,
            above_base: false,
        }
    }

    /// A tier's memoized system names, with `hidden` shadowed out.
    pub fn shared(
        tier: Arc<Tier>,
        hidden: Option<Arc<FxHashSet<Symbol>>>,
        above_base: bool,
    ) -> Self {
        Self {
            tier,
            hidden,
            shared: true,
            above_base,
        }
    }

    #[inline]
    fn answers(&self, key: &Symbol) -> Option<&Value> {
        if self.hidden.as_ref().is_some_and(|h| h.contains(key)) {
            return None;
        }
        self.tier.get(key)
    }
}

/// Layer count past which [`compact_layers`] folds a capture's layers.
const COMPACT_LAYERS_OVER: usize = 8;

/// Bound the layer count of a capture under construction.
///
/// A closure created while other closures' bodies are running inherits the
/// layers of every capture on the creating chain, so the count follows the
/// *dynamic* nesting of closure creation and every lookup through the view is
/// O(layers) (#12476). Past [`COMPACT_LAYERS_OVER`] the layers are folded into
/// at most one shared and one open layer per precedence group (above / below
/// the base tiers): each name keeps the value the highest layer answering for
/// it held, hidden names are resolved away, and the result looks the same
/// through [`CaptureView::get`]. A shared layer holds only system names and an
/// open one also holds free variables, so the two kinds stay apart -- a later
/// capture reuses the former as it is and filters the latter.
// Cost: O(1) when not over the bound; O(e) otherwise, e = entries over all layers.
pub fn compact_layers(layers: Vec<Layer>) -> Vec<Layer> {
    if layers.len() <= COMPACT_LAYERS_OVER {
        return layers;
    }
    let mut out = Vec::with_capacity(4);
    for above_base in [true, false] {
        let mut shared = SymMap::default();
        let mut open = SymMap::default();
        let mut seen: rustc_hash::FxHashSet<Symbol> = rustc_hash::FxHashSet::default();
        for layer in layers.iter().filter(|l| l.above_base == above_base) {
            let target = if layer.shared { &mut shared } else { &mut open };
            for (k, v) in layer.tier.iter() {
                if layer.hidden.as_ref().is_some_and(|h| h.contains(k)) || !seen.insert(*k) {
                    continue;
                }
                target.insert(*k, v.clone());
            }
        }
        if !open.is_empty() {
            let mut l = Layer::open(Arc::new(Tier::new(open)));
            l.above_base = above_base;
            out.push(l);
        }
        if !shared.is_empty() {
            out.push(Layer::shared(Arc::new(Tier::new(shared)), None, above_base));
        }
    }
    out
}

thread_local! {
    /// The buffer a capture collects its layers in ([`take_layer_buffer`]).
    /// Empty between captures; keeps room for [`COMPACT_LAYERS_OVER`] layers.
    static LAYER_BUFFER: std::cell::Cell<Vec<Layer>> = const { std::cell::Cell::new(Vec::new()) };
}

/// An empty buffer to collect the layers of a capture in, to be handed to
/// [`finish_layers`].
// Cost: O(1).
pub(crate) fn take_layer_buffer() -> Vec<Layer> {
    // A thread that is ending has no buffer any more.
    LAYER_BUFFER
        .try_with(std::cell::Cell::take)
        .unwrap_or_default()
}

/// The collected `layers` bounded ([`compact_layers`]) and in an allocation of
/// their own; the buffer is kept for the next capture.
// Cost: as `compact_layers`, plus O(l), l = layers.
pub(crate) fn finish_layers(mut layers: Vec<Layer>) -> Box<[Layer]> {
    if layers.len() > COMPACT_LAYERS_OVER {
        return compact_layers(layers).into_boxed_slice();
    }
    let own = layers.drain(..).collect();
    let _ = LAYER_BUFFER.try_with(|buffer| buffer.set(layers));
    own
}

/// A declaration scope captured once and consulted later as a lookup tier: a
/// role's scope at registration, which its attribute defaults resolve names
/// through when a composing class is constructed (#13018). Shared, so cloning
/// a role or an attribute list never copies the scope.
pub type CapturedScope = Arc<CaptureView>;

/// A closure capture as a stack of tiers, highest precedence first. Immutable
/// once built. See the module docs.
pub struct CaptureView {
    layers: Box<[Layer]>,
    /// Whether the first layer resolves above the base tiers.
    has_above_base: bool,
    /// The layers folded into one map, for the consumers that iterate a
    /// capture rather than look names up in it. Built on first ask.
    merged: OnceLock<Arc<Tier>>,
}

impl CaptureView {
    /// Whether this view is a closure capture taken in an `EVAL`'d unit's
    /// mainline ([`crate::env::Env::mark_eval_unit_capture`]): its own tier,
    /// the first layer, carries the mark.
    // Cost: O(1).
    pub fn is_eval_unit_capture(&self) -> bool {
        self.layers
            .first()
            .is_some_and(|layer| layer.tier.is_eval_unit_capture())
    }

    pub fn new(layers: impl Into<Box<[Layer]>>) -> Self {
        let layers = layers.into();
        debug_assert!(
            layers
                .windows(2)
                .all(|w| w[0].above_base || !w[1].above_base),
            "above-base layers come first"
        );
        let has_above_base = layers.first().is_some_and(|l| l.above_base);
        Self {
            layers,
            has_above_base,
            merged: OnceLock::new(),
        }
    }

    /// Whether any layer resolves above the base tiers (see
    /// [`Layer::above_base`]).
    #[inline]
    pub fn has_above_base(&self) -> bool {
        self.has_above_base
    }

    /// [`Self::get`] over the layers that resolve above the base tiers.
    #[inline]
    pub fn get_above_base(&self, key: &Symbol) -> Option<&Value> {
        self.layers
            .iter()
            .take_while(|l| l.above_base)
            .find_map(|layer| layer.answers(key))
    }

    /// [`Self::get`] over the layers that resolve below the base tiers.
    #[inline]
    pub fn get_below_base(&self, key: &Symbol) -> Option<&Value> {
        self.layers
            .iter()
            .skip_while(|l| l.above_base)
            .find_map(|layer| layer.answers(key))
    }

    /// Every visible entry, with the names `base` answers left out of the
    /// layers that resolve below it: what iterating the capture as itself
    /// shows.
    // Cost: O(e), e = entries over all layers.
    pub fn fold_over_base(&self, base: Option<&crate::env::DynBase>) -> SymMap {
        let mut out = SymMap::default();
        for layer in self.layers.iter().rev() {
            for (k, v) in layer.tier.iter() {
                if layer.hidden.as_ref().is_some_and(|h| h.contains(k)) {
                    continue;
                }
                if !layer.above_base && base.is_some_and(|b| b.contains_key(k)) {
                    continue;
                }
                out.insert(*k, v.clone());
            }
        }
        out
    }

    /// A view of one tier, which is the whole capture.
    pub fn single(tier: Arc<Tier>) -> Self {
        Self::new(vec![Layer::open(tier)])
    }

    /// A view with `own` over every layer of `below`, with `removed` (names
    /// taken out of the capture after it was built) hidden from those layers.
    // Cost: O(l), l = layers of `below`; O(l * r) with r = removed names.
    pub fn over(own: Arc<Tier>, below: &CaptureView, removed: Option<&FxHashSet<Symbol>>) -> Self {
        let mut layers = Vec::with_capacity(below.layers.len() + 1);
        layers.push(Layer::open(own));
        let removed = removed.filter(|r| !r.is_empty());
        for layer in below.layers.iter() {
            let hidden = match removed {
                None => layer.hidden.clone(),
                Some(removed) => {
                    let mut hidden: FxHashSet<Symbol> = match layer.hidden.as_deref() {
                        Some(h) => h.clone(),
                        None => FxHashSet::default(),
                    };
                    hidden.extend(removed.iter().copied());
                    Some(Arc::new(hidden))
                }
            };
            layers.push(Layer {
                tier: Arc::clone(&layer.tier),
                hidden,
                shared: layer.shared,
                above_base: false,
            });
        }
        Self::new(layers)
    }

    pub fn layers(&self) -> &[Layer] {
        &self.layers
    }

    /// The value the highest layer that answers for `key` holds.
    // Cost: O(l), l = layers (a hash probe each).
    #[inline]
    pub fn get(&self, key: &Symbol) -> Option<&Value> {
        self.layers.iter().find_map(|layer| layer.answers(key))
    }

    /// Every visible entry, folded into one tier.
    // Cost: O(1) once built; the build is O(e), e = entries over all layers.
    pub fn merged(&self) -> &Arc<Tier> {
        self.merged.get_or_init(|| {
            if let [only] = &*self.layers
                && only.hidden.is_none()
            {
                return Arc::clone(&only.tier);
            }
            let mut out = SymMap::default();
            for layer in self.layers.iter().rev() {
                for (k, v) in layer.tier.iter() {
                    if layer.hidden.as_ref().is_some_and(|h| h.contains(k)) {
                        continue;
                    }
                    out.insert(*k, v.clone());
                }
            }
            Arc::new(Tier::new(out))
        })
    }

    /// [`Self::merged`], when something has asked for it.
    // Cost: O(1).
    pub fn merged_if_built(&self) -> Option<&Arc<Tier>> {
        self.merged.get()
    }

    /// The entries `keep` accepts, with the value the highest layer answering
    /// for each name holds -- what filtering [`Self::iter`] gives, without
    /// folding the layers into one map first.
    ///
    /// A shared layer ([`Layer::shared`]) holds nothing but system names, so a
    /// caller that keeps only user lexicals never needs to look at one: a
    /// closure call that installs its capture's plain lexicals no longer pays
    /// for the system names in scope (the fold copied every one of them for
    /// each closure created, #7817).
    // Cost: O(e), e = entries of the capture's own (non-shared) layers.
    pub fn collect_unshared(&self, keep: impl Fn(&Symbol) -> bool) -> Vec<(Symbol, Value)> {
        let mut out: Vec<(Symbol, Value)> = Vec::new();
        let mut open = self.layers.iter().filter(|l| !l.shared);
        let Some(first) = open.next() else {
            return out;
        };
        let second = open.next();
        for (k, v) in first.tier.iter() {
            if keep(k) && !first.hidden.as_ref().is_some_and(|h| h.contains(k)) {
                out.push((*k, v.clone()));
            }
        }
        let Some(second) = second else {
            return out;
        };
        // More than one own layer: a name already taken from a higher layer
        // wins, and a hidden one is left to the layers below.
        let mut seen: FxHashSet<Symbol> = out.iter().map(|(k, _)| *k).collect();
        for layer in std::iter::once(second).chain(open) {
            for (k, v) in layer.tier.iter() {
                if keep(k)
                    && !layer.hidden.as_ref().is_some_and(|h| h.contains(k))
                    && seen.insert(*k)
                {
                    out.push((*k, v.clone()));
                }
            }
        }
        out
    }

    /// Append the names a closure could have written through this capture:
    /// every key of the own (non-shared) layers and the dynamic variables of
    /// the shared ones. Duplicates and hidden names are left in -- a superset.
    // Cost: O(e + l * d), e = entries of the own layers, d = dynamic keys per shared layer.
    pub fn extend_written_name_candidates(&self, out: &mut Vec<Symbol>) {
        for layer in self.layers.iter() {
            if layer.shared {
                out.extend_from_slice(layer.tier.dynamic_keys());
            } else {
                out.extend(layer.tier.keys().copied());
            }
        }
    }

    /// The dynamic-variable keys of [`Self::merged`] (a superset, as
    /// `Tier::dynamic_keys` is), read off each layer's cached key list instead
    /// of folding the layers, which copied every captured entry, system names
    /// too, for each capture a gather pull asked (#19680).
    // Cost: O(l * d), l = layers, d = dynamic keys per layer (each list built
    // once per tier in O(t), t = its entries).
    pub fn dynamic_keys(&self) -> impl Iterator<Item = Symbol> + '_ {
        self.layers.iter().flat_map(|layer| {
            layer
                .tier
                .dynamic_keys()
                .iter()
                .copied()
                .filter(move |k| !layer.hidden.as_ref().is_some_and(|h| h.contains(k)))
        })
    }

    pub fn iter(&self) -> std::collections::hash_map::Iter<'_, Symbol, Value> {
        self.merged().iter()
    }

    pub fn keys(&self) -> std::collections::hash_map::Keys<'_, Symbol, Value> {
        self.merged().keys()
    }

    /// Upper bound on the visible entries, without folding the layers.
    pub fn len_upper_bound(&self) -> usize {
        self.layers.iter().map(|l| l.tier.len()).sum()
    }

    /// Upper bound on what a closure capture can keep from this view.
    pub fn capture_upper_bound(&self) -> usize {
        self.layers
            .iter()
            .map(|l| l.tier.capture_upper_bound())
            .sum()
    }

    /// Every value any layer holds, shadowed or not — for GC root
    /// enumeration, where visiting a shadowed value too is harmless.
    pub fn all_values(&self) -> impl Iterator<Item = &Value> {
        self.layers.iter().flat_map(|l| l.tier.values())
    }

    /// The keys whose value in some layer is a `ContainerRef` cell, possibly
    /// repeated and possibly shadowed: the caller looks each one up through
    /// [`Self::get`] (see [`Tier::container_ref_keys`]).
    pub fn container_ref_keys(&self) -> impl Iterator<Item = Symbol> + '_ {
        self.layers
            .iter()
            .flat_map(|l| l.tier.container_ref_keys().iter().copied())
    }
}

impl std::fmt::Debug for CaptureView {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("CaptureView")
            .field("layers", &self.layers.len())
            .finish()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn s(name: &str) -> Symbol {
        Symbol::intern(name)
    }

    fn tier(entries: &[(&str, i64)]) -> Arc<Tier> {
        let mut map = SymMap::default();
        for (k, v) in entries {
            map.insert(s(k), Value::int(*v));
        }
        Arc::new(Tier::new(map))
    }

    #[test]
    fn the_highest_layer_wins_and_hidden_names_fall_through() {
        let hidden: FxHashSet<Symbol> = [s("_")].into_iter().collect();
        let view = CaptureView::new(vec![
            Layer::open(tier(&[("own", 1)])),
            Layer::shared(
                tier(&[("own", 2), ("_", 3), ("Shared", 4)]),
                Some(Arc::new(hidden)),
                false,
            ),
            Layer::open(tier(&[("_", 5)])),
        ]);
        assert_eq!(view.get(&s("own")), Some(&Value::int(1)));
        assert_eq!(view.get(&s("Shared")), Some(&Value::int(4)));
        // Hidden in the middle layer, so the lower layer answers.
        assert_eq!(view.get(&s("_")), Some(&Value::int(5)));
        assert_eq!(view.get(&s("missing")), None);
        let merged = view.merged();
        assert_eq!(merged.get(&s("own")), Some(&Value::int(1)));
        assert_eq!(merged.get(&s("_")), Some(&Value::int(5)));
        assert_eq!(merged.len(), 3);
    }

    #[test]
    fn collect_unshared_matches_filtering_the_fold_without_the_shared_layers() {
        let hidden: FxHashSet<Symbol> = [s("b")].into_iter().collect();
        let view = CaptureView::new(vec![
            Layer::open(tier(&[("a", 1), ("b", 2), ("Sys", 3)])),
            Layer::shared(tier(&[("a", 8), ("Shared", 4)]), None, false),
            Layer {
                tier: tier(&[("a", 5), ("b", 6), ("c", 7)]),
                hidden: Some(Arc::new(hidden)),
                shared: false,
                above_base: false,
            },
        ]);
        let keep = |k: &Symbol| k.with_str(|n| n.starts_with(char::is_lowercase));
        let mut got = view.collect_unshared(keep);
        got.sort_by_key(|(k, _)| k.as_str().to_string());
        // `a` and `b` come from the highest layer; `b` is hidden in the lowest.
        let want: Vec<_> = vec![
            (s("a"), Value::int(1)),
            (s("b"), Value::int(2)),
            (s("c"), Value::int(7)),
        ];
        assert_eq!(got, want);
        let mut folded: Vec<_> = view
            .iter()
            .filter(|(k, _)| keep(k))
            .map(|(k, v)| (*k, v.clone()))
            .collect();
        folded.sort_by_key(|(k, _)| k.as_str().to_string());
        assert_eq!(got, folded);
    }

    #[test]
    fn over_puts_the_own_tier_first() {
        let below = CaptureView::single(tier(&[("a", 1), ("b", 2)]));
        let view = CaptureView::over(tier(&[("a", 9)]), &below, None);
        assert_eq!(view.get(&s("a")), Some(&Value::int(9)));
        assert_eq!(view.get(&s("b")), Some(&Value::int(2)));
        assert_eq!(view.layers().len(), 2);
    }

    #[test]
    fn compaction_keeps_what_get_answers() {
        let hidden: FxHashSet<Symbol> = [s("h")].into_iter().collect();
        let mut layers = Vec::new();
        for i in 0..40 {
            let name = format!("n{}", i % 7);
            layers.push(Layer::shared(
                tier(&[(&name, i), ("h", 100 + i), ("dup", i)]),
                Some(Arc::new(hidden.clone())),
                i % 2 == 0,
            ));
            layers.sort_by_key(|l| !l.above_base);
        }
        layers.push(Layer::open(tier(&[("free", 1), ("dup", -1)])));
        let before = CaptureView::new(layers.clone());
        let compact = compact_layers(layers);
        assert!(compact.len() <= 4);
        let after = CaptureView::new(compact);
        for n in ["n0", "n3", "n6", "dup", "free", "h", "nope"] {
            assert_eq!(after.get(&s(n)), before.get(&s(n)), "{n}");
            assert_eq!(after.get_above_base(&s(n)), before.get_above_base(&s(n)));
            assert_eq!(after.get_below_base(&s(n)), before.get_below_base(&s(n)));
        }
    }
}
