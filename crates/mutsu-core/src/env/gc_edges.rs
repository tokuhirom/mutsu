//! What of a captured env the cycle collector counts as its holder's own.
//!
//! A map behind an `Arc` owns its handles once, so a closure may claim them as
//! its edges only while it is the map's sole holder; a shared map counts as a
//! holder outside the graph (`value_gc::uniquely_owned` has the reasons). A
//! capture has three such maps: its overlay, its layers
//! ([`crate::env_capture_view::CaptureView`]) and the view folded from both.
//! A layer of system names ([`crate::env_capture_view::Layer::shared`]) is
//! held by the tier that memoized it too, for as long as that tier lives.

use std::sync::Arc;

use super::Env;
use crate::env_capture_view::CaptureView;
use crate::value::Value;

impl Env {
    /// Visit every value this captured env alone holds.
    // Cost: O(e), e = the entries of the maps only this env holds.
    pub fn gc_visit_owned_values(&self, visit: &mut dyn FnMut(&Value)) {
        if self.gc_overlay_uniquely_owned() {
            self.overlay_values().for_each(&mut *visit);
        }
        if let Some(view) = &self.fallback
            && Arc::strong_count(view) == 1
        {
            view.gc_visit_owned_values(visit);
        }
        if let Some(merged) = self.gc_capture_merged() {
            merged.values().for_each(visit);
        }
    }

    /// Let go of what [`Self::gc_visit_owned_values`] visits, when the holder
    /// is garbage. A map with another holder is left as it is: writing to it
    /// would copy it, and clone handles in the middle of a reclaim.
    // Cost: O(e), e = the entries of the maps only this env holds.
    pub fn gc_drop_owned_values(&mut self) {
        if self.gc_overlay_uniquely_owned() {
            for v in self.overlay_values_mut() {
                *v = Value::Nil;
            }
        }
        if self
            .fallback
            .as_ref()
            .is_some_and(|view| Arc::strong_count(view) == 1)
        {
            self.fallback = None;
        }
        if self.gc_capture_merged().is_some() {
            self.drop_capture_merged();
        }
    }
}

impl CaptureView {
    /// The values of the tiers only this view holds, for a view with one
    /// holder. The folded map of a one-layer view is that layer's tier again
    /// ([`Self::merged`]), so it is a second handle on it, not a second map.
    // Cost: O(e), e = the entries of those tiers.
    fn gc_visit_owned_values(&self, visit: &mut dyn FnMut(&Value)) {
        let folded = self.merged_if_built();
        for layer in self.layers() {
            let again = folded.is_some_and(|tier| Arc::ptr_eq(tier, &layer.tier));
            if Arc::strong_count(&layer.tier) == 1 + usize::from(again) {
                layer.tier.values().for_each(&mut *visit);
            }
        }
        if let Some(tier) = folded
            && Arc::strong_count(tier) == 1
        {
            tier.values().for_each(visit);
        }
    }
}
