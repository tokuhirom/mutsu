//! What a compiled body's own reads see of the attribute stores it still
//! holds back (ADR-22739 D3).
//!
//! `$!x = v` stays in `SpecStores` until the body's first effect. `$!x` looks
//! there first; `self.x`, or `$o.x` where `$o` is the same object, reaches the
//! attribute through the object, which does not have the value yet.

use super::vm_spec_exec::SpecRun;
use super::vm_spec_run::SpecStores;
use super::*;

/// What an accessor call on an object finds among the stores held back.
pub(super) enum PendingRead {
    /// Nothing is held back for it: the object has the value.
    Object,
    /// The value the body stored last, and whether the accessor is `is rw`.
    Value { value: Value, rw: bool },
    /// Not decided here: the frame makes the read.
    Unknown,
}

impl Interpreter {
    /// The value that `target.name` answers from the stores `run` holds back,
    /// when `name` is a generated accessor of an attribute the body stored.
    // Cost: O(1) with nothing held back or for another object; else O(s) and
    // one probe of the accessor lane, s = stores held back.
    #[inline]
    pub(super) fn spec_pending_accessor(
        &mut self,
        run: &SpecRun<'_>,
        stores: &SpecStores,
        target: &Value,
        name: Symbol,
    ) -> PendingRead {
        if stores.len == 0 && !run.held_back {
            return PendingRead::Object;
        }
        self.pending_accessor_of(run, stores, target, name)
    }

    // Cost: as `spec_pending_accessor`.
    #[cold]
    fn pending_accessor_of(
        &mut self,
        run: &SpecRun<'_>,
        stores: &SpecStores,
        target: &Value,
        name: Symbol,
    ) -> PendingRead {
        let Some(object) = target.as_instance() else {
            return PendingRead::Object;
        };
        // A block's run does not have the stores of the body around it.
        if run.held_back {
            return PendingRead::Unknown;
        }
        if !run
            .receiver
            .as_instance()
            .is_some_and(|own| own.id == object.id)
        {
            return PendingRead::Object;
        }
        let entry = match self.accessor_lane_entry_of(name, target) {
            Some(entry) => entry,
            None => match self.try_plain_accessor_value(target, name) {
                // The lane has not met this accessor.
                Some(Ok(_)) => {
                    self.note_accessor_lane(target, name);
                    match self.accessor_lane_entry_of(name, target) {
                        Some(entry) => entry,
                        None => return PendingRead::Unknown,
                    }
                }
                Some(Err(_)) => return PendingRead::Unknown,
                // No generated accessor: its call commits the stores first.
                None => return PendingRead::Object,
            },
        };
        let slot = super::vm_accessor_lane::accessor_lane_slot_index(entry.1);
        let words = run.body.attr_site_words();
        for (idx, value) in stores.items[..stores.len].iter().rev() {
            match run.body.attr_sites.cached(words, *idx as usize) {
                Some((layout, at)) if layout == entry.0 => {
                    if at == slot {
                        return PendingRead::Value {
                            value: value.clone(),
                            rw: super::vm_accessor_lane::accessor_lane_is_rw(entry.1),
                        };
                    }
                }
                // A store site that has not met this layout.
                _ => return PendingRead::Unknown,
            }
        }
        PendingRead::Object
    }
}
