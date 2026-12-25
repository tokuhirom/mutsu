//! ADR-0121 D3: the generated-accessor lane of `CallMethodMut`.
//!
//! `$obj.x` on a variable compiles to `CallMethodMut`, which walks a long
//! chain of probes (proto bodies, exception delegates, lazy lists, Failure,
//! NativeCall, the plain-method lane, ...) before `try_fast_accessor_read`
//! decides the call is the generated accessor and reads the attribute by
//! name. For an instance laid out by a [`crate::value::ClassLayout`] that
//! outcome is a fixed slot of the layout, so the lane remembers
//! `(layout id, method name) -> slot` and the next call on an instance of
//! the same layout reads the slot before any of the chain runs.
//!
//! # Why the memo only replays what the full path did
//!
//! It is written from exactly one place: right after the full path's
//! `try_fast_accessor_read` answered the call, so every probe ahead of it has
//! just declined. What those probes read has to be pinned for the replay:
//!
//! * **the call shape** -- no arguments, no `.^`/`.!` modifier, not quoted, no
//!   accessor-ref marker -- is required on both sides;
//! * **the registry** (methods, wraps, accessor visibility, MRO) is pinned by
//!   `Registry::method_generation`: the lane is cleared with the other method
//!   caches in `refresh_method_caches_for_generation`;
//! * **the class shape** is pinned by the layout id, which is new for every
//!   layout ever built;
//! * **per-instance state** a probe could read is ruled out on every hit: the
//!   instance must have no undeclared attribute (an exception's thrown
//!   message, a builtin base's attribute), the slot must be present, and an
//!   Array/Hash value must already carry the element type its attribute
//!   declares (an `@.x` / `%.x` read otherwise attaches it, on the full path); and on the install side the class families the plain-method
//!   lane refuses (not declared by the program, CStruct, `IO::Handle` /
//!   `IO::Path`) and a deprecated attribute (whose read warns) never enter.
//!
//! Anything else falls through to the full path unchanged.

use super::*;

/// `accessor_lane` entry layout: the low bits are the layout slot, the top
/// two are what the full path would decide for an Array/Hash value.
const LANE_SLOT_MASK: u32 = (1 << 29) - 1;
/// The accessor is `is rw`: an aggregate is returned as stored.
const LANE_RW: u32 = 1 << 30;
/// The attribute declares an element type, so an aggregate that does not carry
/// it yet takes the full path (which tags it).
const LANE_NEEDS_META: u32 = 1 << 29;

/// The layout slot a lane entry reads. The flag bits only matter for an
/// Array/Hash value, which a caller that wants a scalar refuses itself.
// Cost: O(1).
#[inline]
pub(super) fn accessor_lane_slot_index(entry: u32) -> usize {
    (entry & LANE_SLOT_MASK) as usize
}

impl Interpreter {
    /// The attribute value a lane hit answers for the receiver on top of the
    /// stack, or `None` to run the full dispatch.
    // Cost: O(1): a generation compare, one probe of the lane, and one slot
    // read under the instance's read guard.
    pub(super) fn try_accessor_lane(&mut self, method_sym: crate::symbol::Symbol) -> Option<Value> {
        let (layout_id, entry) = self.accessor_lane_entry(method_sym)?;
        let target = self.stack.last()?;
        self.accessor_lane_read(target, layout_id, entry)
    }

    /// The lane's `(layout id, entry)` for `method_sym` on the receiver on
    /// top of the stack, which a caller may keep and replay with
    /// [`Self::accessor_lane_read`] for as long as the registry method
    /// generation is unchanged (the lane is cleared with it).
    // Cost: O(1): a generation compare and one probe of the lane.
    pub(super) fn accessor_lane_entry(
        &mut self,
        method_sym: crate::symbol::Symbol,
    ) -> Option<(u32, u32)> {
        if self.caches.accessor_lane.is_empty() {
            return None;
        }
        self.refresh_method_caches_for_generation();
        self.caches
            .accessor_lane_lookup(method_sym, self.stack.last()?)
    }

    /// [`Self::accessor_lane_entry`] for the receiver `target`, wherever the
    /// caller keeps it (the borrowed call lends it from a local slot,
    /// ADR-19599 D1).
    // Cost: O(1): a generation compare and one probe of the lane.
    pub(super) fn accessor_lane_entry_of(
        &mut self,
        method_sym: crate::symbol::Symbol,
        target: &Value,
    ) -> Option<(u32, u32)> {
        if self.caches.accessor_lane.is_empty() {
            return None;
        }
        self.refresh_method_caches_for_generation();
        self.caches.accessor_lane_lookup(method_sym, target)
    }

    /// The attribute value the lane entry `entry` of layout `layout_id`
    /// answers for `target`, or `None` to run the full dispatch.
    // Cost: O(1): one slot read under the instance's read guard.
    pub(super) fn accessor_lane_read(
        &self,
        target: &Value,
        layout_id: u32,
        entry: u32,
    ) -> Option<Value> {
        let crate::value::InstancePeek { attributes, .. } = target.as_instance()?;
        let map = attributes.as_map();
        if map.has_undeclared() || map.layout()?.id() != layout_id {
            return None;
        }
        let value = map
            .slot_vivify((entry & LANE_SLOT_MASK) as usize)?
            .deref_container();
        drop(map);
        if value.is_array_view_value() || value.is_hash_view_value() || value.is_seq_value() {
            // Decontainerize an Array/Hash/Seq unless the accessor is `is rw`.
            // An aggregate lacking its declared element type still uses the
            // full path, which attaches that metadata.
            if (value.is_array_view_value() || value.is_hash_view_value())
                && entry & LANE_NEEDS_META != 0
                && !self.types.has_container_type_metadata(&value)
            {
                return None;
            }
            return Some(if entry & LANE_RW != 0 {
                value.note_read_empty();
                value
            } else {
                Self::accessor_read_value('$', value)
            });
        }
        if entry & LANE_RW == 0 {
            return Some(
                value
                    .with_instance_itemized(false)
                    .with_slip_itemized(false),
            );
        }
        Some(value)
    }

    /// Record that the full `CallMethodMut` path just answered `method_sym` on
    /// `target` with the generated accessor's plain read, when that answer is
    /// one the lane may replay for every instance of `target`'s layout.
    ///
    /// Runs once per `(layout, method)` pair and generation, never on a hit.
    pub(super) fn note_accessor_lane(&mut self, target: &Value, method_sym: crate::symbol::Symbol) {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return;
        };
        let method = method_sym.as_str();
        // The key `try_fast_accessor_read` picked: the public name, else the
        // `!`-suffixed private storage name.
        let resolved = {
            let map = attributes.as_map();
            if map.has_undeclared() {
                return;
            }
            let Some(layout) = map.layout() else {
                return;
            };
            let key = if map.contains_key(method_sym) {
                method_sym
            } else {
                crate::symbol::Symbol::intern(&format!("{method}!"))
            };
            // A declared-but-absent public slot would outrank the private key
            // once filled, so that choice cannot be replayed.
            if key != method_sym && layout.slot_of(method_sym).is_some() {
                return;
            }
            layout.slot_of(key).and_then(|slot| {
                map.slot(slot)?;
                (slot <= LANE_SLOT_MASK as usize).then_some((layout.id(), slot as u32))
            })
        };
        let Some((layout_id, slot)) = resolved else {
            return;
        };
        if !self.plain_method_lane_class_eligible(class_name)
            || self.types.find_method_on(class_name)
        {
            return;
        }
        if self
            .types
            .class_attribute_deprecated(class_name.as_str(), method)
            .is_some()
        {
            return;
        }
        // What the full path decides for an Array/Hash value, settled once for
        // the declaration: `is rw` hands the container back as stored; a `@`/`%`
        // attribute with an element type tags a container that lacks one.
        let cn = class_name.resolve();
        let shape = self.types.find_public_class_attribute(&cn, method);
        let is_rw = shape.as_ref().is_some_and(|a| a.is_rw);
        let needs_meta = shape.as_ref().is_some_and(|a| matches!(a.sigil, '@' | '%'))
            && self
                .get_attr_type_constraint(&cn, method)
                .is_some_and(|tc| !matches!(tc.as_str(), "Mu" | "Any"));
        let mut entry = slot;
        if is_rw {
            entry |= LANE_RW;
        }
        if needs_meta {
            entry |= LANE_NEEDS_META;
        }
        self.refresh_method_caches_for_generation();
        self.caches
            .accessor_lane
            .insert((layout_id, method_sym), entry);
    }
}

impl crate::runtime::resolution_caches::ResolutionCaches {
    // Cost: O(1): one probe of the lane.
    fn accessor_lane_lookup(
        &self,
        method_sym: crate::symbol::Symbol,
        target: &Value,
    ) -> Option<(u32, u32)> {
        let crate::value::InstancePeek { attributes, .. } = target.as_instance()?;
        let layout_id = attributes.as_map().layout()?.id();
        let entry = *self.accessor_lane.get(&(layout_id, method_sym))?;
        Some((layout_id, entry))
    }
}
