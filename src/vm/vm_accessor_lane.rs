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
/// two are what the full path would decide for an Array/Hash value, and the
/// next one what it would record on a scalar's cell.
const LANE_SLOT_MASK: u32 = (1 << 28) - 1;
/// The accessor is `is rw`: an aggregate is returned as stored.
const LANE_RW: u32 = 1 << 30;
/// The attribute declares an element type, so an aggregate that does not carry
/// it yet takes the full path (which tags it).
const LANE_NEEDS_META: u32 = 1 << 29;
/// The attribute is a `$` one that declares no type, `where` clause or
/// `is default`: its cell carries nothing (`rw_accessor_container`).
const LANE_BARE_SCALAR: u32 = 1 << 28;

/// The layout slot a lane entry reads. The flag bits only matter for an
/// Array/Hash value, which a caller that wants a scalar refuses itself.
// Cost: O(1).
#[inline]
pub(super) fn accessor_lane_slot_index(entry: u32) -> usize {
    (entry & LANE_SLOT_MASK) as usize
}

/// Whether the accessor of a lane entry is `is rw`.
// Cost: O(1).
#[inline]
pub(super) fn accessor_lane_is_rw(entry: u32) -> bool {
    entry & LANE_RW != 0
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
            // A read-only accessor answers what the `Proxy` its attribute is
            // bound to FETCHes, also when the answer is not used: the full
            // dispatch runs that code.
            if value.is_proxy_value() {
                return None;
            }
            return Some(Self::accessor_read_value('$', value));
        }
        Some(value)
    }

    /// Answer the call at `code.ops[ip]` from the lane when a container was
    /// asked for (`accessor_ref`: a block's or routine's last value, `(.x, .y)`
    /// in one, the right side of `:=`) and the accessor is not `is rw`: such an
    /// accessor has only its value to give (`rw_accessor_container`), which is
    /// what the lane reads. `None`: the call takes its usual way, and nothing
    /// was changed.
    // Cost: O(1), as `try_accessor_lane`.
    pub(super) fn try_ref_accessor_site_front(&mut self, code: &CompiledCode, ip: usize) -> bool {
        if !self.accessor_ref().get() {
            return false;
        }
        let (OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            ..
        }
        | OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            ..
        }) = code.ops[ip]
        else {
            return false;
        };
        if !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
        {
            return false;
        }
        let method = code.const_sym(name_idx);
        let Some(value) = self.ref_accessor_value(method) else {
            return false;
        };
        self.sync_source_line(code, ip);
        crate::vm::vm_stats::record_method_dispatch();
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "accessor-ref");
        self.accessor_ref().set(false);
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        self.caches.ctor_lane_candidate = None;
        self.caches.method_site_ic_site = None;
        self.stack.pop();
        self.stack.push(value);
        true
    }

    /// The value of the accessor `method` of the receiver on top of the stack,
    /// when the lane knows it and that value is the container the accessor has
    /// to give: any value of one that is not `is rw`; an array, a hash or the
    /// attribute's own cell of one that is.
    // Cost: O(1).
    fn ref_accessor_value(&mut self, method: crate::symbol::Symbol) -> Option<Value> {
        let class = self.stack.last()?.as_instance()?.class_name;
        if self.types.find_method_on(class) || self.types.method_wrapped_on(class, method) {
            return None;
        }
        let (layout_id, entry) = self.accessor_lane_entry(method)?;
        // An `is rw` accessor hands out the attribute's container: an
        // aggregate is that itself, a scalar its cell. The first call makes the
        // cell and records on it what the attribute declares.
        if entry & LANE_RW != 0 {
            let instance = self.stack.last()?.as_instance()?;
            let map = instance.attributes.as_map();
            if map.has_undeclared() || map.layout()?.id() != layout_id {
                return None;
            }
            let held = map.slot((entry & LANE_SLOT_MASK) as usize)?;
            if let ValueView::ContainerRef(cell) = held.view() {
                let described = !held.container_ref_is_itemized()
                    && (entry & LANE_BARE_SCALAR != 0
                        || cell.is_described_as_attr(method.as_str()));
                return described.then(|| held.clone());
            }
            if !crate::vm::vm_rw_attr_container::is_its_own_container(held) {
                return None;
            }
        }
        // An attribute bound to a `Proxy` has the Proxy as its container.
        self.accessor_lane_read(self.stack.last()?, layout_id, entry)
            .filter(|value| !value.is_proxy_value())
    }

    /// [`Self::note_accessor_lane`] for an answer given while a container was
    /// asked for: an accessor that is not `is rw` read its plain value, and one
    /// that is answered (`answer`) the array, the hash or the cell in its slot.
    // Cost: O(1) amortized (`rw_accessor_type_constraint`), then as
    // `note_accessor_lane`.
    pub(super) fn note_ref_accessor_lane(
        &mut self,
        target: &Value,
        method_sym: crate::symbol::Symbol,
        answer: &Value,
    ) {
        if let Some(instance) = target.as_instance()
            && let class = instance.class_name
            && (answer.is_container_ref()
                || crate::vm::vm_rw_attr_container::is_its_own_container(answer)
                || self
                    .rw_accessor_type_constraint(class.as_str(), method_sym.as_str())
                    .is_none())
        {
            self.note_accessor_lane(target, method_sym);
        }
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
            && shape
                .and_then(|a| self.get_attr_type_constraint(a.owner.as_str(), method))
                .is_some_and(|tc| !matches!(tc.as_str(), "Mu" | "Any"));
        let mut entry = slot;
        if is_rw {
            entry |= LANE_RW;
        }
        if needs_meta {
            entry |= LANE_NEEDS_META;
        }
        if is_rw
            && shape.as_ref().is_some_and(|a| a.sigil == '$')
            && self.attr_cell_carries_nothing(&cn, method)
        {
            entry |= LANE_BARE_SCALAR;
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
