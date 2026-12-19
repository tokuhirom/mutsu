//! Reuse of dying plain objects' nodes (ADR-22816).
//!
//! When the last handle to an ordinary object goes away and nothing else can
//! name its node (no other handle, no weak handle, no DESTROY to run, no side
//! state), the node's attribute values are released as at any death, but the
//! allocation is kept on a small per-thread list filed by class layout. The
//! next construction from a template of that layout takes it back and
//! rewrites it in place, skipping `malloc`, the free and the layout `Arc`
//! round trip. `MUTSU_INSTANCE_RECYCLE=off` turns it off.

use std::cell::RefCell;
use std::sync::atomic::{AtomicU8, Ordering};

use super::{AttrMap, InstanceAttrs, InstanceHome};
use crate::gc::{Gc, SpareNode};
use crate::symbol::Symbol;

/// Spare nodes kept per layout.
const PER_LAYOUT: usize = 32;
/// Layouts with a spare list.
const LAYOUTS: usize = 8;

type Spares = Vec<(usize, Vec<SpareNode<InstanceAttrs>>)>;

thread_local! {
    static SPARES: RefCell<Spares> = const { RefCell::new(Vec::new()) };
}

/// Whether reuse is on (`MUTSU_INSTANCE_RECYCLE` is not `off`).
// Cost: O(1) after the first call.
#[inline]
fn enabled() -> bool {
    // 0 = not read yet, 1 = on, 2 = off.
    static STATE: AtomicU8 = AtomicU8::new(0);
    match STATE.load(Ordering::Relaxed) {
        1 => true,
        2 => false,
        _ => {
            let on = std::env::var("MUTSU_INSTANCE_RECYCLE").map_or(true, |v| v != "off");
            STATE.store(if on { 1 } else { 2 }, Ordering::Relaxed);
            on
        }
    }
}

/// Release the handle `g`: keep the node for reuse when it can be, free it as
/// usual otherwise.
// Cost: O(1) plus the object's own release.
pub(crate) fn release(g: Gc<InstanceAttrs>) {
    if !enabled() {
        drop(g);
        return;
    }
    let mut key = 0;
    match g.try_into_spare(|attrs| attrs.retire().map(|k| key = k).is_some()) {
        Ok(spare) => keep(key, spare),
        Err(g) => drop(g),
    }
}

/// File `spare` under `key`, or free it when the lists are full.
// Cost: O(LAYOUTS).
fn keep(key: usize, spare: SpareNode<InstanceAttrs>) {
    let mut spare = Some(spare);
    let _ = SPARES.try_with(|lists| {
        let Ok(mut lists) = lists.try_borrow_mut() else {
            return;
        };
        let at = match lists.iter().position(|(k, _)| *k == key) {
            Some(at) => at,
            None if lists.len() < LAYOUTS => {
                lists.push((key, Vec::with_capacity(PER_LAYOUT)));
                lists.len() - 1
            }
            None => return,
        };
        let list = &mut lists[at].1;
        if list.len() < PER_LAYOUT
            && let Some(node) = spare.take()
        {
            list.push(node);
        }
    });
    // Not kept: freed here, outside the borrow, as the last `Gc` drop would.
    drop(spare);
}

/// A kept node of `template`'s layout, if any.
// Cost: O(LAYOUTS).
#[inline]
fn take(template: &AttrMap) -> Option<SpareNode<InstanceAttrs>> {
    let key = template.reuse_key()?;
    SPARES
        .try_with(|lists| {
            let mut lists = lists.try_borrow_mut().ok()?;
            let (_, list) = lists.iter_mut().find(|(k, _)| *k == key)?;
            list.pop()
        })
        .ok()
        .flatten()
}

/// A new object of `class_name` whose attributes are a copy of `template`,
/// built in a kept node when one of the template's layout is on hand.
/// `None` when there is none (the caller allocates).
// Cost: O(slots).
#[inline]
pub(crate) fn revive_from_template(
    class_name: Symbol,
    template: &AttrMap,
    id: u64,
) -> Option<Gc<InstanceAttrs>> {
    if !enabled() || class_name == crate::symbol::wk::signature() {
        return None;
    }
    let spare = take(template)?;
    Some(spare.revive(|attrs| attrs.revive(class_name, template, id)))
}

/// [`revive_from_template`] for attributes already built: `attrs` moves into
/// a kept node of its layout. `Err(attrs)` when there is none.
// Cost: O(slots) (the retired map's drop).
#[inline]
pub(crate) fn revive_with(
    class_name: Symbol,
    attrs: AttrMap,
    id: u64,
) -> Result<Gc<InstanceAttrs>, AttrMap> {
    if !enabled() || class_name == crate::symbol::wk::signature() {
        return Err(attrs);
    }
    let Some(spare) = take(&attrs) else {
        return Err(attrs);
    };
    Ok(spare.revive(|node| node.revive_moving(class_name, attrs, id)))
}

impl InstanceAttrs {
    /// Release a dying node's attributes for reuse (ADR-22816 D1/D2),
    /// answering the layout key to file it under; `None`, with nothing
    /// released, for a node that must be freed instead.
    // Cost: O(slots).
    fn retire(&mut self) -> Option<usize> {
        if self.queue_destroy
            || self.registered
            || *self.lazy_pending.get_mut()
            || self.class_name() == crate::symbol::wk::signature()
        {
            return None;
        }
        let InstanceHome::Own(core) = &mut self.home else {
            return None;
        };
        if core.side.get().is_some() {
            return None;
        }
        core.attributes.get_mut().ok()?.retire_for_reuse()
    }

    /// [`Self::revive`] with `attrs` moved in as the attributes.
    // Cost: O(slots).
    fn revive_moving(&mut self, class_name: Symbol, attrs: AttrMap, id: u64) {
        self.revive_header(class_name, id);
        if let InstanceHome::Own(core) = &mut self.home
            && let Ok(map) = core.attributes.get_mut()
        {
            *map = attrs;
        }
    }

    /// The non-attribute fields of a fresh object.
    // Cost: O(1).
    #[inline]
    fn revive_header(&mut self, class_name: Symbol, id: u64) {
        *self.class_name.get_mut() = class_name.raw();
        self.id = id;
        self.queue_destroy = super::value_instance::destroy_applies_at_birth(true);
        *self.finalized.get_mut() = false;
    }

    /// Rewrite a retired node as a fresh object (what
    /// [`InstanceAttrs::new_fresh`] would build).
    // Cost: O(slots).
    fn revive(&mut self, class_name: Symbol, template: &AttrMap, id: u64) {
        self.revive_header(class_name, id);
        if let InstanceHome::Own(core) = &mut self.home
            && let Ok(map) = core.attributes.get_mut()
        {
            map.refill_from(template);
        }
    }
}
