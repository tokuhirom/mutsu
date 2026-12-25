//! Places on AST nodes where the host keeps compiled code (ADR-21905 D3).
//!
//! The interpreter caches bytecode on two kinds of node: a routine's body
//! ([`FunctionDef::compiled`](super::FunctionDef::compiled)) and a parameter's
//! signature-time expressions ([`ParamDef::code`](super::ParamDef::code)). The
//! cache stays on the node, because a side table would add a hash lookup to
//! every call, but its type is erased so the tree does not name the
//! interpreter's types. The tree only clones, drops and (for [`HostCell`])
//! hands the contents to a host-installed codec; the host reads them back with
//! a typed accessor.
//!
//! Neither type is traced by the cycle collector, exactly as the typed fields
//! they replace were not.

use std::any::Any;
use std::sync::{Arc, OnceLock};

/// The erased contents of a [`HostSlot`] or [`HostCell`].
pub type HostAny = dyn Any + Send + Sync;

/// A value the host attached to a node, owned by that node. `Clone` shares the
/// value; `Default` is empty. The AST serializers skip it.
#[derive(Clone, Default)]
pub struct HostSlot(Option<Arc<HostAny>>);

impl HostSlot {
    /// A slot holding `value`.
    // Cost: O(1).
    #[inline]
    pub fn new<T: Any + Send + Sync>(value: Arc<T>) -> Self {
        HostSlot(Some(value))
    }

    /// The value, if the slot holds a `T`.
    // Cost: O(1).
    #[inline]
    pub fn get<T: Any>(&self) -> Option<&T> {
        self.0.as_deref()?.downcast_ref::<T>()
    }

    /// Whether the slot holds a value.
    // Cost: O(1).
    #[inline]
    pub fn is_some(&self) -> bool {
        self.0.is_some()
    }

    /// Whether the slot is empty.
    // Cost: O(1).
    #[inline]
    pub fn is_none(&self) -> bool {
        self.0.is_none()
    }
}

impl std::fmt::Debug for HostSlot {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(if self.is_some() {
            "HostSlot(filled)"
        } else {
            "HostSlot(empty)"
        })
    }
}

/// A fill-once value the host attaches to a node after the node is built and
/// cloned. Every clone shares one cell, so a fill through any copy of the node
/// is seen by all of them; `Default` makes a fresh, empty cell.
///
/// Unlike [`HostSlot`], a cell travels through the AST serializers: it hands
/// its contents to the codec the host installed with [`install_host_cell_codec`],
/// and a cell with no codec, or whose contents the codec declines, serializes
/// as empty.
#[derive(Clone, Default)]
pub struct HostCell(Arc<OnceLock<Arc<HostAny>>>);

impl HostCell {
    /// A cell already filled with `value`.
    // Cost: O(1), two allocations.
    pub fn filled<T: Any + Send + Sync>(value: T) -> Self {
        let cell = OnceLock::new();
        let _ = cell.set(Arc::new(value) as Arc<HostAny>);
        HostCell(Arc::new(cell))
    }

    /// The contents, if the cell is filled with a `T`.
    // Cost: O(1).
    #[inline]
    pub fn get<T: Any>(&self) -> Option<&T> {
        self.0.get()?.downcast_ref::<T>()
    }

    /// The contents, filling an empty cell with `make()` first. `None` when
    /// the cell holds something other than a `T`.
    // Cost: O(1) plus `make`.
    #[inline]
    pub fn get_or_init<T: Any + Send + Sync>(&self, make: impl FnOnce() -> T) -> Option<&T> {
        self.0
            .get_or_init(|| Arc::new(make()) as Arc<HostAny>)
            .downcast_ref::<T>()
    }

    /// Whether the cell is filled.
    // Cost: O(1).
    #[inline]
    pub fn is_filled(&self) -> bool {
        self.0.get().is_some()
    }

    /// Whether `other` is this cell: one of the two nodes is a clone of the
    /// other.
    // Cost: O(1).
    #[inline]
    pub fn same_cell(&self, other: &HostCell) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }

    /// The erased contents, for the codec.
    fn any(&self) -> Option<&HostAny> {
        self.0.get().map(|v| &**v)
    }
}

/// How the host encodes a [`HostCell`]'s contents inside a serialized AST.
pub struct HostCellCodec {
    /// The contents as bytes, or `None` to write the cell as empty.
    pub encode: fn(&HostAny) -> Option<Vec<u8>>,
    /// Contents rebuilt from bytes `encode` wrote, or `None` to leave the
    /// cell empty.
    pub decode: fn(Vec<u8>) -> Option<Arc<HostAny>>,
}

static HOST_CELL_CODEC: OnceLock<&'static HostCellCodec> = OnceLock::new();

/// Install the codec [`HostCell`]s serialize through. The first install wins.
// Cost: O(1).
pub fn install_host_cell_codec(codec: &'static HostCellCodec) {
    let _ = HOST_CELL_CODEC.set(codec);
}

impl serde::Serialize for HostCell {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let bytes = HOST_CELL_CODEC
            .get()
            .zip(self.any())
            .and_then(|(codec, value)| (codec.encode)(value));
        serializer.serialize_some(&bytes)
    }
}

impl<'de> serde::Deserialize<'de> for HostCell {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let bytes: Option<Vec<u8>> = Option::deserialize(deserializer)?.flatten();
        let cell = OnceLock::new();
        if let Some(value) = HOST_CELL_CODEC
            .get()
            .zip(bytes)
            .and_then(|(codec, bytes)| (codec.decode)(bytes))
        {
            let _ = cell.set(value);
        }
        Ok(HostCell(Arc::new(cell)))
    }
}

/// The same text whether or not the cell is filled yet: a cell fills lazily
/// on first use, and code that compares declarations by their `Debug` text
/// (role method matching, multi candidate dedup) must not see two copies of
/// one declaration as different because only one of them was touched.
impl std::fmt::Debug for HostCell {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("HostCell")
    }
}

/// A node's identity is its source: what the host derived from it stays out
/// of fingerprints.
impl std::hash::Hash for HostCell {
    fn hash<H: std::hash::Hasher>(&self, _state: &mut H) {}
}

impl std::hash::Hash for HostSlot {
    fn hash<H: std::hash::Hasher>(&self, _state: &mut H) {}
}

#[cfg(test)]
mod tests {
    use super::HostCell;

    /// A lazily filled cell must not change its declaration's `Debug` text:
    /// candidate dedup compares declarations that way, and a precompiled
    /// module's copy (never touched) met a touched copy as a second candidate.
    #[test]
    fn debug_text_ignores_fill_state() {
        let empty = HostCell::default();
        let filled = HostCell::filled(7u32);
        assert_eq!(format!("{empty:?}"), format!("{filled:?}"));
    }
}
