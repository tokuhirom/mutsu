//! The built-in classes whose instances have a dispatch shape, and the type
//! objects that have one, by interned name (`DispatchShape::from_instance_class`,
//! `DispatchShape::from_type_symbol`).

use super::DispatchShape;
use crate::symbol::{Symbol, SymbolMemo};

/// The built-in classes whose `Instance`s have a shape that is not an opaque
/// one (those are found by their type name, `opaque.rs`).
const INSTANCE_CLASSES: [(&str, DispatchShape); 42] = [
    ("Date", DispatchShape::Date),
    ("Label", DispatchShape::Label),
    ("Collation", DispatchShape::Collation),
    ("Attribute", DispatchShape::Attribute),
    ("Variable", DispatchShape::Variable),
    ("Format", DispatchShape::Format),
    (
        "CompUnit::DependencySpecification",
        DispatchShape::CompUnitDepSpec,
    ),
    ("IO::Path::Parts", DispatchShape::IoPathParts),
    ("Backtrace", DispatchShape::Backtrace),
    ("Backtrace::Frame", DispatchShape::BacktraceFrame),
    ("DateTime", DispatchShape::DateTime),
    ("Instant", DispatchShape::Instant),
    ("Duration", DispatchShape::Duration),
    ("Match", DispatchShape::Match),
    ("IO::Path", DispatchShape::IoPath),
    // `%?RESOURCES` entries share the path rows but are not an `IO::Path`
    // (#15818).
    ("Distribution::Resource", DispatchShape::IoPath),
    ("IO::Path::Unix", DispatchShape::IoPath),
    ("IO::Path::Win32", DispatchShape::IoPath),
    ("IO::Path::Cygwin", DispatchShape::IoPath),
    ("IO::Path::QNX", DispatchShape::IoPath),
    ("IO::Handle", DispatchShape::IoHandle),
    ("Blob", DispatchShape::Blob),
    ("Buf", DispatchShape::Buf),
    ("utf8", DispatchShape::Blob),
    ("utf16", DispatchShape::Blob),
    ("utf32", DispatchShape::Blob),
    ("Blob[uint8]", DispatchShape::Blob),
    ("Blob[uint16]", DispatchShape::Blob),
    ("Blob[uint32]", DispatchShape::Blob),
    ("Blob[uint64]", DispatchShape::Blob),
    ("Blob[int8]", DispatchShape::Blob),
    ("Blob[int16]", DispatchShape::Blob),
    ("Blob[int32]", DispatchShape::Blob),
    ("Blob[int64]", DispatchShape::Blob),
    ("Buf[uint8]", DispatchShape::Buf),
    ("Buf[uint16]", DispatchShape::Buf),
    ("Buf[uint32]", DispatchShape::Buf),
    ("Buf[uint64]", DispatchShape::Buf),
    ("Buf[int8]", DispatchShape::Buf),
    ("Buf[int16]", DispatchShape::Buf),
    ("Buf[int32]", DispatchShape::Buf),
    ("Buf[int64]", DispatchShape::Buf),
];

/// The shape of an instance of the built-in class `name`.
// Cost: O(s), s = shapes.
fn instance_shape(name: &str) -> Option<DispatchShape> {
    DispatchShape::ALL
        .into_iter()
        .find(|shape| shape.is_opaque() && shape.type_name() == name)
        .or_else(|| {
            super::opaque::ALIASES
                .into_iter()
                .chain(INSTANCE_CLASSES)
                .find_map(|(class, shape)| (class == name).then_some(shape))
        })
}

/// The shape of the type named `name`.
// Cost: O(s), s = shapes.
fn type_shape(name: &str) -> Option<DispatchShape> {
    DispatchShape::ALL
        .into_iter()
        .rfind(|shape| shape.type_name() == name)
}

/// What a [`SymbolMemo`] holds for `shape`: 0 for none, or its position in
/// [`DispatchShape::ALL`] plus one.
// Cost: O(s), s = shapes.
fn pack(shape: Option<DispatchShape>) -> u16 {
    shape
        .and_then(|shape| DispatchShape::ALL.iter().position(|s| *s == shape))
        .map_or(0, |at| at as u16 + 1)
}

// Cost: O(1).
#[inline]
fn unpack(packed: u16) -> Option<DispatchShape> {
    DispatchShape::ALL
        .get(usize::from(packed).wrapping_sub(1))
        .copied()
}

/// The shapes whose values are `Instance`s of a built-in class, by class name.
/// Worked out for each class that is asked about: a table of all of them took
/// longer to fill than a one-line program runs (#19197).
// Cost: O(1) after the first ask for the class, which is O(s), s = shapes.
#[inline]
pub(super) fn instance_shape_of(class: Symbol) -> Option<DispatchShape> {
    static SHAPES: SymbolMemo = SymbolMemo::new();
    unpack(SHAPES.get(class, |name| pack(instance_shape(name))))
}

/// The shape by its type's name, for a type object (`Package("Int")`).
// Cost: as [`instance_shape_of`].
#[inline]
pub(super) fn type_shape_of(name: Symbol) -> Option<DispatchShape> {
    static SHAPES: SymbolMemo = SymbolMemo::new();
    unpack(SHAPES.get(name, |name| pack(type_shape(name))))
}

/// The classes [`DispatchShape::from_instance_class`] last answered `None` for,
/// by `symbol id % len`, holding `id + 1` (`0` is an empty slot).
static SHAPELESS_CLASSES: [std::sync::atomic::AtomicU32; 256] =
    [const { std::sync::atomic::AtomicU32::new(0) }; 256];

/// Whether `class` was just answered shapeless. The answer is a pure function
/// of the symbol, and a user class is asked on every call of its methods and
/// never has a shape; this table of last answers makes the repeat ask one load
/// instead of a hash lookup and a prefix compare. A racing store only
/// overwrites a slot, which at worst sends a later ask down the slow path.
// Cost: O(1), one relaxed load.
#[inline]
pub(super) fn is_known_shapeless(class: Symbol) -> bool {
    let slot = &SHAPELESS_CLASSES[class.id() as usize % SHAPELESS_CLASSES.len()];
    slot.load(std::sync::atomic::Ordering::Relaxed) == class.id().wrapping_add(1)
}

/// Remember that `class` has no instance shape.
// Cost: O(1), one relaxed store.
#[inline]
pub(super) fn note_shapeless(class: Symbol) {
    let slot = &SHAPELESS_CLASSES[class.id() as usize % SHAPELESS_CLASSES.len()];
    slot.store(
        class.id().wrapping_add(1),
        std::sync::atomic::Ordering::Relaxed,
    );
}
