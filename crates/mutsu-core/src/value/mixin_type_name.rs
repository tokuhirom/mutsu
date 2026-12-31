//! The `.^set_name` name of a role composition (ADR-0060), kept behind its
//! own lock on [`MixinOverrides`].
//!
//! A rename is written in place, through every alias of the composition-keyed
//! `.WHAT` node, and that node is shared by every thread spawned after it was
//! made (a worker's registry starts as its parent's snapshot). NativeCall's
//! `CArray[T]` / `Pointer[T]` `^parameterize` renames it on every call, so two
//! threads parameterizing one type at once wrote the node concurrently. The
//! name used to be an entry of the `overrides` map, inserted through
//! `gc_contents_mut` with no lock, while other threads walked that map: a
//! racing insert rehashed it under them and the process died with SIGSEGV
//! (#14765: Cro's server and client threads both run `CArray[int32]` in
//! `Cro::TCP::NoDelay` for their first connection). The program cannot
//! synchronize a node it does not know exists, so this sharing has to be sound
//! on its own (ADR-12814 §2.1, guarantee 2).

use super::MixinOverrides;
use crate::symbol::Symbol;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, PoisonError};

impl MixinOverrides {
    /// The name `.^set_name` gave this composition, if any.
    // Cost: O(1).
    pub fn type_name(&self) -> Option<Arc<str>> {
        self.type_name
            .read()
            .unwrap_or_else(PoisonError::into_inner)
            .clone()
    }

    /// Rename this composition, visibly through every alias of the node.
    /// Writing the name it already has changes nothing, so the steady state
    /// of a type parameterized on every call takes only the read lock.
    // Cost: O(n), n = name length (the copy into a fresh `Arc<str>`).
    pub fn set_type_name(&self, name: &str) {
        if self.type_name().as_deref() == Some(name) {
            return;
        }
        *self
            .type_name
            .write()
            .unwrap_or_else(PoisonError::into_inner) = Some(Arc::from(name));
    }
}

/// The `+{...}` suffix of a composition's type name, memoized for the one
/// base name it was last rendered against (`what_type_name` renders a mixin
/// as `<base><suffix>`; the base is the composition's inner value's type, so
/// it is the same on every call for one composition). Rendering walks every
/// marker of the composition, sorts the roles by application order and
/// formats each, and a `Type but Role` type object is named that way on every
/// `=:=`, `.^name` and smartmatch against it.
///
/// The suffix is a function of the `overrides` markers alone, so every
/// `&mut self` accessor of `overrides` clears the memo; the role cell and the
/// `.^set_name` name do not take part. The lock only guards the memo slot
/// (a composition node is shared across threads, see the module doc).
///
/// Beside it stands the class a mixin type object calls its methods on, a
/// function of the same markers ([`MixinOverrides::type_object_class_memo`]),
/// and the composition's one plain role ([`MixinOverrides::sole_role_shape`]).
#[derive(Debug, Default)]
pub struct NameSuffixMemo(
    std::sync::Mutex<Option<RenderedSuffix>>,
    AtomicU64,
    AtomicU64,
);

/// The base name a suffix was rendered against, and the suffix (`None`: the
/// composition adds no `+{...}` to that base).
type RenderedSuffix = (Arc<str>, Option<Arc<str>>);

impl NameSuffixMemo {
    /// Drop the memo: the markers it was rendered from are about to change.
    // Cost: O(1).
    pub(super) fn forget(&mut self) {
        *self.0.get_mut().unwrap_or_else(PoisonError::into_inner) = None;
        *self.1.get_mut() = 0;
        *self.2.get_mut() = 0;
    }

    /// The memoized word of [`MixinOverrides::sole_role_shape`], zero when
    /// there is none.
    // Cost: O(1).
    pub(super) fn sole_role(&self) -> &AtomicU64 {
        &self.2
    }
}

/// The low half of a class memo that says "this composition has none".
const NO_CLASS: u32 = u32::MAX;

impl MixinOverrides {
    /// What [`Self::remember_type_object_class`] recorded under `generation`:
    /// the class, or that there is none. `None`: nothing recorded.
    // Cost: O(1).
    pub fn type_object_class_memo(&self, generation: u64) -> Option<Option<Symbol>> {
        let word = self.name_suffix.1.load(Ordering::Acquire);
        if word == 0 || (word >> 32) as u32 != Self::generation_tag(generation) {
            return None;
        }
        let class = word as u32;
        Some((class != NO_CLASS).then(|| Symbol::from_raw(class)))
    }

    /// Record the class a type object with this composition calls its methods
    /// on, under the caller's registry generation. Interpreters of several
    /// threads may share the node with registries of their own: the name is a
    /// function of the markers, and its reader looks it up in its own registry.
    // Cost: O(1).
    pub fn remember_type_object_class(&self, generation: u64, class: Option<Symbol>) {
        let tag = u64::from(Self::generation_tag(generation)) << 32;
        let class = class.map_or(NO_CLASS, Symbol::raw);
        self.name_suffix
            .1
            .store(tag | u64::from(class), Ordering::Release);
    }

    /// `generation` as the tag of a recorded class, never zero.
    // Cost: O(1).
    fn generation_tag(generation: u64) -> u32 {
        (generation as u32) | (1 << 31)
    }

    /// The memoized suffix for `base`, rendering it with `render` on a miss.
    // Cost: O(1) plus an O(|suffix|) copy on a hit; a miss is `render`.
    pub fn name_suffix_for(
        &self,
        base: &str,
        render: impl FnOnce() -> Option<String>,
    ) -> Option<String> {
        if let Some((memo_base, suffix)) = self
            .name_suffix
            .0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .as_ref()
            && &**memo_base == base
        {
            return suffix.as_deref().map(str::to_string);
        }
        let suffix = render();
        *self
            .name_suffix
            .0
            .lock()
            .unwrap_or_else(PoisonError::into_inner) =
            Some((Arc::from(base), suffix.as_deref().map(Arc::from)));
        suffix
    }
}
