//! Scalars that a `:=` bound to another container after their declaration.
//!
//! The declared type and the `is default` of a variable are recorded under its
//! name, in the scope that declares it. A bind in a nested scope (a routine, a
//! block) cannot take those records back: the enclosing scope keeps its own.
//! The container the variable is bound to has the answer (#25692), so a reader
//! of the records asks here first. Names no bind was seen for cost one load.

use super::*;
use std::sync::atomic::{AtomicU64, Ordering};

const WORDS: usize = 64;

/// One bit per name, shared by names that collide: a set bit only asks for the
/// lookup of the binding.
static REBOUND: [AtomicU64; WORDS] = [const { AtomicU64::new(0) }; WORDS];

// Cost: O(1).
#[inline(always)]
fn place(name: Symbol) -> (usize, u64) {
    let raw = name.raw() as usize;
    ((raw >> 6) & (WORDS - 1), 1u64 << (raw & 63))
}

/// Note that a `:=` rebinds `name`; of interest for a scalar alone, which is
/// spelled without a sigil.
// Cost: O(1).
pub(crate) fn note_rebound_scalar(name: Symbol) {
    if name.as_str().starts_with(['@', '%', '&', '!', '.', '\\']) {
        return;
    }
    let (word, bit) = place(name);
    if REBOUND[word].load(Ordering::Relaxed) & bit == 0 {
        REBOUND[word].fetch_or(bit, Ordering::Relaxed);
    }
}

impl Interpreter {
    /// Whether the scalar `name` is bound to a container that is not its own,
    /// so that the records of its declaration say nothing about a store.
    // Cost: as [`Self::other_container_of`].
    #[inline]
    pub(crate) fn bound_to_other_container(&self, name: Symbol) -> bool {
        self.other_container_of(name).is_some()
    }

    /// The container the scalar `name` is bound to, when that is not its own.
    // Cost: O(1) for a name no bind was seen for; else O(d), d = env tiers
    // walked to resolve the name.
    #[inline]
    pub(crate) fn other_container_of(
        &self,
        name: Symbol,
    ) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
        let (word, bit) = place(name);
        if REBOUND[word].load(Ordering::Relaxed) & bit == 0 {
            return None;
        }
        other_container(&self.rebindable_binding(name)?, name)
    }

    /// [`Self::bound_to_other_container`] for a name spelled with or without
    /// its sigil; false for an `@`, `%` or `&` one.
    // Cost: O(|name|) to look the name up, then as `bound_to_other_container`.
    pub(crate) fn scalar_is_rebound(&self, name: &str) -> bool {
        !name.starts_with(['@', '%', '&'])
            && Symbol::lookup(name.trim_start_matches('$'))
                .is_some_and(|sym| self.bound_to_other_container(sym))
    }

    /// The type the scalar `name` was declared with, when it is bound to
    /// another container: a store goes by that container, a further `:=` by
    /// the declaration.
    // Cost: as `scalar_is_rebound`, plus one env probe for a rebound name.
    pub(crate) fn rebound_declared_type(&self, name: &str) -> Option<String> {
        self.scalar_is_rebound(name)
            .then(|| self.var_declared_type_constraint(name))
            .flatten()
    }

    /// [`Self::scalar_is_rebound`] for the variable `name` of `code`'s slot
    /// `slot`, whose locals are the live ones.
    // Cost: O(|name|) for the lookup, then O(c), c = binding cells in front of
    // the container.
    pub(crate) fn slot_is_rebound(&self, code: &CompiledCode, slot: usize, name: &str) -> bool {
        let bare = name.trim_start_matches('$');
        !bare.starts_with(['@', '%', '&'])
            && code.locals.get(slot).is_some_and(|own| own == bare)
            && Symbol::lookup(bare).is_some_and(|sym| {
                let (word, bit) = place(sym);
                REBOUND[word].load(Ordering::Relaxed) & bit != 0
                    && self
                        .locals
                        .get(slot)
                        .is_some_and(|held| other_container(held, sym).is_some())
            })
    }

    /// What `name` is bound to where the running code reads it.
    // Cost: O(d), d = env tiers walked.
    fn rebindable_binding(&self, name: Symbol) -> Option<Value> {
        let slot = self.running_code().and_then(|code| {
            code.local_slots_of(name)
                .iter()
                .rev()
                .filter_map(|&slot| self.locals.get(slot as usize))
                .find(|held| !held.is_nil())
        });
        // A slot that holds a bare value is bound to nothing; the name can
        // still find what a block that has ended bound.
        match slot {
            Some(held) => Some(held.clone()),
            None => self.env().get_sym(name).cloned(),
        }
    }
}

/// The container `binding` leads to, when it was made for another variable or
/// for an element.
// Cost: O(c), c = binding cells in front of the container.
fn other_container(
    binding: &Value,
    name: Symbol,
) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
    let ValueView::ContainerRef(cell) = binding.view() else {
        return None;
    };
    let container = Interpreter::value_cell_of(&cell);
    container
        .descriptor_name()
        .is_none_or(|own| own.as_str().trim_start_matches('$') != name.as_str())
        .then_some(container)
}
