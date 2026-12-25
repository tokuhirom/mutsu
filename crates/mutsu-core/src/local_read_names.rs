//! The names whose local reads have to ask more than their slot.
//!
//! A `GetLocal` normally pushes what its slot holds. Three kinds of variable
//! live somewhere else as well: an atomic variable (its storage may be the
//! name-keyed atomic lane), an array or hash some thread changed through that
//! lane, and the bare name of a twigil-less attribute
//! (`has $x`, read as `$x`), which means `self`'s attribute cell. Every fast
//! read, in the interpreter, the compiled bodies and the JIT, has to know
//! that its variable is none of them.
//!
//! All are facts of a NAME, so the question is asked of the name (ADR-23783
//! D1). They used to raise process-wide latches: one method call on an object
//! of a class with a `has $x` sent every local read of the program, of every
//! variable, down the full path for good, and one `atomicint` kept every loop
//! out of the loop kernels.
//!
//! The set is a bitset over a hash of the name's bytes. Soundness is one
//! directional: a name is marked before its second storage can be created and
//! never cleared, so a clear bit proves the slot is the whole answer. Names
//! that share a bit only take the full path. The hash needs no interning,
//! which was a large part of the cost of asking.

use std::hash::Hasher;
use std::sync::atomic::{AtomicU32, AtomicU64, Ordering};

/// How many `u64` words [`NAMES`] spreads names over (a power of two).
const WORDS: usize = 16;

/// The marked names, as a 1024-bit set.
static NAMES: [AtomicU64; WORDS] = [const { AtomicU64::new(0) }; WORDS];

/// How many names were marked; zero proves every bit of [`NAMES`] clear. The
/// JIT's inline read loads this 32-bit word first.
pub static MARKED: AtomicU32 = AtomicU32::new(0);

/// The `(word, bit)` of [`NAMES`] holding `name`. The `$` sigil is dropped (a
/// scalar's atomic lane is spelled with or without it); `@`/`%`/`&` names stay
/// distinct from the scalar of the same spelling.
// Cost: O(m), m = name bytes.
#[inline(always)]
fn slot(name: &str) -> (usize, u64) {
    let canonical = name.strip_prefix('$').unwrap_or(name);
    let mut hasher = rustc_hash::FxHasher::default();
    hasher.write(canonical.as_bytes());
    // The top ten bits of the multiplicative hash are the well mixed ones.
    let index = (hasher.finish() >> 54) as usize;
    (index >> 6, 1u64 << (index & 63))
}

/// Mark `name`, and every variable recorded as an alias of it (a raw
/// parameter bound to it reads through the same chain). Call it before the
/// second storage exists.
// Cost: O(m) when the name's bit is set already, m = name bytes; else O(t)
// more, t = the alias targets recorded so far. At most 1024 calls pay that.
pub fn mark(name: &str) {
    let (word, bit) = slot(name);
    if NAMES[word].load(Ordering::Relaxed) & bit != 0 {
        return;
    }
    NAMES[word].fetch_or(bit, Ordering::SeqCst);
    MARKED.fetch_add(1, Ordering::SeqCst);
    crate::spec_gate::note_change();
    // Every target on this bit, not only `name`: another name that shares the
    // bit returns above when it is marked, so its aliases must be done by then.
    let on_this_bit = |target: &str| slot(target) == (word, bit);
    for alias in crate::sigilless_alias_index::aliases_of_matching(on_this_bit) {
        mark_alias(alias.as_str());
    }
}

/// Mark `var`, which was found to alias a marked name. An attribute's own
/// twigil name (`!x`, the other half of a `has $x` alias) is never read from
/// a slot by its name alone, so it is left out.
// Cost: as `mark`.
fn mark_alias(var: &str) {
    if !var
        .trim_start_matches(['@', '%', '&'])
        .starts_with(['!', '.'])
    {
        mark(var);
    }
}

/// Record that `var` aliases `target`: it reads through `target`'s chain, so
/// it is marked when `target` is. Called after the pair is in the alias index,
/// which [`mark`] reads after setting its bit: one of the two sees the other.
// Cost: O(1) while no name is marked; else as `mark`.
pub fn note_alias(var: &str, target: &str) {
    if possible(target) {
        mark_alias(var);
    }
}

/// Whether any name was ever marked.
// Cost: O(1).
#[inline(always)]
pub fn any() -> bool {
    MARKED.load(Ordering::Relaxed) != 0
}

/// Whether a read of the variable `name` may have to look past its slot.
// Cost: O(1) while no name is marked; O(m) otherwise, m = name bytes.
#[inline(always)]
pub fn possible(name: &str) -> bool {
    if !any() {
        return false;
    }
    let (word, bit) = slot(name);
    NAMES[word].load(Ordering::Relaxed) & bit != 0
}

/// Whether slot `idx` of a chunk whose locals are `locals` is all a read of
/// that variable has to look at.
// Cost: as `possible`; the name is not touched while no name is marked.
#[inline(always)]
pub fn slot_is_whole(locals: &[String], idx: usize) -> bool {
    !any() || locals.get(idx).is_some_and(|name| !possible(name))
}

/// Where the JIT's inline local read asks [`possible`] of a slot whose name is
/// known when the code is compiled: the address of the word of the set holding
/// `name`, and its bit. The word is a static, so the address is stable, and a
/// name marked after the compile sets the bit the emitted code tests.
// Cost: O(m), m = name bytes, once per compiled read.
pub fn probe(name: &str) -> (usize, u64) {
    let (word, bit) = slot(name);
    (std::ptr::addr_of!(NAMES[word]) as usize, bit)
}

/// The bits a fixed list of names occupies, merged per word: built once (a
/// method's local slot names, for its slot frame), so "could any of these be
/// marked?" is a few loads with no hashing.
#[derive(Debug, Default, Clone)]
pub struct NameMask(Box<[(u8, u64)]>);

impl NameMask {
    /// The mask of `names`.
    // Cost: O(n·m), n = names, m = name bytes.
    pub fn of<'a>(names: impl IntoIterator<Item = &'a str>) -> Self {
        let mut words = [0u64; WORDS];
        for name in names {
            let (word, bit) = slot(name);
            words[word] |= bit;
        }
        Self(
            words
                .iter()
                .enumerate()
                .filter(|(_, bits)| **bits != 0)
                .map(|(word, bits)| (word as u8, *bits))
                .collect(),
        )
    }

    /// [`possible`] of each of the names, answered at once.
    // Cost: O(1) while no name is marked; else O(w), w ≤ 16 words.
    #[inline]
    pub fn any_possible(&self) -> bool {
        any()
            && self
                .0
                .iter()
                .any(|&(word, bits)| NAMES[word as usize].load(Ordering::Relaxed) & bits != 0)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::value::Value;

    /// Some name of the shape `{stem}-N` no other test's name shares a bit
    /// with.
    fn clear_name(stem: &str) -> String {
        (0..)
            .map(|n| format!("{stem}-{n}"))
            .find(|name| !possible(name))
            .expect("a clear bit")
    }

    #[test]
    fn a_marked_name_is_possible_with_or_without_its_sigil() {
        mark("local-read-names-a");
        assert!(any());
        assert!(possible("local-read-names-a"));
        assert!(possible("$local-read-names-a"));
        let other = clear_name("local-read-names-other");
        assert!(!NameMask::of([other.as_str()]).any_possible());
        assert!(NameMask::of([other.as_str(), "local-read-names-a"]).any_possible());
    }

    #[test]
    fn an_alias_of_a_marked_name_is_marked_whichever_came_first() {
        let alias = |var: &str, target: &str| {
            crate::sigilless_alias_index::note_alias_entry(
                crate::meta_ns::MetaNs::SigillessAlias.key(crate::symbol::Symbol::intern(var)),
                &Value::str(target.to_string()),
            );
        };
        let target = clear_name("local-read-names-target");
        let before = clear_name("local-read-names-before");
        alias(&before, &target);
        assert!(!possible(&before));
        mark(&target);
        assert!(possible(&before));
        let after = clear_name("local-read-names-after");
        alias(&after, &before);
        assert!(possible(&after));
    }

    #[test]
    fn marking_a_name_marks_the_aliases_of_a_name_that_shares_its_bit() {
        let target = clear_name("local-read-names-shared");
        let alias = clear_name("local-read-names-shared-alias");
        crate::sigilless_alias_index::note_alias_entry(
            crate::meta_ns::MetaNs::SigillessAlias.key(crate::symbol::Symbol::intern(&alias)),
            &Value::str(target.clone()),
        );
        let twin = (0..)
            .map(|n| format!("local-read-names-twin-{n}"))
            .find(|name| slot(name) == slot(&target))
            .expect("a name on the same bit");
        mark(&twin);
        mark(&target);
        assert!(possible(&alias));
    }
}
