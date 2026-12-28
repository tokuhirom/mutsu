//! The constant name of a [`sym!`](crate::sym) site, the constant names a
//! [`sym_in!`](crate::sym_in) site compares with, and
//! [`FewAsks`], the counter that lets a table wait until it pays for itself.
//!
//! A one-line program reaches hundreds of tables and name lists once or twice.
//! Building each at its first use, or interning every name of a list, was a
//! fifth of what such a program executes (#19197). So the first asks search the
//! names as text, and only a site that keeps being asked prepares itself.

use crate::symbol::Symbol;
use std::sync::atomic::{AtomicU8, AtomicU32, Ordering};

/// Counts the first asks of something that is cheap to answer slowly.
pub struct FewAsks(AtomicU8);

impl Default for FewAsks {
    fn default() -> Self {
        Self::new()
    }
}

impl FewAsks {
    /// Searching a few dozen names as text takes about as long as interning
    /// one, so this many searches cost less than preparing a list.
    const FEW: u8 = 32;

    pub const fn new() -> Self {
        FewAsks(AtomicU8::new(0))
    }

    /// Whether this ask is one of the first few. A lost race only lets a
    /// thread have another slow ask.
    // Cost: O(1).
    #[inline]
    pub fn still_few(&self) -> bool {
        let asks = self.0.load(Ordering::Relaxed);
        if asks < Self::FEW {
            self.0.store(asks + 1, Ordering::Relaxed);
        }
        asks < Self::FEW
    }
}

/// The symbol of one constant name, interned at the first ask.
///
/// Not a `OnceLock`: its `get_or_init` takes a closure, so each of about a
/// thousand [`sym!`](crate::sym) sites compiled its own copy of the whole
/// initialization, 3% of the generated code of the `mutsu` crate. Interning
/// the same name twice gives the same symbol, so a race here needs no lock.
pub struct SymbolCell(AtomicU32);

impl Default for SymbolCell {
    fn default() -> Self {
        Self::new()
    }
}

impl SymbolCell {
    pub const fn new() -> Self {
        SymbolCell(AtomicU32::new(0))
    }

    /// The symbol of `name`, which is the same at every call.
    // Cost: O(1); O(n) once to intern, n = bytes of the name.
    #[inline]
    pub fn get(&self, name: &'static str) -> Symbol {
        // The id plus one, or 0 before the first ask.
        match self.0.load(Ordering::Acquire) {
            0 => self.intern(name),
            id => Symbol::from_raw(id - 1),
        }
    }

    // Cost: O(n), n = bytes of the name.
    #[cold]
    #[inline(never)]
    fn intern(&self, name: &str) -> Symbol {
        let sym = Symbol::intern(name);
        self.0.store(sym.raw() + 1, Ordering::Release);
        sym
    }
}

/// A constant set of `N` names. The names are an argument of
/// [`SymbolSet::contains`], not a field: a pointer in a static is one more
/// relocation for the dynamic loader.
pub struct SymbolSet<const N: usize> {
    asks: FewAsks,
    /// The names' symbol ids plus one, once the first is not 0.
    ids: [AtomicU32; N],
}

impl<const N: usize> Default for SymbolSet<N> {
    fn default() -> Self {
        Self::new()
    }
}

impl<const N: usize> SymbolSet<N> {
    pub const fn new() -> Self {
        SymbolSet {
            asks: FewAsks::new(),
            ids: [const { AtomicU32::new(0) }; N],
        }
    }

    /// Whether `sym` is one of the names. `names` is the same at every call:
    /// the `N` names, each followed by a NUL.
    // Cost: O(n), n = names; the first few asks O(l), l = bytes of the names.
    #[inline]
    pub fn contains(&self, sym: Symbol, names: &'static str) -> bool {
        // The first id is stored last: seeing it means seeing them all.
        if self.ids[0].load(Ordering::Acquire) == 0 {
            return contains_cold(names, &self.asks, &self.ids, sym);
        }
        let wanted = sym.raw() + 1;
        self.ids
            .iter()
            .any(|id| id.load(Ordering::Relaxed) == wanted)
    }
}

/// [`SymbolSet::contains`] of a set whose ids are not known yet.
// Cost: O(l), l = bytes of the names; interns them once.
#[cold]
#[inline(never)]
fn contains_cold(names: &str, asks: &FewAsks, ids: &[AtomicU32], sym: Symbol) -> bool {
    if !asks.still_few() {
        let mut pairs = ids.iter().zip(names.split('\0'));
        let first = pairs.next();
        for (id, name) in pairs.chain(first) {
            id.store(Symbol::intern(name).raw() + 1, Ordering::Release);
        }
    }
    let text = sym.as_str();
    names.split_terminator('\0').any(|name| name == text)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_answer_is_the_same_cold_and_warm() {
        const NAMES: &str = "symbol-set-a\0symbol-set-é\0symbol-set-c\0";
        let set: SymbolSet<3> = SymbolSet::new();
        let inside = Symbol::intern("symbol-set-é");
        let outside = Symbol::intern("symbol-set-");
        for _ in 0..usize::from(FewAsks::FEW) / 2 {
            assert!(set.contains(inside, NAMES));
            assert!(!set.contains(outside, NAMES));
        }
        assert!(Symbol::lookup("symbol-set-c").is_none());
        for name in ["symbol-set-a", "symbol-set-é", "symbol-set-c"] {
            assert!(set.contains(Symbol::intern(name), NAMES));
        }
        assert_ne!(set.ids[0].load(Ordering::Relaxed), 0);
        assert!(!set.contains(outside, NAMES));
        assert!(!set.contains(Symbol::intern(""), NAMES));
    }

    #[test]
    fn only_the_first_asks_are_few() {
        let asks = FewAsks::new();
        let few = (0..300).filter(|_| asks.still_few()).count();
        assert_eq!(few, usize::from(FewAsks::FEW));
    }
}
