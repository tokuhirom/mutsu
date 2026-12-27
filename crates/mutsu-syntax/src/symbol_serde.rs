//! The per-thread symbol tables a compiled-bytecode encode or decode
//! (`precomp_codec`) installs, read by [`Symbol`]'s serde impls (#11756).

use std::cell::RefCell;
use std::sync::{Arc, OnceLock};

use crate::symbol::Symbol;

/// The symbols of one encoded entry, each interned when it is first read: most
/// of a module's names stand in routine bodies that no program that loads it
/// calls, and those stay encoded.
pub struct SymbolTable {
    /// The names, one after the other.
    text: Box<str>,
    /// Per name, where it ends in `text`, and its symbol once read.
    names: Box<[(u32, OnceLock<Symbol>)]>,
}

impl SymbolTable {
    /// The table of the names that lie end to end in `text`, each up to its
    /// entry in `ends`.
    // Cost: O(s), s = names.
    pub fn new(text: String, ends: Vec<u32>) -> Self {
        Self {
            text: text.into_boxed_str(),
            names: ends.into_iter().map(|end| (end, OnceLock::new())).collect(),
        }
    }

    /// The symbol at `idx`; `None` past the end of the table, or for an end
    /// that is no place in the text.
    // Cost: O(1), plus one intern the first time.
    #[inline]
    pub fn get(&self, idx: usize) -> Option<Symbol> {
        let (end, symbol) = self.names.get(idx)?;
        if let Some(known) = symbol.get() {
            return Some(*known);
        }
        let start = match idx.checked_sub(1) {
            Some(before) => self.names[before].0,
            None => 0,
        };
        let name = self.text.get(start as usize..*end as usize)?;
        Some(*symbol.get_or_init(|| Symbol::intern(name)))
    }
}

/// The string table an `precomp_codec::encode` call is building.
#[derive(Default)]
pub struct EncodeTable {
    pub index: rustc_hash::FxHashMap<Symbol, u32>,
    pub strings: Vec<&'static str>,
}

thread_local! {
    pub static ENCODE_TABLE: RefCell<Option<EncodeTable>> = const { RefCell::new(None) };
    /// The symbols of the entry being decoded, for a value that reaches the
    /// codec through a serde impl and so cannot see the decoder's context
    /// (see `precomp_codec::current_decode_symbols`).
    pub static DECODE_SYMBOLS: RefCell<Option<Arc<SymbolTable>>> = const { RefCell::new(None) };
}

/// The table index of `sym` in the entry an `precomp_codec::encode` call is building, or
/// `None` outside one. A `Symbol` that reaches the codec through a serde impl
/// (an AST fragment inside compiled code) serializes as this index instead of
/// its text, the way a natively encoded one does, so decoding it costs a table
/// lookup instead of an intern (see `Symbol`'s serde impls).
// Cost: O(1) amortized (one hash probe into the entry's table).
pub fn serde_symbol_index(sym: Symbol) -> Option<u32> {
    ENCODE_TABLE.with(|t| {
        let mut t = t.borrow_mut();
        let t = t.as_mut()?;
        Some(t.index_of(sym))
    })
}

/// Whether a `precomp_codec::decode` call is running on this thread, so a serde-decoded
/// `Symbol` is a [`serde_symbol_index`] index rather than text.
// Cost: O(1).
pub fn serde_symbols_active() -> bool {
    DECODE_SYMBOLS.with(|s| s.borrow().is_some())
}

/// The symbol at `idx` of the entry a `precomp_codec::decode` call is reading.
// Cost: that of [`SymbolTable::get`].
pub fn serde_symbol_at(idx: u32) -> Option<Symbol> {
    DECODE_SYMBOLS.with(|s| s.borrow().as_ref()?.get(idx as usize))
}

impl EncodeTable {
    /// The index of `sym`, adding it to the table on first use.
    // Cost: O(1) amortized.
    pub fn index_of(&mut self, sym: Symbol) -> u32 {
        let next = self.strings.len() as u32;
        let idx = *self.index.entry(sym).or_insert(next);
        if idx == next {
            self.strings.push(sym.as_str());
        }
        idx
    }
}

/// A symbol encodes as its index in the running entry's [`ENCODE_TABLE`].
impl bincode::Encode for Symbol {
    // Cost: O(1) amortized (one hash probe into the entry's table).
    fn encode<E: bincode::enc::Encoder>(
        &self,
        encoder: &mut E,
    ) -> Result<(), bincode::error::EncodeError> {
        let idx = ENCODE_TABLE.with(|t| {
            let mut t = t.borrow_mut();
            let t = t.as_mut().ok_or(bincode::error::EncodeError::Other(
                "Symbol encoded outside precomp_codec::encode",
            ))?;
            Ok::<u32, bincode::error::EncodeError>(t.index_of(*self))
        })?;
        bincode::Encode::encode(&idx, encoder)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_table_answers_each_name_and_nothing_past_its_end() {
        let table = SymbolTable::new("abcdé".to_string(), vec![1, 1, 3, 6]);
        let names: Vec<_> = (0..4).map(|i| table.get(i).map(|s| s.as_str())).collect();
        assert_eq!(names, [Some("a"), Some(""), Some("bc"), Some("dé")]);
        assert_eq!(table.get(2), Some(Symbol::intern("bc")));
        assert!(table.get(4).is_none());
    }

    #[test]
    fn an_end_that_is_no_place_in_the_text_has_no_symbol() {
        let table = SymbolTable::new("é".to_string(), vec![1, 9, 0]);
        assert!((0..3).all(|i| table.get(i).is_none()));
    }
}
