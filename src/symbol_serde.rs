//! The per-thread symbol tables a compiled-bytecode encode or decode
//! (`precomp_codec`) installs, read by [`Symbol`]'s serde impls (#11756).

use std::cell::RefCell;

use crate::symbol::Symbol;

/// The string table an `precomp_codec::encode` call is building.
#[derive(Default)]
pub(crate) struct EncodeTable {
    pub(crate) index: rustc_hash::FxHashMap<Symbol, u32>,
    pub(crate) strings: Vec<&'static str>,
}

thread_local! {
    pub(crate) static ENCODE_TABLE: RefCell<Option<EncodeTable>> = const { RefCell::new(None) };
    /// The symbols of the entry being decoded, for a value that reaches the
    /// codec through a serde impl and so cannot see the decoder's context
    /// (see `precomp_codec::current_decode_symbols`).
    pub(crate) static DECODE_SYMBOLS: RefCell<Option<std::sync::Arc<[Symbol]>>> = const { RefCell::new(None) };
}

/// The table index of `sym` in the entry an `precomp_codec::encode` call is building, or
/// `None` outside one. A `Symbol` that reaches the codec through a serde impl
/// (an AST fragment inside compiled code) serializes as this index instead of
/// its text, the way a natively encoded one does, so decoding it costs a table
/// lookup instead of an intern (see `Symbol`'s serde impls).
// Cost: O(1) amortized (one hash probe into the entry's table).
pub(crate) fn serde_symbol_index(sym: Symbol) -> Option<u32> {
    ENCODE_TABLE.with(|t| {
        let mut t = t.borrow_mut();
        let t = t.as_mut()?;
        Some(t.index_of(sym))
    })
}

/// Whether a `precomp_codec::decode` call is running on this thread, so a serde-decoded
/// `Symbol` is a [`serde_symbol_index`] index rather than text.
// Cost: O(1).
pub(crate) fn serde_symbols_active() -> bool {
    DECODE_SYMBOLS.with(|s| s.borrow().is_some())
}

/// The symbol at `idx` of the entry a `precomp_codec::decode` call is reading.
// Cost: O(1).
pub(crate) fn serde_symbol_at(idx: u32) -> Option<Symbol> {
    DECODE_SYMBOLS.with(|s| s.borrow().as_ref()?.get(idx as usize).copied())
}

impl EncodeTable {
    /// The index of `sym`, adding it to the table on first use.
    // Cost: O(1) amortized.
    pub(crate) fn index_of(&mut self, sym: Symbol) -> u32 {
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
    fn encode<E: bincode::enc::Encoder>(&self, encoder: &mut E) -> Result<(), bincode::error::EncodeError> {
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
