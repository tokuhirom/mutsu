//! `%h{$k}` for a present key of a plain hash: the read every fast path
//! shares (the interpreter's associative read lane and a cell snapshot's key
//! read, ADR-18637 for hashes, #19975).

use super::{HashData, Value, ValueView};

impl HashData {
    /// The entry `key` selects, when it is PRESENT in a hash with no
    /// object-hash key type and is an ordinary value. The caller passes the
    /// key's text: a `Str` key's own, or the decimal text a plain hash files
    /// an `Int` key under (`vm_decimal_key`).
    ///
    /// A present entry answers itself whatever metadata the hash carries, so
    /// the element type, the `is default(...)` and `hash_autovivify` are all
    /// irrelevant here: every one of them only decides what a MISS answers,
    /// and a miss answers `None`. What does matter is a key type (the lookup
    /// is then `.WHICH`-keyed, not by the literal string) and a `:=`-bound
    /// entry cell or deferred bind token (which resolve to something other
    /// than themselves); each of those answers `None` too, and the caller's
    /// general path decides.
    // Cost: O(1) expected (one hash probe).
    //
    // `inline(always)`: the loop kernels' hash reads and the interpreter's
    // `%h{$k}` lane called this logic inline before it was shared, and a call
    // per read cost bench-hash 0.1% of its instructions.
    #[inline(always)]
    pub(crate) fn plain_key_read(&self, key: &str) -> Option<Value> {
        if self.key_type.is_some() || self.has_typed_keys() {
            return None;
        }
        let entry = self.get(key)?;
        match entry.view() {
            ValueView::ContainerRef(_) | ValueView::HashEntryRef { .. } | ValueView::Nil => None,
            _ => Some(entry.clone()),
        }
    }
}
