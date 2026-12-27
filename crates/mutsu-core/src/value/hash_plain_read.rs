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
    /// is then `.WHICH`-keyed, not by the literal string) and a deferred bind
    /// token (which resolves to something other than itself); each of those
    /// answers `None` too, and the caller's
    /// general path decides.
    // Cost: O(1) expected (one hash probe).
    //
    // `inline(always)`: the loop kernels' hash reads and the interpreter's
    // `%h{$k}` lane called this logic inline before it was shared, and a call
    // per read cost bench-hash 0.1% of its instructions.
    #[inline(always)]
    pub fn plain_key_read(&self, key: &str) -> Option<Value> {
        if self.key_type.is_some() || self.has_typed_keys() {
            return None;
        }
        let entry = self.get(key)?;
        match entry.view() {
            // An entry in a cell reads as the value in it, as the positional
            // twin (`plain_positional_read`) answers it.
            ValueView::ContainerRef(_) => plain_cell_value(entry),
            ValueView::HashEntryRef { .. } | ValueView::Nil => None,
            _ => Some(entry.clone()),
        }
    }
}

/// The value in the cell `entry`, unless the general path still has to fetch
/// or resolve it.
// Cost: O(1), one cell read.
#[inline(never)]
fn plain_cell_value(entry: &Value) -> Option<Value> {
    let value = entry.deref_container();
    (!value.is_proxy_value()
        && !value.is_container_ref()
        && !value.is_lazy_thunk_value()
        && !matches!(
            value.view(),
            ValueView::Nil | ValueView::HashEntryRef { .. }
        ))
    .then_some(value)
}
