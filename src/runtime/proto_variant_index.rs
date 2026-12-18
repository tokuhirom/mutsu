//! The `:sym<…>` proto variants of every `token_defs` prefix, indexed once
//! per token-definition generation (#17640).
//!
//! [`crate::runtime::type_state::TypeState::proto_variant_keys_sorted`] answers "which registered keys
//! spell a proto variant of `prefix`" once per `<subrule>` resolution. It used
//! to scan the whole key set for each distinct prefix it was asked about: a
//! grammar's first parse asks about one prefix per rule per scope of its MRO,
//! so a large grammar (CSS::Module's CSS3, thousands of token keys) paid
//! O(prefixes × keys), ~170M instructions of a ~1.1G first parse. The index
//! is built in one pass over the keys instead: every split point of a key
//! that leaves a proto-variant suffix files the key under the text before it,
//! which is exactly the set the per-prefix scan selected.

use crate::symbol::Symbol;
use std::sync::Arc;

/// prefix -> its proto-variant keys, sorted (see
/// [`crate::runtime::type_state::TypeState::proto_variant_keys_sorted`]).
type VariantIndex = rustc_hash::FxHashMap<&'static str, Arc<Vec<Symbol>>>;


/// The index together with what an incremental update needs: every bucket
/// with its keys' declaration orders, and the order every key was filed with.
struct IndexState {
    generation: u64,
    index: Arc<VariantIndex>,
    buckets: rustc_hash::FxHashMap<&'static str, Vec<(u64, Symbol)>>,
    filed: rustc_hash::FxHashMap<Symbol, u64>,
}

thread_local! {
    /// The index and the `TOKEN_DEFS_GEN` it was built under. Anything that
    /// (re)defines, restores or wholesale-replaces `token_defs` bumps the
    /// generation, the same invalidation discipline as `REGEX_PARSE_CACHE`.
    /// A new generation updates the index by the keys that were added,
    /// changed or removed since (a grammar or a mixin type being composed adds
    /// a few hundred keys to thousands).
    static PROTO_VARIANT_INDEX: std::cell::RefCell<Option<IndexState>> =
        const { std::cell::RefCell::new(None) };
}

/// What the index needs to know about one key's definitions: its
/// declaration order, the earliest of its definitions'. A key's text decides
/// the buckets it is filed under and its order its place there, so a key
/// whose order is unchanged needs no refiling.
trait KeyDefs {
    fn order(&self) -> u64;
}

impl KeyDefs for Vec<Arc<crate::ast::FunctionDef>> {
    // Cost: O(d), d = the key's definitions.
    fn order(&self) -> u64 {
        self.iter().map(|d| d.decl_order).min().unwrap_or(u64::MAX)
    }
}

type Buckets = rustc_hash::FxHashMap<&'static str, Vec<(u64, Symbol)>>;
type Defs<V, S> = std::collections::HashMap<Symbol, V, S>;

/// The bucket order: declaration order, then the key's text, a total order
/// over distinct keys, as `token_key_decl_order_sym` gave.
// Cost: O(1) for distinct orders, O(l) for a tie, l = key length.
fn variant_order(a: &(u64, Symbol), b: &(u64, Symbol)) -> std::cmp::Ordering {
    a.0.cmp(&b.0).then_with(|| a.1.as_str().cmp(b.1.as_str()))
}

/// File `key` under every prefix whose remainder spells a proto variant, in
/// its sorted place, noting each prefix touched.
// Cost: O(c * (log v + v)), c = colons in the key, v = keys in a bucket (the
// insertion shifts the rest of the bucket).
fn file_key(buckets: &mut Buckets, touched: &mut Vec<&'static str>, key: Symbol, order: u64) {
    let text = key.as_str();
    for (i, _) in text.match_indices(':') {
        if is_proto_variant_suffix(&text[i..]) {
            let prefix = &text[..i];
            let keys = buckets.entry(prefix).or_default();
            let entry = (order, key);
            let at = keys
                .binary_search_by(|probe| variant_order(probe, &entry))
                .unwrap_or_else(|at| at);
            keys.insert(at, entry);
            touched.push(prefix);
        }
    }
}

/// Take `key` out of every bucket it was filed under, noting each prefix
/// touched.
// Cost: O(c * v), c = colons in the key, v = keys in a bucket it is in.
fn unfile_key(buckets: &mut Buckets, touched: &mut Vec<&'static str>, key: Symbol) {
    let text = key.as_str();
    for (i, _) in text.match_indices(':') {
        if is_proto_variant_suffix(&text[i..]) {
            let prefix = &text[..i];
            if let Some(keys) = buckets.get_mut(prefix) {
                keys.retain(|(_, filed)| *filed != key);
                touched.push(prefix);
            }
        }
    }
}

/// The published variant list of one (sorted) bucket.
// Cost: O(v), v = the bucket's keys.
fn variants_of(keys: &[(u64, Symbol)]) -> Arc<Vec<Symbol>> {
    Arc::new(keys.iter().map(|(_, key)| *key).collect())
}

/// True when `rest` (the portion of a `token_defs` key AFTER the proto's
/// fully-qualified name) begins a proto-regex variant adverb. Three spellings
/// register a candidate under the proto:
///
/// | spelling | binds `<sym>`? |
/// | --- | --- |
/// | `:sym<int>` / `:sym«int»` | yes |
/// | `:<int>` / `:«int»` (shorthand) | no |
/// | `:int` (bare identifier adverb) | no |
///
/// A resolver that recognized only `:sym<` dropped every `token element:<int>
/// {...}` candidate (YAMLish's `Schema::JSON`); one that additionally missed
/// the bare form dropped every `token gap:spacer {...}` candidate
/// (`Config::TOML`'s grammar, which names all of its alternatives that way).
///
/// `::` is a package separator, never an adverb, so it must not count.
// Cost: O(1).
pub(crate) fn is_proto_variant_suffix(rest: &str) -> bool {
    let Some(after) = rest.strip_prefix(':') else {
        return false;
    };
    after.starts_with('<')
        || after.starts_with('\u{ab}')
        || after.starts_with(|c: char| c.is_alphabetic() || c == '_')
}



impl crate::runtime::type_state::TypeState {
    /// Every `token_defs` key that spells a `:sym<…>` proto variant of
    /// `prefix`, sorted by declaration order (Rakudo's LTM tie-break) and
    /// falling back to alphabetical order for keys that share a declaration
    /// order or are unregistered, so the result stays deterministic.
    ///
    /// The key symbols come back as symbols, so no call site re-interns them.
    // Cost: O(1) amortized: a hash probe of the per-generation index; the
    // index is rebuilt once per generation in O(k * c + v log v), k = token
    // keys, c = colons per key, v = the largest variant list.
    pub(crate) fn proto_variant_keys_sorted(&self, prefix: &str) -> Arc<Vec<Symbol>> {
        static EMPTY: std::sync::OnceLock<Arc<Vec<Symbol>>> = std::sync::OnceLock::new();
        let index = self.proto_variant_index();
        index
            .get(prefix)
            .cloned()
            .unwrap_or_else(|| Arc::clone(EMPTY.get_or_init(|| Arc::new(Vec::new()))))
    }

    /// The index for the current generation, built on first use.
    // Cost: as `proto_variant_keys_sorted`; a later generation costs O(k)
    // hash probes plus the filing of the keys that changed.
    fn proto_variant_index(&self) -> Arc<VariantIndex> {
        let generation =
            crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed);
        PROTO_VARIANT_INDEX.with(|cell| {
            let mut state = cell.borrow_mut();
            if let Some(state) = state.as_ref().filter(|st| st.generation == generation) {
                return Arc::clone(&state.index);
            }
            let routines = self.routines();
            let mut next = match state.take() {
                Some(previous) => extend_proto_variant_index(previous, &*routines.token_defs),
                None => build_proto_variant_index(&*routines.token_defs),
            };
            drop(routines);
            next.generation = generation;
            let index = Arc::clone(&next.index);
            *state = Some(next);
            index
        })
    }
}

/// `previous` brought up to `token_defs`: keys it has not filed are
/// filed, and keys that changed or went away are taken out (and filed
/// again when they changed).
// Cost: O(k) hash probes and order reads, k = token keys, plus O(c) per
// changed key and the re-sort of each bucket a changed key lands in.
fn extend_proto_variant_index<V: KeyDefs, S: std::hash::BuildHasher>(
    mut previous: IndexState,
    token_defs: &Defs<V, S>,
) -> IndexState {
    let mut added = Vec::new();
    let mut stale = Vec::new();
    let mut kept = 0usize;
    for (&key, defs) in token_defs.iter() {
        let order = defs.order();
        match previous.filed.get(&key) {
            Some(&filed) if filed == order => kept += 1,
            Some(_) => {
                stale.push(key);
                added.push((key, order));
            }
            None => added.push((key, order)),
        }
    }
    if kept + stale.len() != previous.filed.len() {
        stale.extend(
            previous
                .filed
                .keys()
                .copied()
                .filter(|key| !token_defs.contains_key(key)),
        );
    }
    let mut touched = Vec::new();
    for key in stale {
        previous.filed.remove(&key);
        unfile_key(&mut previous.buckets, &mut touched, key);
    }
    for (key, order) in added {
        file_key(&mut previous.buckets, &mut touched, key, order);
        previous.filed.insert(key, order);
    }
    if !touched.is_empty() {
        touched.sort_unstable();
        touched.dedup();
        let index = Arc::make_mut(&mut previous.index);
        for prefix in touched {
            match previous.buckets.get(prefix) {
                Some(keys) if !keys.is_empty() => {
                    index.insert(prefix, variants_of(keys));
                }
                _ => {
                    previous.buckets.remove(prefix);
                    index.remove(prefix);
                }
            }
        }
    }
    previous
}

// Cost: O(k * c + v log v), see `proto_variant_keys_sorted`.
fn build_proto_variant_index<V: KeyDefs, S: std::hash::BuildHasher>(
    token_defs: &Defs<V, S>,
) -> IndexState {
    // Each key carries its declaration order, read once from the defs in
    // hand: the sort then compares plain pairs instead of looking both
    // keys up in `token_defs` per comparison
    // (`token_key_decl_order_sym`), which made a rebuild over a large
    // grammar set cost tens of millions of instructions.
    // Filed unsorted and sorted once per bucket: inserting each key in
    // place would shift a large bucket once per key.
    let mut buckets: Buckets = rustc_hash::FxHashMap::default();
    let mut filed = rustc_hash::FxHashMap::default();
    for (&key, defs) in token_defs.iter() {
        let order = defs.order();
        let text = key.as_str();
        for (i, _) in text.match_indices(':') {
            if is_proto_variant_suffix(&text[i..]) {
                buckets.entry(&text[..i]).or_default().push((order, key));
            }
        }
        filed.insert(key, order);
    }
    let index = buckets
        .iter_mut()
        .map(|(&prefix, keys)| {
            keys.sort_unstable_by(variant_order);
            (prefix, variants_of(keys))
        })
        .collect();
    IndexState {
        generation: 0,
        index: Arc::new(index),
        buckets,
        filed,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A stand-in for a key's definitions: its declaration order.
    #[derive(Clone, Copy)]
    struct Def(u64);

    impl KeyDefs for Def {
        fn order(&self) -> u64 {
            self.0
        }
    }

    fn index_of(state: &IndexState) -> Vec<(&'static str, Vec<&'static str>)> {
        let mut out: Vec<_> = state
            .index
            .iter()
            .map(|(p, v)| (*p, v.iter().map(|k| k.as_str()).collect()))
            .collect();
        out.sort();
        out
    }

    /// Updating the index generation by generation (adds, redefinitions that
    /// change the declaration order, removals) gives the index a rebuild
    /// from scratch gives.
    #[test]
    fn incremental_update_matches_rebuild() {
        let names = [
            "G::num:sym<d>",
            "G::num:sym<w>",
            "G::num:x",
            "G::num:<y>",
            "G+{R}::num:sym<d>",
            "G+{R}::num:sym<w>",
            "G+{R}::val:sym<a:b>",
            "H::val:sym<::>",
            "G::TOP",
            "G::num",
        ];
        let keys: Vec<Symbol> = names.iter().map(|n| Symbol::intern(n)).collect();
        let mut defs: std::collections::HashMap<Symbol, Def> = std::collections::HashMap::new();
        let mut state = build_proto_variant_index(&defs);
        // A fixed pseudo-random walk over add / redefine / remove.
        let mut seed: u64 = 0x2545_f491_4f6c_dd1d;
        for step in 0..400u64 {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            let key = keys[(seed % keys.len() as u64) as usize];
            match (seed >> 8) % 3 {
                0 => {
                    defs.remove(&key);
                }
                _ => {
                    defs.insert(key, Def((seed >> 16) % 5 + step % 3));
                }
            }
            if step % 3 == 0 {
                state = extend_proto_variant_index(state, &defs);
                assert_eq!(
                    index_of(&state),
                    index_of(&build_proto_variant_index(&defs)),
                    "step {step}"
                );
            }
        }
    }

    #[test]
    fn proto_variant_suffixes() {
        assert!(is_proto_variant_suffix(":sym<a>"));
        assert!(is_proto_variant_suffix(":sym\u{ab}a\u{bb}"));
        assert!(is_proto_variant_suffix(":foo"));
        assert!(!is_proto_variant_suffix("::foo"));
        assert!(!is_proto_variant_suffix("sym<a>"));
    }
}
