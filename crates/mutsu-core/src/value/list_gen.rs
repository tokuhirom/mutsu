//! Native list iterators behind the lazy `Seq`s that an Array's
//! `.keys` / `.values` / `.kv` / `.pairs` / `.antipairs` / `.batch` and every list's
//! `.combinations` / `.permutations` return (#9158).
//!
//! This follows Rakudo, where each of these methods is
//! `Seq.new(<iterator class>.new(...))`: the Array views read the array
//! through a live index cursor (`my $v = @a.values; @a.push(4)` shows the
//! pushed element; only `.keys` fixes its count at the call, as Rakudo's
//! count-only iterator over `@a.elems` does), and the combinatorics iterators
//! step a lexicographic index vector over a snapshot of the invocant. So `.head(3)` pulls three
//! elements, and `(^10).permutations.head` builds one permutation, not 10!.
//!
//! Like [`crate::value::StrIterSpec`], a [`ListGen`] needs no interpreter:
//! the `Seq` holding it ([`crate::value::SeqSource::Pure`]) is cut on its
//! first read by whoever reads it, and only a consuming `.head(n)` / `.first`
//! or a subscript on an unread one stops after the prefix.

use crate::value::list_gen_rotor::RotorState;
use crate::value::{ArrayKind, MapGrepItems, Value, ValueView};
use std::sync::Arc;

/// Which positional view of an Array a [`ListGen::Positional`] produces.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PositionalMode {
    /// `.keys`: the index.
    Keys,
    /// `.values`: the element.
    Values,
    /// `.kv`: the index, then the element.
    Kv,
    /// `.pairs`: `index => element`.
    Pairs,
    /// `.antipairs`: `element => index`, with the element decontainerized and
    /// de-itemized (it becomes a key; see `positional_antipairs`).
    Antipairs,
}

/// Cursor state of one lazy list iterator (see the module docs).
#[derive(Debug, Clone)]
pub enum ListGen {
    /// A positional view of a live Array, read one index at a time.
    Positional {
        array: Value,
        mode: PositionalMode,
        /// Hand out each element's own container (promoting the slot in
        /// place) rather than its value — the element-producer contract of a
        /// mutable Array's `.values` / `.pairs` / `.kv`
        /// (`vm_element_producers.rs`, ADR-0036).
        cells: bool,
        /// The next index to read.
        pos: usize,
        /// `.keys` counts the elements there were at the call (Rakudo's
        /// `Array.keys` is a count-only iterator over `self.elems`); the other
        /// views re-read the live length on every pull, and stop here at the
        /// latest (`.head(n)`).
        end: Option<usize>,
        /// `.kv`'s element half, when a pull stopped between an index and
        /// its element.
        pending: Option<Value>,
    },
    /// `.batch(size)` of a live Array: consecutive sub-lists of `size`
    /// elements, the last one possibly shorter.
    Batch {
        array: Value,
        size: usize,
        /// Hand out the elements' own containers, as `Positional::cells`.
        cells: bool,
        /// The index of the next batch's first element.
        pos: usize,
    },
    /// `.rotor(...)`: sub-lists stepped by [`RotorState`] over the source
    /// (a live Array, or a snapshot of any other list).
    Rotor {
        items: MapGrepItems,
        state: RotorState,
        /// Hand out the elements' own containers, as `Positional::cells`.
        cells: bool,
    },
    /// `.flat` of an Array or List: each element flattened in turn by
    /// `flat_val`, the same routine the eager `.flat` uses.
    Flat {
        array: Value,
        /// Whether an element that is itself a list flattens too: a List's
        /// elements do, a real Array's itemized ones do not.
        flatten_children: bool,
        pos: usize,
        /// What the element being flattened produced and nothing has pulled
        /// yet.
        buf: std::collections::VecDeque<Value>,
    },
    /// `.tree` / `.tree(n)` of an Array or List: each element treed to
    /// `depth - 1` levels by `tree_to_depth`, the routine the eager `.tree`
    /// uses.
    Tree {
        array: Value,
        depth: usize,
        pos: usize,
    },
    /// `.combinations(k)` for every `k` in `k..=k_max`, in Rakudo's order:
    /// by size, then lexicographically by index.
    Combinations {
        items: Arc<Vec<Value>>,
        /// The size of the combinations currently produced.
        k: usize,
        k_max: usize,
        /// The index vector of the next combination of size `k`; `None` once
        /// size `k` is exhausted (the next pull moves to `k + 1`).
        next: Option<Vec<usize>>,
    },
    /// A hash's `.keys` / `.values` (`list_gen_mappy.rs`): nothing is copied
    /// until the first pull, which snapshots the hash as it then stands.
    Mappy {
        hash: Value,
        /// `.values` rather than `.keys`.
        values: bool,
        /// The snapshot the first pull took, still to hand out.
        buf: Option<std::vec::IntoIter<Value>>,
    },
    /// `.permutations`, lexicographically by index (Rakudo's order).
    Permutations {
        items: Arc<Vec<Value>>,
        /// The index vector of the next permutation; `None` once exhausted.
        next: Option<Vec<usize>>,
    },
}

impl ListGen {
    /// A live positional view of `array` (which must be an Array value).
    // Cost: O(1).
    pub fn positional(array: Value, mode: PositionalMode, cells: bool) -> Self {
        let end = match (mode, array.view()) {
            (PositionalMode::Keys, ValueView::Array(items, _)) => Some(items.len()),
            _ => None,
        };
        ListGen::Positional {
            array,
            mode,
            cells,
            pos: 0,
            end,
            pending: None,
        }
    }

    /// The Array this walks when it hands out all of its element containers
    /// and nothing has been pulled.
    // Cost: O(1).
    pub(crate) fn unread_cells_of(&self) -> Option<Value> {
        match self {
            ListGen::Positional {
                array,
                mode: PositionalMode::Values,
                cells: true,
                pos: 0,
                end: None,
                pending: None,
            } => Some(array.clone()),
            _ => None,
        }
    }

    /// The elements of the live Array `array` from index `from` up to `to`
    /// (exclusive; `None` for the rest), as containers: `.head(n)`,
    /// `.skip(n)`.
    // Cost: O(1).
    pub fn window(array: Value, from: usize, to: Option<usize>) -> Self {
        ListGen::Positional {
            array,
            mode: PositionalMode::Values,
            cells: true,
            pos: from,
            end: to,
            pending: None,
        }
    }

    /// `.keys` (or `.values`, when `values`) of the hash `hash`.
    // Cost: O(1).
    pub fn mappy(hash: Value, values: bool) -> Self {
        ListGen::Mappy {
            hash,
            values,
            buf: None,
        }
    }

    /// How many elements an unread cursor will yield, when that is known
    /// without pulling: an Array's `.keys` (its count at the call), a hash's
    /// `.keys` / `.values` (the count of the node it holds, which is what the
    /// first read will snapshot; Rakudo's `count-only`), or the permutations
    /// or combinations of a list, which can be too many to make.
    // Cost: O(1); O(n) big-number steps for the permutations or combinations of
    // n elements.
    pub fn known_count(&self) -> Option<Value> {
        let count = match self {
            ListGen::Positional {
                mode: PositionalMode::Keys,
                end: Some(end),
                pos,
                pending: None,
                ..
            } => end.saturating_sub(*pos),
            ListGen::Mappy {
                hash, buf: None, ..
            } => crate::value::list_gen_mappy::mappy_len(hash),
            ListGen::Permutations { items, next } => {
                let unread = next.as_ref()?.iter().copied().eq(0..items.len());
                return unread.then(|| {
                    let count = (1..=items.len()).map(num_bigint::BigInt::from).product();
                    Value::from_bigint(count)
                });
            }
            ListGen::Combinations {
                items,
                k,
                k_max,
                next,
            } => {
                let unread = next.as_ref()?.iter().copied().eq(0..*k);
                return unread.then(|| combination_count(items.len(), *k, *k_max));
            }
            _ => return None,
        };
        Some(Value::int(count as i64))
    }

    /// `.batch(size)` of the live Array `array` (`size >= 1`).
    // Cost: O(1).
    pub fn batch(array: Value, size: usize, cells: bool) -> Self {
        ListGen::Batch {
            array,
            cells,
            size: size.max(1),
            pos: 0,
        }
    }

    /// `.rotor` over `items` with the parsed `state`, which must not be able
    /// to underflow ([`RotorState::can_underflow`]): a pure iterator cannot
    /// throw.
    // Cost: O(1).
    pub fn rotor(items: MapGrepItems, state: RotorState, cells: bool) -> Self {
        ListGen::Rotor {
            items,
            state,
            cells,
        }
    }

    /// `.flat` of the Array or List `array`.
    // Cost: O(1).
    pub fn flat(array: Value, flatten_children: bool) -> Self {
        ListGen::Flat {
            array,
            flatten_children,
            pos: 0,
            buf: std::collections::VecDeque::new(),
        }
    }

    /// The elements of `.tree(depth)` of the Array or List `array` (`depth >=
    /// 1`; the caller itemizes the Seq, as `.tree` returns `$(...)`).
    // Cost: O(1).
    pub fn tree(array: Value, depth: usize) -> Self {
        ListGen::Tree {
            array,
            depth,
            pos: 0,
        }
    }

    /// Every combination of `items` whose size lies in `k_min..=k_max`
    /// (clamped to `0..=items.len()`).
    // Cost: O(1) beyond the `items` snapshot the caller built.
    pub fn combinations(items: Vec<Value>, k_min: i64, k_max: i64) -> Self {
        let n = items.len() as i64;
        let lo = k_min.max(0);
        let hi = k_max.min(n);
        let (k, k_max, next) = if lo > hi {
            (1, 0, None)
        } else {
            let k = lo as usize;
            (k, hi as usize, Some((0..k).collect()))
        };
        ListGen::Combinations {
            items: Arc::new(items),
            k,
            k_max,
            next,
        }
    }

    /// Every permutation of `items`.
    // Cost: O(e), e = elements of `items` (the first index vector).
    pub fn permutations(items: Vec<Value>) -> Self {
        let next = Some((0..items.len()).collect());
        ListGen::Permutations {
            items: Arc::new(items),
            next,
        }
    }

    /// Whether every element this iterator yields is defined (an `Int`, a
    /// `Pair` or a sub-list) — false for the views that hand out elements.
    // Cost: O(1).
    pub fn never_nilish(&self) -> bool {
        !matches!(
            self,
            ListGen::Positional {
                mode: PositionalMode::Values | PositionalMode::Kv,
                ..
            } | ListGen::Flat { .. }
        )
    }

    /// Rakudo's `pull-one`: the next element, or `None` at the end.
    // Cost: O(1) for a positional view; O(n) for a batch or rotor sub-list of n
    // elements; O(t) for the element `.flat` / `.tree` walks, t = nodes under
    // it; O(k) for a combination of size k;
    // O(e) for a permutation, e = elements (amortized O(1) index steps, plus
    // building the e-element result); O(h) for a hash view's first pull, h =
    // entries (the snapshot), O(1) after.
    pub fn pull_one(&mut self) -> Option<Value> {
        // A view over a live Array reads a node another thread may be
        // restructuring, so each pull holds the node's stripe (ADR-0068 §20).
        // No arm below runs user code.
        let _read = match self {
            // What `.flat` descends into takes the stripe of its own, and a
            // thread holds one at a time. An immutable List needs none.
            ListGen::Flat { array, .. }
                if matches!(array.view(), ValueView::Array(_, ArrayKind::List)) =>
            {
                None
            }
            ListGen::Positional { array, .. }
            | ListGen::Batch { array, .. }
            | ListGen::Flat { array, .. }
            | ListGen::Tree { array, .. }
            | ListGen::Mappy {
                hash: array,
                buf: None,
                ..
            } => crate::value::container_lock::ContainerStructGuard::acquire_for(None, array),
            _ => None,
        };
        match self {
            ListGen::Positional {
                array,
                mode,
                cells,
                pos,
                end,
                pending,
            } => {
                if let Some(v) = pending.take() {
                    return Some(v);
                }
                let len = match (*end, array.view()) {
                    (Some(end), _) if *mode == PositionalMode::Keys => end,
                    (Some(end), ValueView::Array(items, _)) => end.min(items.len()),
                    (Some(_), _) => 0,
                    (None, ValueView::Array(items, _)) => items.len(),
                    (None, _) => 0,
                };
                if *pos >= len {
                    return None;
                }
                let i = *pos;
                *pos += 1;
                let key = Value::int(i as i64);
                if *mode == PositionalMode::Keys {
                    return Some(key);
                }
                let element = if *cells {
                    array
                        .array_slot_ref(i, true)
                        .unwrap_or_else(|| positional_item(array, i))
                } else {
                    positional_item(array, i)
                };
                Some(match mode {
                    PositionalMode::Keys => unreachable!("handled above"),
                    PositionalMode::Values if *cells => element,
                    // An immutable List hands out the slot as stored (a List
                    // built from variables keeps their containers, so a loop
                    // over `.values` aliases them); nothing is promoted.
                    PositionalMode::Values
                        if matches!(
                            array.view(),
                            ValueView::Array(_, ArrayKind::List | ArrayKind::ItemList)
                        ) =>
                    {
                        element
                    }
                    PositionalMode::Values => element.deref_container(),
                    PositionalMode::Kv => {
                        *pending = Some(element);
                        key
                    }
                    PositionalMode::Pairs => Value::value_pair(key, element),
                    PositionalMode::Antipairs => positional_antipair(&element, i),
                })
            }
            ListGen::Batch {
                array,
                size,
                cells,
                pos,
            } => {
                let ValueView::Array(items, _) = array.view() else {
                    return None;
                };
                if *pos >= items.len() {
                    return None;
                }
                let end = (*pos + *size).min(items.len());
                let mut chunk = items[*pos..end].to_vec();
                if *cells {
                    chunk_cells(array, *pos..end, &mut chunk);
                }
                *pos = end;
                Some(Value::array(chunk))
            }
            // `can_underflow` was ruled out at construction, so `step` cannot
            // fail here.
            ListGen::Rotor {
                items,
                state,
                cells,
            } => {
                let chunk = items.with_items(|items| state.step(items)).ok().flatten()?;
                match (&*items, chunk.view()) {
                    (MapGrepItems::Live(array), ValueView::Array(values, _)) if *cells => {
                        let mut chunk = values.to_vec();
                        chunk_cells(array, state.last_indices().iter().copied(), &mut chunk);
                        Some(Value::array(chunk))
                    }
                    _ => Some(chunk),
                }
            }
            ListGen::Flat {
                array,
                flatten_children,
                pos,
                buf,
            } => loop {
                if let Some(v) = buf.pop_front() {
                    return Some(v);
                }
                let item = match array.view() {
                    ValueView::Array(items, ArrayKind::Array) => {
                        if *pos >= items.len() {
                            return None;
                        }
                        array.array_slot_ref(*pos, true)?
                    }
                    _ => positional_get(array, *pos)?,
                };
                *pos += 1;
                let mut out = Vec::new();
                crate::value::flat::flat_val(&item, &mut out, *flatten_children);
                buf.extend(out);
            },
            ListGen::Tree { array, depth, pos } => {
                let item = positional_get(array, *pos)?;
                *pos += 1;
                // Array elements are Scalar containers; `.tree` maps their
                // values. Immutable List elements keep explicit itemization.
                let item = match array.view() {
                    ValueView::Array(_, kind) if kind.is_real_array() => item.deitemize_element(),
                    _ => item,
                };
                Some(crate::value::flat::tree_to_depth(&item, *depth - 1))
            }
            ListGen::Combinations {
                items,
                k,
                k_max,
                next,
            } => loop {
                if *k > *k_max {
                    return None;
                }
                let Some(idx) = next.as_mut() else {
                    *k += 1;
                    if *k <= *k_max {
                        *next = Some((0..*k).collect());
                    }
                    continue;
                };
                let n = items.len();
                let combo = Value::array(idx.iter().map(|&i| items[i].clone()).collect());
                if !advance_combination(idx, n) {
                    *next = None;
                }
                return Some(combo);
            },
            ListGen::Mappy {
                hash, values, buf, ..
            } => buf
                .get_or_insert_with(|| {
                    crate::value::list_gen_mappy::mappy_snapshot(hash, *values).into_iter()
                })
                .next(),
            ListGen::Permutations { items, next } => {
                let idx = next.as_mut()?;
                let perm = Value::array(idx.iter().map(|&i| items[i].clone()).collect());
                if !advance_permutation(idx) {
                    *next = None;
                }
                Some(perm)
            }
        }
    }

    /// Append up to `n` more elements to `out` (Rakudo's `push-exactly`;
    /// `usize::MAX` is `push-all`).
    // Cost: `n` times `pull_one`'s cost.
    pub fn push_up_to(&mut self, out: &mut Vec<Value>, n: usize) {
        for _ in 0..n {
            match self.pull_one() {
                Some(v) => out.push(v),
                None => return,
            }
        }
    }

    /// Every `Value` edge this cursor retains, for the collector.
    // Cost: O(e), e = elements of a combinatorics snapshot; O(1) otherwise.
    pub fn trace_edges(&self, visit: &mut dyn FnMut(&crate::gc::ErasedGc)) {
        match self {
            ListGen::Batch { array, .. } | ListGen::Tree { array, .. } => array.gc_trace(visit),
            ListGen::Flat { array, buf, .. } => {
                array.gc_trace(visit);
                for v in buf {
                    v.gc_trace(visit);
                }
            }
            ListGen::Rotor { items, .. } => items.trace_edges(visit),
            ListGen::Positional { array, pending, .. } => {
                array.gc_trace(visit);
                if let Some(v) = pending {
                    v.gc_trace(visit);
                }
            }
            ListGen::Combinations { items, .. } | ListGen::Permutations { items, .. } => {
                for v in items.iter() {
                    v.gc_trace(visit);
                }
            }
            ListGen::Mappy { hash, buf, .. } => {
                hash.gc_trace(visit);
                for v in buf.iter().flat_map(|b| b.as_slice()) {
                    v.gc_trace(visit);
                }
            }
        }
    }
}

/// `.antipairs`' pair for element `value` at index `idx`.
///
/// ADR-0040: `.antipairs` is `self.pairs.map: *.antipair`, and
/// `Pair.antipair` READS `$!value` to build the new key -- an attribute read
/// decontainerizes. So an element that is itemized because it is a real
/// `Array`/`Hash` element (slices 1-2) becomes a BARE key here, while
/// `.pairs` keeps it itemized as the pair's value. Measured:
/// `my @c; @c[0]=[1,2]; @c.antipairs.raku` is `([1, 2] => 0,).Seq` but
/// `@c.pairs.raku` is `(0 => $[1, 2],).Seq`. `deref_container` first: an
/// element promoted to its own `Scalar` container (ADR-0036 slice 3 hands
/// these out from `.pairs`) must be seen through before the de-itemization
/// can apply.
// Cost: O(1).
pub fn positional_antipair(value: &Value, idx: usize) -> Value {
    Value::value_pair(
        value.deref_container().deitemize_element(),
        Value::int(idx as i64),
    )
}

/// Element `i` of the live Array `array`, or `None` past its end.
// Cost: O(1).
fn positional_get(array: &Value, i: usize) -> Option<Value> {
    match array.view() {
        ValueView::Array(items, _) => items.get(i).cloned(),
        _ => None,
    }
}

/// Element `i` of the Array `array`, as the eager `.values` / `.pairs` read it.
// Cost: O(1).
fn positional_item(array: &Value, i: usize) -> Value {
    match array.view() {
        ValueView::Array(items, _) => items.get(i).cloned().unwrap_or(Value::NIL),
        _ => Value::NIL,
    }
}

/// Replace each of `chunk`, the elements of `array` at `indices`, by its own
/// container, promoting the slot in place.
// Cost: O(c), c = elements of the chunk.
fn chunk_cells(array: &Value, indices: impl Iterator<Item = usize>, chunk: &mut [Value]) {
    for (index, item) in indices.zip(chunk.iter_mut()) {
        if let Some(cell) = array.array_slot_ref(index, true) {
            *item = cell;
        }
    }
}

/// How many combinations of `k_min..=k_max` of `n` elements there are.
// Cost: O(k_max) big-number steps.
fn combination_count(n: usize, k_min: usize, k_max: usize) -> Value {
    let mut of_size = num_bigint::BigInt::from(1);
    let mut total = num_bigint::BigInt::from(0);
    for k in 0..=k_max {
        if k >= k_min {
            total += &of_size;
        }
        of_size = of_size * n.saturating_sub(k) / (k + 1);
    }
    Value::from_bigint(total)
}

/// Step `idx` (a strictly increasing size-k index vector over `n` elements) to
/// the next combination in lexicographic order. `false` when it was the last.
// Cost: O(k), k = `idx.len()`.
fn advance_combination(idx: &mut [usize], n: usize) -> bool {
    let k = idx.len();
    let mut i = k;
    while i > 0 {
        i -= 1;
        if idx[i] != i + n - k {
            idx[i] += 1;
            for j in (i + 1)..k {
                idx[j] = idx[j - 1] + 1;
            }
            return true;
        }
    }
    false
}

/// Step `idx` to the next permutation in lexicographic order (Narayana
/// Pandita's algorithm). `false` when it was the last.
// Cost: O(e), e = `idx.len()`; amortized O(1) over a full enumeration.
fn advance_permutation(idx: &mut [usize]) -> bool {
    let n = idx.len();
    if n < 2 {
        return false;
    }
    let mut i = n - 1;
    while i > 0 && idx[i - 1] >= idx[i] {
        i -= 1;
    }
    if i == 0 {
        return false;
    }
    let mut j = n - 1;
    while idx[j] <= idx[i - 1] {
        j -= 1;
    }
    idx.swap(i - 1, j);
    idx[i..].reverse();
    true
}

#[cfg(test)]
mod tests {
    use super::*;

    fn ints(it: &mut ListGen) -> Vec<Vec<i64>> {
        let mut out = Vec::new();
        it.push_up_to(&mut out, usize::MAX);
        out.iter()
            .map(|v| match v.view() {
                ValueView::Array(items, _) => items
                    .iter()
                    .map(|x| match x.view() {
                        ValueView::Int(i) => i,
                        _ => panic!("not an Int"),
                    })
                    .collect(),
                _ => panic!("not an Array"),
            })
            .collect()
    }

    fn items(n: i64) -> Vec<Value> {
        (0..n).map(Value::int).collect()
    }

    #[test]
    fn combinations_in_rakudo_order() {
        let mut it = ListGen::combinations(items(4), 2, 2);
        assert_eq!(
            ints(&mut it),
            vec![
                vec![0, 1],
                vec![0, 2],
                vec![0, 3],
                vec![1, 2],
                vec![1, 3],
                vec![2, 3]
            ]
        );
    }

    #[test]
    fn combinations_range_and_edges() {
        let mut it = ListGen::combinations(items(2), 0, 5);
        assert_eq!(
            ints(&mut it),
            vec![Vec::<i64>::new(), vec![0], vec![1], vec![0, 1]]
        );
        assert!(ints(&mut ListGen::combinations(items(2), 3, 3)).is_empty());
        assert_eq!(
            ints(&mut ListGen::combinations(items(0), 0, 0)),
            vec![Vec::<i64>::new()]
        );
    }

    #[test]
    fn permutations_in_rakudo_order() {
        let mut it = ListGen::permutations(items(3));
        assert_eq!(
            ints(&mut it),
            vec![
                vec![0, 1, 2],
                vec![0, 2, 1],
                vec![1, 0, 2],
                vec![1, 2, 0],
                vec![2, 0, 1],
                vec![2, 1, 0]
            ]
        );
        assert_eq!(
            ints(&mut ListGen::permutations(items(0))),
            vec![Vec::<i64>::new()]
        );
    }
}
