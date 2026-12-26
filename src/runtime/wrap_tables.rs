//! The routine `.wrap` tables of the `dispatch` subsystem (ADR-10779,
//! ADR-20889 W1): which routine cells hold a wrap chain, the routines reached
//! by name only, the multi families' cells, and the static prototypes a
//! parse-time `BEGIN` left.

use crate::value::{FunctionDefHostExt};
use crate::compiled_lazy::RoutineBodySlot;
use super::*;
/// A process-wide filter over the names [`WrapTables::wrapped_names`] and
/// [`WrapTables::wrapped_family_names`] hold, for every interpreter: two bits
/// per name, from the text after its last `:`, set when a name is added and
/// never cleared. A by-name call whose bits are not both set reaches neither
/// table, so the wrap probe answers it without the tables' lock or interning
/// the name (#22667).
static WRAP_PROBE_NAME_FILTER: [std::sync::atomic::AtomicU64; 16] =
    [const { std::sync::atomic::AtomicU64::new(0) }; 16];

/// The last eight bytes of `name` as a word, the last byte highest, with
/// every byte from the last `:` down cleared. A `::` short name is a suffix
/// of its qualified name right after a `:`, so the two share this word,
/// which is what lets the filter take either.
// Cost: O(1).
fn colon_tail_word(name: &str) -> u64 {
    const COLONS: u64 = 0x3A3A_3A3A_3A3A_3A3A;
    const LOW7: u64 = 0x7F7F_7F7F_7F7F_7F7F;
    let bytes = name.as_bytes();
    let word = match bytes.len().checked_sub(8).and_then(|at| bytes.get(at..)) {
        Some(last8) => last8.try_into().map_or(0, u64::from_le_bytes),
        None => bytes.iter().fold(0u64, |word, &byte| word >> 8 | (byte as u64) << 56),
    };
    // The high bit of each byte that is `:` (exact: no carries cross bytes).
    let diff = word ^ COLONS;
    let colons = !((diff & LOW7).wrapping_add(LOW7) | diff | LOW7);
    if colons == 0 {
        return word;
    }
    let keep_from = 64 - colons.leading_zeros();
    if keep_from >= 64 { 0 } else { word & (u64::MAX << keep_from) }
}

/// The two filter bits of `name`: (word, mask) pairs. Names that end in the
/// same eight bytes only share bits, which a filter allows.
// Cost: O(1).
fn wrap_probe_name_bits(name: &str) -> [(usize, u64); 2] {
    // Both halves of the product: a one or two byte name fills only the top
    // of the word, and the low half alone would keep little of it.
    let product = u128::from(colon_tail_word(name)) * 0x9E37_79B9_7F4A_7C15_u128;
    let hash = (product >> 64) as u64 ^ product as u64;
    let bit = |h: u64| ((h >> 58) as usize & 15, 1u64 << (h >> 52 & 63));
    [bit(hash), bit(hash << 12)]
}

/// Record that the wrap tables now hold `name` (a full or short name).
// Cost: O(|name|).
pub(crate) fn note_wrap_probe_name(name: &str) {
    for (word, mask) in wrap_probe_name_bits(name) {
        if let Some(cell) = WRAP_PROBE_NAME_FILTER.get(word) {
            cell.fetch_or(mask, std::sync::atomic::Ordering::Relaxed);
        }
    }
}

/// Whether a routine compiled code runs without a call was ever wrapped: an
/// operator, or [`INLINED_CORE_ROUTINES`]. A compiled `$a + $b` names no
/// routine whose cell it could ask, so a wrap of one turns the compiled
/// bodies off (ADR-23783 D1's exception); a wrap of any other routine does
/// not touch them.
// Process flag: a compiled `$a + $b` names no routine whose cell it could ask.
static INLINED_ROUTINE_REWRAPPED: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// The core routines, operators aside, that a kernel computes in place
/// (`KOp::MaxMin`).
const INLINED_CORE_ROUTINES: [&str; 2] = ["max", "min"];

/// Whether a wrapper may stand on an operator or another routine compiled
/// bodies compute in place.
// Cost: O(1), one relaxed load.
#[inline]
pub(crate) fn inlined_routine_rewrapped() -> bool {
    INLINED_ROUTINE_REWRAPPED.load(std::sync::atomic::Ordering::Relaxed)
}

/// Whether the short routine name `name` is one compiled bodies compute in
/// place.
// Cost: O(|name|).
fn is_inlined_routine_name(name: &str) -> bool {
    INLINED_CORE_ROUTINES.contains(&name)
        || ["infix:", "prefix:", "postfix:", "circumfix:", "postcircumfix:", "term:"]
            .iter()
            .any(|category| name.starts_with(category))
}

/// Whether `name`, or its `::` short name, may be in the wrap tables.
/// `false` is exact: neither table holds it.
// Cost: O(|name|).
pub(super) fn wrap_probe_name_may_match(name: &str) -> bool {
    wrap_probe_name_bits(name).iter().all(|&(word, mask)| {
        WRAP_PROBE_NAME_FILTER
            .get(word)
            .is_some_and(|cell| cell.load(std::sync::atomic::Ordering::Relaxed) & mask != 0)
    })
}

/// The routine `.wrap` state of the program (ADR-17216: world, shared by
/// every thread through [`super::dispatch_state::DispatchState::wraps`]). A routine's chain lives in
/// its own `RoutineCell` (ADR-20889 W1); these tables only index the cells.
#[derive(Clone, Default)]
pub(crate) struct WrapTables {
    /// Every routine cell a wrapper was ever stored on, by
    /// [`crate::value::RoutineCell::key`]: the chains' GC root (ADR-17216),
    /// and the cells a mixin replacement walks (`update_mixin_in_wraps`).
    pub(crate) wrapped_cells: HashMap<usize, crate::value::RoutineCell>,
    /// A routine reached by name only, which has no registration cell of its
    /// own: a native routine or a proto/token name handle, wrapped through a
    /// forwarding `Sub` (`routine_dispatch_sub`). The first such `Sub` is
    /// kept under the name it dispatches to; its cell is the routine's.
    pub(crate) handle_routines: HashMap<String, Value>,
    /// The short names (`f` of `M::f`) of multi families a dispatcher of
    /// which was ever wrapped:
    /// a by-name call of one of them builds the family's dispatcher to read
    /// its cell (`wrapped_sub_for_call`). Only an index; the chain is on the
    /// family's cell.
    pub(crate) wrapped_family_names: HashSet<String>,
    /// The short names of the routines that ever had a wrap chain: a `.wrap`,
    /// or a body a `$!do` rebind bound (`code_do_bind`). A by-name call of any
    /// other name has no chain to run, so `wrapped_sub_for_call` answers it
    /// without resolving the name (#22598, ADR-23783 D2).
    pub(crate) wrapped_names: rustc_hash::FxHashSet<crate::symbol::Symbol>,
    /// The family cell of each multi declaration that anchored a family, by
    /// its compiled body (shared by every registration of the declaration):
    /// a family's proto is one object per declaration, not per scope entry,
    /// as on rakudo. The weak body tells a reused address from its own.
    pub(crate) family_cells:
        HashMap<usize, (std::sync::Weak<crate::compiled_lazy::LazyFn>, crate::value::RoutineCell)>,
    /// The handles of wraps made while a `BEGIN` ran: they belong to the
    /// routine's declaration, so every clone of it made later keeps them
    /// ([`crate::runtime::dispatch_state::DispatchState::fresh_clone_cell`]); a run-time wrap stays on the
    /// clone it was made on.
    pub(crate) static_handles: rustc_hash::FxHashSet<u64>,
    /// The static prototypes of scope routine declarations a parse-time
    /// `BEGIN` changed, by declaration site (ADR-20879 R1).
    pub(crate) site_prototypes:
        HashMap<u64, super::scope_routine_prototype::ScopeRoutinePrototype>,
    /// The dispatchees (by `Sub` id) a site prototype's `proto` registered
    /// ahead of their anchor, the scope candidate at the key site they
    /// follow in source: when it registers, they move behind it (#20934).
    pub(crate) anchored_dispatchees: HashMap<u64, Vec<u64>>,
}

/// The name a forwarding `Sub` dispatches to, when `data` is one: a code
/// value of a routine reached by name only (`routine_dispatch_sub`,
/// `core_routine_sub`), which has no registration cell of its own. A multi
/// family's dispatcher is not one: it carries its family's cell
/// (`sub_value_from_multi_candidates`), unless it has no candidate to anchor
/// it (a `proto` with none yet).
// Cost: O(1), three env probes.
pub(crate) fn handle_routine_name(data: &crate::value::SubData) -> Option<String> {
    // An `.assuming` carrier is a code object of its own.
    if !data.body.is_empty()
        || !data.assumed_positional.is_empty()
        || !data.assumed_named.is_empty()
    {
        return None;
    }
    let carrier = data
        .env
        .get("__mutsu_wrap_name")
        .or_else(|| data.env.get_sym(crate::symbol::wk::routine_name_marker()))
        .or_else(|| {
            // A dispatcher with no candidate has no family cell to carry.
            match data.env.get("__mutsu_multi_dispatch_candidates").map(Value::view) {
                Some(ValueView::Array(items, _)) if !items.is_empty() => None,
                _ => data.env.get("__mutsu_multi_dispatch_name"),
            }
        })?;
    match carrier.view() {
        ValueView::Str(name) if !name.is_empty() => Some(name.to_string()),
        _ => None,
    }
}

/// The candidate a multi family's `.wrap` chain is anchored to (ADR-20889
/// W1): the first-declared candidate of the innermost scope that declares
/// candidates of the family, so a scope adding candidates under an outer
/// family has a family of its own, as rakudo derives a proto for it
/// (#20983), while a scope adding none shares the outer one. The parse
/// stamps how deep a candidate's scope is nested (`FunctionDef::scope_depth`);
/// a candidate it stamped nothing on (an `EVAL`'s, a module's) counts as one
/// of the unit's top level. A candidate `add_dispatchee` added is no
/// declaration of a scope; it anchors only a family of nothing else.
// `candidates` are in `decl_order` order, as a dispatcher holds them.
// Cost: O(c), c = candidates.
pub(crate) fn family_anchor(
    candidates: &[std::sync::Arc<FunctionDef>],
) -> Option<&std::sync::Arc<FunctionDef>> {
    debug_assert!(candidates.is_sorted_by_key(|cand| cand.decl_order));
    let mut anchor: Option<&std::sync::Arc<FunctionDef>> = None;
    for cand in candidates.iter().filter(|cand| cand.dispatchee().is_none()) {
        if anchor.is_none_or(|first| cand.scope_depth > first.scope_depth) {
            anchor = Some(cand);
        }
    }
    anchor.or_else(|| candidates.first())
}

/// Whether `candidates`, a gathered multi family, is one a nested scope
/// derived under an outer family: its declared candidates come from scopes
/// of more than one depth (#20983). Its `.wrap` chain is its own, not that
/// of the outer scope's `proto`.
// Cost: O(c), c = candidates.
pub(crate) fn family_is_derived(candidates: &[std::sync::Arc<FunctionDef>]) -> bool {
    let mut depths = candidates
        .iter()
        .filter(|cand| cand.dispatchee().is_none())
        .map(|cand| cand.scope_depth);
    let Some(first) = depths.next() else {
        return false;
    };
    depths.any(|depth| depth != first)
}

/// Drop from `candidates`, a gathered multi family, the outer candidates a
/// nested declaring scope does not see (#21049). rakudo derives a scope's
/// proto when it compiles the scope's first candidate, copying the outer
/// candidates known at that point, so an outer candidate the parse reaches
/// later is not in the scope's family, hoisting notwithstanding. The scope is
/// the innermost one declaring candidates of the family, as for
/// [`family_anchor`]; its derivation point is the earliest parse stamp
/// (`FunctionDef::parse_order`) among its candidates. A candidate the parse
/// stamped nothing on (an `EVAL`'s, a module's) is kept: nothing places it.
// Cost: O(c), c = candidates.
pub(crate) fn retain_derived_family<T>(candidates: &mut Vec<T>, def: impl Fn(&T) -> &FunctionDef) {
    let declared = || candidates.iter().map(&def).filter(|cand| cand.dispatchee().is_none());
    let depth = declared().map(|cand| cand.scope_depth).max().unwrap_or(0);
    if depth == 0 {
        return;
    }
    let Some(derived_at) = declared()
        .filter(|cand| cand.scope_depth == depth)
        .filter_map(|cand| cand.parse_order)
        .min()
    else {
        return;
    };
    candidates.retain(|item| {
        let cand = def(item);
        cand.scope_depth >= depth || cand.parse_order.is_none_or(|order| order < derived_at)
    });
}

impl WrapTables {
    /// Whether a multi family called `name`, bare or qualified, was ever
    /// wrapped.
    // Cost: O(1) expected; a qualified name is split once per symbol.
    pub(crate) fn wrapped_family(&self, name: &str) -> bool {
        if self.wrapped_family_names.is_empty() {
            return false;
        }
        if !crate::qualified::is_qualified_str(name) {
            return self.wrapped_family_names.contains(name);
        }
        let short = crate::qualified::last_segment(Symbol::intern(name));
        self.wrapped_family_names.contains(short.as_str())
    }
}

impl crate::runtime::dispatch_state::DispatchState {
    /// Whether a routine or a multi family called `name` ever had a wrap
    /// chain. `true` only sends a call to the path that finds the routine it
    /// reaches and asks that one's cell.
    // Cost: O(1): a filter probe, and two set probes for a name it lets by.
    #[inline]
    pub(crate) fn routine_name_ever_wrapped(&self, name: Symbol) -> bool {
        if !name.with_str(wrap_probe_name_may_match) {
            return false;
        }
        let wraps = self.wraps.read();
        wraps.wrapped_names.contains(&crate::qualified::last_segment(name))
            || name.with_str(|name| wraps.wrapped_family(name))
    }

    /// Record that the routine called `name` has, or had, a wrap chain.
    // Cost: O(|name|) expected.
    pub(crate) fn note_wrapped_name(&self, name: Symbol) {
        let short = crate::qualified::last_segment(name);
        short.with_str(|short| {
            note_wrap_probe_name(short);
            if is_inlined_routine_name(short) {
                INLINED_ROUTINE_REWRAPPED.store(true, std::sync::atomic::Ordering::Relaxed);
            }
        });
        if !self.wraps.read().wrapped_names.contains(&short) {
            self.write_wraps(|wraps| wraps.wrapped_names.insert(short));
        }
    }
}

impl Interpreter {
    /// The cell routine `data`'s wrap chain lives in: its own registration
    /// cell, or, for a routine reached by name only, the cell of the
    /// forwarding `Sub` first wrapped under that name.
    // Cost: O(1).
    pub(crate) fn wrap_cell_of(&self, data: &crate::value::SubData) -> crate::value::RoutineCell {
        if let Some(name) = handle_routine_name(data)
            && let Some(kept) = self.dispatch.wraps.read().handle_routines.get(&name)
            && let ValueView::Sub(kept) = Self::unwrap_callable_mixin(kept.clone()).view()
        {
            return kept.routine_cell.clone();
        }
        data.routine_cell.clone()
    }

    /// Apply `f` to the wrap chain of routine `target` (its `data`), and
    /// record the cell as wrapped. A routine reached by name only keeps
    /// `target` as the forwarding `Sub` of its name on its first wrap.
    // Cost: O(1) plus `f`.
    pub(crate) fn edit_wrap_chain<R>(
        &mut self,
        target: &Value,
        data: &crate::value::SubData,
        f: impl FnOnce(&mut Vec<(u64, Value)>) -> R,
    ) -> R {
        let handle_name = handle_routine_name(data);
        self.dispatch.note_wrapped_name(match &handle_name {
            Some(name) => Symbol::intern(name),
            None => data.name,
        });
        let cell = self.dispatch.write_wraps(|wraps| {
            let cell = match &handle_name {
                Some(name) => {
                    let kept = wraps
                        .handle_routines
                        .entry(name.clone())
                        .or_insert_with(|| target.clone());
                    match Self::unwrap_callable_mixin(kept.clone()).view() {
                        ValueView::Sub(kept) => kept.routine_cell.clone(),
                        _ => data.routine_cell.clone(),
                    }
                }
                None => {
                    if let Some(ValueView::Str(family)) =
                        data.env.get("__mutsu_multi_dispatch_name").map(Value::view)
                    {
                        // By its short name: a family wrapped as `&M::f` is
                        // also called as `f` inside `M`, and the reverse.
                        let family = Symbol::intern(&family);
                        let family = crate::qualified::last_segment(family).resolve();
                        note_wrap_probe_name(&family);
                        wraps.wrapped_family_names.insert(family);
                    } else if data.env.contains_key("__mutsu_is_multi_candidate") {
                        // A candidate's chain is on its declaration's cell; a
                        // call of the family's name finds it through the
                        // family's dispatcher (#21058).
                        let name = data.name.resolve();
                        note_wrap_probe_name(&name);
                        wraps.wrapped_family_names.insert(name);
                    }
                    data.routine_cell.clone()
                }
            };
            wraps.wrapped_cells.insert(cell.key(), cell.clone());
            cell
        });
        let result = cell.edit_wrappers(f);
        // The name-keyed call caches bypass the chain: the next call
        // re-resolves. A chain edit moves no registry key, so the base-name
        // key index stays (as for a wrap another thread made,
        // `sync_world_wraps`): NativeCall binds each `is native` routine's
        // `$!do`, and dropping the index there made the next lookup rescan
        // every routine, once per native routine (#18003).
        self.invalidate_fn_resolution_changing_keys(std::iter::empty());
        result
    }



    /// An owned copy of routine `data`'s wrap chain, if it has one: a caller
    /// runs the wrappers, which may wrap or unwrap in turn.
    // Cost: O(c), c = wrappers in the chain; O(1) when nothing was wrapped.
    pub(crate) fn wrap_chain_of(&self, data: &crate::value::SubData) -> Option<Vec<(u64, Value)>> {
        if !crate::value::RoutineCell::any_wrapped() {
            return None;
        }
        self.wrap_cell_of(data).wrappers()
    }
}

/// A wrap handle id no other wrap of this process has had, on any thread.
// Cost: O(1), one atomic increment.
pub(crate) fn next_wrap_handle_id() -> u64 {
    static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);
    NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
}

impl crate::runtime::dispatch_state::DispatchState {
    /// The cell a multi family anchored by candidate `cand` ([`family_anchor`])
    /// keeps its `.wrap` chain in (ADR-20889 W1): one per
    /// declaration of `cand`, whichever registration of it this is.
    // Cost: O(1).
    pub(crate) fn family_cell_of(&self, cand: &FunctionDef) -> crate::value::RoutineCell {
        if let Some(code) = cand.dispatchee()
            && let ValueView::Sub(data) = code.view()
        {
            return data.routine_cell.family_cell(Default::default);
        }
        cand.routine_cell().family_cell(|| {
            let Some(body) = cand.routine_body().map(|body| body.source()) else {
                return Default::default();
            };
            let key = std::sync::Arc::as_ptr(body) as usize;
            self.wraps.write(|wraps| {
                match wraps.family_cells.get(&key) {
                    Some((weak, cell)) if weak.strong_count() > 0 => cell.clone(),
                    _ => {
                        let cell = crate::value::RoutineCell::default();
                        wraps
                            .family_cells
                            .insert(key, (std::sync::Arc::downgrade(body), cell.clone()));
                        cell
                    }
                }
            })
        })
    }

    /// The cell of a new clone of the routine whose cell is `cell`, made when
    /// its declaration runs again (a new entry of its scope): it starts from
    /// the composition its declaration gave it and keeps only the wraps a
    /// `BEGIN` made.
    // Cost: O(c + l), c = entries of the chain, l = composition layers.
    pub(crate) fn fresh_clone_cell(
        &self,
        cell: &crate::value::RoutineCell,
    ) -> crate::value::RoutineCell {
        let fresh = cell.forked();
        fresh.restore_declared_composition();
        let wraps = self.wraps.read();
        fresh.edit_wrappers(|chain| chain.retain(|(h, _)| wraps.static_handles.contains(h)));
        fresh
    }
}

#[cfg(test)]
mod tests {
    use super::{colon_tail_word, note_wrap_probe_name, wrap_probe_name_may_match};
    use crate::symbol::Symbol;

    #[test]
    fn the_tail_word_is_the_text_after_the_last_colon() {
        let word = |text: &[u8]| {
            let mut bytes = [0u8; 8];
            bytes[8 - text.len()..].copy_from_slice(text);
            u64::from_le_bytes(bytes)
        };
        assert_eq!(colon_tail_word("f"), word(b"f"));
        assert_eq!(colon_tail_word("A::f"), word(b"f"));
        assert_eq!(colon_tail_word("Some::Long::Package::f"), word(b"f"));
        assert_eq!(colon_tail_word("abc:"), 0);
        assert_eq!(colon_tail_word("copy-to-carray"), word(b"o-carray"));
        assert_eq!(colon_tail_word("X::euclidean-distance"), word(b"distance"));
        assert_eq!(colon_tail_word("infix:<+>"), word(b"<+>"));
        assert_eq!(colon_tail_word("Q::infix:<+>"), word(b"<+>"));
        assert_ne!(colon_tail_word("copy-to-carray"), colon_tail_word("EditDistanceArray"));
    }

    #[test]
    fn a_noted_short_name_passes_the_filter_for_its_qualified_names() {
        for (short_of, qualified) in [
            ("Wrap::Filter::noted-routine-22667", "Other::noted-routine-22667"),
            ("infix:<+-22667>", "A::B::infix:<+-22667>"),
            ("A::infix:<::22667>", "C::infix:<::22667>"),
        ] {
            let short = crate::qualified::last_segment(Symbol::intern(short_of));
            note_wrap_probe_name(short.as_str());
            assert!(wrap_probe_name_may_match(short.as_str()), "{short_of}");
            assert!(wrap_probe_name_may_match(qualified), "{qualified}");
        }
    }
}
