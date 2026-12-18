//! The routine `.wrap` tables of the `dispatch` subsystem (ADR-10779,
//! ADR-20889 W1): which routine cells hold a wrap chain, the routines reached
//! by name only, the multi families' cells, and the static prototypes a
//! parse-time `BEGIN` left.

use crate::value::{FunctionDefHostExt};
use crate::compiled_lazy::RoutineBodySlot;
use super::*;
/// A process-wide filter over the names [`WrapTables::do_bound_names`] and
/// [`WrapTables::wrapped_family_names`] hold, for every interpreter: two bits
/// per name's `::` short name, set when a name is added and never cleared. A
/// by-name call whose short name misses a bit reaches neither table, so the
/// wrap probe answers it without the tables' lock or interning the name
/// (#22667).
static WRAP_PROBE_NAME_FILTER: [std::sync::atomic::AtomicU64; 16] =
    [const { std::sync::atomic::AtomicU64::new(0) }; 16];

/// The text of `name`'s last `::` segment, as
/// `qualified::last_segment(Symbol::intern(name))` spells it, without
/// interning.
// Cost: O(|name|).
pub(crate) fn short_name_text(name: &str) -> &str {
    if !crate::qualified::is_qualified_str(name) {
        return name;
    }
    crate::qualified::last_separator(name)
        .and_then(|at| name.get(at + 2..))
        .unwrap_or(name)
}

/// The two filter bits of a short name: (word, mask) pairs.
// Cost: O(|short|) for the hash.
fn wrap_probe_name_bits(short: &str) -> [(usize, u64); 2] {
    use std::hash::BuildHasher;
    let hash = rustc_hash::FxBuildHasher.hash_one(short);
    let bit = |h: u64| ((h >> 6 & 15) as usize, 1u64 << (h & 63));
    [bit(hash), bit(hash >> 32)]
}

/// Record that the wrap tables now hold `name` (a full or short name).
// Cost: O(|name|).
pub(crate) fn note_wrap_probe_name(name: &str) {
    for (word, mask) in wrap_probe_name_bits(short_name_text(name)) {
        if let Some(cell) = WRAP_PROBE_NAME_FILTER.get(word) {
            cell.fetch_or(mask, std::sync::atomic::Ordering::Relaxed);
        }
    }
}

/// Whether a name whose short name is `short` may be in the wrap tables.
/// `false` is exact: neither table holds it.
// Cost: O(|short|).
pub(crate) fn wrap_probe_short_may_match(short: &str) -> bool {
    wrap_probe_name_bits(short).iter().all(|&(word, mask)| {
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
    /// The names of multi families a dispatcher of which was ever wrapped:
    /// a by-name call of one of them builds the family's dispatcher to read
    /// its cell (`wrapped_sub_for_call`). Only an index; the chain is on the
    /// family's cell.
    pub(crate) wrapped_family_names: HashSet<String>,
    /// The short names of the routines a `$!do` rebind gave a bound body
    /// (`code_do_bind`). While no other wrap exists
    /// ([`crate::value::RoutineCell::any_rewrapped`]), a by-name call of any
    /// other name has no chain to run, so `wrapped_sub_for_call` answers it
    /// without resolving the name (#22598).
    pub(crate) do_bound_names: rustc_hash::FxHashSet<crate::symbol::Symbol>,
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
                        let family = family.to_string();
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
    /// `cell`'s composition and keeps only the wraps a `BEGIN` made.
    // Cost: O(c), c = entries of the chain.
    pub(crate) fn fresh_clone_cell(
        &self,
        cell: &crate::value::RoutineCell,
    ) -> crate::value::RoutineCell {
        let fresh = cell.forked();
        let wraps = self.wraps.read();
        fresh.edit_wrappers(|chain| chain.retain(|(h, _)| wraps.static_handles.contains(h)));
        fresh
    }
}

#[cfg(test)]
mod tests {
    use super::{short_name_text, wrap_probe_short_may_match, note_wrap_probe_name};
    use crate::symbol::Symbol;

    #[test]
    fn short_name_text_agrees_with_last_segment() {
        for name in [
            "f",
            "copy-to-carray",
            "A::f",
            "Math::DistanceFunctions::Native::euclidean-distance",
            "infix:<+>",
            "A::infix:<::>",
            "a:b::c",
            "&A::B::f",
        ] {
            let sym = crate::qualified::last_segment(Symbol::intern(name));
            assert_eq!(short_name_text(name), sym.as_str(), "{name}");
        }
    }

    #[test]
    fn a_noted_name_passes_the_filter_by_its_short_name() {
        note_wrap_probe_name("Wrap::Filter::Test::noted-routine-22667");
        assert!(wrap_probe_short_may_match("noted-routine-22667"));
        assert!(wrap_probe_short_may_match(short_name_text("Other::noted-routine-22667")));
    }
}
