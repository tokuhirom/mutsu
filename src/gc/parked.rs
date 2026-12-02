//! Nodes whose trace stopped at a shared `Arc` wrapper, parked until the
//! wrapper is theirs alone again (#19779).
//!
//! The collector inlines a non-node wrapper (a `Seq` body, a `Slip`, a
//! `Junction`'s values, a captured regex scope, ...) into its holder's child
//! list, and stops at one that is shared (`value_gc`'s `uniquely_owned`): the
//! wrapper's contents count as externally held, so a cycle routed through it
//! survives the collect. That holder then leaves the candidate buffer like any
//! survivor. When the other holder of the wrapper later lets go, that is a plain
//! `Arc` decrement — no `Gc` survivor-drop happens, nothing offers the cycle
//! again, and it leaked until program end.
//!
//! So while the collector seeds its scratch counts (which visits every node it
//! will scan exactly once) it records, per node, a probe for each shared
//! wrapper the node's trace stopped at, and parks the node here. A later
//! collect offers a parked node to trial deletion again once one of its
//! wrappers is uniquely owned or gone: the condition under which the trace
//! would now pass through it. Parking never decides anything; it only offers a
//! node to the scan, which still proves garbage before anything is freed.
//!
//! Cost: recording is one thread-local check per traced wrapper, and only
//! inside a collect's seeding walk; a collect then reads one count per probe
//! of every parked node. Mutators pay nothing.

use std::cell::RefCell;
use std::sync::{Arc, Mutex, MutexGuard, OnceLock};

use rustc_hash::FxHashMap;

use super::gc_ptr::{ErasedGc, ErasedWeakGc, erased_id};

/// The current strong count of a shared wrapper (0 once it is freed).
type Probe = Box<dyn Fn() -> usize + Send>;

thread_local! {
    /// The probes recorded while one node is traced, when the collector is
    /// recording ([`trace_recording`]); `None` otherwise.
    static SINK: RefCell<Option<Vec<Probe>>> = const { RefCell::new(None) };
}

/// A node parked with the probes of the shared wrappers its trace stopped at.
struct Parked {
    holder: ErasedWeakGc,
    probes: Vec<Probe>,
}

impl Parked {
    /// Whether the trace would now pass one of the wrappers.
    // Cost: O(p), p = the probes.
    fn ready(&self) -> bool {
        self.probes.iter().any(|probe| probe() <= 1)
    }
}

fn parked() -> &'static Mutex<FxHashMap<usize, Parked>> {
    static PARKED: OnceLock<Mutex<FxHashMap<usize, Parked>>> = OnceLock::new();
    PARKED.get_or_init(|| Mutex::new(FxHashMap::default()))
}

/// Record that the trace in progress stopped at `wrapper`, a shared `Arc`
/// wrapper, when the collector is recording; a no-op otherwise.
// Cost: O(1).
pub(crate) fn note_shared_edge<T: Send + Sync + 'static>(wrapper: &Arc<T>) {
    SINK.with(|sink| {
        if let Some(probes) = sink.borrow_mut().as_mut() {
            let weak = Arc::downgrade(wrapper);
            probes.push(Box::new(move || weak.strong_count()));
        }
    });
}

/// The park, held for one collect's seeding walk ([`Recorder::trace`]).
pub(super) struct Recorder {
    map: Option<MutexGuard<'static, FxHashMap<usize, Parked>>>,
}

impl Recorder {
    /// Lock the park for the walk. The collector runs one walk at a time and
    /// nothing in a node's trace takes this lock, so it is held throughout.
    pub(super) fn begin() -> Recorder {
        Recorder {
            map: parked().lock().ok(),
        }
    }

    /// Visit `node`'s children as `gc_visit_children` does, and park the node
    /// if its trace stopped at a shared wrapper. A node already parked is not
    /// recorded again: its entry stays until a collect finds it due, and the
    /// scan that follows records it afresh.
    // Cost: the node's trace, plus O(1) expected for the park lookup and O(w)
    // for the w shared wrappers a node not yet parked stopped at.
    pub(super) fn trace(&mut self, node: &ErasedGc, visit: &mut dyn FnMut(&ErasedGc)) {
        let Some(map) = self.map.as_mut() else {
            node.gc_visit_children(visit);
            return;
        };
        let id = erased_id(node);
        if map
            .get(&id)
            .is_some_and(|entry| entry.holder.as_ptr() as *const () as usize == id)
        {
            node.gc_visit_children(visit);
            return;
        }
        let outer = SINK.with(|sink| sink.replace(Some(Vec::new())));
        node.gc_visit_children(visit);
        let probes = SINK.with(|sink| sink.replace(outer)).unwrap_or_default();
        if !probes.is_empty() {
            map.insert(
                id,
                Parked {
                    holder: Arc::downgrade(node),
                    probes,
                },
            );
        }
    }
}

/// How many nodes are parked, for the `MUTSU_GC_LOG` summary.
// Cost: O(1).
pub(super) fn len() -> usize {
    parked().lock().map_or(0, |map| map.len())
}

/// Whether a parked node is due to be offered again, or a dead one can be let
/// go: a collect with an empty candidate buffer still runs for it.
// Cost: O(p), p = the probes of every parked node.
pub(super) fn any_due() -> bool {
    parked().lock().is_ok_and(|map| {
        map.values()
            .any(|entry| entry.holder.strong_count() == 0 || entry.ready())
    })
}

/// Take every parked node that is due ([`Parked::ready`]) out of the park as a
/// strong handle, dropping the entries of nodes that died meanwhile. Called
/// with the world stopped, as `upgrade_candidates` is: a strong handle the
/// collector holds must not be visible to a running mutator.
// Cost: O(p), p = the probes of every parked node.
pub(super) fn take_due() -> Vec<ErasedGc> {
    let Ok(mut map) = parked().lock() else {
        return Vec::new();
    };
    let mut due = Vec::new();
    map.retain(|_, entry| {
        if entry.holder.strong_count() == 0 {
            return false;
        }
        if !entry.ready() {
            return true;
        }
        if let Some(node) = entry.holder.upgrade() {
            due.push(node);
        }
        false
    });
    due
}
