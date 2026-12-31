use crate::runtime::*;
use crate::value::AttrMap;
use std::net::TcpStream;
use std::process::ChildStdin;
use std::sync::OnceLock;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};

type StdinMap = std::sync::Mutex<HashMap<u32, Arc<std::sync::Mutex<Option<ProcStdinSink>>>>>;

/// Where a `Proc::Async`'s writes go: its stdin pipe, or the master side of
/// the pseudo-terminal it runs behind (`:pty`, `proc_pty`).
pub(in crate::runtime) enum ProcStdinSink {
    Pipe(ChildStdin),
    Pty(std::fs::File),
}

impl ProcStdinSink {
    /// The pty master, for `.resize-pty`.
    // Cost: O(1).
    pub(in crate::runtime) fn pty_master(&self) -> Option<&std::fs::File> {
        match self {
            ProcStdinSink::Pty(master) => Some(master),
            ProcStdinSink::Pipe(_) => None,
        }
    }
}

impl std::io::Write for ProcStdinSink {
    // Cost: one write(2).
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        match self {
            ProcStdinSink::Pipe(pipe) => pipe.write(buf),
            ProcStdinSink::Pty(master) => master.write(buf),
        }
    }

    // Cost: O(1).
    fn flush(&mut self) -> std::io::Result<()> {
        match self {
            ProcStdinSink::Pipe(pipe) => pipe.flush(),
            ProcStdinSink::Pty(master) => master.flush(),
        }
    }
}

pub(in crate::runtime) fn proc_stdin_map() -> &'static StdinMap {
    static MAP: OnceLock<StdinMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

/// A tap on a Supply that has an event channel (the output of a `Proc::Async`
/// among them), kept for whatever feeds that Supply.
#[derive(Clone)]
pub(in crate::runtime) struct SupplyTap {
    pub(in crate::runtime) callback: Value,
    /// `Some(chomp)` when the tap is on a `.lines` view of a process's stream,
    /// which delivers chunks.
    pub(in crate::runtime) lines_chomp: Option<bool>,
    pub(in crate::runtime) done: Option<Value>,
    pub(in crate::runtime) quit: Option<Value>,
    /// The body of a `whenever`, which its react's drive loop runs.
    pub(in crate::runtime) of_whenever: bool,
}

impl SupplyTap {
    // Cost: O(1).
    pub(in crate::runtime) fn new(callback: Value) -> SupplyTap {
        SupplyTap {
            callback,
            lines_chomp: None,
            done: None,
            quit: None,
            of_whenever: false,
        }
    }
}

type SupplyTapsMap = std::sync::Mutex<HashMap<u64, Vec<SupplyTap>>>;

/// Merged `Proc::Async` Supply ids whose process has started.  A merged output
/// stream must be tapped before spawn: otherwise data emitted before the tap
/// would be silently lost.  Per-stream accessors enforce that rule directly on
/// the `Proc::Async`; merged Supplies need this small lifecycle registry because
/// the Supply value can outlive the accessor call that produced it.
type StartedProcAsyncMergedSupplies = std::sync::Mutex<std::collections::HashSet<u64>>;

fn started_proc_async_merged_supplies() -> &'static StartedProcAsyncMergedSupplies {
    static SET: OnceLock<StartedProcAsyncMergedSupplies> = OnceLock::new();
    SET.get_or_init(|| std::sync::Mutex::new(std::collections::HashSet::new()))
}

pub(crate) fn mark_proc_async_merged_supply_started(supply_id: u64) {
    if let Ok(mut started) = started_proc_async_merged_supplies().lock() {
        started.insert(supply_id);
    }
}

/// Whether this Supply is a merged `Proc::Async` output whose owner has
/// started.  Derived Supplies retain `proc_async_merged` but refer to their
/// source through `parent_supply_id`, so resolve that id first.
pub(crate) fn proc_async_merged_supply_started(attributes: &AttrMap) -> bool {
    if !attributes
        .get("proc_async_merged")
        .is_some_and(Value::truthy)
    {
        return false;
    }
    let supply_id = attributes
        .get("parent_supply_id")
        .or_else(|| attributes.get("supply_id"))
        .and_then(Value::as_int)
        .filter(|id| *id >= 0)
        .map(|id| id as u64);
    supply_id.is_some_and(|id| {
        started_proc_async_merged_supplies()
            .lock()
            .is_ok_and(|started| started.contains(&id))
    })
}

/// `whenever_id` -> the global event sequence the `Tap.close` was called at.
/// The sequence — not merely membership — is what lets a consumer tell an event
/// that was emitted *before* the close (which Rakudo still delivers) from one
/// emitted after it (which it drops).
type ClosedWheneverMap = std::sync::Mutex<HashMap<u64, u64>>;

fn closed_whenever_map() -> &'static ClosedWheneverMap {
    static MAP: OnceLock<ClosedWheneverMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

pub(crate) fn next_whenever_id() -> u64 {
    static NEXT: AtomicU64 = AtomicU64::new(1);
    NEXT.fetch_add(1, Ordering::Relaxed)
}

pub(crate) fn close_whenever(id: u64) {
    let seq = next_emit_seq();
    if let Ok(mut closed) = closed_whenever_map().lock() {
        closed.entry(id).or_insert(seq);
    }
    // A competing source (a connection's read Supply) reads only while a tap
    // listens, so the closed subscription must stop listening now (#16092).
    if let Some(flags) = whenever_close_flag_map()
        .lock()
        .ok()
        .and_then(|mut m| m.remove(&id))
    {
        for flag in flags {
            flag.store(true, Ordering::Release);
        }
    }
}

type WheneverCloseFlagMap = std::sync::Mutex<HashMap<u64, Vec<Arc<AtomicBool>>>>;

fn whenever_close_flag_map() -> &'static WheneverCloseFlagMap {
    static MAP: OnceLock<WheneverCloseFlagMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

/// Tie a `react` subscription's receiver queue to its `whenever`: closing the
/// tap (`close_whenever`) then closes the queue, so a competing source such as
/// a connection's read Supply notices that nobody listens and leaves the next
/// chunk in the kernel buffer for the next `.Supply` tap (rakudo reads only
/// while a tap listens). A tap closed before this call closes the queue now.
// Cost: O(1) expected.
pub(crate) fn bind_whenever_close_flag(id: u64, flag: Arc<AtomicBool>) {
    if is_whenever_closed(id) {
        flag.store(true, Ordering::Release);
    } else if let Ok(mut m) = whenever_close_flag_map().lock() {
        m.entry(id).or_default().push(flag);
    }
}

/// Forget `id`'s bound queues once its drive loop is done with them.
// Cost: O(1) expected.
pub(crate) fn unbind_whenever_close_flag(id: u64) {
    if let Ok(mut m) = whenever_close_flag_map().lock() {
        m.remove(&id);
    }
}

pub(crate) fn is_whenever_closed(id: u64) -> bool {
    closed_whenever_map()
        .lock()
        .is_ok_and(|closed| closed.contains_key(&id))
}

/// The event sequence this `whenever`'s tap was closed at, if it was closed.
/// An event sequenced at or before it was emitted while the tap was still live
/// and must still be delivered.
pub(crate) fn whenever_closed_seq(id: u64) -> Option<u64> {
    closed_whenever_map()
        .lock()
        .ok()
        .and_then(|closed| closed.get(&id).copied())
}

fn supply_taps_map() -> &'static SupplyTapsMap {
    static MAP: OnceLock<SupplyTapsMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

type SupplyCollectedMap = std::sync::Mutex<HashMap<u64, String>>;

fn supply_collected_map() -> &'static SupplyCollectedMap {
    static MAP: OnceLock<SupplyCollectedMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

type SupplyCollectedBytesMap = std::sync::Mutex<HashMap<u64, Vec<u8>>>;

fn supply_collected_bytes_map() -> &'static SupplyCollectedBytesMap {
    static MAP: OnceLock<SupplyCollectedBytesMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

/// Subscribers taken for the `whenever`s of a react when another consumer of
/// the same stream started first: see [`reserve_whenever_channels`].
type ReservedChannelsMap =
    std::sync::Mutex<HashMap<u64, Vec<super::supply_channel::SupplyReceiver>>>;

fn reserved_channels_map() -> &'static ReservedChannelsMap {
    static MAP: OnceLock<ReservedChannelsMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

/// Subscribe to `supply_id` for `count` `whenever`s whose react subscribes
/// later, when its drive loop starts: a subscriber starts empty, and another
/// consumer is about to pump the stream. [`take_supply_channel`] hands them out.
// Cost: O(count).
pub(in crate::runtime) fn reserve_whenever_channels(supply_id: u64, count: usize) {
    let held: Vec<_> = (0..count).filter_map(|_| take_supply_channel(supply_id)).collect();
    if let Ok(mut map) = reserved_channels_map().lock() {
        map.insert(supply_id, held);
    }
}

type SupplyEncMap = std::sync::Mutex<HashMap<u64, String>>;

fn supply_enc_map() -> &'static SupplyEncMap {
    static MAP: OnceLock<SupplyEncMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

/// Which combinator produced a composite promise. `Promise.allof` settles once
/// every source has settled, `Promise.anyof` on the first one — the react driver
/// may only block on the whole source list for `allof`, while deferred
/// `Proc::Async` tap replay applies to both.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum PromiseCombinator {
    Allof,
    Anyof,
}

type PromiseCombinatorMap =
    std::sync::Mutex<HashMap<usize, (PromiseCombinator, Vec<SharedPromise>)>>;

fn promise_combinator_map() -> &'static PromiseCombinatorMap {
    static MAP: OnceLock<PromiseCombinatorMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

pub(super) type CancellationMap = std::sync::Mutex<HashMap<u64, Arc<AtomicBool>>>;

pub(super) fn cancellation_map() -> &'static CancellationMap {
    static MAP: OnceLock<CancellationMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

#[derive(Debug, Clone)]
pub(crate) struct AsyncSocketListenerState {
    pub(crate) closed: bool,
}

type AsyncSocketListenerMap = std::sync::Mutex<HashMap<u64, AsyncSocketListenerState>>;

fn async_socket_listener_map() -> &'static AsyncSocketListenerMap {
    static MAP: OnceLock<AsyncSocketListenerMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

/// Supply channel registry: supply_id -> Receiver for streaming data from
/// Proc::Async stdout/stderr reader threads.
type SupplyChannelMap = std::sync::Mutex<HashMap<u64, super::supply_channel::SupplyReceiver>>;

pub(in crate::runtime) fn supply_channel_map() -> &'static SupplyChannelMap {
    static MAP: OnceLock<SupplyChannelMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

/// Events sent through supply channels
#[derive(Debug, Clone)]
pub(crate) enum SupplyEvent {
    Emit(Value),
    Done,
    Quit(Value),
}

/// Subscribe to a supply's event stream, if it is channel-backed.
///
/// This does NOT remove the registry entry (ADR-0074). A channel-backed Supply
/// is a broadcast point: every caller gets its own independent subscriber, fed
/// a clone of each event distributed after it subscribed, so tapping the same
/// Supply twice gives both taps the whole stream — which is what Raku does.
/// Subscribers start empty, so nothing emitted before a tap existed is
/// replayed to it; that is the *live* Supply semantics the `Proc::Async`
/// output family and the socket/timer/signal sources all need.
///
/// Subscribing still records the supply as live-consumed
/// ([`mark_supply_live_tapped`]) — the fact the `Proc::Async` await/result-time
/// replay consults to decide it must NOT redeliver the same output a second
/// time. Recording it here rather than at each consumer keeps the channel and
/// the replay mutually exclusive by construction, whoever the consumer is (the
/// `.start()` live act-loop pump, the react drive loop, a `zip`/`.list`
/// materialiser); a `whenever` on a `Proc::Async` output Supply registers a tap
/// as well, so without this both paths would fire it.
///
/// Whether `supply_id`'s channel is a competing-consumer stream (an
/// `IO::Socket::Async` read Supply, see `SupplyReceiver::mark_exclusive`).
// Cost: O(1).
pub(crate) fn supply_channel_is_exclusive(supply_id: u64) -> bool {
    supply_channel_map()
        .lock()
        .ok()
        .is_some_and(|map| map.get(&supply_id).is_some_and(|t| t.is_exclusive()))
}

/// The name is historical: it once handed over the sole receiver.
///
/// A `Supply.interval` ticks from 0 for each consumer, so subscribing to one
/// starts a timer of its own ([`super::interval_timer::subscribe_interval`]).
pub(crate) fn take_supply_channel(supply_id: u64) -> Option<super::supply_channel::SupplyReceiver> {
    if let Some(ticks) = super::interval_timer::subscribe_interval(supply_id) {
        mark_supply_live_tapped(supply_id);
        return Some(ticks);
    }
    if let Ok(mut map) = reserved_channels_map().lock()
        && let Some(held) = map.get_mut(&supply_id).and_then(Vec::pop)
    {
        return Some(held);
    }
    let subscribed = supply_channel_map().lock().ok().and_then(|mut map| {
        // A source whose consumers *compete* rather than each seeing every
        // value (an `IO::Socket::Async` connection's read Supply) keeps the old
        // exclusive-transfer behaviour: hand the whole stream to the first
        // asker and leave nothing behind. See `SupplyReceiver::mark_exclusive`.
        if map.get(&supply_id).is_some_and(|t| t.is_exclusive()) {
            return map.remove(&supply_id);
        }
        map.get(&supply_id).map(|template| template.subscribe())
    });
    if subscribed.is_some() {
        mark_supply_live_tapped(supply_id);
    }
    subscribed
}

/// Drop a still-unclaimed receiver without marking the supply live-consumed.
///
/// Used by the `Proc::Async` await/result-time replay once it has decided to
/// serve the collected output itself: the merged Supply's channel was created
/// at `.start()` but nobody took it, and leaving the receiver parked in the
/// registry would pin a second copy of the whole child output until the
/// interpreter exits.
pub(in crate::runtime) fn discard_supply_channel(supply_id: u64) {
    if let Ok(mut map) = supply_channel_map().lock() {
        map.remove(&supply_id);
    }
}

/// Whether this supply id is channel-backed. A `whenever` on such a source is
/// driven by a channel reader thread and stays live until the channel signals
/// `Done`, so the enclosing supply block must count it as a source that keeps
/// the supply open.
///
/// Since ADR-0074 subscribing no longer removes the entry, so this answers "is
/// channel-backed" rather than "is still unclaimed". Its caller asks at
/// `whenever`-registration time, before any subscriber exists, where the two
/// readings coincide.
pub(crate) fn has_supply_channel(supply_id: u64) -> bool {
    supply_channel_map()
        .lock()
        .map(|map| map.contains_key(&supply_id))
        .unwrap_or(false)
}

/// Public access to the supply channel map for signal registration
pub(in crate::runtime) fn supply_channel_map_pub() -> &'static SupplyChannelMap {
    supply_channel_map()
}

/// Global monotonic emit sequence, stamped on every `supplier_emit` /
/// `supplier_done` / `supplier_quit`. Buffered values across *different*
/// suppliers (e.g. two `whenever $s.grep(...)` derived supplies) carry
/// comparable sequence numbers, so a batch sink registration can replay them
/// merged in true emit order rather than one whole supplier's buffer at a time
/// (see `supplier_sinks_register_batch`).
/// Shared with `Tap.close` (`close_whenever`) and with the waker queues via
/// [`crate::value::waker::next_event_seq`], so an emit and a close are totally
/// ordered against each other.
fn next_emit_seq() -> u64 {
    crate::value::waker::next_event_seq()
}

fn next_sink_id() -> u64 {
    static SINK_IDS: AtomicU64 = AtomicU64::new(1);
    SINK_IDS.fetch_add(1, Ordering::Relaxed)
}

#[derive(Debug, Default)]
struct SupplierRuntimeState {
    emitted: Vec<Value>,
    /// Absolute position of the first retained emission.
    base: usize,
    /// Total emissions since the last reset, including discarded history.
    emitted_count: usize,
    /// Completion promises need the final value even when history was trimmed.
    last_emitted: Option<Value>,
    /// Plain user Suppliers discard delivered values; internal emitters and
    /// preserving suppliers retain their replay history.
    plain: bool,
    /// Global emit sequence for each entry in `emitted` (parallel vector), used
    /// to merge buffered values across suppliers in true emit order at sink
    /// registration.
    emitted_seq: Vec<u64>,
    done: bool,
    quit_reason: Option<Value>,
    /// Global emit sequence of the terminal (done/quit) event, so a replay can
    /// order it relative to buffered emits of sibling suppliers.
    terminal_seq: Option<u64>,
    pending_promises: Vec<SharedPromise>,
    /// Watermark into `emitted` for a plain `Supplier`: when the last push sink
    /// is unregistered (a `react` over it finished), what was emitted so far
    /// was delivered to it, so a later sink must not replay it. Values emitted
    /// while no sink existed yet (a producer racing ahead of the first
    /// registration) are above it and still replay.
    replay_from: usize,
    /// Watermark into `emitted` for `Supplier::Preserving`: values below it
    /// were already delivered to a tap (live dispatch or backlog replay);
    /// values at/above it are the buffered backlog the next tap must replay.
    preserved_consumed: usize,
    /// `Supplier::Preserving`: the terminal `done` has been handed to a tap —
    /// either delivered live (a tap was listening when it arrived) or claimed by
    /// the one later tap that replays it. Taps after that see nothing at all,
    /// exactly as Rakudo's single `@!replay` list gives.
    preserved_terminal_delivered: bool,
    /// A `supply { }` block's emitter that has already terminated (a `done`
    /// or `quit` forwarded from one of its `whenever`s). A block terminates
    /// exactly once, and unlike `done`/`quit_reason` this survives the reset
    /// `Supplier.quit` does after delivering.
    block_terminated: bool,
    /// The supply block whose emitter this is was closed or has quit: its
    /// `whenever` bodies and phasers no longer run.
    block_closed: bool,
    /// The supply block whose emitter this is closes before it reports `done`:
    /// see [`supplier_mark_closes_first`].
    closes_first: bool,
    /// The `whenever` of the block that ended last did so by `last`.
    ended_by_last: bool,
    /// Push sinks registered by consuming drive loops (react / `await
    /// $supply` / control waits). Every emit/done/quit is pushed to each
    /// registered sink under this registry's lock, so a later
    /// `supplier_reset` cannot un-publish an event — the old snapshot-polling
    /// scheme both busy-spun consumers and lost events when `Supplier.done`
    /// reset the state before the consumer's next poll.
    sinks: Vec<SupplierSink>,
    /// Wakers of `react` bodies whose `whenever` tapped this supplier but whose
    /// drive loop has not registered its sink yet (`react_setup.rs`). Their
    /// producers wait for the registration — Rakudo taps at the `whenever`.
    setup_holds: Vec<crate::value::waker::ReactWaker>,
    /// `emitted_count` when each setup hold (by waker id and `whenever` id) was
    /// taken: what a plain `Supplier` emitted before that `whenever` tapped it
    /// is dropped, as in Rakudo, so the sink registering for the hold replays
    /// only from here. `None` for a `Supplier::Preserving`, which keeps it.
    hold_starts: rustc_hash::FxHashMap<(usize, u64), Option<usize>>,
    /// A `done`/`quit` asked for [`supplier_reset`] while `setup_holds` was
    /// non-empty: a react body that tapped this supplier and then ended it
    /// itself (`$s.done` in the body) has not registered its sink yet, and the
    /// sink's registration replays `done`/`emitted`. Resetting then would
    /// un-publish the terminal event and the react would never finish. The
    /// reset runs when the last hold is released (#12209).
    reset_deferred: bool,
    /// On-demand taps still wiring themselves to this emitter
    /// ([`TapSetupHold`]); a reset waits for them.
    tap_setups: usize,
    /// Its one subscriber has not registered yet
    /// ([`supplier_keep_until_subscribed`]); a reset waits for it.
    awaits_subscriber: bool,
}

impl SupplierRuntimeState {
    /// Forget the terminal state and the buffered emits so the supplier can be
    /// reused, unless a react still has to replay them at sink registration.
    // Cost: O(e), e = buffered emits.
    fn reset_terminal(&mut self) {
        if !self.setup_holds.is_empty() || self.tap_setups > 0 || self.awaits_subscriber {
            self.reset_deferred = true;
            return;
        }
        self.reset_deferred = false;
        self.done = false;
        self.quit_reason = None;
        self.terminal_seq = None;
        self.emitted.clear();
        self.emitted_seq.clear();
        self.base = 0;
        self.emitted_count = 0;
        self.last_emitted = None;
        self.replay_from = 0;
        self.preserved_consumed = 0;
        self.hold_starts.clear();
    }

    /// A sink has registered and replayed what was kept for it.
    // Cost: O(1), or O(e) for a reset that waited, e = buffered emits.
    fn subscribed(&mut self) {
        if std::mem::take(&mut self.awaits_subscriber) && self.reset_deferred {
            self.reset_terminal();
        }
    }

    /// Where a sink for `waker_id` starts replaying `emitted`: after what an
    /// earlier react consumed (`replay_from`) and after what was emitted
    /// before its own `whenever` tapped the supplier (its hold). A sink with no
    /// hold of its own starts where the waker's oldest one does.
    // Cost: O(1), or O(h) without an own hold, h = setup holds.
    fn replay_start(&self, waker_id: usize, whenever_id: Option<u64>) -> usize {
        let own = whenever_id.and_then(|id| self.hold_starts.get(&(waker_id, id)));
        let start = match own {
            Some(start) => *start,
            None => self
                .hold_starts
                .iter()
                .filter(|((waker, _), _)| *waker == waker_id)
                .filter_map(|(_, start)| *start)
                .min(),
        };
        start
            .map_or(self.replay_from, |start| start.max(self.replay_from))
            .saturating_sub(self.base)
    }

    /// Keep only emissions that a setup hold may still replay. Live sinks
    /// already own their queued events, so they do not pin the history.
    // Cost: O(e + h), e = discarded emits, h = setup holds.
    fn trim_plain(&mut self) {
        if !self.plain {
            return;
        }
        let oldest = self
            .hold_starts
            .values()
            .flatten()
            .copied()
            .min()
            .unwrap_or(self.emitted_count)
            .max(self.base);
        let drop_count = oldest.saturating_sub(self.base).min(self.emitted.len());
        self.emitted.drain(..drop_count);
        self.emitted_seq.drain(..drop_count);
        self.base += drop_count;
    }

    /// Drop `waker_id`'s setup holds, or only the one `whenever_id` took; the
    /// last one out runs a deferred reset.
    // Cost: O(h + e), h = setup holds, e = buffered emits.
    fn release_setup_hold(&mut self, waker_id: usize, whenever_id: Option<u64>) {
        self.hold_starts.retain(|(waker, id), _| {
            *waker != waker_id || whenever_id.is_some_and(|released| *id != released)
        });
        if !self.hold_starts.keys().any(|(waker, _)| *waker == waker_id) {
            self.setup_holds.retain(|w| w.id() != waker_id);
        }
        if self.reset_deferred && self.setup_holds.is_empty() && self.tap_setups == 0 {
            self.reset_terminal();
        } else {
            self.trim_plain();
        }
    }

    /// Push one event to every registered sink at `seq` (under the registry
    /// lock, which the caller holds), returning the sinks whose react consumes
    /// synchronously on another thread: the producer waits for those with
    /// [`await_sink_delivery`] once it has released the lock.
    // Cost: O(k), k = registered sinks.
    fn push_to_sinks(
        &self,
        seq: u64,
        event: impl Fn() -> crate::value::waker::SinkEvent,
    ) -> Vec<crate::value::waker::ReactWaker> {
        let mut waits: Vec<_> = self
            .sinks
            .iter()
            .filter(|s| s.waker.push_sync(s.key, event(), seq))
            .map(|s| s.waker.clone())
            .collect();
        waits.extend(
            self.setup_holds
                .iter()
                .filter(|w| w.holds_producer())
                .cloned(),
        );
        waits
    }
}

/// Keeps the terminal state and the emits of an on-demand supply's emitter
/// readable while its tap is being set up. The producer may finish on another
/// thread at any point of the setup, and `.done` resets the supplier right
/// after running the callbacks registered so far: without the hold the setup
/// would find a live-looking supplier with no history, and the values, `done`
/// and `closing` it has not wired yet would be lost.
pub(crate) struct TapSetupHold(u64);

impl TapSetupHold {
    // Cost: O(1) plus the registry lock.
    pub(crate) fn new(supplier_id: u64) -> Self {
        if let Ok(mut map) = supplier_state_map().lock() {
            map.entry(supplier_id).or_default().tap_setups += 1;
        }
        TapSetupHold(supplier_id)
    }
}

impl Drop for TapSetupHold {
    // Cost: O(1), or O(e) for a reset that waited, e = buffered emits.
    fn drop(&mut self) {
        if let Ok(mut map) = supplier_state_map().lock()
            && let Some(state) = map.get_mut(&self.0)
        {
            state.tap_setups = state.tap_setups.saturating_sub(1);
            if state.reset_deferred {
                state.reset_terminal();
            }
        }
    }
}

/// `supplier_id` was made for one subscriber, a react's `whenever`, and its
/// source is about to be tapped. The source may emit and finish on another
/// thread before the react subscribes: keep both until then.
// Cost: O(1).
pub(crate) fn supplier_keep_until_subscribed(supplier_id: u64) {
    if let Ok(mut map) = supplier_state_map().lock() {
        map.entry(supplier_id).or_default().awaits_subscriber = true;
    }
}

/// Does the emitter of an on-demand supply whose body has returned still have
/// something to deliver: values or a quit from another thread, or an end that
/// has not come yet?
// Cost: O(1).
pub(crate) fn supplier_awaits_delivery(supplier_id: u64) -> bool {
    supplier_state_map().lock().is_ok_and(|map| {
        map.get(&supplier_id)
            .is_none_or(|s| !s.done || s.quit_reason.is_some() || !s.emitted.is_empty())
    })
}

/// A `react` body's `whenever` tapped `supplier_id`: hold its producers until
/// the drive loop registers the sink (see `SupplierRuntimeState::setup_holds`).
pub(crate) fn supplier_add_setup_hold(
    supplier_id: u64,
    waker: &crate::value::waker::ReactWaker,
    whenever_id: u64,
    preserving: bool,
) {
    if let Ok(mut map) = supplier_state_map().lock() {
        let state = map.entry(supplier_id).or_default();
        if !state.setup_holds.iter().any(|w| w.id() == waker.id()) {
            state.setup_holds.push(waker.clone());
        }
        // A `Supplier::Preserving` keeps what was emitted before its first
        // tap for that tap; only a plain `Supplier` drops it.
        let start = (!preserving).then_some(state.emitted_count);
        state
            .hold_starts
            .insert((waker.id(), whenever_id), start);
    }
}

pub(crate) fn supplier_remove_setup_hold(supplier_id: u64, waker_id: usize) {
    if let Ok(mut map) = supplier_state_map().lock()
        && let Some(state) = map.get_mut(&supplier_id)
    {
        state.release_setup_hold(waker_id, None);
    }
}

/// A live `Supplier` delivers synchronously: `emit`/`done`/`quit` return only
/// after every react tapping it has run its handler (#11268, see
/// `ReactWaker::await_delivery`). Must be called without the registry lock.
// Cost: O(k), k = synchronous sinks, each waiting for its react's handler.
fn await_sink_delivery(wakers: Vec<crate::value::waker::ReactWaker>, seq: u64) {
    for waker in wakers {
        waker.await_delivery(seq);
    }
}

#[derive(Debug)]
struct SupplierSink {
    sink_id: u64,
    /// The consumer-side subscription index this sink feeds.
    key: usize,
    waker: crate::value::waker::ReactWaker,
}

type SupplierStateMap = std::sync::Mutex<HashMap<u64, SupplierRuntimeState>>;

fn supplier_state_map() -> &'static SupplierStateMap {
    static MAP: OnceLock<SupplierStateMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

pub(in crate::runtime) fn supplier_id_from_attrs(attributes: &AttrMap) -> Option<u64> {
    match attributes.get("supplier_id").and_then(|v| v.as_int()) {
        Some(id) if id > 0 => Some(id as u64),
        _ => None,
    }
}

/// Register a push sink on a supplier: replay everything a fresh polling
/// subscription would have observed (the buffered values, then a pending
/// done/quit), then subscribe the waker to all future emit/done/quit events.
/// Replay and subscription happen under one lock acquisition, so no event can
/// fall between them. `replay` controls whether buffered values are included;
/// a live Supply's `.list` subscribes only to future emissions. Returns a sink
/// id for `supplier_sink_unregister`.
pub(crate) fn supplier_sink_register(
    supplier_id: u64,
    key: usize,
    waker: &crate::value::waker::ReactWaker,
    replay: bool,
) -> u64 {
    let sink_id = next_sink_id();
    if let Ok(mut map) = supplier_state_map().lock() {
        let state = map.entry(supplier_id).or_default();
        if replay {
            let start = state.replay_start(waker.id(), None);
            for (i, v) in state.emitted.iter().enumerate().skip(start) {
                let seq = state.emitted_seq.get(i).copied().unwrap_or(0);
                waker.push_at(key, crate::value::waker::SinkEvent::Emit(v.clone()), seq);
            }
        }
        let terminal_seq = state
            .terminal_seq
            .unwrap_or_else(|| state.emitted_seq.last().map(|s| s + 1).unwrap_or(0));
        if let Some(reason) = &state.quit_reason {
            waker.push_at(
                key,
                crate::value::waker::SinkEvent::Quit(reason.clone()),
                terminal_seq,
            );
        } else if state.done {
            waker.push_at(key, crate::value::waker::SinkEvent::Done, terminal_seq);
        }
        state.subscribed();
        state.release_setup_hold(waker.id(), None);
        state.sinks.push(SupplierSink {
            sink_id,
            key,
            waker: waker.clone(),
        });
    }
    sink_id
}

/// Register push sinks on several suppliers at once, replaying their buffered
/// events **merged in global emit order** rather than one supplier's whole
/// buffer at a time.
///
/// A single [`supplier_sink_register`] replays exactly one supplier's buffer,
/// so registering N sibling derived supplies (e.g. two `whenever $s.grep(...)`)
/// one after another emits `p1,p2,p3` then `n1,n2,n3` — losing the interleaved
/// order the values were actually emitted in. That is only observable when a
/// producer (a `whenever start { emit … }` thread) races ahead of the react
/// drive loop's sink registration and buffers values before the sinks exist
/// (PLAN.md 8.19). By holding the registry lock across every subscribe, reading
/// each buffer with its per-value [`next_emit_seq`] stamp, then replaying the
/// combined set sorted by that stamp, sibling supplies interleave in true emit
/// order. Future live emits (pushed after this returns) are naturally later.
///
/// `regs` is `(supplier_id, consumer key, whenever id)`; returns `(supplier_id, sink_id)`
/// pairs for [`supplier_sink_unregister`].
pub(crate) fn supplier_sinks_register_batch(
    regs: &[(u64, usize, Option<u64>)],
    waker: &crate::value::waker::ReactWaker,
) -> Vec<(u64, u64)> {
    let mut sink_ids = Vec::with_capacity(regs.len());
    let mut replay: Vec<(u64, usize, crate::value::waker::SinkEvent)> = Vec::new();
    if let Ok(mut map) = supplier_state_map().lock() {
        for &(supplier_id, key, whenever_id) in regs {
            let sink_id = next_sink_id();
            let state = map.entry(supplier_id).or_default();
            let start = state.replay_start(waker.id(), whenever_id);
            for (i, v) in state.emitted.iter().enumerate().skip(start) {
                let seq = state.emitted_seq.get(i).copied().unwrap_or(0);
                replay.push((seq, key, crate::value::waker::SinkEvent::Emit(v.clone())));
            }
            // A terminal event follows all of this supplier's own emits; give it
            // the recorded terminal sequence (or, defensively, one past the last
            // buffered emit) so it sorts after them but relative to siblings.
            if state.quit_reason.is_some() || state.done {
                let seq = state
                    .terminal_seq
                    .unwrap_or_else(|| state.emitted_seq.last().map(|s| s + 1).unwrap_or(0));
                let event = if let Some(reason) = &state.quit_reason {
                    crate::value::waker::SinkEvent::Quit(reason.clone())
                } else {
                    crate::value::waker::SinkEvent::Done
                };
                replay.push((seq, key, event));
            }
            state.sinks.push(SupplierSink {
                sink_id,
                key,
                waker: waker.clone(),
            });
            sink_ids.push((supplier_id, sink_id));
        }
        // Only now: a hold pins the history that a later entry of `regs` on the
        // same supplier still replays, and its terminal event.
        for &(supplier_id, _, whenever_id) in regs {
            if let Some(state) = map.get_mut(&supplier_id) {
                state.subscribed();
                if let Some(whenever_id) = whenever_id {
                    state.release_setup_hold(waker.id(), Some(whenever_id));
                }
            }
        }
        // Stable sort keeps same-sequence ties in registration order.
        replay.sort_by_key(|(seq, _, _)| *seq);
        for (seq, key, event) in replay {
            waker.push_at(key, event, seq);
        }
    }
    sink_ids
}

/// Whether a push sink (a react `whenever` subscribed to the supplier) is
/// listening on it.
// Cost: O(1).
pub(in crate::runtime) fn supplier_has_sinks(supplier_id: u64) -> bool {
    supplier_state_map()
        .lock()
        .is_ok_and(|map| map.get(&supplier_id).is_some_and(|s| !s.sinks.is_empty()))
}

pub(crate) fn supplier_sink_unregister(supplier_id: u64, sink_id: u64) {
    if let Ok(mut map) = supplier_state_map().lock()
        && let Some(state) = map.get_mut(&supplier_id)
    {
        let had_sinks = !state.sinks.is_empty();
        state.sinks.retain(|s| s.sink_id != sink_id);
        if had_sinks && state.sinks.is_empty() {
            state.replay_from = state.emitted_count;
            state.trim_plain();
        }
    }
}

// Cost: O(n), n = emitted values collected before completion.
pub(crate) fn collect_supplier_values(
    supplier_id: u64,
    mut items: Vec<Value>,
    replay: bool,
    wait_until_done: bool,
) -> Result<Vec<Value>, RuntimeError> {
    use crate::value::waker::{ReactWaker, SinkEvent};

    let waker = ReactWaker::new();
    let sink_id = supplier_sink_register(supplier_id, 0, &waker, replay);
    let collected: Result<(), RuntimeError> = 'collect: loop {
        for (_, event, _) in waker.drain() {
            match event {
                SinkEvent::Emit(value) => items.push(value),
                SinkEvent::Quit(reason) => {
                    let mut err = RuntimeError::new(reason.to_string_value());
                    err.exception = Some(Box::new(reason));
                    break 'collect Err(err);
                }
                SinkEvent::Done => break 'collect Ok(()),
            }
        }
        if !wait_until_done {
            break Ok(());
        }
        waker.wait_activity(std::time::Duration::from_millis(100));
    };
    supplier_sink_unregister(supplier_id, sink_id);
    collected?;
    Ok(items)
}

/// A supplier's emit count, done flag and quit reason, without copying the
/// values it emitted (which [`supplier_snapshot`] clones).
// Cost: O(1) plus the registry lock.
pub(crate) fn supplier_status(supplier_id: u64) -> (usize, bool, Option<Value>) {
    if let Ok(mut map) = supplier_state_map().lock() {
        let state = map.entry(supplier_id).or_default();
        (state.emitted_count, state.done, state.quit_reason.clone())
    } else {
        (0, false, None)
    }
}

/// The last value a supplier emitted, if it emitted any.
// Cost: O(1) plus the registry lock.
pub(crate) fn supplier_last_emitted(supplier_id: u64) -> Option<Value> {
    let map = supplier_state_map().lock().ok()?;
    map.get(&supplier_id)?.last_emitted.clone()
}

/// A supplier's emitted values, done flag and quit reason.
// Cost: O(n), n = values emitted so far (copied).
pub(crate) fn supplier_snapshot(supplier_id: u64) -> (Vec<Value>, bool, Option<Value>) {
    if let Ok(mut map) = supplier_state_map().lock() {
        let state = map.entry(supplier_id).or_default();
        (state.emitted.clone(), state.done, state.quit_reason.clone())
    } else {
        (Vec::new(), false, None)
    }
}

/// Enumerate every `Value` (and `Value`-wrapped async node) held live by the
/// process-global supply/promise registries defined in *this* module, for GC
/// root enumeration (`Interpreter::visit_roots`; design doc §3.4 / §11 step 7).
///
/// These registries are GC **root containers**, not GC-managed nodes: the
/// collector never frees them, it only needs to see the `Value`s / async nodes
/// they keep reachable so a supply-held `Promise`/`Channel`/callback closure is
/// not misjudged as garbage. `Value::promise` wrapping a `SharedPromise` (etc.)
/// is created transiently just to feed the visitor — it is not retained.
///
/// The blocking `.lock()` matches `visit_roots`' `shared_vars` read: a
/// root-enumeration pass runs at a re-entry boundary (design doc §1.2) where no
/// thread holds these locks, and skipping a contended lock would be *unsound*
/// (a live root could be missed), so we must not `try_lock`-and-skip.
#[allow(dead_code)] // live once a collector consumes `visit_roots` (step 8)
pub(in crate::runtime) fn visit_supply_state_roots(visitor: &mut dyn crate::gc::RootVisitor) {
    super::supply_derive_dedup::visit_dedup_roots(visitor);
    super::supply_derive_buffer::visit_buffer_roots(visitor);
    super::supply_derive_multi::visit_multi_roots(visitor);
    super::supply_derive_classify::visit_classify_roots(visitor);
    if let Ok(map) = supply_taps_map().lock() {
        for taps in map.values() {
            for tap in taps {
                visitor.visit_value(&tap.callback);
                tap.done.iter().for_each(|v| visitor.visit_value(v));
                tap.quit.iter().for_each(|v| visitor.visit_value(v));
            }
        }
    }
    if let Ok(map) = promise_combinator_map().lock() {
        for (_, promises) in map.values() {
            for p in promises {
                visitor.visit_value(&Value::promise(p.clone()));
            }
        }
    }
    if let Ok(map) = supplier_state_map().lock() {
        for state in map.values() {
            for v in &state.emitted {
                visitor.visit_value(v);
            }
            if let Some(reason) = &state.quit_reason {
                visitor.visit_value(reason);
            }
            for p in &state.pending_promises {
                visitor.visit_value(&Value::promise(p.clone()));
            }
            for s in &state.sinks {
                s.waker.visit_roots(visitor);
            }
            for w in &state.setup_holds {
                w.visit_roots(visitor);
            }
        }
    }
}

pub(crate) fn split_supply_chunks_into_lines(chunks: &[Value], chomp: bool) -> Vec<Value> {
    let mut combined = String::new();
    for chunk in chunks {
        combined.push_str(&chunk.to_string_value());
    }
    crate::builtins::split_lines_with_chomp(&combined, chomp)
        .into_iter()
        .map(Value::str)
        .collect()
}

pub(super) fn take_complete_lines_from_buffer(
    buffer: &mut String,
    chomp: bool,
    flush: bool,
) -> Vec<String> {
    let mut out = Vec::new();
    let mut start = 0usize;
    while let Some((at, len)) = crate::value::split_lines::next_line_break(buffer, start) {
        // A `\r` at the end may be the first half of a `\r\n` still to come.
        if !flush && at + len == buffer.len() && buffer.ends_with('\r') {
            break;
        }
        let end = if chomp { at } else { at + len };
        out.push(buffer[start..end].to_string());
        start = at + len;
    }
    let remaining = buffer[start..].to_string();
    *buffer = remaining;
    if flush && !buffer.is_empty() {
        out.push(std::mem::take(buffer));
    }
    out
}

pub(crate) fn supplier_register_promise(supplier_id: u64, promise: SharedPromise) {
    if let Ok(mut map) = supplier_state_map().lock() {
        let state = map.entry(supplier_id).or_default();
        if let Some(reason) = state.quit_reason.clone() {
            promise.break_with(reason, String::new(), String::new());
        } else if state.done {
            let result = state.last_emitted.clone().unwrap_or(Value::NIL);
            promise.keep(result, String::new(), String::new());
        } else {
            state.pending_promises.push(promise);
        }
    }
}

pub(in crate::runtime) fn supplier_emit(supplier_id: u64, value: Value) {
    if let Some(pending) = supplier_emit_push(supplier_id, value) {
        pending.await_delivery();
    }
}

/// Whether an emission on `supplier_id` could be consumed synchronously by a
/// listening `react` right now (see [`super::emit_scope`]).
// Cost: O(1).
pub(in crate::runtime) fn supplier_has_listeners(supplier_id: u64) -> bool {
    supplier_state_map().lock().is_ok_and(|map| {
        map.get(&supplier_id)
            .is_some_and(|s| !s.sinks.is_empty() || !s.setup_holds.is_empty())
    })
}

/// Sinks an emission was pushed to, still to be waited on.
pub(in crate::runtime) struct PendingSinkDelivery {
    wakers: Vec<crate::value::waker::ReactWaker>,
    seq: u64,
}

impl PendingSinkDelivery {
    /// Block until every sink has taken the emission.
    // Cost: O(s) wakeups awaited, s = the sinks the emission was pushed to.
    pub(in crate::runtime) fn await_delivery(self) {
        await_sink_delivery(self.wakers, self.seq);
        super::emit_scope::discard(self.seq);
    }
}

/// Record `value` as emitted and push it to the supplier's sinks, without
/// waiting for them. `None` when the supplier already terminated.
// Cost: O(s + 1), s = the sinks of the supplier.
pub(in crate::runtime) fn supplier_emit_push(
    supplier_id: u64,
    value: Value,
) -> Option<PendingSinkDelivery> {
    let Ok(mut map) = supplier_state_map().lock() else {
        super::emit_scope::unstage();
        return None;
    };
    let state = map.entry(supplier_id).or_default();
    if state.done || state.quit_reason.is_some() {
        super::emit_scope::unstage();
        return None;
    }
    let seq = next_emit_seq();
    // Before the push: a consumer may drain the event the moment it is queued.
    super::emit_scope::publish(seq);
    let wakers = state.push_to_sinks(seq, || crate::value::waker::SinkEvent::Emit(value.clone()));
    if wakers.is_empty() {
        super::emit_scope::discard(seq);
    }
    state.emitted.push(value);
    state.emitted_seq.push(seq);
    state.last_emitted = state.emitted.last().cloned();
    state.emitted_count += 1;
    Some(PendingSinkDelivery { wakers, seq })
}

/// Mark the supply block whose emitter is `supplier_id` terminated; `true`
/// when it was not already, i.e. when this is the terminal event to deliver.
// Cost: O(1).
pub(in crate::runtime) fn supplier_mark_block_terminated(supplier_id: u64) -> bool {
    supplier_state_map().lock().is_ok_and(|mut map| {
        let state = map.entry(supplier_id).or_default();
        !std::mem::replace(&mut state.block_terminated, true)
    })
}

/// Record that the supply block whose emitter is `supplier_id` was closed or
/// has quit.
// Cost: O(1).
pub(in crate::runtime) fn supplier_mark_block_closed(supplier_id: u64) {
    if let Ok(mut map) = supplier_state_map().lock() {
        map.entry(supplier_id).or_default().block_closed = true;
    }
}

/// Record that the supply block whose emitter is `supplier_id` has its only
/// `whenever` as its last statement. Rakudo runs such a block by a simpler
/// road (`SUPPLY-ONE-WHENEVER`), which tears it down before its `done`.
// Cost: O(1).
pub(in crate::runtime) fn supplier_mark_closes_first(supplier_id: u64) {
    if let Ok(mut map) = supplier_state_map().lock() {
        map.entry(supplier_id).or_default().closes_first = true;
    }
}

/// Record how the latest `whenever` of the block of `supplier_id` ended: by
/// `last` in its body, or otherwise.
// Cost: O(1).
pub(crate) fn supplier_note_whenever_end(supplier_id: u64, by_last: bool) {
    if let Ok(mut map) = supplier_state_map().lock() {
        map.entry(supplier_id).or_default().ended_by_last = by_last;
    }
}

/// Does the supply block whose emitter is `supplier_id` have its only
/// `whenever` as its last statement?
// Cost: O(1).
pub(in crate::runtime) fn supplier_has_one_whenever(supplier_id: u64) -> bool {
    supplier_state_map()
        .lock()
        .is_ok_and(|map| map.get(&supplier_id).is_some_and(|s| s.closes_first))
}

/// Does the supply block whose emitter is `supplier_id` run its CLOSE phasers
/// before it reports the `done` its `whenever`s bring about?
// Cost: O(1).
pub(crate) fn supplier_closes_first(supplier_id: u64) -> bool {
    supplier_state_map().lock().is_ok_and(|map| {
        map.get(&supplier_id)
            .is_some_and(|s| s.closes_first || s.ended_by_last)
    })
}

/// Was the supply block whose emitter is `supplier_id` closed, or did it quit?
// Cost: O(1).
pub(in crate::runtime) fn supplier_block_is_closed(supplier_id: u64) -> bool {
    supplier_state_map()
        .lock()
        .is_ok_and(|map| map.get(&supplier_id).is_some_and(|s| s.block_closed))
}

/// Mark a public, non-preserving Supplier and release history no longer held
/// for a pending react registration.
pub(in crate::runtime) fn supplier_mark_plain(supplier_id: u64) {
    if let Ok(mut map) = supplier_state_map().lock() {
        let state = map.entry(supplier_id).or_default();
        state.plain = true;
        state.trim_plain();
    }
}

pub(in crate::runtime) fn supplier_trim_plain(supplier_id: u64) {
    if let Ok(mut map) = supplier_state_map().lock()
        && let Some(state) = map.get_mut(&supplier_id)
    {
        state.trim_plain();
    }
}

/// `Supplier::Preserving`: take the buffered backlog (values emitted while no
/// tap was listening) and mark it consumed, so exactly one tap replays it.
pub(in crate::runtime) fn supplier_take_preserved_backlog(supplier_id: u64) -> Vec<Value> {
    if let Ok(mut map) = supplier_state_map().lock() {
        let state = map.entry(supplier_id).or_default();
        let start = state.preserved_consumed.saturating_sub(state.base).min(state.emitted.len());
        let backlog = state.emitted[start..].to_vec();
        state.preserved_consumed = state.emitted_count;
        backlog
    } else {
        Vec::new()
    }
}

/// `Supplier::Preserving`: whether values were emitted that no tap has
/// consumed yet.
// Cost: O(1).
pub(in crate::runtime) fn supplier_has_preserved_backlog(supplier_id: u64) -> bool {
    supplier_state_map().lock().is_ok_and(|map| {
        map.get(&supplier_id)
            .is_some_and(|state| state.preserved_consumed < state.emitted_count)
    })
}

/// `Supplier::Preserving`: record that `done` was delivered live, to a tap that
/// was already listening. The terminal event is part of the same replay list as
/// the buffered values, so once it has been delivered no later tap sees this
/// supply at all.
pub(in crate::runtime) fn supplier_mark_terminal_delivered(supplier_id: u64) {
    if let Ok(mut map) = supplier_state_map().lock() {
        map.entry(supplier_id)
            .or_default()
            .preserved_terminal_delivered = true;
    }
}

/// `Supplier::Preserving`: claim the preserved terminal event for the tap being
/// registered now. Returns true exactly once, for the first tap to replay it.
pub(in crate::runtime) fn supplier_take_preserved_terminal(supplier_id: u64) -> bool {
    if let Ok(mut map) = supplier_state_map().lock() {
        let state = map.entry(supplier_id).or_default();
        if !state.preserved_terminal_delivered {
            state.preserved_terminal_delivered = true;
            return true;
        }
    }
    false
}

/// `Supplier::Preserving`: a live tap just received the current emission, so
/// everything emitted so far no longer belongs to the buffered backlog.
pub(in crate::runtime) fn supplier_mark_preserved_consumed(supplier_id: u64) {
    if let Ok(mut map) = supplier_state_map().lock() {
        let state = map.entry(supplier_id).or_default();
        state.preserved_consumed = state.emitted_count;
    }
}

/// Run `register` unless the supplier is done, as one step with respect to
/// [`supplier_done`]: what it registers is in place before the flag is set, so
/// the thread that finishes the supplier finds it. Returns whether it ran.
///
/// `register` runs under the state registry's lock and may take the
/// subscription registry's (nothing takes the two in the other order).
// Cost: O(1) plus `register`.
pub(crate) fn unless_supplier_done(supplier_id: u64, register: impl FnOnce()) -> bool {
    let Ok(mut map) = supplier_state_map().lock() else {
        return false;
    };
    if map.entry(supplier_id).or_default().done {
        return false;
    }
    register();
    true
}

/// Mark the supplier done and wake its sinks and pending promises. Returns
/// `false` (and does nothing) when it had already terminated.
pub(crate) fn supplier_done(supplier_id: u64) -> bool {
    if let Ok(mut map) = supplier_state_map().lock() {
        let state = map.entry(supplier_id).or_default();
        if state.done || state.quit_reason.is_some() {
            return false;
        }
        state.done = true;
        let seq = next_emit_seq();
        state.terminal_seq = Some(seq);
        let waits = state.push_to_sinks(seq, || crate::value::waker::SinkEvent::Done);
        let result = state.last_emitted.clone().unwrap_or(Value::NIL);
        let pending = std::mem::take(&mut state.pending_promises);
        drop(map);
        // The reacts handle `done` (their LAST phasers, `whenever` completion)
        // before an `await` on the supply sees it end.
        await_sink_delivery(waits, seq);
        for promise in pending {
            promise.keep(result.clone(), String::new(), String::new());
        }
        return true;
    }
    false
}

/// Mark the supplier as done but return pending promises WITHOUT resolving them.
/// This allows callers to fire done callbacks before resolving promises, avoiding
/// a race where `await` on the promise returns before done callbacks run.
pub(in crate::runtime) fn supplier_done_deferred(
    supplier_id: u64,
) -> Vec<(crate::value::SharedPromise, Value)> {
    if let Ok(mut map) = supplier_state_map().lock() {
        let state = map.entry(supplier_id).or_default();
        if state.done || state.quit_reason.is_some() {
            return Vec::new();
        }
        state.done = true;
        let seq = next_emit_seq();
        state.terminal_seq = Some(seq);
        let waits = state.push_to_sinks(seq, || crate::value::waker::SinkEvent::Done);
        let result = state.last_emitted.clone().unwrap_or(Value::NIL);
        let pending = std::mem::take(&mut state.pending_promises);
        drop(map);
        await_sink_delivery(waits, seq);
        pending.into_iter().map(|p| (p, result.clone())).collect()
    } else {
        Vec::new()
    }
}

pub(crate) fn supplier_quit(supplier_id: u64, reason: Value) {
    if let Ok(mut map) = supplier_state_map().lock() {
        let state = map.entry(supplier_id).or_default();
        if state.done || state.quit_reason.is_some() {
            return;
        }
        state.quit_reason = Some(reason.clone());
        let seq = next_emit_seq();
        state.terminal_seq = Some(seq);
        let waits =
            state.push_to_sinks(seq, || crate::value::waker::SinkEvent::Quit(reason.clone()));
        let pending = std::mem::take(&mut state.pending_promises);
        drop(map);
        await_sink_delivery(waits, seq);
        for promise in pending {
            promise.break_with(reason.clone(), String::new(), String::new());
        }
    }
}

/// Reset the supplier state after done/quit so it can be reused.
pub(in crate::runtime) fn supplier_reset(supplier_id: u64) {
    if let Ok(mut map) = supplier_state_map().lock()
        && let Some(state) = map.get_mut(&supplier_id)
    {
        state.reset_terminal();
    }
}

/// Drop the state of a supplier nobody can reach any more.
// Cost: O(1).
pub(super) fn supplier_forget_state(supplier_id: u64) {
    let state = supplier_state_map()
        .lock()
        .ok()
        .and_then(|mut map| map.remove(&supplier_id));
    // Dropping its values can run user code; the registry is unlocked by now.
    drop(state);
}

/// Reset supplier state but preserve quit_reason and emitted values
/// so react can observe them.
pub(in crate::runtime) fn supplier_reset_keep_quit(supplier_id: u64) {
    if let Ok(mut map) = supplier_state_map().lock()
        && let Some(state) = map.get_mut(&supplier_id)
    {
        state.done = false;
    }
}

pub(in crate::runtime) fn next_supply_id() -> u64 {
    static COUNTER: AtomicU64 = AtomicU64::new(1);
    COUNTER.fetch_add(1, Ordering::Relaxed)
}

pub(in crate::runtime) fn next_async_socket_id() -> u64 {
    static COUNTER: AtomicU64 = AtomicU64::new(1);
    COUNTER.fetch_add(1, Ordering::Relaxed)
}

pub(in crate::runtime) fn next_async_listener_id() -> u64 {
    static COUNTER: AtomicU64 = AtomicU64::new(1);
    COUNTER.fetch_add(1, Ordering::Relaxed)
}

pub(in crate::runtime) fn register_async_listener(
    listener_id: u64,
    state: AsyncSocketListenerState,
) {
    if let Ok(mut map) = async_socket_listener_map().lock() {
        map.insert(listener_id, state);
    }
}

pub(in crate::runtime) fn close_async_listener(listener_id: u64) {
    if let Ok(mut map) = async_socket_listener_map().lock()
        && let Some(listener) = map.get_mut(&listener_id)
    {
        listener.closed = true;
    }
}

pub(crate) fn next_supplier_id() -> u64 {
    static COUNTER: AtomicU64 = AtomicU64::new(1);
    COUNTER.fetch_add(1, Ordering::Relaxed)
}

/// A `whenever` registered the supply `supply_id` as its source: its tap comes
/// when the enclosing block's body returns, so a source that starts at the
/// first tap (a filesystem watcher) starts now, as under rakudo's immediate
/// tap (#16198).
// Cost: O(1) (one registry probe).
pub(in crate::runtime) fn note_whenever_source_registered(supply_id: u64) {
    if let Ok(map) = supply_channel_map().lock()
        && let Some(rx) = map.get(&supply_id)
    {
        rx.note_pending_tap();
    }
}

// Cost: O(1) amortized.
pub(in crate::runtime) fn register_supply_tap(supply_id: u64, tap: SupplyTap) {
    if let Ok(mut map) = supply_taps_map().lock() {
        map.entry(supply_id).or_default().push(tap);
    }
}

/// The taps registered on `supply_id`, oldest first.
// Cost: O(t), t = the taps.
pub(in crate::runtime) fn supply_taps(supply_id: u64) -> Vec<SupplyTap> {
    supply_taps_map()
        .lock()
        .ok()
        .and_then(|map| map.get(&supply_id).cloned())
        .unwrap_or_default()
}

/// Whether anything has tapped `supply_id`.
// Cost: O(1).
pub(in crate::runtime) fn supply_has_taps(supply_id: u64) -> bool {
    supply_taps_map()
        .lock()
        .is_ok_and(|map| map.get(&supply_id).is_some_and(|taps| !taps.is_empty()))
}

pub(in crate::runtime) fn set_supply_collected_output(supply_id: u64, output: String) {
    if let Ok(mut map) = supply_collected_map().lock() {
        map.insert(supply_id, output);
    }
}

pub(in crate::runtime) fn get_supply_collected_output(supply_id: u64) -> Option<String> {
    supply_collected_map()
        .lock()
        .ok()
        .and_then(|map| map.get(&supply_id).cloned())
}

/// Store the raw (undecoded) bytes read from a Proc::Async output stream, so the
/// `await`-time replay can decode them with the stream's effective encoding
/// (which may be `latin-1`/`utf-8` set on the constructor or per-`stdout`/`stderr`
/// tap). Keyed by the output Supply's `supply_id`.
pub(in crate::runtime) fn set_supply_collected_bytes(supply_id: u64, bytes: Vec<u8>) {
    if let Ok(mut map) = supply_collected_bytes_map().lock() {
        map.insert(supply_id, bytes);
    }
}

pub(in crate::runtime) fn take_supply_collected_bytes(supply_id: u64) -> Option<Vec<u8>> {
    supply_collected_bytes_map()
        .lock()
        .ok()
        .and_then(|mut map| map.remove(&supply_id))
}

/// Once-guard for the await/result-time Proc::Async tap replay. Returns `true`
/// only the first time it is called for a given output-supply id: `await
/// $p.start` followed by `.result` (or a second `await`) must not deliver the
/// same collected output to the registered taps again.
pub(in crate::runtime) fn mark_supply_replayed(supply_id: u64) -> bool {
    type ReplayedSet = std::sync::Mutex<std::collections::HashSet<u64>>;
    fn replayed_set() -> &'static ReplayedSet {
        static SET: OnceLock<ReplayedSet> = OnceLock::new();
        SET.get_or_init(|| std::sync::Mutex::new(std::collections::HashSet::new()))
    }
    replayed_set()
        .lock()
        .map(|mut set| set.insert(supply_id))
        .unwrap_or(false)
}

/// Marks a Proc::Async output supply (stdout, stderr, or the merged `.Supply`)
/// as having a *live* consumer of its event channel: a `.tap()` registered
/// before `.start()` whose act-loop pump streams each chunk as it arrives (see
/// `todo/tickets/procasync-stdout-is-not-incremental.md`), or the react drive
/// loop, which takes the channel and dispatches to the `whenever` body itself.
/// The await/result-time `replay_proc_output` / `replay_proc_taps` consult this
/// to skip redelivering the same output a second time once the child exits: the
/// live consumer already delivered every chunk (and `done`/`quit`) inline.
/// Normally set by [`take_supply_channel`], which is where ownership moves.
pub(in crate::runtime) fn mark_supply_live_tapped(supply_id: u64) {
    if let Ok(mut set) = live_tapped_set().lock() {
        set.insert(supply_id);
    }
}

/// Whether [`mark_supply_live_tapped`] was ever called for `supply_id`.
pub(in crate::runtime) fn is_supply_live_tapped(supply_id: u64) -> bool {
    live_tapped_set()
        .lock()
        .map(|set| set.contains(&supply_id))
        .unwrap_or(false)
}

fn live_tapped_set() -> &'static std::sync::Mutex<std::collections::HashSet<u64>> {
    static SET: OnceLock<std::sync::Mutex<std::collections::HashSet<u64>>> = OnceLock::new();
    SET.get_or_init(|| std::sync::Mutex::new(std::collections::HashSet::new()))
}

/// Record the effective decode encoding for a Proc::Async output Supply, as seen
/// at tap time (per-tap `:enc` overrides the constructor `:enc`).
pub(in crate::runtime) fn set_supply_enc(supply_id: u64, enc: String) {
    if let Ok(mut map) = supply_enc_map().lock() {
        map.insert(supply_id, enc);
    }
}

pub(in crate::runtime) fn get_supply_enc(supply_id: u64) -> Option<String> {
    supply_enc_map()
        .lock()
        .ok()
        .and_then(|map| map.get(&supply_id).cloned())
}

pub(in crate::runtime) fn register_promise_combinator_sources(
    promise: &SharedPromise,
    kind: PromiseCombinator,
    sources: Vec<SharedPromise>,
) {
    if let Ok(mut map) = promise_combinator_map().lock() {
        map.insert(promise.id(), (kind, sources));
    }
}

pub(crate) fn take_promise_combinator_sources(
    promise: &SharedPromise,
) -> Option<(PromiseCombinator, Vec<SharedPromise>)> {
    if let Ok(mut map) = promise_combinator_map().lock() {
        map.remove(&promise.id())
    } else {
        None
    }
}

/// Global map of conn-id -> TcpStream for real async TCP connections
type TcpStreamMap = std::sync::Mutex<HashMap<u64, Arc<std::sync::Mutex<TcpStream>>>>;

fn tcp_stream_map() -> &'static TcpStreamMap {
    static MAP: OnceLock<TcpStreamMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

pub(in crate::runtime) fn register_tcp_stream(conn_id: u64, stream: TcpStream) {
    if let Ok(mut map) = tcp_stream_map().lock() {
        map.insert(conn_id, std::sync::Arc::new(std::sync::Mutex::new(stream)));
    }
}

pub(in crate::runtime) fn get_tcp_stream(conn_id: u64) -> Option<Arc<std::sync::Mutex<TcpStream>>> {
    tcp_stream_map()
        .lock()
        .ok()
        .and_then(|map| map.get(&conn_id).cloned())
}

pub(in crate::runtime) fn remove_tcp_stream(conn_id: u64) {
    if let Ok(mut map) = tcp_stream_map().lock() {
        map.remove(&conn_id);
    }
}

/// Map of `listener_id` -> `Arc<AtomicBool>` for signaling listener threads to stop
type ListenerClosedMap = std::sync::Mutex<HashMap<u64, Arc<AtomicBool>>>;

fn listener_closed_map() -> &'static ListenerClosedMap {
    static MAP: OnceLock<ListenerClosedMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

pub(in crate::runtime) fn register_listener_closed_flag(listener_id: u64, flag: Arc<AtomicBool>) {
    if let Ok(mut map) = listener_closed_map().lock() {
        map.insert(listener_id, flag);
    }
}

/// Map of `listener_id` -> `Arc<AtomicBool>` that the accept thread raises once it
/// has dropped the OS listener. `set_listener_closed` waits on it so closing a
/// Tap actually stops listening before it returns.
type ListenerStoppedMap = std::sync::Mutex<HashMap<u64, Arc<AtomicBool>>>;

fn listener_stopped_map() -> &'static ListenerStoppedMap {
    static MAP: OnceLock<ListenerStoppedMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

pub(in crate::runtime) fn register_listener_stopped_flag(listener_id: u64, flag: Arc<AtomicBool>) {
    if let Ok(mut map) = listener_stopped_map().lock() {
        map.insert(listener_id, flag);
    }
}

pub(in crate::runtime) fn set_listener_closed(listener_id: u64) {
    let mut closed_any = false;
    if let Ok(map) = listener_closed_map().lock()
        && let Some(flag) = map.get(&listener_id)
    {
        flag.store(true, Ordering::SeqCst);
        closed_any = true;
    }
    if !closed_any {
        return;
    }
    // The socket reactor notices the flag only when woken (#12968).
    crate::runtime::tcp_core::wake_listeners();
    // Closing a Tap must stop the listener *synchronously*: the OS socket stays
    // bound until the accept thread notices the flag and drops it, and until
    // then a `connect` to that port still succeeds (a real TCP connect, since
    // `dispatch_socket_async_connect` no longer requires an in-process
    // listener). Wait for the accept thread's acknowledgement, bounded so a
    // wedged thread cannot hang the interpreter.
    let stopped = listener_stopped_map()
        .lock()
        .ok()
        .and_then(|map| map.get(&listener_id).cloned());
    let Some(stopped) = stopped else { return };
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(2);
    while !stopped.load(Ordering::SeqCst) && std::time::Instant::now() < deadline {
        crate::gc::block_quiescent(|| std::thread::sleep(std::time::Duration::from_millis(1)));
    }
}

#[cfg(test)]
mod supplier_history_tests {
    use super::*;

    #[test]
    fn plain_supplier_releases_values_but_keeps_count_and_last() {
        let id = next_supplier_id();
        supplier_mark_plain(id);
        for n in 0..1_000 {
            supplier_emit(id, Value::int(n));
            supplier_trim_plain(id);
        }
        let mut map = supplier_state_map().lock().unwrap();
        let state = &map[&id];
        assert!(state.emitted.is_empty());
        assert!(state.emitted_seq.is_empty());
        assert_eq!(state.base, 1_000);
        assert_eq!(state.emitted_count, 1_000);
        assert_eq!(state.last_emitted.as_ref().and_then(Value::as_int), Some(999));
        map.remove(&id);
    }

    #[test]
    fn setup_hold_pins_only_its_replay_window() {
        let mut state = SupplierRuntimeState {
            plain: true,
            ..Default::default()
        };
        for n in 0..5 {
            state.emitted.push(Value::int(n));
            state.emitted_seq.push(n as u64);
            state.emitted_count += 1;
        }
        state.hold_starts.insert((1, 7), Some(2));
        state.hold_starts.insert((1, 8), Some(4));
        state.trim_plain();
        assert_eq!(state.base, 2);
        assert_eq!(state.replay_start(1, Some(7)), 0);
        assert_eq!(state.replay_start(1, Some(8)), 2);
        assert_eq!(state.replay_start(1, None), 0);
        assert_eq!(state.emitted.len(), 3);
        state.release_setup_hold(1, Some(7));
        assert_eq!(state.emitted.len(), 1);
        state.release_setup_hold(1, Some(8));
        assert!(state.emitted.is_empty());
        assert_eq!(state.base, 5);
    }
}

#[cfg(test)]
mod gc_root_tests {
    use super::*;
    use crate::value::ValueView;

    struct Collector {
        seen: Vec<String>,
    }

    impl crate::gc::RootVisitor for Collector {
        fn visit_value(&mut self, value: &Value) {
            if let ValueView::Str(s) = value.view() {
                self.seen.push(s.to_string());
            }
        }
    }

    #[test]
    fn visit_supply_state_roots_sees_emitted_values() {
        // A high, test-unique id avoids colliding with any other test that
        // shares this process-global registry (tests run in parallel).
        let supplier_id = 0xF00D_0001;
        let sentinel = "__gc_supply_state_root_sentinel__";
        supplier_emit(supplier_id, Value::str(sentinel.to_string()));

        let mut collector = Collector { seen: Vec::new() };
        visit_supply_state_roots(&mut collector);

        assert!(
            collector.seen.iter().any(|s| s == sentinel),
            "visit_supply_state_roots should enumerate the emitted sentinel"
        );

        // Leave the registry as we found it (empty for this id).
        supplier_reset(supplier_id);
        if let Ok(mut map) = supplier_state_map().lock() {
            map.remove(&supplier_id);
        }
    }
}
