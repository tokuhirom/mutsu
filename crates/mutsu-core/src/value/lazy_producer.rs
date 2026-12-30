//! One producer at a time per [`LazyList`] (#25710).
//!
//! Producing an element of a lazy list is several steps (read the position,
//! run user code, store the element, advance), and a running `gather` body
//! even moves the list's cache out for as long as it runs. A second thread
//! that arrived in between saw an empty list and took it for the end, or ran
//! the callback for the same position again. So a thread that produces takes
//! the list's *claim* first, and the others wait until it is released and then
//! look at the cache again.
//!
//! The claim is re-entrant: a generator that reads its own list goes on as it
//! did without claims.
//!
//! Waiting can never succeed in two cases:
//!
//! - Two threads that each hold the list the other one waits for. The wait
//!   that would close such a cycle is refused.
//! - The producer's user code is blocked on something the waiting thread has
//!   to do (it holds the `Lock` the callback wants). That cannot be told from
//!   a slow callback, so it ends by time: a waiter gives up once the producer
//!   has been blocked for [`BLOCKED_LIMIT`]. Only a list whose elements two
//!   threads can produce without losing any (a plain `map`/`grep` pipe, see
//!   [`LazyList::commit_pipe_step`]) allows that; the others keep waiting, as
//!   any lock would.

use super::{LazyList, Value};
use std::cell::Cell;
use std::collections::HashMap;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Condvar, LazyLock, Mutex, MutexGuard, PoisonError};
use std::time::{Duration, Instant};

/// How long a producer must have been blocked before a waiter stops waiting
/// for it.
const BLOCKED_LIMIT: Duration = Duration::from_secs(2);

/// The bit of [`ProducerClaim::owner`] that says a thread waits for it.
const AWAITED: u64 = 1;

thread_local! {
    /// This thread's number, shifted past [`AWAITED`]. Never 0.
    static ME: u64 = {
        static NEXT: AtomicU64 = AtomicU64::new(1);
        NEXT.fetch_add(1, Ordering::Relaxed) << 1
    };
    /// How many claims this thread holds.
    static HELD: Cell<usize> = const { Cell::new(0) };
}

#[derive(Default)]
struct Waits {
    /// Waiting thread -> the claim it waits for (its address, which is only
    /// compared) and the thread that holds it. An entry lives no longer than
    /// the holder's claim.
    waiting: HashMap<u64, (usize, u64)>,
}

static WAITS: LazyLock<Mutex<Waits>> = LazyLock::new(Mutex::default);
static RELEASED: Condvar = Condvar::new();

/// Threads that hold a claim and are blocked, and since when. Its own lock,
/// taken after [`WAITS`]: a blocking wait on [`WAITS`] ends with it held.
static BLOCKED: LazyLock<Mutex<HashMap<u64, Instant>>> = LazyLock::new(Mutex::default);

// Cost: O(1).
fn blocked() -> MutexGuard<'static, HashMap<u64, Instant>> {
    BLOCKED.lock().unwrap_or_else(PoisonError::into_inner)
}

// Cost: O(1).
fn waits() -> MutexGuard<'static, Waits> {
    WAITS.lock().unwrap_or_else(PoisonError::into_inner)
}

impl Waits {
    /// Whether `me` waiting for `owner` would close a cycle of waiting threads.
    // Cost: O(t), t = waiting threads (each step follows one edge).
    fn closes_cycle(&self, owner: u64, me: u64) -> bool {
        let mut current = owner;
        for _ in 0..=self.waiting.len() {
            if current == me {
                return true;
            }
            let Some((_, next)) = self.waiting.get(&current) else {
                return false;
            };
            current = *next;
        }
        false
    }
}

/// The claim of one list: which thread is producing its elements.
#[derive(Debug, Default)]
pub struct ProducerClaim {
    /// The producing thread's number, or 0; plus [`AWAITED`].
    owner: AtomicU64,
}

/// A held claim; dropping it lets the next thread produce.
#[must_use]
pub struct Producing<'a> {
    claim: &'a ProducerClaim,
}

/// The answer of [`ProducerClaim::claim`].
pub enum Claimed<'a> {
    /// This thread is the producer now.
    Producing(Producing<'a>),
    /// It already was, further up its call stack.
    Reentered,
    /// Waiting for the producer cannot succeed, or has taken too long.
    Stuck,
}

impl ProducerClaim {
    /// Become the producer, waiting while another thread is. `may_overtake`
    /// says that a producer blocked for long may be overtaken.
    // Cost: O(1) uncontended; a contended claim walks the waiting threads and
    // blocks until the producer is done.
    pub fn claim(&self, may_overtake: bool) -> Claimed<'_> {
        let me = ME.with(|me| *me);
        loop {
            let owner =
                match self
                    .owner
                    .compare_exchange(0, me, Ordering::Acquire, Ordering::Acquire)
                {
                    Ok(_) => {
                        HELD.with(|held| held.set(held.get() + 1));
                        return Claimed::Producing(Producing { claim: self });
                    }
                    Err(owner) => owner & !AWAITED,
                };
            if owner == me {
                return Claimed::Reentered;
            }
            if !self.wait_for(owner, me, may_overtake) {
                return Claimed::Stuck;
            }
        }
    }

    /// Wait until `owner` releases this claim. `false` when that cannot
    /// happen, or `owner` may be overtaken.
    // Cost: O(t), t = waiting threads, plus the wait.
    fn wait_for(&self, owner: u64, me: u64, may_overtake: bool) -> bool {
        let mut state = waits();
        // From here on the release has to take the lock held here.
        if self
            .owner
            .try_update(Ordering::Relaxed, Ordering::Relaxed, |now| {
                (now & !AWAITED == owner).then_some(now | AWAITED)
            })
            .is_err()
        {
            return true;
        }
        if state.closes_cycle(owner, me) {
            return false;
        }
        let address = std::ptr::from_ref(self) as usize;
        state.waiting.insert(me, (address, owner));
        drop(state);
        let overtakes = || {
            may_overtake
                && blocked()
                    .get(&owner)
                    .is_some_and(|since| since.elapsed() >= BLOCKED_LIMIT)
        };
        // `None`: single-threaded wasm, where no other thread will release it.
        let Some(mut state) = crate::gc::wait_until(&WAITS, &RELEASED, |state| {
            !state.waiting.contains_key(&me) || overtakes()
        }) else {
            waits().waiting.remove(&me);
            return false;
        };
        state.waiting.remove(&me).is_none()
    }
}

impl Drop for Producing<'_> {
    // Cost: O(1), or O(t) with t waiting threads.
    fn drop(&mut self) {
        HELD.with(|held| held.set(held.get() - 1));
        let me = ME.with(|me| *me);
        if self
            .claim
            .owner
            .compare_exchange(me, 0, Ordering::Release, Ordering::Relaxed)
            .is_ok()
        {
            return;
        }
        let address = std::ptr::from_ref(self.claim) as usize;
        let mut state = waits();
        self.claim.owner.store(0, Ordering::Release);
        state.waiting.retain(|_, (claim, _)| *claim != address);
        drop(state);
        RELEASED.notify_all();
    }
}

/// Run `f`, a blocking point, with this thread known as blocked when it is the
/// producer of some list.
// Cost: O(1) around `f`.
pub(crate) fn while_blocked<R>(f: impl FnOnce() -> R) -> R {
    struct Unblock(u64);
    impl Drop for Unblock {
        fn drop(&mut self) {
            blocked().remove(&self.0);
        }
    }
    // Without threads nobody waits (and wasm has no `Instant`).
    if cfg!(target_arch = "wasm32") || HELD.with(Cell::get) == 0 {
        return f();
    }
    let me = ME.with(|me| *me);
    let outermost = match blocked().entry(me) {
        std::collections::hash_map::Entry::Occupied(_) => false,
        std::collections::hash_map::Entry::Vacant(entry) => {
            entry.insert(Instant::now());
            true
        }
    };
    let _unblock = outermost.then(|| Unblock(me));
    f()
}

impl LazyList {
    /// Whether a second thread may produce elements while the producer is
    /// stuck: both run the callback for the same position, and
    /// [`Self::commit_pipe_step`] keeps the first answer.
    // Cost: O(1).
    fn may_overtake_producer(&self) -> bool {
        self.lazy_pipe.as_ref().is_some_and(|pipe| {
            pipe.lock()
                .unwrap_or_else(PoisonError::into_inner)
                .adaptor
                .is_none()
        }) && self.hyper_kind == super::HyperKind::Plain
    }

    /// Become the one thread that produces elements of this list, for as long
    /// as the answer lives. `Err` holds the message for a list that can never
    /// be produced this way.
    // Cost: O(1) uncontended; else as [`ProducerClaim::claim`].
    pub fn claim_producer(&self) -> Result<Option<Producing<'_>>, &'static str> {
        let may_overtake = self.may_overtake_producer();
        match self.producer.claim(may_overtake) {
            Claimed::Producing(claim) => Ok(Some(claim)),
            Claimed::Reentered => Ok(None),
            Claimed::Stuck if may_overtake => Ok(None),
            Claimed::Stuck => Err("Threads that produce the elements of lazy lists \
                 wait for each other's lists"),
        }
    }

    /// Store what a pipe's callback made of the source's element `source_idx`
    /// and move past it, unless another thread did so in the meantime.
    // Cost: O(k), k = produced elements.
    pub fn commit_pipe_step(
        &self,
        source_idx: usize,
        produced: Vec<Value>,
        pending_slip: Option<Value>,
    ) {
        let Some(pipe) = self.lazy_pipe.as_ref() else {
            return;
        };
        let mut cache = self.cache.lock().unwrap_or_else(PoisonError::into_inner);
        let mut spec = pipe.lock().unwrap_or_else(PoisonError::into_inner);
        if spec.source_idx != source_idx {
            return;
        }
        spec.source_idx = source_idx + 1;
        spec.pending_slip = pending_slip.map(|slipped| (slipped, 0));
        cache.get_or_insert_with(Vec::new).extend(produced);
    }

    /// End a pipe whose source has no element `source_idx`, or whose callback
    /// said `last` for it. `false` when another thread got past that element.
    // Cost: O(1).
    pub fn end_pipe_at(&self, source_idx: usize) -> bool {
        self.lazy_pipe.as_ref().is_none_or(|pipe| {
            let mut spec = pipe.lock().unwrap_or_else(PoisonError::into_inner);
            let here = spec.source_idx == source_idx;
            spec.done |= here;
            here
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Arc;

    #[test]
    fn a_claim_is_reentrant_and_released() {
        let claim = ProducerClaim::default();
        let Claimed::Producing(held) = claim.claim(false) else {
            panic!("free claim refused");
        };
        assert!(matches!(claim.claim(false), Claimed::Reentered));
        drop(held);
        assert!(matches!(claim.claim(false), Claimed::Producing(_)));
    }

    #[test]
    fn a_second_thread_waits_for_the_first() {
        crate::gc::test_support::install_inline_scheduler();
        let claim = Arc::new(ProducerClaim::default());
        let done = Arc::new(AtomicU64::new(0));
        let held = claim.claim(false);
        let other = std::thread::spawn({
            let (claim, done) = (Arc::clone(&claim), Arc::clone(&done));
            move || {
                let _held = claim.claim(false);
                done.load(Ordering::SeqCst)
            }
        });
        std::thread::sleep(Duration::from_millis(50));
        done.store(1, Ordering::SeqCst);
        drop(held);
        assert_eq!(other.join().ok(), Some(1));
    }

    #[test]
    fn a_cycle_of_waits_is_refused() {
        crate::gc::test_support::install_inline_scheduler();
        let claims = Arc::new([ProducerClaim::default(), ProducerClaim::default()]);
        let both_held = Arc::new(std::sync::Barrier::new(2));
        let threads = [0, 1].map(|own| {
            let (claims, both_held) = (Arc::clone(&claims), Arc::clone(&both_held));
            std::thread::spawn(move || {
                let _held = claims[own].claim(false);
                both_held.wait();
                matches!(claims[1 - own].claim(false), Claimed::Stuck)
            })
        });
        // The wait that would close the cycle is refused, and the other one
        // ends when the refused thread lets go.
        let stuck = threads.map(|thread| thread.join().ok());
        assert!(stuck == [Some(true), Some(false)] || stuck == [Some(false), Some(true)]);
    }
}
