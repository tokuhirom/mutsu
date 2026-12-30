//! Per-site memo for a bareword term that names its own type object
//! (ADR-0121 D3; `P` in `P.new(...)`, `Int` in `$x ~~ Int`).
//!
//! `OpCode::GetBareWord` resolves its name at run time through the whole
//! term-resolution chain on every execution: ~2,100 instructions for a plain
//! class name, more than a tenth of what `P.new(x => 1, y => 2)` costs. rakudo
//! resolves the name at compile time. A name that resolved to the type object
//! of its own spelling keeps resolving to it until a declaration changes, so
//! the chunk remembers the answer for one registry write generation, one word
//! per string constant (a site is a `GetBareWord` of that constant).
//!
//! What the memo may assume, and what it re-checks on every hit, is decided
//! by the reader (`Interpreter::exec_get_bare_word_op`); this type only stores
//! `(generation, value, context)`: the type object, or a package-qualified enum
//! value (`Order::Less`), which names one immutable value just as stably. A
//! type object found relative to the running package (`Cell` read in
//! `unit module M` naming `M::Cell`) also carries the [`SiteContext`] it was
//! resolved under, and is answered only under an equal one.

use crate::symbol::Symbol;
use crate::value::Value;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Mutex, OnceLock};

/// The packages a bare name was resolved relative to (the running method's
/// class, the scope's lexical package, the frame's package, the current
/// package, the frame's lexical package): see
/// `Interpreter::running_package_context`.
pub type SiteContext = [Option<Symbol>; 5];

/// One site's memo: the generation it was resolved under, the value, and the
/// running-package context a package-relative answer depends on.
type Word = Mutex<Option<(u64, Value, Option<SiteContext>)>>;

/// One memo per string constant of a chunk, plus one fact about the chunk
/// the reader asks on every hit of a lexical-type memo: whether the chunk
/// declares no type of its own (see `Interpreter::exec_get_bare_word_op`).
#[derive(Debug, Default)]
pub struct BarewordSiteCaches(
    OnceLock<Box<[Word]>>,
    OnceLock<bool>,
    OnceLock<Box<[Mutex<Option<u64>>]>>,
    OnceLock<Box<[AtomicU64]>>,
    /// Per constant, a remembered answer that is a type object needing no
    /// running-package context, packed as [`package_word_key`]: the common
    /// memo (`P` in `P.new`) read with one atomic load instead of the
    /// word's lock and a `Value` clone (#22816).
    OnceLock<Box<[AtomicU64]>>,
    /// Per constant, the enum key the word names where it is written.
    OnceLock<Box<[EnumKeyWord]>>,
);

/// The enum key a word names, and the generation it was built under.
type EnumKeyWord = Mutex<Option<(u64, Value)>>;

impl Clone for BarewordSiteCaches {
    /// A cloned chunk starts cold: the memo is an optimization, not state.
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl BarewordSiteCaches {
    /// The memo words; `sites` is the chunk's constant count when the table is
    /// first built. A constant appended later has no word and never hits.
    // Cost: O(1) once built; the first call allocates O(sites).
    #[inline]
    fn words(&self, sites: usize) -> &[Word] {
        self.0
            .get_or_init(|| (0..sites).map(|_| Mutex::new(None)).collect())
    }

    /// Whether the chunk declares no type (class, role, enum, subset,
    /// package) of its own: `compute` decides it the first time, from the
    /// chunk's ops, which never change. The answer is a property of the
    /// chunk's text, so it is computed once rather than on every hit.
    // Cost: O(1) once computed; the first call is `compute`'s.
    pub fn declares_no_types(&self, compute: impl FnOnce() -> bool) -> bool {
        *self.1.get_or_init(compute)
    }

    /// The value constant `idx` resolved to under `generation`, if the site
    /// remembered one then, with the running-package context it holds only
    /// under (`None`: it holds under any).
    // Cost: O(1), one uncontended lock.
    #[inline]
    pub fn cached(
        &self,
        sites: usize,
        idx: usize,
        generation: u64,
    ) -> Option<(Value, Option<SiteContext>)> {
        match &*self.words(sites).get(idx)?.lock().ok()? {
            Some((g, value, context)) if *g == generation => Some((value.clone(), *context)),
            _ => None,
        }
    }

    /// The enum key constant `idx` names where it is written, if one was
    /// remembered under `generation`.
    // Cost: O(1), one uncontended lock.
    #[inline]
    pub fn enum_key(&self, idx: usize, generation: u64) -> Option<Value> {
        match &*self.5.get()?.get(idx)?.lock().ok()? {
            Some((g, value)) if *g == generation => Some(value.clone()),
            _ => None,
        }
    }

    /// Remember [`Self::enum_key`]'s answer.
    // Cost: O(1), one uncontended lock; the first call allocates O(sites).
    pub fn remember_enum_key(&self, sites: usize, idx: usize, generation: u64, value: Value) {
        let keys = self
            .5
            .get_or_init(|| (0..sites).map(|_| Mutex::new(None)).collect());
        if let Some(word) = keys.get(idx)
            && let Ok(mut w) = word.lock()
        {
            *w = Some((generation, value));
        }
    }

    /// Whether constant `idx` was seen, under `generation`, to fall through
    /// every declaration to the call-chain term arm (`callsame`,
    /// `nextcallee`, ...): a route rather than a value, since each call of
    /// that arm answers afresh.
    // Cost: O(1), one uncontended lock.
    #[inline]
    pub fn call_chain_route(&self, sites: usize, idx: usize, generation: u64) -> bool {
        self.2
            .get()
            .and_then(|routes| routes.get(idx))
            .and_then(|r| r.lock().ok().map(|g| *g == Some(generation)))
            .unwrap_or(false)
            && idx < sites
    }

    /// Remember that constant `idx` took the call-chain term arm under
    /// `generation`.
    // Cost: O(1), one uncontended lock; the first call allocates O(sites).
    pub fn remember_call_chain_route(&self, sites: usize, idx: usize, generation: u64) {
        let routes = self
            .2
            .get_or_init(|| (0..sites).map(|_| Mutex::new(None)).collect());
        if let Some(route) = routes.get(idx)
            && let Ok(mut r) = route.lock()
        {
            *r = Some(generation);
        }
    }

    /// Remember that constant `idx` resolved to `value` under
    /// `generation` (read before the resolution ran, so a resolution that
    /// itself declared something is not remembered past it), and, for an
    /// answer relative to the running package, under `context` only.
    // Cost: O(1), one uncontended lock.
    pub fn remember(
        &self,
        sites: usize,
        idx: usize,
        generation: u64,
        value: Value,
        context: Option<SiteContext>,
    ) {
        let package_key = match value.view() {
            crate::value::ValueView::Package(sym) if context.is_none() => {
                package_word_key(sym, generation)
            }
            _ => None,
        };
        if let Some(word) = self.words(sites).get(idx)
            && let Ok(mut w) = word.lock()
        {
            *w = Some((generation, value, context));
        }
        let packages = self
            .4
            .get_or_init(|| (0..sites).map(|_| AtomicU64::new(0)).collect());
        if let Some(word) = packages.get(idx) {
            word.store(package_key.unwrap_or(0), Ordering::Relaxed);
        }
    }

    /// The type object constant `idx` resolved to under `generation` when
    /// the site remembered one that holds under any running package
    /// ([`Self::cached`]'s answer for that common case).
    // Cost: O(1), one atomic load.
    #[inline]
    pub fn cached_package(&self, idx: usize, generation: u64) -> Option<Symbol> {
        let word = self.4.get()?.get(idx)?.load(Ordering::Relaxed);
        (word != 0 && generation < u64::from(u32::MAX) && word >> 32 == generation + 1)
            .then(|| Symbol::from_raw(word as u32))
    }

    /// Whether constant `idx`, read under the import-set chain `chain`, was
    /// seen under the lexical-import tables' generation `generation` to be
    /// bound by none of the chain's sets (`LexImportCall` falls through to
    /// the `GetBareWord`). The word packs the generation and the chain
    /// index, so one atomic load answers.
    // Cost: O(1), one atomic load.
    #[inline]
    pub fn lexical_import_miss(&self, idx: usize, chain: u32, generation: u64) -> bool {
        let Some(key) = lexical_import_miss_key(chain, generation) else {
            return false;
        };
        self.3
            .get()
            .and_then(|misses| misses.get(idx))
            .is_some_and(|word| word.load(Ordering::Relaxed) == key)
    }

    /// Remember that constant `idx` under chain `chain` was bound by none of
    /// its sets under the tables' generation `generation`.
    // Cost: O(1), one atomic store; the first call allocates O(sites).
    pub fn remember_lexical_import_miss(
        &self,
        sites: usize,
        idx: usize,
        chain: u32,
        generation: u64,
    ) {
        let Some(key) = lexical_import_miss_key(chain, generation) else {
            return;
        };
        let misses = self
            .3
            .get_or_init(|| (0..sites).map(|_| AtomicU64::new(0)).collect());
        if let Some(word) = misses.get(idx) {
            word.store(key, Ordering::Relaxed);
        }
    }
}

/// The packed word of a type-object memo: the generation plus one in the
/// high 32 bits and the symbol id in the low 32, so no key is 0 (an empty
/// word). `None` when the generation does not fit: such an answer is only
/// kept in the locked word.
// Cost: O(1).
fn package_word_key(sym: Symbol, generation: u64) -> Option<u64> {
    (generation < u64::from(u32::MAX)).then(|| ((generation + 1) << 32) | u64::from(sym.raw()))
}

/// The packed word of a lexical-import miss: the generation in the high 40
/// bits and the chain index in the low 24, plus one so that no key is 0 (an
/// empty word). `None` when either does not fit: such a site is not
/// memoized.
// Cost: O(1).
fn lexical_import_miss_key(chain: u32, generation: u64) -> Option<u64> {
    const CHAIN_BITS: u32 = 24;
    if chain >= (1 << CHAIN_BITS) || generation >= (1 << (64 - CHAIN_BITS)) - 1 {
        return None;
    }
    Some(((generation + 1) << CHAIN_BITS) | u64::from(chain))
}
