use super::*;

// `LazyList` constructors, split out of `value_lazy.rs` (which holds the
// `Debug`/`Clone` impls and the accessor methods) to keep both files under the
// repo's 500-line-per-file convention. The scan-reduction forcer and the
// lazy index-pipe method stage live in `builtins::lazy_scan`, and the
// map/grep/index/adaptor pipe constructors (which route an unbounded source
// through `runtime::unbounded_range`) in `runtime::lazy_pipe_ctors` (#10779).

/// Whether the program has made a list that pulls its elements from a source.
static PULL_LIST_SEEN: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

impl LazyList {
    /// Whether any pull list (`Channel.list`, a supply's lazy `.list`) was
    /// ever made: until then no value can hold one.
    // Cost: O(1).
    pub fn any_pull_list() -> bool {
        PULL_LIST_SEEN.load(std::sync::atomic::Ordering::Relaxed)
    }

    /// The `body` of a lazy list that is not a `gather`: one shared empty
    /// statement list, so building such a list allocates no body.
    // Cost: O(1) (an atomic reference-count increment).
    pub fn no_body() -> Arc<Vec<Stmt>> {
        static EMPTY: OnceLock<Arc<Vec<Stmt>>> = OnceLock::new();
        EMPTY.get_or_init(|| Arc::new(Vec::new())).clone()
    }

    /// Create a pre-cached lazy list (no body to evaluate).
    pub fn new_cached(items: Vec<Value>) -> Self {
        Self {
            fixtures: None,
            origin: None,
            body: Self::no_body(),
            env: crate::env::Env::new(),
            cache: Mutex::new(Some(items)),
            generation_state: Mutex::new(None),
            compiled_code: None,
            compiled_fns: None,
            elems_count: None,
            scan_spec: None,
            sequence_spec: None,
            coroutine: None,
            lazy_pipe: None,
            closure_seq: None,
            walk_pending: None,
            cat_pull: None,
            list_context: false,
            hyper_kind: Default::default(),
            hyper_config: None,
            cached_no_sink: false,
            generator_origin: None,
            exhausted: Default::default(),
            itemized: false,
        }
    }

    /// Create a pre-cached lazy list that is *logically infinite*: the cache is
    /// only a bounded prefix, and `.is-lazy` must answer `True`
    /// (`LHS xx *`, `.pick(**)`, an `X`/`Z` with an infinite operand). Without
    /// the recorded `Inf` count nothing in the value distinguishes such a list
    /// from an ordinary finite cache, so `is_genuinely_lazy` could not see it.
    pub fn new_cached_infinite(items: Vec<Value>) -> Self {
        let mut ll = Self::new_cached(items);
        ll.elems_count = Some(Value::num(f64::INFINITY));
        ll
    }

    /// The permutations of `n` things, too many to make: they have a number,
    /// and reading them is refused ([`Self::refused_permutations`]).
    // Cost: O(n) big-integer products.
    pub fn new_refused_permutations(n: usize) -> Self {
        let mut ll = Self::new_cached(Vec::new());
        ll.cache = std::sync::Mutex::new(None);
        let count = (1..=n).map(num_bigint::BigInt::from).product();
        ll.elems_count = Some(Value::from_bigint(count));
        ll
    }

    /// The number of permutations of a list made by
    /// [`Self::new_refused_permutations`]: every other list with a number has
    /// elements, or something that makes them.
    // Cost: O(1).
    pub fn refused_permutations(&self) -> Option<&Value> {
        let made = self.lazy_pipe.is_some()
            || self.compiled_code.is_some()
            || self.sequence_spec.is_some()
            || !self.cache.lock().is_ok_and(|cache| cache.is_none());
        self.elems_count.as_ref().filter(|_| !made)
    }

    /// Create an infinite sequence lazy list that can generate elements on demand.
    pub fn new_sequence(seeds: Vec<Value>, spec: SequenceSpec) -> Self {
        Self {
            fixtures: None,
            origin: None,
            body: Self::no_body(),
            env: crate::env::Env::new(),
            cache: Mutex::new(Some(seeds.clone())),
            generation_state: Mutex::new(Some(seeds)),
            compiled_code: None,
            compiled_fns: None,
            elems_count: None,
            scan_spec: None,
            sequence_spec: Some(spec),
            coroutine: None,
            lazy_pipe: None,
            closure_seq: None,
            walk_pending: None,
            cat_pull: None,
            list_context: false,
            hyper_kind: Default::default(),
            hyper_config: None,
            cached_no_sink: false,
            generator_origin: None,
            exhausted: Default::default(),
            itemized: false,
        }
    }

    /// Create a lazy scan (triangle reduce) list that computes elements on demand.
    pub fn new_scan(spec: ScanSpec) -> Self {
        Self {
            fixtures: None,
            origin: None,
            body: Self::no_body(),
            env: crate::env::Env::new(),
            cache: Mutex::new(Some(Vec::new())),
            generation_state: Mutex::new(None),
            compiled_code: None,
            compiled_fns: None,
            elems_count: None,
            scan_spec: Some(Mutex::new(spec)),
            sequence_spec: None,
            coroutine: None,
            lazy_pipe: None,
            closure_seq: None,
            walk_pending: None,
            cat_pull: None,
            list_context: false,
            hyper_kind: Default::default(),
            hyper_config: None,
            cached_no_sink: false,
            generator_origin: None,
            exhausted: Default::default(),
            itemized: false,
        }
    }

    /// Create an infinite closure-based sequence (`1, 1, * + * ... *`).
    ///
    /// `seeds` is the initial element history (already includes any eagerly
    /// generated prefix); `state` carries the generator closure so more
    /// elements can be produced on demand via the VM.
    pub fn new_closure_sequence(seeds: Vec<Value>, state: ClosureSeqState) -> Self {
        Self {
            fixtures: None,
            origin: None,
            body: Self::no_body(),
            env: crate::env::Env::new(),
            cache: Mutex::new(Some(seeds.clone())),
            generation_state: Mutex::new(Some(seeds)),
            compiled_code: None,
            compiled_fns: None,
            elems_count: None,
            scan_spec: None,
            sequence_spec: None,
            coroutine: None,
            lazy_pipe: None,
            closure_seq: Some(Mutex::new(state)),
            walk_pending: None,
            cat_pull: None,
            list_context: false,
            hyper_kind: Default::default(),
            hyper_config: None,
            cached_no_sink: false,
            generator_origin: None,
            exhausted: Default::default(),
            itemized: false,
        }
    }

    /// Create a lazy `IO::CatHandle.lines` / `.handles` list backed by a live
    /// cat instance (sharing its attribute cell). Each element is pulled on
    /// demand by reading from / advancing the cat, so mid-iteration changes to
    /// the cat's attributes take effect.
    pub fn new_cat_pull(cat: Value, mode: crate::value::CatPullMode) -> Self {
        PULL_LIST_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
        Self {
            fixtures: None,
            origin: None,
            body: Self::no_body(),
            env: crate::env::Env::new(),
            cache: Mutex::new(Some(Vec::new())),
            generation_state: Mutex::new(None),
            compiled_code: None,
            compiled_fns: None,
            elems_count: None,
            scan_spec: None,
            sequence_spec: None,
            coroutine: None,
            lazy_pipe: None,
            closure_seq: None,
            walk_pending: None,
            cat_pull: Some(Mutex::new(crate::value::CatPullSpec {
                cat,
                mode,
                started: false,
                done: false,
            })),
            list_context: false,
            hyper_kind: Default::default(),
            hyper_config: None,
            cached_no_sink: false,
            generator_origin: None,
            exhausted: Default::default(),
            itemized: false,
        }
    }
}
