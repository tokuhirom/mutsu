use super::*;
use crate::core_ext::LazyListLazyPipeCtorsExt;

impl Interpreter {
    pub(crate) fn dispatch_to_set_with_what(
        &mut self,
        target: Value,
        what: &str,
    ) -> Result<Value, RuntimeError> {
        let target = self.iterable_instance_elements(target)?;
        self.warm_which_identity(&target);
        crate::builtins::quanthash_coerce::to_set(target, what)
    }

    /// A user instance that composes `Iterable` coerces to a QuantHash (and
    /// takes part in a set operator) through its elements, as rakudo's
    /// `Any.Set`/`.Bag`/`.Mix` and the set operators read `self.iterator`;
    /// so does one whose class has its own `list`. Any other value is returned
    /// unchanged. A class with only an `iterator` method and no `Iterable`
    /// stays one element, as in rakudo.
    // Cost: O(1) for a non-instance; O(n) iterator pulls for an Iterable
    // instance, n = its elements.
    pub(crate) fn iterable_instance_elements(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if !matches!(value.view(), ValueView::Instance { .. } | ValueView::Mixin(..)) {
            return Ok(value);
        }
        Ok(match self.try_iterable_instance_items(&value)? {
            Some(items) => Value::array(items),
            None => self.own_list_of_object(&value)?.unwrap_or(value),
        })
    }

    /// Check if a value is lazy/infinite and cannot be coerced to a QuantHash.
    pub(crate) fn is_lazy_for_coerce(value: &Value) -> bool {
        // Tag probe: this guard runs per dispatched method call, and a
        // `view()` on a lazy Match would materialize it.
        if value.is_lazy_match_value() {
            return false;
        }
        match value.view() {
            // A finite closure `...` sequence (`(1, *+1 ... 4)`) is stored as
            // a `LazyList` only because reaching its endpoint needed
            // incremental evaluation, not because it is actually unbounded —
            // `is_genuinely_lazy()` is false for it once
            // `reify_closure_seq_endpoint` has forced its cache, so it is
            // eligible for `sort`/`classify`/QuantHash coercion just like an
            // eager Seq. Every other `LazyList` flavour (an infinite range,
            // `... *`, an unbounded `.map`/`.grep` pipe, ...) stays lazy here.
            ValueView::LazyList(ll) => ll.is_lazy_now(),
            ValueView::Array(data, kind) if kind.is_lazy() => !data.lazy_tail_done(),
            ValueView::GenericRange { .. } if crate::value::flat::is_range_from_nan(value) => false,
            ValueView::GenericRange { start, end, .. } => {
                is_infinite_endpoint(start) || is_infinite_endpoint(end)
            }
            ValueView::Range(_, end)
            | ValueView::RangeExcl(_, end)
            | ValueView::RangeExclStart(_, end)
            | ValueView::RangeExclBoth(_, end) => end == i64::MAX,
            _ => false,
        }
    }

    /// Whether `.map`/`.grep` on `target` should produce a truly lazy pipeline
    /// stage (a `LazyList` carrying a [`crate::value::MapGrepSpec`]) instead of
    /// materializing the source. Intentionally narrow to keep the blast radius
    /// small: only an infinite integer `Range` (the headline crash/slow case)
    /// and continuation of an existing lazy pipeline (chained `.map`/`.grep`).
    /// Gathers / sequence / scan lists keep their current dispatch unchanged.
    pub(crate) fn is_lazy_pipe_source(target: &Value) -> bool {
        match target.view() {
            ValueView::Range(_, end)
            | ValueView::RangeExcl(_, end)
            | ValueView::RangeExclStart(_, end)
            | ValueView::RangeExclBoth(_, end) => end == i64::MAX,
            // An exclusive/whatever infinite range (`^Inf`, `0..^Inf`) is stored
            // as a GenericRange with an infinite end — also a lazy pipe source.
            // A non-finite *start* (`-Inf..0`, `NaN..NaN`, `Inf..Inf`) is too:
            // it cannot be eagerly materialized and `.map`/`.grep` must pull it
            // (`-Inf`/`NaN` yield their start ad infinitum; `+Inf` yields none).
            //
            // "Unbounded" is decided by `unbounded_range::first` for every
            // element type, so `"a"..*` (whose `*` end has no f64 value) is a
            // lazy pipe source too.
            // `NaN..1` has no elements to pull.
            ValueView::GenericRange { .. } if crate::value::flat::is_range_from_nan(target) => {
                false
            }
            ValueView::GenericRange { start, .. } => {
                crate::runtime::unbounded_range::first(target).is_some()
                    || !start.to_f64().is_finite()
            }
            // A lazy pipe, or an infinite arithmetic/geometric/closure sequence
            // (`1..*`, `1,2,3...*`, `1,1,*+*...*`): `.map`/`.grep` append another
            // pipe stage that pulls from the sequence on demand (L2b), instead of
            // materializing the (now O(1)-seeded) cache.
            //
            // A gather-sourced list is also a lazy pipe source: its coroutine can
            // be resumed one `take` at a time, so `.map`/`.grep` over it must pull
            // on demand instead of forcing the whole gather body (which would run
            // trailing side effects the consumer never asked for). This holds for a
            // *plain* gather too — in Rakudo `gather { … }.grep(…)[^3]` pulls only
            // the elements the slice needs and never runs the gather's tail.
            //
            // An explicitly `.lazy` list (`(1..5).lazy`) is one even when it is
            // finite: Rakudo's `.map` over it is a lazy Seq that runs the
            // callback only as elements are pulled (#10918).
            ValueView::LazyList(ll) => {
                ll.lazy_pipe.is_some()
                    || ll.needs_vm_lazy_dispatch()
                    || (ll.is_cache_only() && ll.is_lazy_marked())
            }
            // A lazy Seq over a not-yet-pulled iterator (`Seq.new($lazy-iter)`,
            // `Seq.from-loop`): the stage pulls it through
            // `SeqBody::extend_from_iterator` (#10891). A lazy
            // `comb(Regex)` is not: `.map`/`.grep` read its matches in one
            // scan (`settle_regex_comb_seq`, #9929).
            ValueView::Seq(body) => body
                .unpulled_iterator()
                .is_some_and(|it| !crate::value::is_regex_comb_iterator(&it)),
            _ => false,
        }
    }



    pub(crate) fn dispatch_to_bag_with_what(
        &mut self,
        target: Value,
        what: &str,
    ) -> Result<Value, RuntimeError> {
        let target = self.iterable_instance_elements(target)?;
        self.warm_which_identity(&target);
        crate::builtins::quanthash_coerce::to_bag(target, what)
    }

    /// Check if a value is a lazy iterable (infinite range, lazy list, etc.)
    pub(crate) fn is_lazy_for_set_ops(v: &Value) -> bool {
        match v.view() {
            ValueView::LazyList(_) => true,
            ValueView::Array(_, kind) if kind.is_lazy() => true,
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => crate::builtins::is_infinite_range(v),
            _ => false,
        }
    }

    pub(super) fn dispatch_to_mix(&mut self, target: Value) -> Result<Value, RuntimeError> {
        self.warm_which_identity(&target);
        crate::builtins::quanthash_coerce::to_mix(target, "Mix")
    }

    pub(crate) fn dispatch_to_mix_with_what(
        &mut self,
        target: Value,
        what: &str,
    ) -> Result<Value, RuntimeError> {
        let target = self.iterable_instance_elements(target)?;
        self.warm_which_identity(&target);
        crate::builtins::quanthash_coerce::to_mix(target, what)
    }

    /// `.Hash` coercion — delegates to the single pure impl shared with the VM
    /// native path (`builtins::map_hash_coerce::to_hash`).
    pub(crate) fn dispatch_to_hash(&self, target: Value) -> Result<Value, RuntimeError> {
        crate::builtins::map_hash_coerce::to_hash(target, true)
    }
}

/// Build a lazy `map`/`grep` pipeline stage over `target` if `func` is
/// eligible for pull (no full-binding signature and no grep adverbs
/// handled by the caller). `routine_group` is `Interpreter::routine_group`
/// of `func`. Returns `None` to fall back to the eager path.
///
/// Cost: O(1) per call; the stage runs one callback per source chunk
/// pulled, so `(1..*).map(&f).head(k)` is O(k * arity).
pub(crate) fn make_lazy_pipe(
    target: Value,
    func: Value,
    is_grep: bool,
    routine_group: usize,
) -> Option<Value> {
    // `.map(&infix:<+>)`: a routine takes a group by its proto. A short last
    // group is the routine's to refuse; a `.grep` refuses it itself.
    if routine_group > 1 {
        return Some(Value::lazy_list(crate::gc::Gc::new(
            crate::value::LazyList::new_adaptor_pipe(
                target,
                func,
                crate::value::PipeAdaptor::MultiMap {
                    arity: routine_group,
                    grep: is_grep,
                    required: if is_grep { routine_group } else { 1 },
                    pending: None,
                },
            ),
        )));
    }
    // A multi-arity block (`-> $a, $b { }`) consumes a chunk of the source
    // per call, through a `MultiMap` adaptor stage. A slurpy param (`*@a`)
    // would consume the whole (possibly infinite) source and defers to the
    // eager path (unchanged behaviour). Other signature features (types, defaults, where, ...) still bind one element per
    // call in `eval_map_over_items`, so they stay eligible.
    if let ValueView::Sub(data) = func.view() {
        // `params` also lists the named parameters (`-> $n, :$k = 2`),
        // which a `map` never feeds from the source.
        let bound = if data.param_defs.is_empty() {
            data.params.len()
        } else {
            data.param_defs
                .iter()
                .filter(|pd| !pd.named && !pd.is_invocant)
                .count()
        };
        let arity = bound.saturating_sub(data.assumed_positional.len());
        let has_slurpy = data.param_defs.iter().any(|pd| pd.slurpy);
        if has_slurpy {
            return None;
        }
        if arity > 1 {
            return Some(Value::lazy_list(crate::gc::Gc::new(
                crate::value::LazyList::new_adaptor_pipe(
                    target,
                    func.clone(),
                    crate::value::PipeAdaptor::MultiMap {
                        arity,
                        grep: is_grep,
                        // A `.grep` refuses a short last group.
                        required: if is_grep { arity } else { data
                            .param_defs
                            .iter()
                            .filter(|pd| pd.required && !pd.named && !pd.slurpy)
                            .count()
                            .max(1) },
                        pending: None,
                    },
                ),
            )));
        }
    }
    Some(Value::lazy_list(crate::gc::Gc::new(
        crate::value::LazyList::new_pipe(target, func, is_grep),
    )))
}

fn is_infinite_endpoint(v: &Value) -> bool {
    match v.view() {
        ValueView::Num(n) => n.is_infinite(),
        ValueView::Rat(_, d) | ValueView::FatRat(_, d) => d == 0,
        ValueView::Whatever | ValueView::HyperWhatever => true,
        _ => false,
    }
}
