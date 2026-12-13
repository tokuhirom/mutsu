//! Analyses derived from parsed regex syntax, memoized on the pattern.
//!
//! The syntax-level memos are plain fields; the matcher's own caches sit in
//! one type-erased [`EngineSlot`] (see `runtime::regex::regex_engine_caches`).

use super::types::RegexPattern;
use std::sync::Arc;

/// Runtime annotations and lazily-derived analyses attached to a
/// [`RegexPattern`]. Package-dependent analyses carry their own cache keys.
///
/// Static parsed patterns are shared through the regex parse cache, so a
/// derivation paid here is paid once for every match that pattern will ever
/// take part in — which is what makes the scan prefilter (ADR-0099 Stage 1)
/// affordable at all: its first-set derivation walks the whole token tree and
/// evaluates every character class over the ASCII range, far too much to
/// repeat per `regex_scan_positions` call.
#[derive(Default)]
pub(crate) struct PatternDerived {
    /// This pattern is the body of a `rule` or `token` (its source began with
    /// `:ratchet`), so a `<name>` call of it hands its caller ONE match and
    /// none of its internal choice points, whatever the call site's own
    /// ratchet is (rakudo ratchets the callee's whole result, even where a
    /// sigspace term inside it stays backtrackable). Set where the callee's
    /// body is parsed for a subrule call.
    pub(crate) declared_ratchet: std::sync::atomic::AtomicBool,
    /// The questions the parse that produced this pattern asked, set where
    /// the sub-pattern memo stores it (ADR-17640 §2.1). Unset for a pattern
    /// no recording parse produced, which counts as uncacheable. Kept on the
    /// pattern so every memo hit, at any level, carries it along.
    pub(crate) plan_inputs: std::sync::OnceLock<Arc<super::plan_inputs::PlanInputs>>,
    /// Mark-stripped form, for scoped `:ignoremark` (which can enter the same
    /// pattern many times during one match).
    pub(crate) stripped: std::sync::OnceLock<Arc<RegexPattern>>,
    /// The mark-stripped form that keeps its mark-exact levels as written,
    /// or `None` when there is no such level (`strip_marks_pattern_keep_exact`).
    pub(crate) stripped_exact: std::sync::OnceLock<Option<Arc<RegexPattern>>>,
    /// Case-folded form, for a whole-pattern `:i` over a subject or pattern
    /// with a multi-character fold (matched on the folded subject), so its
    /// compiled program is built once rather than per match.
    pub(crate) folded: std::sync::OnceLock<Arc<RegexPattern>>,
    /// The look-behind form (`regex_lookbehind_flip`): the pattern reversed
    /// with its anchors mirrored, or `None` when it holds an atom with no
    /// direction-free meaning.
    pub(crate) flipped: std::sync::OnceLock<Option<Arc<RegexPattern>>>,
    /// The look-behind search bound (`regex_lookbehind`): `Some(bound)` when
    /// the pattern's grapheme bound needs no rule call to work out (so it is
    /// a pure function of the pattern), `None` when it calls a rule, whose
    /// body depends on the package and the token registry and is resolved
    /// per evaluation.
    pub(crate) max_graphemes: std::sync::OnceLock<Option<Option<usize>>>,
    /// Whether the pattern mentions a `<subrule>` anywhere, which is what
    /// decides between the two memos above and below. Derived once because it
    /// is asked on every scan.
    pub(crate) mentions_subrule: std::sync::OnceLock<bool>,
    /// The name of the plain `$var` a code-free pattern begins with, whose
    /// value (a literal) every match must start with. Derived once; see
    /// `regex_prefilter::leading_var_name`.
    pub(crate) leading_var: std::sync::OnceLock<Option<Box<str>>>,
    /// Whether this pattern's subtree contains a backreference anywhere
    /// inside it (`atom_contains_backref`'s per-pattern memo). A pure
    /// function of the pattern shape, asked on every match/backtrack attempt
    /// of the atom that owns this pattern (once for every `<?{ }>`-gated
    /// backtrack retry in #8510's shape), so a full re-walk per call is pure
    /// waste once this pattern's own answer is known.
    pub(crate) contains_backref: std::sync::OnceLock<bool>,
    /// Whether this pattern's subtree contains a code atom at its own capture
    /// level (`atom_contains_code`'s per-pattern memo).
    pub(crate) contains_code: std::sync::OnceLock<bool>,
    /// This pattern wrapped as one capture-isolated group
    /// ([`RegexAtom::CaptureIsolatedGroup`](super::types::RegexAtom::CaptureIsolatedGroup)), the form a `<$x>` assertion of a
    /// declared lexical enters ([`RegexPattern::capture_isolated`]).
    pub(crate) capture_isolated: std::sync::OnceLock<Arc<RegexPattern>>,
    /// This pattern's own positional-capture-group count (`count_capture_groups`'s
    /// per-pattern memo). Also a pure function of the pattern shape, re-walked
    /// on every group match otherwise — same #8510 backtrack-retry cost shape
    /// as `contains_backref` above.
    pub(crate) capture_group_count: std::sync::OnceLock<usize>,
    /// The names `name_mult` marks `Many`, sorted: the capture names this
    /// pattern's own Match renders as lists however many times they bind
    /// (`<e>? ':' <e>?` matching ":" leaves `$<e>` = `[]`), marked at the
    /// start of every walk of the pattern.
    pub(crate) many_names: std::sync::OnceLock<Arc<[crate::symbol::Symbol]>>,
    /// The matcher's own caches (`runtime::regex::regex_engine_caches`):
    /// compiled programs, prefilters and the LTM NFA, whose types belong to
    /// the engine. Held type-erased so this struct names nothing above the
    /// regex syntax and can live below the runtime (#20250).
    pub(crate) engine: EngineSlot,
}

/// A slot one owner above the regex syntax fills with its own per-pattern
/// caches, created on first use. The syntax layer never looks inside it.
///
/// The same type-erasure as `RoutineContextHandle`: a lower layer holds state
/// whose type belongs to a layer above it, without naming that layer.
#[derive(Default)]
pub(crate) struct EngineSlot(std::sync::OnceLock<Box<dyn std::any::Any + Send + Sync>>);

impl EngineSlot {
    /// The slot's contents as a `T`, created with `T::default()` on first
    /// use. `None` only if the slot was first filled with a different type,
    /// which a slot with a single owner never is.
    // Cost: O(1): an initialized-check and a type-id compare.
    #[inline]
    pub(crate) fn get_or_default<T: std::any::Any + Default + Send + Sync>(&self) -> Option<&T> {
        self.0
            .get_or_init(|| Box::new(T::default()))
            .downcast_ref::<T>()
    }
}
