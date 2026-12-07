//! Runtime analyses and compiled forms derived from parsed regex syntax.

use super::regex_types::RegexPattern;
use rustc_hash::FxHashMap as HashMap;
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
    /// The unanchored-scan prefilter (ADR-0099 Stage 1), for a pattern that
    /// mentions no rule name — a pure function of the pattern, so one slot.
    pub(crate) prefilter:
        std::sync::OnceLock<Arc<crate::runtime::regex::regex_prefilter::Prefilter>>,
    /// Whether the pattern mentions a `<subrule>` anywhere, which is what
    /// decides between the two memos above and below. Derived once because it
    /// is asked on every scan.
    pub(crate) mentions_subrule: std::sync::OnceLock<bool>,
    /// The name of the plain `$var` a code-free pattern begins with, whose
    /// value (a literal) every match must start with. Derived once; see
    /// `regex_prefilter::leading_var_name`.
    pub(crate) leading_var: std::sync::OnceLock<Option<Box<str>>>,
    /// The same prefilter for a pattern that DOES mention a rule name, where
    /// the derivation is not a pure function of the pattern: the same name
    /// resolves to different bodies in different packages (`grammar H is G`
    /// overriding `token x`) and to different bodies after any (re)definition.
    /// So the entries are keyed by both, exactly as ADR-0099 §4 constraint 3
    /// requires — see the `regex_prefilter_subrule` module (private to
    /// `runtime::regex`, so not linkable from here).
    ///
    /// A short vector rather than a map: one pattern is scanned from a handful
    /// of packages at most, and a stale `TOKEN_DEFS_GEN` clears the lot.
    pub(crate) prefilter_in_pkg: std::sync::Mutex<Vec<PkgPrefilter>>,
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
    /// ([`crate::runtime::RegexAtom::CaptureIsolatedGroup`]), the form a `<$x>` assertion of a
    /// declared lexical enters ([`RegexPattern::capture_isolated`]).
    pub(crate) capture_isolated: std::sync::OnceLock<Arc<RegexPattern>>,
    /// This pattern's own positional-capture-group count (`count_capture_groups`'s
    /// per-pattern memo). Also a pure function of the pattern shape, re-walked
    /// on every group match otherwise — same #8510 backtrack-retry cost shape
    /// as `contains_backref` above.
    pub(crate) capture_group_count: std::sync::OnceLock<usize>,
    /// This pattern's own capture-name multiplicity map, entered with no
    /// ambient list context (`pattern_name_mult`'s per-pattern memo, used to
    /// seed an untaken `|` branch's list-valued names as empty lists rather
    /// than leaving them absent — #9675). A pure function of the pattern
    /// shape, otherwise re-walked, and every `$<name>=` alias re-interned, on
    /// every alternation-branch attempt — same #8510 backtrack-retry cost
    /// shape as `contains_backref` above.
    pub(crate) name_mult: std::sync::OnceLock<
        Arc<HashMap<crate::symbol::Symbol, crate::runtime::regex::regex_helpers::NameMult>>,
    >,
    /// The names `name_mult` marks `Many`, sorted: the capture names this
    /// pattern's own Match renders as lists however many times they bind
    /// (`<e>? ':' <e>?` matching ":" leaves `$<e>` = `[]`), marked at the
    /// start of every walk of the pattern.
    pub(crate) many_names: std::sync::OnceLock<Arc<[crate::symbol::Symbol]>>,
    /// The declarative-prefix NFA of this pattern as a `|` branch (ADR-0125),
    /// one entry per package it was ranked from. Building one resolves rule
    /// names, so, like `prefilter_in_pkg`, the entries are keyed by package
    /// and `TOKEN_DEFS_GEN`.
    pub(crate) ltm_nfa: crate::runtime::regex::regex_ltm_nfa::LtmNfaSlots,
    /// The pattern compiled to a flat backtracking program (ADR-0135), or
    /// `None` when it holds a construct the compiled engine does not cover
    /// yet and keeps the tree walk. A pure function of the pattern: a subrule
    /// call is resolved when it is reached, not when the pattern compiles.
    pub(crate) rx_program: std::sync::OnceLock<Option<Arc<crate::runtime::regex::RxProgram>>>,
    /// The markless compile of a mark-stripped whole-`:m` rule body
    /// (`rx_compile::compile_markless`), or `None` when it declines.
    pub(crate) rx_markless_program:
        std::sync::OnceLock<Option<Arc<crate::runtime::regex::RxProgram>>>,
}

/// One package's entry in [`PatternDerived::prefilter_in_pkg`].
pub(crate) struct PkgPrefilter {
    pub(crate) pkg: crate::symbol::Symbol,
    pub(crate) token_defs_gen: u64,
    pub(crate) prefilter: Arc<crate::runtime::regex::regex_prefilter::Prefilter>,
}
