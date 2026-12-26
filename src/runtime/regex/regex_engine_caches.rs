//! The regex engine's per-pattern caches: compiled programs, scan
//! prefilters, the LTM NFA and the capture-name multiplicity map.
//!
//! Their types belong to the matcher, so they are kept out of
//! `PatternDerived` (which holds only syntax-level memos and lives with the
//! pattern types) and reached through its type-erased
//! [`engine`](crate::runtime::regex_types::PatternDerived::engine) slot, filled on first
//! use (#20250).

use super::RxProgram;
use super::regex_helpers::NameMult;
use super::regex_ltm_nfa::LtmNfaSlots;
use super::regex_prefilter::Prefilter;
use crate::runtime::regex_types::RegexPattern;
use rustc_hash::FxHashMap as HashMap;
use std::sync::Arc;

/// The matcher's caches for one [`RegexPattern`], shared across clones of the
/// same parsed node like the rest of its `PatternDerived`.
#[derive(Default)]
pub(crate) struct PatternEngineCaches {
    /// The unanchored-scan prefilter (ADR-0099 Stage 1), for a pattern that
    /// mentions no rule name — a pure function of the pattern, so one slot.
    pub(crate) prefilter:
        std::sync::OnceLock<Arc<Prefilter>>,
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
    /// This pattern's own capture-name multiplicity map, entered with no
    /// ambient list context (`pattern_name_mult`'s per-pattern memo, used to
    /// seed an untaken `|` branch's list-valued names as empty lists rather
    /// than leaving them absent — #9675). A pure function of the pattern
    /// shape, otherwise re-walked, and every `$<name>=` alias re-interned, on
    /// every alternation-branch attempt — same #8510 backtrack-retry cost
    /// shape as `PatternDerived::contains_backref`.
    pub(crate) name_mult: std::sync::OnceLock<
        Arc<HashMap<crate::symbol::Symbol, NameMult>>,
    >,
    /// The declarative-prefix NFA of this pattern as a `|` branch (ADR-0125),
    /// one entry per package it was ranked from. Building one resolves rule
    /// names, so, like `prefilter_in_pkg`, the entries are keyed by package
    /// and `TOKEN_DEFS_GEN`.
    pub(crate) ltm_nfa: LtmNfaSlots,
    /// The pattern compiled to a flat backtracking program (ADR-0135), or
    /// `None` when it holds a construct the compiled engine does not cover
    /// yet and keeps the tree walk. A pure function of the pattern: a subrule
    /// call is resolved when it is reached, not when the pattern compiles.
    pub(crate) rx_program: std::sync::OnceLock<Option<Arc<RxProgram>>>,
    /// The markless compile of a mark-stripped whole-`:m` rule body
    /// (`rx_compile::compile_markless`), or `None` when it declines.
    pub(crate) rx_markless_program:
        std::sync::OnceLock<Option<Arc<RxProgram>>>,
    /// The NFA of this pattern as a `:m` region of a larger NFA, with the
    /// package and inherited `:i` it was built for. Only for a pattern that
    /// mentions no rule name: its NFA depends on nothing else.
    pub(super) stripped_region_nfa:
        std::sync::OnceLock<(crate::symbol::Symbol, bool, Arc<super::regex_ltm_nfa::LtmNfa>)>,
}

/// One package's entry in [`PatternEngineCaches::prefilter_in_pkg`].
pub(crate) struct PkgPrefilter {
    pub(crate) pkg: crate::symbol::Symbol,
    pub(crate) token_defs_gen: u64,
    /// The registry's write generation in a program that wraps a routine, else 0.
    pub(super) wraps: u64,
    pub(crate) prefilter: Arc<Prefilter>,
}

/// `RegexPattern` methods kept beside their callers: `RegexPattern` lives in `mutsu-core`,
/// and an inherent method has to live in its type's crate (ADR-22524 D2).
pub(crate) trait RegexPatternRegexEngineCachesExt: Sized {
    fn engine(&self) -> &PatternEngineCaches;
}

impl RegexPatternRegexEngineCachesExt for RegexPattern {
    /// This pattern's engine caches, created on first use.
    // Cost: O(1).
    #[inline]
    fn engine(&self) -> &PatternEngineCaches {
        match self.derived.engine.get_or_default::<PatternEngineCaches>() {
            Some(caches) => caches,
            // Unreachable: this is the slot's only owner, so it never holds
            // another type. Should it ever, a fresh, never-shared set of caches
            // is still correct (it only loses the memo), where a shared
            // fallback would hand one pattern another's compiled program.
            None => Box::leak(Box::default()),
        }
    }
}
