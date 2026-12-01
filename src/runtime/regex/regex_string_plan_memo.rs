//! The string match entry point's plan, memoized per pattern text (#19684).
//!
//! `regex_match_with_captures` serves a regex that carries no source tree,
//! which includes every lexical-capturing literal that interpolates a plain
//! scalar (`$l ~~ / $needle \d+ /`). On every match it used to:
//!
//! 1. probe the pattern for the anchored single-subrule shape and scan it for
//!    a declarative prefix;
//! 2. rewrite the text to declare its match-time scalars
//!    ([`Interpreter::with_match_time_scalars`]), a fresh `String`;
//! 3. hand that text to `parse_regex`, which marked it a second time and only
//!    then found the parse in `REGEX_PURE_DYNAMIC_PARSE_CACHE`.
//!
//! All three are functions of the pattern text plus a little state: whether
//! each plain scalar the text names is read at match time (an env probe per
//! name), the current package and `TOKEN_DEFS_GEN`. This memo keeps the
//! plan under exactly those inputs, so a repeat match pays the per-name
//! probes and one hash of the text.
//!
//! Only a plan `parse_regex` itself cached under a key made of those inputs
//! alone is kept: one from `REGEX_PARSE_CACHE` (a static text) or from
//! `REGEX_PURE_DYNAMIC_PARSE_CACHE` (a dynamic text whose interpolation
//! pre-pass read no variable). A plan whose parse read a variable's value is
//! never memoized here, so a rebound variable still re-parses.

use super::super::*;
use std::sync::Arc;

/// The match-time scalar bits of a pattern: bit `i` is set when the `i`-th
/// plain scalar the text names is read at match time.
type ScalarMask = u64;

/// Entry cap for [`STRING_PLAN_MEMO`]: reaching it clears the map, since a
/// pattern built at run time can mint a new text per call.
const STRING_PLAN_MEMO_MAX: usize = 1024;

/// Plans kept per pattern text: a handful of (package, generation, mask)
/// combinations at most in practice.
const PLANS_PER_PATTERN_MAX: usize = 8;

/// What the memo knows about one pattern text.
struct PatternEntry {
    /// The text takes the plain path: no anchored single subrule and no
    /// declarative prefix (`:my`, `:let`, ...), each of which has its own
    /// side effects the memo must not skip.
    plain: bool,
    /// The plans parsed so far, by (package, `TOKEN_DEFS_GEN`, mask).
    plans: Vec<(Symbol, u64, ScalarMask, Arc<RegexPattern>)>,
}

thread_local! {
    static STRING_PLAN_MEMO: std::cell::RefCell<rustc_hash::FxHashMap<Box<str>, PatternEntry>> =
        std::cell::RefCell::new(rustc_hash::FxHashMap::default());
}

/// The outcome of [`Interpreter::memoized_string_plan`].
enum StringPlan {
    /// The plan to match with.
    Plan(Arc<RegexPattern>),
    /// The pattern does not parse: the match fails, as the full entry
    /// point's `parse_regex(..)?` would make it.
    Unparsable,
    /// The memo does not apply: run the full entry point.
    Full,
}

impl Interpreter {
    /// `regex_match_with_captures(pattern, text)` through the memoized plan:
    /// `None` when the memo does not apply and the full entry point must run.
    // Cost: `memoized_string_plan`, plus the match.
    pub(in crate::runtime) fn match_with_memoized_string_plan(
        &mut self,
        pattern: &str,
        text: &str,
    ) -> Option<Option<RegexCaptures>> {
        let parsed = match self.memoized_string_plan(pattern) {
            StringPlan::Plan(parsed) => parsed,
            StringPlan::Unparsable => return Some(None),
            StringPlan::Full => return None,
        };
        let result = self.regex_match_with_parsed_captures(&parsed, text);
        if let Some(caps) = &result {
            self.persist_embedded_my_decls(caps, &std::collections::HashSet::new());
        }
        Some(result)
    }

    /// The plan `regex_match_with_captures` would match `pattern` with, when
    /// the pattern takes its plain path (see the module docs).
    // Cost: O(n + k), n = the pattern's length (one hash), k = the plain
    // scalars it names (one env probe each); a miss adds the parse.
    fn memoized_string_plan(&self, pattern: &str) -> StringPlan {
        // A qq atom's fallback parse is not cached (`parse_regex` skips its
        // caches there too).
        if crate::runtime::regex_qq_array_interp::in_regex_qq_fallback_parse() {
            return StringPlan::Full;
        }
        let names = super::regex_late_scalars::pattern_scalars(pattern);
        if names.len() > ScalarMask::BITS as usize {
            return StringPlan::Full;
        }
        let mut mask: ScalarMask = 0;
        for (i, name) in names.iter().enumerate() {
            if self.scalar_marked_for_match_time(name) {
                mask |= 1 << i;
            }
        }
        let package = self.current_package_sym();
        let tok_gen =
            crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed);
        let known = STRING_PLAN_MEMO.with(|m| {
            m.borrow().get(pattern).map(|entry| {
                (
                    entry.plain,
                    entry
                        .plans
                        .iter()
                        .find(|(p, g, k, _)| *p == package && *g == tok_gen && *k == mask)
                        .map(|(_, _, _, plan)| Arc::clone(plan)),
                )
            })
        });
        let plain = match known {
            Some((false, _)) => return StringPlan::Full,
            Some((true, Some(plan))) => {
                // A plan cache hit, as `parse_regex`'s would have been.
                crate::vm::vm_stats::record_regex_parse_cache(true);
                return StringPlan::Plan(plan);
            }
            Some((true, None)) => true,
            None => {
                Self::parse_anchored_single_subrule(pattern).is_none()
                    && Self::parse_regex_declarative_prefix(pattern).0.is_empty()
            }
        };
        if !plain {
            Self::string_plan_memo_store(pattern, false, None);
            return StringPlan::Full;
        }
        // The full entry point's plain path, step for step: the text with no
        // declarative prefix, its match-time scalars declared, then parsed.
        let (_, remaining) = Self::parse_regex_declarative_prefix(pattern);
        let marked = self.with_match_time_scalars(&remaining, Vec::new());
        let Some(parsed) = self.parse_regex(&marked) else {
            return StringPlan::Unparsable;
        };
        if Self::parse_cached_by_text(package, tok_gen, &marked, &parsed) {
            Self::string_plan_memo_store(pattern, true, Some((package, tok_gen, mask, &parsed)));
        }
        StringPlan::Plan(parsed)
    }

    /// Whether `with_match_time_scalars` declares the plain scalar `name` a
    /// match-time lexical, given the current bindings.
    // Cost: O(1), a few env probes.
    pub(in crate::runtime) fn scalar_marked_for_match_time(&self, name: &str) -> bool {
        self.late_scalar_reads_at_match_time(name, true)
            && !self.is_compile_time_constant_scalar(name)
    }

    /// Whether `parse_regex` cached `parsed` under (package, text, generation)
    /// alone: `REGEX_PARSE_CACHE` for a static text, or
    /// `REGEX_PURE_DYNAMIC_PARSE_CACHE` for a dynamic one whose pre-pass read
    /// nothing. Any other plan depended on a variable's value.
    // Cost: O(n), n = the text's length (one hash per cache probed).
    fn parse_cached_by_text(
        package: Symbol,
        tok_gen: u64,
        text: &str,
        parsed: &Arc<RegexPattern>,
    ) -> bool {
        let same = |bucket: Option<&rustc_hash::FxHashMap<String, (u64, Arc<RegexPattern>)>>| {
            bucket
                .and_then(|b| b.get(text))
                .is_some_and(|(g, p)| *g == tok_gen && Arc::ptr_eq(p, parsed))
        };
        if crate::runtime::regex_parse::regex_pattern_is_static(text) {
            crate::runtime::regex_parse::REGEX_PARSE_CACHE
                .with(|c| same(c.borrow().get(&(package, None))))
        } else {
            crate::runtime::regex_parse::REGEX_PURE_DYNAMIC_PARSE_CACHE
                .with(|c| same(c.borrow().get(&package)))
        }
    }

    // Cost: O(n), n = the pattern's length (one hash, one copy on insert).
    fn string_plan_memo_store(
        pattern: &str,
        plain: bool,
        plan: Option<(Symbol, u64, ScalarMask, &Arc<RegexPattern>)>,
    ) {
        STRING_PLAN_MEMO.with(|m| {
            let mut m = m.borrow_mut();
            if !m.contains_key(pattern) && m.len() >= STRING_PLAN_MEMO_MAX {
                m.clear();
            }
            let entry = m.entry(pattern.into()).or_insert_with(|| PatternEntry {
                plain,
                plans: Vec::new(),
            });
            if let Some((package, tok_gen, mask, parsed)) = plan {
                // A stale generation's plans are never asked for again.
                entry.plans.retain(|(_, g, _, _)| *g == tok_gen);
                if entry.plans.len() >= PLANS_PER_PATTERN_MAX {
                    entry.plans.clear();
                }
                entry
                    .plans
                    .push((package, tok_gen, mask, Arc::clone(parsed)));
            }
        });
    }
}
