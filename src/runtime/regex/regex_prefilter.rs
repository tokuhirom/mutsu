//! ADR-0099 Stage 1: a memoized static prefilter over an unanchored scan's
//! candidate start positions.
//!
//! Every unanchored scan (`~~ /pattern/`, `.subst`, `s:g///`, `.comb`,
//! `.contains`, `.grep` against a regex) enters the full backtracking engine
//! at every character position — ~983 instructions to establish that
//! `chars[i] != 'z'` (ADR-0099 §2.4). This module answers that same question
//! without entering the engine, three ways, in decreasing order of strength:
//!
//! - a **required literal prefix**, turning the scan into a substring search
//!   (mutsu already ships one 10x faster than rakudo's `.index`; the regex
//!   engine simply never used it, which is the 212x in the issue);
//! - a **first-character set**, a 128-bit ASCII bitmap plus a non-ASCII
//!   policy, rejecting a position in about one instruction instead of ~983;
//! - a **minimum match length**, truncating the tail of the start range.
//!
//! The engine below is untouched, and a prefilter that declines is exactly
//! the status quo: the caller walks every position, as it did before this
//! module existed. Only applying a WRONG prefilter can silently drop a valid
//! match, so everything here over-approximates — see
//! [`super::regex_prefilter_analysis`], which derives the first-set and the
//! length bound and documents what it declines on.
//!
//! Per ADR-0099 §4 constraint 1, none of this may become a second definition
//! of what the engine matches. [`required_literal_prefix`] satisfies that by
//! recognizing a strict *subset* of the literals `regex_ltm_litend.rs` marks
//! as counting toward `litlen` rather than re-deriving its table (see its own doc comment), and the
//! first-set analysis satisfies it by calling the engine's own class
//! evaluator instead of restating it.
//!
//! A fourth derivation, the **required inner literal**, catches the patterns
//! the first two leave behind — `/ \w+ '=>' /` has no leading prefix and a
//! first-set as wide as `\w`, but `'=>'` must still appear somewhere in any
//! match, so one substring search answers the whole scan. It lives in
//! [`super::regex_prefilter_inner`], which states the claim it makes exactly.
//!
//! The first-set analysis also looks *through* a `<subrule>`, which is what
//! ADR-0099 §4 constraint 3 asks for ("keyed by invocant package and
//! `TOKEN_DEFS_GEN` ... or decline") rather than the decline the first three
//! slices took. That makes such a derivation no longer a pure function of the
//! pattern, so it lives in a second, package-and-generation-keyed memo —
//! [`pattern_prefilter_in_pkg`] — while a pattern that mentions no rule name
//! keeps the single pattern-keyed slot and the path it had before. The
//! resolution and everything it still declines on are in
//! [`super::regex_prefilter_subrule`].
//!
//! A *scoped* `:ignoremark` is derived too, rather than sinking the pattern it
//! sits in: the engine matches such a sub-pattern against the mark-stripped
//! subject, so the analysis walks the same stripped tree the matcher does and
//! flags the resulting set as a statement about *stripped* text — which
//! `FirstSet::admits_at` maps back onto the original subject. (A top-level
//! `:ignoremark` already arrives here mark-stripped.)
//!
//! A `<+a -b>` composite class is derived too, in two halves that are
//! justified separately because they are used in opposite directions: its
//! positive items must be over-approximated and so decline on any name a rule
//! could answer to (the engine falls back from a rejecting built-in predicate
//! to a *grammar token* of that name), while its negative items narrow on
//! character evidence alone and need no resolution at all. See
//! [`super::regex_prefilter_composite`].
//!
//! Still out of scope, and still simply declining: the required literal prefix
//! and required inner literal through a rule name (both make a claim about
//! *text*, and the inner literal's decline on anything that can run code is
//! deliberately stronger than the first-set's — see
//! [`super::regex_prefilter_inner`]).

use super::super::*;
use super::regex_prefilter_analysis::{Analyzer, Derivation, derive};
use super::regex_prefilter_ascii::{ASCII_SCAN_MIN, ASCII_SET_MAX, AsciiScan};
use super::regex_prefilter_chain::{Chain, build_chain};
use super::regex_prefilter_firstset::FirstSet;
use super::regex_prefilter_inner::{InnerLiteral, required_inner_literal};
use super::regex_prefilter_memo::{mentions_subrule, pattern_prefilter, pattern_prefilter_in_pkg};
use super::regex_prefilter_scan::ScanPositions;
use crate::symbol::Symbol;
use crate::vm::vm_stats::RegexPrefilterKind;
use std::sync::Arc;

/// Whether the prefilter is enabled. `MUTSU_REGEX_PREFILTER=off` is the kill
/// switch the ADR's testing section asks for: a bisect handle in production,
/// and what makes the differential property test
/// (`tests/regex_prefilter_differential.rs`) cheap to write (run the same
/// corpus with it forced off and compare).
#[inline]
pub(crate) fn prefilter_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| {
        std::env::var_os("MUTSU_REGEX_PREFILTER").as_deref() != Some(std::ffi::OsStr::new("off"))
    })
}

/// Everything derived from one parsed pattern that can narrow a scan.
///
/// Derived once per pattern and cached in its `PatternDerived`, because
/// static patterns are shared through the regex parse cache: the derivation
/// walks the whole token tree and evaluates every character class over the
/// ASCII range, which would swamp the scan it saves if it were repeated per
/// `regex_scan_positions` call (a `:g` loop makes one call per match).
pub(crate) struct Prefilter {
    /// A literal run every match must begin with.
    pub(super) prefix: Option<Box<[char]>>,
    /// A superset of the characters a match may begin with.
    pub(super) first: Option<FirstSet>,
    /// A literal run every match must *contain*, for the patterns that have no
    /// usable prefix. Bounds the match start rather than fixing it.
    pub(super) inner: Option<InnerLiteral>,
    /// ADR-0099 §5's NFA over the declarative leading run (see
    /// [`super::regex_prefilter_chain`]): a bounded sequence of
    /// character-acceptance sets, one per offset from a candidate start,
    /// checked as an ADDITIONAL narrowing layer on top of whichever of the
    /// mechanisms above applies (or the unfiltered range when none do). Never
    /// a replacement for `prefix` — a literal's substring search is both
    /// cheaper and exact where the chain would only re-derive the same
    /// characters one at a time — so it is not even consulted when `prefix`
    /// is `Some`.
    pub(super) chain: Option<Chain>,
    /// A lower bound on the characters any match consumes.
    min_len: usize,
    /// `first`'s [`FirstSet::sweep_set`], worked out once for the pattern
    /// rather than on every candidate search.
    pub(super) first_sweep: Option<[char; 4]>,
    /// `first`'s [`FirstSet::ascii_bytes`]: the bytes a scan of an all-ASCII
    /// subject searches for (`regex_prefilter_ascii`), at most
    /// [`ASCII_SET_MAX`] of them.
    pub(super) first_ascii: Option<([u8; ASCII_SET_MAX], usize)>,
    /// The byte searcher for `prefix` (or, without one, `inner`'s literal)
    /// over an all-ASCII subject, built on the first long ASCII scan: a `:g`
    /// loop scans once per match, and building it per scan would cost more
    /// than a short gap's search (`regex_prefilter_ascii`).
    ascii_finder: std::sync::OnceLock<Option<Arc<memchr::memmem::Finder<'static>>>>,
}

impl Prefilter {
    pub(super) fn build(an: &mut Analyzer, pattern: &RegexPattern, pkg: Symbol) -> Prefilter {
        let Derivation { first, min_len } = derive(an, pattern, pkg);
        let prefix = required_literal_prefix(pattern)
            .map(|p| p.chars().collect::<Vec<char>>().into_boxed_slice());
        let chain = build_chain(an, pattern, pkg);
        Prefilter {
            // A required prefix is strictly stronger than a required inner
            // literal (it fixes the start rather than bounding it), so the
            // inner analysis is not even run when one exists.
            inner: if prefix.is_some() {
                None
            } else {
                required_inner_literal(pattern)
            },
            prefix,
            first_sweep: first.as_ref().and_then(FirstSet::sweep_set),
            first_ascii: first.as_ref().and_then(FirstSet::ascii_bytes),
            first,
            chain,
            min_len,
            ascii_finder: std::sync::OnceLock::new(),
        }
    }

    /// [`Self::ascii_finder`]'s searcher, built on first use.
    // Cost: O(m) on the first call, m = the literal's length; O(1) after.
    pub(super) fn ascii_finder(&self) -> Option<Arc<memchr::memmem::Finder<'static>>> {
        self.ascii_finder
            .get_or_init(|| {
                let literal = match (&self.prefix, &self.inner) {
                    (Some(prefix), _) => prefix,
                    (None, Some(inner)) => &inner.literal,
                    (None, None) => return None,
                };
                AsciiScan::finder(literal)
            })
            .clone()
    }
}

/// The required literal prefix of `pattern`, or `None` when the pattern has
/// no usable one.
///
/// Recognizes only the single simplest case in ADR-0022 §4.3's
/// declarative-leading-literal construction table — a top-level run of
/// `RegexQuant::One`, uncaptured, non-interpolated `RegexAtom::Literal`
/// tokens — and declines on everything else. That is what makes it the
/// memoized static form of the NFA's `litlen` rather than a second definition
/// of it (ADR-0099 §4 constraint 1): every pattern shape this calls "prefix P"
/// is one whose first `P.len()` characters `regex_ltm_litend.rs` marks as
/// counting toward `litlen`, because this recognizes a strict
/// subset of that module's cases rather than an independent reading of the same
/// pattern.
///
/// `:i` / `:m` decline: a case-folded literal is *variable-length* thanks to
/// multi-character folds (`ß`/`SS`, `ﬁ`/`fi`), so searching for a folded
/// needle would be unsound (ADR-0099 §4 constraint 2). Those patterns are
/// narrowed by the first-character set instead, which needs no fixed-length
/// needle.
pub(crate) fn required_literal_prefix(pattern: &RegexPattern) -> Option<String> {
    if pattern.ignore_case || pattern.ignore_mark {
        return None;
    }
    let (prefix, _) = required_literal_prefix_walk(pattern);
    (!prefix.is_empty()).then_some(prefix)
}

/// Walk the literal-only part of one pattern level, returning both the text
/// accumulated so far and whether every token at this level was consumed.
///
/// A transparent group can contribute a required prefix, but the enclosing
/// level may continue after it only when its entire body was a literal run.
/// This is the same distinction `regex_ltm_litend` makes for a `Group`.
fn required_literal_prefix_walk(pattern: &RegexPattern) -> (String, bool) {
    if pattern.ignore_case || pattern.ignore_mark {
        return (String::new(), false);
    }
    let mut prefix = String::new();
    for token in &pattern.tokens {
        // Mirrors `regex_ltm_litend`'s own chain-ending conditions exactly
        // (`token_keeps_open`) for the plain-literal case: a non-constant
        // interpolated literal, any non-`One` quantifier (with or without a
        // separator), or a capture alias all end the declarative chain there,
        // whatever accumulated before it stays valid as a required prefix.
        if token.from_runtime_interpolation {
            return (prefix, false);
        }
        if !matches!(token.quant, RegexQuant::One) || token.separator.is_some() {
            return (prefix, false);
        }
        if token.named_capture.is_some()
            || token.secondary_named_capture.is_some()
            || token.hash_capture.is_some()
        {
            return (prefix, false);
        }
        match &token.atom {
            RegexAtom::Literal(ch) => prefix.push(*ch),
            // A grapheme literal is still a fixed run of codepoints, so it
            // extends the required prefix like any other literal.
            RegexAtom::LiteralGrapheme(g) => prefix.extend(g.chars()),
            // Quoted regex literals parse as transparent groups. A
            // capture-isolated group is likewise invisible to the enclosing
            // match's capture result, unlike `CaptureGroup`, so both may
            // extend a required prefix when their entire body is literal.
            RegexAtom::Group(inner)
            | RegexAtom::CaptureIsolatedGroup(inner)
            | RegexAtom::CaptureIsolatedGroupScoped(inner, _) => {
                let (inner_prefix, inner_complete) = required_literal_prefix_walk(inner);
                prefix.push_str(&inner_prefix);
                if !inner_complete {
                    return (prefix, false);
                }
            }
            _ => return (prefix, false),
        }
    }
    (prefix, true)
}

/// Candidate start positions for an unanchored scan of `pattern` over
/// `chars`, from `from` onward inclusive, as invoked from `pkg`. Narrowed by whichever of the
/// prefilter's mechanisms applies; otherwise every position in `[from,
/// chars.len()]`, exactly as before this module existed.
///
/// Returns a lazy iterator, not a `Vec`: the common case is "try the first
/// few positions and return on the first match", and the un-prefiltered
/// branch must stay a zero-allocation `Range` for that case — building the
/// full remaining-position list up front for every scan (as one call site
/// already did before this module) is exactly the per-scan cost Stage 0
/// exists to remove elsewhere, and this module must not reintroduce it here.
pub(crate) fn regex_scan_positions<'c>(
    interp: &mut Interpreter,
    pattern: &RegexPattern,
    chars: &'c [char],
    from: usize,
    pkg: Symbol,
) -> ScanPositions<'c> {
    if pattern.anchor_start {
        return if from == 0 {
            ScanPositions::Range(0..=0)
        } else {
            ScanPositions::empty()
        };
    }
    if !prefilter_enabled() {
        crate::vm::vm_stats::record_regex_prefilter_declined();
        return ScanPositions::Range(from..=chars.len());
    }
    // Only a pattern that names a rule needs the package-keyed derivation;
    // every other one keeps the single pattern-keyed slot, so the common case
    // pays neither the lock nor the generation read.
    let prefilter = if mentions_subrule(pattern) {
        pattern_prefilter_in_pkg(interp, pattern, pkg)
    } else {
        Arc::clone(pattern_prefilter(pattern))
    };
    // Applied/declined + positions-offered are recorded eagerly here (not
    // lazily per `next()`) because "applied" is a fact about the SCAN, decided
    // once, not about how far the caller happened to iterate before an early
    // return.
    let offered = chars.len().saturating_sub(from).saturating_add(1);
    // A long all-ASCII subject is searched by bytes (`regex_prefilter_ascii`).
    let ascii_text = || {
        (chars.len() >= ASCII_SCAN_MIN)
            .then(|| super::regex_helpers::current_ascii_subject(chars))
            .flatten()
    };

    if let Some(prefix) = prefilter.prefix.as_deref() {
        // A match must both contain the prefix at its start and be long
        // enough overall, so the last viable start is bounded by the stricter
        // of the two.
        let Some(last) = chars.len().checked_sub(prefix.len().max(prefilter.min_len)) else {
            return ScanPositions::empty();
        };
        crate::vm::vm_stats::record_regex_prefilter_applied(
            RegexPrefilterKind::LiteralPrefix,
            offered,
        );
        let ascii = ascii_text().map(|t| AsciiScan::literal(t, prefilter.ascii_finder()));
        return ScanPositions::Literal {
            chars,
            prefilter,
            pos: from,
            last,
            ascii,
        };
    }

    if let Some(needle) = leading_var_needle(interp, pattern) {
        let Some(last) = chars.len().checked_sub(needle.len().max(prefilter.min_len)) else {
            return ScanPositions::empty();
        };
        crate::vm::vm_stats::record_regex_prefilter_applied(
            RegexPrefilterKind::LiteralPrefix,
            offered,
        );
        let ascii = ascii_text().map(|t| AsciiScan::literal(t, AsciiScan::finder(&needle)));
        return ScanPositions::Needle {
            chars,
            needle,
            pos: from,
            last,
            ascii,
        };
    }

    if let Some(inner) = prefilter.inner.as_ref() {
        // A match holds `min_before` characters plus the literal itself, which
        // is a tighter bound than the derived minimum whenever the walk that
        // found the literal saw further than the first-set walk did.
        let needed = prefilter
            .min_len
            .max(inner.min_before.saturating_add(inner.literal.len()));
        let Some(last) = chars.len().checked_sub(needed) else {
            return ScanPositions::empty();
        };
        crate::vm::vm_stats::record_regex_prefilter_applied(
            RegexPrefilterKind::InnerLiteral,
            offered,
        );
        let ascii = ascii_text().map(|t| AsciiScan::literal(t, prefilter.ascii_finder()));
        return with_chain(
            ScanPositions::Inner {
                chars,
                prefilter: Arc::clone(&prefilter),
                pos: from,
                last,
                search: from,
                window_end: None,
                exhausted: false,
                ascii,
            },
            chars,
            prefilter,
        );
    }

    if prefilter.first.is_some() {
        // A pattern with a first-character set consumes at least one
        // character by construction, so `chars.len()` is never a viable start
        // even when no larger bound was derived.
        let Some(last) = chars.len().checked_sub(prefilter.min_len.max(1)) else {
            return ScanPositions::empty();
        };
        crate::vm::vm_stats::record_regex_prefilter_applied(
            RegexPrefilterKind::FirstCharSet,
            offered,
        );
        let ascii = prefilter
            .first_ascii
            .and_then(|(bytes, len)| Some(AsciiScan::set(ascii_text()?, &bytes[..len])));
        return with_chain(
            ScanPositions::FirstChar {
                chars,
                prefilter: Arc::clone(&prefilter),
                pos: from,
                last,
                ascii,
            },
            chars,
            prefilter,
        );
    }

    crate::vm::vm_stats::record_regex_prefilter_declined();
    // Even a pattern with no usable first-set can carry a length bound (`/. . ./`
    // derives one), and trimming the tail of the range costs nothing.
    let range = match chars.len().checked_sub(prefilter.min_len) {
        Some(last) => ScanPositions::Range(from..=last),
        None => return ScanPositions::empty(),
    };
    with_chain(range, chars, prefilter)
}

/// The name of the plain `$var` a pattern begins with, when that read can be
/// hoisted out of the scan: the atom is a bare single `VarInterp` at the
/// pattern's start and no atom of the pattern runs code or declares a
/// variable, so nothing can write the variable between the scan's start and
/// the cursor reaching the atom. `:i`/`:ignoremark` patterns decline, since
/// their comparison is not a plain character match.
// Cost: O(t) once per pattern (memoized), t = the pattern's size.
fn leading_var_name(pattern: &RegexPattern) -> Option<&str> {
    pattern
        .derived
        .leading_var
        .get_or_init(|| {
            if pattern.ignore_case || pattern.ignore_mark {
                return None;
            }
            let first = pattern.tokens.first()?;
            let RegexAtom::VarInterp(name) = &first.atom else {
                return None;
            };
            if !matches!(first.quant, RegexQuant::One)
                || first.separator.is_some()
                || super::regex_prefilter_analysis::pattern_runs_code(pattern, 0)
            {
                return None;
            }
            Some(name.as_str().into())
        })
        .as_deref()
}

/// The text a scan of `pattern` must find at every match start: the value of
/// its leading `$var` (see [`leading_var_name`]) when that is a non-empty
/// `Str`, read once here instead of once per start position. Any other value
/// (a `Regex`, a junction, an undefined one) declines.
// Cost: O(v), v = the value's length.
fn leading_var_needle(interp: &Interpreter, pattern: &RegexPattern) -> Option<Box<[char]>> {
    let name = leading_var_name(pattern)?;
    let val = interp
        .env
        .get(name)
        .or_else(|| interp.env.get(&format!("${name}")))?
        .clone()
        .into_deref();
    if !matches!(val.view(), ValueView::Str(_)) {
        return None;
    }
    let text = val.as_str()?;
    (!text.is_empty()).then(|| text.chars().collect())
}

/// Wrap `positions` with the ADR-0099 §5 NFA chain when the pattern has one —
/// a purely additive layer (see [`Prefilter::chain`]'s doc comment): every
/// position the chain rejects was never viable, and a pattern with no usable
/// chain pays nothing extra at all, since `with_chain` is then the identity.
fn with_chain<'c>(
    positions: ScanPositions<'c>,
    chars: &'c [char],
    prefilter: Arc<Prefilter>,
) -> ScanPositions<'c> {
    if prefilter.chain.is_none() {
        return positions;
    }
    crate::vm::vm_stats::record_regex_prefilter_chain_engaged();
    ScanPositions::Chained {
        inner: Box::new(positions),
        chars,
        prefilter,
    }
}

#[cfg(test)]
#[path = "regex_prefilter_tests.rs"]
mod tests;
