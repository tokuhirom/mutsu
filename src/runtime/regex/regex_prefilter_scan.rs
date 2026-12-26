//! [`ScanPositions`], the iterator a narrowed scan walks — the consuming half
//! of the ADR-0099 Stage 1 prefilter, split out from the [`Prefilter`] the
//! facts are derived into ([`super::regex_prefilter`]).
//!
//! One variant per narrowing mechanism, plus the plain `Range` an unfiltered
//! scan falls back to. Each variant is *lazy*: the common case is "try the
//! first few positions and return on the first match", so a scan must not pay
//! for positions the caller never asks for — see
//! [`super::regex_prefilter::regex_scan_positions`] for why that matters.

use super::regex_prefilter::Prefilter;
use super::regex_prefilter_ascii::AsciiScan;
use super::regex_helpers::is_grapheme_boundary;
use super::regex_prefilter_find::find_literal;
use std::sync::Arc;

/// Iterator returned by [`super::regex_prefilter::regex_scan_positions`]. See
/// that function's doc comment for why this is an iterator rather than a `Vec`.
pub(crate) enum ScanPositions<'c> {
    /// Every position a grapheme starts at. The other variants need no such
    /// check: they only offer starts of a pattern that consumes a character,
    /// and an atom refuses the middle of a grapheme itself.
    Range(std::ops::RangeInclusive<usize>, &'c [char]),
    /// Positions where the pattern's required literal prefix occurs.
    Literal {
        chars: &'c [char],
        prefilter: Arc<Prefilter>,
        pos: usize,
        /// Inclusive last viable start.
        last: usize,
        /// The subject's bytes and the search over them, when the subject
        /// is a long all-ASCII one (`regex_prefilter_ascii`).
        ascii: Option<AsciiScan>,
    },
    /// Positions where the value of the pattern's leading `$var` occurs: the
    /// variable was read once for the whole scan (nothing in a code-free
    /// pattern can write it) and its text is the required literal prefix.
    Needle {
        chars: &'c [char],
        needle: Box<[char]>,
        pos: usize,
        /// Inclusive last viable start.
        last: usize,
        /// The subject's bytes and the search over them, when the subject
        /// is a long all-ASCII one (`regex_prefilter_ascii`).
        ascii: Option<AsciiScan>,
    },
    /// Positions whose character is in the pattern's first-character set.
    FirstChar {
        chars: &'c [char],
        prefilter: Arc<Prefilter>,
        pos: usize,
        /// Inclusive last viable start.
        last: usize,
        /// The subject's bytes and the search over them, when the subject
        /// is a long all-ASCII one (`regex_prefilter_ascii`).
        ascii: Option<AsciiScan>,
    },
    /// Positions consistent with an occurrence of the pattern's required
    /// *inner* literal — each occurrence at `p` admits the window
    /// `[p - max_before, p - min_before]` — additionally filtered by the
    /// first-character set when there is one, since both are necessary
    /// conditions and applying both is free.
    Inner {
        chars: &'c [char],
        prefilter: Arc<Prefilter>,
        /// Next position that may be yielded. Monotonic, which is what keeps
        /// overlapping windows from yielding a position twice.
        pos: usize,
        /// Inclusive last viable start.
        last: usize,
        /// Where the next needle search begins.
        search: usize,
        /// Inclusive end of the window currently being walked.
        window_end: Option<usize>,
        /// The needle has no further occurrence, so no window can open again.
        exhausted: bool,
        /// The subject's bytes and the search over them, when the subject
        /// is a long all-ASCII one (`regex_prefilter_ascii`).
        ascii: Option<AsciiScan>,
    },
    /// `inner` re-filtered by the pattern's ADR-0099 §5 NFA chain (see
    /// [`super::regex_prefilter::Prefilter::chain`]) — a purely additive
    /// layer that can only reject a position `inner` already yielded, never
    /// admit one it did not.
    Chained {
        inner: Box<ScanPositions<'c>>,
        chars: &'c [char],
        prefilter: Arc<Prefilter>,
    },
}

impl ScanPositions<'_> {
    /// No candidate at all — the subject is shorter than any match could be.
    pub(super) fn empty() -> Self {
        #[expect(clippy::reversed_empty_ranges, reason = "an empty RangeInclusive")]
        ScanPositions::Range(1..=0, &[])
    }
}

impl ScanPositions<'_> {
    /// Drop every candidate below `target`: the next one yielded is the first
    /// the iterator would have yielded at `target` or later. A scan that has
    /// proved a run of starts futile uses this instead of pulling each one.
    // Cost: O(1) for every variant (the needle search resumes from the new
    // position on the next pull).
    pub(crate) fn advance_to(&mut self, target: usize) {
        match self {
            ScanPositions::Range(r, _) => {
                if target > *r.start() {
                    *r = target..=*r.end();
                }
            }
            ScanPositions::Literal { pos, .. }
            | ScanPositions::Needle { pos, .. }
            | ScanPositions::FirstChar { pos, .. }
            | ScanPositions::Inner { pos, .. } => *pos = (*pos).max(target),
            ScanPositions::Chained { inner, .. } => inner.advance_to(target),
        }
    }
}

impl Iterator for ScanPositions<'_> {
    type Item = usize;

    fn next(&mut self) -> Option<usize> {
        match self {
            ScanPositions::Range(r, chars) => r.find(|&at| is_grapheme_boundary(chars, at)),
            ScanPositions::Literal {
                chars,
                prefilter,
                pos,
                last,
                ascii,
            } => {
                let needle = prefilter.prefix.as_deref().unwrap_or_default();
                let found = match ascii {
                    Some(a) => a.find_literal(needle.len(), *pos, *last),
                    None => find_literal(chars, needle, *pos, *last),
                };
                let Some(candidate) = found else {
                    *pos = *last + 1;
                    return None;
                };
                *pos = candidate + 1;
                crate::vm::vm_stats::record_regex_prefilter_position_hit();
                Some(candidate)
            }
            ScanPositions::Needle {
                chars,
                needle,
                pos,
                last,
                ascii,
            } => {
                let found = match ascii {
                    Some(a) => a.find_literal(needle.len(), *pos, *last),
                    None => find_literal(chars, needle, *pos, *last),
                };
                let Some(candidate) = found else {
                    *pos = *last + 1;
                    return None;
                };
                *pos = candidate + 1;
                crate::vm::vm_stats::record_regex_prefilter_position_hit();
                Some(candidate)
            }
            ScanPositions::FirstChar {
                chars,
                prefilter,
                pos,
                last,
                ascii,
            } => {
                let set = prefilter.first.as_ref()?;
                let Some(candidate) = set.find_admitted_swept(
                    chars,
                    *pos,
                    *last,
                    prefilter.first_sweep,
                    ascii.as_ref(),
                ) else {
                    *pos = *last + 1;
                    return None;
                };
                *pos = candidate + 1;
                crate::vm::vm_stats::record_regex_prefilter_position_hit();
                Some(candidate)
            }
            ScanPositions::Inner {
                chars,
                prefilter,
                pos,
                last,
                search,
                window_end,
                exhausted,
                ascii,
            } => {
                let inner = prefilter.inner.as_ref()?;
                let set = prefilter.first.as_ref();
                loop {
                    if let Some(end) = *window_end {
                        let stop = end.min(*last);
                        if *pos <= stop {
                            let found = match set {
                                None => Some(*pos),
                                Some(s) => s.find_admitted(chars, *pos, stop),
                            };
                            if let Some(candidate) = found {
                                *pos = candidate + 1;
                                crate::vm::vm_stats::record_regex_prefilter_position_hit();
                                return Some(candidate);
                            }
                            *pos = stop + 1;
                        }
                        *window_end = None;
                        if *pos > *last {
                            return None;
                        }
                    }
                    if *exhausted {
                        return None;
                    }
                    let found = match ascii {
                        Some(a) => a.find_literal(inner.literal.len(), *search, usize::MAX),
                        None => find_literal(chars, &inner.literal, *search, usize::MAX),
                    };
                    let Some(at) = found else {
                        *exhausted = true;
                        return None;
                    };
                    *search = at + 1;
                    // An occurrence closer to the subject start than the
                    // pattern's minimum lead-in cannot be the one a match
                    // contains; the next occurrence still can.
                    let Some(end) = at.checked_sub(inner.min_before) else {
                        continue;
                    };
                    if end < *pos {
                        // Entirely behind the positions already yielded.
                        continue;
                    }
                    if let Some(max_before) = inner.max_before {
                        *pos = (*pos).max(at.saturating_sub(max_before));
                    }
                    *window_end = Some(end);
                }
            }
            ScanPositions::Chained {
                inner,
                chars,
                prefilter,
            } => {
                let chain = prefilter.chain.as_ref()?;
                loop {
                    let candidate = inner.next()?;
                    if chain.admits(chars, candidate) {
                        return Some(candidate);
                    }
                    crate::vm::vm_stats::record_regex_prefilter_chain_rejection();
                }
            }
        }
    }
}
