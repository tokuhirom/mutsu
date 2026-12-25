//! The public-match entry path that matches on a transformed copy of the
//! subject: `:m` (combining marks stripped). It maps every recorded position
//! back to the original subject, including the fates of a declarative-prefix
//! measurement (`regex_ltm_fate`).

use super::super::*;
use super::regex_helpers::{map_pos, strip_marks_pattern};
use super::regex_ltm_fate::{ltm_fate_frame_close_into, ltm_fate_frame_open};
use super::regex_prefilter::regex_scan_positions;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;

impl Interpreter {
    /// `:m`: match on the mark-stripped subject.
    pub(super) fn regex_match_ignoremark_captures(
        &mut self,
        parsed: &RegexPattern,
        target: &MatchTarget,
        pkg: Symbol,
    ) -> Option<RegexCaptures> {
        let stripped = target.stripped();
        let stripped_chars = stripped.chars();
        let stripped_parsed = strip_marks_pattern(parsed);
        let orig_len = target.chars().len();
        let enclosing_fate = ltm_fate_frame_open();
        let mut result = None;
        if stripped_parsed.anchor_start {
            result = self
                .regex_match_end_from_caps_in_pkg(&stripped_parsed, stripped_chars, 0, pkg)
                .map(|(end, mut caps)| {
                    caps.finish_span(0, end);
                    super::regex_helpers::remap_caps_spans(
                        &mut caps,
                        stripped.stripped_map(),
                        orig_len,
                    );
                    caps.set_target(Some(target.clone()));
                    caps
                });
        } else {
            for start in regex_scan_positions(self, &stripped_parsed, stripped_chars, 0, pkg) {
                if let Some((end, mut caps)) = self.regex_match_end_from_caps_in_pkg(
                    &stripped_parsed,
                    stripped_chars,
                    start,
                    pkg,
                ) {
                    caps.finish_span(start, end);
                    super::regex_helpers::remap_caps_spans(
                        &mut caps,
                        stripped.stripped_map(),
                        orig_len,
                    );
                    caps.set_target(Some(target.clone()));
                    result = Some(caps);
                    break;
                }
            }
        }
        ltm_fate_frame_close_into(enclosing_fate, |fate| {
            map_pos(fate, stripped.stripped_map(), orig_len)
        });
        result
    }
}
