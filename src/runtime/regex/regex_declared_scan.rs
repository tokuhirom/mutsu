//! The scan of a pattern that starts with declarations (`/ :my $n = 1; … /`).
//!
//! `Interpreter::regex_match_with_captures` takes such a prefix out of the
//! pattern and declares its variables in the env. They belong to one attempt:
//! rakudo runs the declarations at every position the scan tries, so an
//! attempt does not see what a failed one before it left in them.

use super::super::*;
use super::regex_helpers::{is_grapheme_boundary, take_subparse_anchor};
use super::regex_prefilter::regex_scan_positions;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;
use std::sync::Arc;

/// One declaration of a prefix, ready to run again.
pub(super) struct PrefixDeclaration {
    stmts: Arc<Vec<crate::ast::Stmt>>,
    id: u64,
    /// The initializer is code whose runs can be counted from outside, so it
    /// runs also at a start that the prefilter knows to fail.
    observable: bool,
}

impl PrefixDeclaration {
    // Cost: O(n), n = the length of the source.
    pub(super) fn new(source: &str, stmts: Arc<Vec<crate::ast::Stmt>>, id: u64) -> Self {
        let observable = source
            .split_once('=')
            .is_some_and(|(_, init)| init.contains(|c: char| c.is_alphabetic() || c == '{'));
        Self {
            stmts,
            id,
            observable,
        }
    }
}

impl Interpreter {
    /// Match `parsed` in `text`, with `declarations` run again for every start
    /// after the first, whose run the caller did.
    // Cost: O(n) positions plus the attempts and, per attempt, the
    // declarations; n = the length of the subject.
    pub(super) fn regex_match_redeclaring(
        &mut self,
        parsed: &RegexPattern,
        text: &str,
        declarations: &[PrefixDeclaration],
    ) -> Option<RegexCaptures> {
        if declarations.is_empty()
            || parsed.anchor_start
            || super::rx::ignoremark_strips_subject(parsed)
        {
            return self.regex_match_with_parsed_captures(parsed, text);
        }
        let pkg = self.current_package_sym();
        let target = MatchTarget::new(text);
        let _target_scope = super::regex_helpers::MatchTargetScope::enter(target.clone());
        let chars = target.chars();
        let finish = |start: usize, end: usize, mut caps: RegexCaptures| {
            caps.finish_span(start, end);
            caps.set_target(Some(target.clone()));
            caps
        };
        if take_subparse_anchor() {
            return self
                .regex_match_end_from_caps_in_pkg(parsed, chars, 0, pkg)
                .map(|(end, caps)| finish(0, end, caps));
        }
        let observable = declarations.iter().any(|decl| decl.observable);
        // The start that the declarations ran for last.
        let mut declared = 0;
        for start in regex_scan_positions(self, parsed, chars, 0, pkg) {
            if !self.redeclare_up_to(start, &mut declared, chars, declarations, observable) {
                return None;
            }
            if let Some((end, caps)) = self.rx_match_first(parsed, chars, start, pkg) {
                return Some(finish(start, end, caps));
            }
            if crate::runtime::regex_parse::PENDING_REGEX_ERROR.with(|e| e.borrow().is_some()) {
                return None;
            }
        }
        if observable {
            self.redeclare_up_to(chars.len(), &mut declared, chars, declarations, true);
        }
        None
    }

    /// Run `declarations` for the attempt at `start`, and for the ones since
    /// `declared` when their runs are `observable`. False when one died, with
    /// the error parked.
    // Cost: O(d) runs, d = the declarations; times the positions passed when
    // observable.
    fn redeclare_up_to(
        &mut self,
        start: usize,
        declared: &mut usize,
        chars: &[char],
        declarations: &[PrefixDeclaration],
        observable: bool,
    ) -> bool {
        let from = if observable { *declared + 1 } else { start };
        for at in from..=start {
            if at == *declared || !is_grapheme_boundary(chars, at) {
                continue;
            }
            for decl in declarations {
                if let Err(e) = self.eval_pattern_declarations(&decl.stmts, Some(decl.id)) {
                    self.park_regex_code_error(e);
                    return false;
                }
            }
        }
        *declared = start;
        true
    }
}
