//! `:i` / `:m` switched part-way through a sequence (`/:i ab :!i C/`).
//!
//! A [`RegexPattern`] carries one `ignore_case` and one `ignore_mark`, while an
//! inline modifier holds only from where it is written to the end of its
//! group. The parser records each switch here, and a sequence whose atoms are
//! not all under the same modes gets the differing runs wrapped in a `Group`
//! level of their own, as if they had been written `[:i ab] C`.

use super::*;
use crate::regex_syntax::types::{RegexAtom, RegexPatternSyntax, RegexQuant, RegexToken};

#[derive(Clone, Copy, PartialEq, Eq)]
struct Modes {
    ignore_case: bool,
    ignore_mark: bool,
}

/// The modes in force along one sequence, by index of the token they start at.
pub struct FoldModes {
    initial: Modes,
    switches: Vec<(usize, Modes)>,
}

impl FoldModes {
    // Cost: O(1).
    pub fn new(ignore_case: bool, ignore_mark: bool) -> Self {
        Self {
            initial: Modes {
                ignore_case,
                ignore_mark,
            },
            switches: Vec::new(),
        }
    }

    /// Record the modes that hold from token `index` on.
    // Cost: O(1) amortized.
    pub fn switch_at(&mut self, index: usize, ignore_case: bool, ignore_mark: bool) {
        self.switches.push((
            index,
            Modes {
                ignore_case,
                ignore_mark,
            },
        ));
    }

    /// Wrap the runs of `tokens` whose modes differ from the ones the whole
    /// sequence can carry, which are stored through `ignore_case` and
    /// `ignore_mark` (they arrive holding the modes of the last atom).
    ///
    /// Returned with `ws_barriers`, indices into `tokens`, moved along. A `~`
    /// construct spans its neighbours, so a sequence holding one is left as it
    /// is, under the last modes.
    // Cost: O(1) without a switch after the first token; O(t * s) otherwise,
    // t = tokens, s = switches.
    pub fn scope_tokens(
        &self,
        tokens: Vec<RegexToken>,
        ws_barriers: Vec<usize>,
        ignore_case: &mut bool,
        ignore_mark: &mut bool,
    ) -> (Vec<RegexToken>, Vec<usize>) {
        if self
            .switches
            .iter()
            .all(|&(index, _)| index == 0 || index >= tokens.len())
            && self.switches.last().is_none_or(|&(index, _)| index == 0)
        {
            return (tokens, ws_barriers);
        }
        if tokens
            .iter()
            .any(|token| matches!(token.atom, RegexAtom::TildeMarker))
        {
            return (tokens, ws_barriers);
        }
        let modes_at = |index: usize| {
            self.switches
                .iter()
                .rev()
                .find(|&&(start, _)| start <= index)
                .map_or(self.initial, |&(_, modes)| modes)
        };
        let modes: Vec<Modes> = (0..tokens.len()).map(modes_at).collect();
        let base = Modes {
            ignore_case: modes.iter().all(|m| m.ignore_case),
            ignore_mark: modes.iter().all(|m| m.ignore_mark),
        };
        // Marks compared here and there: a run that compares them says so, or
        // an enclosing `:m` would strip it with the rest.
        let marks_mixed = !base.ignore_mark && modes.iter().any(|m| m.ignore_mark);
        *ignore_case = base.ignore_case;
        *ignore_mark = base.ignore_mark;

        let mut out: Vec<RegexToken> = Vec::with_capacity(tokens.len());
        let mut barriers = Vec::with_capacity(ws_barriers.len());
        let mut run: Vec<RegexToken> = Vec::new();
        let mut run_modes = base;
        for (index, token) in tokens.into_iter().enumerate() {
            // A declaration belongs to the sequence, not to the run it is in.
            let plain = matches!(token.atom, RegexAtom::VarDecl { .. })
                || (modes[index] == base && !marks_mixed);
            if !run.is_empty() && (plain || modes[index] != run_modes) {
                out.push(scoped_run(std::mem::take(&mut run), run_modes, marks_mixed));
            }
            if ws_barriers.contains(&index) {
                barriers.push(out.len());
            }
            if plain {
                out.push(token);
            } else {
                run_modes = modes[index];
                run.push(token);
            }
        }
        if !run.is_empty() {
            out.push(scoped_run(run, run_modes, marks_mixed));
        }
        (out, barriers)
    }
}

/// `tokens` as one uncaptured level under `modes`.
// Cost: O(t), t = tokens (the merge of adjacent literals into graphemes).
fn scoped_run(tokens: Vec<RegexToken>, modes: Modes, marks_mixed: bool) -> RegexToken {
    let pattern = RegexPattern::from_syntax(RegexPatternSyntax {
        tokens: super::regex_parse_grapheme::merge_grapheme_literal_tokens(tokens, &[]),
        anchor_start: false,
        anchor_end: false,
        ignore_case: modes.ignore_case,
        ignore_mark: modes.ignore_mark,
        exact_mark: marks_mixed && !modes.ignore_mark,
    });
    RegexToken {
        atom: RegexAtom::Group(pattern),
        quant: RegexQuant::One,
        named_capture: None,
        secondary_named_capture: None,
        hash_capture: None,
        force_list_capture: false,
        ratchet: false,
        frugal: false,
        separator: None,
        from_runtime_interpolation: false,
        subrule_call_capture: false,
        sym_literal_capture: false,
        keeps_backtracking: false,
    }
}
