//! `:temp $x = 5;` and `:let $x = 5;` in a pattern.
//!
//! Both are Raku's `temp` and `let` statements about a variable outside the
//! rule, run where the cursor reaches them, and the rule is the scope they
//! belong to: a `temp` is undone when the rule returns, a `let` when the rule
//! does not match. The assignment is a write like any a `{ … }` block makes,
//! so the rules this one calls and the closures over the variable see it.
//!
//! Backtracking inside the rule leaves the statement in force, wherever it goes
//! back to; giving the rule up undoes both kinds. Backtracking
//! into a rule that has returned does not run the statement again: as in
//! rakudo, the rest of the rule then sees the restored value.

use super::rx_frame::FrameId;
use super::rx_levels::Levels;
use super::rx_scope::Scopes;
use crate::runtime::regex::regex_eval::strip_regex_pkg_prefix;
use crate::runtime::regex_types::RegexAtom;
use crate::runtime::{Interpreter, LetSaveEntry};
use crate::symbol::Symbol;

/// Whether the declaration `code` of a pattern is a `:temp` / `:let`.
// Cost: O(1).
pub(super) fn is_temporizing(code: &str) -> bool {
    ["temp", "let"].iter().any(|declarator| {
        code.trim_start()
            .strip_prefix(declarator)
            .is_some_and(|rest| rest.starts_with(char::is_whitespace))
    })
}

/// What one run of a `:temp` / `:let` statement saved.
pub(super) struct Temporized {
    /// The rule's frame; `None` is the pattern the run started from.
    frame: Option<FrameId>,
    /// The values the statement replaced.
    saved: Vec<LetSaveEntry>,
    /// Whether undoing the statement still restores them: not once a `:temp` is
    /// undone, or the rule of a `:let` has matched.
    standing: bool,
}

impl Interpreter {
    /// Run the `:temp` / `:let` statement held by the code atom `atom` at
    /// `pos`. `None` when it died.
    // Cost: O(1) amortized to merge the delta, plus `regex_code_atom`'s own
    // cost (one run of the statement).
    pub(super) fn rx_temporize(
        &mut self,
        scopes: &mut Scopes,
        atom: &RegexAtom,
        (chars, pos): (&[char], usize),
        levels: &mut Levels,
        (pkg, rule_pkg): (Symbol, Option<Symbol>),
        frame: Option<FrameId>,
    ) -> Option<()> {
        use crate::runtime::regex::regex_helpers::{CODE_ATOMS_INERT, LTM_DECLARATIVE_MODE};
        // A measurement runs no code; the statement takes no input.
        if LTM_DECLARATIVE_MODE.with(std::cell::Cell::get)
            || CODE_ATOMS_INERT.with(std::cell::Cell::get)
        {
            return Some(());
        }
        self.regex_state.keep_let_saves = true;
        let ran = self.regex_code_atom(atom, chars, pos, levels.top().caps(), pkg, rule_pkg);
        self.regex_state.keep_let_saves = false;
        let mut saved = std::mem::take(&mut self.regex_state.rule_let_saves);
        // The slot is one of the statement's own code, which is gone. A lexical
        // of the rule itself goes with the rule.
        saved.retain(|entry| !levels.top().caps().regex_vars().contains_key(&entry.name));
        for entry in &mut saved {
            entry.slot = None;
            let bare = strip_regex_pkg_prefix(&pkg, &entry.name);
            if bare.len() != entry.name.len() {
                entry.name = bare.to_string();
            }
        }
        let Some((_, delta)) = ran else {
            self.rx_restore_saves(saved);
            return None;
        };
        levels.edit(|s| s.merge_delta(delta));
        if !saved.is_empty() {
            scopes.push_temporized(Temporized {
                frame,
                saved,
                standing: true,
            });
        }
        Some(())
    }

    /// The rule of `frame` has matched: keep what its `:let` statements
    /// assigned. For a call, undo its `:temp` statements, innermost first; the
    /// pattern the run started from keeps them until the run ends.
    // Cost: O(s), s = the binding sets the run installed, plus the restores.
    pub(super) fn rx_temporized_settle(
        &mut self,
        scopes: &mut Scopes,
        frame: Option<FrameId>,
    ) {
        for saved in scopes.temporized().rev() {
            if saved.frame != frame || !saved.standing {
                continue;
            }
            if !saved.saved.iter().any(|entry| entry.is_temp) {
                saved.standing = false;
            } else if frame.is_some() {
                self.rx_temporized_restore(saved);
            }
        }
    }

    /// Backtracking left only the first `alive` frames: undo what the rules of
    /// the others temporized, innermost first.
    // Cost: O(s), s = the binding sets the run installed, plus the restores.
    pub(super) fn rx_temporized_abandon(&mut self, scopes: &mut Scopes, alive: usize) {
        for saved in scopes.temporized().rev() {
            if saved.frame.is_some_and(|frame| frame as usize >= alive) {
                self.rx_temporized_restore(saved);
            }
        }
    }

    /// Put back the values the statement replaced, while it stands.
    // Cost: O(v), v = the saved variables, plus their elements.
    pub(super) fn rx_temporized_restore(&mut self, saved: &mut Temporized) {
        if !saved.standing {
            return;
        }
        saved.standing = false;
        self.rx_restore_saves(std::mem::take(&mut saved.saved));
    }

    /// Assign the saved values, newest first, where the variables' owners see
    /// them.
    // Cost: O(v), v = the saved variables, plus their elements.
    fn rx_restore_saves(&mut self, saved: Vec<LetSaveEntry>) {
        for entry in saved.into_iter().rev() {
            let name = entry.name.clone();
            self.restore_let_entry(entry);
            if name.is_empty() {
                continue;
            }
            let Some(value) = self.env.get(&name).cloned() else {
                continue;
            };
            // The caller's local slot is refreshed as after a code block's
            // write (`eval_regex_code_block_body`).
            if let Some(set) = self.coherence.carrier_writes.as_mut() {
                set.insert(name.clone());
            }
            self.coherence.pending_local_updates.push((name, value));
        }
    }
}
