//! The scan's verdicts once the walk is done: which calls an enclosing
//! scope's routine explains, and which `&name` references are judged as
//! calls.

use std::collections::HashSet;

use super::operators;
use super::scan::Scan;

impl Scan<'_> {
    /// Judge each `&name` reference as a call of its scope (`say &nosuch` is
    /// "Undeclared routine"). Comes before
    /// [`Scan::resolve_body_scoped_calls`].
    // Cost: O(v), v = `&name` references.
    pub(super) fn adopt_code_vars(&mut self) {
        let line = self.line;
        let current = self.current;
        for (name, at, frame) in &std::mem::take(&mut self.code_vars) {
            if operators::is_operator(name) {
                self.operator_vars.push((name.clone(), *at));
                continue;
            }
            self.line = *at;
            self.current = *frame;
            self.record_call(name);
        }
        self.line = line;
        self.current = current;
    }

    /// Judge each `&infix:<name>` reference to an operator that the unit
    /// declares nowhere, at any scope, as a call.
    // Cost: O(v + f * r), v = references, f = frames, r = routines each.
    pub(super) fn adopt_operator_vars(&mut self) {
        // With a `use` below the top level, one inside its scope may name what
        // it imported (#13441).
        if self.frames.iter().any(|f| f.opaque_imports) {
            return;
        }
        for (name, line) in std::mem::take(&mut self.operator_vars) {
            let declared_somewhere = |name: &str| {
                self.declared.contains(name)
                    || self.body_routines.contains(name)
                    || self.frames.iter().any(|f| f.routines.contains(name))
            };
            // What it may be a metaoperator of can also come from outside the
            // unit, where only the name itself is asked about.
            let from_outside =
                self.eval || !self.loaded_uses.is_empty() || !self.conditional_uses.is_empty();
            let layered = || operators::is_made_of(&name, &|base| base != name);
            if !operators::is_made_of(&name, &declared_somewhere) && !(from_outside && layered()) {
                self.calls.push((name, line));
            }
        }
    }

    /// Drop every call that a routine declared in an enclosing routine body
    /// explains.
    ///
    /// The BEGIN prologue holds copies of the routines a nested `BEGIN` calls,
    /// without the ones declared below that `BEGIN`: they do not exist when it
    /// runs. A call of one in a copy is the call written in the nested scope,
    /// where the declaration explains it, so it is dropped with that one; if
    /// the `BEGIN` reaches it, running it reports the error (#23108).
    // Cost: O(c * d), c = calls, d = routine-body nesting depth.
    pub(super) fn resolve_body_scoped_calls(&mut self) {
        self.keep_judged_uppercase_calls();
        let frames = &self.frames;
        let call_frames = std::mem::take(&mut self.call_frames);
        let explained: Vec<bool> = self
            .calls
            .iter()
            .zip(&call_frames)
            .map(|((name, _), frame)| {
                let mut frame = *frame;
                while let Some(i) = frame {
                    if frames[i].routines.contains(name) || frames[i].opaque_imports {
                        return true;
                    }
                    frame = frames[i].parent;
                }
                false
            })
            .collect();
        let calls = std::mem::take(&mut self.calls);
        let written: HashSet<&(String, i64)> = calls
            .iter()
            .zip(&explained)
            .filter_map(|(call, explained)| explained.then_some(call))
            .collect();
        self.calls = calls
            .iter()
            .zip(explained.iter().zip(&call_frames))
            .filter(|(call, (explained, frame))| {
                let copied = frame.is_some_and(|i| frames[i].in_begin) && written.contains(call);
                !**explained && !copied
            })
            .map(|(call, _)| call.clone())
            .collect();
    }

    /// A capitalised name (in an `EVAL`, a bareword, not a call) is left to the
    /// undeclared-name check, which takes a routine as declared wherever it is. So the names
    /// that the unit declares only as a routine of some nested scope are
    /// judged here (`module M { sub O { } }; say O`).
    // Cost: O(c), c = calls.
    fn keep_judged_uppercase_calls(&mut self) {
        if self.term_order {
            return;
        }
        let kept: Vec<bool> = self
            .calls
            .iter()
            .enumerate()
            .map(|(i, (name, _))| {
                !name.starts_with(|c: char| c.is_ascii_uppercase())
                    || self.eval && !self.capital_words.contains(&i)
                    || crate::ast::PhaserKind::is_phaser_keyword(name)
                    || self.body_routines.contains(name)
                        && !self.declared.contains(name)
                        && !self.all_terms.contains(name)
            })
            .collect();
        let mut keep = kept.iter();
        self.calls.retain(|_| keep.next().copied().unwrap_or(true));
        let mut keep = kept.iter();
        self.call_frames.retain(|_| keep.next().copied().unwrap_or(true));
    }
}
