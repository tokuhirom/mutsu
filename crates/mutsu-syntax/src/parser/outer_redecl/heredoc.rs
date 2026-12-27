//! The heredoc body name checks of rakudo 2026.11 (#19284).
//!
//! A heredoc body is written below the line its heredoc starts on, but its
//! code runs where the heredoc starts, so its names bind in the scopes there.
//! A name in the body must therefore mean the same declaration in both
//! places. When it does not, rakudo refuses the body at compile time:
//!
//! - `X::Syntax::Heredoc::HiddenName`: the name is declared only in a block
//!   that closes on the heredoc's line, before the body;
//! - `X::Syntax::Heredoc::AmbiguousName`: the name means one declaration where
//!   the heredoc starts and another where its body is written. That happens
//!   when the closed block's name has an outer namesake, when a declaration
//!   later on the heredoc's line introduces it, or when a scope opened later
//!   on that line declares it after the body.
//!
//! The walk records each heredoc where it starts (a snapshot of the scopes
//! and what they declare so far), and compares that with the scopes where
//! the body is written. The parser counts the enclosing blocks that close on
//! the heredoc's line; the walk is where the body is written once it reaches
//! a statement on a later line, is about to close a further enclosing scope,
//! or ends the unit.

use super::heredoc_names::{BodyNames, BodyPlaceholder, Known, NameUse};
use super::{Ctx, Scope, ScopeDiagnostic, ScopeKind};
use crate::ast::Expr;
use std::collections::HashMap;

/// The names of one body that a scope declares.
type Declares = HashMap<String, Known>;

/// A heredoc whose body has not been reached yet.
pub(super) struct PendingHeredoc {
    /// The line the walk was on where the heredoc starts.
    line: i64,
    /// The body's text, to place a name's line.
    content: String,
    /// How many of the scopes where the heredoc starts close on its line,
    /// before the body.
    closes: usize,
    /// The names the body uses.
    uses: Vec<NameUse>,
    /// The placeholders in it that are the enclosing block's.
    placeholders: Vec<BodyPlaceholder>,
    /// The innermost block or routine where the heredoc starts.
    block: Option<u64>,
    /// Whether the routine it is in is a method, which has a `%_` anyway.
    in_method: bool,
    /// The scopes where the heredoc starts, outermost first: each one's id
    /// and which of the body's names it had declared by then.
    start: Vec<(u64, Declares)>,
    /// What each of those scopes had declared when it closed, for the ones
    /// that closed before the body.
    closed: HashMap<u64, Declares>,
}

/// A name a body used that a scope opened later on its line must not declare
/// after the body.
pub(super) struct Watch {
    scope: u64,
    key: String,
    line: i64,
}

impl Ctx {
    /// Records a heredoc where it starts; `body` is its code if the parser
    /// has read it.
    // Cost: O(c + k·d), c = length of the body, k = names it uses, d = scope
    // depth.
    pub(super) fn start_heredoc(&mut self, content: &str, closes: u32, body: Option<&Expr>) {
        let mut names = BodyNames::default();
        match body {
            Some(body) => names.read(body),
            // A body the `qq` grammar rejects is reported where it compiles.
            None => names.read_text(content),
        }
        let (uses, placeholders) = names.finish();
        if uses.is_empty() && placeholders.is_empty() {
            return;
        }
        let start = self
            .scopes
            .iter()
            .map(|s| (s.id, declares(s, &uses)))
            .collect();
        let block = self
            .scopes
            .iter()
            .rev()
            .find(|s| !matches!(s.kind, ScopeKind::Header | ScopeKind::Transparent))
            .map(|s| s.id);
        let mut kinds = self.scopes.iter().rev().map(|s| s.kind);
        let in_method = kinds.find(|k| matches!(k, ScopeKind::Sub | ScopeKind::Method))
            == Some(ScopeKind::Method);
        self.heredocs.push(PendingHeredoc {
            line: self.line,
            content: content.to_string(),
            closes: closes as usize,
            uses,
            placeholders,
            block,
            in_method,
            start,
            closed: HashMap::new(),
        });
    }

    /// The walk reached line `line`: a heredoc that started on an earlier
    /// line has its body written here.
    // Cost: O(h·k·d), h = pending heredocs, k = names per body, d = scope depth.
    pub(super) fn reach_line(&mut self, line: i64) {
        if self.heredocs.iter().all(|h| h.line >= line) {
            return;
        }
        let (due, rest): (Vec<_>, Vec<_>) = std::mem::take(&mut self.heredocs)
            .into_iter()
            .partition(|h| h.line < line);
        self.heredocs = rest;
        for heredoc in due {
            self.check_heredoc(&heredoc);
        }
    }

    /// The unit ended: every heredoc still pending has its body here, and
    /// every watched scope is closed.
    // Cost: as [`Self::reach_line`].
    pub(super) fn finish_heredocs(&mut self) {
        self.reach_line(i64::MAX);
        let ids: Vec<u64> = self.scopes.iter().map(|s| s.id).collect();
        for id in ids.into_iter().rev() {
            self.close_scope(id);
        }
    }

    /// The scope `id` closes with what it declared: a heredoc awaiting its
    /// body keeps that for the comparison, and a watch on it fires if it
    /// declared the watched name.
    // Cost: O(h + w), h = pending heredocs, w = watches.
    pub(super) fn close_scope(&mut self, id: u64) {
        // A start scope outside the ones that close on the heredoc's line
        // closes after the body: the body is written before it.
        let (due, rest): (Vec<_>, Vec<_>) = std::mem::take(&mut self.heredocs)
            .into_iter()
            .partition(|h| {
                h.start
                    .iter()
                    .position(|(sid, _)| *sid == id)
                    .is_some_and(|at| at + h.closes < h.start.len())
            });
        self.heredocs = rest;
        for heredoc in due {
            self.check_heredoc(&heredoc);
        }
        let Some(scope) = self.scopes.iter().find(|s| s.id == id) else {
            return;
        };
        for heredoc in &mut self.heredocs {
            if heredoc.start.iter().any(|(sid, _)| *sid == id) {
                let declared = declares(scope, &heredoc.uses);
                heredoc.closed.insert(id, declared);
            }
        }
        let fired = self
            .watches
            .iter()
            .find(|w| w.scope == id && knows(scope, &w.key).is_some())
            // Rakudo reports it at the later declaration.
            .map(|w| {
                (
                    w.key.clone(),
                    scope.decl_lines.get(&w.key).copied().unwrap_or(w.line),
                )
            });
        self.watches.retain(|w| w.scope != id);
        if let Some((key, line)) = fired
            && self.found.is_none()
        {
            self.found = Some(ScopeDiagnostic::HeredocAmbiguousName(key, line));
        }
    }

    /// Compares where `heredoc` starts with where its body is written.
    // Cost: O(k·d), k = names of the body, d = scope depth.
    fn check_heredoc(&mut self, heredoc: &PendingHeredoc) {
        self.check_body_placeholders(heredoc);
        for name in &heredoc.uses {
            if self.found.is_some() {
                return;
            }
            let line = heredoc.line + 1 + body_line_of(&heredoc.content, &name.shown);
            let key = self.meant_key(heredoc, name);
            match self.heredoc_refusal(heredoc, key) {
                Refusal::None => {}
                Refusal::Hidden => {
                    let diagnostic = ScopeDiagnostic::HeredocHiddenName;
                    self.found = Some(diagnostic(name.shown.clone(), line));
                }
                Refusal::Ambiguous => {
                    let diagnostic = ScopeDiagnostic::HeredocAmbiguousName;
                    self.found = Some(diagnostic(name.shown.clone(), line));
                }
                Refusal::Watch(scopes) => {
                    for scope in scopes {
                        self.watches.push(Watch {
                            scope,
                            key: key.to_string(),
                            line,
                        });
                    }
                }
            }
        }
    }

    /// A placeholder is a parameter of the block it is written in, and a body
    /// written after its block is in none.
    // Cost: O(p·d), p = placeholders of the body, d = scope depth.
    fn check_body_placeholders(&mut self, heredoc: &PendingHeredoc) {
        let Some(block) = heredoc.block.filter(|_| heredoc.closes > 0) else {
            return;
        };
        if self.found.is_some() || self.scopes.iter().any(|s| s.id == block) {
            return;
        }
        let implied = |name: &str| {
            heredoc.in_method && name == "%_"
                || heredoc.start.iter().any(|(_, d)| d.contains_key(name))
        };
        if let Some(refused) = heredoc.placeholders.iter().find(|p| !implied(&p.name)) {
            let line = heredoc.line + 1 + body_line_of(&heredoc.content, &refused.name);
            self.found = Some(ScopeDiagnostic::HeredocPlaceholder(
                refused.name.clone(),
                refused.nested,
                line,
            ));
        }
    }

    /// The key `name` stands for: a bare word is a type or a term if one is
    /// declared, and calls a routine otherwise.
    // Cost: O(d), d = scope depth.
    fn meant_key<'a>(&self, heredoc: &PendingHeredoc, name: &'a NameUse) -> &'a str {
        let Some(routine) = &name.routine else {
            return &name.key;
        };
        let declared = heredoc
            .start
            .iter()
            .map(|(_, declared)| declared)
            .chain(heredoc.closed.values())
            .any(|declared| declared.contains_key(&name.key))
            || self.scopes.iter().any(|s| knows(s, &name.key).is_some())
            || crate::ast::core_named_type::is_core_type_name(&name.key);
        if declared { &name.key } else { routine }
    }

    /// Why the body may not use `key`, as rakudo's `IMPL-HEREDOC-LOOKUP`
    /// decides it.
    // Cost: O(d), d = scope depth.
    fn heredoc_refusal(&self, heredoc: &PendingHeredoc, key: &str) -> Refusal {
        let start = &heredoc.start;
        // Where the heredoc starts: the innermost scope that declared `key`
        // by then. A scope inside it that declares `key` later, before the
        // body, makes the body text mean that later declaration. A routine is
        // visible in all of its scope, so a later one is what code there calls.
        let routine = key.starts_with('&');
        let mut later = false;
        let mut found_at = None;
        for (at, (id, declared_then)) in start.iter().enumerate().rev() {
            if let Some(known) = declared_then.get(key) {
                found_at = Some((at, *known));
                break;
            }
            let declared_now = match self.scopes.iter().find(|s| s.id == *id) {
                Some(scope) => knows(scope, key),
                None => heredoc.closed.get(id).and_then(|d| d.get(key).copied()),
            };
            match declared_now {
                Some(known) if routine => {
                    found_at = Some((at, known));
                    break;
                }
                Some(_) => later = true,
                None => {}
            }
        }
        let declaring = found_at.map(|(at, _)| start[at].0);
        // The setting is a scope around the unit's.
        let in_setting = match key.strip_prefix('&') {
            Some(routine) => crate::core_routine_names::is_core_routine(routine),
            None => crate::ast::core_named_type::is_core_type_name(key),
        };
        if later {
            // With nothing found where the heredoc starts, the name is just
            // undeclared there, which the compiler reports.
            return if declaring.is_some() || in_setting {
                Refusal::Ambiguous
            } else {
                Refusal::None
            };
        }
        // Where the body is written: the innermost open scope declaring `key`.
        let written_at = self.scopes.iter().rposition(|s| knows(s, key).is_some());
        let written = written_at.map(|i| self.scopes[i].id);
        match (declaring, written) {
            (declaring, written) if declaring == written => {
                if written.is_none() && key.starts_with(['$', '@', '%']) {
                    return Refusal::None;
                }
                // The same declaration. A scope opened later on the line that
                // the body is written in must not declare it after the body.
                let inside = written_at.map_or(0, |i| i + 1);
                let opened_later: Vec<u64> = self.scopes[inside..]
                    .iter()
                    .map(|s| s.id)
                    .filter(|id| !start.iter().any(|(sid, _)| sid == id))
                    .collect();
                if opened_later.is_empty() {
                    Refusal::None
                } else {
                    Refusal::Watch(opened_later)
                }
            }
            (Some(_), Some(_)) => Refusal::Ambiguous,
            (Some(_), None) if in_setting => Refusal::Ambiguous,
            // The package the block declared it into has it still.
            (Some(_), None) if matches!(found_at, Some((_, Known::ThroughPackage))) => {
                Refusal::None
            }
            (Some(_), None) => Refusal::Hidden,
            (None, _) if in_setting => Refusal::Ambiguous,
            // Undeclared where the heredoc starts: the compiler reports it.
            (None, _) => Refusal::None,
        }
    }
}

/// Which of `uses` the scope declares.
// Cost: O(k), k = the names.
fn declares(scope: &Scope, uses: &[NameUse]) -> Declares {
    uses.iter()
        .flat_map(NameUse::keys)
        .filter_map(|key| Some((key.to_string(), knows(scope, key)?)))
        .collect()
}

/// How the scope declares `key`.
// Cost: O(1).
fn knows(scope: &Scope, key: &str) -> Option<Known> {
    let variable = scope.declared.contains(key).then_some(Known::Lexical);
    variable.or_else(|| scope.names.get(key).copied())
}

enum Refusal {
    None,
    Hidden,
    Ambiguous,
    /// The same declaration in both places, but these scopes, opened later on
    /// the heredoc's line, must not declare the name after the body.
    Watch(Vec<u64>),
}

/// The 0-based line of the body that first mentions `key`.
// Cost: O(c), c = length of the body.
fn body_line_of(content: &str, key: &str) -> i64 {
    content
        .find(key)
        .map_or(0, |at| content[..at].matches('\n').count() as i64)
}
