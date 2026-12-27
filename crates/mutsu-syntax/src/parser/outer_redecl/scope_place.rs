//! Where a lexical scope starts in the text: the place rakudo reports a
//! redeclaration at that it finds when the scope is complete.

use super::{Ctx, ScopeKind};
use crate::ast::SrcSpan;
use crate::parser::primary::span_text::{line_between, span_text};

/// The byte offset in `text`, which ends where the first statement of a scope
/// starts, of the brace that opens the scope. `None` when there is none, as
/// after `unit class A;`.
// Cost: O(n), n = length of `text`.
fn opening_brace(text: &str) -> Option<usize> {
    let at = text.rmatch_indices('{').map(|(at, _)| at).find(|at| {
        text[at + 1..].lines().all(|line| {
            let line = line.trim_matches(|c: char| c.is_whitespace() || c == ';');
            line.is_empty() || line.starts_with('#')
        })
    })?;
    Some(at)
}

/// The byte offset in `head`, the text of a statement up to the block of a
/// routine, of the routine's name or else its signature.
// Cost: O(n), n = length of `head`.
fn routine_name(head: &str) -> Option<usize> {
    let word_after = |word: &str| {
        head.match_indices(word).find_map(|(at, _)| {
            let after = at + word.len();
            let begins =
                !head[..at].ends_with(|c: char| c.is_alphanumeric() || "_-$@%&:<".contains(c));
            let rest = head[after..].trim_start();
            (begins && rest.len() < head.len() - after).then(|| head.len() - rest.len())
        })
    };
    ["sub", "method", "submethod", "multi", "proto", "only"]
        .iter()
        .find_map(|word| word_after(word))
}

/// The byte offset in `head`, the text of a statement up to the block of a
/// pointy block, of its arrow.
// Cost: O(n), n = length of `head`.
fn arrow(head: &str) -> Option<usize> {
    let arrows = head.rmatch_indices("->").map(|(at, _)| at);
    arrows
        .into_iter()
        .find(|&at| !head[..at].ends_with('-') && !head[at..].contains(['{', '}']))
}

impl Ctx {
    /// The line and the offset at which the innermost scope starts: the name
    /// of a routine, the arrow of a pointy block, the brace of any other one,
    /// and the first text of a unit.
    // Cost: O(n), n = length of the source up to the statement of the walk.
    pub(super) fn scope_start(&self) -> (i64, Option<u32>) {
        let mut scopes = self.scopes.iter().enumerate().rev();
        let scope =
            scopes.find(|(_, s)| !matches!(s.kind, ScopeKind::Header | ScopeKind::Transparent));
        let unknown = (self.line, None);
        let text_between = |from, to| span_text(SrcSpan { from, to });
        let Some((depth, scope)) = scope else {
            return unknown;
        };
        if depth == 0
            && let Some(first) = scope.first_statement.filter(|_| scope.after_unit_package)
        {
            return (self.line_at(first), Some(first));
        }
        if depth == 0 {
            let to = if self.statement.is_some() {
                self.statement.to
            } else {
                0
            };
            let text = text_between(0, to).unwrap_or_default();
            let at = text.len() - text.trim_start().len();
            let line = 1 + text[..at].matches('\n').count() as i64;
            return (line, u32::try_from(at).ok());
        }
        let routine = matches!(scope.kind, ScopeKind::Sub | ScopeKind::Method);
        let Some((within, first)) = scope.within.zip(scope.first_statement) else {
            // The body of an anonymous routine marks no statements.
            let text = span_text(self.statement).filter(|_| routine);
            let at = text.and_then(|text| u32::try_from(routine_name(&text)?).ok());
            return at.map_or(unknown, |at| {
                let at = self.statement.from + at;
                (self.line_at(at), Some(at))
            });
        };
        let Some(text) = text_between(within, first) else {
            return unknown;
        };
        let at = match opening_brace(&text) {
            None => text.len(),
            Some(brace) => {
                let head = &text[..brace];
                let named = if routine {
                    routine_name(head)
                } else {
                    arrow(head)
                };
                named.unwrap_or(brace)
            }
        };
        let Some(at) = u32::try_from(at).ok().map(|at| within + at) else {
            return unknown;
        };
        (self.line_at(at), Some(at))
    }

    /// The line of the place `at`, in or ahead of the statement of the walk.
    // Cost: O(n), n = the text between them.
    fn line_at(&self, at: u32) -> i64 {
        match line_between(at, self.statement.from) {
            Some(ahead) => self.line - ahead,
            None => self.line_of(Some(at)),
        }
    }
}
