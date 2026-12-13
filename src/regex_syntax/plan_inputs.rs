//! [`PlanInputs`]: the runtime questions a static regex parse asked, with the
//! answers it got (ADR-17640 §2.1).
//!
//! A rule body's plan is a function of its text, its flags and the answers to
//! a small set of questions about the package it is parsed in: does the
//! grammar define a token of this name, does it override the built-in class of
//! this name, what are the candidate bodies a `<+name>` class folds in. The
//! structural parser asks every one of them through a recorded `RegexParser`
//! method, which reports the
//! question and its answer to the recorder here. A plan may be reused under
//! another package, or in another process, only when asking each recorded
//! question again there gives the same answer (`PlanInputs::still_holds`, in
//! the runtime). This is dependency tracking rather than a hand-kept key: a
//! rule added by a subclass, an `augment` or a mixin changes an answer and
//! rejects the plan, and a change that alters no answer cannot alter the parse.
//!
//! The package itself is not a question, only what the parse asked about it.
//!
//! A parse that reads anything else -- a variable's value, the enclosing
//! pattern's source, any host method outside the recorded ones -- is marked
//! [`PlanInputs::uncacheable`]. Uncacheable is always a correct answer.
//!
//! Recording is scoped like the ambient-read flag it sits next to
//! (`PARSE_CONSULTED_AMBIENT_STATE`): a nested parse records into a fresh log,
//! and its log is merged into the enclosing parse's when it finishes, so an
//! outer plan depends on everything its sub-patterns asked. A sub-pattern
//! served from a memo merges the log stored with it instead.

use std::cell::RefCell;
use std::sync::Arc;

/// One recorded question and its answer. The package is implicit: it is the
/// package the parse ran under, and replaying asks again under whichever
/// package the plan is offered to.
#[derive(Clone, PartialEq, Eq, Debug, serde::Serialize, serde::Deserialize)]
pub(crate) enum PlanQuestion {
    /// `RegexParser::grammar_defines_token(name)`.
    DefinesToken(Box<str>, bool),
    /// `RegexParser::grammar_defines_token_or_proto(name)`.
    DefinesTokenOrProto(Box<str>, bool),
    /// `RegexParser::grammar_overrides_builtin(name)`.
    OverridesBuiltin(Box<str>, bool),
    /// The candidates a `<+name>` / `<-name>` class fold read, as a digest of
    /// their pattern texts and declaring packages (`None`: no candidates, or
    /// no package to resolve them in).
    TokenClassFold(Box<str>, Option<u64>),
}

/// The questions one parse asked, in first-asked order, without repeats.
#[derive(Clone, Default, Debug, serde::Serialize, serde::Deserialize)]
pub(crate) struct PlanInputs {
    pub(crate) questions: Vec<PlanQuestion>,
    /// The parse read state no recorded question covers.
    pub(crate) uncacheable: bool,
}

impl PlanInputs {
    /// Add `q` unless it was already asked.
    // Cost: O(q), q = questions recorded so far (a rule body asks a handful).
    fn push(&mut self, q: PlanQuestion) {
        if !self.questions.contains(&q) {
            self.questions.push(q);
        }
    }

    /// Fold a nested parse's log into this one.
    // Cost: O(q * r), q and r = the two logs' lengths.
    fn absorb(&mut self, inner: &PlanInputs) {
        self.uncacheable |= inner.uncacheable;
        for q in &inner.questions {
            self.push(q.clone());
        }
    }
}

thread_local! {
    /// The log of the parse in progress on this thread, if one is recording.
    static RECORDER: RefCell<Option<PlanInputs>> = const { RefCell::new(None) };
}

/// Report a recorded question and its answer to the parse in progress.
// Cost: O(q), as `PlanInputs::push`; O(1) when nothing is recording.
pub(crate) fn record(q: PlanQuestion) {
    RECORDER.with(|r| {
        if let Some(log) = r.borrow_mut().as_mut() {
            log.push(q);
        }
    });
}

/// Report that the parse in progress read state no recorded question covers.
// Cost: O(1).
pub(crate) fn mark_uncacheable() {
    RECORDER.with(|r| {
        if let Some(log) = r.borrow_mut().as_mut() {
            log.uncacheable = true;
        }
    });
}

/// Merge the log stored with a memoized sub-pattern into the parse in
/// progress; `None` (a plan nobody recorded) makes it uncacheable.
// Cost: O(q * r), as `PlanInputs::absorb`; O(1) when nothing is recording.
pub(crate) fn merge(inputs: Option<&PlanInputs>) {
    RECORDER.with(|r| {
        if let Some(log) = r.borrow_mut().as_mut() {
            match inputs {
                Some(inner) => log.absorb(inner),
                None => log.uncacheable = true,
            }
        }
    });
}

/// One parse's recording window. [`RecordScope::enter`] starts a fresh log and
/// [`RecordScope::finish`] returns it, restoring the enclosing log with this
/// one merged in. Dropped without `finish` (a panic), it still restores the
/// enclosing log.
pub(crate) struct RecordScope {
    outer: Option<Option<PlanInputs>>,
}

impl RecordScope {
    // Cost: O(1).
    pub(crate) fn enter() -> Self {
        let outer = RECORDER.with(|r| r.borrow_mut().replace(PlanInputs::default()));
        Self { outer: Some(outer) }
    }

    /// This parse's log, also merged into the enclosing parse's.
    // Cost: O(q * r), as `PlanInputs::absorb`.
    pub(crate) fn finish(mut self) -> Arc<PlanInputs> {
        let mut outer = self.outer.take().flatten();
        let mine = RECORDER.with(|r| r.borrow_mut().take()).unwrap_or_default();
        if let Some(log) = outer.as_mut() {
            log.absorb(&mine);
        }
        RECORDER.with(|r| *r.borrow_mut() = outer);
        Arc::new(mine)
    }
}

impl Drop for RecordScope {
    fn drop(&mut self) {
        if let Some(outer) = self.outer.take() {
            RECORDER.with(|r| *r.borrow_mut() = outer);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn defines(name: &str, answer: bool) -> PlanQuestion {
        PlanQuestion::DefinesToken(name.into(), answer)
    }

    #[test]
    fn nothing_is_recorded_outside_a_scope() {
        record(defines("ws", true));
        let scope = RecordScope::enter();
        assert!(scope.finish().questions.is_empty());
    }

    #[test]
    fn a_nested_log_is_merged_into_the_outer_one() {
        let outer = RecordScope::enter();
        record(defines("a", true));
        let inner = RecordScope::enter();
        record(defines("b", false));
        record(defines("a", true));
        let inner_log = inner.finish();
        assert_eq!(
            inner_log.questions,
            vec![defines("b", false), defines("a", true)]
        );
        mark_uncacheable();
        let outer_log = outer.finish();
        assert_eq!(
            outer_log.questions,
            vec![defines("a", true), defines("b", false)]
        );
        assert!(outer_log.uncacheable);
        assert!(!inner_log.uncacheable);
    }

    #[test]
    fn a_memo_hit_merges_its_stored_log() {
        let stored = PlanInputs {
            questions: vec![defines("x", true)],
            uncacheable: false,
        };
        let scope = RecordScope::enter();
        merge(Some(&stored));
        let log = scope.finish();
        assert_eq!(log.questions, vec![defines("x", true)]);
        assert!(!log.uncacheable);

        let scope = RecordScope::enter();
        merge(None);
        assert!(scope.finish().uncacheable);
    }

    #[test]
    fn a_dropped_scope_restores_the_outer_log() {
        let outer = RecordScope::enter();
        record(defines("a", true));
        drop(RecordScope::enter());
        record(defines("b", true));
        assert_eq!(
            outer.finish().questions,
            vec![defines("a", true), defines("b", true)]
        );
    }
}
