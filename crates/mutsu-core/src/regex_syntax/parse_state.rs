//! Parse-time state the structural regex parser shares with the matcher:
//! the "a capture reader was lowered" flag, the `:my` / `:let` names an
//! enclosing pattern declared, and the closure scope of a `Regex` value being
//! re-resolved. Moved below the runtime with the parser (#20250);
//! `runtime::regex::regex_helpers` re-exports all of it.

use crate::value::{Value, ValueMap};
use std::cell::RefCell;
use std::sync::Arc;

/// Set the first time the regex parser lowers an atom that READS the enclosing
/// captures — a `$0` / `$<name>` backreference, or a code atom (`{ … }`,
/// `<?{ … }>`, `:my …;`), whose body sees `$/` and `$0…`. Until then, none of
/// the outer-capture seeding below can matter, so the whole mechanism
/// (including the per-atom sub-pattern scan) is skipped with a single relaxed
/// load. Process-global rather than thread-local on purpose: a grammar is often
/// parsed on one thread and matched on another.
pub static REGEX_CAPTURE_READER_LOWERED: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// Called by the regex parser when it emits a backreference atom.
pub fn note_regex_backref_lowered() {
    REGEX_CAPTURE_READER_LOWERED.store(true, std::sync::atomic::Ordering::Relaxed);
}

/// Called by the regex parser when it emits a code atom.
pub fn note_regex_code_lowered() {
    REGEX_CAPTURE_READER_LOWERED.store(true, std::sync::atomic::Ordering::Relaxed);
}

thread_local! {
    /// Scalar names an enclosing `:my`/`:let` declared in the regex parse(s)
    /// currently in flight. A sub-pattern — a group, an alternative, a
    /// lookaround body — is parsed by a *nested* `parse_regex_uncached` call
    /// that would otherwise not know about them, and would both pre-substitute
    /// the outer-scope `$v` and fail to lower the bare `$v` to a match-time
    /// `VarInterp` atom (YAMLish's `block-string` matches its measured indent
    /// inside a quantified group: `[ $indent $new-indent … ]+ % <.line-break>`).
    static ENCLOSING_REGEX_VARS: RefCell<std::collections::HashSet<String>> =
        RefCell::new(std::collections::HashSet::new());
    /// The subset of [`ENCLOSING_REGEX_VARS`] an in-regex `:my`/`:let`
    /// declared: their values live in the match's `regex_vars`, not in the
    /// env a rule's parameters and a pattern's hoisted scalars are bound in.
    static ENCLOSING_REGEX_MY_VARS: RefCell<std::collections::HashSet<String>> =
        RefCell::new(std::collections::HashSet::new());
    /// The `:my multi …` and `:my proto …` clauses of the regex parse(s) in
    /// flight, in order, for [`with_multi_candidates`].
    static ENCLOSING_REGEX_MULTIS: RefCell<Vec<String>> = const { RefCell::new(Vec::new()) };
}

/// Restores [`ENCLOSING_REGEX_VARS`] to its entry state, so a sub-pattern's own
/// declarations do not leak back out to the pattern that contains it.
pub struct EnclosingRegexVarsGuard(
    std::collections::HashSet<String>,
    std::collections::HashSet<String>,
    usize,
);

impl EnclosingRegexVarsGuard {
    /// Snapshot the enclosing declarations; the returned set is what a nested
    /// parse should start its own `declared_regex_vars` from.
    pub fn enter() -> (Self, std::collections::HashSet<String>) {
        let snapshot = ENCLOSING_REGEX_VARS.with(|s| s.borrow().clone());
        let my_snapshot = ENCLOSING_REGEX_MY_VARS.with(|s| s.borrow().clone());
        let multis = ENCLOSING_REGEX_MULTIS.with(|s| s.borrow().len());
        (Self(snapshot.clone(), my_snapshot, multis), snapshot)
    }
}

impl Drop for EnclosingRegexVarsGuard {
    fn drop(&mut self) {
        ENCLOSING_REGEX_VARS.with(|s| *s.borrow_mut() = std::mem::take(&mut self.0));
        ENCLOSING_REGEX_MY_VARS.with(|s| *s.borrow_mut() = std::mem::take(&mut self.1));
        ENCLOSING_REGEX_MULTIS.with(|s| s.borrow_mut().truncate(self.2));
    }
}

/// Is this env key a dynamic variable (`$*x` is stored as `*x`; `@*a` / `%*h`
/// keep their sigil)? Such a name declared by an in-regex `:my` belongs to the
/// per-rule dynvar machinery, not to the regex-lexical snapshot/restore.
pub fn is_dynamic_regex_var_key(key: &str) -> bool {
    key.starts_with('*') || key.starts_with("@*") || key.starts_with("%*")
}

/// Publish a `:my`/`:let` scalar name to the sub-pattern parses that follow it.
pub fn declare_enclosing_regex_var(name: &str) {
    ENCLOSING_REGEX_VARS.with(|s| {
        s.borrow_mut().insert(name.to_string());
    });
}

/// Publish a scalar an in-regex `:my`/`:let` declares (see
/// [`ENCLOSING_REGEX_MY_VARS`]).
pub fn declare_enclosing_regex_my_var(name: &str) {
    declare_enclosing_regex_var(name);
    ENCLOSING_REGEX_MY_VARS.with(|s| {
        s.borrow_mut().insert(name.to_string());
    });
}

/// The code a `:my` clause runs. A `multi` or `proto` runs together with the
/// ones the pattern declared before it: a candidate is only callable through
/// a dispatcher that knows them all, and nothing keeps them registered between
/// two clauses.
// Cost: O(m), m = length of the pattern's `multi` and `proto` clauses.
pub fn with_multi_candidates(clause: String) -> String {
    let is_multi = clause
        .split_whitespace()
        .nth(1)
        .is_some_and(|word| matches!(word, "multi" | "proto"));
    if !is_multi {
        return clause;
    }
    ENCLOSING_REGEX_MULTIS.with(|s| {
        let mut multis = s.borrow_mut();
        multis.push(clause);
        multis.join(";\n")
    })
}

/// Is `name` a scalar an in-regex `:my`/`:let` of a pattern still being
/// parsed declared, whose value lives in the match's `regex_vars`?
pub fn is_enclosing_regex_my_var(name: &str) -> bool {
    ENCLOSING_REGEX_MY_VARS.with(|s| s.borrow().contains(name))
}

/// Was `name` declared by a `:my`/`:let` in an enclosing pattern still being
/// parsed? Such a name must not be pre-substituted from the outer env.
pub fn is_enclosing_regex_var(name: &str) -> bool {
    ENCLOSING_REGEX_VARS.with(|s| s.borrow().contains(name))
}

thread_local! {
    /// The defining scope of a `<$re>`-interpolated `Regex` closure, active
    /// while `self`/`self.env` is re-parsing/re-interpolating THAT regex's
    /// OWN pattern text (issue #8951). `<$re>` resolves `$re`'s pattern
    /// STRING and splices it into the outer pattern at the outer match site
    /// — a site that has no reason to carry the inner regex's own captured
    /// lexicals (e.g. a `token`/regex literal's `@(%hash.keys)` needs
    /// `%hash` from where the literal was written, not from wherever it is
    /// later interpolated). The `&self` interpolation pre-pass consults it
    /// while resolving `$re`'s text (an embedded `$(...)`/`@(...)` is left
    /// for match time, where `CaptureIsolatedGroupScoped` installs the same
    /// scope); it overlays reads without
    /// mutating the live interpreter. `None` on the overwhelmingly common path where
    /// no `Regex` value being interpolated is itself a closure.
    pub static REGEX_INTERP_CLOSURE_SCOPE: RefCell<Option<Arc<ValueMap>>> = const { RefCell::new(None) };
}

/// Consult [`REGEX_INTERP_CLOSURE_SCOPE`] for a name, or `None` when it is
/// inactive or has no entry for the name. `key` is the env form (`$x` ->
/// `"x"`, `@x`/`%x`/`&x` keep their sigil).
pub fn interp_closure_scope_get(key: &str) -> Option<Value> {
    REGEX_INTERP_CLOSURE_SCOPE.with(|slot| {
        slot.borrow()
            .as_ref()
            .and_then(|scope| scope.get(key))
            .cloned()
    })
}

/// RAII guard that activates [`REGEX_INTERP_CLOSURE_SCOPE`] for the duration
/// of re-resolving a `<$re>`-interpolated `Regex` closure's own pattern text,
/// restoring whatever scope (if any) was already active on drop — so a
/// closure regex interpolating ANOTHER closure regex nests correctly.
pub struct RegexInterpClosureScopeGuard {
    prev: Option<Arc<ValueMap>>,
}

impl RegexInterpClosureScopeGuard {
    pub fn activate(scope: Arc<ValueMap>) -> Self {
        let prev = REGEX_INTERP_CLOSURE_SCOPE.with(|slot| slot.borrow_mut().replace(scope));
        RegexInterpClosureScopeGuard { prev }
    }
}

impl Drop for RegexInterpClosureScopeGuard {
    fn drop(&mut self) {
        REGEX_INTERP_CLOSURE_SCOPE.with(|slot| *slot.borrow_mut() = self.prev.take());
    }
}
