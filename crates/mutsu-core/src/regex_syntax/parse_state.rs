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
    /// What was declared in the parses in flight, in order, for a parse memo:
    /// `(name, is it a :my one)` (see [`declared_since`]).
    static ENCLOSING_REGEX_DECLS: RefCell<Vec<DeclaredName>> = const { RefCell::new(Vec::new()) };
    /// How many parses (see [`EnclosingRegexVarsGuard`]) are in flight.
    static REGEX_PARSE_DEPTH: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// A name a pattern declares, and whether an in-regex `:my` declares it (see
/// [`ENCLOSING_REGEX_MY_VARS`]).
pub type DeclaredName = (String, bool);

/// How many names the parses in flight have declared.
// Cost: O(1).
pub fn declared_mark() -> usize {
    ENCLOSING_REGEX_DECLS.with(|s| s.borrow().len())
}

/// The names declared since `mark`: what a memoized sub-pattern has to
/// declare again when it is not parsed anew ([`redeclare`]).
// Cost: O(k), k = those names; O(1) when there are none.
pub fn declared_since(mark: usize) -> Box<[DeclaredName]> {
    ENCLOSING_REGEX_DECLS.with(|s| s.borrow().get(mark..).unwrap_or_default().into())
}

/// Declare the names of a memoized sub-pattern to what follows it.
// Cost: O(k), k = the names.
pub fn redeclare(names: &[DeclaredName]) {
    for (name, is_my) in names {
        if *is_my {
            declare_enclosing_regex_my_var(name);
        } else {
            declare_enclosing_regex_var(name);
        }
    }
}

/// Does `test` hold for a name the pattern(s) being parsed declare (a scalar
/// without its sigil, an array with it)?
// Cost: O(d) calls of `test`, d = the declared names.
pub fn any_enclosing_regex_var(test: impl FnMut(&String) -> bool) -> bool {
    ENCLOSING_REGEX_VARS.with(|s| s.borrow().iter().any(test))
}

/// One parse of a pattern or of a sub-pattern. A declaration in a sub-pattern (a
/// group, a branch, a lookaround body) is one of the whole pattern: what follows
/// the group sees it, as rakudo's `:my` declares in the rule and not in the
/// group. So only the outermost parse restores the names on its way out.
pub struct EnclosingRegexVarsGuard(());

impl EnclosingRegexVarsGuard {
    /// Enter a parse.
    // Cost: O(1).
    pub fn enter() -> Self {
        REGEX_PARSE_DEPTH.with(|depth| depth.set(depth.get() + 1));
        Self(())
    }
}

impl Drop for EnclosingRegexVarsGuard {
    // Cost: O(1) amortized: each declared name is dropped once.
    fn drop(&mut self) {
        let left = REGEX_PARSE_DEPTH.with(|depth| {
            depth.set(depth.get() - 1);
            depth.get()
        });
        if left == 0 {
            ENCLOSING_REGEX_VARS.with(|s| s.borrow_mut().clear());
            ENCLOSING_REGEX_MY_VARS.with(|s| s.borrow_mut().clear());
            ENCLOSING_REGEX_MULTIS.with(|s| s.borrow_mut().clear());
            ENCLOSING_REGEX_DECLS.with(|s| s.borrow_mut().clear());
        }
    }
}

/// The parse of a regex of its own in the middle of another pattern's (a value
/// it interpolates): what it declares is not that pattern's. Holds the names
/// set aside; with no parse in flight there are none.
pub struct OwnRegexVarsGuard(Option<Box<EnclosingNames>>);

struct EnclosingNames {
    vars: std::collections::HashSet<String>,
    my_vars: std::collections::HashSet<String>,
    multis: Vec<String>,
    decls: Vec<DeclaredName>,
    depth: usize,
}

impl OwnRegexVarsGuard {
    /// Set the names of the pattern being parsed aside.
    // Cost: O(1).
    pub fn enter() -> Self {
        if REGEX_PARSE_DEPTH.with(|depth| depth.get()) == 0 {
            return Self(None);
        }
        Self(Some(Box::new(EnclosingNames {
            vars: ENCLOSING_REGEX_VARS.with(|s| s.take()),
            my_vars: ENCLOSING_REGEX_MY_VARS.with(|s| s.take()),
            multis: ENCLOSING_REGEX_MULTIS.with(|s| s.take()),
            decls: ENCLOSING_REGEX_DECLS.with(|s| s.take()),
            depth: REGEX_PARSE_DEPTH.with(|depth| depth.replace(0)),
        })))
    }
}

impl Drop for OwnRegexVarsGuard {
    // Cost: O(1).
    fn drop(&mut self) {
        let Some(names) = self.0.take() else { return };
        let names = *names;
        ENCLOSING_REGEX_VARS.with(|s| s.replace(names.vars));
        ENCLOSING_REGEX_MY_VARS.with(|s| s.replace(names.my_vars));
        ENCLOSING_REGEX_MULTIS.with(|s| s.replace(names.multis));
        ENCLOSING_REGEX_DECLS.with(|s| s.replace(names.decls));
        REGEX_PARSE_DEPTH.with(|depth| depth.set(names.depth));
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
    declare(name, false);
}

fn declare(name: &str, is_my: bool) {
    ENCLOSING_REGEX_DECLS.with(|s| s.borrow_mut().push((name.to_string(), is_my)));
    ENCLOSING_REGEX_VARS.with(|s| {
        s.borrow_mut().insert(name.to_string());
    });
}

/// Publish a scalar an in-regex `:my`/`:let` declares (see
/// [`ENCLOSING_REGEX_MY_VARS`]).
pub fn declare_enclosing_regex_my_var(name: &str) {
    declare(name, true);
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
    // Neither is the text of this pattern alone.
    super::parse::regex_parser::RegexParser::note_regex_parse_ambient_read();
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
