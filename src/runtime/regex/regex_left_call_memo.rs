//! Left-call-graph memo entries that outlive a token generation change
//! (ADR-22704, slice 3).
//!
//! The left-call memos (`regex_left_call_graph`) used to drop every entry when
//! the token generation moved. Composing one more mixin of a grammar moves it,
//! so a program that builds a mixin per language recomputed the whole graph of
//! the base grammar once per mixin, although none of its rules changed.
//!
//! An entry now records the rule resolutions its answer was computed from: for
//! each `(package, rule)` whose bodies it read, the candidate list the
//! resolver returned. The resolver keeps the same list (the same `Arc`) while
//! the same definitions are found and parse the same way (#22704's cheap
//! part), so when every recorded resolution returns the same list again, the
//! answer is still right and the entry is stamped with the new generation
//! instead of being recomputed. A resolution the walk could not pin down (a
//! rule with run-time parameters, an unresolved name, a call with arguments)
//! leaves the entry without deps, and such an entry is dropped as before.
//!
//! Answers read from other entries are part of an answer's inputs, so a memo
//! hit inside a computation adds the hit entry's deps to it.

use std::cell::{Cell, RefCell};
use std::sync::{Arc, Weak};

use rustc_hash::FxHashMap as HashMap;

use super::super::*;
use super::regex_token_candidates::TokenCandidates;

/// A `(package, rule name)` node of the call graph.
pub(super) type RuleNode = (Symbol, Symbol);

/// One rule resolution an answer read: `(pkg, name)` resolved to `list`; for
/// an empty list, whether the grammar had a user method of that name.
#[derive(Clone)]
pub(super) struct BodyDep {
    node: RuleNode,
    list: Weak<TokenCandidates>,
    user_method: Option<bool>,
}

/// The resolutions an answer read, `None` when one of them cannot be checked.
pub(super) type Deps = Option<Arc<[BodyDep]>>;

/// A memo entry: the generation it was last known right for.
pub(super) struct Entry<V> {
    pub(super) generation: u64,
    pub(super) value: V,
    pub(super) deps: Deps,
}

/// Entries kept per memo before it is cleared (each is a few words; the cap
/// only bounds a program that composes grammars without end).
const MAX_ENTRIES: usize = 16 * 1024;

thread_local! {
    /// The deps being collected, innermost computation last; `None` once
    /// something unverifiable was read.
    static FRAMES: RefCell<Vec<Option<Vec<BodyDep>>>> = const { RefCell::new(Vec::new()) };
    /// `FRAMES.len()`, readable without a borrow on the memo-hit path.
    static DEPTH: Cell<usize> = const { Cell::new(0) };
}

/// Runs `compute` collecting the resolutions it reads.
// Cost: O(1) plus `compute`, plus O(d log d) to sort its d deps.
pub(super) fn collecting<R>(compute: impl FnOnce() -> R) -> (R, Deps) {
    struct Pop;
    impl Drop for Pop {
        fn drop(&mut self) {
            FRAMES.with(|f| f.borrow_mut().pop());
            DEPTH.with(|d| d.set(d.get() - 1));
        }
    }
    FRAMES.with(|f| f.borrow_mut().push(Some(Vec::new())));
    DEPTH.with(|d| d.set(d.get() + 1));
    let pop = Pop;
    let out = compute();
    // `None` when the frame was poisoned.
    let collected = FRAMES.with(|f| f.borrow_mut().last_mut().and_then(Option::take));
    drop(pop);
    let deps = collected.map(|mut d| {
        d.sort_by_key(|dep| (dep.node.0.id(), dep.node.1.id()));
        d.dedup_by(|a, b| a.node == b.node && Weak::ptr_eq(&a.list, &b.list));
        Arc::from(d)
    });
    (out, deps)
}

/// Adds `deps` (an entry's, or a finished computation's) to the innermost
/// computation.
// Cost: O(1) with no computation running, else O(d).
pub(super) fn absorb(deps: &Deps) {
    if DEPTH.with(Cell::get) == 0 {
        return;
    }
    FRAMES.with(|f| {
        if let Some(top) = f.borrow_mut().last_mut() {
            match (top.as_mut(), deps) {
                (Some(top), Some(deps)) => top.extend(deps.iter().cloned()),
                (Some(_), None) => *top = None,
                (None, _) => {}
            }
        }
    });
}

/// Records that the innermost computation read `node`'s bodies from `list`.
// Cost: O(1).
pub(super) fn record(node: RuleNode, list: &Arc<TokenCandidates>, user_method: Option<bool>) {
    if DEPTH.with(Cell::get) == 0 {
        return;
    }
    FRAMES.with(|f| {
        if let Some(Some(top)) = f.borrow_mut().last_mut() {
            top.push(BodyDep {
                node,
                list: Arc::downgrade(list),
                user_method,
            });
        }
    });
}

/// Marks the innermost computation as reading something unverifiable.
// Cost: O(1).
pub(super) fn poison() {
    absorb(&None);
}

/// Stores `value` for `node` at `generation`.
// Cost: O(1) expected; O(n) when the memo is cleared at its cap.
pub(super) fn store<V>(memo: &mut HashMap<RuleNode, Entry<V>>, node: RuleNode, generation: u64, value: V, deps: Deps) {
    if memo.len() >= MAX_ENTRIES {
        memo.clear();
    }
    memo.insert(
        node,
        Entry {
            generation,
            value,
            deps,
        },
    );
}

/// A memo of the left-call graph.
pub(super) type Memo<V> = RefCell<HashMap<RuleNode, Entry<V>>>;

impl Interpreter {
    /// The answer memoized for `node`, if it is right at `generation`: an
    /// entry of an older generation whose deps still hold is restamped. The
    /// second field says whether it was (debug builds recheck those).
    // Cost: O(1) expected for an entry of this generation; O(d) resolutions
    // to restamp one with d deps.
    pub(super) fn left_memo_get<V: Clone>(
        &mut self,
        memo: &'static std::thread::LocalKey<Memo<V>>,
        node: RuleNode,
        generation: u64,
    ) -> Option<(V, bool)> {
        let collecting = DEPTH.with(Cell::get) != 0;
        let (entry_gen, value, deps) = memo.with(|m| {
            let m = m.borrow();
            let e = m.get(&node)?;
            if e.generation == generation && !collecting {
                return Some((generation, e.value.clone(), None));
            }
            Some((e.generation, e.value.clone(), e.deps.clone()))
        })?;
        let restamped = entry_gen != generation;
        if restamped {
            if !deps.as_deref().is_some_and(|d| self.left_deps_hold(d)) {
                return None;
            }
            memo.with(|m| {
                if let Some(e) = m.borrow_mut().get_mut(&node) {
                    e.generation = generation;
                }
            });
        }
        if collecting {
            absorb(&deps);
        }
        Some((value, restamped))
    }

    /// Whether every resolution in `deps` still returns the list it returned.
    // Cost: O(d) resolutions, each memoized by the resolver.
    pub(super) fn left_deps_hold(&mut self, deps: &[BodyDep]) -> bool {
        if !super::regex_ltm_nfa_share::share_enabled() {
            return false;
        }
        deps.iter().all(|dep| {
            let Some(old) = dep.list.upgrade() else {
                return false;
            };
            let (pkg, name) = dep.node;
            let Some(now) = self.resolve_parsed_token_candidates_in_pkg(name.as_str(), name, pkg) else {
                return false;
            };
            Arc::ptr_eq(&old, &now)
                && dep.user_method.is_none_or(|had| {
                    self.grammar_has_user_method_sym(pkg.as_str(), name) == had
                })
        })
    }
}
