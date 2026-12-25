//! Full multi-candidate gathering for a function name: the list `callsame` /
//! `nextsame` / `callwith` redispatch from, and the input to the
//! value-dependency analysis behind `func_multi_resolve_cache`.

use super::dispatch_key;
use super::*;

impl Interpreter {
    /// Every multi candidate of the qualified `name`, in every arity, in
    /// specificity order: the set a qualified call ranks in one set of
    /// topological tiers, as the bare-name plan does (#12795).
    ///
    /// Candidates are registered under `Pkg::name/<arity>…` keys built from
    /// the *declared* parameter count, so a call that omits a defaulted
    /// trailing parameter, or passes more to a slurpy, reaches them only
    /// through another arity's keys. Gathering only the call's arity first
    /// let an exact-arity candidate win before a narrower one of another
    /// arity was ranked: rakudo answers `multi a(Int $x, $y?)` over
    /// `multi a(Cool $x)` for `M::a(1)`.
    // Cost: O(k + c log c), k = registry keys sharing the base name,
    // c = candidates.
    pub(super) fn qualified_multi_candidates(
        &mut self,
        name: &str,
    ) -> Vec<(String, Arc<FunctionDef>)> {
        let base_keys = self.fn_keys_for_base(name);
        self.qualified_multi_candidates_over(name, Some(&base_keys))
    }

    /// [`Self::qualified_multi_candidates`] over `keys`, a superset of the
    /// family's registry keys, or over every key when it is `None`.
    // Cost: O(k + c log c), k = keys walked, c = candidates.
    fn qualified_multi_candidates_over(
        &self,
        name: &str,
        keys: Option<&[Symbol]>,
    ) -> Vec<(String, Arc<FunctionDef>)> {
        let prefix = format!("{}/", name);
        let registry = self.types.routines();
        let mut candidates: Vec<(String, Arc<FunctionDef>)> = Vec::new();
        let mut push = |key: &Symbol, def: &Arc<FunctionDef>| {
            if key.as_str().starts_with(&prefix) {
                candidates.push((key.as_str().to_string(), def.clone()));
            }
        };
        match keys {
            Some(keys) => {
                for key in keys {
                    if let Some(def) = registry.functions.get(key) {
                        push(key, def);
                    }
                }
            }
            None => {
                for (key, def) in registry.functions.iter_materialized() {
                    push(key, def);
                }
            }
        }
        drop(registry);
        crate::runtime::wrap_tables::retain_derived_family(&mut candidates, |(_, def)| def);
        self.sort_candidates_by_specificity(&mut candidates);
        candidates
    }

    /// The candidates of a gather, one entry per declaration (an exported
    /// candidate is registered under more than one key).
    // Cost: O(c^2) fingerprint compares, c = candidates.
    fn one_per_body(gathered: Vec<(String, Arc<FunctionDef>)>) -> Vec<Arc<FunctionDef>> {
        let mut seen_fps = Vec::new();
        gathered
            .into_iter()
            .filter_map(|(_, def)| {
                let fp = def.body_fingerprint();
                (!seen_fps.contains(&fp)).then(|| {
                    seen_fps.push(fp);
                    def
                })
            })
            .collect()
    }

    /// Collect ALL multi dispatch candidates for a function name, regardless of
    /// arity or type matching.  Used to build the full candidate list for
    /// callwith(), which may re-dispatch with different arguments.
    ///
    /// Walks every registry function key. Prefer
    /// [`Self::resolve_all_multi_candidates_indexed`] wherever `&mut self` is
    /// available — this `&self` spelling exists only for the reflective
    /// `resolve_code_var` path, which cannot build the index.
    // Cost: O(c) when the base-name key index already holds `name` (the
    // steady state: a dispatcher call has resolved the name before); O(f)
    // for the first call, f = registry functions.
    pub(crate) fn resolve_all_multi_candidates(&self, name: &str) -> Vec<Arc<FunctionDef>> {
        // Read the index without filling it: this `&self` spelling cannot build
        // one, but a name resolved earlier is indexed, and the indexed gather
        // is the same answer by construction (`indexed_gather_equivalence_tests`).
        // `captured_candidates_are_live` runs it on every call of a dispatcher
        // value, where the full walk was O(registry) per call.
        let indexed = self.peek_fn_keys_for_base(name);
        // `&M::f` of an `our proto`: the family's own package names it, so
        // the value captures the candidates a qualified call ranks (#23187).
        if crate::qualified::is_qualified_str(name)
            && !self.types.qualified_name_hidden_here(name)
        {
            let own = Self::one_per_body(
                self.qualified_multi_candidates_over(name, indexed.as_deref()),
            );
            if !own.is_empty() {
                return own;
            }
        }
        match indexed {
            Some(keys) => self.multi_candidates_over(name, Some(&keys)),
            None => self.multi_candidates_over(name, None),
        }
    }

    /// Same answer as [`Self::resolve_all_multi_candidates`], gathered from the
    /// per-generation base-name key index instead of a full walk of the registry
    /// functions map.
    ///
    /// Every key the prefix filter can match (`<pkg>::<name>/<arity>…`) reduces
    /// to `name`'s own base name under `function_key_base_name`, so
    /// [`Self::fn_keys_for_base`] is a superset of the matches and the filtered
    /// result is identical — the same reduction the resolver's own candidate
    /// gathers already run on. The walk is O(registry) *per enclosing package*
    /// and `push_multi_dispatch_frame` runs it on every dispatch that sets up a
    /// `callsame`/`nextsame` chain, which is once per call for any routine
    /// reached through the OTF-cached named path: it measured 8.5% of the
    /// per-assertion cost of the vendored upstream `Test` module
    /// (listop-call-bypasses-every-compiled-call-cache, #7574).
    ///
    /// The index is also captured once per `fn_resolve_gen`, so the candidate
    /// order it feeds the specificity sort is stable within a generation rather
    /// than freshly hash-ordered per call.
    pub(crate) fn resolve_all_multi_candidates_indexed(
        &mut self,
        name: &str,
    ) -> Vec<Arc<FunctionDef>> {
        // A qualified call (`J::kind(3)`, or an imported `our proto`, which the
        // importer reaches as `KO::kind`) names its candidates' own package:
        // they are keyed `J::kind/<arity>…`, which the per-package gather
        // below (`<pkg>::J::kind/…`) never matches, so `callsame` found no
        // dispatcher (#22901). Gather them the way the qualified call ranked
        // them, one entry per candidate.
        if crate::qualified::is_qualified_str(name) {
            return Self::one_per_body(self.qualified_multi_candidates(name));
        }
        let keys = self.fn_keys_for_base(name);
        self.multi_candidates_over(name, Some(&keys))
    }

    /// [`Self::resolve_all_multi_candidates_indexed`] behind the per-generation
    /// memo (`multi_dispatch_candidates_memo`): the same list, shared, for a repeat call
    /// of the same name from the same package context under an unchanged
    /// registry.
    /// Takes the callsite name in both forms: the memo is `Symbol`-keyed, and
    /// the sole caller (`push_multi_dispatch_frame_with_winner_sym`) holds the
    /// symbol already, so re-hashing the name here once per multi dispatch was
    /// pure overhead (#7766 unit 2 item 4).
    pub(crate) fn resolve_all_multi_candidates_cached_sym(
        &mut self,
        name: &str,
        name_sym: Symbol,
    ) -> crate::runtime::MultiCandidateList {
        debug_assert_eq!(Symbol::lookup(name), Some(name_sym));
        // A scoped family's candidate list depends on the executing compunit
        // (#11004), so the units that decide it join the memo key (as they do
        // the dispatch plan's, `BareMultiPlanKey`) instead of bypassing the
        // memo: an exported multi paid the whole gather on every call.
        let units = self.module.operator_has_import_scope_sym(name_sym).then(|| {
            (
                self.current_unit,
                self.executing_unit_sym(),
                self.module.operator_import_gen,
            )
        });
        let generation = (
            self.caches.fn_resolve_gen,
            self.types.routines().proto_generation(),
        );
        if self.caches.multi_dispatch_candidates_memo_gen != generation {
            self.caches.multi_dispatch_candidates_memo.clear();
            self.caches.multi_dispatch_candidates_memo_gen = generation;
        }
        let key = (
            name_sym,
            self.current_package_sym(),
            self.routine_stack()
                .last()
                .and_then(|frame| frame.lexical_package),
            units,
        );
        if let Some(cached) = self.caches.multi_dispatch_candidates_memo.get(&key) {
            return cached.clone();
        }
        let candidates = Arc::new(self.resolve_all_multi_candidates_indexed(name));
        self.caches
            .multi_dispatch_candidates_memo
            .insert(key, candidates.clone());
        candidates
    }

    /// Shared body of the two candidate gathers above: `keys`, when given, is the
    /// candidate key set to filter; `None` means walk the whole functions map.
    fn multi_candidates_over(&self, name: &str, keys: Option<&[Symbol]>) -> Vec<Arc<FunctionDef>> {
        let mut all: Vec<(String, Arc<FunctionDef>)> = Vec::new();
        let mut packages: Vec<Symbol> = self
            .without_composer_family(self.bare_name_packages_syms(), name)
            .to_vec();
        // An imported proto is registered under the importing lexical scope,
        // while its multi candidates remain in the defining module. Include
        // that owner so a first-class `&name` can materialize the same
        // candidates an ordinary `name(...)` call reaches. This matters for
        // real Test's `proto sub skip(|)`: `.&skip` must invoke Test::skip,
        // not the core list builtin of the same name.
        if let Some(proto) = self.resolve_proto_function(name) {
            let owner = proto.package;
            match packages.iter().position(|pkg| *pkg == owner) {
                // An enclosing package's own `proto` starts a family: the
                // family another `proto` starts further out is not part of it
                // (`module M { proto f(|) {*}; ... }` beside a mainline `f`).
                Some(at) => {
                    let registry = self.types.routines();
                    let outer = packages[at + 1..].iter().position(|pkg| {
                        dispatch_key::qualified_lookup(pkg.as_str(), name).is_some_and(|key| {
                            registry
                                .proto_functions
                                .get(&key)
                                .is_some_and(|def| def.package == *pkg)
                        })
                    });
                    if let Some(outer) = outer {
                        packages.truncate(at + 1 + outer);
                    }
                }
                None => packages.insert(0, owner),
            }
        }
        let mut seen_fps = Vec::new();
        for pkg in &packages {
            // `as_str` (a `&'static str` out of the interner) rather than
            // `resolve()`: the filter runs over every candidate key on every
            // multi call (`push_multi_dispatch_frame`), and `resolve()` copied
            // each one into a fresh `String` just to test a prefix. The prefix
            // itself is never materialized either — `key_is_candidate_of`
            // compares the three pieces in place (#8300).
            let pkg = pkg.as_str();
            let registry = self.types.routines();
            let candidates: Vec<(String, Arc<FunctionDef>)> = match keys {
                Some(keys) => keys
                    .iter()
                    .filter(|k| dispatch_key::key_is_candidate_of(k.as_str(), pkg, name))
                    .filter_map(|k| {
                        registry
                            .functions
                            .get(k)
                            .map(|def| (k.resolve(), def.clone()))
                    })
                    .collect(),
                // Only keys of `name`'s base name match, and a deferred one
                // would have to be materialized first (ADR-21203).
                None => registry
                    .functions
                    .iter_materialized()
                    .filter(|(k, _)| {
                        debug_assert!(!registry.functions.has_pending_base(Symbol::intern(
                            crate::runtime::dispatch_resolve::function_key_base_name(name)
                        )));
                        dispatch_key::key_is_candidate_of(k.as_str(), pkg, name)
                    })
                    .map(|(k, def)| (k.resolve(), def.clone()))
                    .collect(),
            };
            drop(registry);
            for (key, def) in candidates {
                let fp = def.body_fingerprint();
                // One candidate is usually registered under several keys, and
                // the key is the specificity sort's last tie-break. Sort by the
                // smallest rather than the first seen (keeping the first-seen
                // def, which follows package priority), so the order does not
                // depend on the order the keys were gathered in.
                match seen_fps.iter().position(|seen| *seen == fp) {
                    Some(at) if key < all[at].0 => all[at].0 = key,
                    Some(_) => {}
                    None => {
                        seen_fps.push(fp);
                        all.push((key, def));
                    }
                }
            }
        }
        // Sort by dispatch specificity (most specific first). The callsame /
        // nextsame consumers (`builtins_dispatch_next.rs`) pick the FIRST
        // arg-matching candidate in this list's order, so it must reflect the
        // real dispatch order rather than arbitrary HashMap iteration order.
        // Without this, when several candidates match the same args — e.g.
        // overlapping `where` constraints plus a generic fallback
        // (`multi foo(Int $ where * > 0)`, `multi foo(Int $ where * < 10)`,
        // `multi foo($)`) — a broader candidate appearing earlier in HashMap
        // order is wrongly chosen before a narrower one, dropping the narrower
        // candidate from the nextsame chain (hash-seed-dependent flake in
        // S12-methods/defer-next.t `nextsame + multi + where`). Mirrors the
        // deterministic winner resolution PR-4 added to `push_multi_dispatch_frame`.
        // A scoped family only another compunit declared or imported is not
        // a candidate here (#11004, `runtime/unit_multi_scope.rs`).
        self.retain_visible_operator_candidates(name, &mut all);
        crate::runtime::wrap_tables::retain_derived_family(&mut all, |(_, def)| def);
        self.sort_candidates_by_specificity(&mut all);
        all.into_iter().map(|(_, def)| def).collect()
    }
}

#[cfg(test)]
mod indexed_gather_equivalence_tests {
    use super::*;

    /// The indexed gather narrows the key set it filters from "every registry
    /// function key" to "the keys whose base name is this name's". That is only
    /// sound while both sides reduce a key the same way, so pin the two spellings
    /// against each other over the shapes whose key strings are awkward: a plain
    /// multi (arity + typed keys for one name), a proto'd multi, an operator name
    /// carrying its own `/` (`infix:</>`), a non-multi sub, and a name that is not
    /// registered at all.
    #[test]
    fn indexed_gather_answers_what_the_full_walk_answers() {
        let mut i = Interpreter::new();
        i.run(
            r#"
            multi sub f(Int $x) { 1 }
            multi sub f(Str $x) { 2 }
            multi sub f($x, $y) { 3 }
            proto sub g($) {*}
            multi sub g(Int $x) { 1 }
            multi sub g(Str $x) { 2 }
            multi sub infix:<//////>(Int $a, Int $b) { $a + $b }
            multi sub infix:<//////>(Str $a, Str $b) { $a ~ $b }
            sub plain($x) { $x }
            "#,
        )
        .expect("setup program runs");

        for name in ["f", "g", "infix:<//////>", "plain", "never-declared"] {
            let full: Vec<u64> = i
                .resolve_all_multi_candidates(name)
                .iter()
                .map(|d| d.body_fingerprint())
                .collect();
            let indexed: Vec<u64> = i
                .resolve_all_multi_candidates_indexed(name)
                .iter()
                .map(|d| d.body_fingerprint())
                .collect();
            assert_eq!(
                full, indexed,
                "indexed gather disagrees with the full registry walk for {name:?}"
            );
        }

        // The multi names really do have candidates, so the assertions above are
        // not comparing two empty lists.
        assert_eq!(i.resolve_all_multi_candidates_indexed("f").len(), 3);
        assert_eq!(i.resolve_all_multi_candidates_indexed("g").len(), 2);
        assert_eq!(
            i.resolve_all_multi_candidates_indexed("infix:<//////>")
                .len(),
            2
        );

        // The memoized gather answers the same list, and a later registration
        // (which moves `fn_resolve_gen`) refreshes it rather than serving the
        // stale one.
        assert_eq!(
            i.resolve_all_multi_candidates_cached_sym("f", crate::sym!("f"))
                .len(),
            3
        );
        assert_eq!(
            i.resolve_all_multi_candidates_cached_sym("f", crate::sym!("f"))
                .len(),
            3
        );
        i.run("multi sub f(Num $x, Num $y, Num $z) { 4 }")
            .expect("a fourth candidate registers");
        assert_eq!(
            i.resolve_all_multi_candidates_cached_sym("f", crate::sym!("f"))
                .len(),
            4
        );
        assert_eq!(i.resolve_all_multi_candidates_indexed("f").len(), 4);
    }
}
