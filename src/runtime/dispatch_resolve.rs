use super::dispatch_key;
use super::*;
pub(crate) use super::function_key_base_sym::function_key_base_sym;

/// A registry function key minus its arity/type suffix: `"Pkg::foo/2:Int,Str"` →
/// `"Pkg::foo"`, `"GLOBAL::infix:</>/2"` → `"GLOBAL::infix:</>"`. The package
/// prefix is left in place — [`function_key_base_name`] strips that too.
///
/// The suffix starts at the RIGHTMOST `/` immediately followed by an ASCII
/// digit, which is what makes an operator name's own `/` survive: the `/` in
/// `infix:</>` is followed by `>`. Naively splitting at the FIRST `/` instead
/// mangles that name to `infix:<`, and a caller deciding whether a key is an
/// *exported* operator then compares the mangled spelling against the real one
/// and concludes it is not — which is how a module's `multi infix:</>` used to
/// be reaped from the registry right after its own load (Math::Vector).
pub(crate) fn function_key_strip_arity_suffix(key: &str) -> &str {
    let bytes = key.as_bytes();
    let mut end = key.len();
    let mut i = key.len();
    while i > 1 {
        i -= 1;
        if bytes[i - 1] == b'/' && bytes[i].is_ascii_digit() {
            end = i - 1;
            break;
        }
    }
    &key[..end]
}

/// The *base name* a registry function key stands for: the key minus its
/// package prefix and its arity/type suffix. `"Pkg::foo/2:Int,Str"` → `"foo"`,
/// `"GLOBAL::infix:</>/2"` → `"infix:</>"`, `"foo"` → `"foo"`.
///
/// The arity suffix is the RIGHTMOST `/` immediately followed by an ASCII
/// digit (`/2`, `/3:Int`, `/1__m…`); an operator name's own `/` (as in
/// `infix:</>`) is never digit-followed, so it survives. The same extraction
/// is applied to both registry keys and query names, so any exotic spelling
/// degrades to a consistent (never wrong) bucket.
pub(crate) fn function_key_base_name(key: &str) -> &str {
    let head = function_key_strip_arity_suffix(key);
    // A hand-rolled reverse scan for `::`: `str::rfind` builds a two-way
    // searcher per call, which is most of what this function cost on the
    // per-dispatch candidate walk that calls it once per registry key.
    let hb = head.as_bytes();
    let mut j = hb.len();
    while j >= 2 {
        if hb[j - 1] == b':' && hb[j - 2] == b':' {
            // A `::` inside a categorical's bracket group (`term:<Foo::Bar>`)
            // is part of the name; only a bracket in front of it can put it
            // there, so the plain hit stays the common case.
            if hb[..j - 2].iter().any(|&b| b == b'<' || b == 0xAB) {
                return match crate::qualified::last_separator(head) {
                    Some(at) => &head[at + 2..],
                    None => head,
                };
            }
            return &head[j..];
        }
        j -= 1;
    }
    head
}

impl Interpreter {
    /// `pkgs`, the package chain of the running code, without the packages
    /// whose candidates of `name` a role body's own family hides (#24148).
    ///
    /// The composition scope of a role body (`role_composition_scope`) is
    /// searched before the composing class, whose statics the body's code
    /// reads. A `multi` of the class is no candidate of a family the role body
    /// declares, though: the class is not around the role. Nor is the role's
    /// own registration, which the scope's copy stands for.
    // Cost: O(1) outside a composition scope; in one O(k + p), k = the
    // registered keys of the name, p = `pkgs`.
    pub(super) fn without_composer_family(
        &self,
        pkgs: crate::runtime::BareNamePackages,
        name: &str,
    ) -> crate::runtime::BareNamePackages {
        use crate::runtime::registration_role_composition_scope as composition;
        let Some(&scope) = pkgs.first() else {
            return pkgs;
        };
        if !self.types.registry().role_composition_scopes.contains(&scope) {
            return pkgs;
        }
        let Some((class, role)) = composition::composer_and_role(scope) else {
            return pkgs;
        };
        let declares = |key: &Symbol| {
            dispatch_key::key_is_candidate_of(key.as_str(), scope.as_str(), name)
        };
        let own_family = match self.peek_fn_keys_for_base(name) {
            Some(keys) => keys.iter().any(declares),
            None => self.types.routines().functions.keys_materialized().any(declares),
        };
        if !own_family {
            return pkgs;
        }
        pkgs.iter()
            .copied()
            .filter(|pkg| *pkg != class && *pkg != role)
            .collect()
    }

    /// The package chain a bare-name *multi-candidate* search may draw from,
    /// innermost first.
    ///
    /// [`Self::bare_name_packages`] lists every package enclosing the running
    /// code, and the candidate gathers used to pool every one of them into a
    /// single ranking. That is right only while no enclosing scope declares its
    /// own `proto`: raku gives a `proto` a **fresh** candidate list, and a
    /// `multi` declared without one in scope extends the innermost visible
    /// proto's list instead. Pooling across a package that has its own proto
    /// merged two independent families, so
    ///
    /// ```raku
    /// module M { proto foo($){*}; multi foo(Int $x){"in-mod"}; our sub go(){ foo(5) } }
    /// proto foo($){*}; multi foo(Int $x){"mainline"};
    /// M::go();   # raku: in-mod   mutsu: Ambiguous call to foo(Int)
    /// ```
    ///
    /// answered "Ambiguous call ... (Int $x), (Int $x)" — the same signature
    /// twice, from the two packages. Truncating the walk after the innermost
    /// package that declares its own proto restores the shadow while leaving
    /// the no-proto case merging exactly as before.
    ///
    /// The answer is the memoized package chain itself (an `Arc` clone) unless
    /// a package on it really does own a proto: a program with no `proto` at
    /// all skips the per-package probe entirely, and none of this allocates a
    /// `String` per package as it did when every bare-name multi call built
    /// the list afresh (#10111).
    ///
    /// The main script's `multi`s join the family of a `proto` it imported, so
    /// the module's calls through that proto search the script's `GLOBAL` too
    /// (#23071); [`Self::operator_candidate_visible`] keeps out what other
    /// units left there.
    // Cost: O(1) with no proto registered; else O(p), p = enclosing packages.
    // In a role body's composition scope, as `without_composer_family` too.
    fn candidate_search_packages(&self, name: &str) -> crate::runtime::BareNamePackages {
        let pkgs = self.without_composer_family(self.bare_name_packages_syms(), name);
        let registry = self.types.routines();
        if registry.proto_functions.is_empty() {
            return pkgs;
        }
        let proto_in = |pkg: Symbol| {
            dispatch_key::qualified_lookup(pkg.as_str(), name)
                .and_then(|key| registry.proto_functions.get(&key))
        };
        let owner =
            pkgs.iter().enumerate().find_map(|(idx, pkg)| proto_in(*pkg).map(|def| (idx, def)));
        match owner {
            Some((idx, proto)) if idx + 1 < pkgs.len() => {
                let unit = self.io.unit_of_source(proto.source_file.as_deref());
                let main = crate::runtime::main_unit();
                // A `proto` of the script's own starts a family of its own.
                let joined = self.module.main_family_shared_with(name, unit)
                    && proto_in(crate::symbol::wk::global_package()).is_none_or(|global| {
                        self.io.unit_of_source(global.source_file.as_deref()) != main
                    });
                if joined { pkgs.clone() } else { pkgs[..=idx].into() }
            }
            _ => pkgs,
        }
    }

    /// Whether a call by bare name written here would consider the `multi`
    /// candidate `def`, registered under `key`.
    // Cost: O(p), p = enclosing packages, plus the visibility check.
    pub(crate) fn call_here_searches_candidate(&self, key: Symbol, def: &FunctionDef) -> bool {
        def.name.with_str(|name| {
            self.candidate_search_packages(name)
                .iter()
                .any(|pkg| dispatch_key::key_is_candidate_of(key.as_str(), pkg.as_str(), name))
        }) && self.operator_candidate_visible(def.name, def)
    }

    /// The plain routine `name` of the innermost package on `pkgs` that
    /// declares the name at all, where the packages around it have `multi`
    /// candidates: `multi f(Int) {…}; class C { sub f($x) {…}; method m { f(1) } }`
    /// calls the class's. `GLOBAL` holds the routines of several units, so its
    /// plain ones take part in the ranking (#7539).
    // Cost: O(p * k), p = `pkgs`, k = the registered keys of the name.
    fn plain_routine_over_outer_family(
        &mut self,
        name: &str,
        pkgs: &crate::runtime::BareNamePackages,
    ) -> Option<Arc<FunctionDef>> {
        let global = crate::symbol::wk::global_package();
        if pkgs.first().is_none_or(|&pkg| pkg == global) {
            return None;
        }
        let keys = self.peek_fn_keys_for_base(name)?;
        for &pkg in pkgs.iter().take_while(|&&pkg| pkg != global) {
            if keys
                .iter()
                .any(|key| dispatch_key::key_is_candidate_of(key.as_str(), pkg.as_str(), name))
            {
                return None;
            }
            let Some(key) = dispatch_key::qualified_lookup(pkg.as_str(), name) else {
                continue;
            };
            let Some(def) = self.types.routines().functions.get(&key).cloned() else {
                continue;
            };
            return self
                .module_routine_visible_here(key)
                .then(|| self.visible_operator_def(name, def))
                .flatten();
        }
        None
    }

    /// Whether ANY registered function key carries `name`'s base name — a
    /// cheap negative gate for [`Self::resolve_function_with_types`]. When
    /// this is `false`, no lookup pattern in the resolver (qualified, typed,
    /// arity-keyed, flexible-arity, package-searched) can possibly match, so
    /// the resolver returns `None` without walking the registry. Answered from
    /// the [`Self::fn_keys_for_base`] index, invalidated by `fn_resolve_gen`
    /// (bumped on every function registration/removal).
    pub(crate) fn fn_base_name_registered(&mut self, name: &str) -> bool {
        self.fn_base_name_registered_sym(name, Symbol::intern(name))
    }

    /// [`Self::fn_base_name_registered`] for a caller that already holds the
    /// callsite name's `Symbol` (every `CallFunc`-shaped site does, via
    /// [`crate::opcode::CompiledCode::const_sym`]) — see
    /// [`Self::fn_keys_for_base_sym`], whose caller-supplied-`Symbol` shortcut
    /// this passes straight through ([#8690](https://github.com/tokuhirom/mutsu/issues/8690)).
    pub(crate) fn fn_base_name_registered_sym(&mut self, name: &str, name_sym: Symbol) -> bool {
        let keys = self.fn_keys_for_base_sym(name, name_sym);
        // Debug-only staleness audit, placed HERE rather than inside
        // `fn_keys_for_base`: the resolver asks this negative gate exactly once
        // per resolution but reaches the index several times, and it checks the
        // whole key list, not just whether the base is present. A
        // functions-map mutation that missed its `fn_resolve_gen` bump then
        // fails CI with a located panic instead of surfacing as a silent wrong
        // "Unknown function" — or a silently missing multi candidate. The scan
        // behind it is memoized per base name and re-runs only after the
        // functions map or the index entry changed (`audit_fn_keys_base`).
        #[cfg(debug_assertions)]
        self.audit_fn_keys_base(name, name_sym, &keys);
        // A compunit-private top-level routine has been moved OUT of the
        // functions map (`runtime/unit_private_routines.rs`), so the key index
        // cannot see it; the gate must not veto a resolution that would find
        // one. The check is a hash lookup guarded by an emptiness test, and the
        // set only ever holds names some loaded compunit kept private.
        !keys.is_empty() || self.module.is_unit_scoped_routine_name(name)
    }

    /// Every registry function key whose BASE name is `name`'s base name.
    ///
    /// The order is the functions map's own iteration order, captured once per
    /// generation — so a gather sees a *stable* candidate order within a
    /// generation rather than a fresh hash order each call. Ranking still
    /// happens in `sort_candidates_by_specificity`, whose tie-breakers
    /// (declaration stamp, then key string) are what actually decide.
    ///
    /// This is the index every name-keyed candidate gather runs on. The
    /// resolver's lookup patterns — the exact key `Pkg::name`, the arity keys
    /// `Pkg::name/<arity>`, the typed keys `Pkg::name/<arity>:<types>`, and the
    /// `__m<n>` multi suffixes — all reduce to the same base name under
    /// [`function_key_base_name`], so a gather can iterate this handful of keys
    /// instead of the whole functions map. An empty slice is also the negative
    /// gate [`Self::fn_base_name_registered`] answers with.
    ///
    /// Filled on a miss (every evicted base name in one pass once the index is
    /// complete — see `runtime::fn_keys_index`) and evicted **per base name** by
    /// [`Interpreter::invalidate_fn_resolution_for_keys`], or wholesale by
    /// [`Interpreter::invalidate_fn_resolution`] when the mutating site cannot
    /// say which keys it touched.
    ///
    /// Invalidation is pushed rather than polled: this used to compare its own
    /// `fn_keys_by_base_gen` against `fn_resolve_gen` and `clear()` on
    /// mismatch, which meant one `my sub` re-registration threw away the index
    /// for every unrelated base name too (#8314).
    pub(crate) fn fn_keys_for_base(&mut self, name: &str) -> std::sync::Arc<[Symbol]> {
        let base = function_key_base_name(name);
        self.fn_keys_for_base_inner(base, Symbol::intern(base))
    }

    /// [`Self::fn_keys_for_base`] for a caller that already holds the callsite
    /// name's `Symbol` — every `CallFunc`-shaped site does, via
    /// [`crate::opcode::CompiledCode::const_sym`] (#7736).
    ///
    /// The index is keyed by the name's BASE, which is a suffix slice of
    /// `name`, so the caller's symbol is usable exactly when the base *is* the
    /// whole name — the ordinary unqualified case. A qualified name
    /// (`Pkg::f`, `f/2:Int`) still interns its shorter base, which is what the
    /// `&str` entry point above does for everyone (#7766 unit 2); the
    /// reduction to the base is memoized per name symbol.
    // Cost: O(1), one memo load and one hash probe (a first ask also reduces
    // and interns the base, O(|name|)).
    pub(crate) fn fn_keys_for_base_sym(
        &mut self,
        name: &str,
        name_sym: Symbol,
    ) -> std::sync::Arc<[Symbol]> {
        debug_assert_eq!(Symbol::lookup(name), Some(name_sym));
        // The base name is a pure function of the name, memoized per symbol:
        // reducing it was ~190 Ir of every routine-value operator call's
        // override probe (`try_plain_infix_routine_value`, #15786).
        let base_sym = function_key_base_sym(name_sym);
        let base = if base_sym == name_sym {
            name
        } else {
            base_sym.as_str()
        };
        self.fn_keys_for_base_inner(base, base_sym)
    }

    /// Shared body of the two entry points above: `base` and `base_sym` are the
    /// same already-reduced base name in its two forms.
    fn fn_keys_for_base_inner(&mut self, base: &str, base_sym: Symbol) -> std::sync::Arc<[Symbol]> {
        crate::vm::vm_stats::record_fn_keys_base_lookup();
        // ADR-21203: name resolution first sees `base` here.
        self.materialize_pending_base(base_sym);
        if let Some(cached) = self.dispatch.fn_keys_by_base.get(&base_sym) {
            // Staleness is audited once per resolution in
            // `fn_base_name_registered`, not here — see the note there.
            return cached.clone();
        }
        self.fill_fn_keys_base(base, base_sym)
    }


    pub(super) fn sort_candidates_by_specificity(
        &self,
        candidates: &mut [(String, Arc<FunctionDef>)],
    ) {
        // Decorate-sort-undecorate, via `sort_by_cached_key`, which calls the
        // key closure exactly once per element.
        //
        // `candidate_specificity_rank` walks the candidate's whole declared
        // signature. Computing it *inside* a `sort_by` comparator ran it
        // `2·n·log(n)` times per sort where `n` computations suffice — 424 for
        // a 40-candidate family against the 40 needed — and this sort runs on
        // every dispatch of a multi, once per fallback layer that gathers a
        // list. It was the largest single share of a subset-typed multi call
        // (`candidate_specificity_rank_for_args`, 17.8% of
        // [#8696](https://github.com/tokuhirom/mutsu/issues/8696)'s profile).
        //
        // The key reproduces the previous comparator exactly, so the resulting
        // order is unchanged: rank descending (hence `Reverse`), then — for
        // equal narrowness, where Rakudo picks the candidate declared first —
        // the registration stamp ascending, then the registry key string,
        // which is only the last resort (defs built outside a registration
        // path share stamp 0) and keeps the order deterministic. The key
        // string is cloned because that last tie-break is load-bearing:
        // leaving it to the sort's stability would order those defs by however
        // the caller's gather happened to collect them.
        //
        // Between the rank and the declaration order sits the number of
        // positional parameters constrained to exactly `Mu`: the rank counts
        // neither `Mu` nor `Any` as narrowing (an unconstrained parameter IS
        // `Any`), but `Any` is narrower than `Mu`, so a family `Mu`, `Any`,
        // `Int` defers `Int` -> `Any` -> `Mu` whatever the declaration order
        // (#15721).
        candidates.sort_by_cached_key(|(key, def)| {
            let mu_params = def
                .param_defs
                .iter()
                .filter(|p| !p.named && p.type_constraint.as_deref() == Some("Mu"))
                .count();
            (
                std::cmp::Reverse(self.candidate_specificity_rank(def)),
                mu_params,
                def.decl_order,
                key.clone(),
            )
        });
    }

    pub(super) fn resolve_function_with_alias(
        &mut self,
        name: &str,
        arg_values: &[Value],
        site: &CallSite,
    ) -> Resolved {
        // Consult the sound multi-resolution cache (`func_multi_resolve_cache`)
        // rather than resolving from scratch: for a type+arity-deterministic
        // name it answers what `resolve_function_with_types` would, without the
        // per-call candidate gather + match + rank + dedup. Un-keyable
        // arguments, value-dependent candidates and ambiguity all resolve fresh
        // inside it, so this is behaviour-preserving.
        if let Some(def) =
            self.resolve_function_multi_cached_sym(name, Symbol::intern(name), arg_values, site)?
        {
            return Ok(Some(def));
        }
        self.resolve_operator_alias(name, arg_values, site)
    }

    /// The prefix or postfix operator a plain `name` spells, as
    /// [`Self::resolve_function_with_alias`] tries it after `name` itself.
    // Cost: two registry resolutions.
    pub(super) fn resolve_operator_alias(
        &mut self,
        name: &str,
        arg_values: &[Value],
        site: &CallSite,
    ) -> Resolved {
        // No `:` at all, so in particular no `::` qualifier.
        if name.contains(':') {
            return Ok(None);
        }
        for alias in [format!("prefix:<{name}>"), format!("postfix:<{name}>")] {
            if let Some(def) = self.resolve_function_with_types_at(&alias, arg_values, site)? {
                return Ok(Some(def));
            }
        }
        Ok(None)
    }

    /// Candidates for a package-qualified `name` that can absorb a call whose
    /// positional count differs from their declared one — i.e. those with an
    /// optional / defaulted / slurpy positional parameter — gathered across ALL
    /// registered arities, sorted most-specific first.
    ///
    pub(super) fn resolve_function_with_arity(
        &self,
        name: &str,
        arity: usize,
    ) -> Option<Arc<FunctionDef>> {
        if crate::qualified::is_qualified_str(name) {
            let multi_key = format!("{}/{}", name, arity);
            if let Some(def) = self.types.routines().functions.get(&Symbol::intern(&multi_key)) {
                return Some(def.clone());
            }
            return self
                .types.routines()
                .functions
                .get(&Symbol::intern(name))
                .cloned();
        }
        // Try multi-dispatch with arity first, innermost package outwards.
        for pkg in self.bare_name_packages() {
            let multi_key = format!("{}::{}/{}", pkg, name, arity);
            if let Some(def) = self.types.routines().functions.get(&Symbol::intern(&multi_key)) {
                return Some(def.clone());
            }
        }
        // Fall back to regular lookup
        self.resolve_function(name)
    }

    /// How a `Proxy` argument of a call to the multi `name` is handled by
    /// candidate selection, per positional slot: `true` where it must be
    /// FETCHed first because some candidate constrains that slot by type (a
    /// `%`/`@`/`&` sigil counts), `false` where every candidate takes `Mu`/`Any`
    /// or an untyped parameter (a FETCH there would only run twice). `None`
    /// when a candidate takes an argument by container (`is rw`, `is raw`): the
    /// `Proxy` must reach it as it is.
    // Cost: O(c * p), c = candidates of the family, p = parameters.
    fn multi_proxy_slots(&mut self, name: &str, arity: usize) -> Option<Vec<bool>> {
        let keys = self.fn_keys_for_base_sym(name, Symbol::intern(name));
        let registry = self.types.routines();
        let mut typed = vec![false; arity];
        for key in keys.iter() {
            let Some(def) = registry.functions.get(key) else {
                continue;
            };
            let mut slot = 0usize;
            for pd in def.param_defs.iter() {
                if pd.traits.iter().any(|t| matches!(t.as_str(), "rw" | "raw")) {
                    return None;
                }
                if pd.named || pd.is_invocant {
                    continue;
                }
                if pd.slurpy {
                    // A typed slurpy ranks every slot it swallows.
                    if pd.type_constraint.as_deref().is_some_and(|tc| !matches!(tc, "Mu" | "Any")) {
                        for t in typed.iter_mut().skip(slot) {
                            *t = true;
                        }
                    }
                    break;
                }
                let constrained = pd
                    .type_constraint
                    .as_deref()
                    .is_some_and(|tc| !matches!(tc, "Mu" | "Any"))
                    || pd.name.starts_with(['@', '%', '&'])
                    || pd.where_constraint.is_some()
                    || pd.sub_signature.is_some();
                if constrained && let Some(t) = typed.get_mut(slot) {
                    *t = true;
                }
                slot += 1;
            }
        }
        Some(typed)
    }

    pub(crate) fn resolve_function_with_types(
        &mut self,
        name: &str,
        arg_values: &[Value],
    ) -> Resolved {
        self.resolve_function_with_types_keyed(name, arg_values, None, &CallSite::none())
    }

    /// [`Self::resolve_function_with_types`] for the call at `site`
    /// (ADR-21711 E1): multi dispatch ranks the site's literal and native
    /// arguments.
    pub(crate) fn resolve_function_with_types_at(
        &mut self,
        name: &str,
        arg_values: &[Value],
        site: &CallSite,
    ) -> Resolved {
        self.resolve_function_with_types_keyed(name, arg_values, None, site)
    }

    /// [`Self::resolve_function_with_types`] for a caller that already built
    /// `arg_values`' [`Self::multi_arg_type_keys`] (`None`: not built yet, or
    /// the arguments cannot be keyed), so the multi plan does not build them
    /// a second time.
    pub(crate) fn resolve_function_with_types_keyed(
        &mut self,
        name: &str,
        arg_values: &[Value],
        arg_keys: Option<&[Symbol]>,
        site: &CallSite,
    ) -> Resolved {
        // A `Proxy` argument ranks by what its FETCH answers (see
        // `choose_best_in_scope_candidate`); resolving over the fetched values
        // also keeps the arity walk and the memo keys below honest.
        if arg_values
            .iter()
            .any(|v| v.unwrap_varref().is_proxy_value())
            && self.has_multi_candidates_cached_sym(crate::qualified::known_symbol(name))
            && let Some(typed) = self.multi_proxy_slots(name, arg_values.len())
            && arg_values.iter().enumerate().any(|(i, v)| {
                typed.get(i).copied().unwrap_or(false) && v.unwrap_varref().is_proxy_value()
            })
        {
            let mut fetched = Vec::with_capacity(arg_values.len());
            for (i, v) in arg_values.iter().enumerate() {
                if typed.get(i).copied().unwrap_or(false) && v.unwrap_varref().is_proxy_value() {
                    fetched.push(self.auto_fetch_proxy(v.unwrap_varref())?);
                } else {
                    fetched.push(v.clone());
                }
            }
            return self.resolve_function_with_types_keyed(name, &fetched, None, site);
        }
        // The plain-routine tail below does not read the arguments, so its
        // answer is memoized (#9081, `plain_fn_resolve_memo.rs`).
        let plain_key = self.plain_fn_resolve_key(name);
        if let Some(key) = &plain_key
            && let Some(def) = self.caches.plain_fn_resolve_memo_get(key)
        {
            return Ok(Some(def));
        }
        crate::vm::vm_stats::record_function_full_resolve(name);
        // `GLOBAL::X::f(...)` is the global `X`'s, whatever `X` alone means.
        if let Some(global) = name.strip_prefix("GLOBAL::")
            && crate::qualified::is_qualified_str(global)
        {
            if self.global_key_beside_lexical(name).is_none() {
                return self.resolve_function_with_types_keyed(global, arg_values, arg_keys, site);
            }
            if self.types.qualified_name_hidden_here(global) {
                return Ok(None);
            }
            let only = self.types.routines().functions.get(&Symbol::intern(global)).cloned();
            if only.is_some() {
                return Ok(only);
            }
            let candidates = self.qualified_multi_candidates(global);
            return self.choose_best_matching_candidate(global, arg_values, candidates, site);
        }
        // `X::f(...)` where `X` is a lexical class or package (`my class X {
        // our sub f }`) names the sub registered under the class's mangled storage name
        // (#16653).
        if name.as_bytes().contains(&b':')
            && let Some(mangled) = self.lexical_routine_key(name)
        {
            let found =
                self.resolve_function_with_types_keyed(mangled.as_str(), arg_values, arg_keys, site);
            // A lexical `X` without an `f` hides the global one's.
            if matches!(found, Ok(Some(_))) || self.lexical_key_over_global(name).is_some() {
                return found;
            }
        }
        // The full resolution walk is the subsystem a slow Raku line most
        // often turns out to be spending its time in (ADR-0106 D4).
        let _region = crate::profile::enter(crate::profile::Region::CallResolve);
        // Arity counts only positional args, excluding named args (Pair values)
        let arity = arg_values
            .iter()
            .filter(|v| !v.is_string_pair_value())
            .count();
        // The proto's signature gates the whole dispatch: `proto bar {*}`
        // declares an empty signature, so any call with positional arguments
        // can never reach a candidate (rakudo rejects it at compile time with
        // "Calling bar(Str) will never work with signature of the proto ()").
        // The name set is maintained by proto registration and cleared when a
        // plain `sub` supersedes the proto; the registry lookup re-verifies.
        if arity > 0
            && !self.dispatch.empty_sig_proto_names.is_empty()
            && self
                .dispatch
                .empty_sig_proto_names
                .contains(&Symbol::intern(name))
            && let Some(proto) = self.resolve_proto_function(name)
            && proto.empty_sig
        {
            let type_names: Vec<String> = arg_values
                .iter()
                .filter(|v| !v.is_string_pair_value())
                .map(crate::value::types::what_type_name)
                .collect();
            let msg = format!(
                "Calling {}({}) will never work with signature of the proto ()",
                name,
                type_names.join(", ")
            );
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("message".to_string(), Value::str(msg.clone()));
            attrs.insert("objname".to_string(), Value::str(name.to_string()));
            attrs.insert("signature".to_string(), Value::str("()".to_string()));
            let mut err = RuntimeError::new(msg);
            err.exception = Some(Box::new(Value::make_instance(
                crate::sym!("X::TypeCheck::Argument"),
                attrs,
            )));
            return Err(err);
        }
        // Negative gate: if no registry key carries this base name at all, no
        // candidate scan below can match — skip the whole walk. This is the
        // common case for interpreter-native builtins (`make`, `prefix:<~>`,
        // …) that are dispatched *after* a failed user-function resolution.
        if !self.fn_base_name_registered(name) {
            return Ok(None);
        }
        let name_sym = crate::qualified::known_symbol(name);
        if crate::qualified::is_qualified(name_sym) {
            // Block access to my-scoped (non-our) package items. Checked before
            // the arity-keyed candidate scan below, not only on the exact-name
            // hit: a `multi sub` is
            // registered under `Pkg::name/arity` keys, so the exact-name lookup
            // misses and the scan would hand back the very routine this gate
            // exists to hide (`MScope::multi-lex(1)` answered where raku says
            // "Could not find symbol '&multi-lex' in 'MScope'").
            if self.types.qualified_name_hidden_here(name) {
                return Ok(None);
            }
            if let Some(def) = self
                .types.routines()
                .functions
                .get(&Symbol::intern(name))
                .cloned()
            {
                return Ok(Some(def));
            }
            // Every arity at once: a candidate registered under another arity
            // (an optional, defaulted or slurpy positional, or a sub-signature
            // capture, registered at arity 0) is ranked in the same tiers as
            // the exact-arity ones.
            let candidates = self.qualified_multi_candidates(name);
            if let Some(def) = self.choose_best_matching_candidate(name, arg_values, candidates, site)? {
                return Ok(Some(def));
            }
            // Visibility was decided by the gate at the top of this branch.
            if let Some(def) = self
                .types.routines()
                .functions
                .get(&Symbol::intern(name))
                .cloned()
            {
                return Ok(Some(def));
            }
            // Try qualifying with the current package prefix when the
            // prefix package is visible in the current scope (i.e., exists
            // as a Package value in env).  This handles calls like
            // `Our::Package::pkg()` inside `PackageTest` where the nested
            // package was registered as `PackageTest::Our::Package`.
            let cur = self.current_package_sym();
            if cur != crate::symbol::wk::global_package() {
                // Check if the prefix package (everything before the last `::`)
                // is visible in env as a Package type object.
                let prefix_visible =
                    if let Some((pkg_prefix, _)) = crate::qualified::split_qualified(name_sym) {
                        self.env.get(pkg_prefix.as_str()).is_some()
                            || self
                                .env
                                .get(crate::qualified::qualified(cur, pkg_prefix).as_str())
                                .is_some()
                    } else {
                        false
                    };
                if prefix_visible {
                    let qualified = crate::qualified::qualified(cur, name_sym);
                    if let Some(def) = self.types.routines().functions.get(&qualified).cloned() {
                        return Ok(Some(def));
                    }
                    let q_prefix = format!("{qualified}/{arity}:");
                    let q_untyped_key = format!("{qualified}/{}", arity);
                    let q_untyped_key_sym = Symbol::intern(&q_untyped_key);
                    let q_untyped_m_prefix = format!("{}__m", q_untyped_key);
                    let q_base_keys = self.fn_keys_for_base(qualified.as_str());
                    let mut q_candidates: Vec<(String, Arc<FunctionDef>)> = {
                        let registry = self.types.routines();
                        q_base_keys
                            .iter()
                            .filter_map(|key| registry.functions.get(key).map(|def| (key, def)))
                            .filter(|(key, _)| {
                                let ks = key.as_str();
                                ks.starts_with(&q_prefix)
                                    || **key == q_untyped_key_sym
                                    || ks.starts_with(&q_untyped_m_prefix)
                            })
                            .map(|(key, def)| (key.resolve(), def.clone()))
                            .collect()
                    };
                    self.sort_candidates_by_specificity(&mut q_candidates);
                    if let Some(def) = self.choose_best_matching_candidate(
                        qualified.as_str(),
                        arg_values,
                        q_candidates,
                        site,
                    )? {
                        return Ok(Some(def));
                    }
                }
            }
            return Ok(None);
        }
        // The executing package's own routine is an inner lexical (#19979).
        if let Some(def) = self.own_package_routine_over_unit_private(name, name_sym) {
            return Ok(Some(def));
        }
        // A compunit-private top-level routine of the unit currently executing
        // wins over every package entry: it is a lexical of that compunit, and
        // the shared registry may hold an unrelated same-named routine
        // belonging to the scope that loaded it (`runtime/unit_private_routines.rs`).
        if let Some(def) = self.current_unit_private_routine(name) {
            if let Some(key) = plain_key {
                self.caches.plain_fn_resolve_memo_insert(key, &def);
            }
            return Ok(Some(def));
        }
        // The frame-dependent fallback of the same lookup, recorded under the
        // executing units the key carries for a compunit-scoped name.
        if let Some(def) = self.unit_private_routine(name) {
            if let Some(key) = plain_key
                && key.5.is_some()
            {
                self.caches.plain_fn_resolve_memo_insert(key, &def);
            }
            return Ok(Some(def));
        }
        // Bare name: search the current package, then each enclosing package,
        // then GLOBAL (see `bare_name_packages`), stopping at the innermost one
        // that declares its own `proto` for this name (see
        // `candidate_search_packages`).
        let search_pkgs = self.candidate_search_packages(name);
        // The exact (arity-less) key an ordinary plain `sub` registers under
        // is only a trustworthy match when no `multi` candidate is ALSO
        // registered under this base name. Multi candidates are additive
        // across compilation units by design (see the "ambient `GLOBAL::`
        // installers" note in `unit_private_routines.rs`): a compunit's own
        // unexported `multi sub to-toml(Str:D $s) {...}` and a totally
        // unrelated, later-loaded compunit's exported `sub to-toml(Associative:D
        // $x) is export {...}` can share a base name and both end up filed
        // under the same package bucket (typically `GLOBAL`) once mutsu's
        // per-compunit lexical scoping collapses. Matching the plain sub here
        // unconditionally — with no type check at all — let that foreign
        // export win over a same-named local multi candidate that actually
        // fit the call, so `Config::TOML::Dumper`'s own `to-toml(Str:D $s)`
        // never ran: every value type check-failed against
        // `Config::TOML`'s unrelated exported `to-toml(Associative:D
        // $container, ...)` instead (#7539). Skip straight to the typed
        // candidate walk below whenever a multi candidate for this name is in
        // scope; the exact match still runs afterwards as the final fallback
        // when nothing typed matched (`resolve_function_with_arity` ->
        // `resolve_function`), so a real "the multis exist but none of them
        // apply" case is unaffected in the common (no collision) case.
        if !self.has_multi_candidates_cached_sym(name_sym) {
            for pkg in search_pkgs.iter() {
                if let Some((qkey, def)) = dispatch_key::qualified_lookup(pkg.as_str(), name)
                    .filter(|&key| self.module_routine_visible_here(key))
                    .and_then(|key| Some((key, self.types.routines().functions.get(&key).cloned()?)))
                    .and_then(|(key, def)| Some((key, self.visible_operator_def(name, def)?)))
                {
                    // A compunit-scoped name's key carries the executing
                    // units; its visibility may still rest on the frame env
                    // or a block-scoped import, which no key component
                    // names, so only a statically visible one is recorded.
                    if let Some(key) = plain_key
                        && (key.5.is_none() || self.module_routine_visible_statically(qkey))
                    {
                        self.caches.plain_fn_resolve_memo_insert(key, &def);
                    }
                    return Ok(Some(def));
                }
            }
        }
        // A plain routine of a package hides the candidates around it.
        if let Some(def) = self.plain_routine_over_outer_family(name, &search_pkgs) {
            return Ok(Some(def));
        }
        // Gather, rank and bind, with the type-keyed half cached (#9967,
        // `multi_dispatch_plan.rs`).
        self.run_bare_multi_plan(name, arg_values, arg_keys, &search_pkgs, arity, site)
    }

    /// Collect all matching multi dispatch candidates for a function call,
    /// sorted by specificity (most specific first). Used by callsame/nextcallee.
    pub(crate) fn resolve_all_matching_candidates(
        &mut self,
        name: &str,
        arg_values: &[Value],
    ) -> Result<Vec<FunctionDef>, RuntimeError> {
        // `.cando` and the type-declaration probe ask about the arguments
        // alone: no call site ranks them.
        let site = CallSite::none();
        let arity = arg_values
            .iter()
            .filter(|value| !value.is_string_pair_value())
            .count();
        let mut all_matches = Vec::new();
        // Every key scanned below has `name`'s base name (ADR-21203).
        self.materialize_pending_base(Symbol::intern(function_key_base_name(name)));

        // A package-qualified name (`&P::q.cando`) spells its own package:
        // search only that one, for the bare name.
        let name_sym = Symbol::intern(name);
        let (search_pkgs, name) = match crate::qualified::package_parent(name_sym)
            .filter(|_| crate::qualified::is_qualified(name_sym))
        {
            Some(pkg) => (
                crate::runtime::BareNamePackages::from([pkg]),
                crate::qualified::unqualified_part(name_sym).as_str(),
            ),
            None => (self.candidate_search_packages(name), name),
        };

        // Collect from typed candidates
        let typed_prefixes: Vec<String> = search_pkgs
            .iter()
            .map(|pkg| format!("{}::{}/{}:", pkg, name, arity))
            .collect();
        for prefix_base in typed_prefixes {
            let candidates: Vec<FunctionDef> = self
                .types.routines()
                .functions
                .iter_materialized()
                .filter(|(key, _)| key.as_str().starts_with(&prefix_base))
                .map(|(_, def)| (**def).clone())
                .collect();
            for def in candidates {
                if self.args_match_multi_candidate_in_scope(arg_values, &def, &site)? {
                    all_matches.push(def);
                }
            }
        }

        // Collect from generic (untyped) candidates
        let generic_keys: Vec<String> = search_pkgs
            .iter()
            .map(|pkg| format!("{}::{}/{}", pkg, name, arity))
            .collect();
        for key in &generic_keys {
            let key_sym = Symbol::intern(key);
            let m_prefix = format!("{}__m", key);
            let mut candidates: Vec<(String, Arc<FunctionDef>)> = self
                .types.routines()
                .functions
                .iter_materialized()
                .filter(|(k, _)| **k == key_sym || k.as_str().starts_with(&m_prefix))
                .map(|(k, def)| (k.resolve(), def.clone()))
                .collect();
            candidates.sort_by(|a, b| {
                let a_has_subsig = a.1.param_defs.iter().any(|p| p.sub_signature.is_some());
                let b_has_subsig = b.1.param_defs.iter().any(|p| p.sub_signature.is_some());
                b_has_subsig.cmp(&a_has_subsig).then(a.0.cmp(&b.0))
            });
            for (_, def) in candidates {
                if self.args_match_multi_candidate_in_scope(arg_values, &def, &site)? {
                    let fp = crate::ast::function_body_fingerprint(
                        &def.params,
                        &def.param_defs,
                        &def.body,
                    );
                    if !all_matches.iter().any(|m: &FunctionDef| {
                        crate::ast::function_body_fingerprint(&m.params, &m.param_defs, &m.body)
                            == fp
                    }) {
                        all_matches.push((*def).clone());
                    }
                }
            }
        }

        // Collect from slurpy candidates
        let slurpy_prefixes: Vec<String> = search_pkgs
            .iter()
            .map(|pkg| format!("{}::{}/", pkg, name))
            .collect();
        let mut slurpy_candidates: Vec<(String, Arc<FunctionDef>)> = self
            .types.routines()
            .functions
            .iter_materialized()
            .filter(|(k, def)| {
                let ks = k.resolve();
                slurpy_prefixes.iter().any(|prefix| ks.starts_with(prefix))
                    && def
                        .param_defs
                        .iter()
                        .any(|p| p.is_variadic() || p.is_capture_subsignature())
            })
            .map(|(k, def)| (k.resolve(), def.clone()))
            .collect();
        slurpy_candidates.sort_by(|a, b| a.0.cmp(&b.0));
        for (_, def) in slurpy_candidates {
            if self.args_match_multi_candidate_in_scope(arg_values, &def, &site)? {
                let fp = def.body_fingerprint();
                if !all_matches.iter().any(|m: &FunctionDef| {
                    crate::ast::function_body_fingerprint(&m.params, &m.param_defs, &m.body) == fp
                }) {
                    all_matches.push((*def).clone());
                }
            }
        }

        Ok(all_matches)
    }
}


impl crate::runtime::type_state::TypeState {
    pub(super) fn collect_fn_keys_for_base(&self, base: &str) -> std::sync::Arc<[Symbol]> {
        let registry = self.routines();
        crate::vm::vm_stats::record_fn_keys_base_scan(registry.functions.len_materialized());
        registry
            .functions
            .keys_materialized()
            .filter(|k| function_key_base_sym(**k).as_str() == base)
            .copied()
            .collect()
    }
}

#[cfg(test)]
mod base_name_tests {
    use super::function_key_base_name;
    

    /// The hand-rolled `::` scan must agree with the `rfind` it replaced on
    /// every key shape the registry produces: bare, package-qualified, with
    /// and without the `/arity` suffix, and degenerate short keys.
    #[test]
    fn base_name_strips_package_and_arity() {
        assert_eq!(function_key_base_name("foo"), "foo");
        assert_eq!(function_key_base_name("GLOBAL::foo"), "foo");
        assert_eq!(function_key_base_name("A::B::foo"), "foo");
        assert_eq!(function_key_base_name("A::B::foo/2"), "foo");
        assert_eq!(function_key_base_name("foo/10"), "foo");
        assert_eq!(function_key_base_name("A::B::infix:<+>/2"), "infix:<+>");
        assert_eq!(function_key_base_name("::foo"), "foo");
        assert_eq!(function_key_base_name(":"), ":");
        assert_eq!(function_key_base_name("::"), "");
        assert_eq!(function_key_base_name(""), "");
        assert_eq!(function_key_base_name("a"), "a");
    }

    /// The base-name index survives a registration that touched a DIFFERENT
    /// base name, and does not survive one that touched its own.
    ///
    /// This is the contract #8314 introduced: `fn_keys_by_base` is evicted per
    /// base name by `invalidate_fn_resolution_for_keys`, not dropped wholesale
    /// every time `fn_resolve_gen` moves. A routine that declares an inner
    /// `my sub` installs it on entry and gives it back on exit, twice per
    /// *call*, and the whole index used to go with it.
    ///
    /// The other direction — that a base name whose keys DID change is never
    /// served stale — is pinned by the debug-only audit in
    /// `fn_base_name_registered`, which re-scans the registry on every
    /// resolution and runs over the entire `prove t/` suite.
    #[test]
    fn base_name_index_survives_an_unrelated_registration() {
        let mut i = crate::runtime::Interpreter::new();
        i.run("sub alpha() { 1 }\nsub beta() { 2 }\n")
            .expect("setup program runs");

        // Fill the index for both base names.
        let alpha_before = i.fn_keys_for_base("alpha");
        let beta_before = i.fn_keys_for_base("beta");
        assert!(!alpha_before.is_empty(), "alpha is registered");
        assert!(!beta_before.is_empty(), "beta is registered");
        assert!(
            i.dispatch
                .fn_keys_by_base
                .contains_key(&crate::sym!("alpha"))
        );
        assert!(
            i.dispatch
                .fn_keys_by_base
                .contains_key(&crate::sym!("beta"))
        );

        // A registration that names only `alpha` evicts only `alpha`.
        i.invalidate_fn_resolution_for_keys([crate::sym!("GLOBAL::alpha/0")]);
        assert!(
            !i.dispatch
                .fn_keys_by_base
                .contains_key(&crate::sym!("alpha")),
            "the named base name is evicted"
        );
        assert!(
            i.dispatch
                .fn_keys_by_base
                .contains_key(&crate::sym!("beta")),
            "an unrelated base name survives"
        );

        // The wholesale form still drops everything, for a mutating site that
        // cannot say which keys it touched.
        i.invalidate_fn_resolution();
        assert!(
            i.dispatch.fn_keys_by_base.is_empty(),
            "the wholesale form clears the index"
        );

        // Refilling answers the same key sets as before the eviction.
        assert_eq!(&*i.fn_keys_for_base("alpha"), &*alpha_before);
        assert_eq!(&*i.fn_keys_for_base("beta"), &*beta_before);
    }

    /// `fn_resolve_gen` names the functions map's content, so it moves when —
    /// and only when — that map is written, and it comes *back* when a scope
    /// restore reinstalls a map the program has already run under (#8314).
    ///
    /// The generation-tagged memos (`fn_resolve_cache`,
    /// `multi_compiled_key_cache`, `multi_candidates_cache`,
    /// `declared_fn_cache`, `multi_fn_cache`) hang off exactly this value, so
    /// the round trip below is what lets an answer computed before a routine
    /// declared its inner `my sub` still be there after the routine returns.
    #[test]
    fn the_generation_names_the_map_and_returns_with_it() {
        let mut i = crate::runtime::Interpreter::new();
        i.run("sub alpha() { 1 }\n").expect("setup program runs");

        let base = i.caches.fn_resolve_gen;
        assert_eq!(
            base,
            i.types.routines().functions_version(),
            "the interpreter's generation mirrors the map's own stamp"
        );

        // An announcement with no write behind it changes nothing: the map is
        // the same map, so every memo over it is still good. (This is what
        // absorbs the sites that announce one registration twice.)
        i.invalidate_fn_resolution_for_keys([crate::sym!("GLOBAL::alpha/0")]);
        assert_eq!(i.caches.fn_resolve_gen, base, "no write, no new generation");

        // A routine scope installing a lexical sub: a real write, a new
        // generation.
        let snapshot = i.snapshot_routine_registry();
        let def = i
            .types.routines()
            .functions
            .get(&crate::sym!("GLOBAL::alpha"))
            .cloned()
            .expect("alpha is registered");
        i.types.routines_mut()
            .functions_mut()
            .insert(crate::sym!("GLOBAL::inner"), def);
        i.invalidate_fn_resolution_for_keys([crate::sym!("GLOBAL::inner")]);
        let inside = i.caches.fn_resolve_gen;
        assert_ne!(inside, base, "a write mints a fresh generation");

        // The routine returns. The restore puts the snapshot's own `Arc` back,
        // version and all.
        i.restore_routine_registry(snapshot);
        assert_eq!(
            i.caches.fn_resolve_gen, base,
            "the pre-excursion generation is live again"
        );
        assert!(
            !i.types.routines()
                .functions
                .contains_key(&crate::sym!("GLOBAL::inner")),
            "and it names the pre-excursion content"
        );
    }
}
