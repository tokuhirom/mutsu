use super::dispatch_key;
use super::*;
use crate::symbol::Symbol;

/// Monotonic counter stamped onto every `FunctionDef` at registration time to
/// record declaration order. Two consumers rely on it:
///
/// - Rakudo breaks an equal-length Longest-Token-Match tie between proto
///   `token`/`rule` candidates by declaration order, so the resolver sorts
///   sym-variant candidates by this value instead of alphabetically.
/// - Rakudo breaks an equal-*narrowness* multi-dispatch tie by declaration
///   order too (`multi f(:$a)` before `multi f(Str :$a)` wins `f(a => "x")`),
///   so `sort_candidates_by_specificity` uses it as its final key.
///
/// The counter is global rather than per-`(package, name)`: only the relative
/// order *within* one candidate set matters, and every candidate of a set is
/// registered by the same top-to-bottom pass over its unit.
static NEXT_DECL_ORDER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);

/// Take the next declaration-order stamp. Called from every `FunctionDef`
/// construction site in the registration paths.
pub(crate) fn next_decl_order() -> u64 {
    NEXT_DECL_ORDER.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
}

/// The stamp the next registration takes: a routine registered from now on has
/// a `decl_order` at or above it.
// Cost: O(1).
pub(crate) fn peek_decl_order() -> u64 {
    NEXT_DECL_ORDER.load(std::sync::atomic::Ordering::Relaxed)
}

impl Interpreter {
    pub(crate) const LAZY_GATHER_TAKE_LIMIT_SIGNAL: &str =
        "__mutsu_lazy_gather_take_limit_reached__";


    pub(crate) fn resolve_function(&self, name: &str) -> Option<Arc<FunctionDef>> {
        // An attribute-twigil name (`!pGExpr`, `.x`) is never a routine's:
        // a by-name `&!attr` read reaches here only after the attribute
        // itself missed, and every probe below would come back empty -- the
        // multi-candidate check by walking the whole functions map, since a
        // name no routine has never earns a base-name index entry
        // (ADR-12529 phase 2 profile: ~180k instructions per FunctionalParsers
        // `&!pGExpr` read).
        if Symbol::lookup(name)
            .is_some_and(|s| s.flags() & crate::symbol::flags::ATTR_TWIGIL_ENV_KEY != 0)
        {
            return None;
        }
        if crate::qualified::is_qualified_str(name) {
            // Try direct lookup first
            if let Some(def) = self
                .types.routines()
                .functions
                .get(&Symbol::intern(name))
                .cloned()
            {
                return Some(def);
            }
            // If not found, try qualifying with the current package prefix
            // when the prefix package is visible in the current scope.
            if !self.current_package_is_global_name() {
                let prefix_visible = if let Some((pkg_prefix, _)) =
                    crate::qualified::split_qualified(crate::qualified::known_symbol(name))
                        .map(|(head, tail)| (head.as_str(), tail.as_str()))
                {
                    self.env.get(pkg_prefix).is_some()
                        || self
                            .env
                            .get(self.current_package_qualified(pkg_prefix))
                            .is_some()
                } else {
                    false
                };
                if prefix_visible {
                    let qualified = self.current_package_qualified(name).to_string();
                    if let Some(def) = self
                        .types.routines()
                        .functions
                        .get(&Symbol::intern(&qualified))
                        .cloned()
                    {
                        return Some(def);
                    }
                }
            }
            // `A::create` in `module CP` is `CP::A::create`, and a lexical
            // class keeps its routines under its storage name (#24794).
            let full = self.lexical_routine_key(name)?;
            return self.types.routines().functions.get(&full).cloned();
        }
        // A compunit-private top-level routine of the unit currently executing
        // wins over any package entry: it is a lexical of that compunit, and
        // the shared registry may well hold an unrelated same-named routine
        // belonging to the scope that loaded it. See
        // `runtime/unit_private_routines.rs`.
        // The executing package's own routine is an inner lexical (#19979).
        if let Some(def) =
            self.own_package_routine_over_unit_private(name, crate::qualified::known_symbol(name))
        {
            return Some(def);
        }
        if let Some(def) = self.unit_private_routine(name) {
            return Some(def);
        }
        let cur_pkg = self.current_package();
        // Innermost package first, then each enclosing one, ending at GLOBAL.
        // Skip this exact (arity-less) match entirely when a multi candidate
        // is also registered under this base name: it is only a trustworthy
        // match for an ordinary plain `sub`, and a multi candidate is always
        // registered under an arity/type-suffixed key, never this bare one —
        // the same reasoning, and the same bug this guards against, as
        // `resolve_function_with_types` in `dispatch_resolve.rs` (#7539).
        // Without it, `&to-toml` resolved from inside `Config::TOML::Dumper`
        // (which declares only `multi sub to-toml`) picked up an unrelated,
        // later-loaded compunit's plain exported `sub to-toml`, because both
        // ended up sharing a base name once mutsu's per-compunit lexical
        // scoping collapsed them into the same package bucket.
        if self.has_multi_candidates_unindexed(name) {
            return None;
        }
        for pkg in self.bare_name_packages_syms().iter() {
            let Some(key) = dispatch_key::qualified_lookup(pkg.as_str(), name) else {
                continue;
            };
            if let Some(def) = self.types.routines().functions.get(&key).cloned() {
                // A prelude splice is registered under `GLOBAL::` for every
                // package to reach, but is lexical to the compunits it was
                // spliced into — see `prelude_visible_here`.
                if !self.prelude_visible_here(key) || !self.module_routine_visible_here(key) {
                    continue;
                }
                return Some(def);
            }
        }
        // A module's tagged export (`sub foo is export(:tag)`) that the importing
        // program did not request is hidden by renaming `GLOBAL::foo` to
        // `MOD::foo` (see the hide step in `runtime_module.rs`). But MOD's own
        // routines — a grammar action method running under `MOD::Grammar`, or an
        // ordinary method of `MOD::SomeClass` — still refer to `foo` by its bare
        // name and relied on the now-removed GLOBAL entry. Restore visibility by
        // walking up the enclosing namespace of the code that is running: the
        // current package (set to the grammar's package during action dispatch)
        // and the invocant's class (ordinary method bodies run under GLOBAL, so
        // `self`'s class is the only module signal available). For each ancestor
        // namespace that is a loaded module owning an export of this name,
        // resolve `MOD::foo`. This fires only for genuinely-hidden owned exports,
        // so an unrelated `Foo::bar` in a sibling package block is never
        // spuriously resolved.
        if !self.module.world.module_owned_exports.read().is_empty() {
            if let Some(def) = self.resolve_hidden_owned_export(&cur_pkg, name) {
                return Some(def);
            }
            let self_value = self.frame_invocant();
            if let Some(ValueView::Instance { class_name, .. }) =
                self_value.as_ref().map(Value::view)
            {
                let cn = class_name.resolve();
                if let Some(def) = self.resolve_hidden_owned_export(&cn, name) {
                    return Some(def);
                }
            }
        }
        None
    }

    /// Walk up the namespace segments of `context` looking for a loaded module
    /// that owns an export named `name`, and return the hidden `MOD::name`
    /// routine if one is registered. See `resolve_function`.
    fn resolve_hidden_owned_export(&self, context: &str, name: &str) -> Option<Arc<FunctionDef>> {
        let mut probe = context;
        loop {
            if self
                .module
                .world.module_owned_exports.read()
                .get(probe)
                .is_some_and(|owned| owned.contains_key(name))
                && let Some(def) = dispatch_key::qualified_lookup(probe, name)
                    .and_then(|key| self.types.routines().functions.get(&key).cloned())
            {
                return Some(def);
            }
            // A package name with no `:` has no outer package to try.
            if !probe.as_bytes().contains(&b':') {
                return None;
            }
            match crate::qualified::split_qualified(crate::qualified::known_symbol(probe))
                .map(|(head, tail)| (head.as_str(), tail.as_str()))
            {
                Some((outer, _)) => probe = outer,
                None => return None,
            }
        }
    }

    /// Register a token/rule/regex candidate `name` in `package`.
    pub(super) fn insert_token_def_in(
        &mut self,
        package: &str,
        name: &str,
        mut def: FunctionDef,
        multi: bool,
    ) {
        let key = dispatch_key::qualified_intern(package, name);
        // Stamp declaration order: grammar bodies register their `token`s
        // top-to-bottom, so a monotonic counter captures declaration order,
        // which is Rakudo's tie-break for an equal-length LTM tie between
        // proto candidates (`token pp:sym<**>` before `token pp:sym<m>`).
        //
        // Re-registering the one candidate a key holds keeps its stamp: a
        // grammar that is composed twice (its hoisted shell, then the real
        // declaration) re-runs only its nearest role's body, and a fresh stamp
        // would move that role's candidates behind those of the roles it
        // composes -- the reverse of rakudo's nearest-first order
        // (Lingua::NumericWordForms' `sym<Armenian>` lost its tie to the base
        // role's `sym<General>`).
        def.decl_order = (!multi)
            .then(|| self.types.token_key_decl_order_sym(key))
            .filter(|&order| order != u64::MAX)
            .unwrap_or_else(next_decl_order);
        crate::runtime::regex::regex_dynparams::resolve_rule_routine_reads(
            &mut def.body,
            package,
            name,
        );
        crate::runtime::regex::regex_dynparams::note_token_def_params(&def.param_defs);
        crate::runtime::regex::regex_qq_token_scope::note_token_def_qq_thunks(&def.body);
        crate::runtime::regex::regex_grammar_method::note_rule_name(name);
        self.types.note_rule_package(package);
        crate::runtime::regex::regex_dynparams::note_token_def_routine_reads(&def.body);
        let def = std::sync::Arc::new(def);
        if multi {
            std::sync::Arc::make_mut(&mut self.types.routines_mut().token_defs)
                .entry(key)
                .or_default()
                .push(def.clone());
        } else {
            std::sync::Arc::make_mut(&mut self.types.routines_mut().token_defs)
                .insert(key, vec![def.clone()]);
        }
        // A package's rule is world state: every thread can call it (ADR-17216).
        self.publish_world_token(package, key, def, multi);
        // Regex parses may fold token bodies in (parse_combined_class); a new /
        // redefined token must invalidate those cached parses.
        crate::runtime::regex_parse::TOKEN_DEFS_GEN
            .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        crate::runtime::token_scope_stamps::note_scope_changed(Symbol::intern(package));
    }








    /// The walk behind [`Self::resolve_token_defs`], which memoizes it
    /// (`token_defs_memo`).
    // Cost: O(m*v), m = MRO length of the current package, v = proto
    // variants of the name.
    pub(super) fn resolve_token_defs_uncached(
        &self,
        name: &str,
    ) -> Option<Vec<std::sync::Arc<FunctionDef>>> {
        if crate::qualified::is_qualified_str(name) {
            let identity = self.qualified_token_identity(Symbol::intern(name));
            let name = identity.as_str();
            let mut defs = Vec::new();
            if let Some(exact) = self.types.routines().token_defs.get(&Symbol::intern(name)) {
                defs.extend(exact.clone());
            }
            for &key in self.types.proto_variant_keys_sorted(name).iter() {
                if let Some(sym_defs) = self.types.routines().token_defs.get(&key) {
                    defs.extend(sym_defs.clone());
                }
            }
            // Walk the MRO of the package part, merging proto candidates from
            // every ancestor (dedup by candidate identity, derived-first).
            if let Some((pkg, token_name)) =
                crate::qualified::split_qualified(crate::qualified::known_symbol(name))
            {
                let (pkg, token_name) = (pkg.as_str(), token_name.as_str());
                let mut seen: std::collections::HashSet<String> = defs
                    .iter()
                    .map(|d| token_def_identity(d.name.as_str(), token_name))
                    .collect();
                let token_sym = Symbol::intern(token_name);
                let mut before = 0;
                for ancestor in self.types.mro_readonly(pkg) {
                    if ancestor != pkg {
                        before = defs.len();
                        self.types.collect_token_defs_for_scope_dedup(
                            &ancestor, token_name, &mut defs, &mut seen,
                        );
                    }
                    if defs.len() == before
                        && self
                            .types
                            .scope_has_public_method(Symbol::intern(&ancestor), token_sym)
                    {
                        break; // it overrides the rules behind it (#25591)
                    }
                }
            }
            return if defs.is_empty() { None } else { Some(defs) };
        }
        // A running block's own `my regex` is nearer than any package's rule.
        if let Some(defs) = self.scoped_rule_defs(name) {
            return Some(defs);
        }
        let mut defs = Vec::new();
        // Check current package and its MRO, merging proto candidates.
        let mut seen: std::collections::HashSet<String> = std::collections::HashSet::new();
        let scopes_to_check = self.types.mro_readonly(&self.current_package());
        let name_sym = Symbol::intern(name);
        for scope in &scopes_to_check {
            let before = defs.len();
            self.types.collect_token_defs_for_scope_dedup(scope, name, &mut defs, &mut seen);
            if defs.len() == before
                && self
                    .types
                    .scope_has_public_method(Symbol::intern(scope), name_sym)
            {
                break; // a method overrides the rules behind it (#25591)
            }
        }
        // A `my token` declared in a package body is registered under that
        // package, but a method call does not switch `current_package`, so a
        // method of the package (or of a class nested in it) would miss it.
        // Look where the executing routine was written, then outward through
        // the enclosing packages — the lexical scopes that body can see
        // (Getopt::Long's `class Option` checks names against the
        // `my rule name` of its enclosing unit). A statement of the body itself
        // runs in no routine: the package is the current one.
        if defs.is_empty() {
            let written_in = self
                .routine_stack_top()
                .map_or_else(|| self.current_package_sym(), |frame| frame.package);
            let mut seen = std::collections::HashSet::new();
            for scope in crate::qualified::package_ancestors(written_in) {
                // The body's lexical rules (a class body's `my token`,
                // `crate::runtime::lexical_tokens`) are in scope where its
                // methods were written.
                self.types.collect_lexical_token_defs(scope.as_str(), name, &mut defs, &mut seen);
                if defs.is_empty() {
                    self.types.collect_token_defs_for_scope(scope.as_str(), name, &mut defs);
                }
                if !defs.is_empty() {
                    break;
                }
            }
        }
        // Also check GLOBAL
        if defs.is_empty() {
            self.types.collect_token_defs_for_scope("GLOBAL", name, &mut defs);
        }
        if defs.is_empty() { None } else { Some(defs) }
    }

    /// [`Self::has_proto_token`] without its memo (`proto_token_memo.rs`).
    // Cost: O(m), m = the current package's MRO length (a qualified name:
    // its package's), one `proto_tokens` probe per ancestor.
    pub(super) fn has_proto_token_uncached(&self, name: &str) -> bool {
        if crate::qualified::is_qualified_str(name) {
            if self.types.routines().proto_tokens.contains(name) {
                return true;
            }
            // Walk MRO for qualified names
            if let Some((pkg, token_name)) =
                crate::qualified::split_qualified(crate::qualified::known_symbol(name))
            {
                let (pkg, token_name) = (pkg.as_str(), token_name.as_str());
                for ancestor in self.types.mro_readonly(pkg) {
                    if ancestor == pkg {
                        continue;
                    }
                    if self.types.routines().proto_tokens.contains(
                        &crate::qualified::qualified_text(&ancestor, token_name)
                            .as_str()
                            .to_string(),
                    ) {
                        return true;
                    }
                }
            }
            return false;
        }
        // Check current package MRO
        for scope in self.types.mro_readonly(&self.current_package()) {
            if self.types.routines().proto_tokens.contains(
                &crate::qualified::qualified_text(&scope, name)
                    .as_str()
                    .to_string(),
            ) {
                return true;
            }
        }
        self.types.routines()
            .proto_tokens
            .contains(&format!("GLOBAL::{}", name))
    }
}

pub(crate) fn is_stub_method_body(body: &[Stmt]) -> bool {
    let filtered: Vec<_> = body.iter().filter(|s| !s.is_marker()).collect();
    filtered.len() == 1
        && matches!(
            filtered[0],
            Stmt::Expr(Expr::Call { name, .. })
                if crate::ast::stub::is_marker(name.as_str())
        )
}

pub(crate) fn token_def_identity(def_name: &str, token_name: &str) -> String {
    if def_name
        .strip_prefix(token_name)
        .is_some_and(|rest| rest.starts_with(":sym"))
    {
        def_name.to_string()
    } else {
        token_name.to_string()
    }
}

impl crate::runtime::type_state::TypeState {
    /// The lowest declaration order among the candidates registered under one
    /// `token_defs` key — Rakudo's LTM tie-break. Takes the key as a `Symbol`
    /// because that is how `token_defs` is keyed, so a scan never re-interns a
    /// key it just read out of the map.
    pub(crate) fn token_key_decl_order_sym(&self, key: Symbol) -> u64 {
        self.routines()
            .token_defs
            .get(&key)
            .and_then(|defs| defs.iter().map(|d| d.decl_order).min())
            .unwrap_or(u64::MAX)
    }

    /// Collect token defs for `name` in `scope`, deduplicating by candidate
    /// identity (the bare `name` for an exact def, `name:sym<X>` for a proto
    /// candidate) across successive calls via `seen`. Walking an MRO with this
    /// merges proto candidates from every class — a derived grammar that adds
    /// `rule statement:sym<repeat>` keeps the base grammar's candidates — while
    /// a same-identity redefinition in a more-derived class still overrides its
    /// ancestor's (first hit wins).
    pub(crate) fn collect_token_defs_for_scope_dedup(
        &self,
        scope: &str,
        name: &str,
        defs: &mut Vec<std::sync::Arc<FunctionDef>>,
        seen: &mut std::collections::HashSet<String>,
    ) {
        let exact_key = crate::qualified::qualified_text(scope, name)
            .as_str()
            .to_string();
        if !seen.contains(name)
            && let Some(exact) = self.routines().token_defs.get(&Symbol::intern(&exact_key))
        {
            defs.extend(exact.clone());
            seen.insert(name.to_string());
        }
        let scope_prefix_len = scope.len() + 2;
        for &key in self.proto_variant_keys_sorted(&exact_key).iter() {
            let identity = &key.as_str()[scope_prefix_len..];
            if seen.contains(identity) {
                continue;
            }
            if let Some(sym_defs) = self.routines().token_defs.get(&key) {
                defs.extend(sym_defs.clone());
                seen.insert(identity.to_string());
            }
        }
    }

    pub(crate) fn collect_token_defs_for_scope(
        &self,
        scope: &str,
        name: &str,
        defs: &mut Vec<std::sync::Arc<FunctionDef>>,
    ) {
        let exact_key = crate::qualified::qualified_text(scope, name)
            .as_str()
            .to_string();
        if let Some(exact) = self.routines().token_defs.get(&Symbol::intern(&exact_key)) {
            defs.extend(exact.clone());
        }
        for &key in self.proto_variant_keys_sorted(&exact_key).iter() {
            if let Some(sym_defs) = self.routines().token_defs.get(&key) {
                defs.extend(sym_defs.clone());
            }
        }
    }

    /// Get parent class names without requiring &mut self (no MRO caching).
    pub(crate) fn class_parents_readonly(&self, class_name: &str) -> Vec<String> {
        if let Some(class_def) = self.registry().classes.get(class_name) {
            if !class_def.mro.is_empty() {
                return class_def.mro.iter().map(|s| s.resolve()).collect();
            }
            return class_def.parents.clone();
        }
        vec![]
    }

    /// Walk MRO (read-only) collecting ancestor names.
    pub(crate) fn mro_readonly(&self, class_name: &str) -> Vec<String> {
        // Fast path: when the registry already holds the precomputed C3 MRO it
        // *is* the full ancestor list in order (its first element is the class
        // itself). The BFS below would only re-derive exactly that — and worse,
        // it calls `class_parents_readonly` per node, each of which clones the
        // whole `class_def.mro`, so the walk is O(N^2) string clones for an
        // N-deep hierarchy. `mro_readonly` runs on hot paths (constructor
        // BUILD/TWEAK/smiley probes, dispatch), so return the cached MRO with a
        // single clone instead. Equivalence: the BFS seeds `result` with
        // `[class_name]`, the first pop expands `class_parents_readonly(class_name)
        // == class_def.mro`, and every later node is already visited, so the
        // result is exactly `class_def.mro`.
        if let Some(class_def) = self.registry().classes.get(class_name)
            && !class_def.mro.is_empty()
        {
            return class_def.mro.iter().map(|s| s.resolve()).collect();
        }
        // Fallback: built-in/unregistered classes, or a registered class whose
        // MRO has not been computed yet (parents-only walk).
        let mut result = vec![class_name.to_string()];
        let mut visited = std::collections::HashSet::new();
        visited.insert(class_name.to_string());
        let mut queue = vec![class_name.to_string()];
        while let Some(current) = queue.pop() {
            for parent in self.class_parents_readonly(&current) {
                if visited.insert(parent.clone()) {
                    result.push(parent.clone());
                    queue.push(parent);
                }
            }
        }
        result
    }

    /// [`Self::mro_readonly`] as interned names. A registered class hands back
    /// its cached C3 MRO itself (an `Arc` clone), where `mro_readonly` copied
    /// every name into a fresh `String` -- one allocation per ancestor, on paths
    /// like the per-store attribute type-constraint lookup.
    // Cost: O(1) for a registered class with a computed MRO; O(d) otherwise,
    // d = ancestors (the `mro_readonly` walk, interned).
    pub(crate) fn mro_syms_readonly(&self, class_name: &str) -> std::sync::Arc<[Symbol]> {
        if let Some(class_def) = self.registry().classes.get(class_name)
            && !class_def.mro.is_empty()
        {
            return class_def.mro.clone();
        }
        self.mro_readonly(class_name)
            .iter()
            .map(|name| Symbol::intern(name))
            .collect()
    }
}
