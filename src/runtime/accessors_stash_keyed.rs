//! Per-key package stash membership, shared by the whole-stash build
//! (`package_stash_value`) and the single-key read (`package_stash_symbol`)
//! (#9171).
//!
//! A package's symbols are flat qualified keys spread over the env, the `our`
//! store and the routine registries. Each `*_stash_member` helper here answers,
//! for ONE such key, which stash entry of a package it contributes. The whole
//! build runs them over every key of each store; the keyed read runs them only
//! over the keys `qualified_tail_index` names for the requested member, so both
//! agree by construction on what a key means.
use super::*;
use crate::value::ValueMap;

/// What one env key contributes to a package stash.
pub(super) enum EnvStashMember {
    /// The env value itself, under this stash key (overwrites an earlier entry).
    Value(String),
    /// A sub-package of the stash's package, named by this head component
    /// (only if no entry of that name exists yet).
    SubPackage(String),
}

impl Interpreter {
    /// The stash entry of `package_name` that the env key `key_s` contributes,
    /// after the hiding rules (`__mutsu_` markers, transitive-dependency hides,
    /// `my`-scoped items). `key_s` is the resolved key with any enum-bare prefix
    /// already unwrapped.
    // Cost: O(m), m = bytes of the key (a few set probes plus suffix matching).
    pub(super) fn env_stash_member(
        &self,
        key_s: &str,
        package_name: &str,
    ) -> Option<EnvStashMember> {
        // Internal bookkeeping markers use package-like separators (for
        // example, the inline-package prepass marker contains
        // `::Exporter::exported`). They must not appear as pseudo-package
        // members when a named package's stash is assembled.
        if key_s.starts_with("__mutsu_") {
            return None;
        }
        let is_global = Symbol::intern(package_name) == crate::symbol::wk::global_package();
        if (package_name == "MY" || is_global) && self.module.should_hide_from_my_global_stash(key_s) {
            return None;
        }
        // Skip env entries hidden from package stash lookups (transitive deps)
        if package_name != "MY" && !is_global && self.types.package_stash_hidden.contains(key_s) {
            return None;
        }
        // Skip my-scoped items (they should not appear in the package stash).
        // A lexical type is registered in the env under its source-facing
        // qualified name (`M::C`) but marked under its mangled registry
        // storage name (`M::C\0<decl-id>`), so the package-item marker alone
        // cannot identify this env entry.
        if self.types.is_my_scoped_package_item(key_s) || self.types.is_my_scoped_type_name(key_s) {
            return None;
        }
        // The program's `my subset` is a lexical of its file, not a member.
        if is_global {
            let registry = self.types.registry();
            if registry.subsets.contains_key(key_s) && registry.has_lexical_type_key_for(key_s) {
                return None;
            }
        }
        // GLOBAL's env scan sees the self-qualified mirror of a root
        // `our` (`GLOBAL::o` alongside bare `o`, see the `our_vars` loop
        // in `package_stash_value`) -- strip it so it is recognized as the
        // same symbol rather than a sub-package named literally "GLOBAL".
        let effective_key: &str = if is_global {
            key_s.strip_prefix("GLOBAL::").unwrap_or(key_s)
        } else {
            key_s
        };
        if let Some(stash_key) = crate::runtime::accessors_stash::sigil_leading_stash_member(effective_key, package_name) {
            return Some(EnvStashMember::Value(stash_key));
        }
        let rest = crate::runtime::accessors_stash::stash_member_tail(effective_key, package_name)?;
        if is_anon_declaration_key(rest) {
            return None;
        }
        // A member whose tail is itself qualified (`foo::bar` seen from
        // GLOBAL) does not name a symbol of THIS package -- it names a
        // symbol of a *sub-package*. The stash member is that
        // sub-package, exactly once, as a package value whose own
        // `.WHO` carries the members (`my $foo::bar = 1` gives
        // `OUR::.keys` == `(foo)` and `OUR::<foo>.WHO.keys` == `($bar)`,
        // not a flat `foo::bar` key).
        if let Some(head) = crate::runtime::accessors_stash::stash_tail_sub_package(rest) {
            // `__mutsu_constant_var::C` and similar internal markers
            // are qualified-looking but are not a real sub-package --
            // only GLOBAL's unconditional `stash_member_tail` match
            // makes them reach this branch at all.
            if head.is_empty() || crate::runtime::accessors_stash::env_tail_has_sigil(head) || head.starts_with("__mutsu_") {
                return None;
            }
            // A pseudo-package spelling kept in the env (`OUR::a`, the literal
            // key an `OUR::{"a"} = 1` store also keeps) names a symbol of the
            // current package, not a sub-package of GLOBAL called `OUR`
            // (#20913).
            if is_global && Self::is_pseudo_package_name(head) {
                return None;
            }
            // `class M::c2` inside `module M`: a name qualified with the
            // enclosing package's own name declares a plain member of it.
            if let Some(member) = self_qualified_member(rest, package_name) {
                return Some(EnvStashMember::Value(crate::runtime::accessors_stash::stash_symbol_key_from_env_tail(member)));
            }
            return Some(EnvStashMember::SubPackage(head.to_string()));
        }
        // GLOBAL is the root package: every flat env key would
        // otherwise pass through unconditionally (`stash_member_tail`
        // treats GLOBAL specially since there is no `GLOBAL::` prefix
        // to strip), which drags in dynamic variables (`$*CWD`),
        // compile-time magicals (`$?FILE`), POD markers (`$=pod`),
        // and internal bookkeeping keys. Real Raku keeps all of
        // those outside the user's own GLOBAL stash. A plain
        // lowercase bare name is a `my` lexical -- genuine `our`
        // scalars are already covered by the dedicated `our_vars` loop,
        // so this flat mirror would only be a harmless-but-wrong
        // duplicate at best.
        if is_global && !crate::runtime::accessors_stash::is_global_root_symbol(rest) {
            return None;
        }
        // A sigil-less `our constant` is mirrored in the env under the same
        // spelling as a scalar; it is a term, not `$name` (#11877).
        if Symbol::lookup(key_s).is_some_and(|sym| self.lexicals.our_table().is_term_key(sym)) {
            return Some(EnvStashMember::Value(term_stash_name(rest)));
        }
        // An enum's key is a term too: `M::ea` of `module M { enum E <ea> }`
        // is stored like a scalar but published as `ea` (#13448).
        if !is_global && self.types.is_enum_key_of_package(package_name, rest) {
            return Some(EnvStashMember::Value(rest.to_string()));
        }
        if self.lexicals.is_our_scalar_key(key_s) {
            return Some(EnvStashMember::Value(format!("${rest}")));
        }
        Some(EnvStashMember::Value(crate::runtime::accessors_stash::stash_symbol_key_from_env_tail(
            rest,
        )))
    }



    /// What a named (non-GLOBAL) package's `our`-store key `key` contributes
    /// to its stash. That store is where an `our` declared in a branch that
    /// never RAN is pre-installed (`EndWalker::install_our_symbol`). A term
    /// of a nested package (`outer::Inner::x`) contributes the sub-package
    /// `Inner`, never its own value under that name (#17475).
    // Cost: O(m), m = bytes of the key.
    pub(super) fn our_var_stash_member(
        &self,
        key: &str,
        package_name: &str,
    ) -> Option<EnvStashMember> {
        if key.starts_with("__mutsu_") {
            return None;
        }
        // A sigil-less `our constant` is a term: its stash name is the bare
        // spelling, not the `$`-scalar its store key looks like (#11877).
        if Symbol::lookup(key).is_some_and(|sym| self.lexicals.our_table().is_term_key(sym)) {
            let rest = crate::runtime::accessors_stash::stash_member_tail(key, package_name)?;
            // A term of a nested package (`outer::Inner::x`) makes that package
            // a member of this one (`Inner`), not the qualified name.
            if let Some(head) = crate::runtime::accessors_stash::stash_tail_sub_package(rest) {
                return (!head.is_empty() && !crate::runtime::accessors_stash::env_tail_has_sigil(head))
                    .then(|| EnvStashMember::SubPackage(head.to_string()));
            }
            return (!rest.is_empty()).then(|| EnvStashMember::Value(term_stash_name(rest)));
        }
        if let Some(stash_key) = crate::runtime::accessors_stash::sigil_leading_stash_member(key, package_name) {
            return Some(EnvStashMember::Value(stash_key));
        }
        let rest = crate::runtime::accessors_stash::stash_member_tail(key, package_name)?;
        if is_anon_declaration_key(rest) {
            return None;
        }
        if let Some(member) = self_qualified_member(rest, package_name) {
            return Some(EnvStashMember::Value(crate::runtime::accessors_stash::stash_symbol_key_from_env_tail(
                member,
            )));
        }
        if rest.is_empty() || crate::qualified::is_qualified(Symbol::intern(rest)) {
            return None;
        }
        if self.lexicals.is_our_scalar_key(key) {
            return Some(EnvStashMember::Value(format!("${rest}")));
        }
        Some(EnvStashMember::Value(crate::runtime::accessors_stash::stash_symbol_key_from_env_tail(
            rest,
        )))
    }

    /// The `GLOBAL` stash key of the `our` store key `key` when it is a root
    /// variable: `x` or `GLOBAL::x`. A store key written as `GLOBAL::GV` is
    /// marked a scalar under that spelling, which the member rule (it sees
    /// only the tail) cannot tell from a type name (#18835).
    // Cost: O(|key|).
    pub(super) fn root_our_stash_key(&self, key: &str, val: &Value) -> Option<String> {
        let bare = key.strip_prefix("GLOBAL::").unwrap_or(key);
        if bare.is_empty() || crate::qualified::is_qualified_str(bare) {
            return None;
        }
        // An uppercase bare key holding anything but a type object is a
        // scalar too (`our $OV`): only `GLOBAL::`-spelled writes are marked.
        let sigilless = !bare.starts_with(['$', '@', '%', '&', '*', '\\'])
            && !Symbol::lookup(key).is_some_and(|sym| self.lexicals.our_table().is_term_key(sym))
            && crate::runtime::term_names::term_spelling(bare).is_none();
        if sigilless
            && (self.lexicals.is_our_scalar_key(key)
                || self.lexicals.is_our_scalar_key(bare)
                || !matches!(val.view(), ValueView::Package(_)))
        {
            return Some(format!("${bare}"));
        }
        match self.our_var_stash_member(bare, "GLOBAL")? {
            EnvStashMember::Value(stash_key) => Some(stash_key),
            EnvStashMember::SubPackage(_) => None,
        }
    }



    /// The bare routine name (the stash key minus its `&`) that the routine
    /// registry key `key_s` contributes to `package_name`, or `None` when it
    /// contributes nothing. `split_signature` cuts a `name/signature` key at
    /// the `/` (the `functions` table); a proto key is taken whole.
    // Cost: O(m), m = bytes of the key (one `format!` for the `my`-scope probe).
    pub(super) fn routine_stash_member<'a>(
        &self,
        key_s: &'a str,
        package_name: &str,
        split_signature: bool,
    ) -> Option<&'a str> {
        // A top-level sub's registry key is always package-qualified
        // (`GLOBAL::name`), including at the root -- unlike a named
        // package, GLOBAL's `stash_member_tail` special-case returns the
        // whole key unconditionally (there is no `GLOBAL::` prefix to
        // require), so without stripping it here the tail would still
        // carry the self-qualification and get misread as a `::`-nested
        // sub-package name a few lines down, dropping the sub entirely.
        let package = Symbol::intern(package_name);
        let effective_key: &str = if package == crate::symbol::wk::global_package() {
            key_s.strip_prefix("GLOBAL::").unwrap_or(key_s)
        } else {
            key_s
        };
        // An `EXPORT::<tag>::...` registry key is a view of the module's
        // exports, never a member of the package it names.
        if effective_key.starts_with("EXPORT::")
            && package_name != "EXPORT"
            && !package_name.starts_with("EXPORT::")
        {
            return None;
        }
        let rest = crate::runtime::accessors_stash::stash_member_tail(effective_key, package_name)?;
        let base = if split_signature {
            rest.split('/').next().unwrap_or(rest)
        } else {
            rest
        };
        // `our sub M::o2` inside `module M` is the member whose name is the
        // literal `M::o2` (rakudo lists `&M::o2`): a qualifier equal to the
        // package's own last component is part of the name, not a sub-package.
        let self_qualified = package != crate::symbol::wk::global_package() && {
            let segments = crate::qualified::segments(crate::qualified::known_symbol(base));
            segments.len() == 2
                && segments[0].as_str() == crate::qualified::last_segment(package).as_str()
                && !segments[1].as_str().is_empty()
        };
        // No `:` at all, so in particular no `::` qualifier.
        // An operator's name carries its own colon (`infix:<graffiti>`): it is
        // a member of the package like any other routine.
        let operator_name = base.split_once(':').is_some_and(|(category, tail)| {
            matches!(
                category,
                "infix" | "prefix" | "postfix" | "circumfix" | "postcircumfix" | "term"
            ) && tail.starts_with(['<', '\u{ab}', '['])
        });
        if base.is_empty() || (base.contains(':') && !operator_name && !self_qualified) {
            return None;
        }
        // A routine the package's own module body imported is lexical to that
        // compunit, not a member of the package.
        if package != crate::symbol::wk::global_package()
            && self
                .module
                .module_body_import_aliases
                .contains(&crate::qualified::qualified(package, Symbol::intern(base)))
        {
            return None;
        }
        // Skip my-scoped subs (they should not appear in the package stash)
        let member = crate::qualified::qualified(package, Symbol::intern(base));
        if self.types.is_my_scoped_routine(member.as_str())
            && self.our_routine_behind_lexical(member).is_none()
        {
            return None;
        }
        Some(base)
    }


    /// The single stash entry `package::<key>` — exactly what
    /// `package_stash_value(package)` would hold under `key` — without
    /// materializing the rest of the stash.
    ///
    /// `Some(entry)` is the answer (`None` inside: no such member). The outer
    /// `None` means this read cannot be answered per key (a pseudo or built-in
    /// package, or a key that is not a sigiled member name) and the caller must
    /// build the whole stash.
    ///
    /// Registered routines own their `&` keys; other keys follow the whole
    /// build's env, export, our, enum order.
    // Cost: O(k + c), k = interned qualified names ending in the key's bare
    // name (`qualified_tail_index`), c = this routine's multi candidates;
    // plus O(e), e = the package's members, when it is an enum. O(1) for a
    // `$`/`@`/`%` key of GLOBAL (`global_stash_variable`); as `core_stash_member`
    // for `CORE` / `SETTING`.
    pub(crate) fn package_stash_symbol(&self, package: &str, key: &str) -> Option<Option<Value>> {
        let package_name = Self::normalize_stash_package(package);
        if self.lexicals.our_table().member_deleted(&package_name, key) {
            return Some(None);
        }
        if let Some(value) = self.lexicals.our_table().literal_member(&package_name, key) {
            return Some(Some(value.clone()));
        }
        // The core stash's entries are decided by the key alone (#17698).
        if matches!(package_name.as_str(), "CORE" | "SETTING") {
            return Some(self.core_stash_member(&package_name, key));
        }
        if key.starts_with(|c: char| c.is_alphabetic() || c == '_')
            && let Some(ty) = self.package_type_behind_lexical(crate::qualified::qualified_text(package_name.as_str(), key).as_str())
        {
            return Some(Some(Value::package(ty)));
        }
        if stash_needs_whole_build(package, &package_name) {
            // The root stash answers a sigiled `$x` / `@x` / `%x` key per key
            // too (#9171); every other whole-build package, and `GLOBAL`'s
            // routines and types, still build the stash.
            return (Symbol::intern(&package_name) == crate::symbol::wk::global_package())
                .then(|| self.global_stash_variable(package, key))
                .flatten();
        }
        let sigil = key.chars().next()?;
        if !matches!(sigil, '$' | '@' | '%' | '&') {
            return None;
        }
        let bare = &key[1..];
        // The index cuts a spelling at its first `/` and never records one
        // that is still qualified, so such a member name must take the whole
        // build to be found. Any `:` (a qualifier, or an operator name like
        // `&infix:<+>`) sends the key there too.
        if bare.is_empty() || bare.contains(':') || bare.contains('/') {
            return None;
        }
        let candidates = crate::qualified_tail_index::names_ending_in(bare);

        // A declared routine owns its `&name` stash entry. The env also holds
        // a first-class Sub for lexical lookup, but that value may have
        // captured the declaring frame's callable-kind marker, and a proto
        // dispatcher built there has only the bare name. Serve the registered
        // package-qualified routine instead, as the whole-stash path does.
        if sigil == '&' {
            let registry = self.types.routines();
            for &name in &candidates {
                if let Some(def) = registry.functions.get(&name)
                    && self.routine_stash_member(name.as_str(), &package_name, true) == Some(bare)
                {
                    let qualified = crate::qualified::qualified(def.package, def.name);
                    return Some(Some(self.resolve_code_var(qualified.as_str())));
                }
            }
            for &name in &candidates {
                if let Some(def) = registry.proto_functions.get(&name)
                    && self.routine_stash_member(name.as_str(), &package_name, false) == Some(bare)
                {
                    let qualified = crate::qualified::qualified(def.package, def.name);
                    return Some(Some(self.resolve_code_var(qualified.as_str())));
                }
            }
            // An `our token` is a member as an `our sub` is.
            for &name in &candidates {
                if registry.our_tokens.contains(&name)
                    && self.routine_stash_member(name.as_str(), &package_name, true) == Some(bare)
                {
                    return Some(Some(self.resolve_code_var(name.as_str())));
                }
            }
            // An `our sub` another thread declared lives only in the world
            // table (ADR-17216); the whole-stash build lists it too.
            drop(registry);
            for (name, def) in self.published_routines_not_local(Some(&candidates)) {
                if self.routine_stash_member(name.as_str(), &package_name, true) == Some(bare) {
                    let qualified = crate::qualified::qualified(def.package, def.name);
                    return Some(Some(self.resolve_code_var(qualified.as_str())));
                }
            }
        }

        // 1. The env (the first tier for keys without a declared routine).
        //    A sigiled key never names a sub-package, so only `Value` counts.
        for &name in &candidates {
            let Some(value) = self.env.overlay_get_sym(name) else {
                continue;
            };
            if let Some(EnvStashMember::Value(stash_key)) =
                self.env_stash_member(name.as_str(), &package_name)
                && stash_key == key
            {
                return Some(Some(value.clone()));
            }
        }
        // 2. Code-valued `our constant &alias is export(...)` declarations.
        // A term export is recorded under its term key (#9962).
        let term_key = crate::runtime::term_names::term_key(key);
        if let Some(vars) = self.module.world.exported_vars.read().get(package_name.as_str())
            && let Some(export_name) = [key, term_key.as_str()]
                .into_iter()
                .find(|name| vars.contains_key(*name))
            && let Some(value) = self.exported_var_value(&package_name, export_name)
        {
            return Some(Some(value));
        }
        // 3. The `our` store.
        for &name in &candidates {
            let Some(value) = self.get_our_var(name.as_str()) else {
                continue;
            };
            // A nested package's term names a sub-package here, whose value
            // is not this one (#17475); only a direct member counts.
            if let Some(EnvStashMember::Value(stash_key)) =
                self.our_var_stash_member(name.as_str(), &package_name)
                && stash_key == key
            {
                return Some(Some(value.clone()));
            }
        }
        // 4. Enum members.
        if let Some(member) = self.types.enum_variant_value(&package_name, key) {
            return Some(Some(member));
        }
        // The remaining stores (classes, roles, the `EXPORT` member) only ever
        // contribute unsigiled keys.
        Some(None)
    }

    /// `GLOBAL::<$x>` / `<@x>` / `<%x>`: the one entry the root stash would
    /// hold under a sigiled variable `key`, without scanning the env and the
    /// `our` store (#9171). `None` when this read cannot be answered per key
    /// (a routine or type key, an operator-shaped name) and the caller builds
    /// the whole stash.
    ///
    /// The whole build gets a sigiled key from exactly three stores, in this
    /// order: the `our` store (first entry wins), the env plus the modules'
    /// top-level package symbols (overwrites), and the exported variables
    /// (never overwrites). A root symbol is spelled bare (`x`), self-qualified
    /// (`GLOBAL::x`) or with its sigil (`@x`), so those spellings are the
    /// only keys that can contribute; each goes through the same membership
    /// helper the whole build runs. The routine, class, role and package loops
    /// only publish unsigiled and `&` members.
    // Cost: O(1): four spellings, each a hashed probe plus `env_stash_member`'s
    // O(|key|) rules. Debug builds also check the answer against the whole
    // stash.
    fn global_stash_variable(&self, package: &str, key: &str) -> Option<Option<Value>> {
        let sigil = key.chars().next()?;
        if !matches!(sigil, '$' | '@' | '%') {
            return None;
        }
        let bare = &key[1..];
        if bare.is_empty() || bare.contains(':') || bare.contains('/') {
            return None;
        }
        let global_bare = format!("GLOBAL::{bare}");
        let global_key = format!("GLOBAL::{key}");
        let spellings: [&str; 4] = [bare, global_bare.as_str(), key, global_key.as_str()];
        let found = self.global_stash_variable_in(&spellings, key);
        #[cfg(debug_assertions)]
        if global_stash_check_enabled() {
            // The per-key answer must agree with the whole build (presence).
            // Off by default (it builds the whole stash on every read); run
            // the suite with `MUTSU_CHECK_GLOBAL_STASH=1` to verify it.
            let whole = self.package_stash_value_ref(package);
            let expected = match whole.view() {
                ValueView::Instance { attributes, .. } => {
                    attributes.as_map().get(crate::sym!("symbols")).and_then(|sym| match sym.view() {
                        ValueView::Hash(map) => map.get(key).cloned(),
                        _ => None,
                    })
                }
                _ => None,
            };
            debug_assert_eq!(
                found.is_some(),
                expected.is_some(),
                "GLOBAL::<{key}>: keyed read and whole stash disagree on presence"
            );
        }
        #[cfg(not(debug_assertions))]
        let _ = package;
        Some(found)
    }


    /// [`Self::global_stash_variable`]'s lookup over the candidate spellings.
    // Cost: O(1) (see above).
    fn global_stash_variable_in(&self, spellings: &[&str; 4], key: &str) -> Option<Value> {
        // 2. (overwrites 1.) The env, then the modules' top-level symbols an
        // env key of the same name shadows.
        for spelling in spellings {
            let Some(sym) = Symbol::lookup(spelling) else {
                continue;
            };
            // A `GLOBAL::`-spelled store is the variable's one home: the env
            // copy of the frame that wrote it goes stale once a routine
            // writes or binds it (#18835), so step 1 answers it.
            if spelling.starts_with("GLOBAL::") && self.get_our_var(spelling).is_some() {
                continue;
            }
            let value = self.env.overlay_get_sym(sym).or_else(|| {
                self.module
                    .module_toplevel
                    .package_symbols
                    .get(&sym)
                    .filter(|_| !self.env.contains_key_sym(sym))
            });
            let Some(value) = value else { continue };
            if let Some(EnvStashMember::Value(stash_key)) =
                self.env_stash_member(spelling, "GLOBAL")
                && stash_key == key
            {
                return Some(value.clone());
            }
        }
        // 1. The `our` store: a root `our` lives in a shared cell under
        // `GLOBAL::x`, which the stash entry publishes in place of the mirror.
        for spelling in spellings {
            let Some(val) = self.get_our_var(spelling) else {
                continue;
            };
            let effective = spelling.strip_prefix("GLOBAL::").unwrap_or(spelling);
            // The same member rule the whole stash applies: a root `our`
            // scalar's bare store key (`GV`) is `$GV`, not a type name (#18835).
            if self.root_our_stash_key(spelling, &val).as_deref() != Some(key) {
                continue;
            }
            let global = crate::qualified::qualified(
                crate::sym!("GLOBAL"),
                Symbol::intern(effective),
            );
            return Some(match self.env.get(global.as_str()) {
                Some(cell) if cell.is_container_ref() => cell.clone(),
                _ => val.clone(),
            });
        }
        // 3. Exported variables of the root.
        let term_key = crate::runtime::term_names::term_key(key);
        if let Some(vars) = self.module.world.exported_vars.read().get("GLOBAL")
            && let Some(export_name) = [key, term_key.as_str()]
                .into_iter()
                .find(|name| vars.contains_key(*name))
            && let Some(value) = self.exported_var_value("GLOBAL", export_name)
        {
            return Some(value);
        }
        None
    }

    /// `package::<key>` as a one-entry stash (empty when there is no such
    /// member), ready for the ordinary `Index` read, paired with whether the
    /// member was found — or `None` when the read needs the whole stash (see
    /// [`Self::package_stash_symbol`]).
    // Cost: as `package_stash_symbol`.
    pub(crate) fn package_stash_keyed_value(
        &self,
        package: &str,
        key: &str,
    ) -> Option<(Value, bool)> {
        let entry = self.package_stash_symbol(package, key)?;
        let found = entry.is_some();
        let mut symbols = ValueMap::default();
        if let Some(value) = entry {
            symbols.insert(key.to_string(), value);
        }
        Some((Self::make_stash_instance(package, symbols), found))
    }
}

/// The stash name of the constant whose store key ends in `rest`: `x` for the
/// `\x` of one that has an `our $x` beside it.
// Cost: O(|rest|).
fn term_stash_name(rest: &str) -> String {
    rest.strip_prefix(crate::term_names::TERM_PREFIX)
        .unwrap_or(rest)
        .to_string()
}

/// Whether a stash member tail `key` (the key past the listed package)
/// is the registry name of an anonymous declaration: an unnamed one's `__ANON_<KIND>_<n>__` marker
/// (`class { }`, `role { }`), or a named `anon class Foo { }`'s
/// NUL-mangled site name. Rakudo installs an anonymous package nowhere,
/// so no stash lists it (#21636).
// Cost: O(|key|); a key holding `__ANON_` also walks its memoized
// package ancestors, O(s), s = segments.
pub(super) fn is_anon_declaration_key(key: &str) -> bool {
    key.contains('\u{0}')
        || (key.contains("__ANON_")
            && crate::qualified::package_ancestors(Symbol::intern(key)).any(|name| {
                crate::value::is_internal_anon_type_name(
                    crate::qualified::last_segment(name).as_str(),
                )
            }))
}

/// `c2` of `rest` = `M::c2` when `M` is the last component of the package
/// `package_name` being listed (`M`, `Outer::M`): rakudo resolves such a
/// qualified declaration against the enclosing package.
// Cost: O(|rest| + |package|).
pub(super) fn self_qualified_member(rest: &str, package_name: &str) -> Option<&'static str> {
    let rest_sym = Symbol::intern(rest);
    if !crate::qualified::is_qualified(rest_sym) {
        return None;
    }
    let segments = crate::qualified::segments(rest_sym);
    let [head, tail] = segments else {
        return None;
    };
    let own = crate::qualified::last_segment(Symbol::intern(package_name));
    (head.as_str() == own.as_str() && !tail.as_str().is_empty()).then(|| tail.as_str())
}

/// Whether `package_name`'s stash is assembled by a rule other than the
/// per-key membership above (a pseudo-package, a built-in, an `EXPORT`
/// view, or the root), so a single key cannot be answered by probing.
fn stash_needs_whole_build(package: &str, package_name: &str) -> bool {
    package_name.is_empty()
        || matches!(package_name, "GLOBAL" | "PROCESS" | "Bool" | "MY")
        || package_name == "EXPORT::all"
        || package_name.ends_with("::EXPORT::all")
        || crate::runtime::accessors_stash::package_export_tag_parts(package).is_some()
        || crate::runtime::accessors_stash::package_export_module(package_name).is_some()
}

/// Whether debug builds check the per-key `GLOBAL` stash read against the
/// whole stash (`MUTSU_CHECK_GLOBAL_STASH`).
#[cfg(debug_assertions)]
fn global_stash_check_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var_os("MUTSU_CHECK_GLOBAL_STASH").is_some())
}

impl crate::runtime::type_state::TypeState {
    /// Whether `key` is a key of the enum `package_name` itself, or of an enum
    /// declared directly in the package `package_name`.
    // Cost: O(e * v), e = declared enums, v = their keys; only for a
    // sigil-less env key of a named package's stash.
    fn is_enum_key_of_package(&self, package_name: &str, key: &str) -> bool {
        self.registry().enum_types.iter().any(|(enum_name, variants)| {
            let owner = crate::qualified::package_parent(Symbol::intern(enum_name));
            (enum_name == package_name || owner.is_some_and(|o| o.as_str() == package_name))
                && variants.iter().any(|(name, _)| name == key)
        })
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Whether the sigil-less store key `key` (`Pkg::Baz`) holds a `$` scalar
    /// rather than a term of the same spelling (#17364).
    // Cost: O(1).
    pub(crate) fn is_our_scalar_key(&self, key: &str) -> bool {
        Symbol::lookup(key).is_some_and(|sym| self.our_table().is_scalar_key(sym))
    }
}
