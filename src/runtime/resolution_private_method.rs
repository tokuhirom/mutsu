use super::*;
use crate::type_id::TypeId;

impl Interpreter {

    pub(super) fn resolve_private_method_with_owner(
        &mut self,
        class_name: &str,
        owner_class: &str,
        method_name: &str,
        arg_values: &[Value],
    ) -> Result<Option<(String, MethodDef)>, RuntimeError> {
        let role_bindings = self.types.registry().get_role_param_bindings(class_name);
        let mro = self.types.class_mro(class_name);
        for cn in mro.iter().map(|s| s.as_str()) {
            if cn != owner_class {
                continue;
            }
            // Hoist clone to a `let` so the guard drops before re-entry (&mut self).
            let overloads = self
                .types.registry()
                .get_method_overloads_with_role_fallback(cn, method_name);
            if let Some(overloads) = overloads {
                for def in overloads {
                    if !def.is_private {
                        continue;
                    }
                    if self.method_args_match_for_invocant(
                        class_name,
                        &def,
                        arg_values,
                        role_bindings.as_ref(),
                        None,
                    )? {
                        return Ok(Some((cn.to_string(), def)));
                    }
                }
            }
        }
        Ok(None)
    }

    pub(super) fn resolve_private_method_any_owner(
        &mut self,
        class_name: &str,
        method_name: &str,
        arg_values: &[Value],
    ) -> Result<Option<(String, MethodDef)>, RuntimeError> {
        // ADR-0019 Phase F box F5: refresh here, at the cache's own read site,
        // rather than relying on every caller to have gone through
        // `resolve_private_method_for_vm` first -- `methods_call_dispatch.rs`,
        // `methods_signature_shaped.rs`, and `methods_instance_ops.rs` (two
        // sites) all call this function directly and previously depended
        // entirely on the eager `clear_private_zeroarg_method_cache()` calls at
        // class/role/augment registration sites, the same generation-blind gap
        // `func_multi_resolve_cache` had (#6425) before it gained its own
        // read-site refresh.
        self.refresh_method_caches_for_generation();
        // Private methods are not inherited or overridden: an unqualified
        // `self!m` inside class P's method names P's own `!m`, even when the
        // receiver is a subclass that declares a `!m` of its own (#18831). So
        // the calling class answers first; only a caller with no `!m` (or no
        // caller to ask) falls back to the receiver's MRO walk below, whose
        // memo is therefore caller-independent.
        if let Some(caller) = self.private_caller_owner(class_name)
            && let Some(found) = self.resolve_private_method_with_owner(
                class_name,
                &caller,
                method_name,
                arg_values,
            )?
        {
            return Ok(Some(found));
        }
        let role_bindings = self.types.registry().get_role_param_bindings(class_name);
        if arg_values.is_empty()
            && let Some(cached) = self
                .caches
                .private_zeroarg_method_cache
                .get(&(class_name.to_string(), method_name.to_string()))
        {
            return Ok(cached.clone());
        }
        let mro = self.types.class_mro(class_name);
        // Fast path: when there are no positional args, avoid cloning the
        // overloads vector by scanning with a shared borrow first. This covers
        // the common case of zero-argument private method calls in tight loops.
        if arg_values.is_empty() {
            // Scan with a shared registry borrow (avoids cloning the whole
            // overloads Vec — only the single matched def is cloned), find the
            // candidate, then drop the guard before mutating the cache.
            let mut resolved: Option<(String, MethodDef)> = None;
            'scan: for cn in mro.iter() {
                let registry = self.types.registry();
                if let Some(overloads) = registry.user_method_overloads(cn.as_str(), method_name) {
                    // First pass: skip stubs
                    for def in &overloads {
                        if !def.is_private {
                            continue;
                        }
                        if crate::runtime::resolution::is_stub_method_body(&def.body) {
                            continue;
                        }
                        if def
                            .param_defs
                            .iter()
                            .all(|p| p.is_invocant)
                        {
                            resolved = Some((cn.resolve(), def.clone()));
                            break 'scan;
                        }
                    }
                    // Second pass: include stubs
                    for def in &overloads {
                        if !def.is_private {
                            continue;
                        }
                        if def
                            .param_defs
                            .iter()
                            .all(|p| p.is_invocant)
                        {
                            resolved = Some((cn.resolve(), def.clone()));
                            break 'scan;
                        }
                    }
                }
            }
            if let Some(resolved) = resolved {
                self.caches.private_zeroarg_method_cache.insert(
                    (class_name.to_string(), method_name.to_string()),
                    Some(resolved.clone()),
                );
                return Ok(Some(resolved));
            }
        }
        for cn in mro.iter().map(|s| s.as_str()) {
            // Hoist clone to a `let` so the guard drops before re-entry (&mut self).
            let overloads = self
                .types.registry()
                .get_method_overloads_with_role_fallback(cn, method_name);
            if let Some(overloads) = overloads {
                for def in &overloads {
                    if !def.is_private {
                        continue;
                    }
                    if crate::runtime::resolution::is_stub_method_body(&def.body) {
                        continue;
                    }
                    if self.method_args_match_for_invocant(
                        class_name,
                        def,
                        arg_values,
                        role_bindings.as_ref(),
                        None,
                    )? {
                        return Ok(Some((cn.to_string(), def.clone())));
                    }
                }
                for def in overloads {
                    if !def.is_private {
                        continue;
                    }
                    if self.method_args_match_for_invocant(
                        class_name,
                        &def,
                        arg_values,
                        role_bindings.as_ref(),
                        None,
                    )? {
                        return Ok(Some((cn.to_string(), def)));
                    }
                }
            }
        }
        Ok(None)
    }

    /// Private-method candidates for `class_name`, found by NAME only —
    /// `arg_values` are not consulted.
    ///
    /// The signature-matching resolvers above answer `None` both when the class
    /// has no such private method AND when it has exactly one whose parameters
    /// the arguments fail to bind, and the callers then report "No such private
    /// method". raku reports the binding failure instead
    /// (`Type check failed in binding to parameter '$n'`, `Too many positionals
    /// passed`), which is what the *public* dispatch path already does.
    ///
    /// So a caller that is about to give up asks this: nothing here means the
    /// method really is absent; exactly one means "run it and let the binding
    /// error speak"; more than one is a genuine `X::Multi::NoMatch`.
    ///
    /// `owner_class` restricts the walk to one MRO entry, mirroring
    /// [`Self::resolve_private_method_with_owner`] for the `$obj!Owner::m` form.
    pub(crate) fn private_method_candidates_by_name(
        &mut self,
        class_name: &str,
        owner_class: Option<&str>,
        method_name: &str,
    ) -> Vec<(String, MethodDef)> {
        let mro = self.types.class_mro(class_name);
        let mut out = Vec::new();
        for cn in mro.iter().map(|s| s.as_str()) {
            if let Some(owner) = owner_class
                && cn != owner
            {
                continue;
            }
            let overloads = self
                .types.registry()
                .get_method_overloads_with_role_fallback(cn, method_name);
            if let Some(overloads) = overloads {
                for def in overloads {
                    if def.is_private && !crate::runtime::resolution::is_stub_method_body(&def.body) {
                        out.push((cn.to_string(), def));
                    }
                }
            }
        }
        out
    }

    /// [`Self::resolve_private_method_for_vm`] for the VM's private-call sites,
    /// which hold the receiver class and the `!name` method already interned.
    ///
    /// Served from `private_resolve_cache` when every candidate of the name is
    /// type-deterministic (see [`Self::method_candidate_shape`]) and every
    /// argument has a type key: the uncached resolver then picks the same
    /// winner for every call with the same key, so it runs once per key
    /// instead of on every call. It cloned the class's whole overload list and
    /// the winning `MethodDef` each time (~16k instructions per `self!m(...)`
    /// with arguments; Text::CSV's `self!ready($f)` / `self!accept-field($f)`
    /// run twice per parsed field, #9494).
    // Cost: O(a) on a hit, a = arguments (their type keys); a miss is the
    // uncached resolver.
    pub(crate) fn resolve_private_method_for_vm_sym(
        &mut self,
        class_sym: Symbol,
        method_sym: Symbol,
        arg_values: &[Value],
    ) -> Result<Option<(Symbol, std::sync::Arc<MethodDef>)>, RuntimeError> {
        self.refresh_method_caches_for_generation();
        let method = method_sym.as_str();
        let Some(private_rest) = method.strip_prefix('!') else {
            return Ok(None);
        };
        // The owner-qualified form (`$obj!Owner::m`) is rare and keeps the
        // uncached walk.
        let keys = if crate::qualified::is_qualified(method_sym) {
            None
        } else {
            self.multi_arg_type_keys(arg_values)
        };
        let Some(mut keys) = keys else {
            return Ok(self
                .resolve_private_method_for_vm(class_sym.as_str(), method, arg_values)?
                .map(|(owner, def)| (Symbol::intern(&owner), std::sync::Arc::new(def))));
        };
        let cacheable = match self
            .caches
            .private_type_cacheable
            .get(&(class_sym, method_sym))
        {
            Some(&c) => c,
            None => {
                let (_, value_dependent) =
                    self.method_candidate_shape(class_sym.as_str(), private_rest);
                self.caches
                    .private_type_cacheable
                    .insert((class_sym, method_sym), !value_dependent);
                !value_dependent
            }
        };
        if !cacheable {
            return Ok(self
                .resolve_private_method_for_vm(class_sym.as_str(), method, arg_values)?
                .map(|(owner, def)| (Symbol::intern(&owner), std::sync::Arc::new(def))));
        }
        // The answer depends on the calling class when it is not the
        // receiver's (see `resolve_private_method_any_owner`), so such a call
        // keys on it too, behind a separator no type name can spell.
        if let Some(caller) = self.private_caller_owner(class_sym.as_str()) {
            keys.push(Symbol::intern("\0caller"));
            keys.push(Symbol::intern(&caller));
        }
        let key = (class_sym, method_sym, keys);
        if let Some(hit) = self.caches.private_resolve_cache.get(&key) {
            return Ok(hit.clone());
        }
        let resolved = self
            .resolve_private_method_for_vm(class_sym.as_str(), method, arg_values)?
            .map(|(owner, def)| (Symbol::intern(&owner), std::sync::Arc::new(def)));
        self.caches
            .private_resolve_cache
            .insert(key, resolved.clone());
        Ok(resolved)
    }

    pub(crate) fn resolve_private_method_for_vm(
        &mut self,
        class_name: &str,
        method: &str,
        arg_values: &[Value],
    ) -> Result<Option<(String, MethodDef)>, RuntimeError> {
        // ADR-0019 E3 (design decision 5, adr0019-e2-e4-resolver-core (#7540)):
        // `resolve_private_method_any_owner`'s `private_zeroarg_method_cache`
        // read is generation-blind — it relied entirely on the manual clear
        // blocks (`clear_private_zeroarg_method_cache`'s call sites), not on
        // `method_generation`. This is the one entry point both private-method
        // resolvers share, so refreshing here covers the cache before it is
        // ever consulted.
        self.refresh_method_caches_for_generation();
        let Some(private_rest) = method.strip_prefix('!') else {
            return Ok(None);
        };
        let split = crate::qualified::split_first(crate::qualified::known_symbol(private_rest));
        let owner_class = split.map(|(o, _)| o);
        let pm_name = split.map(|(_, n)| n).unwrap_or(private_rest);
        let real = match owner_class {
            Some(owner) => {
                self.resolve_private_method_with_owner(class_name, owner, pm_name, arg_values)
            }
            None => self.resolve_private_method_any_owner(class_name, pm_name, arg_values),
        }?;
        // ADR-0019 Phase E box E7 (third consumer family, private-as-
        // sequence-query -- see `todo/deep/adr0019-e5-e7-entry-routing.md`
        // "E7 step 3"): shadow-check this ad-hoc private-method MRO walk
        // against the E4 resolver's `resolve_sequence`, now extended with a
        // `MethodVisibility::Private` tier (E7 steps 1/2 only ever built the
        // `Public` tier). The owner-qualified form (`$obj!Owner::m`)
        // restricts the shadow chain to exactly `[owner]` -- but ONLY when
        // `owner` actually appears in the RECEIVER's own MRO
        // (`self.class_mro(class_name)`), matching
        // `resolve_private_method_with_owner`'s own `for cn in
        // self.class_mro(class_name) { if cn != owner_class { continue } }`:
        // the real walk is rooted at the receiver's MRO and merely filters it
        // down to one level, it is not a direct lookup on `owner_class`'s own
        // methods regardless of relation to the receiver. An unrelated
        // `owner` (e.g. `$b!A::p()` where `$b`'s class `B` does not inherit
        // from `A`) must yield an EMPTY chain, not `[A]` -- an empty chain
        // was exactly the fix for the one mismatch the initial sweep found
        // (`t/private-owner-qualified-permission.t`, `class=B method=p
        // real=None shadow=Some("A")`): `class_mro("B")` is just `[B]`, so
        // `A` never appears and the real walk finds nothing, but a naive
        // `[TypeId::intern("A")]` chain found `A`'s own private `p` anyway.
        // The unqualified form (`$obj!m`) walks the receiver's own full MRO
        // via `self.class_mro(class_name)`, exactly what
        // `resolve_private_method_any_owner` itself walks (`class_name` here
        // is already the receiver's class, not an arbitrary qualifier, so no
        // `Value::package(...)` round-trip through `dispatch_mro` is needed
        // the way E7 step 2's qualifier-rooted chain required one).
        // `resolve_private_method_for_vm` has exactly two callers in the
        // whole codebase (both VM carrier sites,
        // `vm_call_method_compiled_interpret.rs` /
        // `vm_call_method_compiled_mut.rs`), so -- like E7 step 2 -- this is
        // gated inline rather than threaded through a `site` parameter. A
        // no-op unless `MUTSU_VM_STATS` is set: zero behavior change.
        if crate::vm::vm_stats::enabled() {
            let method_sym = Symbol::intern(pm_name);
            let receiver_mro = self.types.class_mro(class_name);
            let chain: Vec<TypeId> = match owner_class {
                Some(owner) => {
                    if receiver_mro.iter().any(|s| s.as_str() == owner) {
                        vec![TypeId::intern(owner)]
                    } else {
                        Vec::new()
                    }
                }
                None => receiver_mro
                    .iter()
                    .map(|s| TypeId::intern(s.as_str()))
                    .collect(),
            };
            let real_sym = real
                .as_ref()
                .map(|(owner, def)| (Symbol::intern(owner), def.clone()));
            self.shadow_check_resolver_chain(
                "privatedispatch",
                class_name,
                pm_name,
                method_sym,
                arg_values,
                None,
                &chain,
                super::resolution_sequence::MethodVisibility::Private,
                real_sym.as_ref(),
            );
            if real.is_some() {
                crate::vm::vm_stats::record_dispatch_entry_intercept("privatedispatch", pm_name);
            } else {
                crate::vm::vm_stats::record_dispatch_entry_outcome("privatedispatch", "notfound");
            }
        }
        Ok(real)
    }

    /// Whether a `self!name(...)` call may take the compiled private-method
    /// path: its caller is the method's own class. The running method's class
    /// answers first; a block that runs outside any method frame of its class
    /// (a closure cued to the scheduler runs in a fork whose method stack is
    /// empty, #17337) is asked the way the general private dispatch asks it:
    /// by the class of the `self` it closes over (the general path's
    /// `lexical_self_is_private_owner`), then by its lexical package
    /// (`private_calling_package`).
    // Cost: O(1) on the method-stack and lexical-`self` answers; the lexical
    // package adds one registry probe and a package-name copy.
    pub(crate) fn can_fast_dispatch_private_method_vm(&self, owner_class: &str) -> bool {
        if self
            .types
            .method_class_stack
            .last()
            .is_some_and(|caller| caller.name.as_str() == owner_class)
        {
            return true;
        }
        self.lexical_self_class()
            .is_some_and(|class| class.as_str() == owner_class)
            || self.private_calling_package().as_deref() == Some(owner_class)
    }

    /// The class an unqualified `self!m` is written in, when it is not the
    /// receiver's own class: the running method's class, refined to the
    /// package a closure was written in (`private_calling_package`). `None`
    /// when no method frame is running or the caller is the receiver's class,
    /// where the receiver-MRO walk already answers.
    // Cost: O(1) when the caller is the receiver's class; else one
    // package-name copy and a registry probe.
    fn private_caller_owner(&self, receiver: &str) -> Option<String> {
        let top = self.types.method_class_stack_top_str()?;
        if top == receiver {
            return None;
        }
        let caller = self
            .private_calling_package()
            .filter(|caller| caller != receiver)?;
        // A role's method runs as a method of the class that composed it, and
        // that class's own `!m` overrides the role's: map the role to the
        // first class in the receiver's MRO that composes it itself
        // (`class_does_role` would also answer for every subclass).
        if self.types.registry().roles.contains_key(caller.as_str()) {
            let mro = self.types.class_mro(receiver);
            let registry = self.types.registry();
            let composer = mro.iter().find(|cn| {
                registry
                    .class_composed_roles
                    .get(cn.as_str())
                    .is_some_and(|roles| roles.contains(&caller))
            });
            return composer.map(|cn| cn.resolve()).filter(|cn| cn != receiver);
        }
        Some(caller)
    }

}

impl crate::runtime::type_state::TypeState {
    pub(crate) fn should_skip_defer_method_candidate(
        &self,
        receiver_class: &str,
        candidate_owner: &str,
    ) -> bool {
        if receiver_class != candidate_owner && self.registry().is_hidden_class(candidate_owner) {
            return true;
        }
        self.registry()
            .is_hidden_defer_parent(receiver_class, candidate_owner)
    }

    /// Resolve the MRO for `class_name`. Tries the read-only resolution first
    /// ([`Registry::class_mro_readonly`]) so the hot dispatch path holds only a
    /// read guard — a write guard's first mutable deref after a spawn share
    /// deep-clones the whole registry (COW), which also resets every
    /// `CompiledFunction`'s JIT state (fresh `JitCodeState` per clone). Only a
    /// registered class whose MRO is not yet cached falls through to the
    /// compute-and-cache write side ([`Registry::class_mro`]).
    /// Returns the cached interned-symbol MRO — an `Arc` clone, no per-call
    /// `String` allocations (the old `Vec<String>` clone was a per-dispatch
    /// allocation hot spot).
    pub(crate) fn class_mro(&self, class_name: &str) -> std::sync::Arc<[Symbol]> {
        if let Some(mro) = self.registry().class_mro_readonly(class_name) {
            return mro;
        }
        self.registry_mut().class_mro(class_name)
    }
}
