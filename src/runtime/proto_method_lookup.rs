//! `proto method` lookup by MRO, memoized per registry write generation.

use super::*;

/// Entries of `caches.proto_method_lookup` kept before it is cleared.
const PROTO_METHOD_LOOKUP_CAP: usize = 4096;

impl Interpreter {
    /// Look up a `proto method` body for `method_name` in `class_name`'s MRO.
    /// Returns the nearest (owner_class, proto `FunctionDef`). Cheap no-op when
    /// no proto methods are declared anywhere (ADR-0019 E8c: reads
    /// `MethodEntry.proto` via `Registry::method_entry_proto`, one probe per
    /// MRO level, guarded by the whole-program `Registry::has_proto_methods`
    /// flag).
    // Cost: O(1) for a memoized answer; O(m) otherwise, m = MRO length.
    pub(crate) fn lookup_proto_method(
        &mut self,
        class_name: &str,
        method_name: &str,
    ) -> Option<(String, Arc<FunctionDef>)> {
        if !self.types.registry().has_proto_methods {
            return None;
        }
        let method_sym = Symbol::intern(method_name);
        if !self.types.registry().has_proto_method_named(method_sym) {
            return None;
        }
        // The answer is a function of the class, the name and the registry:
        // memoized until the registry is next written, as a `proto method`
        // call asks it several times (#21074).
        let class_sym = Symbol::intern(class_name);
        let generation = self.types.registry_write_generation();
        if let Some((stamp, found)) = self
            .caches
            .proto_method_lookup
            .get(&(class_sym, method_sym))
            && *stamp == generation
        {
            return found
                .as_ref()
                .map(|(owner, f)| (owner.resolve(), Arc::clone(f)));
        }
        // Resolve the MRO before taking the read guard the lookup below holds:
        // `class_mro` writes the registry to cache an uncached MRO, and a write
        // acquired under a held read guard is a read -> write upgrade (a
        // deadlock; Log::Dispatch hung on its first `$logger.add: ...`).
        let mro = self.types.class_mro(class_name);
        let found = {
            let registry = self.types.registry();
            let mut found = None;
            for owner in mro.iter() {
                if let Some(f) = registry.method_entry_proto_sym(*owner, method_sym) {
                    found = Some((*owner, f));
                    break;
                }
                // A plain (non-multi) method nearer in the MRO overrides any
                // proto further up: `class A is P { method type { ... } }`
                // answers with A's method even when P declares
                // `proto method type() { ... }`.
                if registry.has_only_method_sym(*owner, method_sym) {
                    break;
                }
            }
            found
        };
        let memo = &mut self.caches.proto_method_lookup;
        if memo.len() >= PROTO_METHOD_LOOKUP_CAP {
            memo.clear();
        }
        memo.insert((class_sym, method_sym), (generation, found.clone()));
        found.map(|(owner, f)| (owner.resolve(), f))
    }

    /// The parameters of the `proto method` `method` that `class_name`'s
    /// MRO finds, when it has a body of its own (`{*}` alone dispatches as
    /// the candidates would, so it leaves threading to them).
    // Cost: O(1) when no proto method of the name exists (memoized lookup).
    pub(crate) fn proto_method_with_body_params(
        &mut self,
        class_name: &str,
        method: &str,
    ) -> Option<Arc<Vec<crate::ast::ParamDef>>> {
        if method.starts_with('!') {
            return None;
        }
        let (_, proto) = self.lookup_proto_method(class_name, method)?;
        Self::proto_has_own_body(&proto).then(|| proto.param_defs.clone())
    }

    /// Whether a `proto` runs a body of its own: one that is not `{*}`
    /// alone, which dispatches just as its candidates would.
    // Cost: O(1).
    pub(crate) fn proto_has_own_body(proto: &FunctionDef) -> bool {
        !(proto.body.is_empty() || super::dispatch_proto_rewrite::is_only_star_block(&proto.body))
    }

    /// Whether the `proto method` `method_name` that `class_name`'s MRO finds
    /// is transparent: a call through it dispatches exactly as the multi
    /// candidates would without it, so the call may take the ordinary multi
    /// dispatch and its method-call plan instead of running the proto
    /// (#21074). That holds for `proto method m(|) {*}` -- a `{*}`-only body
    /// over a lone capture (beside the implicit `*%_` of every method), with
    /// no trait that changes the call (`is rw`, `is raw`, `is cached`, a
    /// return type, `is DEPRECATED`) -- when no class above the proto's owner
    /// in the MRO has a candidate of the name, so the proto's candidate-set
    /// boundary excludes nothing. A wrapped dispatcher is asked about by the
    /// caller.
    // Cost: O(1) for a memoized answer; O(m * c) otherwise, m = MRO length,
    // c = candidates per class.
    pub(crate) fn proto_method_is_transparent(
        &mut self,
        class_name: &str,
        owner: &str,
        method_name: &str,
        proto: &FunctionDef,
    ) -> bool {
        let key = (Symbol::intern(class_name), Symbol::intern(method_name));
        let generation = self.types.registry_write_generation();
        if let Some((stamp, transparent)) = self.caches.proto_method_transparent.get(&key)
            && *stamp == generation
        {
            return *transparent;
        }
        let shape_transparent = (proto.body.is_empty()
            || super::dispatch_proto_rewrite::is_only_star_block(&proto.body))
            && !proto.is_rw
            && !proto.is_raw
            && !proto.is_cached
            && proto.return_type.is_none()
            && proto.deprecated_message.is_none()
            && matches!(
                proto
                    .param_defs
                    .iter()
                    .filter(|pd| !pd.is_invocant && !(pd.slurpy && pd.name == "%_"))
                    .collect::<Vec<_>>()
                    .as_slice(),
                [pd] if pd.slurpy
                    && pd.sigilless
                    && !pd.named
                    && pd.type_constraint.is_none()
                    && pd.where_constraint.is_none()
                    && pd.sub_signature.is_none()
                    && pd.traits.is_empty()
            );
        let transparent = shape_transparent && {
            let mro = self.types.class_mro(class_name);
            let registry = self.types.registry();
            mro.iter()
                .skip_while(|cn| cn.as_str() != owner)
                .skip(1)
                .all(|cn| {
                    registry
                        .get_method_overloads_with_role_fallback(cn.as_str(), method_name)
                        .is_none_or(|defs| defs.is_empty())
                })
        };
        let memo = &mut self.caches.proto_method_transparent;
        if memo.len() >= PROTO_METHOD_LOOKUP_CAP {
            memo.clear();
        }
        memo.insert(key, (generation, transparent));
        transparent
    }
}
