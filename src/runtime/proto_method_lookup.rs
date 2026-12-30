//! `proto method` lookup by MRO, memoized per registry write generation.

use super::*;

/// Entries of `caches.proto_method_lookup` kept before it is cleared.
const PROTO_METHOD_LOOKUP_CAP: usize = 4096;

/// How a call through a `proto method` proceeds.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum ProtoMethodCall {
    /// The proto's own body, signature or traits take part in the call.
    RunsProto,
    /// The call is the multi dispatch it would be without the proto.
    Transparent,
    /// `{*}` over a lone capture, with no multi candidate from the receiver's
    /// class up to the proto's: every call fails.
    NoCandidates,
}

impl Interpreter {
    /// Whether a call of `class_name.method_name` is more than the dispatch
    /// to its method: a wrapper on the dispatcher or the `proto method`'s own
    /// body, signature or traits take part in it.
    // Cost: O(1) in a program without proto methods; otherwise as
    // `lookup_proto_method`, plus `proto_method_call`.
    pub(crate) fn proto_takes_part(&mut self, class_name: &str, method_name: &str) -> bool {
        let Some((owner, proto)) = self.lookup_proto_method(class_name, method_name) else {
            return false;
        };
        self.dispatcher_wrap_chain(class_name, method_name)
            .is_some()
            || self.proto_method_call(class_name, &owner, method_name, &proto)
                != ProtoMethodCall::Transparent
    }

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
                // A class's own `only` method replaces the proto a role gave it.
                if registry.declares_only_method_itself(*owner, method_sym) {
                    break;
                }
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

    /// Runs the `proto method` `method` that `class` or its MRO declares, for a
    /// call that starts at `class` and not at the invocant's own class
    /// (`callsame`, `.*m`, `.Parent::m`). `None` when no proto governs the
    /// candidates there or it has no body of its own.
    // Cost: O(1) when no proto method of the name exists; otherwise the call.
    pub(super) fn run_proto_from_class(
        &mut self,
        invocant: &Value,
        class: &str,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let (owner, proto) = self.lookup_proto_method(class, method)?;
        if !Self::proto_has_own_body(&proto) {
            return None;
        }
        Some(self.run_proto_method(
            invocant.clone(),
            class,
            &owner,
            method,
            args.to_vec(),
            proto,
        ))
    }

    /// The class whose `proto method` with a body of its own governs the
    /// `multi` candidate `def` of `owner`.
    // Cost: O(1) when no proto method of the name exists (memoized lookup).
    fn proto_body_owner(&mut self, owner: Symbol, def: &MethodDef, method: &str) -> Option<String> {
        if !def.is_multi {
            return None;
        }
        let (proto_owner, proto) = self.lookup_proto_method(owner.as_str(), method)?;
        Self::proto_has_own_body(&proto).then_some(proto_owner)
    }

    /// Puts the candidates of a deferral chain that another `proto method` than
    /// the winner's governs behind that proto ([`DeferralEntry::Proto`]).
    // Cost: O(1) when no proto method of the name exists; otherwise O(c),
    // c = candidates of the chain.
    pub(super) fn put_candidates_behind_protos(
        &mut self,
        winner: Option<&(Symbol, Arc<MethodDef>)>,
        method: &str,
        chain: Vec<DeferralEntry>,
    ) -> Vec<DeferralEntry> {
        if !self
            .types
            .registry()
            .has_proto_method_named(Symbol::intern(method))
        {
            return chain;
        }
        let mut running =
            winner.and_then(|(owner, def)| self.proto_body_owner(*owner, def, method));
        let mut out: Vec<DeferralEntry> = Vec::with_capacity(chain.len());
        let mut behind = false;
        for entry in chain {
            let DeferralEntry::Candidate { owner, def, .. } = &entry else {
                out.push(entry);
                behind = false;
                continue;
            };
            let owner = *owner;
            let governing = self.proto_body_owner(owner, def, method);
            if governing != running {
                running = governing.clone();
                behind = governing.is_some();
                if behind {
                    out.push(DeferralEntry::Proto {
                        class: owner,
                        name: method.to_string(),
                        candidates: vec![entry],
                    });
                    continue;
                }
            }
            match out.last_mut() {
                Some(DeferralEntry::Proto { candidates, .. }) if behind => candidates.push(entry),
                _ => out.push(entry),
            }
        }
        out
    }

    /// How a call of the `proto method` `method_name` that `class_name`'s MRO
    /// finds proceeds. It is transparent when a call through it dispatches exactly as the multi
    /// candidates would without it, so the call may take the ordinary multi
    /// dispatch and its method-call plan instead of running the proto
    /// (#21074). That holds for `proto method m(|) {*}` -- a `{*}`-only body
    /// over a lone capture (beside the implicit `*%_` of every method), with
    /// no trait that changes the call (`is rw`, `is raw`, `is cached`, a
    /// return type, `is DEPRECATED`) -- when no class above the proto's owner
    /// in the MRO has a candidate of the name, so the proto's candidate-set
    /// boundary excludes nothing. A proto of that shape without candidates of
    /// its own hides the methods above it, and a role's `only` method beside
    /// it is no candidate either. A wrapped dispatcher is asked about by the
    /// caller.
    // Cost: O(1) for a memoized answer; O(m * c) otherwise, m = MRO length,
    // c = candidates per class.
    pub(crate) fn proto_method_call(
        &mut self,
        class_name: &str,
        owner: &str,
        method_name: &str,
        proto: &FunctionDef,
    ) -> ProtoMethodCall {
        let key = (Symbol::intern(class_name), Symbol::intern(method_name));
        let generation = self.types.registry_write_generation();
        if let Some((stamp, call)) = self.caches.proto_method_calls.get(&key)
            && *stamp == generation
        {
            return *call;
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
        let call = if !shape_transparent {
            ProtoMethodCall::RunsProto
        } else {
            let mro = self.types.class_mro(class_name);
            let registry = self.types.registry();
            let above = mro
                .iter()
                .position(|cn| cn.as_str() == owner)
                .map_or(mro.len(), |at| at + 1);
            let has_candidate = |cn: &Symbol| {
                registry
                    .get_method_overloads_with_role_fallback(cn.as_str(), method_name)
                    .is_some_and(|defs| defs.iter().any(|def| def.is_multi && !def.is_private))
            };
            let has_method = |cn: &Symbol| {
                registry
                    .get_method_overloads_with_role_fallback(cn.as_str(), method_name)
                    .is_some_and(|defs| !defs.is_empty())
            };
            if !mro[..above].iter().any(has_candidate) {
                ProtoMethodCall::NoCandidates
            } else if mro[above..].iter().any(has_method) {
                ProtoMethodCall::RunsProto
            } else {
                ProtoMethodCall::Transparent
            }
        };
        let memo = &mut self.caches.proto_method_calls;
        if memo.len() >= PROTO_METHOD_LOOKUP_CAP {
            memo.clear();
        }
        memo.insert(key, (generation, call));
        call
    }
}
