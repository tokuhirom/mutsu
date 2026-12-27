//! ADR-0019 Phase E box E9a: the flat deferral expansion.
//!
//! [`resolve_deferral_expansion`](crate::runtime::Interpreter::resolve_deferral_expansion) replaces the former per-level MRO walk
//! as the ordering source for a method dispatch's `nextsame`/`callsame`/`nextwith`/`callwith`
//! "remaining" candidate list. The two functions answer the same question (every candidate a
//! deferral from `class_name.method_name` can still reach) but order it differently:
//! the former per-level MRO walk walks the MRO once, per-level, in stored declaration order;
//! this box instead builds the ordering raku itself uses — one block per MRO class, where a
//! class with `multi method` candidates contributes its *governing proto's specificity-ranked
//! candidate block* rather than its own bare declaration order. See "E9 design decision 2 —
//! REDRAWN" in `todo/deep/adr0019-e8-e11-candidate-sequence-semantics.md` for the raku ground
//! truth (two confirmed predictions, `t/defer-multi-cross-level-proto-block.t`) this
//! reproduces.
//!
//! **The governing block, recursively.** For an MRO class `K` that declares its own `multi
//! method` candidates for `name`:
//! - if `K` declares its OWN `proto method name` (explicit), `K`'s block is exactly `K`'s own
//!   candidates, ranked — ancestor candidates are NOT merged in (an explicit proto isolates the
//!   subtree it roots from whatever the same name means further up the MRO);
//! - otherwise (an implicit proto), `K`'s block is `K`'s own candidates merged with the nearest
//!   ancestor's own governing block (found by walking the MRO past `K`), all ranked together as
//!   one set.
//!
//! Ranking is **nominal** (declared-type narrowness, not a distance to any particular call's
//! argument values — the block is a structural fact of the class hierarchy, consulted the same
//! way regardless of which args a later `nextwith`/`callwith` substitutes), with MRO depth
//! (more-derived first) then declaration order breaking ties. Per-call argument matching still
//! happens exactly where it always has — the caller of [`resolve_deferral_expansion`](crate::runtime::Interpreter::resolve_deferral_expansion)
//! filters this list with [`method_args_match_for_invocant`](crate::runtime::Interpreter::method_args_match_for_invocant), same as it filtered
//! the former per-level MRO walk's output.
//!
//! The same candidate can legitimately occur more than once in the expansion (once per governing
//! block it is merged into) — this is not a dedup bug. A parent's multi candidate that also
//! covers the child's own governing block re-runs when deferral walks past the child's block
//! into the parent's own block (raku ground truth, `defer-multi-cross-level-proto-block.t`).

use super::multi_declared_order::DeclaredShape;
use super::*;

impl Interpreter {

    /// Put the candidates of one class's dispatcher in the order it tries them:
    /// by the tiers their declared types give (the declaring class counts as
    /// the first parameter's type), and within a tier in declaration order,
    /// an ancestor's candidates before the class's own.
    // Cost: as `declared_tiers`; the expansion it is part of is memoized.
    fn rank_deferral_block(&self, block: &mut Vec<(u64, Symbol, MethodDef)>) {
        let shapes: Vec<_> =
            block.iter().map(|(_, owner, def)| self.method_shape(*owner, def)).collect();
        let tiers = self.declared_tiers(&shapes);
        let mut ranked: Vec<_> = tiers.into_iter().zip(block.drain(..)).collect();
        ranked.sort_by_key(|(tier, (order, ..))| (*tier, *order));
        block.extend(ranked.into_iter().map(|(_, cand)| cand));
    }

    /// The [`DeclaredShape`] of a candidate that `owner` declares.
    // Cost: O(p), p = parameters.
    fn method_shape(&self, owner: Symbol, def: &MethodDef) -> DeclaredShape {
        let invocant = super::resolution_method_rank::explicit_invocant_type(def).unwrap_or(owner);
        self.declared_shape(&super::resolution_method_rank::method_rank_params(def), Some(invocant))
    }

    /// Which entries of a deferral expansion are out of the running because
    /// another one of the same dispatcher stands before them
    /// ([`Self::yields_in_tier`]); `matched` says which take the call.
    // Cost: O(c * p) plus `yields_in_tier` per candidate, c = entries, p =
    // parameters.
    pub(super) fn yielding_methods(
        &mut self,
        method: Symbol,
        expansion: &[(Symbol, std::sync::Arc<MethodDef>)],
        matched: &[bool],
    ) -> Result<Vec<bool>, RuntimeError> {
        let mut yielding = vec![false; expansion.len()];
        let contested = expansion.iter().filter(|(_, def)| def.is_multi).count() > 1
            && expansion.iter().any(|(_, def)| {
                def.is_default
                    || super::multi_rank::has_optional_positional(
                        &super::resolution_method_rank::method_rank_params(def),
                    )
            });
        if !contested {
            return Ok(yielding);
        }
        let mut start = 0;
        while start < expansion.len() {
            // One dispatcher's candidates: up to an only method, to one that
            // comes round again with an ancestor's dispatcher, or past a class
            // whose own `proto` keeps the ancestors' out.
            let mut end = start + 1;
            while end < expansion.len()
                && expansion[start].1.is_multi
                && expansion[end].1.is_multi
                && !expansion[start..end].iter().any(|(_, def)| std::sync::Arc::ptr_eq(def, &expansion[end].1)
                    || self.caches.method_def_fingerprint(def) == self.caches.method_def_fingerprint(&expansion[end].1))
                && (expansion[end].0 == expansion[start].0
                    || self
                        .types
                        .registry()
                        .method_entry_proto_sym(expansion[start].0, method)
                        .is_none())
            {
                end += 1;
            }
            let block = &expansion[start..end];
            let shapes: Vec<_> = block.iter().map(|(owner, def)| self.method_shape(*owner, def)).collect();
            let defaults: Vec<bool> = block.iter().map(|(_, def)| def.is_default).collect();
            for at in 0..block.len() {
                yielding[start + at] =
                    self.yields_in_tier(&shapes, &defaults, at, &mut |_, i| Ok(matched[start + i]))?;
            }
            start = end;
        }
        Ok(yielding)
    }

    /// Build the flat deferral expansion for `(class_name, method_name)` — see the module doc.
    /// Structural (no argument filtering): the caller matches this against a specific call's
    /// `arg_values` exactly as it did the former per-level MRO walk's output.
    /// [`Self::resolve_deferral_expansion`], built once per `(class, method)`
    /// and registry `type_stamp` and handed out shared: the expansion is
    /// structural (a function of the registry alone), and rebuilding it cloned
    /// every candidate `MethodDef` on each method call that needs a frame.
    // Cost: O(1) amortized; a miss is `resolve_deferral_expansion`'s.
    pub(crate) fn deferral_expansion_shared(
        &mut self,
        class_name: &str,
        method_name: &str,
    ) -> super::resolution_caches::SharedDeferralExpansion {
        let key = (Symbol::intern(class_name), Symbol::intern(method_name));
        if self.caches.deferral_expansion_stamp == self.types.registry().type_stamp()
            && let Some(hit) = self.caches.deferral_expansion_shared.get(&key)
        {
            return std::sync::Arc::clone(hit);
        }
        // Each candidate is shared, not copied, into every deferral frame
        // built from this entry, so a candidate's `frame_plan` and symbol
        // memos are computed once per registry stamp (ADR-12875 D2).
        let built = std::sync::Arc::new(
            self.resolve_deferral_expansion(class_name, method_name)
                .into_iter()
                .map(|(owner, def)| (owner, std::sync::Arc::new(def)))
                .collect::<Vec<_>>(),
        );
        // The build may itself have touched the registry (an MRO memo): file
        // the entry under the stamp it is valid for now.
        let stamp = self.types.registry().type_stamp();
        if self.caches.deferral_expansion_stamp != stamp {
            self.caches.deferral_expansion_shared.clear();
            self.caches.deferral_expansion_stamp = stamp;
        }
        self.caches
            .deferral_expansion_shared
            .insert(key, std::sync::Arc::clone(&built));
        built
    }

    pub(crate) fn resolve_deferral_expansion(
        &mut self,
        class_name: &str,
        method_name: &str,
    ) -> Vec<(Symbol, MethodDef)> {
        let mro = self.types.class_mro(class_name);
        // Interned once here, not once per MRO level and pass (ADR-15737 D2b).
        let method_sym = Symbol::intern(method_name);
        // Pass 1: bottom-up (nearest-ancestor-first among those still to visit), so a level's
        // own governing block can merge in an already-computed ancestor block.
        let mut governing: HashMap<Symbol, Vec<(u64, Symbol, MethodDef)>> = HashMap::new();
        for (idx, owner) in mro.iter().enumerate().rev() {
            let is_ancestor = idx > 0;
            let own_multis: Vec<MethodDef> = self
                .types.own_overloads_at_level(*owner, method_sym)
                .into_iter()
                .flatten()
                .filter(|d| d.is_multi && !d.is_private && !(d.is_my && is_ancestor))
                .collect();
            let explicit_proto = self
                .types.registry()
                .method_entry_proto_sym(*owner, method_sym)
                .is_some();
            if own_multis.is_empty() && !explicit_proto {
                continue;
            }
            let mut block: Vec<(u64, Symbol, MethodDef)> = own_multis
                .into_iter()
                .enumerate()
                .map(|(i, def)| {
                    let order = super::resolution_method_rank::method_decl_order(&mro, *owner, &def, i);
                    (order, *owner, def)
                })
                .collect();
            if !explicit_proto
                && let Some(ancestor_block) = mro[idx + 1..].iter().find_map(|a| governing.get(a))
            {
                block.extend(ancestor_block.iter().cloned());
            }
            self.rank_deferral_block(&mut block);
            governing.insert(*owner, block);
        }
        // Pass 2: top-down (receiver first), concatenating each level's contribution.
        let mut expansion = Vec::new();
        for (idx, owner) in mro.iter().enumerate() {
            let is_ancestor = idx > 0;
            let Some(overloads) = self.types.own_overloads_at_level(*owner, method_sym) else {
                continue;
            };
            if overloads.iter().any(|d| d.is_multi) {
                if let Some(block) = governing.get(owner) {
                    expansion.extend(block.iter().map(|(_, owner, def)| (*owner, def.clone())));
                }
            } else {
                for def in overloads {
                    if def.is_private || (def.is_my && is_ancestor) {
                        continue;
                    }
                    expansion.push((*owner, def));
                }
            }
        }
        self.drop_flattened_role_duplicates(&mut expansion);
        expansion
    }
}

impl crate::runtime::type_state::TypeState {
    /// The overloads `class_name` declares directly for `method_name` (not inherited) —
    /// identical read to the former per-level MRO walk's per-level lookup (class
    /// table, falling back to the role table for an MRO entry that is a punned role rather than
    /// a class): [`crate::runtime::registry::Registry::get_method_overloads_with_role_fallback`].
    /// Deliberately NOT the bare `user_method_overloads`/`get_method_overloads`: that table has
    /// a known gap for a role that was never punned (see `resolution_sequence.rs`'s module doc)
    /// which the former per-level MRO walk does not share, and this function must not
    /// regress it.
    // Cost: O(1) probe + O(overload count) copy; both names arrive interned (ADR-15737 D2b).
    fn own_overloads_at_level(&mut self, owner: Symbol, method: Symbol) -> Option<Vec<MethodDef>> {
        self.registry()
            .get_method_overloads_with_role_fallback_sym(owner, method)
            .map(|overloads| overloads.to_vec())
    }
}
