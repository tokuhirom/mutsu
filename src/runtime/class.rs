//! Class lifecycle and structure: instance DESTROY running, role-method
//! composition-conflict detection, C3 MRO computation, and candidate-signature
//! formatting for dispatch error messages. Attribute/method introspection lives
//! in `class_introspection`; instance-method dispatch in `class_dispatch`.

use crate::value::LiteralValueExt;
use super::registration_role_arguments::same_role_arguments;
use super::*;

impl Interpreter {
    /// Run the `DESTROY` submethods queued since the last sweep.
    ///
    /// Called at every loop-iteration boundary (`exec_while_loop_op_inner` and
    /// the `for`-loop body), so the *empty* case is the hot one: it ran
    /// 100,000 times, at 56 instructions each, in a `while` loop that
    /// constructs nothing at all (3.6% of that loop).
    ///
    /// The whole-program latch answers it for one relaxed load. The single
    /// site that can enqueue anything — `InstanceAttrs::finalize_destroy` —
    /// checks the same latch before pushing, so a clear latch is a proof that
    /// no thread has ever queued an item. Taking the thread-local `Vec` to
    /// discover that is what this skips: a TLS access, a `RefCell` borrow, a
    /// three-word `mem::take` and an empty `Vec`'s construction and drop.
    ///
    /// The latch is monotonic, so a `DESTROY` registered later turns this back
    /// on; the instances it then has to run for are those built after it
    /// (`ANY_DESTROY_DECLARED` is read at construction, as rakudo decides).
    #[inline]
    pub(crate) fn run_pending_instance_destroys(&mut self) -> Result<(), RuntimeError> {
        if !crate::value::any_destroy_method_declared() {
            return Ok(());
        }
        self.run_queued_instance_destroys()
    }

    /// The non-empty half of [`Self::run_pending_instance_destroys`], kept out
    /// of line so inlining its latch check into a loop body copies one load and
    /// a branch rather than the whole sweep.
    #[cold]
    #[inline(never)]
    fn run_queued_instance_destroys(&mut self) -> Result<(), RuntimeError> {
        let mut pending = take_pending_instance_destroys();
        // DESTROYs a finished worker queued with no interpreter left to run
        // them (#19546).
        pending.append(&mut crate::value::orphan_destroys::take());
        if pending.is_empty() {
            return Ok(());
        }
        // Set reentrancy guard to prevent infinite DESTROY recursion:
        // instances created during DESTROY execution should not queue new DESTROYs.
        crate::value::set_in_destroy_handler(true);
        let result = self.run_pending_instance_destroys_inner(&pending);
        crate::value::set_in_destroy_handler(false);
        result
    }



    fn run_pending_instance_destroys_inner(
        &mut self,
        pending: &[crate::value::PendingInstanceDestroy],
    ) -> Result<(), RuntimeError> {
        for item in pending {
            // `Metamodel::Primitives.configure_destroy($type, 0)`.
            if self.types.finalize_disabled.contains(&item.class_name) {
                continue;
            }
            let instance_class = item.class_name.resolve();
            // 6.e role-submethod DESTROY dispatch is keyed on the instance's
            // class declaration revision, not the globally-current version.
            let is_6e = self.types.type_decl_is_6e(&instance_class);
            // Collect the MRO so we call DESTROY on each class in order (child → parent).
            let mro: std::sync::Arc<[crate::symbol::Symbol]> = self
                .types.registry()
                .classes
                .get(&instance_class)
                .map(|cd| cd.mro.clone())
                .unwrap_or_else(|| [].into());
            // Track attributes across DESTROY calls so mutations are visible
            let mut current_attrs = item.attributes.clone();
            // Walk the MRO; submethods are per-class, not inherited.
            for mro_class in mro.iter().map(|s| s.as_str()) {
                // Skip role entries in MRO
                if self.types.registry().roles.contains_key(mro_class)
                    && !self.types.registry().classes.contains_key(mro_class)
                {
                    continue;
                }
                // Clone DESTROY overloads out and drop the guard before re-entering
                // user code (run_resolved_method_compiled_or_treewalk).
                if !self.types.registry().classes.contains_key(mro_class) {
                    continue;
                }
                let destroy_overloads = self.types.registry().user_method_overloads(mro_class, "DESTROY");
                // Call the class's own DESTROY. rakudo's destroyer list takes
                // each MRO class's own DESTROY whether it was declared as a
                // `submethod` or a plain `method` (or added via `^add_method`).
                let mut destroy_def = None;
                for def in destroy_overloads.into_iter().flatten() {
                    if !def.is_private && self.method_args_match(&[], &def.param_defs)? {
                        destroy_def = Some(def);
                        break;
                    }
                }
                let has_class_destroy = destroy_def.is_some();
                if let Some(method_def) = destroy_def {
                    let invocant = Value::make_instance_without_destroy_with_id(
                        item.class_name,
                        current_attrs.clone(),
                        item.id,
                    );
                    if let Ok((_v, updated)) = self.run_resolved_method_compiled_or_treewalk(
                        &instance_class,
                        mro_class,
                        "DESTROY",
                        method_def,
                        current_attrs.clone(),
                        Vec::new(),
                        Some(invocant),
                    ) {
                        current_attrs = updated;
                    }
                }
                // In v6.d, a class's own DESTROY overrides a role-composed
                // submethod. In v6.e+, both run, with role submethods after
                // the class's own DESTROY in reverse composition order.
                if is_6e || !has_class_destroy {
                    let role_order = self.ordered_role_submethods_for_class(mro_class, "DESTROY");
                    // DESTROY order is reverse of BUILD: role submethods after class
                    for (role_name, method_def) in role_order.into_iter().rev() {
                        let invocant = Value::make_instance_without_destroy_with_id(
                            item.class_name,
                            current_attrs.clone(),
                            item.id,
                        );
                        if let Ok((_v, updated)) = self.run_resolved_method_compiled_or_treewalk(
                            &instance_class,
                            &role_name,
                            "DESTROY",
                            method_def,
                            current_attrs.clone(),
                            Vec::new(),
                            Some(invocant),
                        ) {
                            current_attrs = updated;
                        }
                    }
                }
            }
        }
        Ok(())
    }



    /// Whether `child` inherits methods from `ancestor` through its role
    /// parents. A role's methods are flattened while it is registered, so a
    /// class composing a role can otherwise see both a child role's override
    /// and the ancestor candidate it replaced. Keep this relation here rather
    /// than on MethodDef: the latter deliberately stores the source role, not
    /// the role graph that made the source reachable.
    pub(super) fn role_is_descendant_of(&self, child: &str, ancestor: &str) -> bool {
        let child = role_base_name(child);
        let ancestor = role_base_name(ancestor);
        if child == ancestor {
            return false;
        }
        let mut pending = vec![child.to_string()];
        let mut seen = HashSet::new();
        while let Some(role_name) = pending.pop() {
            if !seen.insert(role_name.clone()) {
                continue;
            }
            let parents = self
                .types.registry()
                .role_parents
                .get(&role_name)
                .cloned()
                .unwrap_or_default();
            for parent in parents {
                let parent = role_base_name(&parent);
                if parent == ancestor {
                    return true;
                }
                if self.types.registry().roles.contains_key(parent) {
                    pending.push(parent.to_string());
                }
            }
        }
        false
    }

    /// Whether a role source is hidden by a more-derived source in the same
    /// method candidate set. A role explicitly composed by the class is kept:
    /// it is an independent composition even when another directly composed
    /// role derives from it.
    pub(super) fn role_source_is_shadowed(
        &self,
        class_name: &str,
        source: &str,
        sources: &[String],
    ) -> bool {
        let direct_role_bases: HashSet<String> = self
            .types.registry()
            .class_direct_composed_roles
            .get(class_name)
            .into_iter()
            .flat_map(|roles| roles.iter())
            .map(|role| role_base_name(role).to_string())
            .collect();
        let source = role_base_name(source);
        !direct_role_bases.contains(source)
            && sources.iter().any(|child| {
                let child = role_base_name(child);
                child != source && self.role_is_descendant_of(child, source)
            })
    }

    /// Drops, from a role's own freshly-composed method table, each multi
    /// candidate a `does`-parent contributed that this role -- or a nearer
    /// role between them -- already supplies with the same signature.
    ///
    /// Rakudo's role-to-role applier resolves this when `role D does B` is
    /// *compiled*: `B`'s candidates are flattened into `D` with `D`'s own
    /// winning per signature, so `D` ends up with one `m()` (its own) plus
    /// `B`'s `m(Int)`. mutsu instead appended the parent's candidates
    /// verbatim (`registration_role_body.rs`'s `does` handler), leaving `D`
    /// holding two `m()`s and relying on each *consumer* to spot the
    /// duplicate. `class K does D` did, via `role_method_is_shadowed` in
    /// `resolve_class_stub_requirements` -- but punning `D` directly
    /// (`D.new`) builds its method table by a different route and never
    /// reached that pass, so the pun kept both copies and every call died
    /// with "Ambiguous call ... (D $:: *%_), (D $:: *%_)": the same
    /// signature printed twice. Air::Plugin::Donate is exactly that shape
    /// (`multi method HTML` over Air::Functional's `Tag`, instantiated as a
    /// pun), and it is why this moved to the one canonical point instead of
    /// being patched into a second consumer.
    ///
    /// Only `multi` candidates are considered: a non-`multi` collision is a
    /// composition conflict, which is diagnosed elsewhere and must not be
    /// silently resolved here.
    pub(super) fn prune_role_parent_shadowed_multis(
        &self,
        methods: &mut super::declared_map::DeclaredMap<Vec<MethodDef>>,
    ) {
        for defs in methods.values_mut() {
            if defs.len() < 2 {
                continue;
            }
            keep_first_of_repeated_multis(defs);
            let all = defs.clone();
            defs.retain(|candidate| {
                if !candidate.is_multi {
                    return true;
                }
                // No source at all means this role declared the candidate
                // itself, so nothing can be nearer than it.
                let Some(source) = candidate
                    .original_role
                    .as_deref()
                    .or(candidate.role_origin.as_deref())
                else {
                    return true;
                };
                let source = role_base_name(source);
                !all.iter().any(|other| {
                    // The invocant's own constraint is part of what makes a
                    // multi candidate distinct: `multi method Str(::?ROLE:U:)`
                    // and `multi method Str(::?ROLE:D:)` are two candidates,
                    // not one shadowing the other. Comparing without it
                    // (`method_signatures_match`) let a child role that
                    // overrode only the `:D:` half delete the parent's `:U:`
                    // half as well, so `Hash::Ordered.Str` on the TYPE object
                    // died with "Cannot resolve caller Str(Hash::Ordered:U:)"
                    // — rakudo answers the parent's `:U:` candidate there.
                    if !other.is_multi
                        || !crate::runtime::registration::method_signatures_match_with_invocant_definedness(
                            candidate, other,
                        )
                        || multi_constraints_distinguish(candidate, other)
                    {
                        return false;
                    }
                    match other
                        .original_role
                        .as_deref()
                        .or(other.role_origin.as_deref())
                    {
                        // Declared by the role being registered: it is the
                        // most derived participant by construction.
                        None => true,
                        Some(other_source) => {
                            self.role_is_descendant_of(role_base_name(other_source), source)
                        }
                    }
                })
            });
        }
    }

    /// Whether a multi candidate was inherited from a role ancestor that a
    /// more-derived role has replaced with the same signature.
    pub(super) fn role_method_is_shadowed(
        &self,
        class_name: &str,
        candidate: &MethodDef,
        defs: &[MethodDef],
    ) -> bool {
        let Some(source) = candidate
            .original_role
            .as_ref()
            .or(candidate.role_origin.as_ref())
        else {
            return false;
        };
        let sources: Vec<String> = defs
            .iter()
            .filter(|other| {
                // Invocant-aware, for the same reason as
                // `prune_role_parent_shadowed_multis`: a child role that
                // overrides only the `:D:` half of a `:U:`/`:D:` multi pair
                // does not shadow the parent's `:U:` half.
                other.is_multi
                    && crate::runtime::registration::method_signatures_match_with_invocant_definedness(candidate, other)
                    && !multi_constraints_distinguish(candidate, other)
            })
            .filter_map(|other| {
                other
                    .original_role
                    .as_ref()
                    .or(other.role_origin.as_ref())
                    .cloned()
            })
            .collect();
        self.role_source_is_shadowed(class_name, source, &sources)
    }

    pub(super) fn detect_unresolved_role_method_conflicts(
        &self,
        class_name: &str,
    ) -> Result<(), RuntimeError> {
        // ADR-0019 F4c-9a-1: cut over from `class_def.methods` to the
        // canonical table. `resolve_class_stub_requirements` (called just
        // before this by `finalize_class_registration`) dual-writes every
        // `class_def.methods` mutation to the registry via the mutator API
        // (F4c-3), so unlike the pre-dual-write-bridge era this function's
        // own F4c-1 shadow check used to worry about, the two are now kept
        // in lockstep even mid-`finalize_class_registration` -- confirmed
        // empirically via that same shadow check reporting zero mismatches
        // across the full local `t/` suite (3185 files) and the S12/S14
        // role-composition roast subset (122 files) before this cutover.
        let registry = self.types.registry();
        for method_name in registry.owner_method_names(class_name) {
            let method_name = method_name.resolve();
            let Some(defs) = registry.user_method_overloads(class_name, &method_name) else {
                continue;
            };
            // Check non-multi methods. Public and private methods that share a
            // base name live in separate namespaces (dispatch filters on privacy),
            // so a public `foo` from one role and a private `!foo` from another do
            // NOT conflict — check each privacy class independently.
            for is_private in [false, true] {
                let non_multi: Vec<&MethodDef> = defs
                    .iter()
                    .filter(|d| {
                        !d.is_multi
                            && d.is_private == is_private
                            && !crate::runtime::registration::is_stub_routine_body(&d.body)
                    })
                    .collect();
                let class_defined_non_multi = non_multi.iter().any(|d| d.role_origin.is_none());
                if !class_defined_non_multi {
                    let mut seen: Vec<&MethodDef> = Vec::new();
                    for def in &non_multi {
                        if !seen.iter().any(|other| same_role_declaration(def, other)) {
                            seen.push(def);
                        }
                    }
                    if seen.len() > 1 {
                        return Err(crate::runtime::types::unresolved_method_error(
                            &method_name,
                            class_name,
                            &conflicting_role_names(&seen),
                        ));
                    }
                }
            }

            // Check multi methods: detect per-signature conflicts from different roles
            let multi_defs: Vec<&MethodDef> = defs
                .iter()
                .filter(|d| d.is_multi && !crate::runtime::registration::is_stub_routine_body(&d.body))
                .collect();
            if multi_defs.len() > 1 {
                // Group by signature, check if any signature has methods from multiple roles
                // without a class-provided resolution
                let mut checked: Vec<Vec<String>> = Vec::new();
                for (i, def_a) in multi_defs.iter().enumerate() {
                    let sig = crate::runtime::registration::method_positional_signature(def_a);
                    if checked.contains(&sig) {
                        continue;
                    }
                    checked.push(sig);
                    // Find all methods with matching signature. Identify each
                    // candidate by its ORIGINAL defining role (diamond detection,
                    // mirroring the non-multi path above): a multi method composed
                    // transitively via several roles (`role R { multi method m }`,
                    // `role S does R`, `class C does S`) traces back to the same
                    // original role through every path and so is NOT a conflict.
                    // Using `role_origin` (the immediate composition source) instead
                    // would wrongly see it as `(S, R)` and demand resolution.
                    let mut roles_for_sig: Vec<String> = Vec::new();
                    let mut same_sig: Vec<&MethodDef> = vec![def_a];
                    let mut class_resolves = def_a.role_origin.is_none();
                    if let Some(r) = def_a.original_role.as_ref().or(def_a.role_origin.as_ref())
                        && !roles_for_sig.contains(r)
                    {
                        roles_for_sig.push(r.clone());
                    }
                    for def_b in multi_defs.iter().skip(i + 1) {
                        if crate::runtime::registration::method_signatures_match(def_a, def_b)
                            && !multi_constraints_distinguish(def_a, def_b)
                        {
                            if def_b.role_origin.is_none() {
                                class_resolves = true;
                            }
                            same_sig.push(def_b);
                            if let Some(r) =
                                def_b.original_role.as_ref().or(def_b.role_origin.as_ref())
                                && !roles_for_sig.contains(r)
                            {
                                roles_for_sig.push(r.clone());
                            }
                        }
                    }
                    if roles_for_sig.len() > 1 && !class_resolves {
                        // A role can replace an inherited multi candidate with
                        // the same signature. The flattened method table still
                        // carries the ancestor's source role, but Rakudo does
                        // not demand a class resolution for that shadowed
                        // candidate. An ancestor explicitly composed by the
                        // class remains a real independent candidate: `class C
                        // does Child does Base` must still report a conflict.
                        let all_sources = roles_for_sig.clone();
                        let shadowed_sources: HashSet<String> = roles_for_sig
                            .iter()
                            .filter(|source| {
                                self.role_source_is_shadowed(class_name, source, &all_sources)
                            })
                            .cloned()
                            .collect();
                        roles_for_sig.retain(|role| !shadowed_sources.contains(role));
                    }
                    if roles_for_sig.len() > 1 && !class_resolves {
                        same_sig.retain(|def| {
                            def.original_role
                                .as_ref()
                                .or(def.role_origin.as_ref())
                                .is_some_and(|role| roles_for_sig.contains(role))
                        });
                        // The signature shown is that of the role named first.
                        let within_one_role = same_sig
                            .iter()
                            .all(|def| def.role_origin == same_sig[0].role_origin);
                        let shown = if within_one_role {
                            same_sig[0]
                        } else {
                            same_sig[same_sig.len() - 1]
                        };
                        return Err(crate::runtime::types::unresolved_multi_error(
                            &method_name,
                            class_name,
                            shown,
                            &conflicting_role_names(&same_sig),
                        ));
                    }
                }
            }
        }

        Ok(())
    }


    /// Format the candidate signatures of a (multi) method across the
    /// receiver class's MRO, e.g. `(WorkingTie: Int $z, *%_)`. Used to build a
    /// Raku-style `X::Multi::NoMatch` message naming the invocant type and the
    /// available candidates. `boundary_owner`, when `Some`, mirrors
    /// `resolve_method_with_owner_impl`'s boundary parameter (ADR-0019 E9c-2):
    /// a proto `{*}` redispatch's no-match diagnostic should list only the
    /// candidates that redispatch can actually reach (at or below the
    /// proto's owner), not an ancestor's candidates beyond it. Ordinary
    /// (non-proto) dispatch passes `None`.
    // Cost: O(m), m = candidates across the class's MRO.
    pub(crate) fn format_method_candidate_signatures(
        &self,
        receiver_class_name: &str,
        method_name: &str,
        boundary_owner: Option<Symbol>,
    ) -> Vec<String> {
        self.listed_method_candidates(receiver_class_name, method_name, boundary_owner)
            .into_iter()
            .map(|(signature, _)| signature)
            .collect()
    }

    /// [`Self::format_method_candidate_signatures`], each with its candidate.
    // Cost: O(m), m = candidates across the class's MRO.
    pub(crate) fn listed_method_candidates(
        &self,
        receiver_class_name: &str,
        method_name: &str,
        boundary_owner: Option<Symbol>,
    ) -> Vec<(String, MethodDef)> {
        let mro = self.types.mro_readonly(receiver_class_name);
        let truncate_at =
            boundary_owner.and_then(|owner| mro.iter().position(|cn| Symbol::intern(cn) == owner));
        let mro = match truncate_at {
            Some(pos) => &mro[..=pos],
            None => &mro[..],
        };
        // Rakudo lists the candidates of the ancestors first, each under its own
        // class, up to the nearest one whose method is no `multi`.
        let mut by_class: Vec<Vec<(String, MethodDef)>> = Vec::new();
        for cn in mro {
            let is_ancestor = cn.as_str() != receiver_class_name;
            let registry = self.types.registry();
            let Some(overloads) = registry.user_method_overloads(cn.as_str(), method_name) else {
                continue;
            };
            // Rendering looks subsets up in the same registry.
            drop(registry);
            if is_ancestor && overloads.iter().any(|def| !def.is_multi && !def.is_private) {
                break;
            }
            // The class's own candidates come before the ones a role brought.
            let (own, composed): (Vec<_>, Vec<_>) =
                overloads.iter().partition(|def| def.role_origin.is_none());
            by_class.push(
                own.into_iter()
                    .chain(composed)
                    .filter(|def| !(def.is_private || (def.is_my && is_ancestor)))
                    .map(|def| (format_method_def_signature(def, cn, Some(self)), def.clone()))
                    .collect(),
            );
        }
        by_class.into_iter().rev().flatten().collect()
    }

}

/// Whether two composed methods are one role's declaration reaching the class
/// twice (a diamond, or the same role named twice). The same role composed with
/// other arguments (`does R[1] does R[2]`) is another declaration.
fn same_role_declaration(a: &MethodDef, b: &MethodDef) -> bool {
    let origin = |def: &MethodDef| def.original_role.clone().or_else(|| def.role_origin.clone());
    origin(a) == origin(b)
        && same_role_arguments(&a.role_param_bindings, &b.role_param_bindings)
}

/// The roles a conflict message names for `defs`: those the class composes,
/// last first, or -- when one of them brought every candidate -- the roles that
/// one composed them from, in order.
fn conflicting_role_names(defs: &[&MethodDef]) -> Vec<String> {
    let display = |name: Option<&String>| {
        crate::value::user_facing_type_name(name.map_or("", String::as_str)).into_owned()
    };
    let mut composed: Vec<&MethodDef> = Vec::new();
    for def in defs {
        if !composed.iter().any(|other| {
            other.role_origin == def.role_origin
                && same_role_arguments(&other.role_param_bindings, &def.role_param_bindings)
        }) {
            composed.push(def);
        }
    }
    if composed.len() > 1 {
        composed.iter().rev().map(|def| display(def.role_origin.as_ref())).collect()
    } else {
        defs.iter()
            .map(|def| display(def.original_role.as_ref().or(def.role_origin.as_ref())))
            .collect()
    }
}

/// Whether two multi-method candidates whose positional type signatures
/// match are nonetheless distinguished by value-level constraints: a
/// differing literal parameter (`multi method f(1)` vs `f(3)`) or a
/// `where` clause on either side. Raku composes such candidates from
/// different roles into one candidate set instead of demanding the class
/// resolve a conflict (`where` equality is undecidable, so any `where` is
/// treated as distinguishing).
pub(super) fn multi_constraints_distinguish(a: &MethodDef, b: &MethodDef) -> bool {
    let positionals = |def: &MethodDef| -> Vec<(Option<Value>, bool)> {
        def.param_defs
            .iter()
            .filter(|pd| !(pd.named || (pd.slurpy && pd.name.starts_with('%'))))
            .map(|pd| {
                (
                    pd.literal_value.as_ref().map(|lit| lit.to_value()),
                    pd.where_constraint.is_some(),
                )
            })
            .collect()
    };
    let pa = positionals(a);
    let pb = positionals(b);
    pa.iter()
        .zip(pb.iter())
        .any(|((lit_a, wh_a), (lit_b, wh_b))| {
            *wh_a
                || *wh_b
                || match (lit_a, lit_b) {
                    (Some(va), Some(vb)) => va != vb,
                    (None, None) => false,
                    _ => true,
                }
        })
}

pub(super) fn role_base_name(name: &str) -> &str {
    name.split_once('[').map(|(base, _)| base).unwrap_or(name)
}

/// One candidate's signature as `X::Multi::NoMatch` lists it:
/// `(Inv $:: Int $x, *%_)`, the invocant typed `receiver` unless the
/// candidate declares its own.
// Cost: O(p), p = the candidate's parameters.
pub(crate) fn format_method_def_signature(
    def: &MethodDef,
    receiver_class_name: &str,
    interp: Option<&Interpreter>,
) -> String {
    let info = method_def_signature(def, receiver_class_name);
    crate::value::signature::signature_gist(&info, interp.map(|i| i as _))
}

/// [`format_method_def_signature`] as `.raku` spells it, a nameless parameter
/// with its sigil (`Int $`): what the errors about composing roles show.
// Cost: O(p), p = the candidate's parameters.
pub(crate) fn raku_method_def_signature(def: &MethodDef, receiver_class_name: &str) -> String {
    let info = method_def_signature(def, receiver_class_name);
    let raku = crate::value::signature::signature_raku(&info, None);
    raku.strip_prefix(':').unwrap_or(&raku).to_string()
}

/// The signature of the candidate `def` with what the declaration leaves out:
/// the invocant, typed `receiver_class_name`, and `*%_`.
// Cost: O(p), p = the candidate's parameters.
fn method_def_signature(
    def: &MethodDef,
    receiver_class_name: &str,
) -> crate::value::signature::SigInfo {
    use crate::value::signature::{SigHome, param_defs_to_sig_info};
    let mut defs = def.param_defs.to_vec();
    match defs.iter_mut().find(|pd| pd.is_invocant) {
        Some(invocant) if invocant.is_implicit_invocant() && invocant.type_constraint.is_none() => {
            invocant.type_constraint = Some(receiver_class_name.to_string());
        }
        Some(_) => {}
        None => defs.insert(
            0,
            crate::runtime::methods_classhow_lookup::make_invocant_param(receiver_class_name),
        ),
    }
    if !defs.iter().any(|pd| {
        pd.slurpy
            && (pd.name.starts_with('%') || crate::value::signature::is_capture_param(pd))
    }) {
        defs.push(crate::runtime::methods_classhow_lookup::implicit_named_slurpy_param());
    }
    param_defs_to_sig_info(&defs, def.return_type.clone(), SigHome::Routine)
}

impl crate::runtime::type_state::TypeState {
    /// Whether a type was declared under Raku 6.e+ semantics, keyed on the
    /// type's *declaration* revision (captured as type metadata). DESTROY/BUILD
    /// run long after parsing, when the globally-current language version may
    /// have been reset to the default, so reading that global would be wrong.
    pub(crate) fn type_decl_is_6e(&self, name: &str) -> bool {
        match self.type_metadata
            .get(name)
            .and_then(|meta| meta.get("language-revision"))
            .map(Value::view)
        {
            Some(ValueView::Str(rev)) => rev.as_str() >= "e",
            _ => crate::parser::current_language_version().starts_with("6.e"),
        }
    }
}


impl crate::runtime::type_state::TypeState {
    /// Whether ANY registered user class or role defines a `DESTROY`
    /// submethod. This is exactly the predicate `run_pending_instance_destroys`
    /// dispatches on (`class_def.methods.get("DESTROY")` / role submethods) —
    /// builtin native-method DESTROYs (IO::Handle etc.) live in
    /// `native_methods` and are not queued through the GC finalize path, so
    /// they do not count. Used to skip the program-end cycle collect when no
    /// DESTROY could possibly fire (`gc::collect_at_program_end`). Called once
    /// at exit.
    ///
    /// Scans the method table's rows for a user `DESTROY` and checks the
    /// owner is a class, instead of probing `(class, "DESTROY")` for every
    /// registered class: that interned two names per class — 892 interns of
    /// already-interned names on a bare script's exit (#10961).
    // Cost: O(m + r), m = method-table rows, r = roles.
    pub(crate) fn registry_has_destroy_methods(&self) -> bool {
        let reg = self.registry();
        // A name nothing ever interned cannot be a method-table key.
        Symbol::lookup("DESTROY").is_some_and(|destroy| {
            reg.method_entries.iter().any(|(key, entry)| {
                key.name == destroy
                    && !entry.user_candidates.is_empty()
                    && reg.classes.contains_key(key.owner.as_str())
            })
        }) || reg
            .roles
            .values()
            .any(|rd| rd.methods.contains_key("DESTROY"))
    }

    /// Compute the C3 MRO for `class_name`. Delegates to the pure-registry
    /// [`Registry::compute_class_mro`] under a single read guard.
    pub(super) fn compute_class_mro(
        &mut self,
        class_name: &str,
        stack: &mut Vec<String>,
    ) -> Result<Vec<String>, RuntimeError> {
        self.registry().compute_class_mro(class_name, stack)
    }
}

#[cfg(test)]
#[path = "class_destroy_detect_tests.rs"]
mod destroy_detect_tests;

/// Of the `multi`s a role body itself declares with one and the same
/// signature, keep the first: Rakudo's role applier passes over a candidate
/// the target already has. (In a class body they are ambiguous.)
// Cost: O(c^2 * p), c = candidates, p = parameters.
fn keep_first_of_repeated_multis(defs: &mut Vec<MethodDef>) {
    let own = |def: &MethodDef| def.is_multi && def.original_role.is_none() && def.role_origin.is_none();
    let mut at = 0;
    while at < defs.len() {
        let repeated = own(&defs[at])
            && defs[..at].iter().any(|before| {
                own(before)
                    && crate::runtime::registration::method_signatures_match_with_invocant_definedness(before, &defs[at])
                    && !multi_constraints_distinguish(before, &defs[at])
            });
        if repeated {
            defs.remove(at);
        } else {
            at += 1;
        }
    }
}
