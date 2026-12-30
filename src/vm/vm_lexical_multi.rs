//! A `my multi` family a routine body declares, run without the registry
//! (ADR-0113, #25495).
//!
//! Registering the candidates cost every call of the enclosing routine the
//! whole declaration path, a fresh ranking and the registry's restore. The
//! compiler proves what it proves for a frame-lexical `my sub`
//! (`compiler/frame_lexical_family.rs`): the body only calls the family by its
//! bare name. So the candidates are derived once, all together, by an ordinary
//! registration that is rolled back, and a call ranks them itself.
//!
//! What a call cannot settle that way (a Junction or Proxy argument, a family
//! under a `proto` with a body, a call no candidate takes) puts the candidates
//! into the registry for the length of that call and goes by name.

use super::*;
use crate::ast::FunctionDef;
use crate::compiled_lazy::RoutineBodySlot;
use crate::opcode::FrameLexicalRef;
use crate::runtime::call_site::CallSite;
use crate::runtime::{MultiCandidateList, MultiRemaining};

/// The candidates a call of the family ranks, as its declaration derived them.
#[derive(Debug)]
pub(crate) struct LexicalFamily {
    /// Narrowest first: the family's own candidates and those of the outer
    /// family it extends.
    candidates: MultiCandidateList,
    /// What each of `candidates` runs, index for index.
    targets: Vec<FrameLexicalTarget>,
    /// The registry rows of the candidates.
    rows: Vec<(Symbol, Arc<FunctionDef>)>,
    /// A visible `proto` with a body or an empty signature decides the call.
    by_name_only: bool,
    /// The winner can depend on more than the types of the arguments.
    value_dependent: bool,
    /// The outer rows are the declaring routine's lexical outers for certain.
    /// Else another running routine may have declared one, and the family is
    /// derived again by each declaration.
    settled: bool,
    /// Declared by a unit-level routine: any other routine's candidate in the
    /// registry is foreign to it.
    unit_level: bool,
}

/// This interpreter's families.
pub(crate) type LexicalFamilies = rustc_hash::FxHashMap<FrameLexicalRef, Arc<LexicalFamily>>;

/// The settled families every interpreter of the process shares, as the
/// frame-lexical derivations are.
fn shared_families() -> &'static std::sync::RwLock<LexicalFamilies> {
    static TABLE: std::sync::OnceLock<std::sync::RwLock<LexicalFamilies>> =
        std::sync::OnceLock::new();
    TABLE.get_or_init(Default::default)
}

impl LexicalFamily {
    // Cost: O(1).
    pub(crate) fn candidates(&self) -> &[Arc<FunctionDef>] {
        &self.candidates
    }
}

impl Interpreter {
    /// `RegisterDecl` of a candidate of the family `r`: derive the whole
    /// family the first time, register nothing.
    // Cost: O(1) expected; the first time as registering every candidate.
    pub(super) fn exec_declare_lexical_family(
        &mut self,
        code: &CompiledCode,
        r: FrameLexicalRef,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        if self
            .lexicals
            .lexical_families
            .get(&r)
            .is_some_and(|family| family.settled)
        {
            return Ok(());
        }
        let shared = shared_families()
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get(&r)
            .cloned();
        let family = match shared {
            Some(family) => family,
            None => {
                let snapshot = self.snapshot_routine_registry();
                let family = self.derive_lexical_family(code, r, compiled_fns);
                self.restore_routine_registry(snapshot);
                let family = Arc::new(family?);
                if family.settled {
                    shared_families()
                        .write()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .entry(r)
                        .or_insert_with(|| Arc::clone(&family));
                }
                family
            }
        };
        crate::runtime::cow_table_mut(&mut self.lexicals.lexical_families).insert(r, family);
        Ok(())
    }

    /// Register the candidates of `r` that `code` declares and read the family
    /// back; the caller restores the registry.
    // Cost: O(c) registrations plus O(c log c) ranking, c = candidates.
    fn derive_lexical_family(
        &mut self,
        code: &CompiledCode,
        r: FrameLexicalRef,
        compiled_fns: &CompiledFns,
    ) -> Result<LexicalFamily, RuntimeError> {
        let mut own: Vec<Symbol> = Vec::new();
        for (idx, plan) in code.sub_decl_plans.iter().enumerate() {
            let Some(key) = plan.compiled_routine_keys.first() else {
                continue;
            };
            if plan.frame_lexical == Some(r) && !own.contains(key) {
                own.push(*key);
                self.exec_register_sub_op_in_registry(code, idx as u32, compiled_fns)?;
                self.start_from_site_prototype(code, idx as u32, false)?;
            }
        }
        let name = r.name.as_str();
        let candidates = Arc::new(self.resolve_all_multi_candidates_indexed(name));
        let is_own = |def: &FunctionDef| {
            def.routine_body().is_some_and(|body| {
                own.iter()
                    .filter_map(|key| compiled_fns.get_lazy(key))
                    .any(|own| Arc::ptr_eq(own, body.source()))
            })
        };
        let unit_level = crate::runtime::block_routine_shadow::is_unit_level_routine(code);
        let settled = unit_level
            || candidates.iter().all(|def| {
                is_own(def)
                    || def
                        .routine_body()
                        .is_none_or(|body| !body.get().code.declared_in_routine)
            });
        let mut by_name_only = self.resolve_proto_function(name).is_some_and(|proto| {
            proto.empty_sig
                || !crate::runtime::dispatch_proto_rewrite::is_only_star_block(&proto.body)
        });
        let mut targets = Vec::with_capacity(candidates.len());
        for def in candidates.iter() {
            let Some(cf) = def.compiled_fn().cloned() else {
                by_name_only = true;
                break;
            };
            targets.push(FrameLexicalTarget {
                cf,
                package: def.package,
                name: r.name,
                def: Some(Arc::clone(def)),
            });
        }
        let value_dependent = candidates
            .iter()
            .any(|def| self.def_has_value_dependent_param(def));
        let keys = self.fn_keys_for_base(name);
        let rows = {
            let routines = self.types.routines();
            keys.iter()
                .filter_map(|key| Some((*key, routines.function_def(*key)?)))
                .filter(|(_, def)| {
                    candidates
                        .iter()
                        .any(|cand| cand.body_fingerprint() == def.body_fingerprint())
                })
                .collect()
        };
        Ok(LexicalFamily {
            candidates,
            targets,
            rows,
            by_name_only,
            value_dependent,
            settled,
            unit_level,
        })
    }

    /// The family `r`, when it is one.
    // Cost: O(1) expected.
    #[inline]
    pub(crate) fn lexical_family(&self, r: FrameLexicalRef) -> Option<Arc<LexicalFamily>> {
        self.lexicals.lexical_families.get(&r).cloned()
    }

    /// Call the family with `args`. `None`, with nothing run, when the call has
    /// to go by name (see the module doc comment).
    // Cost: O(a) for a remembered winner, a = arguments; else O(c log c) plus
    // the bind attempts, c = candidates. Then the candidate's body.
    pub(crate) fn call_lexical_family(
        &mut self,
        code: Option<&CompiledCode>,
        (r, family): (FrameLexicalRef, &Arc<LexicalFamily>),
        args: &[Value],
        arg_sources: Option<Vec<Option<String>>>,
        compiled_fns: &CompiledFns,
        site: &CallSite,
    ) -> Result<Option<Value>, RuntimeError> {
        if family.by_name_only
            || args.iter().any(|arg| {
                arg.passes_junction()
                    || Self::extract_junction_from_arg(arg).is_some()
                    || super::vm_call_helpers::bound_proxy(arg).is_some()
            })
        {
            return Ok(None);
        }
        let Some(at) = self.lexical_family_winner((r, family), args, site)? else {
            // Asking again by name would run a `where` a second time.
            return Err(self.with_lexical_family_registered(r.name, family, |this| {
                this.multi_no_match_error(r.name.as_str(), args)
            }));
        };
        let def = &family.candidates[at];
        // A routine the candidate calls can defer (`nextsame`) through it.
        let dispatch_token = self.dispatch.next_dispatch_token();
        self.dispatch.multi_dispatch_stack.push((
            r.name.resolve(),
            MultiRemaining::new(Arc::clone(&family.candidates), Some(def.body_fingerprint())),
            args.to_vec(),
            crate::runtime::builtins_dispatch_next::rw_scalar_positional_params(&def.param_defs),
            dispatch_token,
        ));
        // The ranking has run the winner's `where` clauses on these arguments.
        let site = CallSite {
            skip_constraint_recheck: def
                .param_defs
                .iter()
                .any(|pd| pd.where_constraint.is_some()),
            ..site.clone()
        };
        let result = self.call_frame_lexical_target(
            code,
            &family.targets[at],
            args.to_vec(),
            arg_sources,
            compiled_fns,
            &site,
        );
        self.dispatch.pop_multi_dispatch();
        result.map(Some)
    }

    /// [`Self::call_lexical_family`] for a caller without a chunk to go by name
    /// from (a TRIR body).
    // Cost: as `call_lexical_family`; by name, as
    // `with_lexical_family_registered`.
    pub(crate) fn call_lexical_family_values(
        &mut self,
        (r, family): (FrameLexicalRef, &Arc<LexicalFamily>),
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
        site: &CallSite,
    ) -> Result<Value, RuntimeError> {
        if let Some(result) =
            self.call_lexical_family(None, (r, family), &args, None, compiled_fns, site)?
        {
            return Ok(result);
        }
        self.with_lexical_family_registered(r.name, family, |this| {
            let name = r.name.as_str();
            if let Some(threaded) = this.autothread_family_call_by_name(name, &args)? {
                return Ok(threaded);
            }
            this.call_function_at(name, args, site)
        })
    }

    /// The index of the candidate that takes `args`; `None` when none does.
    // Cost: as `call_lexical_family`, without the body.
    fn lexical_family_winner(
        &mut self,
        (r, family): (FrameLexicalRef, &Arc<LexicalFamily>),
        args: &[Value],
        site: &CallSite,
    ) -> Result<Option<usize>, RuntimeError> {
        let key = if family.value_dependent || !family.settled {
            None
        } else {
            self.multi_arg_type_keys_with_named_at(args, site)
                .map(|keys| (r, keys))
        };
        if let Some(key) = &key
            && let Some(at) =
                self.caches
                    .lexical_family_winners
                    .get(self.caches.fn_resolve_gen, key, || {
                        self.dispatch.fn_family_gens.of_name(r.name)
                    })
        {
            return Ok(Some(at));
        }
        let keyed = family
            .candidates
            .iter()
            .map(|def| (String::new(), Arc::clone(def)))
            .collect();
        let winner =
            self.choose_best_in_scope_candidate(r.name.as_str(), args, keyed, None, site)?;
        let at = winner.and_then(|winner| {
            family
                .candidates
                .iter()
                .position(|def| Arc::ptr_eq(def, &winner))
        });
        if let (Some(key), Some(at)) = (key, at) {
            self.caches.lexical_family_winners.insert(
                self.caches.fn_resolve_gen,
                self.caches.fn_resolve_gen,
                || self.dispatch.fn_family_gens.of_name(r.name),
                key,
                at,
            );
        }
        Ok(at)
    }

    /// Run `call` with the candidates of `family` in the registry, as the
    /// declaration would have left them.
    // Cost: O(t) beyond `call`, t = the registry (copied for the length of the
    // call), and the name's cached resolutions are dropped.
    pub(crate) fn with_lexical_family_registered<T>(
        &mut self,
        name: Symbol,
        family: &LexicalFamily,
        call: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let snapshot = self.snapshot_routine_registry();
        let foreign: Vec<Symbol> = if family.unit_level {
            self.fn_keys_for_base(name.as_str())
                .iter()
                .filter(|key| !family.rows.iter().any(|(own, _)| own == *key))
                .copied()
                .collect()
        } else {
            Vec::new()
        };
        {
            let mut routines = self.types.routines_mut();
            let functions = routines.functions_mut();
            for key in &foreign {
                functions.remove(key);
            }
            for (key, def) in &family.rows {
                functions.insert(*key, Arc::clone(def));
            }
        }
        self.invalidate_fn_resolution_for_keys([name]);
        let out = call(self);
        self.restore_routine_registry(snapshot);
        out
    }
}
