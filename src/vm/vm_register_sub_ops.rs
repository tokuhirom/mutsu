//! Lambda/block-closure creation and sub/proto/token registration ops.
use super::*;
use crate::compiled_lazy::RoutineBodySlot;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;
use crate::value::HostValueExt;
use crate::value::StmtConstantExt;
use crate::value::{FunctionDefHostExt, ParamDefHostExt};

impl Interpreter {
    /// A parameter may carry a trait the signature machinery does not know
    /// (`sub f($x is nonesuch)`). That is legal only when some user
    /// `trait_mod:<is>` accepts a `Parameter` — Cro::HTTP::Router declares
    /// `multi trait_mod:<is>(Parameter:D $param, :$query!)` and friends. The
    /// parser therefore records the name instead of rejecting it, and the
    /// declaration site checks it here, the same way a *sub*-level custom trait
    /// is checked in `exec_register_proto_sub_op`.
    pub(crate) fn check_param_custom_traits(
        &mut self,
        params: &[crate::ast::ParamDef],
    ) -> Result<(), RuntimeError> {
        for p in params.iter() {
            for trait_name in &p.traits {
                if crate::parser::is_builtin_param_trait(trait_name) {
                    continue;
                }
                // `$x will NAME BLOCK`: `trait_mod:<will>(Parameter, BLOCK, :NAME)`.
                let will_phase = crate::ast::routine_trait::will_phase(trait_name);
                let (kind, handler) = match will_phase {
                    Some(_) => ("will", "trait_mod:<will>"),
                    None => ("is", "trait_mod:<is>"),
                };
                let unknown = || {
                    crate::runtime::unknown_traits::unknown_trait_error(
                        kind,
                        will_phase.unwrap_or(trait_name),
                        "a parameter",
                    )
                };
                let does = crate::ast::routine_trait::does_type(trait_name).is_some();
                if !does && !self.has_trait_mod_handler(handler) {
                    return Err(unknown());
                }
                // Hand the candidate a real Parameter, the way raku does. A
                // dispatch failure with no matching candidate means no
                // candidate accepts this trait name, which is raku's
                // compile-time "unknown trait" error (see the discrimination
                // below).
                // Every trait of the declaration mutates the same object: the
                // one the first trait got, kept on the declaration.
                let param_val = p.trait_meta().get().unwrap_or_else(|| {
                    crate::value::signature::fresh_parameter_value_from_param_def(p, Some(&*self))
                });
                // A trait written with its own argument (`is option<!>`,
                // `is encoded('utf8')`) must hand that value to the candidate
                // instead of a bare `True` -- Getopt::Long's own
                // `multi trait_mod:<is>(Parameter $p, Argument :option($arg)!)`
                // and its `Str:D :getopt(:$option)!` sibling both reject `True`
                // outright, so `is option<!>` never matched anything and always
                // reported "unknown trait" (#8560) even though a real candidate
                // was right there. `p.trait_args` is sparse -- most traits carry
                // no argument and still dispatch with `True`, exactly as before.
                let arg_value = match p.trait_args.iter().find(|(name, _)| name == trait_name) {
                    Some((_, expr)) => {
                        let body = [Stmt::Expr(expr.clone())];
                        self.vm_eval_block_value(&body)?
                    }
                    None => Value::TRUE,
                };
                if does {
                    self.apply_routine_does_trait(param_val.clone(), arg_value, &[])?;
                    p.trait_meta().set(param_val);
                    continue;
                }
                let args = match will_phase {
                    Some(phase) => vec![
                        param_val.clone(),
                        arg_value,
                        Value::pair(phase.to_string(), Value::TRUE),
                    ],
                    None => vec![
                        param_val.clone(),
                        Value::pair(trait_name.clone(), arg_value),
                    ],
                };
                let call_result = loan_env!(self, call_trait_mod(handler, args));
                // Discriminate "no candidate accepted this trait" (raku's
                // unknown-trait error) from a real error a matched candidate's
                // own body raised, the same way the sub-level custom-trait
                // dispatch already does (`Self::is_trait_mod_no_candidate` in
                // `registration_sub.rs`). Collapsing both into `unknown()`
                // hid genuine bugs in a trait handler's body behind a
                // misleading "Can't use unknown trait" message.
                if let Err(e) = call_result {
                    if Self::is_no_candidate_of(&e, handler) {
                        return Err(unknown());
                    }
                    return Err(e);
                }
                // A trait body is almost always `$param does SomeRole(...)`,
                // which reblesses the object in place and seeds the role's
                // attributes on it. Keep the object on the declaration:
                // `Signature.params` hands out this very `Parameter`, role,
                // attribute values and all, as Rakudo's one compile-time
                // object does (#13528).
                p.trait_meta().set(param_val);
            }
            if let Some(subs) = &p.sub_signature {
                self.check_param_custom_traits(subs)?;
            }
        }
        Ok(())
    }

    /// Evaluate the `C[T]` parameter types of a block or anonymous routine
    /// being created. Such a type is the value `C.^parameterize(T)` returns,
    /// evaluated in the scope that declares the closure (rakudo evaluates it
    /// when it compiles the signature), where a lexical `my subset` the type
    /// arguments name is visible; a `.signature` read later from another
    /// unit's frame (JSONHound's rule set) then reports that value.
    // Cost: O(p), p = parameters; a spelling already evaluated is one cache
    // probe, a new one runs its `^parameterize` once.
    pub(crate) fn resolve_closure_parameterizations(
        &mut self,
        param_defs: &[crate::ast::ParamDef],
    ) {
        if param_defs.iter().any(|p| {
            p.type_constraint
                .as_deref()
                .is_some_and(|t| t.ends_with(']'))
        }) {
            self.resolve_decl_parameterizations(param_defs, None);
        }
    }

    /// `OpCode::MakeLambda`: a pointy block or a WhateverCode. See
    /// [`Interpreter::build_closure`].
    pub(crate) fn exec_make_lambda_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        cc_idx: Option<u32>,
        is_whatever_code: bool,
    ) -> Result<(), RuntimeError> {
        let Stmt::SubDecl {
            param_defs,
            return_type,
            is_rw,
            is_raw,
            ..
        } = &code.stmt_pool[idx as usize]
        else {
            return Err(RuntimeError::new("MakeLambda expects SubDecl"));
        };
        self.check_param_custom_traits(param_defs)?;
        self.resolve_closure_parameterizations(param_defs);
        if !is_whatever_code {
            self.capture_topic_element_in_closure(code, cc_idx, param_defs);
        }
        // See `closure_signature`: the signature is shared, not cloned out here.
        let signature = code.closure_signature(idx as usize);
        let is_pointy =
            cc_idx.is_some_and(|i| code.closure_compiled_codes[i as usize].is_pointy_block);
        let spec = crate::vm::vm_closure_build::ClosureSpec {
            routine_cell: None,
            name: crate::symbol::well_known::anon(),
            empty_sig: signature.params.is_empty() && signature.param_defs.is_empty(),
            signature,
            is_rw: *is_rw,
            is_raw: *is_raw,
            // A pointy block (`-> $x {...}`) is a `Block`, not a `Sub` -- so
            // `.WHAT`/`.^name`/smartmatch report `Block`.
            is_bare_block: is_pointy,
            return_type: return_type.as_deref(),
            callable_type: is_whatever_code.then_some("WhateverCode"),
            // A pointy block or WhateverCode is a block, not a routine: its `$/`
            // and `$!` are its lexical scope's (`-> $x { $x ~~ /o/ }` sets the
            // creator's `$/`). `capture_block_match_var` skips a routine.
            capture_match_var: true,
            // A pointy callback's captures are commonly mutated through method
            // calls the freeze cannot see; see `vm_closure_build`.
            freeze_readonly_captures: false,
        };
        let val = self.build_closure(code, idx, cc_idx, spec);
        self.stack.push(val);
        Ok(())
    }

    /// `OpCode::MakeBlockClosure`: a placeholder block reached as an
    /// expression. It takes no signature of its own (the shared empty one
    /// avoids an `Arc` control-block allocation per creation). See
    /// [`Interpreter::build_closure`].
    pub(super) fn exec_make_block_closure_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        cc_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let Stmt::Block(_) = &code.stmt_pool[idx as usize] else {
            return Err(RuntimeError::new("MakeBlockClosure expects Block"));
        };
        let spec = crate::vm::vm_closure_build::ClosureSpec {
            routine_cell: None,
            name: crate::symbol::well_known::anon(),
            signature: crate::opcode::ClosureSignature {
                params: crate::value::empty_params(),
                param_defs: crate::value::empty_param_defs(),
                param_syms: crate::opcode::empty_signature_param_syms(),
            },
            empty_sig: false,
            is_rw: false,
            is_raw: false,
            is_bare_block: true,
            return_type: None,
            callable_type: None,
            capture_match_var: true,
            freeze_readonly_captures: false,
        };
        let val = self.build_closure(code, idx, cc_idx, spec);
        self.stack.push(val);
        Ok(())
    }

    /// The alias pass of a `RegisterSub` op: the signature's type spellings
    /// that name an alias in the declaring scope, resolved (#11555).
    // Cost: O(s), s = the signature's type spellings (scope lookups).
    pub(super) fn resolve_signature_aliases(
        &self,
        code: &CompiledCode,
        param_defs: &[crate::ast::ParamDef],
        return_type: Option<&str>,
    ) -> crate::runtime::function_table_pending::ResolvedSignature {
        let frame_aliases = self.frame_signature_type_aliases(code, param_defs, return_type);
        let param_defs = self.canonical_signature_param_types_with(param_defs, &frame_aliases);
        let return_type =
            return_type.and_then(|rt| self.declared_type_alias_target_with(rt, &frame_aliases));
        crate::runtime::function_table_pending::ResolvedSignature {
            frame_aliases,
            param_defs,
            return_type,
        }
    }

    pub(super) fn exec_register_sub_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        self.note_static_view_plan(code, idx);
        // ADR-21203: a cache-served mainline's plain routine registers on the
        // first lookup of its name instead.
        if self.module.registration_deferral.is_some() && self.try_defer_registration(code, idx) {
            return Ok(());
        }
        // A declaration sharing a deferred routine's base name registers after
        // it, as in source order (ADR-21203: a write materializes first).
        if self.types.routines().functions.has_pending()
            && let Some(plan) = code.sub_decl_plans.get(idx as usize)
        {
            self.materialize_pending_base(crate::runtime::function_table_pending::pending_base_of(
                plan.name,
            ));
        }
        // mutsu#9111: bind this activation's free-variable aliases, on every
        // execution — a frame-lexical sub derives its definition only once.
        self.bind_lexsub_free_aliases(code, idx, compiled_fns);
        // ADR-0113: a frame-lexical `my sub` registers nothing.
        if let Some((r, multi)) = code
            .sub_decl_plans
            .get(idx as usize)
            .and_then(|plan| Some((plan.frame_lexical?, plan.multi)))
        {
            if multi {
                self.exec_declare_lexical_family(code, r, compiled_fns)?;
                return self.declared_monkey_see_no_eval(code, idx);
            }
            self.exec_declare_frame_lexical_routine(code, idx, r, compiled_fns)?;
            self.start_from_site_prototype(code, idx, true)?;
            return self.declared_monkey_see_no_eval(code, idx);
        }
        // #17771: a block's own plain operator routine binds in the block's
        // operator set, not in the registry.
        if let Some(set) = code
            .sub_decl_plans
            .get(idx as usize)
            .and_then(|plan| plan.block_operator_set)
        {
            return self.exec_declare_block_operator(code, idx, set, compiled_fns);
        }
        self.exec_register_sub_op_in_registry(code, idx, compiled_fns)?;
        self.keep_our_routine_value(code, idx);
        self.start_from_site_prototype(code, idx, false)?;
        self.declared_monkey_see_no_eval(code, idx)
    }

    /// Keep the code object of the `our sub` that plan `idx` just declared as
    /// the package's `&name`, where a `my sub` of the name hides it after the
    /// block: made here, it is bound to the block's routines and to itself.
    // Cost: O(1) for another plan, or a name that no `my sub` has; else as
    // `own_routine_reference` and `capture_lexsub_activation`.
    fn keep_our_routine_value(&mut self, code: &CompiledCode, idx: u32) {
        let Some(plan) = code.sub_decl_plans.get(idx as usize) else {
            return;
        };
        if plan.scope != crate::ast::SubScope::Our
            || plan.multi
            || plan.pass.hoisted
            || plan.name_chunk.is_some()
        {
            return;
        }
        let name = plan.name;
        let key = crate::qualified::qualified(self.current_package_sym(), name);
        if self.our_routine_behind_lexical(key).is_none() {
            return;
        }
        let routine = self.own_routine_reference(code, name.as_str(), name);
        if matches!(routine.view(), ValueView::Sub(..)) {
            let routine = self.capture_lexsub_activation(code, routine);
            self.set_our_var(Self::our_code_variable_name(key), routine);
        }
    }

    /// The routine plan `idx` just declared starts from its site's static
    /// prototype, when a parse-time `BEGIN` left one (ADR-20879 R1). A `multi`
    /// candidate's site keys its scope's derived dispatcher (#20908).
    // Cost: O(1) when no prototype exists (one emptiness test); otherwise as
    // `adopt_scope_routine_prototype`, or `adopt_scope_proto_prototype` for a
    // `multi` candidate.
    pub(super) fn start_from_site_prototype(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        frame_lexical: bool,
    ) -> Result<(), RuntimeError> {
        let Some(plan) = code.sub_decl_plans.get(idx as usize) else {
            return Ok(());
        };
        if plan.site.0 == 0
            || plan.name_chunk.is_some()
            || self.dispatch.wraps.read().site_prototypes.is_empty()
        {
            return Ok(());
        }
        // A scope's first candidate under an outer `proto` keys the scope's
        // derived dispatcher (#20908): the dispatchees a parse-time `BEGIN`
        // added through it join the family the scope sees.
        if plan.multi {
            self.adopt_scope_proto_prototype(plan.site.0, plan.name.as_str())?;
            // A dispatchee a `BEGIN` following this candidate added ranks
            // right after it (#20934).
            let parse_stamped =
                crate::runtime::compile_time_use::parse_decl_order(&plan.custom_traits).is_some();
            self.restamp_anchored_dispatchees(plan.site.0, parse_stamped);
            return Ok(());
        }
        let routine = match plan.frame_lexical.filter(|_| frame_lexical) {
            // The plan's own reference: a mainline block's routine is not
            // among the names its chunk lists (ADR-20766).
            Some(r) => self.frame_lexical_value(r),
            None => Some(self.resolve_code_var(plan.name.as_str())),
        };
        if let Some(routine) = routine.filter(|routine| !routine.is_nil()) {
            self.adopt_scope_routine_prototype(plan.site.0, &routine);
        }
        Ok(())
    }

    /// A routine the scope declares under the `MONKEY-SEE-NO-EVAL` pragma's
    /// name *is* the pragma there (#18748): rakudo calls the
    /// `&MONKEY-SEE-NO-EVAL` visible where a regex is compiled and goes by its
    /// truthiness. The declaration is called once, when its scope's hoist pass
    /// registers it, which is mutsu's counterpart of that compile-time call: a
    /// variable the routine reads has not been assigned yet. The in-sequence
    /// registration does not call it again.
    // Cost: O(1), plus one call of the routine when the plan declares the pragma.
    fn declared_monkey_see_no_eval(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> Result<(), RuntimeError> {
        let Some(plan) = code.sub_decl_plans.get(idx as usize) else {
            return Ok(());
        };
        if !plan.pass.hoisted
            || plan.name_chunk.is_some()
            || !Self::is_monkey_see_no_eval_routine(plan.name.as_str())
        {
            return Ok(());
        }
        let routine = self.resolve_code_var(plan.name.as_str());
        if routine.is_nil() {
            return Ok(());
        }
        let on = self.call_sub_value(routine, Vec::new())?.truthy();
        self.set_monkey_see_no_eval(on);
        Ok(())
    }

    /// The ordinary sub registration: install the plan's routine into the
    /// program-global registry.
    pub(super) fn exec_register_sub_op_in_registry(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        if let Some(plan) = code.sub_decl_plans.get(idx as usize) {
            self.hide_foreign_candidates(code, plan, compiled_fns);
        }
        if let Some(crate::opcode::CompiledSubDeclPlan {
            name,
            name_chunk,
            params,
            param_defs,
            return_type,
            associativity,
            signature_alternates,
            alternate_metadata,
            compiled_routine_keys,
            free_var_decl_slots,
            hoist_seed_slots,
            static_view_slots: _,
            own_scope_decl_slots,
            variables_around_package,
            lexsub_free_aliases: _,
            multi,
            is_rw,
            is_raw,
            is_export,
            export_tags,
            is_test_assertion,
            is_hidden_from_backtrace,
            supersede,
            scope,
            custom_traits,
            pass,
            fingerprint: site_fp,
            routine_metadata,
            frame_lexical: _,
            frame_lexical_value: _,
            block_operator_set: _,
            mainline_block,
            site,
        }) = code.sub_decl_plans.get(idx as usize)
        {
            let resolved_name = if let Some(chunk) = name_chunk {
                self.run_decl_expr(chunk)?.to_string_value()
            } else {
                name.resolve()
            };
            // A type alias in the signature (`--> size_t` under
            // `constant size_t = NativeCall::Types::size_t`) names the aliased
            // type, resolved here in the declaring scope (#11555).
            // Not in the hoist pass: a `constant` it would read is declared but
            // not yet assigned (it reads `Any`), so only the in-sequence
            // registration can tell what the alias names.
            // A replayed deferred declaration was deferred only because its
            // signature names no alias (ADR-21203); the declaring frame the
            // alias pass reads is gone by then.
            // ADR-18012 S2b: a deferred `is native` declaration was deferred
            // with its alias pass already run in the declaring scope.
            let replay_resolved = (self.module.registration_materializing != 0)
                .then(|| crate::runtime::function_table_pending::take_replay_signature(idx, code))
                .flatten();
            let (frame_aliases, canon_defs, canon_return) = match replay_resolved {
                Some(resolved) => (
                    resolved.frame_aliases,
                    resolved.param_defs,
                    resolved.return_type,
                ),
                None => {
                    let hoisting = pass.hoisted || self.module.registration_materializing != 0;
                    if hoisting {
                        (Vec::new(), None, None)
                    } else {
                        let resolved = self.resolve_signature_aliases(
                            code,
                            param_defs,
                            return_type.as_deref(),
                        );
                        (
                            resolved.frame_aliases,
                            resolved.param_defs,
                            resolved.return_type,
                        )
                    }
                }
            };
            // The rewritten declaration is a different one from what a
            // registration that saw no alias (the hoist pass, before the
            // `use` that binds it ran) installed, so it must not take the
            // idempotent re-registration path keyed on the site fingerprint.
            let reg_fp = site_fp.map(|fp| {
                if canon_defs.is_none() && canon_return.is_none() {
                    return fp;
                }
                use std::hash::{Hash, Hasher};
                let mut hasher = std::collections::hash_map::DefaultHasher::new();
                fp.hash(&mut hasher);
                canon_defs.hash(&mut hasher);
                canon_return.hash(&mut hasher);
                hasher.finish()
            });
            let plan_param_defs = param_defs;
            let param_defs: &[crate::ast::ParamDef] = canon_defs.as_deref().unwrap_or(param_defs);
            let return_type: &Option<String> = if canon_return.is_some() {
                &canon_return
            } else {
                return_type
            };
            // Inline package routines are registered once by the declaration-
            // only prepass so CHECK can import them before the package body
            // executes. The package body still contains its ordinary
            // RegisterDecl opcodes; skip those copies, otherwise duplicate
            // `multi` candidates make `callsame` redispatch through the same
            // user routine repeatedly instead of reaching the native base.
            let preregistered = site_fp.is_some_and(|fingerprint| {
                crate::runtime::inline_package_subs::INLINE_PACKAGE_SUB_MARKERS
                    .load(std::sync::atomic::Ordering::Relaxed)
                    && self
                        .env()
                        .get(&MetaNs::InlinePackageSub.owned_key_from_parts(&[
                            &self.current_package(),
                            &resolved_name,
                            &fingerprint.to_string(),
                        ]))
                        .is_some()
            });
            // The hoist pre-pass (see `hoist_sub_decls`) registers this same
            // declaration early, purely so the name is callable before its
            // textual position — but a custom parameter trait like `is query`
            // (Cro::HTTP::Router) may depend on a `use` that has not run yet
            // at hoist time. `hoist_sub_decls` already strips *sub*-level
            // custom traits for this reason; do the same for *parameter*-level
            // ones by skipping the check here and letting the in-sequence
            // registration (no hoisted pass, guaranteed to run after
            // every preceding `use`) validate it for real.
            let is_hoisted_pass = pass.hoisted;
            if !is_hoisted_pass {
                self.check_param_custom_traits(param_defs)?;
                // ADR-0041 §9: the program has now textually reached this
                // declaration, so a later BEGIN-time reference legitimately
                // sees it. Recorded here rather than off a registry write:
                // an in-sequence registration whose hoisted twin is
                // byte-identical takes the idempotent `Unchanged` path and
                // writes nothing at all (ADR-0041 §8).
                self.mark_hoisted_decl_reached(&resolved_name, *multi, *site_fp);
            }
            let settle_bodies = |interp: &mut Self, only_apart: bool| {
                if compiled_routine_keys.len() == 1 + alternate_metadata.len() {
                    let fingerprints = std::iter::once(routine_metadata)
                        .chain(alternate_metadata)
                        .map(|metadata| metadata.body_fingerprint);
                    for (key, fingerprint) in compiled_routine_keys.iter().zip(fingerprints) {
                        if let Some(compiled) = compiled_fns.get_lazy(key) {
                            interp.settle_package_sub(
                                &resolved_name,
                                fingerprint,
                                compiled,
                                only_apart,
                            );
                        }
                    }
                }
            };
            if preregistered {
                // The prepass compiled the body apart from the scopes it is
                // written in (#25416).
                settle_bodies(self, false);
                // The CHECK-time prepass installed the routine of a package
                // body ahead of the body: a BEGIN of the body above the
                // declaration does not see it (#9927).
                if is_hoisted_pass && !*multi {
                    self.note_hoisted_decl(&resolved_name, false, *site_fp, Vec::new());
                }
                if *multi && !self.module.suppress_exports {
                    self.refresh_exported_multi_family(&resolved_name, &[], None);
                }
                if !is_hoisted_pass {
                    if !*multi {
                        self.reclone_wrapped_registration(crate::qualified::qualified(
                            self.current_package_sym(),
                            Symbol::intern(&resolved_name),
                        ));
                    }
                    for key in compiled_routine_keys {
                        if let Some(compiled) = compiled_fns.get_lazy(key) {
                            self.capture_eval_caller_in_package(
                                code,
                                &resolved_name,
                                compiled.get(),
                            );
                            self.capture_around_package(
                                code,
                                &resolved_name,
                                compiled,
                                variables_around_package,
                            );
                        }
                    }
                }
                return Ok(());
            }
            // ADR-0041 §9: remember what this hoist-pass registration is about
            // to displace, so a BEGIN-time region opening before the
            // declaration's own in-sequence registration can roll it back.
            let pre_hoist_defs =
                is_hoisted_pass.then(|| self.capture_pre_hoist_defs(&resolved_name, *multi));
            // The hoist and source-order opcodes of a plain module multi share
            // one declaration plan. If the first pass's exact candidate Arcs
            // survive, the second pass can reuse them; all bookkeeping below
            // the registrar (exports, reached markers and lexical captures)
            // still runs in source order. Dynamic names, traits, signatures,
            // aliases and nested scopes retain the ordinary registration.
            let static_multi_twin = *multi
                && site_fp.is_some()
                && name_chunk.is_none()
                && !resolved_name.contains(':')
                && !self.current_package_is_global_name()
                && !Self::is_monkey_see_no_eval_routine(&resolved_name)
                && !*supersede
                && !*is_test_assertion
                && *scope != crate::ast::SubScope::Our
                && pass.declarator == crate::ast::RoutineDeclarator::Sub
                && !pass.nested_scope
                && !pass.lexical_hoist
                && associativity.is_none()
                && return_type.is_none()
                && custom_traits.is_empty()
                && signature_alternates.is_empty()
                && frame_aliases.is_empty()
                && canon_defs.is_none()
                && canon_return.is_none()
                && param_defs.iter().all(|p| {
                    p.sub_signature.is_none()
                        && p.type_constraint.as_ref().is_none_or(|t| !t.contains('['))
                        && p.traits
                            .iter()
                            .all(|t| crate::parser::is_builtin_param_trait(t))
                })
                && self.multi_twin_context_is_plain(&resolved_name);
            // ADR-0019 C6e-3c: a plan-derived def always registers with an
            // EMPTY body — its identity and dispatch run entirely from the
            // plan-recorded fingerprints/facts (C6e-3a) and the attached
            // bytecode. `CompiledSubDeclPlan` no longer carries an AST body
            // at all (the former `legacy_body` field, dropped once every
            // keep-class from
            // `todo/deep/c6e-legacy-body-drop-blocked-by-gate-rejected-shapes.md`
            // was lifted — scalar/routine rw/raw, signature alternates,
            // class-walker nested subs, NativeCall traits, the registration
            // fallback, and finally blocks/closures' own nested-sub table).
            // The plan compiled one routine body per declared signature: the
            // primary first, then each `signature_alternates` entry in
            // declaration order. Registration installs the candidates in that
            // same order — a multi candidate is keyed in the registry by
            // `/arity:types` (with a `__m{N}` tiebreak), which cannot
            // identify which declared signature it came from. A body that
            // failed to compile drops the whole list, so a short list means
            // "no plan bytecode" rather than a shifted one.
            let plan_compiled =
                |slot: usize| -> Option<&std::sync::Arc<crate::compiled_lazy::LazyFn>> {
                    if compiled_routine_keys.len() != 1 + signature_alternates.len() {
                        return None;
                    }
                    compiled_fns.get_lazy(&compiled_routine_keys[slot])
                };
            let primary_compiled = plan_compiled(0);
            let body: &[Stmt] = &[];
            // Compile-time declaration fingerprint for this site (absent for a
            // runtime-resolved `name_expr` sub), enabling the idempotent
            // re-registration fast path inside `register_sub_decl_fp`.
            let reused_twin = (!is_hoisted_pass && static_multi_twin)
                .then(|| self.take_multi_twin(code, site_fp.unwrap_or_default(), *name, param_defs))
                .flatten();
            // ADR-20766: a mainline block's routine over a unit-level one of
            // the same key, which a unit-level routine must keep seeing
            // (`runtime/block_routine_shadow.rs`).
            let own_key = || {
                crate::qualified::qualified(
                    self.current_package_sym(),
                    Symbol::intern(&resolved_name),
                )
            };
            let block_shadow = ((scope.is_lexical()
                || self.types.is_my_scoped_routine(own_key().as_str()))
                && !*multi
                && !*is_export
                && name_chunk.is_none()
                && !resolved_name.contains(':')
                && *mainline_block
                && !self.enclosing_routine_exists())
            .then(|| {
                let key = own_key();
                self.block_routine_shadowed_def(key).map(|def| (key, def))
            })
            .flatten();
            // #22076: the same for a mainline block's `multi` candidate, which
            // takes a key of its own beside the unit's candidates.
            // So are the unit's candidates that a plain routine hides.
            let block_multi_before = ((if *multi {
                scope.is_lexical()
            } else {
                block_shadow.is_none()
            }) && !*is_export
                && name_chunk.is_none()
                && !resolved_name.contains(':')
                && *mainline_block
                && self.current_package_is_global()
                && !self.lexicals.unit_routine_view
                && !self.enclosing_routine_exists())
            .then(|| {
                // The family's definitions, not the table: a second handle on
                // the table would make the registration copy it.
                let keys = self.fn_keys_for_base(&resolved_name);
                let routines = self.types.routines();
                keys.iter()
                    .filter_map(|k| routines.function_def(*k).map(|d| (*k, d)))
                    .collect::<Vec<_>>()
            });
            // An `our sub` in a block of a package body: the prepass has
            // registered it, from a body that does not know the block either,
            // and a copy of that definition may outlive this registration. One
            // that has the unit's code keeps it: calls find that code, and a
            // class records the variables its subs take along for it. (Of
            // an `EVAL`ed package, each activation of the block has its own
            // code object, which reads its variables by name.)
            if *scope == crate::ast::SubScope::Our && self.module.eval_package_capture_key.is_none()
            {
                settle_bodies(self, true);
            }
            let outcome = if let Some(multi_keys) = reused_twin {
                self.note_declared_callable_id(&self.current_package(), &resolved_name, *pass);
                crate::runtime::registration_sub::SubRegisterOutcome::Installed { multi_keys }
            } else {
                self.loan_env_for(|i| {
                    i.register_compiled_sub_decl(
                        &resolved_name,
                        params,
                        param_defs,
                        return_type.as_ref(),
                        associativity.as_ref(),
                        body,
                        *multi,
                        *is_rw,
                        *is_raw,
                        *is_test_assertion,
                        *is_hidden_from_backtrace,
                        *supersede,
                        *scope,
                        *pass,
                        custom_traits,
                        reg_fp,
                        routine_metadata,
                        primary_compiled,
                        canon_defs.is_none().then_some((params, plan_param_defs)),
                    )
                })?
            };
            if self.enclosing_routine_exists()
                && let Some(compiled) = primary_compiled
            {
                self.note_callable_id_of_compiled_package(
                    Symbol::intern(&resolved_name),
                    compiled.get(),
                );
            }
            // ADR-18012 S2a: the log keys a deferrable trait by the plan's
            // site, which a warm load's registration op reads.
            if let Some(site) = site_fp
                && !custom_traits.is_empty()
            {
                crate::runtime::begin_replay::take_native_trait_note(*site, reg_fp);
            }
            if let Some(before) = pre_hoist_defs {
                self.note_hoisted_decl(&resolved_name, *multi, *site_fp, before);
            }
            if let Some((key, unit_def)) = block_shadow {
                self.note_block_routine_installed(key, Symbol::intern(&resolved_name), unit_def);
            }
            if let Some(before) = &block_multi_before
                && !*multi
                && !before.is_empty()
            {
                let key = crate::qualified::qualified(
                    self.current_package_sym(),
                    Symbol::intern(&resolved_name),
                );
                self.note_block_routine_over_family(key, Symbol::intern(&resolved_name), before);
            }
            if let Some(before) = block_multi_before
                && *multi
                && let crate::runtime::registration_sub::SubRegisterOutcome::Installed {
                    multi_keys,
                } = &outcome
            {
                self.note_block_multi_installed(
                    multi_keys,
                    Symbol::intern(&resolved_name),
                    &before,
                );
            }
            // A parameter type naming a constant value (`my constant P =
            // C[Int]`) is resolved here, where the constant is assigned, on
            // whichever def the registration left installed (#21092).
            if !is_hoisted_pass && !*multi {
                self.note_routine_value_constraints(&resolved_name, param_defs);
            }
            // An idempotent re-registration of an already-installed identical sub
            // leaves the registry untouched, so none of the install bookkeeping
            // below (cache invalidation, `&`-param shadow tracking, export, native
            // descriptor, signature alternates) needs to re-run — they were all
            // done by the first installation and persist.
            if let crate::runtime::registration_sub::SubRegisterOutcome::Installed { multi_keys } =
                &outcome
            {
                // ADR-0019 Phase F box F5: a plain `sub` installation only needs
                // to invalidate the *function*-namespace resolution caches
                // (`func_multi_resolve_cache`/`func_multi_type_cacheable`, the
                // light/otf/multi-candidates call caches) -- all guarded by
                // `fn_resolve_gen` and self-refreshing at their own read site.
                // The *method*-namespace caches this used to also eagerly clear
                // (`method_resolve_cache`/`fast_method_cache`/
                // `native_ctor_plan_cache`/`multi_resolve_cache`/
                // `multi_type_cacheable`/`resolved_seq_cache`/
                // `dispatch_multi_candidate`) are keyed on `(owner type, method
                // name)` -- a bare `sub` is never a method-table entry under any
                // key those caches use, so it can never make one of them stale.
                // This mirrors the fast re-install path just above (the
                // `prepared_fn_defs` branch), which already only bumps
                // `fn_resolve_gen` for the identical "install a sub" event.
                //
                // Every registry key this installation can produce — the plain
                // `Pkg::name`, the arity key `Pkg::name/<arity>`, the typed key
                // `Pkg::name/<arity>:<types>`, a `__m<n>` multi tiebreak, and an
                // export alias in another package — reduces to `resolved_name`'s
                // base name under `function_key_base_name`, so naming that one
                // key evicts all of them and leaves the rest of
                // `fn_keys_by_base` standing (#8314). A missed key would be a
                // stale index, which the debug-only audit in
                // `fn_base_name_registered` turns into a located panic.
                self.invalidate_fn_resolution_for_keys([Symbol::intern(&resolved_name)]);
                // The hoist pass keyed this candidate by its alias spelling;
                // the resolved candidate replaces that twin. The alias was
                // resolved either here (`canon_defs`) or by the compiler,
                // which then recorded the hoisted twin's other fingerprint
                // (`DeclPass::hoisted_twin`, #21926).
                if *multi
                    && !is_hoisted_pass
                    && (canon_defs.is_some() || pass.hoisted_twin.is_some())
                {
                    self.retire_alias_spelled_multi_twin(
                        &resolved_name,
                        multi_keys,
                        pass.hoisted_twin_body,
                    );
                }
                self.note_amp_param_shadowed_names(param_defs);
                if *is_export && !self.module.suppress_exports {
                    let pkg = self.current_package();
                    self.register_exported_multi_candidates(
                        &pkg,
                        &resolved_name,
                        export_tags,
                        multi_keys,
                    );
                    // If a custom `is` trait mixed a role into this routine, the
                    // resulting Mixin lives in the lexical env as `&name` but would
                    // be dropped when the module scope exits. Capture it so `import`
                    // can restore the trait-modified value.
                    let code_var_key = format!("&{}", resolved_name);
                    if let Some(val) = self.env().get(&code_var_key)
                        && matches!(val.view(), ValueView::Mixin(..))
                    {
                        let val = val.clone();
                        self.module
                            .record_exported_sub_value(pkg, resolved_name.clone(), val);
                    }
                } else if !*is_export
                    && !self.module.suppress_exports
                    && *scope == crate::ast::SubScope::Our
                {
                    // An `our`-scoped sub/multi declared directly inside a
                    // module's own `my package EXPORT::<tag> { ... }` block
                    // is part of that tag's export list by construction,
                    // whether or not it also carries an explicit `is export`
                    // trait — the well-known "manual EXPORT stash" idiom
                    // (e.g. `Net::IP::Parse`'s
                    // `our sub infix:<< ip== >> (...) { ... }` declared
                    // inside `EXPORT::DEFAULT`, never itself
                    // `is export`-tagged). `export_implicit_stash_sub` is a
                    // no-op unless `current_package()` actually names such a
                    // stash.
                    self.export_implicit_stash_sub(&resolved_name, *multi);
                } else if *multi
                    && !self.module.suppress_exports
                    && self.is_our_scoped_proto(&resolved_name)
                {
                    // A bare `multi sub` candidate is never itself `our`-scoped
                    // (raku rejects `our multi sub`), but its proto may be --
                    // the only legal way to put a multi family into an export
                    // stash by the "manual EXPORT stash" idiom. The proto
                    // already recorded the family as exported
                    // (`export_implicit_stash_proto`); each later candidate
                    // must alias itself into the module's namespace too, since
                    // the proto commonly precedes its candidates.
                    self.export_implicit_stash_proto(&resolved_name);
                }
                if *multi && !self.module.suppress_exports {
                    // The `is export` branch above already aliased this
                    // candidate under its own tags in this package.
                    let exported_with = is_export.then_some(export_tags.as_slice());
                    self.refresh_exported_multi_family(&resolved_name, multi_keys, exported_with);
                }
                // mutsu#10050: `is export` routines nested in this body are
                // exported at compile time, not when this routine runs.
                if let Some(routine) = primary_compiled
                    && routine.has_nested_exports()
                {
                    self.register_nested_exported_subs(routine.get(), compiled_fns)?;
                }
                for (slot, (alt_params, alt_param_defs)) in signature_alternates.iter().enumerate()
                {
                    let alt_compiled = plan_compiled(slot + 1);
                    // Per-slot plan metadata (ADR-0019 C6e-3c): the alternate's
                    // own fingerprint/facts, so its caches never need a lazy
                    // walk over the (possibly empty) plan body.
                    let alt_metadata = alternate_metadata.get(slot);
                    let alt_outcome = self.loan_env_for(|i| {
                        i.register_sub_alternate_decl(
                            &resolved_name,
                            alt_params,
                            alt_param_defs,
                            return_type.as_ref(),
                            associativity.as_ref(),
                            body,
                            *multi,
                            *is_rw,
                            *is_raw,
                            *is_test_assertion,
                            *is_hidden_from_backtrace,
                            *supersede,
                            *scope,
                            *pass,
                            custom_traits,
                            alt_metadata,
                            alt_compiled,
                        )
                    })?;
                    // An alternate is a candidate of the same family: alias it
                    // into the family's export stash as it arrives (#11761).
                    if *multi
                        && !self.module.suppress_exports
                        && let crate::runtime::registration_sub::SubRegisterOutcome::Installed {
                            multi_keys,
                        } = &alt_outcome
                    {
                        self.refresh_exported_multi_family(&resolved_name, multi_keys, None);
                    }
                }
            }
            if is_hoisted_pass
                && static_multi_twin
                && let crate::runtime::registration_sub::SubRegisterOutcome::Installed {
                    multi_keys,
                } = &outcome
            {
                self.record_multi_twin(code, site_fp.unwrap_or_default(), *name, multi_keys);
            }
            // An `our sub` declared in a bare block closes over the block's `my`
            // lexicals, but a registry routine has no per-sub closure env and the
            // block scope is dropped on exit. When this `RegisterSub` runs in SOURCE
            // ORDER (after the `my $a = ...` that the sub captures — `RegisterSub` is
            // emitted both hoisted at block top AND in place), the captured local is
            // already a boxed shared cell in `env`. Persist those cells into
            // `escaped_our_lexical_cells` so a call made AFTER the block reads the
            // live value. Keyed to the sub's own declaration (not the box site), so
            // an unrelated sibling-block `my $a` cannot pollute the map; the hoisted
            // top-of-block registration runs before the box and finds no cell, so it
            // correctly persists nothing (a call before the block reads undefined).
            // An `EVAL` unit's `module`/`class` body is not a bare block: its `my`
            // lexicals are the package's own, which the program proper never
            // persists as escaping cells either (the unit's names are seeded from
            // its compiled code, #16356), so a rebind by one of its `our sub`s
            // keeps going through the package-scope store. A block INSIDE such a
            // body is one: this chunk's own analysis names what its blocks lose.
            let in_eval_package_body = self
                .env()
                .get("__mutsu_in_eval")
                .is_some_and(|v| v.truthy())
                && self.current_package_sym() != crate::symbol::wk::global_package();
            self.reach_block_variables(Symbol::intern(&resolved_name));
            if *scope == crate::ast::SubScope::Our
                && !(in_eval_package_body && code.needs_cell_escaping_our_sub.is_empty())
                && !self.lexicals.escaping_our_lexical_names.is_empty()
            {
                // Record the sub itself: the cell resolution
                // (`escaping_our_read`/`escaping_our_write_cell`) fires only while
                // the innermost named routine frame is one of these subs, so a
                // plain `my sub` sharing a captured variable's name keeps using
                // its own live env capture.
                let owner =
                    primary_compiled.map_or((self.current_package_sym(), None), |compiled| {
                        let cf = compiled.get();
                        (cf.package_sym(), cf.source_file_sym())
                    });
                let subs = crate::runtime::cow_table_mut(&mut self.lexicals.escaped_our_sub_names)
                    .entry(resolved_name.clone())
                    .or_default();
                if !subs.contains(&owner) {
                    subs.push(owner);
                }
                let names: Vec<String> = self
                    .lexicals
                    .escaping_our_lexical_names
                    .iter()
                    // The variable of a package body around the sub's package
                    // is in the package store.
                    .filter(|name| {
                        !primary_compiled.is_some_and(|compiled| {
                            let sub = &compiled.get().code;
                            !sub.package_homes.is_empty()
                                && sub.package_home(Symbol::intern(name)).is_some()
                        })
                    })
                    .filter(|name| {
                        !in_eval_package_body
                            || code
                                .needs_cell_escaping_our_sub
                                .iter()
                                .any(|own| own.as_str() == name.as_str())
                    })
                    .cloned()
                    .collect();
                let routine = (
                    self.current_package_sym(),
                    crate::qualified::last_segment(Symbol::intern(&resolved_name)),
                );
                if !is_hoisted_pass || code.needs_cell_escaping_our_sub.is_empty() {
                    // The declaration was reached, or stands in no block that
                    // loses a variable: a name without a cell is no capture of
                    // this sub, but another sub's of the same variable name,
                    // and is read as usual.
                    let held = self
                        .lexicals
                        .escaped_our_lexical_cells
                        .entry(routine)
                        .or_default();
                    // The registration ahead of the body can have taken the
                    // variable around the package.
                    if !held.is_empty()
                        && let Some(compiled) = primary_compiled
                    {
                        for (name, _) in &compiled.get().code.package_homes {
                            held.remove(name.as_str());
                        }
                    }
                }
                for name in names {
                    if self.package_declares_later(code, free_var_decl_slots, &name) {
                        continue;
                    }
                    // The declaring slot, where this code declares the variable:
                    // the env may show the one around it.
                    let declared = free_var_decl_slots
                        .iter()
                        .find(|(sym, _)| sym.as_str() == name)
                        .map(|(_, slot)| *slot as usize)
                        .filter(|slot| code.locals.get(*slot).is_some_and(|n| *n == name))
                        // Unless the parameter of a running `for` is nearer.
                        .filter(|_| !self.topic_state.name_bound_by_loop_param(&name))
                        .and_then(|slot| self.locals.get(slot))
                        .filter(|held| held.is_container_ref())
                        .cloned();
                    let Some(cur) = declared.or_else(|| self.env().get(&name).cloned()) else {
                        continue;
                    };
                    let constant = free_var_decl_slots
                        .iter()
                        .find(|(s, _)| s.as_str() == name)
                        .map(|(_, slot)| *slot as usize)
                        .filter(|slot| {
                            !is_hoisted_pass && code.our_locals.iter().any(|(s, _)| s == slot)
                        })
                        .and_then(|slot| self.constant_slot_cell(slot, &name));
                    let cell = if let Some(constant) = constant {
                        constant
                    } else if cur.is_container_ref() {
                        cur
                    } else if self.lexicals.escaping_our_env_param_names.contains(&name)
                        && !cur.is_nil()
                    {
                        // A `for -> $i` parameter bound by name: box the binding
                        // in place, as a declaration would have. The next
                        // iteration binds a fresh value, leaving this cell with
                        // the sub (mutsu#10647).
                        let boxed = cur.into_container_ref();
                        self.env_mut().insert(name.clone(), boxed.clone());
                        boxed
                    } else {
                        // The registration ahead of the body can have taken the
                        // variable around the type whose body declares this one.
                        if !free_var_decl_slots
                            .iter()
                            .any(|(sym, _)| sym.as_str() == name)
                            && let Some(held) =
                                self.lexicals.escaped_our_lexical_cells.get_mut(&routine)
                        {
                            held.remove(&name);
                        }
                        continue;
                    };
                    // A name this sub rebinds with `:=` needs a binding cell, as
                    // a mainline named sub's capture gets one (#9416): the rebind
                    // seats the new binding INSIDE it and the declaring frame,
                    // sharing it, sees the rebind (#12130).
                    let rebinds = primary_compiled
                        .into_iter()
                        .chain((0..signature_alternates.len()).filter_map(|i| plan_compiled(i + 1)))
                        .any(|c| {
                            c.get()
                                .code
                                .free_var_rebinds
                                .iter()
                                .any(|s| s.as_str() == name)
                        });
                    let cell = if rebinds && Self::binding_cell_of(&cell).is_none() {
                        let slot = free_var_decl_slots
                            .iter()
                            .find(|(s, _)| s.as_str() == name)
                            .map(|(_, slot)| *slot as usize)
                            .filter(|slot| code.locals.get(*slot).is_some_and(|n| *n == name));
                        match slot {
                            Some(slot) => {
                                let wrapped =
                                    crate::vm::vm_register_ops::wrap_in_binding_cell(cell);
                                self.locals[slot] = wrapped.clone();
                                self.env_mut().insert(name.clone(), wrapped.clone());
                                wrapped
                            }
                            None => cell,
                        }
                    } else {
                        cell
                    };
                    self.lexicals
                        .escaped_our_lexical_cells
                        .entry(routine)
                        .or_default()
                        .insert(name, cell);
                }
            }
            // A variable the sub rebinds with `:=` shares a binding cell with
            // this frame, whatever its type and whoever runs this block: the
            // rebind seats the new binding in it, and the frame reads it.
            if !is_hoisted_pass && *scope != crate::ast::SubScope::Our {
                let bodies = primary_compiled
                    .into_iter()
                    .chain((0..signature_alternates.len()).filter_map(|i| plan_compiled(i + 1)));
                for compiled in bodies.filter(|body| body.rebinds_outer_variable()) {
                    for sym in &compiled.get().code.free_var_rebinds {
                        if let Some((_, slot)) = free_var_decl_slots.iter().find(|(s, _)| s == sym)
                            && (own_scope_decl_slots.contains(slot)
                                || !code.multi_scope_slots.contains(slot))
                        {
                            self.seat_rebound_slot(code, *slot as usize, *sym);
                        }
                    }
                }
            }
            if *scope != crate::ast::SubScope::Our {
                for slot in 0..=signature_alternates.len() {
                    if let Some(compiled) = plan_compiled(slot) {
                        self.inherit_type_sub_captures(code, &resolved_name, compiled);
                    }
                }
            }
            for slot in 0..=signature_alternates.len() {
                if let Some(compiled) = plan_compiled(slot) {
                    self.capture_around_package(
                        code,
                        &resolved_name,
                        compiled,
                        variables_around_package,
                    );
                }
            }
            // ADR-0024: a mainline named sub whose body reads a free variable
            // resolves it LEXICALLY (against the binding visible at the sub's
            // declaration site) instead of dynamically (against whatever the
            // caller's env happens to hold), by eagerly boxing each captured
            // mainline `my` scalar into a shared cell at registration time —
            // see docs/adr/0024-mainline-lexicals-for-named-subs.md. Runs on
            // both the hoisted and the in-sequence pass, mirroring the
            // `SubScope::Our` block above: at hoist time every mainline local
            // slot is still its pool-allocated `Nil` (no mainline statement
            // has run yet, per `hoist_sub_decls` emitting every sub's
            // registration at the very top of the block), so the per-name
            // `is_nil()` guard below naturally makes the hoisted pass box
            // nothing — only the in-sequence pass, which runs after the
            // captured `my`'s own initializer (raku requires declare-before-
            // use, so that initializer has always already run by then),
            // installs live cells.
            //
            // The same treatment extends to a named sub declared inside a
            // BARE BLOCK (the follow-up ADR-0024 "Known limitations" names):
            // its free variables have no store to answer them, so both the
            // read/write resolution and a `:=` of one fall through to the flat,
            // name-keyed `env`, where a shadowing CALLER owns the key. The only
            // difference is the bucket: mainline is a single scope, so all its
            // subs share `MAINLINE_UNIT_KEY`, while sibling blocks are distinct
            // scopes that may each declare the same name — so a block-declared
            // sub gets a `UNIT<block ...>` bucket per declaration.
            // A sub of a package an `EVAL` unit declares takes the variables
            // of the code that called the `EVAL`; the unit's and the package's
            // own are in the package store.
            let of_eval_package = self.module.eval_unit_capture_key.is_none();
            let capture_bucket: Option<String> = if self.at_eval_unit_top_level()
                && !self.module.module_load_active()
                && let Some(key) = self
                    .module
                    .eval_unit_capture_key
                    .as_ref()
                    .or(self.module.eval_package_capture_key.as_ref())
            {
                // An EVAL unit's own top level is a scope of its own: its
                // named subs capture the unit's variables in a bucket per run,
                // not through whichever caller chain they are called from.
                Some(key.to_string())
            } else if (self
                .env()
                .get("__mutsu_in_eval")
                .is_none_or(|v| !v.truthy())
                // A bare block of an `EVAL` unit run from the program's own
                // top level declares its subs like a block of the program:
                // the unit's top level has its bucket (above), the block its own.
                || self.in_block_of_eval_unit())
                && self.current_package_sym() == crate::symbol::wk::global_package()
                && !self.module.module_load_active()
                && !self.io.is_thread_clone()
            {
                let at_mainline = self.block_scope_depth() == 0 && self.routine_stack().is_empty();
                // A loop's or a condition's body pushes no frame of its own,
                // but its variables are not the mainline's.
                let in_frameless_block =
                    self.routine_stack().is_empty() && *mainline_block && scope.is_lexical();
                if at_mainline && !in_frameless_block {
                    Some(crate::runtime::MAINLINE_UNIT_KEY.to_string())
                } else if *scope == crate::ast::SubScope::Our {
                    // An `our sub` declared in a block is NOT lexical to it: it
                    // is installed in the package registry and outlives the
                    // block. Its captured block lexicals already have a store —
                    // `escaped_our_lexical_cells`, populated by the
                    // `escaping_our_lexical_names` block just above — and giving
                    // it a second one boxed the name and mirrored the cell into
                    // the shared `env` key from a *hoisted* registration that
                    // runs before any of the compunit's blocks, hijacking an
                    // unrelated later block's same-named `my`
                    // (`roast/S02-names-vars/variables-and-packages.t`,
                    // "initilization from BEGIN block").
                    None
                } else if (in_frameless_block
                    || !self.routine_stack().is_empty()
                    || self.in_block_of_eval_unit())
                    // A sub registered while another ROUTINE is running is not
                    // lexical to a block of the compunit body — same exclusion
                    // the mainline arm makes with `routine_stack().is_empty()`.
                    // Block frames are fine (and expected): the bare block the
                    // sub is declared in is itself one. (`block_scope_depth` is
                    // NOT the discriminator here — a bare `{ ... }` at file
                    // scope pushes a block ROUTINE FRAME and leaves the depth
                    // counter at 0; the counter tracks a different, narrower
                    // notion of nesting.)
                    //
                    // A block written outside any routine and run by one
                    // (`subtest { my $v; my sub b { $v } }`) is still that
                    // block: where it is written decides, not who calls it.
                    && (self.routine_stack().iter().all(|f| f.is_block)
                        || !(code.lexically_in_routine || code.is_routine))
                {
                    // The site tells a nested block's same-named sub from
                    // this one: with the name alone, the inner declaration
                    // replaced the cells the outer one had captured. Not the
                    // fingerprint beside it: a sub with a user trait is
                    // registered from a BEGIN copy that carries the trait and
                    // from its block, which differ only in that. The routine
                    // the trait handler was given has to follow the block's
                    // variables (#23430).
                    let declaration = match site.0 {
                        0 => site_fp.unwrap_or_default(),
                        declared_at => declared_at,
                    };
                    Some(format!(
                        "{}{} {}>",
                        crate::runtime::BLOCK_LEXICAL_UNIT_PREFIX,
                        resolved_name,
                        declaration
                    ))
                } else {
                    None
                }
            } else {
                None
            };
            if let Some(unit_key) = capture_bucket {
                // A scope no sibling shares: the program's mainline and an EVAL
                // unit's own top level (one bucket per run), as against a bare
                // block, whose siblings may declare the same names.
                let is_eval_scope = unit_key.starts_with(crate::runtime::EVAL_UNIT_CAPTURE_PREFIX);
                let is_whole_unit_scope =
                    unit_key == crate::runtime::MAINLINE_UNIT_KEY || is_eval_scope;
                // Union `free_var_syms` (read) AND `free_var_writes` (a
                // write-only free var, e.g. a setter `sub set-v($x) { $v = $x
                // }`, never appears in `free_var_syms` — see
                // `compute_free_vars`'s doc comment on the two sets).
                // Order-insensitive sets, kept as `Vec`s: a sub has a handful
                // of free variables, and hashing them dominated a block-
                // declared sub's per-activation registration (#13049).
                fn add_syms(set: &mut Vec<Symbol>, syms: &[Symbol]) {
                    // Cost: O(n * m) for small sets, O(n + m) hashed past 16.
                    if set.len() + syms.len() <= 16 {
                        for sym in syms {
                            if !set.contains(sym) {
                                set.push(*sym);
                            }
                        }
                    } else {
                        set.extend_from_slice(syms);
                        let mut seen = std::collections::HashSet::new();
                        set.retain(|sym| seen.insert(*sym));
                    }
                }
                let mut free_syms: Vec<Symbol> = Vec::new();
                // The free variables the sub (or a closure inside it) REBINDS
                // with `:=` (#9416): their store entry must be a binding cell,
                // the named-sub twin of the one `box_captured_lexicals` gives a
                // closure's capture (#9307). See the boxing below.
                let mut rebound_syms: Vec<Symbol> = Vec::new();
                if let Some(compiled) = primary_compiled {
                    add_syms(&mut free_syms, &compiled.get().code.free_var_syms);
                    add_syms(&mut free_syms, &compiled.get().code.free_var_writes);
                    add_syms(&mut rebound_syms, &compiled.get().code.free_var_rebinds);
                }
                for slot in 0..signature_alternates.len() {
                    if let Some(alt_compiled) = plan_compiled(slot + 1) {
                        add_syms(&mut free_syms, &alt_compiled.get().code.free_var_syms);
                        add_syms(&mut free_syms, &alt_compiled.get().code.free_var_writes);
                        add_syms(&mut rebound_syms, &alt_compiled.get().code.free_var_rebinds);
                    }
                }
                // A statement-level `$F := 5` neither reads nor writes `$F`, so
                // a rebind-only free variable is in neither set above.
                add_syms(&mut free_syms, &rebound_syms);
                // A sub that names lexicals by string had every lexical visible
                // at its declaration baked (`bake_sub_decl_free_var_slots`,
                // #13604); capture those too.
                if primary_compiled.is_some_and(|c| c.get().code.static_name_lookup) {
                    let baked: Vec<Symbol> =
                        free_var_decl_slots.iter().map(|(sym, _)| *sym).collect();
                    add_syms(&mut free_syms, &baked);
                }
                let mut captured_any = false;
                for sym in free_syms {
                    let name = sym.resolve();
                    // ADR-0039 slice 1: `@`/`%` are captured the same way as
                    // scalars now (the "Known limitations" follow-up ADR-0024
                    // named). A `&` code variable is captured too (#10483),
                    // read back by `CallOnCodeVar`. `is_user_variable_key`
                    // already excludes the anonymous-container slot names
                    // (`@__ANON_ARRAY__`/`%__ANON_HASH__`: the char after the
                    // sigil is `_`, not a letter), so no extra guard is
                    // needed for that hazard here. It accepts an uppercase
                    // name (`my $F`, #9459): the `my_declared_sym` and local
                    // slot checks below already establish that the key is a
                    // variable rather than a type, which is all the lowercase
                    // rule of `is_plain_user_lexical` was guessing at.
                    if !crate::env::is_user_variable_key(&name) {
                        continue;
                    }
                    // The variable of a package body around the sub's package
                    // is in the package store.
                    if of_eval_package
                        && primary_compiled
                            .is_some_and(|compiled| compiled.get().code.package_home(sym).is_some())
                    {
                        continue;
                    }
                    // A variable of the code that called the `EVAL`. Of a
                    // `&g`, the routine: a bare `g()` calls what it finds.
                    if let Some(cell) = self.eval_caller_capture(code, sym, None) {
                        let cell = if name.starts_with('&') {
                            cell.deref_container()
                        } else {
                            cell
                        };
                        self.lexicals.unit_lexicals_write(|table| {
                            table
                                .entry(unit_key.clone())
                                .or_default()
                                .insert(name, cell);
                        });
                        captured_any = true;
                        continue;
                    }
                    if of_eval_package && is_eval_scope {
                        continue;
                    }
                    // `our`/`state`/`dynamic`-declared names are excluded —
                    // `my_declared_sym` is populated only for plain `my`.
                    // An `our` declaration's lexical alias is a lexical of
                    // this frame too: a sub that rebinds it (`%g := $x`)
                    // rebinds the alias the declaring frame reads, not the
                    // package variable (#17508).
                    let our_alias = !code.my_declared_sym.contains(&sym);
                    // So is a `constant $x` of the sub's own scope, whose
                    // value the package has too.
                    let own_constant = our_alias
                        && free_var_decl_slots.iter().any(|(s, slot)| {
                            *s == sym
                                && (hoist_seed_slots.contains(slot)
                                    || own_scope_decl_slots.contains(slot))
                        });
                    if our_alias
                        && !own_constant
                        && !crate::vm::vm_package_containers::our_alias_of_frame(code, &name)
                    {
                        continue;
                    }
                    // A local slot of the DECLARING frame is required: `code`
                    // here IS that frame's own CompiledCode (RegisterSub
                    // executes in it), so this is the exact same frame the free
                    // variable's slot lives in.
                    //
                    // WHICH slot is the question. Under shadow slots (the
                    // default), a same-named `my` in ANOTHER scope of this
                    // compiled unit — textually before OR after this sub, e.g.
                    // the shadowing block in ADR-0024's own headline example —
                    // occupies a DISTINCT slot with the SAME string in
                    // `code.locals` (`dup_named_locals`), so no by-name search
                    // can tell them apart. `free_var_decl_slots` answers it
                    // exactly: the compiler resolved each free variable against
                    // `local_map` at the sub's own textual emit point (the
                    // named-sub counterpart of the `free_var_parent_slots` bake
                    // closures get). Prefer it whenever it is present.
                    //
                    // The liveness fallback below is what the mainline-only
                    // implementation used before the bake existed: "only the
                    // slot that is genuinely initialized right now can be the
                    // binding visible at this declaration point". That reasoning
                    // holds at MAINLINE, where a shadowing block has not run
                    // yet, and NOT inside a bare block, where earlier sibling
                    // blocks have already run and left their own same-named
                    // slots live — it silently picked a foreign block's `$a` in
                    // `roast/S02-names-vars/variables-and-packages.t`. So it is
                    // kept only for the mainline arm, and only when the bake is
                    // absent (a `name_expr` sub, or a plan whose bodies failed
                    // to compile). A skip is always safe: the name simply keeps
                    // legacy dynamic resolution, with no partial state.
                    let baked = free_var_decl_slots
                        .iter()
                        .find(|(s, _)| *s == sym)
                        .map(|(_, slot)| *slot as usize)
                        .filter(|slot| code.locals.get(*slot).is_some_and(|n| *n == name));
                    let slot_idx = if let Some(slot) = baked {
                        slot
                    } else if !is_whole_unit_scope {
                        continue;
                    } else {
                        let candidates: Vec<usize> = code
                            .locals
                            .iter()
                            .enumerate()
                            .filter(|(_, n)| **n == name)
                            .map(|(i, _)| i)
                            .collect();
                        match candidates.as_slice() {
                            [] => continue,
                            [only] => *only,
                            many => {
                                let live: Vec<usize> = many
                                    .iter()
                                    .copied()
                                    .filter(|&i| !self.locals[i].is_nil())
                                    .collect();
                                match live.as_slice() {
                                    [only_live] => *only_live,
                                    _ => continue,
                                }
                            }
                        }
                    };
                    // The hoisted pass runs before a declaration in the sub's
                    // own scope has: seed the cell that declaration adopts, so
                    // a call made before the in-sequence registration (even
                    // before the declaration) already reads it rather than
                    // the caller's same-named binding (#9911, see
                    // `vm_hoist_capture_cells.rs`). A rebound name's binding
                    // cell is left to the in-sequence pass, and so is an `our`
                    // sub's capture, which `escaped_our_lexical_cells` owns.
                    // An `our` alias is never seeded: its container is the
                    // package variable's, which its declaration installs.
                    let seeded = if is_hoisted_pass
                        && (!our_alias || own_constant)
                        && baked.is_some()
                        && *scope != crate::ast::SubScope::Our
                        && hoist_seed_slots.contains(&(slot_idx as u32))
                        && !rebound_syms.contains(&sym)
                        && !code.rebound_slots.contains(&(slot_idx as u32))
                    {
                        self.seed_hoist_capture_cell(slot_idx, &name, &unit_key)
                    } else {
                        None
                    };
                    // A slot two SIBLING block scopes take turns owning must not
                    // be boxed from what it holds: a cell left there would
                    // outlive the first block and fuse its `my $a` with the
                    // next block's independent one. Only the block arm is
                    // affected — mainline's own lexicals are never a sibling of
                    // anything, and a genuine inner shadow gets its own slot.
                    // Two exceptions, both bindings of this entry of the sub's
                    // own scope: the hoisted pass's seed, a fresh cell that
                    // scope's declaration adopts, and, in sequence, a slot that
                    // scope's own `my` has already filled (ADR-12529 §3, slice
                    // 23). See `CompiledCode::multi_scope_slots`.
                    if seeded.is_none()
                        && (is_hoisted_pass || !own_scope_decl_slots.contains(&(slot_idx as u32)))
                        && !is_whole_unit_scope
                        && code.multi_scope_slots.contains(&(slot_idx as u32))
                    {
                        continue;
                    }
                    let cur = self.locals[slot_idx].clone();
                    let mut cell = if let Some(seeded) = seeded {
                        seeded
                    } else if cur.is_container_ref() {
                        cur
                    } else if cur.is_nil() {
                        // Hoisted pass (or a `my $x;` whose initializer has not
                        // run yet): nothing live to box. Skip this name; the
                        // in-sequence pass (after the real initializer) boxes it.
                        continue;
                    } else {
                        let boxed = cur.into_container_ref();
                        let boxed = self.cell_of_captured_local(Some(code), slot_idx, &name, boxed);
                        // A `Nil` stored through another name of a `&` variable
                        // asks the cell for the default.
                        if name.starts_with('&') {
                            self.register_container_cell_constraint_for_name(&boxed, &name);
                        }
                        // The sub asks the cell whether it may be written to.
                        if own_constant
                            && !name.starts_with(['@', '%', '&'])
                            && let ValueView::ContainerRef(cell) = boxed.view()
                        {
                            cell.set_binding_decision(Some(crate::ast::ReadonlyKind::Immutable));
                        }
                        self.locals[slot_idx] = boxed.clone();
                        self.env_mut().insert(name.clone(), boxed.clone());
                        crate::vm::vm_stats::record_mainline_lexical_box();
                        boxed
                    };
                    if !is_hoisted_pass {
                        self.decide_captured_cell(&name, &cell);
                    }
                    // A name the sub rebinds, or this declaring frame itself
                    // rebinds after the sub is registered (`$l := ...` read by
                    // `sub f { $l }`), needs a binding cell (a cell whose
                    // content is the variable's container), shared by this
                    // frame's slot and the store. The sub's rebind then seats
                    // the new binding INSIDE it (`unit_scope_lexical_rebind`),
                    // so the declaring frame sees it, while a name `:=`-bound to
                    // the old container keeps that container: with the plain
                    // cell, `my @b := @a; sub f { @b := [9] }` stored `[9]`
                    // through the cell `@b` shares with `@a` (#9416).
                    if (rebound_syms.contains(&sym)
                        || code.rebound_slots.contains(&(slot_idx as u32))
                        // A sibling sub that only reads the variable captures
                        // the cell first, so it must already be a binding cell
                        // when another sub of this frame rebinds the variable.
                        || crate::vm::vm_lexsub_aliases::frame_sub_rebinds_var(code, compiled_fns, sym))
                        && Self::binding_cell_of(&cell).is_none()
                    {
                        cell = crate::vm::vm_register_ops::wrap_in_binding_cell(cell);
                        self.locals[slot_idx] = cell.clone();
                        self.env_mut().insert(name.clone(), cell.clone());
                    }
                    self.lexicals.unit_lexicals_write(|table| {
                        table
                            .entry(unit_key.clone())
                            .or_default()
                            .insert(name, cell);
                    });
                    captured_any = true;
                }
                if captured_any {
                    // The bucket belongs to this declaration's bodies, not to
                    // every routine of the name: a routine-nested `sub acc`
                    // elsewhere must not read this one's cells. Re-registering
                    // the same body (every iteration of the block that
                    // declares it) changes nothing; a body registered again
                    // with another bucket takes it.
                    for slot in 0..=signature_alternates.len() {
                        if let Some(compiled) = plan_compiled(slot) {
                            self.lexicals.note_bucket_owner(
                                &resolved_name,
                                &unit_key,
                                compiled.get(),
                            );
                        }
                    }
                }
            }
            // A sub declared inside a BLOCK scope is lexical: the block-exit
            // routine-registry restore drops its registration, so a closure
            // that escapes the block (Cro's RequestParser declares
            // `my sub fresh-message` in a `supply` block and calls it from a
            // `whenever`) could no longer resolve the name. Store the real Sub
            // value under `&name` in env — the closure's captured env carries
            // it out, and the call fallback (`&name` in env, Sub/WeakSub arm)
            // dispatches it after the registry miss. Runs on the idempotent
            // re-registration path too: env was rolled back at the previous
            // block exit even though the registry entry was reused.
            // Not inside an EVAL: an EVAL'd compilation unit also runs with a
            // raised block-scope depth, but a `sub` it declares is lexical to
            // that unit and must NOT stay callable afterwards
            // (`EVAL q|sub zzz9 {…}|; zzz9()` dies in raku —
            // `t/undeclared-routine-compile-time.t`).
            let in_eval = self.at_eval_unit_top_level();
            if (self.block_scope_depth() > 0 || self.inside_routine())
                && !in_eval
                // An exported sub is part of its module's interface, installed
                // by the export machinery; the escape hatch is only for a
                // genuinely block-lexical one. Registering it here also made
                // the module-load env diff carry the reserved key, which broke
                // `require M <quux>`'s missing-symbol detection
                // (roast/S11-modules/require.t 11).
                && !*is_export
                // A prelude-injected helper (`cglobal`, `nativecast`,
                // `nativesizeof`, ... — see `inject_nativecall_subs_prelude`)
                // is an ambient GLOBAL routine, not a block-lexical one: every
                // compunit that so much as mentions NativeCall carries its own
                // identical copy, and only the first registration wins. Taking
                // the escape hatch stored one env-captured copy per module and
                // let the *last* module loaded answer a later `cglobal` call
                // with its own closure env, so DBIish's mysql driver probed the
                // library through the SQLite driver's scope and died with
                // "Cannot load native library 'libmariadb.so.0'" where it
                // should have soft-failed. Same reasoning as the `is_export`
                // gate above: an interface routine is not lexical to a block.
                && !custom_traits
                    .iter()
                    .any(|(t, _)| t == crate::runtime::PRELUDE_SUB_TRAIT)
                && !*multi
                && name_chunk.is_none()
                // No `:` at all, so in particular no `::` qualifier.
                && !resolved_name.contains(':')
            {
                // Carry the plan's bytecode so the stashed Sub still runs after
                // the registry entry is gone, even when the def is body-less
                // (plan-derived, ADR-0019 C6e-3). The installed def holds the
                // signature-adapted compiled body; fall back to the raw plan
                // shape when the lookup misses.
                let installed = self
                    .types
                    .routines()
                    .functions
                    .get(&crate::qualified::qualified(
                        self.current_package_sym(),
                        Symbol::intern(&resolved_name),
                    ))
                    .cloned();
                // A real routine, not merely a block frame: a `sub` declared in
                // a mainline block is lexical to that block, which the
                // unit-scoped subs defined in it can see.
                if self.enclosing_routine_exists()
                    && let Some(def) = &installed
                {
                    let depth = self.routine_stack().len();
                    let key = crate::qualified::qualified(
                        self.current_package_sym(),
                        Symbol::intern(&resolved_name),
                    );
                    // Re-run on every call of the routine. A routine table,
                    // not one of the four type maps, so the write keeps the
                    // type-name indexes: through `DerefMut` it dropped them on
                    // every call and the next type lookup rebuilt them from
                    // every class key (ParaSeq's `BlockMapper.run`, #17337).
                    // An unchanged entry is not rewritten at all.
                    if self.types.routines().routine_local_subs.get(&key)
                        != Some(&(def.decl_order, depth))
                    {
                        self.types
                            .routines_mut()
                            .deref_mut_tables()
                            .routine_local_subs
                            .insert(key, (def.decl_order, depth));
                    }
                }
                let sub_val = if let Some(def) = installed {
                    // Captured as any closure created here would be: the
                    // memoized layers of the enclosing tiers and the sub's own
                    // free variables, not a second handle on the live env
                    // chain. That handle kept the enclosing tier shared, so
                    // the block's first write-back on exit deep-copied it,
                    // O(enclosing entries) per run of the block (#9170).
                    let cc = def.compiled_fn().map(|cf| cf.code.clone());
                    let env = self.capture_closure_env(code, &cc);
                    // The same routine as the registration, so it carries the
                    // registration's cell: a `.wrap` through this copy
                    // (`CALLER::LEXICAL::<&name>.wrap`, Memoize's by-name
                    // `memoize('a')`) is the routine's wrap (ADR-20889 W1,
                    // #21436).
                    Self::with_routine_cell(
                        Value::make_sub_for_routine(
                            self.lexical_closure_package_sym(),
                            Symbol::intern(&resolved_name),
                            def.params.clone(),
                            def.param_defs.clone(),
                            def.body.clone(),
                            def.is_rw,
                            env,
                            def.compiled_fn().cloned(),
                        ),
                        def.routine_cell(),
                    )
                } else {
                    Value::make_sub(
                        self.lexical_closure_package_sym(),
                        Symbol::intern(&resolved_name),
                        params.clone(),
                        param_defs.to_vec(),
                        body.to_vec(),
                        *is_rw,
                        self.env().clone(),
                    )
                };
                // A RESERVED key, not the plain `&name`: while the block is
                // still live the registry entry is authoritative (it is what
                // carries `state` variables and wrap chains), and a plain
                // `&name` would be consulted ahead of it by the bareword and
                // call paths. Only the post-block-exit fallbacks read this.
                self.env_mut().insert(
                    format!("{}{resolved_name}", crate::env::BLOCK_LEXICAL_SUB_PREFIX),
                    sub_val,
                );
            }
            // Note: we intentionally do NOT push the Sub onto the stack or
            // store it in env here (beyond the block-lexical escape hatch
            // above). The interpreter's trailing_sub_value mechanism handles
            // returning the Sub when it's the last statement of a block.
            // Pushing would interfere with stack depth tracking.
            Ok(())
        } else {
            Err(RuntimeError::new("RegisterSub expects SubDecl"))
        }
    }

    /// Follow a `constant` type alias to the core native type it names, for a
    /// CStruct *field* laid out in C.
    ///
    /// A C binding routinely spells its platform types as constants:
    /// `DBDish::mysql::Native` declares `constant my_bool = int8;` and a
    /// `MYSQL_BIND` field is `has intptr $.length`. The constant holds the
    /// aliased *type object*, so read it back out of the environment and use
    /// its name. When the live env no longer holds the constant (the module was
    /// loaded by a frame that has since returned -- a `require` inside a
    /// method), the alias is looked up in `owner`'s module scope
    /// (`module_scope_lexicals`, walked up the `::` chain). `owner` is the
    /// declaration the alias was spelled in, e.g. the CStruct class whose field
    /// is being laid out.
    ///
    /// Bounded: an alias chain longer than a few links is treated as no alias.
    pub(crate) fn resolve_native_type_alias_for_owner(&self, name: &str, owner: &str) -> String {
        use crate::runtime::nativecall::CType;
        let mut current = name.to_string();
        for _ in 0..4 {
            if CType::from_type_name(&current).is_some() {
                return current;
            }
            // A `native` declaration (upstream `NativeCall::Types::size_t`, a
            // signature's resolved alias since #11555) marshals as the core
            // native with its layout.
            if let Some(core) = self
                .types
                .native_decl(&current)
                .and_then(|decl| decl.core_native_name())
            {
                return core.to_string();
            }
            // A `constant Foo = int8` alias is a term, stored in the term
            // namespace (#9962) — in the live env and in the owner's module
            // scope alike.
            let term = crate::runtime::term_names::term_key(&current);
            let value = self
                .term_binding(&current)
                .or_else(|| self.get_env_with_main_alias(&current))
                .or_else(|| {
                    if owner.is_empty() {
                        None
                    } else {
                        self.module_scope_lexical_for_owner(owner, &term)
                            .or_else(|| self.module_scope_lexical_for_owner(owner, &current))
                    }
                });
            let Some(value) = value else {
                break;
            };
            let ValueView::Package(target) = value.view() else {
                break;
            };
            let target = target.as_str().to_string();
            if target == current {
                break;
            }
            current = target;
        }
        current
    }

    /// ADR-0019 F7: `token`/`rule` declarations register from a typed
    /// `CompiledTokenDeclPlan` instead of a raw `Stmt` clone in `stmt_pool`.
    /// `raw_body` stays an opaque payload — the body is interpreter-executed
    /// by ADR-0009's own design, not bytecode-compiled.
    pub(super) fn exec_register_token_decl_op(
        &mut self,
        code: &CompiledCode,
        plan_idx: u32,
    ) -> Result<(), RuntimeError> {
        let plan = &code.token_decl_plans[plan_idx as usize];
        // Outside every class a has-scoped rule goes nowhere: neither `<name>`
        // nor `&name` finds it (#24688).
        let has_scoped = !(plan.is_my || plan.is_our || plan.is_export);
        if has_scoped && !self.in_class_package() {
            return Ok(());
        }
        let name = if plan.scoped {
            crate::runtime::regex::regex_held_rules::scoped_rule_name(plan.name.as_str())
        } else {
            plan.name.resolve().to_string()
        };
        // A `my regex` in a routine or block closes over its frame (#17872).
        // Boxed before the body's regex value snapshots its closure below, so
        // both hold the same cells.
        if let Some(pattern) =
            crate::runtime::regex::regex_token_closure::rule_body_pattern(&plan.raw_body)
        {
            let key =
                crate::qualified::qualified(self.current_package_sym(), Symbol::intern(&name));
            self.capture_token_env(code, key, &[pattern], &plan.visible_slots);
        }
        // A declaration whose pattern interpolates a defining-frame lexical
        // (`<{$x}>`, `<$x>`) must snapshot it now, while that frame is still
        // live — `plan.raw_body`'s embedded regex literal always carries
        // `scope: None` (baked in at parse time), so the closure has to be
        // filled in here the same way `OpCode::LoadRegexClosure` fills one in
        // for an ordinary `/regex/` literal (see `regex_captures`'s doc
        // comment on `CompiledTokenDeclPlan`, and issue #8662).
        let captured_body: Vec<Stmt>;
        let body: &[Stmt] = match &plan.regex_captures {
            Some(captures) => {
                let mut new_body = plan.raw_body.clone();
                for stmt in new_body.iter_mut() {
                    if let Some(v) = stmt.expr_constant() {
                        let facts = Self::regex_literal_facts_of(&(v));
                        let captured =
                            self.capture_regex_closure(code, &(v), None, captures, facts);
                        *stmt = Stmt::Expr(crate::ast::Expr::Host(crate::ast::HostValue::new(
                            captured,
                        )));
                    }
                }
                captured_body = new_body;
                &captured_body
            }
            None => &plan.raw_body,
        };
        if !plan.multi {
            self.drop_wrappers_of_redeclared_regex(plan.name.as_str());
        }
        // A `my token` or `our token` that a class body runs, in a block or as
        // a term, is the body's lexical, not a method of the class (#24695). A
        // block's or routine's own rule has a name no method lookup finds.
        let lexical = !has_scoped && !plan.scoped && {
            let package = self.current_package_sym();
            let registry = self.types.registry();
            registry.classes.contains_key(package.as_str())
                || registry.roles.contains_key(package.as_str())
        };
        let register = if lexical {
            Self::register_lexical_token_decl
        } else {
            Self::register_token_decl
        };
        register(
            self,
            &name,
            &plan.params,
            &plan.param_defs,
            body,
            plan.multi,
            plan.source_line,
        )?;
        if plan.is_my && !plan.multi {
            self.hold_declared_rule(plan);
        }
        if plan.is_our {
            self.note_our_token(&name);
        }
        if plan.is_export {
            self.export_token_decl(&name, &plan.export_tags, false);
        }
        self.apply_regex_is_traits(crate::runtime::regex_traits::TraitedRegex {
            name: &name,
            body: &plan.raw_body,
            source_line: plan.source_line,
            traits: &plan.custom_traits,
        })
    }

    /// `token foo is export` installs a Regex under `&foo`, exactly like a
    /// `sub foo is export` installs a Sub, so it is recorded in the same
    /// export table and `use`-ing the module imports it by name. Shared by
    /// a top-level declaration and one in a grammar (class) body (#21393).
    // Cost: O(t), t = the export tags, plus one token-table probe.
    /// `lexical` names a class/grammar body's `my token`, registered under
    /// `Pkg::&name` (`crate::runtime::lexical_tokens`).
    pub(crate) fn export_token_decl(&mut self, name: &str, export_tags: &[String], lexical: bool) {
        if self.module.suppress_exports {
            return;
        }
        let pkg = self.current_package();
        let member = if lexical {
            Symbol::intern(&format!("&{name}"))
        } else {
            Symbol::intern(name)
        };
        let key = crate::qualified::qualified(self.current_package_sym(), member);
        let defs = self.types.routines().token_defs.get(&key).cloned();
        if let Some(defs) = defs {
            self.module.record_exported_token_defs(name, defs);
        }
        self.register_exported_sub(pkg, name.to_string(), export_tags.to_vec());
    }
}
