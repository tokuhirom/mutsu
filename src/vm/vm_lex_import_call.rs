//! `OpCode::LexImportCall`: a bareword call lexically inside a block that
//! `use`s a module calls the routine the import bound (ADR-8751 stage 1).

use super::vm_call_func_ops::{CodeVarBinding, CodeVarSite};
use super::*;
use crate::value::FunctionDefHostExt;

impl Interpreter {
    /// Run the `CallFunc` / `CallOnCodeVar` / bare `GetBareWord` at `ip + 1`
    /// through the routine
    /// one of the import sets of chain `chain_idx` binds its callee to, or
    /// push that routine for a `GetCodeVar` there. Returns `false`, having
    /// done nothing, when no set binds the name; the caller then runs the
    /// op itself.
    pub(super) fn exec_lex_import_call_site(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        chain_idx: u32,
        compiled_fns: &CompiledFns,
    ) -> Result<bool, RuntimeError> {
        let (name_idx, call) = match code.ops.get(ip + 1) {
            Some(OpCode::CallFunc {
                name_idx,
                arity,
                arg_sources_idx,
                ..
            }) => (*name_idx, Some((*arity, *arg_sources_idx, false))),
            Some(OpCode::CallOnCodeVar {
                name_idx,
                arity,
                arg_sources_idx,
                bare_args,
                ..
            }) => (*name_idx, Some((*arity, *arg_sources_idx, *bare_args))),
            // `&g`: the binding as a value.
            Some(OpCode::GetCodeVar(name_idx)) => (*name_idx, None),
            // A bare `g`: a call with no arguments.
            Some(OpCode::GetBareWord(name_idx, _)) => (*name_idx, Some((0, None, false))),
            _ => return Ok(false),
        };
        let Some(chain) = code.lexical_import_chains.get(chain_idx as usize) else {
            return Ok(false);
        };
        let name = code.const_sym(name_idx);
        let bare_term = matches!(code.ops.get(ip + 1), Some(OpCode::GetBareWord(..)));
        // #14371: a call of a plain imported routine remembers the definition
        // its name resolved to, for one lexical-import-set generation. A name
        // that is a built-in operator's candidate family (`:<`) or that any set
        // binds as a code object is never memoized, so the operator merge in
        // `lexical_import_operator_binding` still sees every call.
        let sites = code.constants.len();
        let generation = self.module.lexical_imports.generation();
        // Under a `use`, most bare words (`Int`, `Whatever`) are no import's
        // routine: the site remembers that, as an operator site does.
        let memoizable = self.module.builtin_op_fallback_depth == 0;
        if memoizable
            && code.lex_import_sites.operator_absent(
                sites,
                name_idx as usize,
                generation,
                chain_idx,
            )
        {
            return Ok(false);
        }
        let memoized = if call.is_some() {
            code.lex_import_sites
                .cached(sites, name_idx as usize, generation, chain_idx)
        } else {
            None
        };
        let target = match memoized {
            Some(def) => crate::runtime::lexical_imports::LexicalImport::Routine(def),
            None => {
                let Some(target) = self.lexical_import_operator_binding(chain, name) else {
                    if memoizable {
                        code.lex_import_sites.remember_operator_absent(
                            sites,
                            name_idx as usize,
                            generation,
                            chain_idx,
                        );
                    }
                    return Ok(false);
                };
                if call.is_some()
                    && let crate::runtime::lexical_imports::LexicalImport::Routine(def) = &target
                    && memoizable
                    && !name.with_str(|n| n.contains(":<"))
                {
                    code.lex_import_sites.remember(
                        sites,
                        name_idx as usize,
                        generation,
                        chain_idx,
                        std::sync::Arc::clone(def),
                    );
                }
                target
            }
        };
        // A bare `g` is a TERM: an enum member the same scope imported or
        // declared under that name (`enum E <a g>` beside `sub g(Numeric $n)
        // is export`) is looked up before the routine, which `g(3)` alone
        // reaches (TimeUnit's `minutes`), and so is a type. Only a call with no argument list
        // is subject to this; `g(3)` has no `GetBareWord` op.
        if bare_term
            && name.with_str(|n| {
                self.enum_bare_value(n).is_some() || self.resolve_bareword_type_name(n).is_some()
            })
        {
            return Ok(false);
        }
        // The plan an earlier call of the same dispatcher settled on.
        let mut armed = None;
        if let Some((arity, arg_sources_idx, _)) = call
            && let crate::runtime::lexical_imports::LexicalImport::Code(value) = &target
        {
            self.sync_source_line(code, ip + 1);
            match self
                .try_imported_multi_cached(code, value, arity as usize, arg_sources_idx)
                .inspect_err(|e| self.record_call_resume_point(code, ip + 1, e))?
            {
                super::vm_imported_multi_call::ImportedMultiProbe::Done => return Ok(true),
                super::vm_imported_multi_call::ImportedMultiProbe::Miss(key) => armed = key,
            }
            if self.try_imported_proto_family(code, ip + 1, value, compiled_fns)? {
                return Ok(true);
            }
        }
        // An imported multi family whose name reaches exactly the captured
        // candidates from here runs as the plain by-name call: the dispatcher
        // value's call would only come back to that call by name
        // (`call_user_family_by_name`), through the general funnel instead of
        // the call op's dispatch plans (#15786).
        if matches!(code.ops.get(ip + 1), Some(OpCode::CallFunc { .. }))
            && let crate::runtime::lexical_imports::LexicalImport::Code(value) = &target
            && self.lex_import_dispatcher_is_by_name_family(name, value)
        {
            return Ok(false);
        }
        let Some((arity, arg_sources_idx, bare_args)) = call else {
            let value = match target {
                crate::runtime::lexical_imports::LexicalImport::Code(value) => value,
                crate::runtime::lexical_imports::LexicalImport::Routine(def) => {
                    self.sub_value_from_function_def((*def).clone())
                }
            };
            self.stack.push(value);
            return Ok(true);
        };
        let call_ip = ip + 1;
        self.sync_source_line(code, call_ip);
        if let Some(OpCode::CallFunc {
            static_arg_types, ..
        }) = code.ops.get(call_ip)
        {
            self.dispatch.call_site_bare_args = static_arg_types.bare_args();
        }
        let binding = match target {
            crate::runtime::lexical_imports::LexicalImport::Code(value) => {
                CodeVarBinding::Bound(value)
            }
            crate::runtime::lexical_imports::LexicalImport::Routine(key) => {
                CodeVarBinding::Routine(key)
            }
        };
        let settle = armed.as_ref().and_then(|key| match &binding {
            CodeVarBinding::Bound(value) => Some((value.clone(), key.world)),
            _ => None,
        });
        // A trait family's dispatcher has no built-in fallback: a call none of
        // the imported candidates accepts is the by-name call's, which
        // reaches CORE's candidates.
        let trait_args = (matches!(binding, CodeVarBinding::Bound(_))
            && name.with_str(crate::runtime::lexical_imports::is_trait_mod_family))
        .then(|| self.stack[self.stack.len() - arity as usize..].to_vec());
        let base = self.stack.len();
        self.caches.imported_multi.recorded = false;
        self.caches.imported_multi.armed = armed;
        let result = self.exec_call_on_code_var_op(
            code,
            name_idx,
            arity,
            arg_sources_idx,
            CodeVarSite {
                bare_args,
                ..CodeVarSite::default()
            },
            binding,
            compiled_fns,
        );
        if let Some((value, world)) = settle {
            self.settle_imported_multi_arm(&value, world);
        }
        if let Some(args) = trait_args
            && matches!(&result, Err(e) if Self::is_trait_mod_no_candidate(e))
        {
            self.stack.truncate(base - arity as usize);
            self.stack.extend(args);
            return Ok(false);
        }
        result.inspect_err(|e| self.record_call_resume_point(code, call_ip, e))?;
        Ok(true)
    }

    /// Whether `value`, the code object an import set binds `name` to, is a
    /// plain multi dispatcher of the family `name` that a by-name call from
    /// here dispatches to exactly: the dispatcher's own call
    /// (`call_sub_value_container`) would take its by-name branch and call
    /// `name` by name. Anything else about the value (a wrapper on it or a
    /// candidate, `.assuming` primers, a CORE routine, a
    /// same-named `&name` that is not the family, a name a built-in routine
    /// answers) keeps the dispatcher call.
    // Cost: O(c) on the live-candidate memo's hit, c = candidates.
    fn lex_import_dispatcher_is_by_name_family(&mut self, name: Symbol, value: &Value) -> bool {
        let ValueView::Sub(data) = value.view() else {
            return false;
        };
        let Some(candidates) = self.plain_dispatcher_candidates(name, &data) else {
            return false;
        };
        name.with_str(|n| {
            self.captured_candidates_are_live_memo(n, &candidates)
                && !self.env().get(&format!("&{n}")).is_some_and(|bound| {
                    matches!(bound.view(), ValueView::Sub(d)
                        if !d.env.contains_key("__mutsu_multi_dispatch_candidates")
                            && !candidates.iter().any(|c| matches!(c.view(),
                                ValueView::Sub(cd) if cd.id == d.id)))
                })
        })
    }

    /// The candidates of `data`, the dispatcher an import binds `name` to, when
    /// a call of it does nothing but dispatch among them: no wrapper, no
    /// `.assuming` primer, no CORE routine, not a name a built-in answers.
    // Cost: O(c), c = candidates.
    pub(super) fn plain_dispatcher_candidates(
        &mut self,
        name: Symbol,
        data: &crate::value::SubData,
    ) -> Option<Vec<Value>> {
        let family_matches = matches!(
            data.env.get_sym(crate::symbol::well_known::multi_dispatch_name()).map(Value::view),
            Some(ValueView::Str(family)) if name.with_str(|n| family.as_ref() == n)
        );
        if !family_matches
            || !data.assumed_positional.is_empty()
            || !data.assumed_named.is_empty()
            || data.env.get(crate::meta_ns::CORE_ROUTINE_KEY).is_some()
            || data.env.get("__mutsu_routine_name").is_some()
            || Self::sub_multi_method_dispatcher_name(data).is_some()
            || self
                .wrap_chain_of(data)
                .is_some_and(|chain| !chain.is_empty())
        {
            return None;
        }
        let candidates = Self::captured_dispatch_candidates(data)?;
        name.with_str(|n| {
            !Self::is_builtin_function(n)
                && !Self::is_core_code_ref_function(n)
                && !n.contains(":<")
                && !Self::captured_candidate_wrapped(&candidates)
        })
        .then_some(candidates)
    }

    /// Push the term a `sub EXPORT` hook bound in one of the import sets of
    /// chain `chain_idx` for the bare word read at `ip + 1` (a `GetBareWord`,
    /// or the term half of a `GetExportTermOrJump`), and return the ip to go
    /// on at. `None`, having done nothing, when no set binds the term.
    pub(super) fn exec_lex_import_term_site(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        chain_idx: u32,
    ) -> Option<usize> {
        let (name_idx, next) = match code.ops.get(ip + 1)? {
            OpCode::GetBareWord(name_idx, _) => (*name_idx, ip + 2),
            OpCode::GetExportTermOrJump { name_idx, end } => (*name_idx, *end as usize),
            _ => return None,
        };
        let chain = code.lexical_import_chains.get(chain_idx as usize)?;
        let value = self.lexical_import_hook_term(chain, code.const_sym(name_idx))?;
        self.stack.push(value);
        Some(next)
    }

    /// Run the binary `InfixFunc` at `ip + 1` through the routine one of the
    /// import sets of chain `chain_idx` binds `infix:<op>` (`name_idx`) to.
    /// Returns `false`, having done nothing, when no set binds it.
    pub(super) fn exec_lex_import_infix_site(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        chain_idx: u32,
        name_idx: u32,
        compiled_fns: &CompiledFns,
    ) -> Result<bool, RuntimeError> {
        let Some(chain) = code.lexical_import_chains.get(chain_idx as usize) else {
            return Ok(false);
        };
        // The operands the `InfixFunc` at `ip + 1` takes: more than two for a
        // list-associative chain (`1 op 2 op 3`), which a `chain` operator
        // (pairwise comparison) leaves to the generic path.
        let arity = match code.ops.get(ip + 1) {
            Some(OpCode::InfixFunc { right_arity, .. }) => *right_arity + 1,
            _ => 2,
        };
        if arity > 2
            && self
                .infix_associativity(crate::vm::vm_value_helpers::const_str(code, name_idx))
                .is_some_and(|assoc| assoc == "chain")
        {
            return Ok(false);
        }
        let Some(target) = self
            .module
            .lexical_import_binding(chain, code.const_sym(name_idx))
        else {
            return Ok(false);
        };
        // A chain over a multi family (a dispatcher value) is resolved by the
        // generic multi-operand path, which ranks the family's candidates for
        // the whole operand list. The candidates of a built-in operator are
        // bound only in this block's import set, so that path sees them only
        // while the `InfixFunc` runs in their scope, as
        // `exec_lex_import_builtin_op_site` runs a built-in op: Range::SetOps'
        // `multi infix:<(|)>(**@r) is assoc<list>` answers `$a (|) $b (|) $c`,
        // and the built-in answers what none of them takes.
        if arity > 2
            && let crate::runtime::lexical_imports::LexicalImport::Code(value) = &target
        {
            if !crate::runtime::lexical_imports::is_builtin_operator_dispatcher(value) {
                return Ok(false);
            }
            self.dispatch.lexical_operator_scopes.push(
                crate::runtime::dispatch_state::LexicalOperatorScope {
                    name: code.const_sym(name_idx),
                    dispatcher: value.clone(),
                    depth: self.routine_stack().len(),
                },
            );
            crate::spec_gate::note_change();
            let mut next_ip = ip + 1;
            let result = self.exec_one_single(
                code,
                &mut next_ip,
                compiled_fns,
                crate::vm::vm_poll::DispatchPolls::enter(code),
            );
            self.dispatch.lexical_operator_scopes.pop();
            result?;
            return Ok(true);
        }
        let call_ip = ip + 1;
        self.sync_source_line(code, call_ip);
        let binding = match target {
            crate::runtime::lexical_imports::LexicalImport::Code(value) => {
                CodeVarBinding::Bound(value)
            }
            crate::runtime::lexical_imports::LexicalImport::Routine(def) => {
                CodeVarBinding::Routine(def)
            }
        };
        self.exec_call_on_code_var_op(
            code,
            name_idx,
            arity,
            None,
            CodeVarSite::default(),
            binding,
            compiled_fns,
        )
        .inspect_err(|e| self.record_call_resume_point(code, call_ip, e))?;
        Ok(true)
    }

    /// Run the `Reduction` or `HyperOp` at `ip + 1` with the routine one of
    /// the import sets of chain `chain_idx` binds `infix:<op>` (`name_idx`)
    /// to. Returns `false`, having done nothing, when no set binds it.
    pub(super) fn exec_lex_import_meta_site(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        chain_idx: u32,
        name_idx: u32,
        compiled_fns: &CompiledFns,
    ) -> Result<bool, RuntimeError> {
        let Some(chain) = code.lexical_import_chains.get(chain_idx as usize) else {
            return Ok(false);
        };
        let Some(target) = self
            .module
            .lexical_import_binding(chain, code.const_sym(name_idx))
        else {
            return Ok(false);
        };
        let callable = match target {
            // The routine itself: the family's dispatcher would hand a call it
            // cannot take (`[+] 5`) to the built-in operator.
            crate::runtime::lexical_imports::LexicalImport::Code(value) => {
                super::vm_lex_import_builtin_op::routine_replacing_core(&value).unwrap_or(value)
            }
            crate::runtime::lexical_imports::LexicalImport::Routine(def) => {
                self.sub_value_from_function_def((*def).clone())
            }
        };
        self.sync_source_line(code, ip + 1);
        match code.ops.get(ip + 1) {
            Some(OpCode::Reduction(spec_idx)) => {
                let spec = code.reduction_spec(*spec_idx);
                self.exec_reduction_op(Some(code), spec, Some(callable))?;
            }
            Some(OpCode::HyperOp {
                dwim_left,
                dwim_right,
                ..
            }) => {
                self.exec_hyper_func_op(
                    code,
                    name_idx,
                    *dwim_left,
                    *dwim_right,
                    false,
                    Some(callable),
                    compiled_fns,
                )?;
            }
            _ => return Ok(false),
        }
        Ok(true)
    }

    /// Call `def`, the routine a lexical import set binds, as a by-name call
    /// of it would: a Junction argument whose parameter does not accept one
    /// is autothreaded (`maybe_autothread_func_call`), one call per
    /// eigenstate, before the routine runs.
    // Cost: O(j) calls of `def` (j = eigenstates of the threaded Junctions; 1
    // without a Junction argument) plus O(a) per call, a = arguments.
    pub(super) fn call_lexical_import_routine(
        &mut self,
        def: &crate::ast::FunctionDef,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        // A routine a trait wrapped (`is native` binds the routine's `$!do`)
        // runs its wrapper, as a by-name call does.
        // The chain lives on the routine itself (ADR-20889 W1).
        if self.dispatch.any_routine_wrapped() && def.routine_cell().has_wrappers() {
            let wrapped = self.sub_value_from_function_def(def.clone());
            return self.vm_call_sub_value(wrapped, args);
        }
        let junction_indices: Vec<usize> = args
            .iter()
            .enumerate()
            .filter(|(_, v)| Self::extract_junction_from_arg(v).is_some())
            .map(|(i, _)| i)
            .collect();
        if !junction_indices.is_empty() {
            let indices =
                self.autothread_indices_for_params(&args, &junction_indices, &def.param_defs);
            if !indices.is_empty() {
                let idx = self.pick_autothread_junction_index(&args, &indices);
                if let Some((kind, values, pair_key)) = Self::extract_junction_from_arg(&args[idx])
                {
                    let mut results = Vec::with_capacity(values.len());
                    for eigenstate in values.iter() {
                        let mut threaded = args.clone();
                        threaded[idx] = match &pair_key {
                            Some(key) => Value::pair(key.clone(), eigenstate.clone()),
                            None => eigenstate.clone(),
                        };
                        results.push(self.call_lexical_import_routine(
                            def,
                            threaded,
                            compiled_fns,
                        )?);
                    }
                    return Ok(Value::junction(kind, results));
                }
            }
        }
        self.compile_and_call_unmatched_qualified_def(def, args, compiled_fns)
    }
}
