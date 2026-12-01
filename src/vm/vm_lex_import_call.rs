//! `OpCode::LexImportCall`: a bareword call lexically inside a block that
//! `use`s a module calls the routine the import bound (ADR-8751 stage 1).

use super::vm_call_func_ops::CodeVarBinding;
use super::*;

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
            Some(OpCode::GetBareWord(name_idx)) => (*name_idx, Some((0, None, false))),
            _ => return Ok(false),
        };
        let Some(chain) = code.lexical_import_chains.get(chain_idx as usize) else {
            return Ok(false);
        };
        let name = code.const_sym(name_idx);
        // A bare `g` is a TERM: an enum member the same scope imported or
        // declared under that name (`enum E <a g>` beside `sub g(Numeric $n)
        // is export`) is looked up before the routine, which `g(3)` alone
        // reaches (TimeUnit's `minutes`). Only a call with no argument list
        // is subject to this; `g(3)` has no `GetBareWord` op.
        if matches!(code.ops.get(ip + 1), Some(OpCode::GetBareWord(_)))
            && name.with_str(|n| self.enum_bare_value(n).is_some())
        {
            return Ok(false);
        }
        // #14371: a call of a plain imported routine remembers the definition
        // its name resolved to, for one lexical-import-set generation. A name
        // that is a built-in operator's candidate family (`:<`) or that any set
        // binds as a code object is never memoized, so the operator merge in
        // `lexical_import_operator_binding` still sees every call.
        let sites = code.constants.len();
        let generation = self.module.lexical_imports.generation();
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
                    return Ok(false);
                };
                if call.is_some()
                    && let crate::runtime::lexical_imports::LexicalImport::Routine(def) = &target
                    && self.module.builtin_op_fallback_depth == 0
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
        // `use fatal`: as the `CallFunc` itself checks its arguments.
        self.explode_if_fatal_failure_in_call_args(
            Self::const_str(code, name_idx),
            arity as usize,
        )?;
        let binding = match target {
            crate::runtime::lexical_imports::LexicalImport::Code(value) => {
                CodeVarBinding::Bound(value)
            }
            crate::runtime::lexical_imports::LexicalImport::Routine(key) => {
                CodeVarBinding::Routine(key)
            }
        };
        self.exec_call_on_code_var_op(
            code,
            name_idx,
            arity,
            arg_sources_idx,
            bare_args,
            binding,
            compiled_fns,
        )
        .inspect_err(|e| self.record_call_resume_point(code, call_ip, e))?;
        Ok(true)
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
            OpCode::GetBareWord(name_idx) => (*name_idx, ip + 2),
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
                .infix_associativity(Self::const_str(code, name_idx))
                .is_some_and(|assoc| assoc == "chain")
        {
            return Ok(false);
        }
        let Some(target) = self.lexical_import_binding(chain, code.const_sym(name_idx)) else {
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
            if !Self::is_builtin_operator_dispatcher(value) {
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
        self.exec_call_on_code_var_op(code, name_idx, arity, None, false, binding, compiled_fns)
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
        let Some(target) = self.lexical_import_binding(chain, code.const_sym(name_idx)) else {
            return Ok(false);
        };
        let callable = match target {
            crate::runtime::lexical_imports::LexicalImport::Code(value) => value,
            crate::runtime::lexical_imports::LexicalImport::Routine(def) => {
                self.sub_value_from_function_def((*def).clone())
            }
        };
        self.sync_source_line(code, ip + 1);
        match code.ops.get(ip + 1) {
            Some(OpCode::Reduction(spec_idx)) => {
                let spec = code.reduction_spec(*spec_idx);
                self.exec_reduction_op(code, spec, Some(callable))?;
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
        if self.any_routine_wrapped()
            && let Some(wrapped) = self.wrapped_sub_for_call(&def.name.resolve())
            && let ValueView::Sub(data) = Self::unwrap_callable_mixin(wrapped.clone()).view()
            && data.package == def.package
        {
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
