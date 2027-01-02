//! Calls of an imported sub from a compiled body (ADR-23196 C1): inside a
//! block that `use`s a module, `f($x)` is a `LexImportCall` and the `CallFunc`
//! after it (ADR-8751).
//!
//! The body takes the call only when the site has remembered what the name is
//! there: the plain routine an import bound, which needs no lookup by name
//! and so no frame, or no import's routine at all, when the call is the
//! `CallFunc`'s own (`spec_call_sub`). A bound multi is called through the
//! plan recorded for its dispatcher and argument types
//! (`vm_imported_multi_call`). Anything else stops the body, and the frame's
//! op fills the memo or records the plan.

use super::vm_imported_multi_call::ImportedMultiProbe;
use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_run::SpecStores;
use super::*;
use crate::ast::FunctionDef;
use crate::compiled_lazy::RoutineBodySlot;
use crate::runtime::StaticCallSite;
use crate::runtime::call_site::CallSite;
use crate::runtime::lexical_imports::LexicalImport;
use crate::value::FunctionDefHostExt;

/// What the callee of an import site is, as the site remembers it.
enum ImportCallee {
    Routine(Arc<FunctionDef>),
    /// The dispatcher of a multi.
    Multi(Value),
    /// No import set binds the name: the `CallFunc` at this body op runs.
    ByName(u16),
}

impl Interpreter {
    // Cost: O(1), the site's memo; for a multi O(c), c = enclosing
    // `use`-blocks.
    fn spec_import_callee(&self, run: &SpecRun<'_>, at: u16) -> Option<ImportCallee> {
        let ip = usize::from(at);
        let [
            OpCode::LexImportCall { chain_idx },
            OpCode::CallFunc { name_idx, .. },
        ] = run.body.ops.get(ip..ip + 2)?
        else {
            return None;
        };
        if self.module.builtin_op_fallback_depth != 0 {
            return None;
        }
        let sites = run.body.constants.len();
        let generation = self.module.lexical_imports.generation();
        let (memo, idx) = (&run.body.lex_import_sites, *name_idx as usize);
        if memo.operator_absent(sites, idx, generation, *chain_idx) {
            return Some(ImportCallee::ByName(at + 1));
        }
        if let Some(def) = memo.cached(sites, idx, generation, *chain_idx) {
            return Some(ImportCallee::Routine(def));
        }
        let chain = run.body.lexical_import_chains.get(*chain_idx as usize)?;
        match self.lexical_import_operator_binding(chain, run.body.const_sym(*name_idx))? {
            LexicalImport::Code(value) => Some(ImportCallee::Multi(value)),
            LexicalImport::Routine(_) => None,
        }
    }

    /// `ValueArg` for the import call at body op `at`: `Some` when its callee
    /// binds this argument's value and not its variable.
    // Cost: O(p), p = the callee's parameters, over all its candidates.
    pub(super) fn spec_import_value_arg(&mut self, run: &SpecRun<'_>, at: u16) -> Option<()> {
        match self.spec_import_callee(run, at)? {
            ImportCallee::ByName(call) => self.spec_value_arg(run, call),
            ImportCallee::Routine(def) => binds_values(&def).then_some(()),
            ImportCallee::Multi(value) => family_binds_values(&value).then_some(()),
        }
    }

    /// `CallImport`: the `LexImportCall` at body op `at` and the call it
    /// prefixes, on its `arity` arguments. `None` before the callee ran, with
    /// the stack as it was.
    // Cost: O(a + p) beyond the callee, a = arguments, p = its parameters.
    pub(super) fn spec_call_import(
        &mut self,
        run: &SpecRun<'_>,
        (at, arity): (u16, u8),
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        let callee = self.spec_import_callee(run, at)?;
        let admitted = match &callee {
            ImportCallee::ByName(call) => {
                // (`exp($x)`: whether an import hides it shows only here.)
                if let Some(v) = self.spec_call_pure(run, *call, stack.top(usize::from(arity))?) {
                    stack.pop_n(usize::from(arity))?;
                    stack.push(v)?;
                    return Some(Step::Next);
                }
                return self.spec_call_sub(run, (*call, arity, false), stack, stores, effected);
            }
            // Not a wrapped routine, nor one a role was mixed into.
            ImportCallee::Routine(def) => binds_values(def) && def.routine_cell().get().is_none(),
            ImportCallee::Multi(value) => family_binds_values(value),
        };
        let n = usize::from(arity);
        // As `spec_call_sub`: a parkable task root and a pending writeback
        // need the calling frame.
        if !self.async_state.task_park.active.is_empty()
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || !admitted
            || stack.top(n)?.iter().any(|a| {
                a.is_any_pair_value()
                    || a.passes_junction()
                    || a.is_proxy_value()
                    || matches!(a.view(), ValueView::Slip(_))
            })
        {
            return None;
        }
        let Some(OpCode::LexImportCall { chain_idx }) = run.body.ops.get(usize::from(at)) else {
            return None;
        };
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        let no_fns = CompiledFns::default();
        let fns = run.fns.unwrap_or(&no_fns);
        let args = stack.pop_n(n)?;
        let base = self.stack.len();
        self.stack.extend(args);
        let ip = usize::from(at);
        if let ImportCallee::Multi(value) = &callee {
            return self.spec_call_import_multi(run, (at, value), base, (stack, stores, effected));
        }
        let done = match self.exec_lex_import_call_site(run.body, ip, *chain_idx, fns) {
            Ok(true) => Ok(self.stack.pop().unwrap_or(Value::NIL)),
            // (The import sets changed since the memo was read.)
            Ok(false) => self
                .exec_call_func_site(run.body, ip + 1, fns)
                .map(|()| self.stack.pop().unwrap_or(Value::NIL)),
            Err(e) => Err(e),
        };
        self.stack.truncate(base);
        self.spec_sub_done(done, stack)
    }

    /// The call at body op `at` of the imported multi that `value` dispatches,
    /// on the arguments above `base`, through its recorded plan. Without one
    /// the arguments go back to the body's `stack`: a family that the name
    /// itself reaches from here is called by name, as the frame's op does, and
    /// any other by the frame.
    // Cost: O(a + c) beyond the callee, a = arguments, c = candidates.
    fn spec_call_import_multi(
        &mut self,
        run: &SpecRun<'_>,
        (at, value): (u16, &Value),
        base: usize,
        (stack, stores, effected): (&mut SpecStack, &mut SpecStores, &mut bool),
    ) -> Option<Step> {
        let ip = usize::from(at) + 1;
        let Some(OpCode::CallFunc {
            name_idx,
            arity,
            arg_sources_idx,
            literal_native_args,
            static_arg_types,
        }) = run.body.ops.get(ip)
        else {
            return None;
        };
        self.sync_source_line(run.body, ip);
        let n = self.stack.len() - base;
        let done = match self.try_imported_multi_cached(run.body, value, n, *arg_sources_idx) {
            Ok(ImportedMultiProbe::Done) => Ok(self.stack.pop().unwrap_or(Value::NIL)),
            Ok(ImportedMultiProbe::Miss(_)) => {
                let name = run.body.const_sym(*name_idx);
                // The family of a module that has a `proto` for it.
                if let ValueView::Sub(data) = value.view()
                    && let Some(family) = self.imported_proto_family_name(name, &data)
                {
                    self.set_pending_callsite_line(None);
                    let mut static_args = StaticCallSite::of(run.body, *static_arg_types);
                    // The result is read from the body's own stack.
                    static_args.owed_arg_result = false;
                    let kinds = Default::default();
                    let site =
                        CallSite::of_op(static_args, *arg_sources_idx, kinds, *literal_native_args);
                    let no_fns = CompiledFns::default();
                    let fns = run.fns.unwrap_or(&no_fns);
                    let caller = (Some(run.body), false);
                    let done = match self.try_multi_light_call(caller, family, *arity, fns, &site) {
                        Ok(true) => Some(Ok(self.stack.pop().unwrap_or(Value::NIL))),
                        Ok(false) => None,
                        Err(e) => Some(Err(e)),
                    };
                    if let Some(done) = done {
                        self.stack.truncate(base);
                        return self.spec_sub_done(done, stack);
                    }
                }
                for arg in self.stack.split_off(base) {
                    stack.push(arg)?;
                }
                if !self.lex_import_dispatcher_is_by_name_family(name, value) {
                    return None;
                }
                let call = (at + 1, u8::try_from(*arity).ok()?, false);
                return self.spec_call_sub(run, call, stack, stores, effected);
            }
            Err(e) => Err(e),
        };
        self.stack.truncate(base);
        self.spec_sub_done(done, stack)
    }
}

/// Every candidate of the multi that `value` dispatches binds the values of
/// its arguments.
// Cost: O(p), p = the candidates' parameters.
fn family_binds_values(value: &Value) -> bool {
    let ValueView::Sub(data) = value.view() else {
        return false;
    };
    let Some(ValueView::Array(candidates, _)) = data
        .env
        .get_sym(crate::symbol::well_known::multi_dispatch_candidates())
        .map(Value::view)
    else {
        return false;
    };
    candidates.iter().all(|cand| {
        matches!(cand.view(), ValueView::Sub(cand)
        if cand.param_defs.iter().all(|pd| {
            !pd.sigilless && !pd.traits.iter().any(|t| t == "rw" || t == "raw")
        }))
    })
}

/// Every parameter of `def` binds its argument's value.
// Cost: O(p), p = parameters.
fn binds_values(def: &FunctionDef) -> bool {
    def.compiled_fn().is_some_and(|cf| {
        !cf.has_rw_positional_param
            && !cf.has_raw_positional_param
            && cf.param_defs.iter().all(|pd| !pd.sigilless)
    })
}
