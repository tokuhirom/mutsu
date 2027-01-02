//! Autothreading of a call whose routine is already resolved: the loop over
//! the eigenstates of one Junction argument, shared by every such call path,
//! and the call of a block-declared routine's code object.
//! (`maybe_autothread_func_call` is the by-name counterpart, which resolves
//! the signature first.)

use super::vm_call_autothread::arg_is_junction;
use super::*;
use crate::opcode::ArgSourceNames;
use crate::value::SubData;

/// One call of a threaded routine: the arguments with an eigenstate in place,
/// and the position it stands at.
pub(super) type EigenstateCall<'a> =
    dyn FnMut(&mut Interpreter, Vec<Value>, usize) -> Result<Value, RuntimeError> + 'a;

/// The names of the argument variables for the call with an eigenstate at `at`.
/// An eigenstate is a value: its parameter must not bind the variable that
/// holds the Junction.
// Cost: O(a), a = arguments.
pub(super) fn sources_beside_eigenstate(
    sources: Option<&std::sync::Arc<ArgSourceNames>>,
    at: usize,
) -> Option<std::sync::Arc<ArgSourceNames>> {
    sources.map(|sources| {
        let mut names = (***sources).clone();
        if let Some(name) = names.get_mut(at) {
            *name = None;
        }
        ArgSourceNames::shared(names)
    })
}

impl Interpreter {
    /// If an argument is a Junction that its parameter in `param_defs` does
    /// not take whole, make the call once per eigenstate and answer the
    /// Junction of the results; `None` when nothing threads.
    ///
    /// `call` gets the arguments with the eigenstate in place and the position
    /// it stands at. It threads the Junctions that are left itself, by coming
    /// through here again.
    // Cost: O(a) without a Junction, a = arguments; else O(j * p) to decide
    // (j = Junction arguments, p = parameters) plus one call per eigenstate.
    pub(super) fn thread_over_junction(
        &mut self,
        param_defs: &[crate::ast::ParamDef],
        args: &[Value],
        call: &mut EigenstateCall<'_>,
    ) -> Result<Option<Value>, RuntimeError> {
        if !args.iter().any(arg_is_junction) {
            return Ok(None);
        }
        let junctions: Vec<usize> = (0..args.len())
            .filter(|&at| Self::extract_junction_from_arg(&args[at]).is_some())
            .collect();
        let threading = self.autothread_indices_for_params(args, &junctions, param_defs);
        if threading.is_empty() {
            return Ok(None);
        }
        let at = self.pick_autothread_junction_index(args, &threading);
        self.call_per_eigenstate(args, at, call)
    }

    /// Make the call once per eigenstate of the Junction at `at` and answer
    /// the Junction of the results; `None` where no Junction stands there.
    // Cost: O(a) plus one call per eigenstate.
    pub(super) fn call_per_eigenstate(
        &mut self,
        args: &[Value],
        at: usize,
        call: &mut EigenstateCall<'_>,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some((kind, eigenstates, key)) = Self::extract_junction_from_arg(&args[at]) else {
            return Ok(None);
        };
        let mut results = Vec::with_capacity(eigenstates.len());
        // Each call clears the captured-outer writes recorded before it, so
        // they are gathered here for the call site to write back.
        let mut writeback = std::collections::HashSet::new();
        for eigenstate in eigenstates.iter() {
            let mut threaded = args.to_vec();
            threaded[at] = match &key {
                Some(key) => Value::pair(key.clone(), eigenstate.clone()),
                None => eigenstate.clone(),
            };
            results.push(call(self, threaded, at)?);
            writeback.extend(std::mem::take(
                &mut self.coherence.pending_rw_writeback_sources,
            ));
        }
        self.coherence
            .pending_rw_writeback_sources
            .extend(writeback);
        Ok(Some(Value::junction(kind, results)))
    }

    /// Call the code object `data` of a block-declared routine (#13049): its
    /// compiled routine `cf` runs on the named-call path, linked to the
    /// activation it captured, as a `CallFunc` of it would. The binder takes
    /// the pending argument sources.
    // Cost: as `thread_over_junction`, then the call.
    pub(super) fn call_activation_routine(
        &mut self,
        (data, cf): (&SubData, &std::sync::Arc<CompiledFunction>),
        args: Vec<Value>,
        name_sym: crate::symbol::Symbol,
        compiled_fns: &CompiledFns,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        if args.iter().any(arg_is_junction) {
            let sources = self.dispatch.take_pending_call_arg_sources_shared();
            let threaded =
                self.thread_over_junction(&cf.param_defs, &args, &mut |me, args, at| {
                    let sources = sources_beside_eigenstate(sources.as_ref(), at);
                    me.dispatch.set_pending_call_arg_sources_shared(sources);
                    me.call_activation_routine((data, cf), args, name_sym, compiled_fns, site)
                })?;
            if let Some(threaded) = threaded {
                return Ok(threaded);
            }
            self.dispatch.set_pending_call_arg_sources_shared(sources);
        }
        // The routine runs under its declaring method's record.
        let fixtures_mark = data.fixtures.clone().map(|f| self.push_scoped_fixtures(f));
        self.rearm_task_root_call_as_routine();
        // The routine's own package: the caller's, a module that was handed the
        // routine, would make the module's variables its own (#26062).
        let package = if cf.package.is_empty() || cf.package_is_routine_scoped() {
            self.current_package_sym()
        } else {
            cf.package_sym()
        };
        let result = self.call_compiled_function_named_in(
            cf,
            args,
            cf.compiled_fns.as_deref().unwrap_or(compiled_fns),
            (package, name_sym),
            Some(super::vm_call_named::HeldRoutine::of(data, cf)),
            site,
        );
        if let Some(mark) = fixtures_mark {
            self.end_scoped_fixtures(mark);
        }
        result
    }
}
