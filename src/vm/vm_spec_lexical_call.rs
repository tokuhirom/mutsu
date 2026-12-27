//! Calls of a `my sub` from a compiled body (`vm_spec_sub_call`).
//!
//! The chunk names the routine at compile time (`lexical_routine_at`), so
//! there is no name to resolve: the call asks what the frame-lexical front
//! (`vm_frame_lexical_front`) asks and goes through the same doors, the
//! routine's TRIR chunk or its light call, which enters the callee's own
//! compiled body. Whatever that front leaves to the ordinary path stops the
//! body before the call, and the frame makes it.

use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_run::SpecStores;
use super::*;
use crate::opcode::FrameLexicalRef;
use crate::runtime::StaticCallSite;
use crate::runtime::call_site::CallSite;
use crate::value::FunctionDefHostExt;

impl Interpreter {
    /// The routine `r` and its name, unless it is wrapped.
    // Cost: O(1).
    fn spec_lexical_callee(&self, r: FrameLexicalRef) -> Option<(Arc<CompiledFunction>, Symbol)> {
        let target = self.lexicals.frame_lexical_routines.get(&r)?;
        let wrapped = target
            .def
            .as_ref()
            .is_some_and(|def| def.routine_cell().has_wrappers());
        (!wrapped).then(|| (Arc::clone(&target.cf), target.name))
    }

    /// `ValueArg` for a call of `r`: `Some` when it binds its arguments'
    /// values and not their variables.
    // Cost: O(1).
    pub(super) fn spec_lexical_binds_values(&self, r: FrameLexicalRef) -> Option<()> {
        let (cf, _) = self.spec_lexical_callee(r)?;
        (!cf.has_rw_positional_param && !cf.has_sigilless_positional_param).then_some(())
    }

    /// `CallSub` of the `my sub` `r`: the `CallFunc` at body op `at` on the
    /// top `n` values of `stack`. `None` before the callee ran, with the stack
    /// as it was.
    // Cost: O(a) beyond the callee, a = arguments.
    pub(super) fn spec_call_lexical(
        &mut self,
        run: &SpecRun<'_>,
        (at, r): (u16, FrameLexicalRef),
        fns: &CompiledFns,
        (stack, n): (&mut SpecStack, usize),
        (stores, effected): (&mut SpecStores, &mut bool),
    ) -> Option<Step> {
        let OpCode::CallFunc {
            arg_sources_idx,
            static_arg_types,
            ..
        } = run.body.ops.get(usize::from(at))?
        else {
            return None;
        };
        if self.in_lvalue_assignment || self.trir.pending_activation.is_some() {
            return None;
        }
        self.sync_world_wraps();
        self.sync_world_tokens();
        let (cf, name) = self.spec_lexical_callee(r)?;
        let args = stack.top(n)?;
        if cf.param_defs.is_empty()
            || cf.has_rw_positional_param
            || cf.has_sigilless_positional_param
            || args.iter().any(|a| {
                if a.as_int().is_some() {
                    return false;
                }
                a.is_any_pair_value()
                    || a.is_junction_value()
                    || super::vm_call_helpers::bound_proxy(a).is_some()
                    || matches!(a.view(), ValueView::Slip(_))
            })
            || !self.is_positional_light_call_eligible(&cf, name.as_str(), n, args, None)
        {
            return None;
        }
        // A body that only computes on machine integers has no effect.
        #[cfg(feature = "jit")]
        if let Some(v) = self.int_leaf_sub_value(&cf, args) {
            stack.truncate(stack.len - n);
            stack.push(v)?;
            return Some(Step::Next);
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        let args = stack.pop_n(n)?;
        self.sync_source_line(run.body, usize::from(at));
        self.set_pending_callsite_line(None);
        let base = self.stack.len();
        self.stack.extend(args);
        // The routine's body resolves its own nested subs from its own table.
        let fns = cf.compiled_fns.as_deref().unwrap_or(fns);
        let chunk = match cf.trir {
            Some(_) => self.try_call_trir_as(&cf, base, None, fns, true),
            None => None,
        };
        let done = match chunk {
            Some(done) => done,
            None => {
                // The result is read from the body's own stack, where no
                // later call settles a Scalar it still owes.
                let mut static_args = StaticCallSite::of(run.body, *static_arg_types);
                static_args.owed_arg_result = false;
                let site = CallSite::of_op(
                    static_args,
                    *arg_sources_idx,
                    super::vm_call_helpers::stack_arg_kinds(run.body, *arg_sources_idx),
                    // Only multi-candidate ranking reads the literal mask.
                    0,
                );
                self.call_compiled_function_positional_light_at(
                    &cf,
                    base,
                    fns,
                    (name.as_str(), name),
                    None,
                    &site,
                )
            }
        };
        self.stack.truncate(base);
        crate::vm::vm_stats::record_function_dispatch();
        let done = match done {
            Ok(v) if v.is_proxy_value() => {
                self.maybe_fetch_rw_proxy(v, cf.fetches_returned_proxy())
            }
            done => done,
        };
        self.spec_sub_done(done, stack)
    }
}
