//! A call of an imported multi family that has a `proto` of its own.
//!
//! The import binds the family's dispatcher value, and calling that value ends
//! at the family's qualified name (`Pkg::name`), which the declaring package
//! still answers with its proto and ranking intact
//! (`ByNameRoute::Named`). Reached through the value, that call went through
//! the interpreter's `call_function` funnel each time. Here it takes the call
//! op's own route for the name, with its remembered winners (#22600).

use super::*;
use crate::gc::Gc;
use crate::runtime::StaticCallSite;
use crate::runtime::call_site::CallSite;
use crate::runtime::captured_by_name_route::ByNameRoute;
use crate::value::SubData;

impl Interpreter {
    /// Run the `CallFunc` at `code.ops[call_ip]`, whose callee an import binds
    /// to the dispatcher `target`, as the call of the family's qualified name.
    /// `false`, with the stack as it was, when the call is not one of those.
    // Cost: O(a + p) for a remembered winner, a = arguments, p = its
    // parameters, plus the call; otherwise the proto's dispatch.
    pub(super) fn try_imported_proto_family(
        &mut self,
        code: &CompiledCode,
        call_ip: usize,
        target: &Value,
        compiled_fns: &CompiledFns,
    ) -> Result<bool, RuntimeError> {
        let Some(OpCode::CallFunc {
            name_idx,
            arity,
            arg_sources_idx,
            literal_native_args,
            static_arg_types,
        }) = code.ops.get(call_ip)
        else {
            return Ok(false);
        };
        let ValueView::Sub(data) = target.view() else {
            return Ok(false);
        };
        let arg_kinds = crate::vm::vm_call_helpers::stack_arg_kinds(code, *arg_sources_idx);
        if arg_kinds.slip {
            return Ok(false);
        }
        let Some(name_sym) = self.imported_proto_family_name(code.const_sym(*name_idx), &data)
        else {
            return Ok(false);
        };
        let site = CallSite::of_op(
            StaticCallSite::of(code, *static_arg_types),
            *arg_sources_idx,
            arg_kinds,
            *literal_native_args,
        );
        let raise = |this: &mut Self, e: RuntimeError| {
            this.record_call_resume_point(code, call_ip, &e);
            e
        };
        if self
            .try_multi_light_call((code, true), name_sym, *arity, compiled_fns, &site)
            .map_err(|e| raise(self, e))?
        {
            return Ok(true);
        }
        let start = self.stack.len() - *arity as usize;
        // The threading over a junction and the fetch of a proxy are the
        // dispatcher value's call's.
        if self.stack[start..].iter().any(|arg| {
            matches!(
                arg.unwrap_varref().view(),
                ValueView::Junction { .. } | ValueView::Proxy { .. }
            )
        }) {
            return Ok(false);
        }
        let (args, callsite_line) = self.sanitize_call_args(&self.stack[start..]);
        let name = name_sym.as_str();
        let mut failed = None;
        let winner = self.vm_resolve_trivial_proto_candidate(name, &args, &mut failed, &site);
        if let Some(e) = failed {
            self.stack.truncate(start);
            return Err(raise(self, e));
        }
        let Some(def) = winner else {
            return Ok(false);
        };
        self.stack.truncate(start);
        crate::vm::vm_stats::record_function_dispatch();
        self.set_pending_callsite_line(callsite_line);
        let arg_sources = self
            .decode_arg_sources_shared(code, *arg_sources_idx)
            .map(|(sources, _)| sources)
            .filter(|sources| sources.len() == args.len());
        let result = self
            .run_trivial_proto_winner(
                code,
                (name, name_sym),
                &def,
                (args, arg_sources),
                compiled_fns,
                &site,
            )
            .map_err(|e| raise(self, e))?;
        self.apply_pending_rw_writeback(code);
        self.stack.push(result);
        Ok(true)
    }

    /// `Pkg::name`, when a call here of `data`, the dispatcher an import binds
    /// `name` to, is the call of that name and nothing else.
    // Cost: O(1) for the scope that asked last; otherwise O(c), c = candidates.
    fn imported_proto_family_name(&mut self, name: Symbol, data: &Gc<SubData>) -> Option<Symbol> {
        if !crate::runtime::imported_multi_cache::enabled()
            // A native routine's `$!do` rebind (#22598) concerns only the calls of
            // that routine, which the candidate's own call looks at.
            || crate::value::RoutineCell::any_rewrapped()
            || data.routine_cell.has_wrappers()
            // Likewise for a role mixed into another routine (`is native` does).
            || data.routine_cell.get().is_some()
            || self.in_lvalue_assignment
            || !self.dispatch.grown_family_dispatch.is_empty()
            || data.routine_cell.has_added_dispatchees()
        {
            return None;
        }
        let world = self.imported_multi_world();
        if !self.caches.imported_multi.is_refused(data, world) {
            // Not seen before: only a family whose package has a proto for it
            // can be one, and one reached by any name never settles on a
            // captured plan.
            self.materialize_pending_base(name);
            let qualified = crate::qualified::qualified(data.package, name);
            if !self.has_proto(qualified.as_str()) {
                return None;
            }
            let route = self.derive_imported_proto_route(name, data)?;
            let family = route.qualified();
            let world = self.imported_multi_world();
            let scope = self.imported_multi_scope();
            self.caches.imported_multi.refuse(data, world);
            self.caches
                .imported_multi
                .set_family_name(data, world, scope, family);
            return family;
        }
        let scope = self.imported_multi_scope();
        if let Some(family) = self.caches.imported_multi.family_name(data, world, scope) {
            #[cfg(debug_assertions)]
            if let Some(known) = family {
                let fresh = self
                    .derive_imported_proto_route(name, data)
                    .and_then(ByNameRoute::qualified);
                assert!(
                    fresh.is_none_or(|fresh| fresh == known),
                    "imported proto family `{name}`: remembered as {known}, now {fresh:?}"
                );
            }
            return family;
        }
        let family = self
            .derive_imported_proto_route(name, data)
            .and_then(ByNameRoute::qualified);
        self.caches
            .imported_multi
            .set_family_name(data, world, scope, family);
        family
    }

    /// The name a call of `data` goes through from here, or `None` when it goes
    /// to its captured candidates or does more than dispatch.
    // Cost: O(c), c = candidates.
    fn derive_imported_proto_route(&mut self, name: Symbol, data: &SubData) -> Option<ByNameRoute> {
        let candidates = self.plain_dispatcher_candidates(name, data)?;
        self.captured_by_name_route(data, name.as_str(), &candidates)
            .0
    }
}
