//! A call of a lexically imported multi family through the plan an earlier
//! call of the same dispatcher and argument types settled on (ADR-18580
//! Amendment 2, #22600). See `runtime/imported_multi_cache.rs` for the table.

use super::*;
use crate::gc::Gc;
use crate::runtime::imported_multi_cache::{
    ImportedMultiKey, ImportedMultiScope, ImportedMultiWorld, enabled,
};
use crate::value::SubData;

/// What [`Interpreter::try_imported_multi_cached`] did.
pub(super) enum ImportedMultiProbe {
    /// Ran the call; its result is on the stack.
    Done,
    /// Nothing, with the stack as it was. The key, when the call has one, is
    /// for the caller to arm around the general dispatch.
    Miss(Option<ImportedMultiKey>),
}

impl Interpreter {
    /// Whether the dispatcher `data` or one of the candidates it captured has
    /// a wrapper or roles composed in, which a remembered plan would skip.
    // Cost: O(1) while no routine was wrapped or composed into, else O(c),
    // c = candidates.
    pub(super) fn imported_family_changed(data: &SubData) -> bool {
        use crate::value::RoutineCell;
        if !RoutineCell::any_wrapped() && !RoutineCell::any_composed() {
            return false;
        }
        let changed = |cell: &RoutineCell| cell.has_wrappers() || cell.get().is_some();
        changed(&data.routine_cell)
            || match data
                .env
                .get_sym(crate::symbol::well_known::multi_dispatch_candidates())
                .map(Value::view)
            {
                Some(ValueView::Array(candidates, _)) => candidates.iter().any(
                    |cand| matches!(cand.view(), ValueView::Sub(cand) if changed(&cand.routine_cell)),
                ),
                _ => false,
            }
    }

    // Cost: O(1).
    #[inline]
    pub(super) fn imported_multi_world(&self) -> ImportedMultiWorld {
        ImportedMultiWorld {
            functions: self.caches.fn_resolve_gen,
            protos: self.types.routines().proto_generation(),
            subsets: self.types.registry().subsets.len(),
            operator_imports: self.module.operator_import_gen,
        }
    }

    // Cost: O(1).
    #[inline]
    pub(super) fn imported_multi_scope(&self) -> ImportedMultiScope {
        ImportedMultiScope {
            package: self.current_package_sym(),
            lexical_package: self.routine_stack().last().and_then(|f| f.lexical_package),
            unit: self.current_unit,
        }
    }

    /// Call the import set's dispatcher value `target` with the `arity`
    /// arguments on top of the stack through its recorded plan.
    // Cost: O(a) for the key, a = arguments, plus the plan's value checks and
    // the winner's call on a hit.
    pub(super) fn try_imported_multi_cached(
        &mut self,
        code: &CompiledCode,
        target: &Value,
        arity: usize,
        arg_sources_idx: Option<u32>,
    ) -> Result<ImportedMultiProbe, RuntimeError> {
        use ImportedMultiProbe::{Done, Miss};
        let ValueView::Sub(data) = target.view() else {
            return Ok(Miss(None));
        };
        let data: &Gc<SubData> = &data;
        if !enabled()
            || Self::imported_family_changed(data)
            || self.in_lvalue_assignment
            || self.stack.len() < arity
            || !self.dispatch.grown_family_dispatch.is_empty()
        {
            return Ok(Miss(None));
        }
        if data.routine_cell.has_added_dispatchees() {
            return Ok(Miss(None));
        }
        let world = self.imported_multi_world();
        if self.caches.imported_multi.is_refused(data, world)
            || crate::vm::vm_call_helpers::stack_args_have_slip(code, arg_sources_idx)
        {
            return Ok(Miss(None));
        }
        let start = self.stack.len() - arity;
        if self.stack[start..]
            .last()
            .is_some_and(Self::is_callsite_line_marker)
        {
            return Ok(Miss(None));
        }
        let args = self.stack.split_off(start);
        // A native argument picks another candidate than a boxed one.
        let site = crate::runtime::CallSite {
            literal_native_args: crate::vm::vm_call_helpers::native_args_mask(
                code,
                arg_sources_idx,
            ),
            ..crate::runtime::CallSite::none()
        };
        let Some(arg_keys) = self.multi_arg_type_keys_with_named_at(&args, &site) else {
            self.stack.extend(args);
            return Ok(Miss(None));
        };
        let scope = self.imported_multi_scope();
        let Some(plan) = self
            .caches
            .imported_multi
            .plan(data, world, scope, &arg_keys)
        else {
            self.stack.extend(args);
            // A `proto` the name reaches here may run a body of its own first.
            if !Self::is_lexical_family_dispatcher(data)
                && matches!(data.env.get_sym(crate::symbol::well_known::multi_dispatch_name()).map(Value::view),
                    Some(ValueView::Str(name)) if self.has_proto_cached(&name))
            {
                self.caches.imported_multi.refuse(data, world);
                return Ok(Miss(None));
            }
            return Ok(Miss(Some(ImportedMultiKey {
                dispatcher: Gc::downgrade(data),
                world,
                scope,
                arg_keys,
            })));
        };
        crate::vm::vm_stats::record_function_dispatch();
        self.set_pending_callsite_line(None);
        let arg_sources = self.decode_arg_sources_shared(code, arg_sources_idx);
        let arg_sources = arg_sources
            .map(|(s, _)| s)
            .filter(|s| s.len() == args.len());
        self.dispatch
            .set_pending_call_arg_sources_shared(arg_sources);
        let result = self.call_captured_plan(target, data, &plan, args);
        self.dispatch.set_pending_call_arg_sources(None);
        let result = self.maybe_fetch_rw_proxy(result?, data.fetches_returned_proxy())?;
        self.apply_pending_rw_writeback(code);
        self.stack.push(result);
        Ok(Done)
    }

    /// After the general dispatch of a call armed with a key: a dispatcher
    /// none of whose calls reach the captured plan is not asked again.
    // Cost: O(1).
    pub(super) fn settle_imported_multi_arm(&mut self, target: &Value, world: ImportedMultiWorld) {
        // Still armed, or taken by a route that recorded nothing.
        let unrecorded = self.caches.imported_multi.armed.take().is_some()
            || !std::mem::take(&mut self.caches.imported_multi.recorded);
        if unrecorded && let ValueView::Sub(data) = target.view() {
            self.caches.imported_multi.refuse(&data, world);
        }
    }
}
