//! The tail of [`Interpreter::try_compiled_method_mut_or_interpret_sym`]: the
//! part that reaches an actual dispatch once every pre-dispatch probe in that
//! function's prefix has declined the call.
//!
//! Split out so the `CallMethodMut` plain-method lane (#8880, see
//! `vm_call_method_plain_lane`) can enter it directly for a
//! `(class, method)` pair whose prefix has already been proven inert, without
//! the prefix being duplicated or the shared code drifting between the two
//! entries.

use super::*;
use crate::vm::vm_method_call_attrs::CallAttrs;

impl Interpreter {
    /// Resolve the receiver's user method and dispatch it; failing that, the
    /// "lever A" native forks and finally the interpreter fallback.
    pub(super) fn compiled_mut_resolved_dispatch(
        &mut self,
        target_name: &str,
        target: Value,
        method_sym: crate::symbol::Symbol,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let method: &str = method_sym.as_str();
        // Reuse the receiver's already-interned class Symbol instead of
        // resolving it to a String and re-interning that String back to a
        // Symbol (`Symbol -> resolve() -> intern()` round-trip) on every call.
        let class_sym_opt = match target.view() {
            ValueView::Instance { class_name, .. } => Some(class_name),
            ValueView::Package(name) => Some(name),
            _ => None,
        };
        let class_name = class_sym_opt.map(|s| s.as_str());
        if let Some(cn) = class_name
            && let Some(value) = self.winning_class_scoped_accessor(cn, method_sym, &args)
        {
            return value;
        }
        // A quoted or run-time name (`$obj."street"()`) reaches this tail where
        // the plain name is answered by the accessor lane. A class's own
        // `has $.street` accessor outranks a role-composed `method street`
        // (S14-roles/attributes.t "Class prioritization"), so when the
        // accessor wins the per-level race the resolver below must not hand
        // back the role's method.
        let accessor_wins = matches!(target.view(), ValueView::Instance { .. })
            && class_name.is_some_and(|cn| {
                matches!(
                    self.resolve_user_method_or_accessor_sym(cn, method_sym),
                    Some(crate::runtime::UserMethodOrAccessor::Accessor)
                )
            });
        if let Some(cn) = class_name
            && let Some(class_sym) = class_sym_opt
            && !accessor_wins
            && let Some((owner_class, method_def)) =
                self.resolve_method_cached(cn, method, class_sym, method_sym, &args, &target)?
        {
            // Ambiguous multi dispatch: two or more candidates matched equally
            // well. Raise X::Multi::Ambiguous instead of silently picking one.
            self.take_dispatch_ambiguity(cn, method)?;
            if let Some(result) = self.check_method_wrap_chain(
                cn,
                owner_class,
                method,
                crate::runtime::MethodDefRef::Shared(&method_def),
                &target,
                &args,
            ) {
                return result;
            }
            // Resolve to a def carrying compiled bytecode, compiling on demand
            // for methods added after the registration compile pass (e.g.
            // `.^add_method`, ledger §1) so they run as bytecode rather than
            // tree-walking. None → native receiver, keep interpreter fallback.
            let resolved: Option<(
                crate::symbol::Symbol,
                std::sync::Arc<crate::runtime::MethodDef>,
            )> = if method_def.compiled_code.is_some() {
                Some((owner_class, method_def))
            } else if !method_def.body.is_empty() {
                self.populate_uncompiled_method(cn, owner_class.as_str(), method, &args, &target)?
            } else {
                None
            };
            if let Some((owner_class, method_def)) = resolved {
                // #8880: control only gets here by being declined, in order, by
                // every probe in this function's prefix and in the opcode's --
                // each of them returns when it claims a call. So arriving here
                // *is* the proof that the prefix is inert for this receiver
                // class and method name, and it is where the lane's memo is
                // written. See `vm_call_method_plain_lane`.
                self.note_plain_method_lane_reached(class_sym, method_sym);
                // ADR-15737 D1: record this tail's outcome for a lane gate that
                // asked (`vm_method_call_plan`).
                self.install_method_call_plan(
                    class_sym,
                    method_sym,
                    owner_class,
                    &method_def,
                    &target,
                    &args,
                );
                // Its type-object twin for a class's own `new`
                // (`vm_user_new_lane`).
                if method_sym == crate::symbol::wk::new_method() {
                    self.install_user_new_lane(class_sym, owner_class, &method_def, &target, &args);
                }
                let cc = method_def.compiled_code.clone().expect("compiled_code set");
                let target_id = match target.view() {
                    ValueView::Instance { id, .. } => Some(id),
                    _ => None,
                };
                let attrs_cell = match target.view() {
                    ValueView::Instance { attributes, .. } => Some(attributes.clone()),
                    _ => None,
                };
                // The real receiver, never its type object: a deferral candidate
                // constrained `(A:D:)` / `(Str:D:)` must see a DEFINED invocant.
                let invocant_for_dispatch = target.clone();
                let pushed_dispatch = loan_env!(
                    self,
                    push_method_dispatch_frame_sym(
                        class_sym,
                        method_sym,
                        &args,
                        invocant_for_dispatch,
                        Some((owner_class, &method_def))
                    )
                )?;
                let invocant = Some(target);
                let empty_fns = CompiledFns::default();
                let fns_ref = method_def.compiled_fns.as_deref().unwrap_or(&empty_fns);
                let trusted = self.types.multi_method_winner_trust(&method_def);
                let method_result = self.call_compiled_method(
                    cn,
                    owner_class,
                    method_sym,
                    &method_def,
                    &cc,
                    attrs_cell
                        .as_ref()
                        .map_or(CallAttrs::Empty, CallAttrs::Cell),
                    args,
                    invocant,
                    fns_ref,
                    trusted,
                );
                if pushed_dispatch {
                    self.dispatch.pop_method_dispatch();
                }
                self.dispatch.pop_method_samewith_context();
                return self.finish_compiled_method_mut_call(
                    class_sym,
                    target_id,
                    attrs_cell.as_ref(),
                    &method_def,
                    method_result,
                );
            }
        }
        if !accessor_wins
            && let Some(result) = self.try_internal_code_row(&target, method_sym, &args)
        {
            return result;
        }
        if !accessor_wins
            && target.instance_is_exception_by_name()
            && !crate::runtime::find_method_intercept::any_user_find_method()
            && !self.native_lever_a_user_override_sym(&target, method_sym)
            && let Some(result) = self.exception_rows_by_owner(&target, method, &args)
        {
            return self.settle_native_warning(result);
        }
        if !accessor_wins
            && crate::builtins::method_table::owner_declares_sym(crate::sym!("Grammar"), method_sym)
            && !self.native_lever_a_user_override_sym(&target, method_sym)
            && let Some(result) = self.grammar_row(&target, method_sym, &args)
        {
            return self.settle_native_warning(result);
        }
        if !accessor_wins
            && !method.starts_with('!')
            && crate::builtins::method_table::owner_declares_sym(crate::sym!("Match"), method_sym)
            && !crate::runtime::find_method_intercept::any_user_find_method()
            && !self.native_lever_a_user_override_sym(&target, method_sym)
            && !args.iter().any(Value::is_junction_value)
            && let Some(result) = self.try_internal_match_row(&target, method_sym, &args)
        {
            return result;
        }
        // Arrays and buffers can use the same place-based row as CallMethodMut.
        // A thread-shared name goes through the atomic-store lane.
        if (matches!(target.view(), ValueView::Array(..))
            || target.receiver_shape() == Some(crate::value::DispatchShape::Buf))
            && !args.iter().any(Value::is_junction_value)
            && !(self.threads.shared_vars_active && self.container_lane_applies(target_name))
        {
            let mut place = crate::builtins::method_table::ReceiverPlace::var(target_name, &target);
            if let Some(result) =
                crate::builtins::method_table::invoke_mut(self, &mut place, method_sym, &args)
            {
                return result;
            }
        }
        if !accessor_wins
            && let Some(result) = self.try_internal_grammar_token(&target, method_sym, &args)?
        {
            return Ok(result);
        }
        if !accessor_wins
            && let Some(result) =
                self.try_internal_shape_row(&target, method_sym, &args, Some(target_name))
        {
            return result;
        }
        if !accessor_wins
            && args.is_empty()
            && Self::is_cursor_state_attribute(method)
            && let Some(class) = target.plain_instance_class()
            && !crate::runtime::find_method_intercept::any_user_find_method()
            && !self.has_user_method_of(class, method_sym)
            && !self.native_lever_a_user_override_sym(&target, method_sym)
            && let Some(value) = self.cursor_state_accessor(&target, method, None)
        {
            return Ok(value);
        }
        if !accessor_wins
            && let Some(result) = self.try_internal_rakuast_constructor(&target, method_sym, &args)
        {
            return result;
        }
        if !accessor_wins
            && method_sym == crate::sym!("new_type")
            && let Some(result) = loan_env!(self, try_direct_how_new_type(&target, &args))
        {
            return result;
        }
        if !accessor_wins
            && let Some(result) = self.try_internal_default_new(&target, method_sym, &args)
        {
            return result;
        }
        if !accessor_wins
            && let Some(result) =
                self.try_compiled_named_callback(target_name, &target, method_sym, &args)
        {
            return result;
        }
        if let Some(result) = self.try_internal_pipeline_method(&target, method_sym, &args) {
            return result;
        }
        // A class method of a built-in type (`Supply.on-demand`,
        // `Promise.in`, `Thread.start`, ...) is a row of the method table:
        // the by-name dispatch's own class-method lookup, asked directly
        // (#20195).
        if !accessor_wins
            && !args.iter().any(Value::is_junction_value)
            && let Some(result) = self.type_object_class_method(&target, method, &args)
        {
            return result;
        }
        // Full method dispatch runs on the frame's env as it is, scoped or not:
        // a closure built from it captures up to its frame root
        // (`layered_capture`), and the callee chains its own frame over it
        // (#12882).
        // TODO: compile to bytecode — remaining native receiver shapes (#21132).
        // This also carries reflection and compile-time calls (ledger §C).
        crate::vm::vm_stats::record_method_fallback(method);
        crate::vm::vm_stats_slow_path_sites::record(std::panic::Location::caller(), method);
        self.loan_env_for(|i| i.call_method_mut_with_values(target_name, target, method, args))
    }

    /// What a compiled user-method call does with its answer on return:
    /// commit a `:=`-adjusted attribute snapshot to the receiver's cell, and
    /// fetch a returned Proxy unless the method is rw-capable or the call is
    /// an assignment target. Shared by the dispatch tail and the method-call
    /// plan's replay (`vm_method_call_plan`).
    // Cost: O(1), plus the snapshot commit (O(attributes)) when the body
    // rebound one with `:=`, plus a Proxy's FETCH.
    pub(super) fn finish_compiled_method_mut_call(
        &mut self,
        class_sym: crate::symbol::Symbol,
        target_id: Option<u64>,
        attrs_cell: Option<&crate::gc::Gc<crate::value::InstanceAttrs>>,
        method_def: &crate::runtime::MethodDef,
        method_result: Result<(Value, Option<AttrMap>), RuntimeError>,
    ) -> Result<Value, RuntimeError> {
        let (result, reconciled) = method_result?;
        if let Some(id) = target_id {
            // Commit only a `:=`-adjusted snapshot (cell-CAS race
            // avoidance — see the primary dispatch site).
            if let (Some(m), Some(cell)) = (&reconciled, attrs_cell) {
                cell.commit_attrs(m.clone());
            }
            if result.is_proxy_value()
                && !self.in_lvalue_assignment
                && !Self::method_is_rw_capable(method_def)
                && matches!(result.view(), ValueView::Proxy { .. })
            {
                // Without a `:=` adjustment the returned map is absent —
                // re-snapshot the live cell for the proxy fetcher.
                let proxy_attrs = match (&reconciled, attrs_cell) {
                    (Some(m), _) => m.clone(),
                    (None, Some(cell)) => cell.to_map(),
                    (None, None) => AttrMap::new(),
                };
                return loan_env!(
                    self,
                    proxy_fetch(&result, None, class_sym.as_str(), &proxy_attrs, id)
                );
            }
        }
        Ok(result)
    }
}

impl crate::runtime::type_state::TypeState {
    /// #10986: whether the method winner that `resolve_method_cached` just
    /// returned may skip its constraint predicates when it binds. A `multi` winner was matched against these
    /// exact arguments: a candidate with a `where`/subset parameter is
    /// value-dependent, so it is never served from the type-keyed multi
    /// cache, and `pick_method_winner_from_sequence` returns a multi only out
    /// of its `method_args_match_for_invocant` matches. The binder may trust
    /// that verdict instead of running each predicate a second time. The
    /// caller passes the answer to `call_compiled_method` /
    /// `dispatch_compiled_method`, which hand it to this call's own bind only.
    // Cost: O(p), p = the winner's parameter count.
    pub(super) fn multi_method_winner_trust(&self, def: &crate::runtime::MethodDef) -> bool {
        def.is_multi
            && def
                .param_defs
                .iter()
                .any(|pd| self.param_runs_constraint_predicate(pd))
    }
}
