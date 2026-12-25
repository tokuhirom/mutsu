//! Instance-method dispatch: resolve a candidate across the MRO, set up the
//! `nextsame`/`samewith` dispatch frame and method-wrap chain, run the resolved
//! candidate as compiled bytecode, and forward `handles`-delegation methods.
//! Class lifecycle/MRO lives in `class`; introspection in `class_introspection`.

use super::*;
use crate::symbol::Symbol;
use crate::value::AttrMap;

impl Interpreter {
    /// Render a dispatch-failure call profile the way rakudo does: positionals
    /// as their type name, named arguments as `:name(Type)` — falling back to
    /// `:Type` when the value's `.raku` dies (rakudo stringifies the value via
    /// `.raku` for the profile and degrades to the bare type on failure).
    pub(crate) fn format_call_arg_profile(&mut self, args: &[Value]) -> String {
        let mut parts = Vec::new();
        for a in args {
            match a.view() {
                ValueView::Pair(k, v) => {
                    parts.push(self.format_named_arg_profile(k, v));
                }
                ValueView::ValuePair(k, v) => {
                    let key = k.to_string_value();
                    parts.push(self.format_named_arg_profile(&key, v));
                }
                // A positional argument's type in the profile carries its
                // `:D`/`:U` definedness smiley (`Array:D`, `Array:U` for the
                // bare type object) the same way the invocant does in
                // `make_multi_no_match_error_detailed` — verified against
                // `raku` directly. A named argument's value does NOT (raku
                // renders `:y(Array)`, never `:y(Array:D)`), so this only
                // applies here, not in `format_named_arg_profile`.
                _ => {
                    let smiley = if matches!(
                        a.view(),
                        ValueView::Package(_) | ValueView::ParametricRole { .. }
                    ) {
                        ":U"
                    } else {
                        ":D"
                    };
                    parts.push(format!(
                        "{}{}",
                        crate::value::types::what_type_name(a),
                        smiley
                    ));
                }
            }
        }
        parts.join(", ")
    }

    fn format_named_arg_profile(&mut self, key: &str, val: &Value) -> String {
        let type_name = crate::value::types::what_type_name(val);
        // A Bool is spelled as the flag it is: `:a`, `:!a`.
        if type_name == "Bool" {
            let negation = if val.truthy() { "" } else { "!" };
            return format!(":{negation}{key}");
        }
        if matches!(
            val.view(),
            ValueView::Instance { .. } | ValueView::Package(_)
        ) && self
            .with_catch_marker(|this| this.call_method_with_values(val.clone(), "raku", vec![]))
            .is_err()
        {
            return format!(":{}", type_name);
        }
        format!(":{}({})", key, type_name)
    }

    /// Map-in/map-out wrapper over [`Self::run_instance_method_celled`]: the
    /// historical `(value, post-method attribute map)` contract. The map is
    /// materialized from the invocant's live cell (or the entry snapshot for a
    /// cell-less invocant) only here — the celled core returns `None` on the
    /// common path so cell-threading callers (the construction phases) never
    /// pay the whole-map `to_map()`.
    ///
    /// `site` tags the call with an ADR-0019 Phase E box E7 / Phase F box F6
    /// dispatch-resolver measurement name so [`Self::run_instance_method_celled`]
    /// shadow-checks its ad-hoc `resolve_method_with_owner_invocant` MRO walk
    /// against the E4 resolver (`resolution_sequence::resolve_sequence`) for
    /// that call specifically. Every caller family named in F6's box text
    /// (`vm_core_helpers::vm_run_instance_method`, `new`/role-pun `.new`,
    /// coercion, mut-lvalue, qualified dispatch, instance-ops, mut-dispatch,
    /// and the general call-dispatch fallback) now passes a distinct `site`
    /// — the box's original untagged wrapper (empty `site`, disabling the
    /// probe) has no callers left and was removed once every family was
    /// tagged, per the box's "gather evidence before migrating" discipline.
    pub(crate) fn run_instance_method_at(
        &mut self,
        site: &'static str,
        receiver_class_name: &str,
        attributes: AttrMap,
        method_name: &str,
        args: Vec<Value>,
        invocant: Option<Value>,
    ) -> Result<(Value, AttrMap), RuntimeError> {
        let cell = invocant.as_ref().and_then(Self::self_instance_attrs);
        let fallback = if cell.is_none() {
            Some(attributes.clone())
        } else {
            None
        };
        let (v, reconciled) = self.run_instance_method_celled(
            site,
            receiver_class_name,
            &attributes,
            method_name,
            args,
            invocant,
        )?;
        let final_attrs = match reconciled {
            Some(m) => m,
            None => cell.map(|c| c.to_map()).or(fallback).unwrap_or_default(),
        };
        Ok((v, final_attrs))
    }

    /// Cell-authoritative instance-method dispatch: resolve across the MRO, set
    /// up the dispatch frame / wrap chain, run the candidate compiled. Returns
    /// `(value, None)` on the common path — the invocant's shared attribute
    /// cell already holds every attribute mutation — and `(value, Some(map))`
    /// only when the exit reconcile recovered a `:=`-bound attribute beyond the
    /// cell contents (the caller must commit that map to its cell).
    ///
    /// (`monitor` serialization happens deeper, in `call_compiled_method` /
    /// `call_compiled_method_fast` — the two compiled-execution chokepoints —
    /// so both this slow path and the VM fast path are covered.)
    pub(crate) fn run_instance_method_celled(
        &mut self,
        site: &'static str,
        receiver_class_name: &str,
        attributes: &AttrMap,
        method_name: &str,
        args: Vec<Value>,
        invocant: Option<Value>,
    ) -> Result<(Value, Option<AttrMap>), RuntimeError> {
        crate::vm::vm_stats::record_resolver_method_dispatch(receiver_class_name, method_name);
        let inv_value = if let Some(inv) = &invocant {
            inv.clone()
        } else if attributes.is_empty() {
            Value::package(crate::symbol::Symbol::intern(receiver_class_name))
        } else {
            Value::make_instance(
                crate::symbol::Symbol::intern(receiver_class_name),
                attributes.clone(),
            )
        };
        let resolved = self.resolve_method_with_owner_invocant(
            receiver_class_name,
            method_name,
            &args,
            &inv_value,
        )?;
        // ADR-0019 Phase E box E7 (first consumer family, see
        // `Self::run_instance_method_at`'s doc comment): shadow-check this
        // carrier's ad-hoc MRO walk against the E4 resolver's
        // `resolve_sequence`, reusing the exact `shadow_check_resolver` probe
        // E4a wired at `resolve_method_cached`'s two boundaries
        // (`vm_call_method_compiled_cache.rs`). `record_dispatch_entry_intercept`/
        // `_outcome` reuse the generic E5/E6 dispatch-entry counters under a new
        // entry key ("runinstancemethod") -- the per-arm histogram (arm = method
        // name) is the traffic-shape breakdown; `notfound` is the sole other
        // outcome, since this carrier has no native/accessor fast path of its
        // own to record. A no-op unless `site` is non-empty AND `MUTSU_VM_STATS`
        // is set: zero behavior change.
        if !site.is_empty() {
            let method_sym = Symbol::intern(method_name);
            self.shadow_check_resolver(
                site,
                receiver_class_name,
                method_name,
                method_sym,
                &args,
                &inv_value,
                resolved.as_ref(),
            );
            if resolved.is_some() {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "runinstancemethod",
                    method_name,
                );
            } else {
                crate::vm::vm_stats::record_dispatch_entry_outcome("runinstancemethod", "notfound");
            }
        }
        let Some((owner_class, method_def)) = resolved else {
            return self.instance_method_not_found(
                receiver_class_name,
                method_name,
                args,
                inv_value,
                None,
            );
        };
        self.run_resolved_instance_method(
            receiver_class_name,
            attributes,
            method_name,
            args,
            invocant,
            inv_value,
            owner_class,
            &method_def,
            None,
        )
    }

    /// The `X::Multi::NoMatch` of a call no candidate of the user's `method`
    /// took, when nothing else can answer it: no proto body, accessor or built-in
    /// method of the name, no Junction to thread. `None` otherwise.
    // Cost: O(m * c), m = MRO length, c = candidates per class.
    pub(crate) fn refused_by_every_candidate(
        &mut self,
        cn: &str,
        method: &str,
        args: &[Value],
        target: &Value,
    ) -> Option<RuntimeError> {
        if method == "new"
            || !matches!(target.view(), ValueView::Instance { .. } | ValueView::Package(_))
            || args.iter().any(holds_junction)
            || !self.types.registry().classes.contains_key(cn)
            || !self.types.has_visible_user_method(cn, method)
            // A proto body with code of its own is the call's entry point.
            || self
                .lookup_proto_method(cn, method)
                .is_some_and(|(_, proto)| !crate::runtime::lexical_imports::proto_body_only_dispatches(&proto.body))
            || matches!(
                self.resolve_user_method_or_accessor(cn, method),
                Some(crate::runtime::UserMethodOrAccessor::Accessor)
            )
        {
            return None;
        }
        let mro = self.types.class_mro(cn);
        if crate::runtime::resolution_method_rank::builtin_method_level(&mro, method).is_some() {
            return None;
        }
        self.instance_method_not_found(cn, method, args.to_vec(), target.clone(), None)
            .err()
    }

    /// The `resolved == None` leg of [`Self::run_instance_method_celled`],
    /// extracted (ADR-0019 E9c-2) so a proto `{*}` redispatch's own
    /// boundary-resolved no-match
    /// (`resolve_method_within_boundary` returning `None`) can reuse the same
    /// error-shape logic with its own `boundary_owner` instead of by-name
    /// re-entering the whole dispatch pipeline. `boundary_owner` narrows the
    /// `X::Multi::NoMatch` candidate listing exactly as
    /// `resolve_method_with_owner_impl`'s own boundary narrowed the walk that
    /// failed to resolve; ordinary dispatch passes `None`.
    pub(crate) fn instance_method_not_found(
        &mut self,
        receiver_class_name: &str,
        method_name: &str,
        args: Vec<Value>,
        inv_value: Value,
        boundary_owner: Option<Symbol>,
    ) -> Result<(Value, Option<AttrMap>), RuntimeError> {
        // Distinguish X::Multi::NoMatch (method exists but no candidate
        // matched) from X::Method::NotFound (method does not exist at all,
        // e.g. submethod on ancestor only).
        if self.types.has_visible_user_method(receiver_class_name, method_name) {
            // `self.new(:named)` on a concrete invocant whose class declares
            // user multi `new` candidates that don't match: Mu.new(*%attrinit)
            // is always available as a fallback multi candidate, exactly as
            // `dispatch_new` provides for type-object targets. An explicit
            // `proto method new` owns dispatch, so no fallback then. Gated on
            // a concrete invocant: `dispatch_new`'s own user-new probe runs
            // with a Package invocant and must surface no-match to reach its
            // default-constructor fall-through (not recurse through here).
            if method_name == "new"
                && matches!(
                    inv_value.view(),
                    ValueView::Instance { .. } | ValueView::Mixin(..)
                )
                && self
                    .lookup_proto_method(receiver_class_name, "new")
                    .is_none()
                && args
                    .iter()
                    .all(|a| matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
            {
                let v = self.dispatch_new(
                    Value::package(crate::symbol::Symbol::intern(receiver_class_name)),
                    args,
                )?;
                return Ok((v, None));
            }
            // A user `multi method` on an `is Array`/`is Hash` subclass only adds
            // candidates: a call none of them accepts still reaches the
            // inherited Positional/Associative implementation on the backing
            // storage (`multi method AT-POS($, :$leap!)` leaves a plain
            // `$o[0]` to `Array.AT-POS`). An explicit proto owns dispatch.
            if let ValueView::Instance { attributes, .. } = inv_value.view()
                && self
                    .lookup_proto_method(receiver_class_name, method_name)
                    .is_none()
            {
                if matches!(method_name, "AT-POS" | "EXISTS-POS")
                    && let Some(storage) = attributes.as_map().get(crate::symbol::wk::array_storage()).cloned()
                {
                    let v = self.call_method_with_values(storage, method_name, args)?;
                    return Ok((v, None));
                }
                if let Some(res) =
                    self.try_hash_storage_delegate_qualified(&inv_value, method_name, &args)
                {
                    return res.map(|v| (v, None));
                }
            }
            // The user candidates of a `multi method` (or an `augment`ed one) join
            // the candidates the receiver inherits from a built-in `proto`
            // (`Any.map`, `Any.elems`, `Mu.say`): a call none of the user's
            // accepts reaches the built-in one, as in Rakudo
            // (`class D { multi method elems(Int $x) }; D.new.elems` is 1).
            // The row table has no signatures, so "the built-in is a multi" is
            // approximated by "the receiver's MRO has a built-in of that name".
            // TODO: rank the built-in's candidates with the user's (#12751).
            // A type object reaches the built-in too when the user's candidates
            // are all `:D` (`multi method Bool(::?CLASS:D:)` on `C.Bool` is
            // `Mu.Bool`, False).
            if !matches!(inv_value.view(), ValueView::Mixin(..))
                && !self.dispatch.native_base_bypass_hit(&inv_value, Symbol::intern(method_name))
                && self
                    .lookup_proto_method(receiver_class_name, method_name)
                    .is_none()
            {
                let mro = self.types.class_mro(receiver_class_name);
                if crate::runtime::resolution_method_rank::builtin_method_level(&mro, method_name).is_some() {
                    let v = self.run_core_type_builtin(inv_value, method_name, args)?;
                    return Ok((v, None));
                }
            }
            let sigs = self.format_method_candidate_signatures(
                receiver_class_name,
                method_name,
                boundary_owner,
            );
            let profile = self.format_call_arg_profile(&args);
            let concrete = !matches!(inv_value.view(), ValueView::Package(_));
            return Err(
                super::methods_signature_errors::make_multi_no_match_error_detailed(
                    method_name,
                    receiver_class_name,
                    concrete,
                    &profile,
                    &sigs,
                ),
            );
        }
        // A field read on an `is repr('CStruct')` handle: the instance
        // carries the C pointer, so resolve the name against the struct's
        // declared field layout and read it out of native memory
        // (`$ssl.server`, `nativecast(evp_cipher_st, $c).key_len`). The
        // class declares the fields as attributes but has no storage for
        // them, so accessor resolution reaches here.
        if args.is_empty()
            && let Some(field) = self.cstruct_field_value(&inv_value, method_name)
        {
            return Ok((field, None));
        }
        let type_name = receiver_class_name.to_string();
        Err(
            super::methods_signature_errors::make_method_not_found_error(
                method_name,
                &type_name,
                false,
            ),
        )
    }


    /// The `resolved == Some((owner_class, method_def))` leg of
    /// [`Self::run_instance_method_celled`], extracted (ADR-0019 E9c-2) so a
    /// proto `{*}` redispatch can invoke an ALREADY-resolved winning
    /// candidate (from `resolve_method_within_boundary`) through the exact
    /// same run path ordinary dispatch uses — native-call check, ambiguous
    /// check, wrap-chain interception, MRO deferral-tail frame push, and the
    /// compiled run leg — instead of re-entering the whole dispatch pipeline
    /// by name. `boundary_owner` narrows the `X::Multi::Ambiguous` candidate
    /// listing exactly as the resolution that produced `method_def` was
    /// itself narrowed; ordinary dispatch passes `None`.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn run_resolved_instance_method(
        &mut self,
        receiver_class_name: &str,
        attributes: &AttrMap,
        method_name: &str,
        args: Vec<Value>,
        invocant: Option<Value>,
        inv_value: Value,
        owner_class: Symbol,
        method_def: &MethodDef,
        boundary_owner: Option<Symbol>,
    ) -> Result<(Value, Option<AttrMap>), RuntimeError> {
        // Ambiguous multi dispatch: two or more candidates were equally
        // specific. Raise X::Multi::Ambiguous rather than silently choosing.
        if self.dispatch.dispatch_ambiguous {
            self.dispatch.dispatch_ambiguous = false;
            let sigs = self.format_method_candidate_signatures(
                receiver_class_name,
                method_name,
                boundary_owner,
            );
            return Err(super::methods_signature_errors::make_multi_ambiguous_error(
                method_name,
                receiver_class_name,
                &sigs,
            ));
        }
        let make_invocant_for_dispatch =
            |invocant: &Option<Value>, attributes: &AttrMap| -> Value {
                if let Some(inv) = invocant {
                    inv.clone()
                } else if attributes.is_empty() {
                    Value::package(Symbol::intern(receiver_class_name))
                } else {
                    Value::make_instance(Symbol::intern(receiver_class_name), attributes.clone())
                }
            };
        // Check for method-level wrap chain on this candidate. The
        // `has_any_wrap_chains` prefilter matters: without it every slow-path
        // instance call (e.g. every bless/TWEAK) pays a candidate-index scan
        // even though no `.wrap` exists in the whole program (mirrors the
        // compiled path's guard in vm_call_method_compiled.rs).
        //
        // ADR-0019 E9b-2: a SINGLE `MethodDispatchFrame` carries the
        // below-outermost wrappers, the winner (as an ordinary resolved
        // `Candidate`), and the MRO tail — replacing the separate
        // `WrapDispatchFrame` + by-name "original" re-entry. This is the P1
        // fix (`todo/tickets/wrap-chain-skipped-inside-foreign-wrap-dispatch.md`):
        // no `is_inside_wrap_dispatch()` guard is needed anymore, since the
        // "original" is never re-entered by name — a nested call to a
        // DIFFERENT wrapped method now enters its own chain like any fresh
        // dispatch.
        //
        // A wrapped multi DISPATCHER (`runtime::dispatcher_wrap`) takes
        // precedence: its chain runs once, before candidate selection, and
        // ends in a re-dispatch of the whole multi instead of this winner.
        if self.types.has_any_wrap_chains()
            && let Some(outermost) = self.enter_method_wrap_chain(
                receiver_class_name,
                method_name,
                owner_class,
                crate::runtime::MethodDefRef::Borrowed(method_def),
                &args,
                make_invocant_for_dispatch(&invocant, attributes),
            )?
        {
            let mut call_args = vec![inv_value.clone()];
            call_args.extend(args);
            self.dispatch.shift_arg_sources_for_wrap_invocant();
            let result = self.call_sub_value(outermost, call_args);
            self.dispatch.pop_method_samewith_context();
            self.dispatch.method_dispatch_stack.pop();
            // The wrapped call mutated attributes (if any) through the live
            // cell; there is no `:=` reconcile on this path.
            return result.map(|v| (v, None));
        }
        let invocant_for_dispatch = make_invocant_for_dispatch(&invocant, attributes);
        // A user-overridden grammar `parse`/`subparse`/`parsefile` still needs an MRO
        // frame even with no further USER candidate, so a `nextsame`/`nextwith` inside
        // it can defer to the NATIVE grammar parse — the base candidate that is not a
        // `MethodDef` and so never appears in `remaining` (YAMLish's `method parse`
        // does `nextwith($input, :actions(Actions))`).
        let grammar_parse = super::GrammarParse::of(method_name).is_some()
            && self.class_is_grammar(receiver_class_name);
        // A lazy tail removes its frame again when it is built empty, which
        // is what not pushing one means (see `method_dispatch_lazy_tail`).
        let (remaining, lazy_tail) = match self.plan_deferral_tail(
            receiver_class_name,
            method_name,
            &args,
            method_def,
            &inv_value,
            !grammar_parse,
        )? {
            super::method_dispatch_lazy_tail::DeferralTail::Empty => (Vec::new(), None),
            super::method_dispatch_lazy_tail::DeferralTail::Lazy(lazy) => (Vec::new(), Some(lazy)),
            super::method_dispatch_lazy_tail::DeferralTail::Eager(tail) => (tail, None),
        };
        let grammar_parse_fallback = remaining.is_empty() && grammar_parse;
        let pushed_dispatch =
            !remaining.is_empty() || lazy_tail.is_some() || grammar_parse_fallback;
        let mut pushed_token = 0;
        self.push_method_samewith_context(
            receiver_class_name,
            method_name,
            &args,
            Some(invocant_for_dispatch.clone()),
        );
        if pushed_dispatch {
            let rw_params =
                super::builtins_dispatch_next::rw_scalar_positional_params(&method_def.param_defs);
            let dispatch_token = self.dispatch.next_dispatch_token();
            pushed_token = dispatch_token;
            self.dispatch
                .method_dispatch_stack
                .push(MethodDispatchFrame {
                    receiver_class: receiver_class_name.to_string(),
                    invocant: invocant_for_dispatch,
                    args: args.clone(),
                    remaining,
                    rw_params,
                    dispatch_token,
                    arg_sources: None,
                    in_wrapper: false,
                    lazy_tail,
                    exhausted_falls_through: false,
                });
        }
        // Check for `is DEPRECATED` trait on the method
        if let Some(ref msg) = method_def.deprecated_message {
            let cl = self.test_pending_callsite_line;
            self.check_deprecation_for_method_with_line(method_name, owner_class.as_str(), msg, cl);
        }
        // §B: run the resolved (non-wrapped) candidate as compiled bytecode via the
        // VM-native `call_compiled_method` instead of the tree-walk
        // `forward_resolved_delegation` recompile-each-call path. The MRO frame is
        // already pushed above, so the candidate's own `nextsame`/`callsame`
        // continues this chain. This is the hot path for multi-method dispatch and
        // `samewith` re-dispatch reached through `call_method_with_values`
        // (roast S12-methods/defer-next.t: method `m` x10000). Delegation forwarders
        // (synthesized, `compiled_code = None`) and any other uncompiled method keep
        // the interpreter path.
        let result = self.run_resolved_method_celled(
            receiver_class_name,
            crate::symbol::Symbol::intern(owner_class.as_str()),
            crate::symbol::Symbol::intern(method_name),
            method_def,
            attributes,
            args,
            invocant,
        );
        self.dispatch.pop_method_samewith_context();
        if pushed_dispatch {
            self.dispatch.pop_method_dispatch_frame_with_token(pushed_token);
        }
        result
    }

    /// §B: run an already-resolved method/submethod candidate as compiled bytecode
    /// (`call_compiled_method`). A candidate with no `compiled_code` is compiled
    /// on-demand in place first (`compile_method_def_in_place`), so the only thing that
    /// still reaches `forward_resolved_delegation` is a `handles`-delegation forwarder
    /// (#3658 — its former tree-walk method-execution arm has been deleted). Same
    /// `(result, attrs-to-commit)` contract at every resolved-candidate call site (the
    /// `run_instance_method` general dispatch and the construction/destruction
    /// BUILD/TWEAK/DESTROY runners).
    ///
    /// `pending_rw_writeback_sources` is merged (not restored) around the call so a
    /// sibling `submethod BUILD { $o++ }` write queued for an outer `.new` survives a
    /// nested `.new` (#3620) and the body's own captured-outer writes also propagate. A
    /// `submethod` that `fail`ed comes back as an unhandled Failure *value*; re-raise it
    /// as `Err(is_fail)` so the construction sites' fail-to-Failure handling is unchanged
    /// (a non-submethod keeps a Failure as a legitimate return). Attributes are committed
    /// from the live cell (unwrapping a `Mixin` self to its inner instance) unless
    /// `:=`-adjusted.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn run_resolved_method_compiled_or_treewalk(
        &mut self,
        receiver_class_name: &str,
        owner_class: &str,
        method_name: &str,
        method_def: MethodDef,
        attributes: AttrMap,
        args: Vec<Value>,
        invocant: Option<Value>,
    ) -> Result<(Value, AttrMap), RuntimeError> {
        let cell = invocant
            .as_ref()
            .and_then(|value| self.method_attr_cell(value, owner_class));
        // Non-instance invocant (no live cell): keep the entry snapshot as the
        // unadjusted fallback map, mirroring the pre-Option return contract.
        let fallback = if cell.is_none() {
            Some(attributes.clone())
        } else {
            None
        };
        let (v, reconciled) = self.run_resolved_method_celled(
            receiver_class_name,
            crate::symbol::Symbol::intern(owner_class),
            crate::symbol::Symbol::intern(method_name),
            &method_def,
            &attributes,
            args,
            invocant,
        )?;
        // Read the committed attribute map from the live cell of `self`,
        // unwrapping a `Mixin` invocant to its inner instance (so a
        // runtime-`does` mixin method's attribute mutations are captured,
        // not a stale entry snapshot). A `Some` reconcile keeps the
        // `:=`-recovered snapshot.
        let final_attrs = match reconciled {
            Some(m) => m,
            None => cell.map(|c| c.to_map()).or(fallback).unwrap_or_default(),
        };
        Ok((v, final_attrs))
    }

    /// Cell-authoritative core of [`Self::run_resolved_method_compiled_or_treewalk`]:
    /// `(value, None)` on the common path (the invocant's shared cell holds every
    /// attribute mutation); `(value, Some(map))` when the exit reconcile recovered a
    /// `:=`-bound attribute (or a delegation forwarder rebuilt the map) — the caller
    /// commits that map to its cell.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn run_resolved_method_celled(
        &mut self,
        receiver_class_name: &str,
        owner_sym: crate::symbol::Symbol,
        method_sym: crate::symbol::Symbol,
        method_def: &MethodDef,
        attributes: &AttrMap,
        args: Vec<Value>,
        invocant: Option<Value>,
    ) -> Result<(Value, Option<AttrMap>), RuntimeError> {
        // The owner and method arrive interned: a construction phase step
        // holds them from plan build, so a TWEAK call does not re-intern them.
        let owner_class = owner_sym.as_str();
        crate::alloc_scope!("resolved-method-celled");
        // Writeback-safety gate (§B, #3658 step 4 — free_var_writes filter REMOVED).
        // Any resolved candidate that has compiled bytecode and is not a delegation
        // forwarder now runs compiled, regardless of what free vars it writes:
        //   - captured-outer *lexical* writes (`method m { $outer++ }`) propagate via
        //     `call_compiled_method` queuing `pending_rw_writeback_sources` + the
        //     caller drain MERGING it (#3664);
        //   - dynamic (`$*x`) / captured-outer writes from a nested CLOSURE inside
        //     the body (the grammar reduce-time action `method delim { my $f = { $*L =
        //     '<' }; $f() }`) propagate now that the method fast-path `can_skip_merge`
        //     also gates on `has_calls` (#3670) — so the closure's env write is merged
        //     back instead of dropped;
        //   - attribute twigils (`.count`/`!x`/…) are not in `free_var_writes` at all
        //     (#3666).
        // A delegation forwarder is synthesized with `compiled_code = None`, so it
        // falls through to `forward_resolved_delegation` (the remaining reason it
        // still exists).
        // On-demand compile (§B, #3658): a resolved candidate reached before its
        // owner's registration compile pass — or one added at runtime (a role method
        // punned via `does`, a custom-HOW method) — can still have no `compiled_code`.
        // Compile this exact candidate's body IN PLACE (not via re-resolution, which
        // would mis-pick an override for a qualified `$obj.Class::meth` call) so it
        // runs compiled instead of tree-walked. Only a genuinely body-less method
        // (stub / delegation forwarder) then stays on the tree-walk path. The
        // compiled-execution Mixin/instance attribute writeback is handled by
        // `self_instance_attrs` (unwraps a `Mixin` self to the inner cell) in
        // the attr ops and the `final_attrs` commit below.
        // Borrowed on the hot path; cloned only for the cold on-demand compile
        // (a candidate reached before its owner's registration compile pass).
        let compiled_holder: Option<MethodDef>;
        let method_def: &MethodDef =
            if method_def.compiled_code.is_none() && method_def.delegation.is_none() {
                let mut owned = method_def.clone();
                let dist = self.module.resolve_package_distribution(owner_class);
                crate::runtime::accessors_resolve::compile_method_def_in_place_with_dist(&mut owned, owner_class, dist);
                compiled_holder = Some(owned);
                compiled_holder.as_ref().unwrap()
            } else {
                method_def
            };
        let writeback_safe_compiled =
            method_def.compiled_code.is_some() && method_def.delegation.is_none();
        if !writeback_safe_compiled {
            // A delegation forwarder threads the map functionally (it may insert
            // an updated delegate); surface it as `Some` so the caller commits.
            return self
                .forward_resolved_delegation(
                    receiver_class_name,
                    owner_class,
                    method_def.clone(),
                    attributes.clone(),
                    args,
                    invocant,
                )
                .map(|(v, updated)| (v, Some(updated)));
        }
        crate::alloc_scope_named!(_sc_cc, "resolved-method-celled:prep");
        let cc = method_def.compiled_code.clone().unwrap();
        let empty_fns = crate::opcode::CompiledFns::default();
        let fns_ref = method_def.compiled_fns.as_deref().unwrap_or(&empty_fns);
        let saved_pending = std::mem::take(&mut self.coherence.pending_rw_writeback_sources);
        crate::alloc_scope_end!(_sc_cc);
        crate::alloc_scope_named!(_sc_call, "resolved-method-celled:call");
        let saved_unit = self.current_unit;
        self.current_unit = self.io.unit_of_source(method_def.source_file.as_deref());
        let call_result = self.call_compiled_method(
            receiver_class_name,
            owner_sym,
            method_sym,
            method_def,
            &cc,
            crate::vm::vm_method_call_attrs::CallAttrs::Map(attributes),
            args,
            invocant,
            fns_ref,
            false,
        );
        // Parameter defaults are evaluated while binding, before the method
        // routine frame is pushed. Anchor that phase to the method's defining
        // compunit so its file-private helpers remain visible across modules.
        // The method body itself already records the same source file on its
        // routine frame; this only covers the pre-frame bind phase.
        self.current_unit = saved_unit;
        crate::alloc_scope_end!(_sc_call);
        // MERGE the saved sibling writes (e.g. a sibling BUILD's captured-outer
        // write queued for the outer `.new` caller to drain, #3620) with the
        // body's OWN captured-outer writes that `call_compiled_method` recorded
        // on exit — rather than RESTORING `saved_pending`, which would discard
        // the body's writes (so a method's `$outer++` would be lost). With the
        // `free_var_writes.is_empty()` writeback-safety gate above on, the body
        // records nothing, so this is inert; it becomes correct once the gate is
        // relaxed for captured-outer-writing bodies.
        let mut merged = saved_pending;
        for src in std::mem::take(&mut self.coherence.pending_rw_writeback_sources) {
            if !merged.contains(&src) {
                merged.push(src);
            }
        }
        self.coherence.pending_rw_writeback_sources = merged;
        match call_result {
            Ok((v, reconciled)) => {
                if method_def.is_submethod
                    && let Some(mut err) = self.failure_to_runtime_error_if_unhandled(&v)
                {
                    err.control = Some(crate::value::Control::Fail);
                    return Err(err);
                }
                Ok((v, reconciled))
            }
            Err(e) => Err(e),
        }
    }

    /// Forward a `handles`-delegation method to its delegate. (§B #3658: the former
    /// tree-walk method-execution arm — the `run_block` of the user method body —
    /// has been deleted. Every non-delegation candidate is now compiled on-demand by
    /// its caller (`compile_method_def_in_place`) before reaching here, so this only
    /// handles delegation forwarders.)
    /// A Proxy-bound delegate (a lazy attribute) is FETCHed: a method is called
    /// on what it holds, not on the Scalar around it.
    // Cost: O(1) for a non-Proxy delegate; a Proxy runs its FETCH.
    pub(super) fn fetch_proxy_delegate(&mut self, delegate: Value) -> Result<Value, RuntimeError> {
        let bare = delegate.clone().deref_container();
        if bare.is_proxy_value() {
            Ok(self.auto_fetch_proxy(&bare)?.deref_container())
        } else {
            Ok(delegate)
        }
    }

    pub(super) fn forward_resolved_delegation(
        &mut self,
        receiver_class_name: &str,
        owner_class: &str,
        method_def: MethodDef,
        attributes: AttrMap,
        args: Vec<Value>,
        invocant: Option<Value>,
    ) -> Result<(Value, AttrMap), RuntimeError> {
        if let Some((ref attr_var_name, ref target_method)) = method_def.delegation {
            // Method-based delegation: attr_var_name starts with `&`, meaning
            // the delegate is obtained by invoking the named method on self.
            let delegate = if let Some(source_method) = attr_var_name.strip_prefix('&') {
                let invocant_val = if let Some(ref inv) = invocant {
                    inv.clone()
                } else if attributes.is_empty() {
                    Value::package(Symbol::intern(receiver_class_name))
                } else {
                    Value::make_instance(Symbol::intern(receiver_class_name), attributes.clone())
                };
                self.call_method_with_values(invocant_val, source_method, Vec::new())?
            } else {
                let attr_key = attr_var_name
                    .trim_start_matches('.')
                    .trim_start_matches('!');
                // The attributes the dispatch handed over are empty for a `but`
                // mixin's inner instance: read the delegate attribute off the
                // invocant itself then.
                attributes
                    .get(attr_key)
                    .cloned()
                    .or_else(|| {
                        let inner = invocant.as_ref().map(|inv| match inv.view() {
                            ValueView::Mixin(inner, _) => inner.as_ref().clone(),
                            _ => inv.clone(),
                        })?;
                        match inner.view() {
                            ValueView::Instance { attributes, .. } => {
                                attributes.as_map().get(attr_key).cloned()
                            }
                            _ => None,
                        }
                    })
                    .unwrap_or(Value::NIL)
            };
            let delegate = self.fetch_proxy_delegate(delegate)?;
            // An `is built(:bind)` attribute holds the caller's container; the
            // delegate is the value in it (`+$obj` with `handles <Numeric>`).
            let delegate = if attr_var_name.starts_with('&') {
                delegate
            } else {
                delegate.deref_container()
            };
            let is_method_based = attr_var_name.starts_with('&');
            let attr_key = attr_var_name
                .trim_start_matches('&')
                .trim_start_matches('.')
                .trim_start_matches('!');
            if delegate == Value::NIL {
                return Err(RuntimeError::new(format!(
                    "No such method '{}' for invocant of type '{}'",
                    target_method, receiver_class_name
                )));
            }
            let delegate_id = match delegate.view() {
                ValueView::Instance { id, .. } => Some(id),
                _ => None,
            };
            let delegate_class = match delegate.view() {
                ValueView::Instance { class_name, .. } => Some(class_name),
                _ => None,
            };
            // An `@`/`%` attribute delegate is a *value*, so a mutating target
            // method (`ASSIGN-POS`, `push`, `ASSIGN-KEY`, ...) would update a
            // copy and the write would vanish — `handles <AT-POS ASSIGN-POS>`
            // only ever appeared to work through the punned-role mixin path.
            // Bind the delegate to a temp variable and dispatch through the mut
            // path (what `call_method_mut_with_values` needs to write back), then
            // fold the updated container into the attribute map the caller
            // installs. Mirrors the mut dispatcher's own delegation arm.
            let container_temp = match delegate.view() {
                _ if is_method_based => None,
                ValueView::Array(..) => Some("@__mutsu_delegation_tmp__"),
                ValueView::Hash(_) => Some("%__mutsu_delegation_tmp__"),
                _ => None,
            };
            let result = if let Some(temp_var) = container_temp {
                // The temp name is fixed (the mut dispatcher's delegation arm
                // uses the same one), so save any binding a delegation further
                // out on the stack left behind and put it back afterwards.
                let saved_temp = self.env.get(temp_var).cloned();
                self.env.insert(temp_var.to_string(), delegate.clone());
                let r = self.call_method_mut_with_values(temp_var, delegate, target_method, args);
                let updated = self.env.get(temp_var).cloned();
                match saved_temp {
                    Some(prev) => self.env.insert(temp_var.to_string(), prev),
                    None => self.env.remove(temp_var),
                };
                let r = r?;
                if let Some(updated) = updated {
                    let mut attrs = attributes;
                    attrs.insert(attr_key.to_string(), updated);
                    return Ok((r, attrs));
                }
                r
            } else {
                self.call_method_with_values(delegate, target_method, args)?
            };
            // For Instance delegates, check if the delegate was mutated and update
            // the frontend's attribute with the updated delegate.
            if !is_method_based && let (Some(did), Some(dcn)) = (delegate_id, delegate_class) {
                // Look for the updated delegate in env bindings
                let mut updated_delegate = None;
                for val in self.env.values() {
                    if let ValueView::Instance { class_name, id, .. } = val.view()
                        && class_name == dcn
                        && id == did
                    {
                        updated_delegate = Some(val.clone());
                        break;
                    }
                }
                if let Some(updated) = updated_delegate {
                    let mut attrs = attributes;
                    attrs.insert(attr_key.to_string(), updated);
                    return Ok((result, attrs));
                }
            }
            return Ok((result, attributes));
        }
        // §B (#3658): the non-delegation tree-walk method-execution arm (the
        // `run_block` of the user method body) has been DELETED. Every caller now
        // compiles a non-delegation candidate on-demand
        // (`compile_method_def_in_place`) before reaching here, so this function is
        // only entered for a delegation forwarder (handled above). A non-delegation
        // method reaching this point would be an internal invariant violation.
        let _ = (&owner_class, &attributes, &args, &invocant);
        Err(RuntimeError::new(format!(
            "internal error: forward_resolved_delegation reached for a non-delegation method on '{}' (should have been compiled on-demand)",
            receiver_class_name
        )))
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether `receiver_class_name` sees a user-declared, public `method_name`
    /// candidate anywhere in its MRO (a `my` method only on the class itself).
    /// It is what tells a failed dispatch apart as X::Multi::NoMatch (the
    /// method exists, no candidate took the arguments) rather than
    /// X::Method::NotFound.
    // Cost: O(m * c), m = MRO length, c = `method_name` candidates per class.
    pub(crate) fn has_visible_user_method(
        &self,
        receiver_class_name: &str,
        method_name: &str,
    ) -> bool {
        self.class_mro(receiver_class_name).iter().any(|cn| {
            self.registry()
                .user_method_overloads(cn.as_str(), method_name)
                .is_some_and(|ovs| {
                    let is_ancestor = cn.as_str() != receiver_class_name;
                    ovs.iter()
                        .any(|d| !d.is_private && (!d.is_my || !is_ancestor))
                })
        })
    }
}

/// Whether `arg` is a Junction, or a named argument whose value is one.
// Cost: O(1).
pub(crate) fn holds_junction(arg: &Value) -> bool {
    match arg.view() {
        ValueView::Pair(_, value) => value.is_junction_value(),
        _ => arg.is_junction_value(),
    }
}
