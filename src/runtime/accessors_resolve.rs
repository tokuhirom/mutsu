//! Method-body compilation, `resolve_code_var`, and smart-match/sequence eval.
use super::*;
use crate::compiled_lazy::RoutineBodySlot;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;
use crate::value::FunctionDefHostExt;

use crate::meta_ns::CORE_ROUTINE_KEY;

/// What `Interpreter::resolve_code_var_scoped` reads from the env.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum CodeVarEnv {
    /// The code variable `&name`, and a block's sub that a closure carries.
    All,
    /// Only the latter.
    BlockSubs,
    Nothing,
}

impl Interpreter {
    /// Compile method bodies for a given class using the bytecode compiler.
    pub(crate) fn compile_class_methods(&mut self, class_name: &str) {
        let dist = self.module.resolve_package_distribution(class_name);
        self.types
            .registry_mut()
            .map_user_methods_in_place(Symbol::intern(class_name), |def| {
                compile_method_def_in_place_with_dist(def, class_name, dist.clone());
            });
    }

    /// Compile method bodies for a given role.
    pub(crate) fn compile_role_methods(&mut self, role_name: &str) {
        let dist = self.module.resolve_package_distribution(role_name);
        if let Some(role_def) = self.types.registry_mut().roles.get_mut(role_name) {
            compile_methods_for_map(&mut role_def.methods, role_name, dist);
        }
    }

    pub(crate) fn smart_match_values(&mut self, left: &Value, right: &Value) -> bool {
        self.smart_match(left, right)
    }

    pub(crate) fn eval_sequence_values(
        &mut self,
        left: Value,
        right: Value,
        exclude_end: bool,
    ) -> Result<Value, RuntimeError> {
        let result = self.eval_sequence(left, right, exclude_end)?;
        // The `...` operator returns a Seq in Raku, not a List/Array.
        // Convert finite Array results to Seq; LazyList results stay as-is.
        if let ValueView::Array(items, _) = result.view() {
            Ok(Value::seq(items.to_vec()))
        } else {
            Ok(result)
        }
    }

    /// Build a first-class `Sub` value from a resolved `FunctionDef`, capturing
    /// the current env so the callable outlives its defining scope. Shared by the
    /// operator and ordinary code-var resolution paths.
    ///
    /// The returned `Sub`'s `id` is stabilized to the routine's REGISTRATION
    /// clone id (`__mutsu_callable_id::Pkg::name`, the same env marker
    /// `Self::sub_state_scope_id` already trusts for `state`-variable scoping)
    /// when a registration record is visible, instead of always minting a
    /// fresh id via `next_instance_id()`. Without this, every bareword mention
    /// of `&f` built a brand-new `SubData` with a brand-new id, so `&f.WHICH`
    /// changed on every read and a `.wrap()` chain keyed on one mention's id
    /// (`resolution_call_sub.rs`'s `wrap_chains.get(&data.id)`) was invisible
    /// to a direct call through any OTHER mention
    /// (`todo/tickets/code-var-mention-remakes-the-sub.md`). The clone-id
    /// marker already gives exactly the right granularity for free: it is set
    /// once for a top-level/class-method sub (stable for the program's
    /// lifetime, matching raku), and re-set on every `RegisterSub` execution
    /// for a sub nested inside another routine's body (a fresh id per
    /// invocation of the enclosing routine, also matching raku — verified
    /// against `raku` directly: a nested `my sub` closes fresh per call even
    /// when it captures nothing from the enclosing scope). A def with no
    /// visible registration record (a synthesized/EVAL-installed def, or one
    /// looked up before its `RegisterSub` ran) falls back to today's
    /// fresh-mint behavior, unchanged.
    ///
    /// A routine that writes a free variable gets the stable id too: the
    /// per-id replay of a mutated free variable that once made that unsafe
    /// (`roast/S03-metaops/hyper.t`'s `$runs⚛++`) was retired with
    /// `closure_captured_state` (ADR-0055 slice 5), so a reassignment of the
    /// captured variable between two `&f` mentions is seen by the next call.
    pub(crate) fn sub_value_from_function_def(&self, def: crate::runtime::FunctionDef) -> Value {
        let compiled_body = def.compiled.clone();
        if let Some(code) = def.dispatchee() {
            return code.clone();
        }
        // Filtered like a closure capture, not the whole live env: sharing the
        // running frame's tier made its next write copy the tier (#9169).
        let mut captured_env = self.routine_code_object_env(
            compiled_body
                .get::<crate::compiled_lazy::RoutineBody>()
                .map(|body| body.get()),
        );
        captured_env.remove("__mutsu_callable_type");
        // The routine's return type is its own, never the running frame's: a
        // capture taken inside `sub f(--> Supply)` (whole-env when the callee
        // has no compiled code, or reflective) carries f's
        // `__mutsu_return_type`, which `&g` would then enforce on g's own
        // `return` (App::Lorea's `$path.&normalise` inside a gather pulled
        // from `watch-recursive(--> Supply)`). Same rule as closure creation
        // in `vm_closure_build`.
        captured_env.remove_sym(crate::symbol::well_known::return_type());
        if let Some(ref return_type) = def.return_type {
            captured_env.insert(
                "__mutsu_return_type".to_string(),
                Value::str(return_type.clone()),
            );
            // Where the spelling names a scope-specific type object, record
            // it on the routine for `.returns` asked from another scope.
            if def.routine_cell().return_type().is_none()
                && let Some(ty) = self.scoped_type_object(return_type)
            {
                def.routine_cell().note_return_type(ty);
            }
        }
        self.note_value_constraints_on(def.routine_cell(), &def.param_defs, false);
        if let Some(callable_type) = def.declarator.callable_type() {
            captured_env.insert(
                "__mutsu_callable_type".to_string(),
                Value::str_from(callable_type),
            );
        }
        let empty_sig = def.empty_sig;
        let writes_free_vars = compiled_body
            .get::<crate::compiled_lazy::RoutineBody>()
            .map(|body| body.get())
            .is_none_or(|cf| {
                !cf.code.free_var_writes.is_empty() || !cf.code.free_var_container_writes.is_empty()
            });
        let stable_id = self.code_object_id(def.package, def.name);
        // The routine's own bytecode rides along, so calling this code object runs
        // compiled code instead of re-compiling the AST body copied below
        // (ADR-0019 C6c).
        let compiled_routine = compiled_body
            .get::<crate::compiled_lazy::RoutineBody>()
            .map(|body| body.get())
            .cloned();
        let declared_readonly = def.captured_readonly().cloned();
        let routine_cell = def.routine_cell().clone();
        routine_cell.note_handed_out();
        let mut data = Value::sub_data_for_routine(
            def.package,
            def.name,
            def.params,
            def.param_defs,
            def.body,
            def.is_rw,
            captured_env,
            compiled_routine,
            Vec::new(),
        );
        // A routine nested in another one (`my sub` inside `sub mk`) writes the
        // enclosing routine's own variables, whose readonly state is decided
        // HERE, in the frame that mentions `&name` -- not by whoever calls the
        // code object later (#10389). A top-level routine's captured variables
        // belong to no running routine frame, so the mentioning frame says
        // nothing about them: they take the snapshot of the frame the
        // declaration registered in instead (#11070).
        let captured_readonly = compiled_body
            .get::<crate::compiled_lazy::RoutineBody>()
            .map(|body| body.get())
            .and_then(|cf| {
                if cf.code.declared_in_routine {
                    self.lexicals.capture_readonly_state(&cf.code)
                } else if writes_free_vars
                    || !cf.code.nested_sub_written_free.is_empty()
                    || !cf.code.container_ref_capture_syms.is_empty()
                    || !cf.code.free_var_call_arg_syms.is_empty()
                {
                    declared_readonly
                } else {
                    None
                }
            });
        // Preserve empty_sig from the FunctionDef (arity checks, e.g. sort
        // rejecting 0-arity callables), stabilize the id, and share the def's
        // composition cell (ADR-11827: this rebuild IS the routine, so a
        // `does` on it is seen by every other value of it).
        // A routine declared in a method closes over the method's `self`,
        // `?CLASS` and `?ROLE` (ADR-14843): its call continues the record.
        data.fixtures = self.capture_fixtures();
        data.routine_cell = routine_cell;
        data.empty_sig = empty_sig;
        if let Some(id) = stable_id {
            data.id = id;
            // Registered to run a `BEGIN`: the run of the program registers
            // the routine again, and both are the same one.
            data.is_rebuilt = self.runs_ahead_of_program();
        }
        data.captured_readonly = captured_readonly;
        Value::sub_value(crate::gc::Gc::new(data))
    }

    /// Build a first-class dispatcher that captures every visible candidate of
    /// a multi routine. Code values returned by a custom `EXPORT` hook need the
    /// same treatment as a directly resolved multi: the hook may return
    /// `&infix:<op>`, and that value must retain the private multi candidates
    /// declared by the exporting compilation unit after its load scope ends.
    /// `dispatcher` (a [`Self::sub_value_from_multi_candidates`] value) with
    /// `member` among its captured candidates. A candidate's `.dispatcher` is
    /// the dispatcher of the family it belongs to, so it contains the
    /// candidate: a `multi` declared inside `sub EXPORT` is lexical to the
    /// call, and a later importer's `$candidate.dispatcher` gathers a visible
    /// set that no longer has it (NativeLibs' `$exp.dispatcher`).
    // Cost: O(c * p), c = captured candidates, p = parameters compared.
    pub(crate) fn dispatcher_containing(&self, dispatcher: Value, member: &Value) -> Value {
        let ValueView::Sub(disp) = dispatcher.view() else {
            return dispatcher;
        };
        let ValueView::Sub(member_data) = member.view() else {
            return dispatcher;
        };
        let Some(ValueView::Array(captured, kind)) = disp
            .env
            .get("__mutsu_multi_dispatch_candidates")
            .map(Value::view)
        else {
            return dispatcher;
        };
        let member_sig = format!("{:?}", member_data.param_defs);
        let present = captured.iter().any(|c| {
            matches!(c.view(), ValueView::Sub(d)
                if d.name == member_data.name && format!("{:?}", d.param_defs) == member_sig)
        });
        if present {
            return dispatcher;
        }
        let mut items: Vec<Value> = captured.iter().cloned().collect();
        items.push(member.clone());
        let mut next: crate::value::SubData = (**disp).clone();
        // The candidate set is no longer the by-name family's.
        next.env.remove("__mutsu_multi_dispatch_gen");
        next.env.insert(
            "__mutsu_multi_dispatch_candidates".to_string(),
            Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(items)),
                kind,
            ),
        );
        Value::sub_value(crate::gc::Gc::new(next))
    }

    /// `dispatcher` keeping its `.wrap` chain in the cell of `proto` when a
    /// routine declares that proto. Each entry of the routine registers a
    /// new clone of the proto, and a run-time wrap stays on the entry's own
    /// (#20889), where the family cell is one per declaration (an implicit
    /// proto's, ADR-20889 W1). A family a nested scope derives under the
    /// proto (`family_is_derived`) is not the proto's: it keeps its family
    /// cell (#20983).
    // Cost: O(1) for a proto of the program's top level; else one code
    // object built.
    pub(crate) fn adopt_routine_proto_cell(dispatcher: Value, proto: &FunctionDef) -> Value {
        if proto.scope_depth == 0 || proto.dispatchee().is_some() {
            return dispatcher;
        }
        let ValueView::Sub(data) = dispatcher.view() else {
            return dispatcher;
        };
        if data.routine_cell.same(proto.routine_cell()) {
            return dispatcher;
        }
        let mut next: crate::value::SubData = (**data).clone();
        next.routine_cell = proto.routine_cell().clone();
        Value::sub_value(crate::gc::Gc::new(next))
    }

    /// `dispatcher` (a [`Self::sub_value_from_multi_candidates`] value) running
    /// the family's `proto` first, when its body does more than `{*}`: a call
    /// through the value runs the proto, whose `{*}` comes back to the
    /// captured candidates (ADR-8751 stage 2). An only-star proto adds nothing
    /// the candidates do not already answer
    /// ([`crate::runtime::lexical_imports::proto_body_only_dispatches`]).
    // Cost: O(e), e = the proto's captured env (one code object built).
    pub(crate) fn with_dispatch_proto(
        &self,
        dispatcher: Value,
        proto: &crate::runtime::FunctionDef,
    ) -> Value {
        if crate::runtime::lexical_imports::proto_body_only_dispatches(&proto.body) {
            return dispatcher;
        }
        let ValueView::Sub(data) = dispatcher.view() else {
            return dispatcher;
        };
        let proto_value = self.sub_value_from_function_def(proto.clone());
        let mut next: crate::value::SubData = (**data).clone();
        next.env
            .insert_sym(crate::symbol::wk::multi_dispatch_proto(), proto_value);
        Value::sub_value(crate::gc::Gc::new(next))
    }

    /// `dispatcher` carrying its family's `proto`: run by a call when its body
    /// does more than `{*}` ([`Self::with_dispatch_proto`]), and otherwise
    /// kept for introspection only (`wk::multi_dispatch_declared_proto`).
    // Cost: O(e), e = the proto's captured env (one code object built).
    pub(crate) fn with_declared_proto(
        &self,
        dispatcher: Value,
        proto: &crate::runtime::FunctionDef,
    ) -> Value {
        if !crate::runtime::lexical_imports::proto_body_only_dispatches(&proto.body) {
            return self.with_dispatch_proto(dispatcher, proto);
        }
        let ValueView::Sub(data) = dispatcher.view() else {
            return dispatcher;
        };
        let proto_value = self.sub_value_from_function_def(proto.clone());
        let mut next: crate::value::SubData = (**data).clone();
        // The dispatcher belongs where its proto was declared (`&Pkg::f`).
        next.package = proto.package;
        next.env.insert_sym(
            crate::symbol::wk::multi_dispatch_declared_proto(),
            proto_value,
        );
        Value::sub_value(crate::gc::Gc::new(next))
    }

    /// `dispatcher` (a [`Self::sub_value_from_multi_candidates`] value over
    /// user candidates of the built-in operator `name`, `infix:<+>`) falling
    /// back to the operator itself when no captured candidate accepts a call
    /// (`multi_dispatch_builtin_fallback`, ADR-8751 stage 2). The value never
    /// takes the by-name call path: the registry does not hold its
    /// candidates.
    // Cost: O(e), e = the dispatcher's captured env (one code object built).
    pub(crate) fn with_builtin_operator_fallback(dispatcher: Value) -> Value {
        let ValueView::Sub(data) = dispatcher.view() else {
            return dispatcher;
        };
        let mut next: crate::value::SubData = (**data).clone();
        next.env.remove("__mutsu_multi_dispatch_gen");
        next.env.insert_sym(
            crate::symbol::wk::multi_dispatch_builtin_fallback(),
            Value::TRUE,
        );
        // The value stands for the operator, so it has the operator's
        // positional signature, as mutsu's own `&infix:<op>` routine reports
        // it (`$arg0, $arg1`): `.arity`, `.count`, `.signature` and a caller
        // that picks a mode by arity (`.sort(&infix:<leg>)` compares, it does
        // not map keys) read the operator, not the capture a family
        // dispatcher declares (#13792). A call never binds these: it goes to
        // the captured candidates (`call_captured_candidates`).
        let arity = match next.env.get("__mutsu_multi_dispatch_name").map(Value::view) {
            Some(ValueView::Str(name)) => {
                crate::runtime::accessors::inferred_operator_arity(name.as_str())
            }
            _ => None,
        };
        if let Some(arity) = arity {
            let names: Vec<String> = (0..arity).map(|i| format!("arg{i}")).collect();
            next.param_defs = std::sync::Arc::new(
                names
                    .iter()
                    .map(|name| crate::ast::ParamDef::plain_positional(name))
                    .collect(),
            );
            next.params = std::sync::Arc::new(names);
        }
        Value::sub_value(crate::gc::Gc::new(next))
    }

    pub(crate) fn sub_value_from_multi_candidates(
        &self,
        name: &str,
        mut candidates: Vec<std::sync::Arc<crate::runtime::FunctionDef>>,
    ) -> Value {
        // A dispatcher holds its candidates in declaration order, as rakudo's
        // does: two that tie on narrowness (a role-typed and a class-typed
        // parameter) go to the one declared first. A gather walks the
        // registry's map in bucket order, so the captured list ranked them
        // arbitrarily (Red's `:%column!` pair, #18043). Stable, so rows that
        // carry no stamp keep the order they came in.
        candidates.sort_by_key(|def| def.decl_order);
        // A nested scope's family holds only the outer candidates the parse
        // reached before the scope's first one (#21049).
        crate::runtime::wrap_tables::retain_derived_family(&mut candidates, |def| def);
        // The family's wrap chain lives on its anchor's family cell, so every
        // `&name` mention of this family shares it, and a scope that adds
        // candidates under an outer family has a family of its own, as
        // rakudo's derived proto is (ADR-20889 W1, #20983).
        let family_cell = crate::runtime::wrap_tables::family_anchor(&candidates)
            .map(|cand| self.dispatch.family_cell_of(cand));
        let mut base_env = self.env.clone();
        // The caller's callable kind belongs to its frame, not to the routine
        // being resolved. Stamp each candidate from its own declarator below.
        base_env.remove("__mutsu_callable_type");
        base_env.remove_sym(crate::symbol::wk::multi_is_default());
        let candidate_subs: Vec<Value> = candidates
            .iter()
            .map(|cand| {
                if let Some(code) = cand.dispatchee() {
                    return code.clone();
                }
                let mut env = base_env.clone();
                if let Some(kind) = cand.declarator.callable_type() {
                    env.insert("__mutsu_callable_type".to_string(), Value::str_from(kind));
                }
                if cand.is_default {
                    env.insert_sym(crate::symbol::wk::multi_is_default(), Value::TRUE);
                }
                // The candidate's return spec is its own (the dispatcher's
                // `base_env` is a capture of the running frame).
                env.remove_sym(crate::symbol::well_known::return_type());
                if let Some(return_type) = &cand.return_type {
                    env.insert(
                        "__mutsu_return_type".to_string(),
                        Value::str(return_type.clone()),
                    );
                }
                let sub = Value::make_sub_for_routine(
                    cand.package,
                    cand.name,
                    cand.params.clone(),
                    cand.param_defs.clone(),
                    cand.body.clone(),
                    cand.is_rw,
                    env,
                    cand.compiled_fn().cloned(),
                );
                // The candidate is its declaration's routine: its `.wrap`
                // chain (one `&name.candidates[i].wrap` made) lives on the
                // declaration's cell (ADR-20889 W1, #21058).
                self.with_captured_fixtures(Self::with_routine_cell(sub, cand.routine_cell()))
            })
            .collect();
        let mut dispatcher_env = base_env;
        if let Some(kind) = candidates
            .first()
            .and_then(|cand| cand.declarator.callable_type())
        {
            dispatcher_env.insert("__mutsu_callable_type".to_string(), Value::str_from(kind));
        }
        dispatcher_env.insert(
            "__mutsu_multi_dispatch_candidates".to_string(),
            Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(candidate_subs)),
                crate::value::ArrayKind::List,
            ),
        );
        dispatcher_env.insert(
            "__mutsu_multi_dispatch_name".to_string(),
            Value::str(name.to_string()),
        );
        // The registry generation the candidates were gathered under: while
        // it is current, the by-name family is exactly this candidate set
        // (`fn_resolve_gen` names the functions map's content), so a call
        // through the value may take the by-name call path and its caches
        // (`Interpreter::family_dispatcher_is_current`).
        dispatcher_env.insert(
            "__mutsu_multi_dispatch_gen".to_string(),
            Value::int(self.caches.fn_resolve_gen as i64),
        );
        let mut dispatcher = Value::make_sub(
            candidates
                .first()
                .map(|cand| cand.package)
                .unwrap_or_else(|| Symbol::intern(&self.current_package())),
            crate::qualified::unqualified_part(Symbol::intern(name)),
            Vec::new(),
            Vec::new(),
            Vec::new(),
            false,
            dispatcher_env,
        );
        if let Some(cell) = family_cell
            && let ValueView::Sub(data) = dispatcher.view()
        {
            let mut next: crate::value::SubData = (**data).clone();
            // The dispatcher is the `proto`, whose core traits it answers.
            let proto = crate::qualified::qualified(data.package, data.name);
            if let Some(proto) = self.types.routines().proto_functions.get(&proto)
                && let Some(traits) = proto.routine_cell().declared_traits()
            {
                cell.adopt_declared_traits(traits);
            }
            next.routine_cell = cell;
            dispatcher = Value::sub_value(crate::gc::Gc::new(next));
        }
        // The dispatcher belongs to the compunit its candidates were declared
        // in. A `sub EXPORT` override built from it must not capture bareword
        // calls made from that same unit (JSON::Pretty's
        // `multi pretty-json(Cool:D)` calling the imported `to-json` it also
        // exports over): `callable_declared_in_unit_of` needs a `source_file`.
        let unit_file = candidates.first().and_then(|c| c.source_file.as_deref());
        self.with_captured_fixtures(crate::runtime::native_supply_methods::sub_with_source_file(
            dispatcher, unit_file,
        ))
    }

    /// `value` (a code object of the routine `package::name`, built here) with
    /// the identity the `&name` of the running code has.
    // Cost: O(d), d = the size of the `SubData`; one id lookup.
    pub(crate) fn with_code_object_id(&self, value: Value, package: Symbol, name: Symbol) -> Value {
        let ValueView::Sub(data) = value.view() else {
            return value;
        };
        let Some(id) = self.code_object_id(package, name) else {
            return value;
        };
        let mut next: crate::value::SubData = (**data).clone();
        next.id = id;
        next.is_rebuilt = false;
        Value::sub_value(crate::gc::Gc::new(next))
    }

    /// The id of the registration of `package::name` the running code sees as
    /// `&name`: the one its own scope or closure capture recorded, else as
    /// [`Self::registration_clone_id`].
    // Cost: O(t) probes, t = tiers of the env.
    fn code_object_id(&self, package: Symbol, name: Symbol) -> Option<u64> {
        let key = crate::runtime::runtime_var_meta::callable_id_key_for_syms(package, name);
        self.env()
            .get_sym_own_scope_first(key)
            .and_then(Value::as_int)
            .filter(|id| *id != 0)
            .map(|id| id as u64)
            .or_else(|| self.registration_clone_id(package.as_str(), name.as_str()))
    }

    /// `value`, a `Sub` built here from a declaration, as that declaration's
    /// routine: carrying the declaration's `RoutineCell`.
    // Cost: O(1) (one record clone).
    pub(crate) fn with_routine_cell(value: Value, cell: &crate::value::RoutineCell) -> Value {
        let ValueView::Sub(data) = value.view() else {
            return value;
        };
        let mut next: crate::value::SubData = (**data).clone();
        next.routine_cell = cell.clone();
        Value::sub_value(crate::gc::Gc::new(next))
    }

    /// `value` (a code object built here from a declaration) closes over the
    /// running frame's `self`, `?CLASS` and `?ROLE` (ADR-14843), as
    /// [`Self::sub_value_from_function_def`] does for a single routine: a
    /// `multi sub` declared in a method keeps the method's invocant when its
    /// `&name` outlives the call.
    // Cost: O(1) (one record clone); O(d) for a shared `SubData`, d = its size.
    fn with_captured_fixtures(&self, value: Value) -> Value {
        let ValueView::Sub(data) = value.view() else {
            return value;
        };
        if data.fixtures.is_some() {
            return value;
        }
        let fixtures = self.capture_fixtures();
        if fixtures.is_none() {
            return value;
        }
        let mut data = data.clone();
        drop(value);
        data.make_mut().fixtures = fixtures;
        Value::sub_value(data)
    }

    /// The registration clone id for a named routine `package::name`, i.e. the
    /// env marker `__mutsu_callable_id::package::name` that `RegisterSub`
    /// refreshes on every execution (see `Self::sub_state_scope_id`, which
    /// performs the identical lookup keyed off an already-built `SubData`).
    /// `None` when `name` is empty or no registration record is visible from
    /// the current env.
    ///
    /// `pub(crate)`: also used by `builtins_eval_misc::classify_eval_context_routine`
    /// (ADR-0037 Slice 4) to resolve the target id for a live `EVAL ...,
    /// context => $ctx` routine, from a `RoutineFrame`'s own `package`/`name`
    /// rather than a `SubData`.
    pub(crate) fn registration_clone_id(&self, package: &str, name: &str) -> Option<u64> {
        if name.is_empty() {
            return None;
        }
        // A qualified call (`R::a(...)`) names its frame by the spelled name;
        // the routine is registered under its short name in its package.
        if crate::qualified::is_qualified_str(name) {
            let short = crate::qualified::last_segment(Symbol::intern(name));
            let key = MetaNs::CallableId.key_pair_for_strs(package, short.as_str());
            return self.registration_callable_id(key).map(|i| i as u64);
        }
        let key = MetaNs::CallableId.key_pair_for_strs(package, name);
        self.registration_callable_id(key).map(|i| i as u64)
    }

    /// Build a first-class Sub which dispatches back to a named routine.
    ///
    /// A [`ValueView::Routine`] is a lightweight name handle, whereas the
    /// wrapper registry is keyed by a `Sub` identity.  Materialize this small
    /// forwarding Sub when a routine value needs `wrap`/`unwrap`: its direct
    /// execution re-enters normal named dispatch, and the existing wrapper
    /// machinery can therefore intercept both `&routine(...)` and ordinary
    /// named calls.  Native routines are the most common users, but this also
    /// covers a proto/token handle which has no concrete candidate body.
    pub(super) fn routine_dispatch_sub(
        &self,
        package: &str,
        value_name: &str,
        dispatch_name: &str,
        param_defs: Vec<ParamDef>,
    ) -> Value {
        let mut env = self.env.clone();
        env.insert(
            "__mutsu_routine_name".to_string(),
            Value::str(dispatch_name.to_string()),
        );
        if value_name != dispatch_name {
            // Term code references retain their introspection name while their
            // calls use the ordinary native function name (`now`/`time`).
            env.insert(
                "__mutsu_wrap_name".to_string(),
                Value::str(dispatch_name.to_string()),
            );
        }
        Value::make_sub(
            Symbol::intern(package),
            Symbol::intern(value_name),
            param_defs.iter().map(|pd| pd.name.clone()).collect::<Vec<_>>(),
            param_defs,
            Vec::new(),
            false,
            env,
        )
    }

    /// A code value for the routine `name` of the CORE setting
    /// (`&CORE::name`, `CORE::<&name>`): calling it runs the built-in routine
    /// and never a same-named routine the program or an import declared
    /// (`call_core_routine`).
    // Cost: O(e), e = the frame env the Sub captures.
    pub(crate) fn core_routine_sub(&self, name: &str) -> Value {
        let mut env = self.env.clone();
        env.insert(CORE_ROUTINE_KEY.to_string(), Value::str(name.to_string()));
        // A call carrier (`sub_is_call_carrier`): the body is empty, the call
        // goes through `call_sub_value`, which reads `CORE_ROUTINE_KEY` first.
        env.insert(
            "__mutsu_routine_name".to_string(),
            Value::str(name.to_string()),
        );
        Value::make_sub(
            crate::sym!("GLOBAL"),
            Symbol::intern(name),
            Vec::new(),
            Vec::new(),
            Vec::new(),
            false,
            env,
        )
    }

    /// Whether the program or an import declares a routine `name` the CORE
    /// routine of that name would be hidden by (a `sub abs`, a `multi
    /// infix:<eqv>`).
    // Cost: O(1) hashed probes.
    /// `&SETTING::name` in an `EVAL` and `&CALLER::SETTING::name` from a frame
    /// an `EVAL` compiled: under 6.c/6.d an `EVAL`'s setting is the lexical
    /// scope it runs in (rakudo compiles the snippet against that scope), so
    /// the routine is the one that scope sees, a lexical `sub` shadowing the
    /// core one.
    /// `None` for any other name, which resolves as usual.
    // Cost: O(d) for the memoized segments, d = segments of `name`; a hit costs
    // the plain lookup of `bare` (or the caller-pad walk for `CALLER::`).
    fn eval_setting_routine(&self, name: &str, bare: &str) -> Option<Value> {
        // From 6.e an EVAL's setting is the core setting again (rakudo 2026.11:
        // `EVAL('&SETTING::not(False)')` is True under `use v6.e.PREVIEW`).
        if crate::parser::current_language_version().starts_with("6.e") {
            return None;
        }
        let segments = crate::qualified::segments(crate::qualified::known_symbol(name));
        let (_, pseudo) = segments.split_last()?;
        let is_eval_unit = |unit| crate::runtime::eval_unit_parent(unit).is_some();
        match pseudo {
            [setting] if *setting == crate::sym!("SETTING") && is_eval_unit(self.current_unit) => {
                Some(self.resolve_code_var(bare))
            }
            [caller, setting]
                if *caller == crate::sym!("CALLER")
                    && *setting == crate::sym!("SETTING")
                    && is_eval_unit(self.caller_frame_unit()) =>
            {
                self.get_callers_var(&format!("&{bare}"), 1, true).ok()
            }
            _ => None,
        }
    }

    /// The routine a program bound into the setting's stash under `name`
    /// (`&CORE::name := &f` or `CORE::<&name> := &f`), kept in the package
    /// store under `&CORE::name`.
    // Cost: O(|name|), one memoized name build and one hashed `our` probe.
    pub(crate) fn core_stash_routine(&self, name: &str) -> Option<Value> {
        let key = crate::qualified::qualified_text("&CORE", name);
        self.get_our_var_sym(key)
            .map(|value| value.deref_container())
    }

    pub(crate) fn user_declares_routine(&self, name: &str) -> bool {
        self.has_proto(name)
            || self.has_multi_candidates_unindexed(name)
            || self.resolve_function(name).is_some()
            || self.env.get(&format!("&{name}")).is_some()
    }

    /// Build a first-class Sub for a native routine that has no registry
    /// FunctionDef. Native functions normally enter through name dispatch, but
    /// Raku exposes the same routines as code values (`&sleep`,
    /// `&term:<now>`, ...), including for `.wrap`/`.unwrap`.
    fn native_callable_sub(&self, value_name: &str, dispatch_name: &str) -> Value {
        // `&sleep` has Rakudo's signature, a term (`&now`) none.
        let param_defs =
            crate::builtins::rakudo_protos::core_param_defs(value_name).unwrap_or_default();
        self.routine_dispatch_sub("GLOBAL", value_name, dispatch_name, param_defs)
    }

    pub(crate) fn resolve_code_var(&self, name: &str) -> Value {
        self.resolve_code_var_scoped(name, CodeVarEnv::All)
    }

    /// [`Self::resolve_code_var`] for a `&name` whose by-name env `&name`
    /// entry is not this code's lexical: a caller's binding from another
    /// compunit (`Interpreter::imported_amp_over_inherited`). The `&name` env
    /// entry is skipped; every other tier resolves as usual.
    pub(crate) fn resolve_code_var_unshadowed(&self, name: &str) -> Value {
        self.resolve_code_var_scoped(name, CodeVarEnv::BlockSubs)
    }

    /// The code object of the `multi` family `name` that the running code's
    /// scopes declare. A plain sub of the name that an ended block left in the
    /// env is not asked.
    // Cost: as `resolve_code_var`.
    pub(crate) fn resolve_declared_family(&self, name: &str) -> Value {
        // An imported plain sub of the name is hidden by the family. (With a
        // `proto` the look-up below answers that one.)
        if !name.contains(':') && !self.has_proto(name) {
            let candidates = self.resolve_all_multi_candidates(name);
            if !candidates.is_empty() {
                // An imported family without a `proto` nearer than it has the
                // candidates of both.
                return self
                    .active_lexical_import_value(name)
                    .filter(|imported| {
                        matches!(imported.view(), ValueView::Sub(data)
                            if Self::captured_dispatch_candidates(&data).is_some())
                    })
                    .unwrap_or_else(|| self.sub_value_from_multi_candidates(name, candidates));
            }
        }
        self.resolve_code_var_scoped(name, CodeVarEnv::Nothing)
    }

    pub(super) fn resolve_code_var_scoped(&self, name: &str, env: CodeVarEnv) -> Value {
        let consult_env_amp = env == CodeVarEnv::All;
        // `&Alias::sub` where `Alias` is a constant naming a package.
        if let Some(real) = self.resolve_package_alias_prefix(name) {
            return self.resolve_code_var_scoped(&real, env);
        }
        // `&X::f` of a lexical package `X`: the routine under its storage name.
        if crate::qualified::is_qualified_str(name)
            && let Some(own) = self.lexical_routine_key(name)
        {
            let found = self.resolve_code_var_scoped(own.as_str(), env);
            if !found.is_nil() {
                return found;
            }
        }
        // `&OUR::f` is the one in the package the code is written in, where
        // that has one.
        if let Some(bare) = name.strip_prefix("OUR::")
            && let package = self.our_stash_package()
            && !crate::qualified::is_global_package(package)
        {
            let real = Self::qualify_stash_name(package.as_str(), bare);
            let found = self.resolve_code_var_scoped(&real, env);
            if !found.is_nil() {
                return found;
            }
        }
        // Handle package-qualified names: strip pseudo-package prefixes and
        // resolve the bare function name.
        let bare_name = Self::strip_pseudo_packages(name);
        let has_packages = bare_name != name;
        if has_packages && let Some(found) = self.eval_setting_routine(name, bare_name) {
            return found;
        }
        // GLOBAL::/OUR:: are package namespaces that do NOT contain CORE symbols,
        // unlike the lexical/core pseudo-packages (CORE, SETTING, MY, OUTER, ...).
        // A builtin name qualified through them is undefined (roast pseudo-6c:
        // `!defined(&GLOBAL::say)`), so suppress the builtin fast-paths below.
        let core_visible = !has_packages || !innermost_pseudo_is_package_only(name);
        // An operator is looked up under its bare categorical name: the scope was
        // already selected by the pseudo-package prefix, which is how
        // `&CALLER::LEXICAL::("infix:<+>")` reaches the built-in operator.
        let normalized_name =
            crate::runtime::accessors::normalize_categorical_operator_name(bare_name);
        // `postcircumfix:<...>` joins the list for the same reason the other
        // three are here: the term must denote the *operator*, which for a name
        // carrying user proto/multi candidates is the by-name routine reference
        // whose call path gives the CORE routine priority. Capturing the user's
        // own candidates instead is what made the standard delegation idiom
        // (`my constant &old-same = &postcircumfix:<[ ]>` above the module's own
        // candidates) recurse into itself forever -- ADR-0041 SS1.1.
        if core_visible
            && (normalized_name.starts_with("infix:<")
                || normalized_name.starts_with("prefix:<")
                || normalized_name.starts_with("postfix:<")
                || normalized_name.starts_with("postcircumfix:<")
                || matches!(
                    normalized_name.as_str(),
                    "circumfix:<[ ]>" | "circumfix:<{ }>" | "circumfix:<:{ }>"
                ))
            && normalized_name.ends_with('>')
        {
            // `&CORE::infix:<op>` names the core operator, whatever the program
            // declared under the same name.
            if matches!(leading_pseudo_packages(name).1, Some("CORE" | "SETTING"))
                && self.user_declares_routine(&normalized_name)
            {
                return self.core_routine_sub(&normalized_name);
            }
            // A concrete operator sub bound in env — a `my &infix:<op>` binding or
            // one installed by a custom `sub EXPORT` (`Map.new: '&infix:<op>' =>
            // &infix:<op>`) — must win over the by-name GLOBAL routine ref.
            let var_key = crate::symbol::amp_sym(Symbol::intern(&normalized_name));
            // (Through a parse-time `BEGIN`'s copy of a scope's one, a
            // Scalar cell.)
            if let Some(val) = self.env.get_sym(var_key).map(Value::deref_container) {
                // A closure holds the operators around it there. One that an
                // inner block of the closure declares is nearer.
                if let Some(own) = self.own_active_operator(&normalized_name) {
                    return own;
                }
                match val.view() {
                    ValueView::WeakSub(weak) => {
                        return match weak.upgrade() {
                            Some(strong) => Value::sub_value(strong),
                            None => Value::NIL,
                        };
                    }
                    ValueView::Sub(_) | ValueView::Instance { .. } | ValueView::Mixin(..) => {
                        return val.clone();
                    }
                    // A `my &infix:<op>` not assigned yet holds its type
                    // object (`Callable`), which is what the name reads
                    // then: a parse-time `BEGIN` reaches the scope's
                    // declaration before its initializer runs (#20166).
                    ValueView::Package(_) => return val.clone(),
                    _ => {}
                }
            }
            // A user operator sub with concrete multi candidates must become a
            // first-class dispatcher too. This is especially important for a
            // custom `sub EXPORT` returning `&infix:<op>`: the operator's
            // candidates are private to the exporting compilation unit, so a
            // lazy by-name Routine would lose them as soon as module loading
            // restores the caller's scope.
            if !normalized_name.starts_with("postcircumfix:<") {
                let multi_candidates = self.resolve_all_multi_candidates(&normalized_name);
                if !multi_candidates.is_empty() {
                    let dispatcher =
                        self.sub_value_from_multi_candidates(&normalized_name, multi_candidates);
                    // The user candidates of a built-in operator add to it: a
                    // call through the value none of them accepts is the
                    // operator's own, as a by-name call is (#17631). A `proto`
                    // of the program's own replaces the built-in instead.
                    return if crate::runtime::lexical_imports::extends_builtin_operator(
                        &normalized_name,
                    ) && !self.has_proto(&normalized_name)
                    {
                        Self::with_builtin_operator_fallback(dispatcher)
                    } else {
                        dispatcher
                    };
                }
            }
            // A user operator sub with a single concrete def must become a
            // first-class Sub that outlives its defining scope. The by-name GLOBAL
            // routine ref only resolves through `call_function`, which fails once
            // the defining scope (e.g. a custom `sub EXPORT`) is gone, and then
            // re-dispatches the operator by name forever (infinite recursion).
            // Proto/multi operators keep the routine ref so multi-dispatch runs.
            if let Some(def) = self.only_operator_def(&normalized_name) {
                return self.sub_value_from_function_def((*def).clone());
            }
            // An operator that nobody declared (`&infix:<nosuch>`) has no
            // value, as `&nosuch` has none.
            if crate::runtime::undeclared_routines::operators::needs_declaration(&normalized_name)
                && !self.user_declares_routine(&normalized_name)
            {
                return Value::NIL;
            }
            return Value::routine_parts(
                crate::sym!("GLOBAL"),
                Symbol::intern(&normalized_name),
                false,
            );
        }
        let lookup_name = bare_name.strip_prefix('*').unwrap_or(bare_name);
        if bare_name == "?ROUTINE" {
            return self.enclosing_routine_value();
        }
        // `&CORE::name` / `&SETTING::name` is the setting's routine, whatever the
        // program or an import declares under that name (#25065).
        if has_packages
            && core_visible
            && matches!(leading_pseudo_packages(name).1, Some("CORE" | "SETTING"))
        {
            if let Some(bound) = self.core_stash_routine(lookup_name) {
                return bound;
            }
            if self.user_declares_routine(lookup_name) {
                return if super::setting_routine_names::is_setting_routine(lookup_name) {
                    self.core_routine_sub(lookup_name)
                } else {
                    Value::NIL
                };
            }
        }
        if has_packages && core_visible && Self::is_builtin_function(lookup_name) {
            return Value::routine_parts(crate::sym!("GLOBAL"), Symbol::intern(lookup_name), false);
        }
        // For &-sigil private attribute access (e.g. &!m), the attribute
        // value is stored in env as "!m" (not "&!m"), so check directly.
        if bare_name.starts_with('!')
            && let Some(val) = self.env.get(bare_name)
        {
            return val.clone();
        }
        // `&OUR::f` / `&GLOBAL::f` name the package's own `our &f`, which
        // outlives the block that declared it; a lexical `&f` visible here is
        // another variable (#23620).
        if !core_visible && let Some(val) = self.package_code_variable(name, bare_name) {
            return val;
        }
        if (!core_visible || crate::qualified::is_qualified_str(bare_name))
            && let Some(code) = self.package_routine_behind_lexical(name, bare_name)
        {
            return code;
        }
        // A `sub f` or a `my &f` is no symbol of the package. (`GLOBAL::f` is a
        // registry key as well, by which internal callers ask for a routine.)
        if leading_pseudo_packages(name).1 == Some("OUR")
            && !crate::qualified::is_qualified_str(bare_name)
            && !self.package_has_code_symbol(name, bare_name)
        {
            return Value::NIL;
        }
        // Check if stored as a variable first (my &f = ...)
        let var_key = crate::symbol::amp_sym(Symbol::intern(bare_name));
        // A process-level `&*name` (`PROCESS::<&name> = ...`, possibly made in
        // a frame that has since returned, or on another thread) lives in the
        // process stash (ADR-11318, #9881).
        if bare_name.starts_with('*')
            && let Some(val) = self.process_dynamic_read(var_key.as_str())
        {
            return val.into_deref();
        }
        if consult_env_amp && let Some(val) = self.env.get_sym(var_key) {
            // An `&` lexical may be a shared cell (the unvouched-escaping
            // capture, ADR-0055 §7.3): read through it, never hand the cell to
            // a caller that expects a callable. Branch rather than calling
            // `deref_container` unconditionally — this is a hot resolution path
            // and the non-cell case must keep its single clone.
            let val = if val.is_container_ref() {
                val.deref_container()
            } else {
                val.clone()
            };
            // Upgrade WeakSub references (e.g., &?BLOCK) to strong Sub
            if let ValueView::WeakSub(weak) = val.view() {
                return match weak.upgrade() {
                    Some(strong) => Value::sub_value(strong),
                    None => Value::NIL,
                };
            }
            return val;
        }
        // A module's top-level `constant &Pkg::name` lives in the
        // package-symbol table, not the frame env (ADR-12529 phase 1).
        if crate::qualified::is_qualified_str(bare_name)
            && let Some(val) = self.toplevel_package_symbol(var_key.as_str())
        {
            return val;
        }
        // `&Pkg::name = ...` run by a routine or closure writes the package
        // stash entry, the `our` store, which outlives the frame that wrote
        // it (#20580); the stash read (`Pkg::<&name>`) already looks there.
        if consult_env_amp
            && crate::qualified::is_qualified_str(bare_name)
            && let Some(val) = self.package_code_stash_entry(bare_name)
        {
            return val;
        }
        // `return` is a control-flow keyword that also resolves as &return
        // so that it can be rebound (proxied return pattern).
        // `take` is the same kind of keyword-with-a-callable-form: `&take`,
        // `@a».&take` and `.map(&take)` apply the `call_function` "take" arm.
        // A routine the program declares under that name (`my proto sub
        // take(|) {*}` and its candidates) wins over the keyword's form, as
        // any declaration shadows a builtin (#20278).
        if (bare_name == "return" || bare_name == "take")
            && !self.has_proto(lookup_name)
            && self.resolve_function(lookup_name).is_none()
            && self.resolve_all_multi_candidates(lookup_name).is_empty()
        {
            return Value::routine_parts(crate::sym!("GLOBAL"), Symbol::intern(bare_name), false);
        }
        // A routine a block-scoped `use` bound lexically has no registry
        // alias: a by-name lookup in that block reads its binding (ADR-8751).
        // A `proto` family that the code declares itself hides them all.
        let declared = env == CodeVarEnv::Nothing && self.has_proto(lookup_name);
        if !has_packages
            && !declared
            && let Some(value) = self.active_lexical_import_value(lookup_name)
        {
            return value;
        }
        // Look up as a function reference (including multi subs).
        // When pseudo-packages are present (e.g. OUR::, GLOBAL::), also check
        // our_scoped_functions for subs defined in EVAL that don't leak into
        // the regular functions map.
        let def = self
            .resolve_function(lookup_name)
            .map(|a| (*a).clone())
            .or_else(|| {
                if has_packages {
                    let fq = crate::qualified::qualified(
                        self.current_package_sym(),
                        Symbol::intern(lookup_name),
                    );
                    self.our_scoped_routine(fq)
                        .map(|d| (*d).clone())
                        .or_else(|| {
                            let global_fq = format!("GLOBAL::{}", lookup_name);
                            self.our_scoped_routine(Symbol::intern(&global_fq))
                                .map(|d| (*d).clone())
                        })
                } else if crate::qualified::is_qualified_str(lookup_name) {
                    // `&::("P::f")` / `&P::f` of an `our sub` an `EVAL` unit
                    // (or another thread) declared: the unit's routine table
                    // is rolled back, the package stash keeps it.
                    self.our_scoped_routine(Symbol::intern(lookup_name))
                        .map(|d| (*d).clone())
                } else {
                    None
                }
            });
        // A routine lexical to a scope that has since exited (a class body's
        // `my method`) is still carried by the closure env under its reserved
        // key, for the routines (methods) that close over that scope; code
        // outside any routine does not see a block's `sub` after it ends.
        if def.is_none()
            && !has_packages
            && env != CodeVarEnv::Nothing
            && self.inside_routine()
            && let Some(sub_val) = self.env.get_block_sub_sym(Symbol::intern(&format!(
                "{}{lookup_name}",
                crate::env::BLOCK_LEXICAL_SUB_PREFIX
            )))
        {
            return sub_val.clone();
        }
        // A routine bound into the setting's stash (`&CORE::none := &f`,
        // `CORE::<&none> := &f`) is the routine every scope that does not
        // declare its own sees, as with rakudo's one shared CORE stash.
        if def.is_none()
            && !has_packages
            && Self::is_builtin_function(lookup_name)
            && !self.has_proto(lookup_name)
            && !self.has_multi_candidates_unindexed(lookup_name)
            && let Some(bound) = self.core_stash_routine(lookup_name)
        {
            return bound;
        }
        if def.is_none() && core_visible {
            match lookup_name {
                "sleep" | "sleep-timer" | "sleep-until" | "now" | "time" => {
                    return self.native_callable_sub(lookup_name, lookup_name);
                }
                "term:<now>" => {
                    return self.native_callable_sub("term:<now>", "now");
                }
                "term:<time>" => {
                    return self.native_callable_sub("term:<time>", "time");
                }
                _ => {}
            }
        }
        // Whether concrete multi-candidate bodies exist for this name,
        // regardless of whether it also has an explicit `proto sub`. This
        // must use the normal lexical package search, rather than checking
        // only the current and GLOBAL registry-key prefixes: an imported
        // multi lives in its defining package (for example `Test::skip`) but
        // is callable through its lexical short-name alias.  Otherwise
        // `.&skip` resolves its CodeVar to core `skip` before reaching the
        // imported Test multi.
        // A plain `sub` of a block that shadows the `proto` family of a scope
        // around it (#24149).
        let shadows_proto = def.as_ref().is_some_and(|def| {
            self.resolve_proto_function(lookup_name)
                .is_some_and(|proto| proto.decl_order < def.decl_order)
        });
        let has_multi_keys =
            def.is_none() && !self.resolve_all_multi_candidates(lookup_name).is_empty();
        if has_multi_keys {
            // Multi subs (with or without an explicit proto): create a Sub
            // that captures all candidate bodies BY VALUE now, so the
            // resulting callable keeps working even after the defining scope
            // exits or the registry entries it was found through change.
            //
            // This used to be restricted to a multi with no `proto sub` at
            // all (`!self.has_proto(lookup_name)`); a proto'd multi instead
            // captured a lazy `Value::routine_parts(current_package, name)`
            // reference that re-resolves the name at call time. That is
            // fine for an ordinarily-declared proto (its package registration
            // never goes away), but breaks for one reached only through an
            // import: `my (&plan) = do { use Test; &plan }`
            // (roast/S32-list/skip.t's selective import, done precisely so
            // the core `skip` routine stays visible under its own name).
            // `has_proto`/`bare_name_packages()` found "plan" via the
            // *importing* package's alias (`GLOBAL::plan`), so the lazy
            // reference captured that alias, not the routine. An import is
            // lexically scoped to its block, so `pop_import_scope` correctly
            // removes `GLOBAL::plan` once the block ends — after which the
            // dangling reference died with "Unknown function: plan" even
            // though `Test::plan` was still perfectly declared. Materializing
            // the candidates now (while the import is still active) instead
            // sidesteps that: nothing about calling the resulting Sub later
            // depends on the registry still holding the alias, matching
            // Raku's real semantics (a captured `&code` value stays bound to
            // the actual routine regardless of whether the short name used
            // to capture it is still lexically visible).
            let candidates = self.resolve_all_multi_candidates(lookup_name);
            // A lone exported-method bridge is a first-class Method, not a
            // synthetic Sub dispatcher.  It is stored under an arity key so
            // ordinary calls can dispatch it, but `&name` must preserve the
            // callable identity that Rakudo exposes to introspection.
            if candidates.len() == 1
                && candidates[0].declarator == crate::ast::RoutineDeclarator::Method
            {
                return self.sub_value_from_function_def((*candidates[0]).clone());
            }
            let derived_family = crate::runtime::wrap_tables::family_is_derived(&candidates);
            let dispatcher = self.sub_value_from_multi_candidates(lookup_name, candidates);
            // A `{*}`-only proto is kept for introspection too, so the value
            // answers the proto's signature after the declaring scope is gone
            // (a `my proto` returned from a sub, #20221).
            match self.resolve_proto_function(lookup_name) {
                Some(proto) => {
                    let dispatcher = self.with_declared_proto(dispatcher, &proto);
                    if derived_family {
                        dispatcher
                    } else {
                        Self::adopt_routine_proto_cell(dispatcher, &proto)
                    }
                }
                None => dispatcher,
            }
        } else if self.has_proto(lookup_name) && !shadows_proto
            || self.code_variable_token_defs(lookup_name).is_some()
            || self.has_proto_token(lookup_name)
        {
            // No concrete multi-candidate bodies exist to materialize (an
            // empty-sig proto with no candidates yet, or a grammar
            // token/rule) — fall back to the lazy by-name reference; there is
            // nothing to capture by value instead.
            let is_regex_ref =
                self.code_variable_token_defs(lookup_name).is_some() || self.has_proto_token(lookup_name);
            // A rule's package is the one that declares it; a method of a class
            // outside any package runs in `GLOBAL` (#24241).
            let package = is_regex_ref
                .then(|| self.code_variable_token_defs(lookup_name))
                .flatten()
                .and_then(|defs| {
                    defs.first()
                        .map(|def| crate::runtime::lexical_tokens::rule_declaring_package(def))
                })
                .unwrap_or_else(|| self.current_package_sym());
            let name = Symbol::intern(lookup_name);
            // A plain (non-proto/multi) token/rule name resolves to exactly
            // one declaration right now -- capture a direct pointer to its
            // regex value (carrying its own closure-captured lexicals,
            // #8662) so this `&NAME` reference keeps resolving to THIS
            // declaration even after a later one under the same short name
            // overwrites the name-keyed `token_defs` entry -- e.g. a sibling
            // instance's own method call re-declaring `my token` under the
            // same name (#8680). A proto/multi token name has no single
            // candidate to capture (LTM must still pick among candidates at
            // match time), so it keeps the lazy by-name form.
            if is_regex_ref
                && !self.has_proto(lookup_name)
                && !self.has_proto_token(lookup_name)
                && let Some(regex_value) = self.extract_token_regex_value(lookup_name)
            {
                self.regex_with_declared_roles(Value::routine_token_capture(
                    package,
                    name,
                    std::sync::Arc::new(regex_value),
                ))
            } else if !is_regex_ref && let Some(proto) = self.resolve_proto_function(lookup_name) {
                // A routine proto with no candidates yet (`my proto f(Int)
                // {*}` as a value, CompUnit::Util's `push-unit-multi`) is a
                // dispatcher of its own: it outlives its declaring scope, takes
                // `add_dispatchee`, and answers the proto's signature. A by-name
                // handle lost all three once the scope was gone.
                let dispatcher = self.sub_value_from_multi_candidates(lookup_name, Vec::new());
                self.with_declared_proto(dispatcher, &proto)
            } else {
                Value::routine_parts(package, name, is_regex_ref)
            }
        } else if let Some(def) = def {
            self.sub_value_from_function_def(def)
        } else if core_visible
            && (Self::is_builtin_function(lookup_name)
                || Self::is_core_code_ref_function(lookup_name))
        {
            Value::routine_parts(crate::sym!("GLOBAL"), Symbol::intern(lookup_name), false)
        } else if core_visible && let Some(sub) = self.caches.compiled_setting_sub(lookup_name) {
            // A setting routine whose body is a method call (`&DEFINITE`,
            // `&WHAT`), once compiled: its `Sub` (ADR-20164).
            sub
        } else if core_visible
            && (crate::runtime::builtins::is_mop_macro_function(lookup_name)
                || crate::runtime::setting_subs::setting_sub_source(lookup_name).is_some())
        {
            // `&VAR`, and a setting routine (`&WHAT`, `&DEFINITE`) not yet
            // compiled: a by-name handle, whose call runs the compiled `Sub`
            // (`builtins.rs`, ADR-20164).
            Value::routine_parts(crate::sym!("GLOBAL"), Symbol::intern(lookup_name), false)
        } else if bare_name.starts_with('*') && is_dynamic_core_routine(lookup_name) {
            // Core routines reachable as dynamic code vars (`&*chdir`) that
            // are resolved at call time and not listed in
            // is_builtin_function. Any other `&*name` that nothing bound is
            // unbound (`so &*NOPE` is False, `&*NOPE // 1` takes the default).
            // Rakudo's process-level `&*EXIT` is the `exit` routine itself
            // (`&*EXIT.name` is `exit`), so `&*EXIT(1)` — zef's `MAIN` `CATCH`
            // — exits. A caller's own `my &*EXIT` was found in the env above.
            let routine = if lookup_name == "EXIT" {
                "exit"
            } else {
                lookup_name
            };
            Value::routine_parts(crate::sym!("GLOBAL"), Symbol::intern(routine), false)
        } else {
            Value::NIL
        }
    }

    /// Strip pseudo-package prefixes (SETTING::, OUTER::, CALLER::, CORE::, etc.)
    /// from a qualified name and return the final bare function name.
    pub(crate) fn strip_pseudo_packages(name: &str) -> &str {
        &name[leading_pseudo_packages(name).0..]
    }
}

/// Compile a single method/submethod body to bytecode in place if it is not
/// already compiled. Shared by the bulk registration pass and the on-demand
/// compile in `run_resolved_method_compiled_or_treewalk`. An empty body is
/// compiled too (to a trivial body returning Nil/self) so that empty `BUILD`/
/// `TWEAK`/`method foo {}` stubs no longer fall through to the tree-walk
/// `forward_resolved_delegation` — leaving only delegation forwarders there.
///
/// Seeds the compiler's distribution context so `$?DISTRIBUTION` inside the
/// method body resolves to the owning module's distribution (rather than Nil).
/// The caller resolves the dist via `resolve_package_distribution` before
/// taking the `&mut` registry borrow.
pub(crate) fn compile_method_def_in_place_with_dist(
    def: &mut super::MethodDef,
    package_name: &str,
    distribution: Option<Value>,
) {
    // A delegation forwarder (`handles`) has a synthesized/empty body and must
    // keep its delegation routing — compiling its empty body would make paths
    // that check `compiled_code.is_some()` run the empty body (returning Nil)
    // instead of forwarding.
    if def.compiled_code.is_some() || def.delegation.is_some() {
        return;
    }
    crate::vm::vm_stats::record_method_body_runtime_compile();
    let mut compiler = crate::compiler::Compiler::new();
    let method_package = def
        .original_role
        .as_deref()
        .or(def.role_origin.as_deref())
        .unwrap_or(package_name);
    compiler.set_current_package(method_package.to_string());
    compiler.seed_lexical_import_chain(def.lexical_import_chain.iter().rev().copied().collect());
    if let Some((lexical_type_name, _)) = method_package.split_once('\u{0}') {
        compiler.seed_lexical_type_name(lexical_type_name);
    }
    compiler.current_distribution = distribution;
    // A method always carries an implicit `*%_` / `*@_` slurpy, so `%_` / `@_`
    // are valid lexicals throughout the body (including a nested signature-less
    // `do {}` block). Mark the method context so the do-block placeholder check
    // permits them.
    compiler.lexically_in_method = true;
    let mut method_params = vec![
        "self".to_string(),
        "__ANON_STATE#".to_string(),
        "?CLASS".to_string(),
        "?ROLE".to_string(),
    ];
    method_params.extend(def.params.iter().cloned());
    // A method added at run time (`^add_multi_method` with a closure) reads the
    // sigilless parameters (`\type`) of the routine that created it from its
    // captured env; a closure nested in its body has to capture them by name
    // rather than compile the bare reference as a bareword.
    if let Some(captured) = &def.capture_env() {
        let sigilless: Vec<String> = captured
            .iter()
            .filter_map(|(sym, _)| sym.with_str(|k| k.strip_prefix('\\').map(str::to_string)))
            .collect();
        compiler.seed_enclosing_sigilless(&sigilless);
    }
    let mut cc = compiler.compile_routine_closure_body(
        &method_params,
        &def.param_defs,
        &def.body,
        // The rw tail is the container the routine hands back, and that is
        // declared by `is rw` OR `is raw` (ADR-0067 slice 2) — mirroring
        // the main-pass `compile_method_body` call and the `sub` path.
        def.is_rw || def.is_raw,
    );
    cc.compute_may_capture_outer_vars();
    cc.compute_needs_env_sync();
    def.compiled_code = Some(std::sync::Arc::new(cc));
    // Carry forward any CompiledFunction produced while compiling the body
    // (e.g. a `sub` declared inside the method) so dispatch can resolve its
    // routine key at call time instead of seeing an empty functions table.
    if !compiler.compiled_functions_ref().is_empty() {
        def.compiled_fns = Some(std::sync::Arc::new(compiler.take_compiled_functions()));
    }
}

fn compile_methods_for_map(
    methods: &mut super::declared_map::DeclaredMap<Vec<super::MethodDef>>,
    package_name: &str,
    distribution: Option<Value>,
) {
    for overloads in methods.values_mut() {
        for def in overloads.iter_mut() {
            compile_method_def_in_place_with_dist(def, package_name, distribution.clone());
        }
    }
}

/// Mark `dispatcher` as the whole family a block-scoped `use` bound
/// ([`crate::symbol::wk::multi_dispatch_lexical_family`]): `.candidates`
/// then lists its captured candidates only (#19950).
// Cost: O(e), e = entries of the dispatcher's env (one copy).
pub(crate) fn with_lexical_family_marker(dispatcher: Value) -> Value {
    let ValueView::Sub(data) = dispatcher.view() else {
        return dispatcher;
    };
    let mut next: crate::value::SubData = (**data).clone();
    next.env.insert_sym(
        crate::symbol::wk::multi_dispatch_lexical_family(),
        Value::TRUE,
    );
    Value::sub_value(crate::gc::Gc::new(next))
}

/// `dispatcher` marked as the family of a user `proto sub infix:<op>`,
/// which shadows the built-in operator (`multi_dispatch_proto_shadows_core`).
// Cost: O(e), e = the dispatcher's captured env.
pub(crate) fn with_proto_shadowing_core(dispatcher: Value) -> Value {
    let ValueView::Sub(data) = dispatcher.view() else {
        return dispatcher;
    };
    let mut next: crate::value::SubData = (**data).clone();
    next.env.insert_sym(
        crate::symbol::wk::multi_dispatch_proto_shadows_core(),
        Value::TRUE,
    );
    Value::sub_value(crate::gc::Gc::new(next))
}

/// The core routines Rakudo binds in the PROCESS stash as `&*name`.
// Cost: O(1), a fixed-size name table.
fn is_dynamic_core_routine(name: &str) -> bool {
    matches!(
        name,
        "chdir" | "ARGS-TO-CAPTURE" | "GENERATE-USAGE" | "EXIT"
    )
}

impl Interpreter {
    /// The `our sub` that `&OUR::bare`, `&GLOBAL::bare` or `&P::bare`
    /// (`name`, spelled in full) means where a `my sub` of the name hides it
    /// (`our_routine_behind_lexical`).
    // Cost: O(1) hash probes, plus the key's length.
    fn package_routine_behind_lexical(
        &self,
        name: &str,
        bare: &str,
    ) -> Option<Value> {
        let key = if crate::qualified::is_qualified_str(bare) {
            Symbol::intern(bare)
        } else if leading_pseudo_packages(name).1 == Some("OUR") {
            crate::qualified::qualified(self.current_package_sym(), Symbol::intern(bare))
        } else {
            let global = crate::symbol::wk::global_package();
            crate::qualified::qualified(global, Symbol::intern(bare))
        };
        if let Some(code) = self.our_code_behind_lexical(key) {
            return Some(code);
        }
        // A `my &bare` is no routine of the table.
        let amp = crate::symbol::amp_sym(Symbol::intern(bare));
        if crate::qualified::is_qualified_str(bare) || !self.env.contains_key_sym(amp) {
            return None;
        }
        let def = self.our_scoped_routine(key)?;
        Some(self.sub_value_from_function_def((*def).clone()))
    }

    /// The code object of [`Self::our_routine_behind_lexical`]: the one its
    /// declaration made, if it has run.
    // Cost: O(1) hash probes; O(e), e = the captured env, before that.
    pub(crate) fn our_code_behind_lexical(&self, key: Symbol) -> Option<Value> {
        let def = self.our_routine_behind_lexical(key)?;
        let kept = self.get_our_var(&Self::our_code_variable_name(key));
        let kept = kept.map(|code| code.deref_container());
        kept.filter(|code| matches!(code.view(), ValueView::Sub(..)))
            .or_else(|| Some(self.sub_value_from_function_def((*def).clone())))
    }

    /// Whether `name` is written `GLOBAL::f` and names no symbol of GLOBAL,
    /// which a `sub f` or a `my &f` of the file is not.
    // Cost: as `package_has_code_symbol`, for such a name.
    pub(crate) fn global_lacks_code_symbol(&self, name: &str) -> bool {
        name.strip_prefix("GLOBAL::").is_some_and(|bare| {
            !crate::qualified::is_qualified_str(bare)
                && self.package_code_variable(name, bare).is_none()
                && !self.package_has_code_symbol(name, bare)
        })
    }

    /// Whether the package that `&OUR::bare` / `&GLOBAL::bare` (`name`,
    /// spelled in full) looks in has a routine or a constant of the name: an
    /// `our sub`, an `our proto` or a `constant &bare`.
    // Cost: O(1) hash probes, plus the key's length.
    fn package_has_code_symbol(&self, name: &str, bare: &str) -> bool {
        let package = if leading_pseudo_packages(name).1 == Some("OUR") {
            self.current_package_sym()
        } else {
            crate::symbol::wk::global_package()
        };
        let key = crate::qualified::qualified(package, Symbol::intern(bare));
        let amp = crate::symbol::amp_sym(Symbol::intern(bare));
        self.our_scoped_routine(key).is_some()
            || self.types.our_scoped_routines.contains(key.as_str())
            || self.package_code_stash_entry(key.as_str()).is_some()
            || crate::qualified::is_global_package(package)
                && self.toplevel_package_symbol(amp.as_str()).is_some()
    }

    /// The code object the package variable `&OUR::bare` / `&GLOBAL::bare`
    /// (`name`, spelled in full) holds, or `None` when no `our &bare` assigned
    /// one.
    // Cost: O(1) hash probes, plus the key's length.
    pub(crate) fn package_code_variable(&self, name: &str, bare: &str) -> Option<Value> {
        let package = self.current_package_sym();
        let value = if leading_pseudo_packages(name).1 == Some("OUR")
            && !crate::qualified::is_global_package(package)
        {
            let member = crate::qualified::qualified(package, Symbol::intern(bare));
            self.get_our_var(&format!("&{}", member.as_str()))?
        } else {
            self.get_our_var(&format!("&{bare}"))?
        };
        let value = value.deref_container();
        matches!(value.view(), ValueView::Sub(..)).then_some(value)
    }
}

/// True when the innermost (last) stripped pseudo-package prefix is a
/// package namespace (GLOBAL/OUR) rather than a lexical/core scope. Such
/// namespaces do not contain CORE symbols, so a builtin name qualified
/// through them is undefined (roast pseudo-6c: `!defined(&GLOBAL::say)`).
/// `GLOBAL::CORE::not` still sees CORE because CORE is the innermost prefix.
fn innermost_pseudo_is_package_only(name: &str) -> bool {
    matches!(leading_pseudo_packages(name).1, Some("GLOBAL" | "OUR"))
}

/// The run of pseudo-package qualifiers (`SETTING::`, `OUTER::`,
/// `CALLER::`, ...) `name` opens with: the byte length of that prefix,
/// `::` separators included, and the innermost pseudo-package in it. Only
/// a segment followed by `::` is a qualifier, so the last segment never is.
// Cost: O(s), s = `::` segments of `name` (the split is memoized per symbol).
fn leading_pseudo_packages(name: &str) -> (usize, Option<&'static str>) {
    const PSEUDO: [&str; 12] = [
        "SETTING", "CALLER", "CALLERS", "OUTER", "OUTERS", "CORE", "GLOBAL", "LEXICAL", "MY",
        "OUR", "DYNAMIC", "UNIT",
    ];
    // A name with no `:` is one segment: no leading pseudo-package.
    if !name.as_bytes().contains(&b':') {
        return (0, None);
    }
    let segments = crate::qualified::segments(crate::qualified::known_symbol(name));
    let mut len = 0;
    let mut last = None;
    for segment in &segments[..segments.len().saturating_sub(1)] {
        let segment = segment.as_str();
        if !PSEUDO.contains(&segment) {
            break;
        }
        len += segment.len() + 2;
        last = Some(segment);
    }
    (len, last)
}

impl Interpreter {
    /// The code object a routine or closure stored in a package stash with
    /// `&Pkg::name = ...` / `&GLOBAL::Pkg::name = ...` (the `our` store, which
    /// outlives the frame that wrote it, #20580). `qualified_name` is
    /// `Pkg::name`; both spellings name the one entry.
    // Cost: O(n), n = the name's length (two keyed `our` probes).
    pub(crate) fn package_code_stash_entry(&self, qualified_name: &str) -> Option<Value> {
        let global = crate::qualified::qualified_text("GLOBAL", qualified_name);
        [
            format!("&{qualified_name}"),
            format!("&{}", global.as_str()),
        ]
        .iter()
        .find_map(|key| self.get_our_var(key))
        .map(|value| value.deref_container())
        .filter(crate::runtime::types::value_is_defined)
    }
}

impl crate::runtime::type_state::TypeState {
    /// Check all methods in a class for assignment to native-typed read-only
    /// parameters. Returns the first error found, or None.
    pub(crate) fn check_class_native_readonly_param_errors(
        &self,
        class_name: &str,
    ) -> Option<crate::value::RuntimeError> {
        // No user-code re-entry here (only the static compiler check runs), so a
        // let-bound guard is safe.
        let registry = self.registry();
        registry.classes.get(class_name)?;
        for method_name in registry.owner_method_names(class_name) {
            let Some(overloads) = registry.user_method_overloads(class_name, method_name.as_str())
            else {
                continue;
            };
            for def in &overloads {
                if let Some(err_val) =
                    crate::compiler::Compiler::check_native_readonly_param_assignment(
                        &def.param_defs,
                        &def.body,
                    )
                {
                    let msg = if let ValueView::Instance { attributes, .. } = err_val.view() {
                        attributes
                            .as_map()
                            .get("message")
                            .map(|v| v.to_string_value())
                            .unwrap_or_else(|| "Cannot assign to readonly variable".to_string())
                    } else {
                        "Cannot assign to readonly variable".to_string()
                    };
                    let mut err = crate::value::RuntimeError::new(msg);
                    err.exception = Some(Box::new(err_val));
                    return Some(err);
                }
            }
        }
        None
    }
}

#[cfg(test)]
#[path = "accessors_resolve_dispatcher_order_tests.rs"]
mod dispatcher_order_tests;
