//! The lean method frame (ADR-18244 stage D, ADR-15737 D1, #18267): a
//! planned method call whose method needs none of the frame's optional
//! machinery runs through this short frame instead of the general fast
//! binder (`call_compiled_method_fast_in_unit`).
//!
//! The general binder asks, on every call, about every feature a method
//! *might* use: a deprecation notice, `callframe`/`CALLER::`, `samewith`
//! and the deferral context, role composition bindings and a role's
//! `?ROLE`, the method's capture (`nqp::usecapture`), the implicit `*%_`, a
//! lexical capture of an `.^add_method` closure, `state` variables,
//! attribute `is default` registrations, a return type, a lexical routine or
//! class declared in the body, and every parameter shape (named, typed,
//! `is copy`, aggregates, sigilless, defaults). Each answer is a function of
//! the method, its compiled code and the registry -- not of the call -- so
//! [`lean_frame_eligible`] decides once, when the method-call plan is
//! installed (`vm_method_call_plan`), that none of them applies. The plan
//! table is cleared on every registry write, so the decision cannot outlive
//! a declaration, an `augment`, a wrap or a role composition.
//!
//! What is left per call is the frame itself: the light call frame, the
//! method's env overlay (until O1 retires it, ADR-17335), the readonly
//! scope, the parameters, the method-class and routine frames, the body
//! ([`Interpreter::run_compiled_method_body`], shared with the general
//! binder).
//!
//! The one per-call input the plan cannot fix is an argument's value: an
//! untyped parameter is implicitly `Any`, and a `Mu`-only argument must fail
//! that check with the general binder's error. [`Interpreter::lean_args_ok`]
//! checks it before anything is set up; a refusal hands the call to the
//! general binder untouched.

use super::vm_call_light_raw::light_raw_param_ok;
use super::vm_method_capture_param::capture_signature_light;
use super::vm_method_container_params::method_named_container_param_ok as raw_named_param_ok;
pub(crate) use super::vm_method_lean_shapes::lean_attributive_named_ok;
use super::vm_method_lean_shapes::{lean_param_ok_where, lean_plain_named_ok};
pub(super) use super::vm_method_lean_shapes::{lean_type_ok, plain_class_name};
use super::vm_method_user_named::LeanArgTypes;
use super::*;
use crate::opcode::frame_needs::FrameNeeds;
use crate::vm::vm_method_frame_plan::LocalInit;

/// Whether `def` (compiled as `cc`, declared by `owner`, called on
/// `receiver`) can run in the lean frame. Reads the method, its code and the
/// registry only; the caller has already established that the method-call
/// plan replays this call on the fast binder with `can_skip_merge`.
// Cost: O(p + l), p = parameters, l = local slots.
pub(super) fn lean_frame_eligible(
    interp: &Interpreter,
    def: &crate::runtime::MethodDef,
    cc: &CompiledCode,
    owner: Symbol,
    receiver: Symbol,
    can_skip_merge: bool,
    guarded: bool,
) -> bool {
    lean_frame_eligible_with(
        interp,
        def,
        cc,
        owner,
        receiver,
        can_skip_merge,
        if guarded {
            LeanShapes::GuardedMethod
        } else {
            LeanShapes::Method
        },
    )
}

/// Whether a lean frame may install `def`'s capture: a declared method's
/// capture of its declaring scope, not one a class-how `add_method` gave a
/// closure (marker `2`), whose binding rules the full binder keeps.
// Cost: O(1).
fn lean_capture_ok(def: &crate::runtime::MethodDef) -> bool {
    def.capture_env().is_some_and(|env| {
        env.get_sym(crate::symbol::well_known::declared_method_capture())
            .is_none_or(|marker| marker.as_int() != Some(2))
    })
}

/// Which parameter and body shapes [`lean_frame_eligible_with`] admits.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum LeanShapes {
    /// A planned method call (`vm_method_call_plan`): positional and plain
    /// named parameters. Its body may create closures, for the reason
    /// [`Self::PhaseStep`] gives (#18267).
    Method,
    /// [`Self::Method`] for a guarded plan (`vm_method_call_plan_where`),
    /// whose guard decides the parameters' `where` clauses.
    GuardedMethod,
    /// [`Self::Method`] with a `*@x` too, which the lean frame binds once the
    /// call's arguments are packed for it (`MethodCallPlan::lean_but_slurpy`,
    /// `pack_method_slurpy`).
    SlurpyMethod,
    /// [`Self::Method`] with parameters whose omitted value is computed too,
    /// by the default prologue the frame runs before the body
    /// (`vm_method_default_prologue`, `MethodCallPlan::lean_but_defaults`),
    /// or with a `where` clause it runs there (`vm_method_where_prologue`),
    /// and with a plain `*%h`, a `$x is raw`, a `:$x is raw` or a trailing `|c`, whose
    /// arguments the plan's replay checked and promoted
    /// (`method_call_plan_admits`).
    DefaultedMethod,
    /// A construction phase step (`BUILD`/`TWEAK`, `ctor_phase_plan`): also
    /// optional, untyped, default-less attributive named parameters
    /// (`:$!x`, `:@!x`, `:%!x`), bound by the fast binders' shared named arm
    /// (`bind_named_param_fast`). Like every lean shape, a body that creates
    /// closures is admitted. A closure
    /// captures the frame's env as it stands when it is built
    /// (`capture_closure_env`), so the frame's exit dropping or carrying its
    /// overlay does not reach it; the one thing the general binder does for
    /// such a body that a lean frame did not is root the frame's callable id
    /// (`set_callable_id`, which `$_`/`$!` resolution for the closure's calls
    /// reads), and the lean frame does that too for a body with closures.
    PhaseStep,
}

/// The body features no lean method frame provides.
const LEAN_REFUSES: FrameNeeds = FrameNeeds::NONE
    .with(FrameNeeds::CALLER_FRAME)
    .with(FrameNeeds::CALL_CAPTURE)
    .with(FrameNeeds::NAMED_SLURPY_READ)
    .with(FrameNeeds::STATE)
    .with(FrameNeeds::CLASS_DECL)
    .with(FrameNeeds::INNER_ROUTINE);

/// What a default or a `where` clause the frame runs may not use either.
pub(super) const LEAN_CHUNK_REFUSES: FrameNeeds = LEAN_REFUSES.with(FrameNeeds::DISPATCHER);

impl LeanShapes {
    /// The body features the frame does not provide for these shapes. A body
    /// that redispatches (`callsame`) runs only as [`Self::DefaultedMethod`],
    /// whose plans no kernel, slot frame or compiled body takes: their calls
    /// always come with the deferral frame such a body reads.
    // Cost: O(1).
    fn refuses(self) -> FrameNeeds {
        if self == LeanShapes::DefaultedMethod {
            LEAN_REFUSES
        } else {
            LEAN_REFUSES.with(FrameNeeds::DISPATCHER)
        }
    }
}

/// [`lean_frame_eligible`] for the given shapes.
// Cost: O(p + l), p = parameters, l = local slots.
pub(crate) fn lean_frame_eligible_with(
    interp: &Interpreter,
    def: &crate::runtime::MethodDef,
    cc: &CompiledCode,
    owner: Symbol,
    receiver: Symbol,
    can_skip_merge: bool,
    shapes: LeanShapes,
) -> bool {
    let owner_name = owner.as_str();
    can_skip_merge
        && def.deprecated_message.is_none()
        && !cc.frame_needs().any_of(shapes.refuses())
        // A body that redispatches names the winner's `is rw` / `is raw`
        // parameters as the next candidate's sources, which the general
        // binder arranges.
        && (!cc.uses_dispatcher || def.rw_scalar_positionals().is_empty())
        // A capture of the declaring scope (a class declared in a script's
        // mainline or a routine) is installed into the frame env as the fast
        // binder does (`install_method_capture_fast`). A class-how added
        // method's capture (marker `2`) and a phase step keep the full binder.
        && (!def.has_capture() || (shapes != LeanShapes::PhaseStep && lean_capture_ok(def)))
        // A literal definite return (`--> Nil`) names a value, so its
        // finalize reads no capture or owner scope (#18267). Nor does a
        // builtin value type nothing in the owner's scope renames (`--> Str`):
        // its check is `type_matches_value` on the type's own name, as for a
        // lean parameter; a builtin aggregate or code type (`--> Map:D`)
        // likewise (`lean_return_type_ok`). Nor does a user class nothing renames
        // (`--> Node`), admitted as a lean parameter's type is: the finalize
        // passes an instance of exactly that class and hands anything else
        // to the full return check (`lean_user_class_return`).
        && def.return_type.as_deref().is_none_or(|spec| {
            matches!(spec, "Nil" | "True" | "False" | "Empty")
                || ((super::vm_method_lean_shapes::lean_return_type_ok(spec)
                    || super::vm_method_lean_return::lean_user_class_return(interp, spec))
                    && interp.resolve_method_type_name(owner_name, spec) == spec)
        })
        // A method composed from a role (`original_role` / `role_origin`, a
        // mixin's included) is admitted: the one role fact its frame needs
        // is the composing role, `?ROLE`, which the frame seeds from
        // `LeanMethodCall::role_context` (#21833). A role's own method and one
        // that can see a composition binding (`::?CLASS` of a mixin, a
        // parametric role's type parameters) keep the full binder.
        && !interp.types.is_role(owner_name)
        && (!interp.types.method_has_role_bindings(def, owner_name, receiver.as_str())
            || (shapes != LeanShapes::PhaseStep
                && interp.method_sees_no_role_binding(def, cc, owner_name, receiver.as_str()))
            // A body that names one (`T`) runs with them installed; a
            // signature that does has its types answered through them, which
            // no plan does.
            || (shapes == LeanShapes::DefaultedMethod
                && interp.signature_sees_no_role_binding(def, owner_name, receiver.as_str())))
        // A planned call registers attribute defaults on entry
        // (`vm_method_attr_defaults`); a phase step's entry does not.
        && (shapes != LeanShapes::PhaseStep
            || interp.types.attr_default_classes(owner_name, receiver.as_str()) == (false, false))
        && def.param_defs.iter().enumerate().all(|(idx, pd)| {
            let named_ok = matches!(
                shapes,
                LeanShapes::Method | LeanShapes::SlurpyMethod | LeanShapes::DefaultedMethod
            );
            let deferred =
                shapes == LeanShapes::DefaultedMethod && lean_default_deferred(def, idx, pd);
            // The frame runs such a clause ahead of the body.
            let where_deferred = shapes == LeanShapes::DefaultedMethod
                && super::vm_method_where_prologue::lean_where_deferred(def, idx, pd);
            (lean_param_ok_where(
                pd,
                shapes == LeanShapes::GuardedMethod || where_deferred,
                shapes != LeanShapes::PhaseStep,
                deferred,
            )
                || (shapes == LeanShapes::PhaseStep && lean_attributive_named_ok(def, idx, pd))
                || (named_ok && lean_plain_named_ok(def, idx, pd, deferred))
                || (named_ok && crate::opcode::FastParamCheck::is_plain_code(pd))
                || (shapes == LeanShapes::DefaultedMethod
                    && (crate::vm::vm_method_named_slurpy::method_named_slurpy_light(pd)
                        || light_raw_param_ok(pd)
                        || (raw_named_param_ok(pd) && (pd.default.is_none() || deferred))
                        || (pd.is_plain_capture()
                            && capture_signature_light(&def.param_defs))))
                || (shapes == LeanShapes::SlurpyMethod
                    && crate::vm::vm_method_array_slurpy::method_array_slurpy_light(pd)))
                // A user type the method's own type cache resolves and
                // answers for, per call (`method_user_named_ok`).
                && ((named_ok && def.user_typed(idx) && cc.param_types_capture_free)
                    || pd.type_constraint.as_deref().is_none_or(|tc| {
                    // A builtin type, or a user class (not a role, subset or
                    // enum, whose checks read more than the instance's class),
                    // that nothing in scope renames, with or without `:D`. A
                    // method call also takes a subset that is one integer
                    // comparison (`UInt`): `lean_args_ok` answers it for a
                    // plain `Int` argument on every call
                    // (`MethodCallPlan::per_call_args`).
                    let class = tc.strip_suffix(":D").unwrap_or(tc);
                    // An array of a type the program declares is known by the
                    // type's registered name.
                    if crate::param_code::ParamCode::written_type(&pd.code).is_some()
                        && crate::opcode::FastParamCheck::typed_aggregate(pd).is_some()
                    {
                        return true;
                    }
                    matches!(
                        interp.resolved_param_constraint_cow(pd, tc),
                        std::borrow::Cow::Borrowed(_)
                    ) && (lean_type_ok(tc)
                        // Asked by the replay's admission of the argument.
                        || light_raw_param_ok(pd)
                        || raw_named_param_ok(pd)
                        // The element type of an `int @x`, compared with the
                        // argument's own per call.
                        || crate::opcode::FastParamCheck::typed_aggregate(pd).is_some()
                        // A coercion an argument of the target type passes
                        // unchanged, asked per call (`lean_args_ok`).
                        || (named_ok
                            && pd.default.is_none()
                            && super::vm_method_identity_coercion::is_identity_coercion_param(pd))
                        || interp.types.is_lean_nominal_class(class)
                        || (shapes != LeanShapes::PhaseStep
                            && interp.int_compare_subset(class).is_some()))
                }))
        })
}

/// Whether the lean frame's prologue may run the default of `pd`, parameter
/// `idx` of `def`: one the fast binder may defer
/// (`MethodDef::default_prologue`) that uses no more of the frame than a lean
/// body may.
// Cost: O(1) after the first call per method and default.
pub(super) fn lean_default_deferred(
    def: &crate::runtime::MethodDef,
    idx: usize,
    pd: &crate::ast::ParamDef,
) -> bool {
    use crate::param_code::ParamCode;
    pd.default.is_some()
        && def.default_prologue(idx)
        && pd
            .code
            .chunks()
            .and_then(|chunks| chunks.default_chunk.as_ref())
            .is_none_or(|chunk| !chunk.code.frame_needs().any_of(LEAN_CHUNK_REFUSES))
}

/// Whether a name a lean frame's env holds is the frame's own, kept out of
/// the runtime-name carry: a frame fixture, a parameter, a compiled local or
/// an env-only `my` or a dynamic one (class-body statics and attribute
/// twigil forms are tested by the caller, and so are the names of the role
/// bindings it installed). The lean frame admits no sub-signature, type
/// capture or sigilless parameter, the fast binder's other own names.
// Cost: O(p + l), p = parameters, l = locals and env-only declarations.
fn lean_frame_owns_name(s: &str, def: &crate::runtime::MethodDef, cc: &CompiledCode) -> bool {
    // The read-only mark of a `|c` is the frame's as the parameter is.
    let s = s.strip_prefix("__mutsu_sigilless_readonly::").unwrap_or(s);
    matches!(s, "self" | "__ANON_STATE#" | "?CLASS" | "?ROLE" | "_")
        || def.params.iter().any(|p| p == s)
        || def.param_storage_names().iter().any(|p| p == s)
        || s.starts_with(crate::runtime::enum_bare_names::ENUM_BARE_PREFIX)
        || cc.locals.iter().any(|l| !l.is_empty() && l == s)
        || cc.env_only_decls.iter().any(|n| n == s)
        || super::vm_method_dispatch::dynamic_decl_local(&cc.locals, s)
}

/// The resolved, planned call a lean frame runs.
pub(super) struct LeanMethodCall<'a> {
    /// The receiver's class (a metamethod's `state` is keyed by it).
    pub(super) receiver_class: Symbol,
    /// The class that declares the method.
    pub(super) owner_sym: Symbol,
    pub(super) method_sym: Symbol,
    pub(super) method_def: &'a crate::runtime::MethodDef,
    pub(super) cc: &'a CompiledCode,
    pub(super) compiled_fns: &'a CompiledFns,
    /// The plan's `method_body_package` answer (#18267 D1a), or `None` to ask.
    pub(super) body_package: Option<Option<Symbol>>,
    /// The role the body was written in (`?ROLE`): the composing role of a
    /// role-composed method, `None` for a class's own
    /// ([`super::vm_method_call_plan::MethodFrameFacts::role_context_of`]).
    pub(super) role_context: Option<Symbol>,
    /// The body neither calls nor writes the env by name, so the exit drops
    /// the overlay; otherwise it carries the frame's pending runtime-name
    /// writes out, as the fast binder's non-skip exit does.
    pub(super) can_skip_merge: bool,
    /// The body names a role composition binding (`T`): the frame installs
    /// them (`MethodCallPlan::installs_role_bindings`).
    pub(super) installs_role_bindings: bool,
    /// The body a slot frame runs (`MethodCallPlan::slot_body`); `None` runs
    /// `cc`. Only the ops run from it: frame plans and facts stay keyed on
    /// `cc`, the method's own code.
    pub(super) slot_body: Option<&'a CompiledCode>,
    /// The slot body declares a `my` (`MethodCallPlan::slot_overlay`).
    pub(super) slot_overlay: bool,
    /// No one has asked the parameters' `where` clauses: the frame runs those
    /// it may (`MethodDef::where_prologue`), and the plan has no others.
    pub(super) runs_wheres: bool,
    /// The slot body passes a parameter on (`MethodCallPlan::slot_marks_params`).
    pub(super) slot_marks_params: bool,
    /// The phase step's attributive-parameter slots
    /// (`vm_attr_param_slots`); `None` for a method call.
    pub(super) attr_slots: Option<&'a super::vm_attr_param_slots::AttrSlotHint>,
}

impl Interpreter {
    /// Whether every argument passes the type check of the positional
    /// parameter it binds -- an untyped one's implicit `Any`, a typed one's
    /// builtin type -- and is no `Proxy` (which a typed parameter fetches).
    /// The only per-call check a lean frame makes; a refusal sends the call
    /// to the general binder, which raises the error.
    // Cost: O(a), a = arguments.
    pub(super) fn lean_args_ok(
        &mut self,
        def: &crate::runtime::MethodDef,
        types: LeanArgTypes,
        args: &[Value],
    ) -> bool {
        // A plain named parameter (`lean_plain_named_ok`) is checked as the
        // fast binder's gate checks it: a supplied value against its
        // precomputed plan, an omitted one by its constant default.
        let named_ok = def.param_defs.iter().enumerate().all(|(idx, pd)| {
            if !pd.named {
                return true;
            }
            // A `:$x is raw`, given or not: `method_call_plan_admits` asked
            // (`method_container_args_light`).
            if raw_named_param_ok(pd) {
                return true;
            }
            if let Some(plan) = def.plain_named_fast(idx)
                && crate::vm::vm_named_param_keys::plain_named_admits(pd, plan, args) == Some(true)
            {
                return true;
            }
            if let LeanArgTypes::Method { owner, .. } = types
                && def.user_typed(idx)
            {
                return self.method_user_named_ok(def, owner, idx, args);
            }
            crate::value::attr_twigil_base(&pd.name).is_some()
                || crate::vm::vm_call_eligibility::named_param_fast_eligible(
                    pd,
                    args,
                    true,
                    def.named_fast(idx),
                )
                || (crate::vm::vm_named_param_keys::named_arg_value(pd, args).is_none()
                    && match super::vm_type_default_param::type_default_site(def, idx) {
                        Some(_) => self.omitted_type_default(def, idx).is_some(),
                        // Only a plan whose frame runs the prologue has one
                        // (`MethodCallPlan::lean_but_defaults`).
                        None => def.default_prologue(idx),
                    })
        });
        if !named_ok {
            return false;
        }
        let mut params = def.param_defs.iter().enumerate().filter(|(_, pd)| {
            !pd.is_invocant
                && !pd.named
                && (!pd.slurpy
                    || pd.is_plain_capture()
                    || crate::vm::vm_method_array_slurpy::method_array_slurpy_light(pd))
        });
        // The arguments left for a `|c`, classified and promoted by
        // `method_call_plan_admits`.
        let mut captured = false;
        args.iter().all(|a| {
            // A named argument binds a named parameter (an attributive one,
            // `LeanShapes::PhaseStep`) or the implicit `*%_`: only the
            // implicit `Any` check of its value is per call, as the gate's
            // `named_mu_only_arg`.
            if a.is_string_pair_value() {
                return match a.view() {
                    ValueView::Pair(_, v) => !v.is_proxy_value() && self.light_arg_is_any(v),
                    _ => false,
                };
            }
            if captured {
                return true;
            }
            let Some((idx, pd)) = params.next() else {
                return false;
            };
            if pd.is_plain_capture() {
                captured = true;
                return true;
            }
            // A `$x is raw`: `method_call_plan_admits` classified the argument,
            // checked its type and made a variable its shared cell.
            if light_raw_param_ok(pd) {
                return true;
            }
            if a.is_proxy_value() {
                return false;
            }
            // A `*@x`: the Array made for it (`pack_method_slurpy`).
            if pd.slurpy {
                return a.as_array().is_some();
            }
            if crate::opcode::FastParamCheck::shared_aggregate_sigil(pd).is_some() {
                return crate::vm::vm_light_aggregate_params::aggregate_arg_admitted_for(pd, a);
            }
            // A `&x` takes a code object; what else is `Callable`, and what
            // is not, the general binder tells.
            if crate::opcode::FastParamCheck::is_plain_code(pd)
                || crate::opcode::FastParamCheck::is_defaulted_code(pd)
            {
                return a.is_sub_value();
            }
            if crate::opcode::FastParamCheck::is_copied_array(pd) {
                return crate::vm::vm_light_aggregate_params::copied_array_arg_admitted(a);
            }
            match pd.type_constraint.as_deref() {
                None => self.light_arg_is_any(a),
                Some("Mu") => true,
                Some(tc) if lean_type_ok(tc) => self.type_matches_value(tc, a),
                Some(_) if super::vm_method_identity_coercion::is_identity_coercion_param(pd) => {
                    self.identity_coercion_admits(pd, a)
                }
                Some(tc)
                    if super::vm_method_lean_shapes::container_type(tc).is_some()
                        && let Some(container) = self.inline_param_admission(tc) =>
                {
                    container.admits(a)
                }
                // A user class (admitted by `lean_frame_eligible`): an instance
                // of exactly that class, or its type object (a nominal type
                // with no smiley accepts it, and binds it as it is), passes.
                // With `:D` only the instance does. A plain `Int` is no
                // instance: the constraint is then a subset of one integer
                // comparison, checked here, or a class it fails.
                // A subclass instance, an enum value, an object that does a
                // role: the method's type cache may know it. Anything else
                // goes to the general binder, which decides it in full.
                Some(tc) => {
                    let spelled = match types {
                        LeanArgTypes::Sub => true,
                        LeanArgTypes::Method { spelled, .. } => spelled,
                    };
                    let by_name = spelled
                        && match a.as_instance() {
                            Some(instance) => {
                                instance.class_name.as_str() == tc.strip_suffix(":D").unwrap_or(tc)
                            }
                            None => match a.view() {
                                ValueView::Package(p) => p.as_str() == tc,
                                ValueView::Int(_) => self.type_matches_value(tc, a),
                                _ => false,
                            },
                        };
                    by_name
                        || matches!(types, LeanArgTypes::Method { owner, .. }
                            if def.user_typed(idx)
                                && self.method_user_arg_ok(def, owner, idx, a))
                }
            }
        })
    }

    /// Run a planned call in the lean frame (see the module docs). The
    /// caller checked [`Self::lean_args_ok`].
    // Cost: O(p + l), p = parameters, l = local slots, plus the body.
    pub(super) fn call_compiled_method_lean(
        &mut self,
        call: &LeanMethodCall<'_>,
        args: Vec<Value>,
        base: Value,
        resume: Option<Box<super::vm_spec_run::SpecResume>>,
    ) -> Result<(Value, Option<AttrMap>), RuntimeError> {
        // As in `call_compiled_method`.
        let base = base.with_instance_itemized(false);
        let unit = self.io.unit_of_source_sym(call.cc.source_file);
        let saved_unit = std::mem::replace(&mut self.current_unit, unit);
        let result = self.call_compiled_method_lean_in_unit(call, args, base, resume);
        self.current_unit = saved_unit;
        result.map_err(|err| {
            self.binder_error_in_method(
                err,
                call.owner_sym,
                call.method_sym,
                call.method_def,
                call.cc,
            )
        })
    }

    fn call_compiled_method_lean_in_unit(
        &mut self,
        call: &LeanMethodCall<'_>,
        args: Vec<Value>,
        base: Value,
        resume: Option<Box<super::vm_spec_run::SpecResume>>,
    ) -> Result<(Value, Option<AttrMap>), RuntimeError> {
        // ADR-0100, as in the general binder.
        crate::guard_native_stack!(
            self,
            self.call_compiled_method_lean_in_unit(call, args, base, resume)
        );
        let &LeanMethodCall {
            receiver_class,
            owner_sym,
            method_sym,
            method_def,
            cc,
            compiled_fns,
            body_package,
            role_context,
            can_skip_merge,
            installs_role_bindings,
            // The lean frame runs the method's own code.
            slot_body: _,
            slot_overlay: _,
            slot_marks_params: _,
            attr_slots,
            runs_wheres,
        } = call;
        let owner_class: &str = owner_sym.as_str();
        let (role_attrs_cell, inner_attrs_cell) =
            crate::vm::vm_var_assign_computed_attr::method_attr_cells_for(
                &base,
                owner_class,
                false,
            );
        let attrs_cell = role_attrs_cell.or_else(|| inner_attrs_cell.clone());
        let fallback_attrs_cell = inner_attrs_cell.filter(|cell| {
            attrs_cell.as_ref().is_some_and(|primary| {
                crate::gc::Gc::as_ptr(primary) != crate::gc::Gc::as_ptr(cell)
            })
        });
        let _mark_context_guard = crate::vm::vm_call_state_guard::MarkContextGuard::new(self);

        self.push_light_call_frame();
        let end_phaser_mark_before = self.control.end_phaser_capture_mark();
        let saved_stack_depth = self.call_frames.last().unwrap().saved_stack_depth;
        self.lexicals.unmark_readonly_topic();
        let links_frame = cc.links_frame_to_unit();
        {
            let parent = self.env().clone();
            let mut scoped = crate::env::Env::scoped_child(parent);
            scoped.mark_owns_routine_state();
            self.set_env(scoped);
        }
        let method_callable_id = crate::value::next_instance_id();
        // A body with closures roots its callable id whether or not its exit
        // merges, as the general binder does (`skip_env_setup` there).
        if !can_skip_merge || !cc.closure_compiled_codes.is_empty() {
            // As the fast binder's non-skip arm: the rooted frame answers `$_`
            // and `$!` for the callees this body runs.
            self.env_mut().set_callable_id(method_callable_id as i64);
        }
        self.types.push_method_class_sym(owner_sym, Some(false));
        let body_package = match body_package {
            Some(package) => package,
            None => self.method_body_package(owner_class, owner_sym, method_def),
        };
        let saved_package: Option<Symbol> = body_package.map(|package| {
            let saved = self.current_package_sym();
            self.set_current_package_sym(package);
            saved
        });

        // Bind: the invocant, then each positional argument in order (every
        // parameter is a plain positional `$` scalar or a plain `@`/`%`
        // aggregate, `lean_param_ok_where`). The gate admitted only arities that
        // match.
        let mut param_values = super::vm_param_values::ParamValues::new();
        let param_syms = method_def.param_syms();
        let param_storage = method_def.param_storage_names();
        // The positional arguments move into their parameters (the vector
        // is this frame's own); a moved-out position holds `Nil`, which the
        // named-parameter lookups below skip as they skip every non-pair.
        let mut args = args;
        let mut next_arg = 0usize;
        let mut light_aggregate_binds: Vec<(usize, Option<String>)> = Vec::new();
        let mut own_constraint_binds: Vec<usize> = Vec::new();
        // `$x is raw` and `:$x is raw` parameters bound to a value, not a container.
        let mut raw_readonly_params: Vec<Symbol> = Vec::new();
        // Omitted parameters whose default the prologue runs
        // (`LeanShapes::DefaultedMethod`).
        let mut deferred_defaults: Vec<super::vm_method_default_prologue::DeferredDefault> =
            Vec::new();
        for (idx, param_name) in param_storage.iter().enumerate() {
            let pd = method_def.param_defs.get(idx);
            if pd.is_some_and(|pd| pd.is_invocant) {
                let invocant = self
                    .dispatch
                    .take_implicit_self_invocant_arrival_sym(method_sym, pd)
                    .unwrap_or_else(|| base.clone());
                param_values.push_at(idx, (param_name.as_str(), param_syms[idx], invocant));
                continue;
            }
            // A `*@x` takes the Array made for it (`pack_method_slurpy`), the
            // next positional argument; the implicit `*%_` nothing.
            let array_slurpy =
                pd.is_some_and(crate::vm::vm_method_array_slurpy::method_array_slurpy_light);
            if let Some(pd) =
                pd.filter(|pd| crate::vm::vm_method_named_slurpy::method_named_slurpy_light(pd))
            {
                own_constraint_binds.push(param_values.len());
                let value = Self::method_named_slurpy_value(method_def, pd, &args);
                param_values.push_at(idx, (param_name.as_str(), param_syms[idx], value));
                continue;
            }
            // A `|c`: the arguments left (`vm_method_capture_param`).
            if pd.is_some_and(crate::ast::ParamDef::is_plain_capture) {
                let value = super::vm_method_capture_param::method_capture_value(&args, next_arg);
                self.mark_light_sigilless_param(param_syms[idx], false);
                param_values.push_at(idx, (param_name.as_str(), param_syms[idx], value));
                continue;
            }
            if !array_slurpy && pd.is_some_and(|pd| pd.slurpy) {
                continue;
            }
            // An attributive named parameter (`LeanShapes::PhaseStep`): the
            // fast binders' shared named arm writes the attribute and gives
            // the value the frame's local starts from.
            if let Some(pd) = pd.filter(|pd| pd.named) {
                let (val, outcome) = self.bind_named_param_fast(
                    owner_sym,
                    method_def,
                    idx,
                    pd,
                    &args,
                    attrs_cell
                        .as_ref()
                        .map(|cell| super::vm_named_param_bind::AttrTarget {
                            cell,
                            hint: attr_slots,
                        }),
                );
                let val = match outcome {
                    super::vm_named_param_bind::NamedParamBind::DeferredDefault => {
                        match super::vm_type_default_param::admitted_type_default(method_def, idx) {
                            Some(default) => default,
                            None => {
                                deferred_defaults.push(
                                    super::vm_method_default_prologue::DeferredDefault {
                                        param_idx: idx,
                                        sym: param_syms[idx],
                                    },
                                );
                                val
                            }
                        }
                    }
                    super::vm_named_param_bind::NamedParamBind::RawReadonly => {
                        raw_readonly_params.push(param_syms[idx]);
                        val
                    }
                    _ => val,
                };
                param_values.push_at(idx, (param_name.as_str(), param_syms[idx], val));
                continue;
            }
            // Positional parameters take the positional arguments in order;
            // a named argument binds by name.
            let next_positional = (next_arg..args.len()).find(|&i| !args[i].is_string_pair_value());
            if let Some(arg_idx) = next_positional {
                next_arg = arg_idx + 1;
                let val = std::mem::replace(&mut args[arg_idx], Value::NIL);
                let val = if pd.is_some_and(light_raw_param_ok) {
                    let val = crate::runtime::types::unwrap_varref_value(val);
                    if !val.is_container_ref() && !val.is_proxy_value() {
                        raw_readonly_params.push(param_syms[idx]);
                    }
                    val
                } else if pd.is_some_and(|pd| {
                    crate::opcode::FastParamCheck::shared_aggregate_sigil(pd).is_some()
                }) {
                    self.dispatch.light_aggregate_param_value(
                        val,
                        arg_idx,
                        param_values.len(),
                        &mut light_aggregate_binds,
                    )
                } else if array_slurpy {
                    // (Its constraint is registered as a copied array's is.)
                    own_constraint_binds.push(param_values.len());
                    val
                } else if pd.is_some_and(crate::opcode::FastParamCheck::is_copied_array) {
                    own_constraint_binds.push(param_values.len());
                    crate::vm::vm_light_aggregate_params::copied_array_value(val)
                } else {
                    self.itemize_method_param(method_def, idx, val)
                };
                param_values.push_at(idx, (param_name.as_str(), param_syms[idx], val));
            } else if let Some(pd) = pd {
                // Omitted, in a call whose plan holds no values for it
                // (`MethodCallPlan::lean_but_defaults`).
                let val = match CompiledFunction::const_fill_for_param(pd) {
                    Some(val) => val,
                    None => {
                        deferred_defaults.push(
                            super::vm_method_default_prologue::DeferredDefault {
                                param_idx: idx,
                                sym: param_syms[idx],
                            },
                        );
                        crate::runtime::types::missing_optional_param_value(pd)
                    }
                };
                param_values.push_at(idx, (param_name.as_str(), param_syms[idx], val));
            }
        }
        drop(args);
        let where_values = if runs_wheres {
            super::vm_method_where_prologue::where_values(method_def, &param_values)
        } else {
            Vec::new()
        };

        let class_val = Value::package(owner_sym);
        self.inject_method_body_statics(owner_sym, method_def);
        // The composition's bindings (`T => Int`), under the parameters.
        let role_binding_names = installs_role_bindings.then(|| {
            self.install_method_role_bindings(
                receiver_class.as_str(),
                owner_sym,
                method_sym.as_str(),
                method_def,
            )
        });
        self.insert_fast_param_values_by_name(
            &param_values,
            method_def,
            cc,
            cc.static_name_lookup
                || cc.needs_reflective_capture
                || !deferred_defaults.is_empty()
                || !where_values.is_empty(),
        );
        self.finish_light_aggregate_binds(&param_values, &light_aggregate_binds);
        for i in own_constraint_binds {
            let (name, sym, ref val) = param_values[i];
            let val = val.clone();
            self.bind_light_aggregate_constraint(name, sym, &val);
        }
        self.dispatch.discard_pending_call_arg_sources();
        // A role's type parameter is nearer than a captured name spelled alike.
        if self.install_method_capture_fast(cc, method_def) && installs_role_bindings {
            self.apply_method_role_bindings(method_def);
        }
        self.mark_fast_method_params_readonly(method_def);
        for sym in raw_readonly_params {
            self.lexicals
                .mark_readonly_sym_with(sym, crate::ast::ReadonlyKind::Immutable);
        }

        // Seed the slots from the frame plan, as the general binder does.
        let marked_frame = links_frame && self.env().is_frame_root();
        if marked_frame {
            self.link_method_frame_to_code_unit(cc);
        }
        self.locals.refill_slots(cc.locals.len());
        {
            let attrs_guard = attrs_cell.as_ref().map(|c| c.as_map());
            let fallback_attrs_guard = fallback_attrs_cell.as_ref().map(|c| c.as_map());
            let attr_get = |key: Symbol| -> Option<Value> {
                attrs_guard
                    .as_ref()
                    .and_then(|g| g.get(key).cloned())
                    .or_else(|| {
                        fallback_attrs_guard
                            .as_ref()
                            .and_then(|g| g.get(key).cloned())
                    })
            };
            let plan = method_def.frame_plan(owner_sym, cc);
            // A value bound at its parameter's own index: every value when
            // they are one per parameter, and those before a skipped slurpy
            // (a method's implicit `*%_`) otherwise.
            let at_own_index = |values: &super::vm_param_values::ParamValues<'_>, idx: usize| {
                idx < values.len() && param_syms.get(idx) == Some(&values[idx].1)
            };
            for (i, init) in plan.locals.iter().enumerate() {
                let init = match *init {
                    LocalInit::Param(idx) => {
                        let idx = idx as usize;
                        let tracked = param_values.position_of(idx);
                        let pos = match tracked {
                            Some(pos) => pos,
                            None => at_own_index(&param_values, idx).then_some(idx),
                        };
                        // The last slot of its parameter takes the bound
                        // value itself; nothing reads it after the seeding.
                        if let Some(pos) = pos
                            && plan.param_last[i]
                        {
                            self.locals[i] = param_values.take_value(pos);
                            continue;
                        }
                        let bound = if let Some(pos) = pos {
                            Some(&param_values[pos].2)
                        } else if tracked.is_some() {
                            None
                        } else {
                            // A named alias's inner local is found under
                            // its parameter's name (`MethodFramePlan::build`).
                            let name = cc.locals[i].as_str();
                            let storage = method_def.param_storage_names();
                            let param = storage.get(idx).map(String::as_str);
                            param_values
                                .iter()
                                .find(|(n, _, _)| *n == name)
                                .or_else(|| param_values.iter().find(|(n, _, _)| Some(*n) == param))
                                .map(|(_, _, val)| val)
                        };
                        match bound {
                            Some(val) => {
                                self.locals[i] = val.clone();
                                continue;
                            }
                            None => plan.unbound_param[i],
                        }
                    }
                    other => other,
                };
                self.locals[i] = match init {
                    LocalInit::Invocant => base.clone(),
                    LocalInit::Class => class_val.clone(),
                    LocalInit::Role => role_context.map_or(Value::NIL, Value::package),
                    LocalInit::Nil | LocalInit::Declared | LocalInit::Param(_) => Value::NIL,
                    LocalInit::Topic => Value::package(crate::symbol::wk::any()),
                    LocalInit::AttrPrivate { qualified, bare } => attr_get(qualified)
                        .or_else(|| attr_get(bare))
                        .unwrap_or(Value::NIL),
                    LocalInit::AttrPublic { bare } => attr_get(bare).unwrap_or(Value::NIL),
                    LocalInit::AttrAggregate { sigil_key, bare } => attr_get(sigil_key)
                        .or_else(|| attr_get(bare))
                        .unwrap_or(Value::NIL),
                    LocalInit::Outer => cc
                        .local_sym(i)
                        .and_then(|sym| self.env().get_sym(sym))
                        .cloned()
                        .unwrap_or(Value::NIL),
                };
            }
        }

        // A compiled body that stopped part-way (ADR-22739 D4) hands over
        // its `my` values and value stack; the body continues at its op. The
        // attribute slots above were seeded after the body's stores reached
        // the receiver.
        let start_ip = super::vm_spec_run::apply_spec_resume(self, cc, resume);

        // A method's `state` is keyed by its type; the body has none
        // (`lean_frame_eligible`), but a block nested in it may ask.
        let saved_state_scope = self.lexicals.state_scope_id.take();
        self.lexicals
            .scope_method_state_sym(method_sym, receiver_class, owner_sym);
        self.lexicals.reconcile_captured_readonly_ex(
            method_def.captured_readonly.as_ref(),
            cc,
            method_def.is_rw,
        );
        self.push_method_routine_with_location(
            owner_sym,
            method_def.lexical_package,
            method_sym,
            self.current_source_line(),
            self.executing_source_file_sym(),
            method_def.source_file_sym(),
            method_def.is_submethod,
            method_def.is_hidden_from_backtrace,
            method_callable_id,
            crate::runtime::routine_stack::FrameFixtures {
                invocant: Some(base.clone()),
                class: Some(class_val),
                role: role_context,
            },
            false,
        );

        let let_mark = self.control.let_saves_len();
        let saved_when_matched = self.topic_state.when_matched();
        let saved_lexical_fatal_mode =
            std::mem::replace(&mut self.module.lexical_fatal_mode, cc.method_fatal_pragma);
        let super::vm_method_body_run::MethodBodyOutcome {
            result,
            explicit_return,
            explicit_origin,
            fail_bypass,
        } = match if deferred_defaults.is_empty() && where_values.is_empty() {
            Ok(())
        } else {
            self.run_method_where_prologue(
                (method_def, owner_sym, cc),
                &deferred_defaults,
                &where_values,
            )
        } {
            Ok(()) => self.run_compiled_method_body(
                cc,
                compiled_fns,
                super::vm_method_body_run::MethodBodyFrame {
                    method_params: &method_def.param_defs,
                    method_code: cc,
                    owner_sym,
                    method_sym,
                    method_callable_id,
                    saved_stack_depth,
                    let_mark,
                    start_ip,
                },
            ),
            Err(error) => super::vm_method_body_run::MethodBodyOutcome {
                result: Err(error),
                explicit_return: None,
                explicit_origin: crate::value::ReturnOrigin::Routine,
                fail_bypass: false,
            },
        };
        if marked_frame {
            self.env_mut().unmark_outer_is_unit();
        }
        self.topic_state.set_when_matched(saved_when_matched);
        self.module.lexical_fatal_mode = saved_lexical_fatal_mode;

        let ret_val = if result.is_ok() && self.stack.len() > saved_stack_depth {
            self.stack.pop().unwrap_or(Value::NIL)
        } else {
            Value::NIL
        };
        if result.is_ok() && explicit_return.is_none() {
            self.resolve_frame_let_saves(let_mark, &ret_val);
        }
        self.stack.truncate(saved_stack_depth);
        self.lexicals.state_scope_id.set(saved_state_scope);

        let end_phaser_env = (self.control.end_phaser_capture_mark() > end_phaser_mark_before)
            .then(|| {
                self.sync_env_from_locals(cc);
                self.clone_env()
            });

        self.pop_routine();
        self.types.pop_method_class();
        if let Some(pkg) = saved_package {
            self.set_current_package_sym(pkg);
        }
        // Drop the overlay. A body that calls (`lean_frame_eligible`) carries
        // its pending runtime-name writes out first, exactly as the fast
        // binder's non-skip exit does: every other write reached the caller
        // through the variable's own cell (ADR-12529).
        self.dispatch.method_dispatch_pure = true;
        let frame = self.pop_call_frame();
        if can_skip_merge
            || self.coherence.pending_runtime_name_writes.is_empty()
            || self.env().ptr_eq(&frame.saved_env)
        {
            self.set_env(frame.saved_env);
        } else {
            let current_env = self.take_env();
            let class_body_static_names = self.lexicals.class_body_static_names.snapshot();
            let statics_owner = self
                .types
                .role_method_scope(owner_sym, method_def)
                .unwrap_or(owner_sym);
            let carried = self
                .coherence
                .carried_runtime_name_writes(&current_env, &|s: &str| {
                    lean_frame_owns_name(s, method_def, cc)
                        || role_binding_names.as_ref().is_some_and(|names| {
                            names.iter().any(|n| n == s)
                                || method_def
                                    .role_param_bindings
                                    .as_deref()
                                    .is_some_and(|own| own.iter().any(|(n, _)| n == s))
                        })
                        || class_body_static_names
                            .get(statics_owner.as_str())
                            .is_some_and(|names| names.contains(s))
                        || attrs_cell.as_ref().is_some_and(|c| {
                            super::vm_method_dispatch::attr_twigil_local(&c.as_map(), s)
                        })
                });
            drop(current_env);
            let mut merged = frame.saved_env;
            for (name, v) in carried {
                merged.insert(name, v);
            }
            self.set_env(merged);
        }

        if let Some(current) = end_phaser_env {
            let caller = self.clone_env();
            let dying: crate::runtime::NameSet = current
                .keys()
                .filter(|k| !caller.contains_key_sym(**k))
                .copied()
                .collect();
            self.control
                .update_end_phaser_envs(end_phaser_mark_before, &current, &dying);
        }

        let final_result = self.method_body_result(
            result,
            explicit_return,
            explicit_origin,
            ret_val,
            method_def,
            method_def.return_type.is_some(),
        );
        let final_result = if fail_bypass {
            final_result
        } else {
            self.finalize_planned_return(cc, method_def, owner_sym, final_result)
        };
        final_result.map(|v| {
            (
                crate::vm::vm_method_body_run::method_frame_result_sharing(&base, v),
                None,
            )
        })
    }
}

impl Interpreter {
    /// Check a planned (lean or slot) frame's result against the method's
    /// return spec, as the fast binder finalizes: an instance of exactly a
    /// user class spec passes on its class; a plain core type spec is
    /// checked by kind (`method_return_fast`); anything else, and a literal
    /// definite spec (its own effective spec), takes the general check.
    // Cost: O(1) for a user class or core type spec; the general check
    // otherwise.
    pub(super) fn finalize_planned_return(
        &mut self,
        cc: &CompiledCode,
        method_def: &crate::runtime::MethodDef,
        owner_sym: Symbol,
        final_result: Result<Value, RuntimeError>,
    ) -> Result<Value, RuntimeError> {
        let spec = method_def.return_type.as_deref();
        if let Some(spec) = spec
            && crate::vm::vm_method_lean_return::lean_return_passes_user_class(spec, &final_result)
        {
            return final_result;
        }
        let return_fast = method_def
            .return_type_sym()
            .and_then(|spec| self.method_return_fast(owner_sym, spec));
        let effective = spec.filter(|_| return_fast.is_none());
        // The caller's scope may name another type so (#23111).
        let written = effective
            .zip(cc.return_written_type.as_deref())
            .and_then(|(spec, written)| self.written_type_spelling(written, spec));
        let effective = written.as_deref().or(effective);
        self.finalize_method_result_fast(cc, final_result, spec, effective, return_fast)
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether `name` is a registered class that is not a role, subset or
    /// enum: a type a value passes exactly when its class is it or inherits
    /// it.
    // Cost: O(1), four registry probes.
    pub(crate) fn is_lean_nominal_class(&self, name: &str) -> bool {
        let registry = self.registry();
        registry.classes.contains_key(name)
            && !registry.roles.contains_key(name)
            && !registry.subsets.contains_key(name)
            && !registry.enum_types.contains_key(name)
    }
}

/// Whether the lean frame binds every parameter of `def` without the call's
/// argument sources: an aggregate reads its source
/// (`light_aggregate_param_value`); the invocant, a scalar, a named parameter
/// (`bind_named_param_fast`), the skipped `*%_` and a `*@x`, whose Array is
/// a fresh one (`bind_array_slurpy`), never do.
// Cost: O(p), p = parameters; once per plan.
pub(super) fn lean_reads_no_arg_sources(def: &crate::runtime::MethodDef) -> bool {
    def.param_defs
        .iter()
        .all(|pd| !(pd.name.starts_with('@') || pd.name.starts_with('%')) || pd.slurpy || pd.named)
}
