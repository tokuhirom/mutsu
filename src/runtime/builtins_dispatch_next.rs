use crate::value::{FunctionDefHostExt};
use crate::value::ItemValueExt;
use crate::compiled_lazy::RoutineBodySlot;
use super::*;
use crate::symbol::Symbol;

use super::instance_backing::InstanceBacking;
use super::methods_mixin_dispatch::MixinRoles;

/// Extract `(positional_arg_index, sigil-less_param_name)` for each scalar
/// `is rw`/`is raw` positional parameter of a multi candidate's signature.
/// Used by the nextsame/callsame+rw redispatch chain (§D capstone) to locate the
/// FIRST (winning, compiled) candidate's rw params: their CURRENT value is
/// forwarded to the next candidate, and the chain's final value is written back
/// into the first candidate's VM local slot so its exit flush propagates it
/// rather than clobbering it with its own pre-nextsame value.
pub(crate) fn rw_scalar_positional_params(
    param_defs: &[crate::ast::ParamDef],
) -> Vec<(usize, String)> {
    let mut out = Vec::new();
    let mut pos = 0usize;
    for pd in param_defs {
        if pd.is_invocant || pd.named {
            continue;
        }
        let is_scalar = pd.name != "_"
            && pd
                .name
                .as_bytes()
                .first()
                .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_');
        let is_rw = pd.traits.iter().any(|t| t == "rw" || t == "raw");
        if is_scalar && is_rw && !pd.slurpy && !pd.double_slurpy && !pd.onearg {
            out.push((pos, pd.name.clone()));
        }
        // Slurpy params consume the remaining positionals; positional indexing
        // past one is ambiguous, but rw scalars always precede a slurpy, so the
        // indices collected above stay correct.
        if !pd.slurpy && !pd.double_slurpy {
            pos += 1;
        }
    }
    out
}

/// ADR-0019 E9b-0: which of the three deferral stacks currently holds the
/// innermost live dispatch context, per `Interpreter::innermost_dispatch_stack`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum DispatchFrameKind {
    Wrap,
    Method,
    Multi,
}

impl Interpreter {

    /// The prefix counterpart of [`crate::runtime::builtins_dispatch_next::native_infix_next_candidate`]: the
    /// core `prefix:<op>` or `postfix:<op>` is the implicit final candidate
    /// after a user one.
    // Cost: O(1) plus the operator.
    pub(crate) fn native_prefix_next_candidate(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let [arg] = args else {
            return None;
        };
        if let Some(op) = name.strip_prefix("postfix:<") {
            let op = op.strip_suffix('>')?;
            return match crate::runtime::native_increment_dispatch::IncrementOp::from_routine_name(
                name,
            ) {
                Some(step) => Some(self.run_core_increment(step, arg)),
                None => self.core_postfix_op(op, arg),
            };
        }
        let op = name.strip_prefix("prefix:<")?.strip_suffix('>')?;
        self.core_prefix_op(op, arg)
    }

    /// The native behavior on a container subclass instance's backing storage
    /// as the next candidate, called with the advancing frame's current
    /// invocant, the entry's method name and the args. `None` when the receiver carries none of the
    /// three storages or the storage has no such method.
    // Cost: O(1) probes plus the storage method's own cost.
    fn native_storage_base_entry(
        &mut self,
        invocant: &Value,
        method_name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        self.native_array_storage_base(invocant, method_name, args)
            .or_else(|| self.native_hash_storage_base(invocant, method_name, args))
            .or_else(|| self.native_baggy_storage_base(invocant, method_name, args))
    }



    /// Die for a redispatch keyword written in the mainline of an `EVAL`: no
    /// routine of the unit is running, and the dispatcher of the code around
    /// the `EVAL` is out of its reach (#23054). `samewith` is not one of
    /// these; it re-calls the enclosing routine, `EVAL` or not.
    // Cost: O(1).
    fn refuse_eval_mainline_redispatch(&self, keyword: &str) -> Result<(), RuntimeError> {
        if self.dispatch.eval_dispatch_floor.is_some()
            && self.routine_stack.len() <= self.module.eval_unit_routine_depth
        {
            return Err(no_dispatcher_error(keyword));
        }
        Ok(())
    }

    /// Trim the candidate list so that the current call is the final candidate.
    /// After lastcall, callsame/nextsame from the same dispatch context return Nil.
    pub(super) fn builtin_lastcall(&mut self) -> Result<Value, RuntimeError> {
        // Clear remaining candidates of the innermost live dispatch frame
        // (ADR-0019 E9b-0: chosen by dispatch_token, not a fixed stack order).
        self.refuse_eval_mainline_redispatch("lastcall")?;
        self.materialize_pending_method_dispatch()?;
        match self.dispatch.innermost_dispatch_stack() {
            Some(DispatchFrameKind::Wrap) => {
                if let Some(frame) = self.dispatch.wrap_dispatch_stack.last_mut() {
                    frame.remaining.clear();
                }
                Ok(Value::TRUE)
            }
            Some(DispatchFrameKind::Method) => {
                if let Some(frame) = self.dispatch.method_dispatch_stack.last_mut() {
                    frame.remaining.clear();
                }
                Ok(Value::TRUE)
            }
            Some(DispatchFrameKind::Multi) => {
                if let Some(top) = self.dispatch.multi_dispatch_stack.last_mut() {
                    top.1.clear();
                    // Nor is the built-in of an operator asked.
                    top.0 = String::new();
                }
                Ok(Value::TRUE)
            }
            // A method that overrides nothing has no candidate to drop.
            None if !self.types.method_class_stack.is_empty()
                || self.in_empty_dispatcher() =>
            {
                Ok(Value::TRUE)
            }
            None => Err(no_dispatcher_error("lastcall")),
        }
    }

    /// Call next method/multi candidate with the original args; returns the result.
    pub(super) fn builtin_callsame(&mut self) -> Result<Value, RuntimeError> {
        self.dispatch_next_candidate("callsame", None, false)
    }

    /// Call next method/multi candidate with the original args; never returns (tail-call).
    pub(super) fn builtin_nextsame(&mut self) -> Result<Value, RuntimeError> {
        self.dispatch_next_candidate("nextsame", None, true)
    }

    /// Call next method/multi candidate with new args; returns the result.
    pub(super) fn builtin_callwith(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let args = self.containers_for_next_method(args)?;
        self.dispatch_next_candidate("callwith", Some(args), false)
    }

    /// Call next method/multi candidate with new args; never returns (tail-call).
    pub(super) fn builtin_nextwith(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let args = self.containers_for_next_method(args)?;
        self.dispatch_next_candidate("nextwith", Some(args), true)
    }


    /// The arguments of a `callwith`/`nextwith`, with the containers behind the
    /// named ones when a method it may reach takes them (`*%h` that writes an
    /// entry, `:$x is rw`). Runs while the frame that wrote the call is
    /// current.
    // Cost: O(a + c * p), a = arguments, c = methods left, p = their
    // parameters; O(a) without a named argument.
    fn containers_for_next_method(&mut self, args: &[Value]) -> Result<Vec<Value>, RuntimeError> {
        let mut args = args.to_vec();
        let reaches = |entry: &DeferralEntry| {
            matches!(entry, DeferralEntry::Candidate { def, .. }
                if crate::runtime::rw_arg_container::named_binds_container(&def.param_defs))
        };
        if !args.iter().any(|arg| arg.unwrap_varref().is_string_pair_value()) {
            return Ok(args);
        }
        self.materialize_pending_method_dispatch()?;
        if self.dispatch.innermost_dispatch_stack() == Some(DispatchFrameKind::Method)
            && self
                .dispatch
                .method_dispatch_stack
                .last()
                .is_some_and(|frame| frame.remaining.iter().any(reaches))
        {
            self.hand_on_containers(&mut args);
        }
        Ok(args)
    }

    /// The class whose dispatcher runs the current multi method, when that is a
    /// parent of the class of `invocant`: `samewith` starts that dispatcher
    /// again, not the one a subclass put before it.
    // Cost: O(m + c), m = MRO length, c = overloads of the name in the class.
    fn inherited_dispatcher_owner(&self, invocant: &Value, method: &str) -> Option<Symbol> {
        let owner = self.types.method_class_stack_top_sym()?;
        let class = crate::value::what_type_name(invocant);
        if owner.as_str() == class.as_str() || method.starts_with('!') {
            return None;
        }
        let inherited = self.types.class_mro(&class).contains(&owner);
        let declares_multi = self
            .types
            .registry()
            .get_method_overloads_with_role_fallback(owner.as_str(), method)
            .is_some_and(|defs| defs.iter().any(|def| def.is_multi));
        (inherited && declares_multi).then_some(owner)
    }

    /// The arguments of a `samewith` call with the variables among them tagged
    /// as such. The call site names them on the side, where the entry of an
    /// already resolved routine does not look, and a `\h` would get the value
    /// only. `None` when no argument is a `$` variable or a term.
    // Cost: O(a), a = arguments.
    fn samewith_variable_args(&mut self, args: &[Value]) -> Option<Vec<Value>> {
        let sources = self.dispatch.pending_call_arg_sources()?;
        let named = |i: usize, arg: &Value| {
            let source = sources.get(i)?.as_deref()?;
            (names_plain_variable(source) && !arg.is_varref() && !arg.is_any_pair_value())
                .then(|| crate::symbol::Symbol::intern(source))
        };
        let names: Vec<_> = args.iter().enumerate().map(|(i, a)| named(i, a)).collect();
        if names.iter().all(Option::is_none) {
            return None;
        }
        let tagged = args.iter().zip(names).map(|(arg, name)| match name {
            Some(name) => Value::varref(name, arg.clone(), None),
            None => arg.clone(),
        });
        Some(tagged.collect())
    }

    pub(super) fn builtin_samewith(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // Use the samewith context stack to find the enclosing multi sub/method.
        // A lazy `gather` body re-pushes the context it captured at creation for
        // the duration of its force (see `push_captured_samewith_context`), so
        // this stack is correct there too.
        if let Some(ctx) = self.dispatch.samewith_context_stack.last().cloned() {
            if let Some(owner) = ctx.proto_method_owner {
                let (invocant, rest) = args.split_first().ok_or_else(|| {
                    RuntimeError::new("Too few positionals passed; expected an invocant")
                })?;
                if !self.type_matches_value(owner.as_str(), invocant) {
                    return Err(self.typecheck_binding_parameter_failure(
                        "<anon>",
                        owner.as_str(),
                        invocant,
                    ));
                }
                let proto = self
                    .types.registry()
                    .method_entry_proto_sym(owner, crate::symbol::Symbol::intern(&ctx.name))
                    .ok_or_else(|| RuntimeError::new("samewith lost its proto method"))?;
                let invocant = invocant.deref_container();
                let receiver = self.dispatch_owner_name(&invocant);
                return self.run_proto_method(
                    invocant,
                    receiver,
                    owner.as_str(),
                    &ctx.name,
                    rest.to_vec(),
                    proto,
                );
            }
            if let Some(callable) = ctx.callable {
                return self.call_sub_value(callable, args.to_vec());
            }
            if let Some(inv) = ctx.invocant {
                // Method dispatch. A multi method re-dispatches on the same
                // invocant, but a lone `method` is re-called like a sub: the
                // invocant is the first argument (`samewith(self, $x)`).
                if let Some((first, rest)) = args.split_first()
                    && self.types.method_name_is_only_routine(&inv, &ctx.name)
                {
                    // The names the site gave count the invocant.
                    let sources = self.dispatch.take_pending_call_arg_sources();
                    // An attribute or a dynamic variable is handed on by value:
                    // the binder would alias a variable of that name instead,
                    // and a store would be lost.
                    let of_rest = sources.map(|names| {
                        let rest = names.into_iter().skip(1);
                        rest.map(|name| name.filter(|name| names_plain_variable(name)))
                            .collect()
                    });
                    self.dispatch.set_pending_call_arg_sources(of_rest);
                    let result =
                        self.call_method_with_values(first.clone(), &ctx.name, rest.to_vec());
                    self.dispatch.discard_pending_call_arg_sources();
                    return result;
                }
                if let Some(owner) = self.inherited_dispatcher_owner(&inv, &ctx.name) {
                    let qualified = crate::qualified::qualified_text(owner.as_str(), &ctx.name);
                    return self.call_method_with_values(inv, qualified.as_str(), args.to_vec());
                }
                return self.call_method_with_values(inv, &ctx.name, args.to_vec());
            } else {
                // Sub dispatch: re-call the function by name
                let tagged = self.samewith_variable_args(args);
                let args = tagged.as_deref().unwrap_or(args);
                // A routine of the program takes its Seqs unread, which the
                // front of the core routines' arms would read. An `only` sub
                // hides the core routine of its name.
                if !Self::is_builtin_routine_name(&ctx.name)
                    || self.has_declared_function(&ctx.name)
                        && !self.has_multi_candidates(&ctx.name)
                {
                    return self.call_function_fallback(&ctx.name, args);
                }
                return self.call_function(&ctx.name, args.to_vec());
            }
        }
        Err(RuntimeError::new(
            "Cannot use samewith outside of a routine",
        ))
    }




    /// When a user method on a subclass of a builtin metamodel class
    /// (Metamodel::ClassHOW / Metamodel::GrammarHOW) exhausts the user-defined
    /// MRO, provide the NATIVE metamodel implementation as the final
    /// `callsame` candidate. Native metamodel methods are not `MethodDef`
    /// candidates, so the regular MRO chain cannot reach them.
    fn native_metamodel_base(
        &mut self,
        receiver: &str,
        method_name: &str,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        match method_name {
            "find_method" => {
                let obj = args.first()?.clone();
                let name = args.get(1)?.to_string_value();
                Some(Ok(self
                    .classhow_find_method(&obj, &name)
                    .unwrap_or(Value::NIL)))
            }
            // mutsu has no method cache to publish; the default is a no-op.
            "publish_method_cache" => Some(Ok(Value::NIL)),
            // `callsame` from a user `new_type` override (OO::Monitors'
            // MonitorHOW) while a DECLARE'd class is being registered: the
            // native part of `new_type` — creating and registering the type —
            // has already run, so the base candidate simply returns the type
            // object under registration.
            "new_type" => Some(match self.types.pending_declare_new_type.clone() {
                Some(type_obj) => {
                    self.declare_subset_refinement(&type_obj, receiver, &args);
                    Ok(type_obj)
                }
                // No DECLARE in flight: this is a plain
                // `MyHOW.new_type(:name<X>)` on a user subclass of a builtin
                // metamodel HOW, so the base candidate is the native
                // `new_type` itself — minting the type is what the override
                // delegated for. Returning `None` here left the whole chain
                // with no candidate and `callsame` answered `Nil`, so every
                // such override produced a typeless `Nil`
                // (Test::Async's `BundleHOW`/`ReporterHOW`, and
                // `HubHOW.construct-suite`'s `::?CLASS.new_type(:$name)`).
                None => self.metamodel_new_type(receiver, &args),
            }),
            // Any other native ClassHOW metamethod (`add_method`, `compose`,
            // `add_attribute`, `attributes`, ...) is the final base candidate
            // when the user MRO is exhausted — same routing as the direct
            // native fallback for methods a user HOW does not override.
            _ if crate::runtime::methods_native_bypass::is_classhow_method(method_name) => {
                Some(self.dispatch_classhow_method(method_name, args))
            }
            _ => None,
        }
    }

    /// The metamodel base with NO method frame to name it: the innermost
    /// `metamodel_dispatch_stack` entry supplies the receiver class, method
    /// name and original args (`override_args` replaces the latter). Only
    /// fires when the innermost method dispatch is the metamodel method
    /// itself (not some helper method it called).
    // Cost: O(1) plus the metamodel method's own cost.
    fn native_metamodel_base_no_frame(
        &mut self,
        override_args: Option<Vec<Value>>,
    ) -> Option<Result<Value, RuntimeError>> {
        let (_depth, receiver, method_name, orig_args) =
            self.dispatch.metamodel_dispatch_stack.last().cloned()?;
        if self
            .dispatch
            .samewith_context_stack
            .last()
            .is_none_or(|ctx| ctx.name != method_name)
        {
            return None;
        }
        self.native_metamodel_base(&receiver, &method_name, override_args.unwrap_or(orig_args))
    }

    /// `Mu.new(*%attrinit)` as the last candidate of a user `new` override's
    /// chain (the `Mu.new` row, ADR-11276 §9.48): the nearest builtin
    /// ancestor's native constructor first, then the positional-argument check,
    /// then `bless`.
    // Cost: O(m + a), m = the receiver's MRO length, a = the argument count,
    // plus the constructor's own cost.
    pub(crate) fn mu_new_base(
        &mut self,
        invocant: Value,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        // The nearest builtin ancestor's native constructor comes
        // before `Mu.new`/`bless` (`class LoggedVersion is Version {
        // method new(|c) { nextsame } }`) — same order as the
        // no-frame fallback at the end of `dispatch_next_candidate`.
        if let Some(res) = self.native_builtin_new_base(&invocant, &args) {
            return Some(res);
        }
        if let Some(res) = self.mixin_new_base(&invocant, &args) {
            return Some(res);
        }
        // `Mu.new(*%attrinit)` takes named arguments only, whether it
        // is called directly or reached by `callwith`/`nextwith` from a
        // user `new` — `bless` would silently drop the positionals
        // (#9761). Same check as the direct call's.
        if args
            .iter()
            .any(|arg| !matches!(arg.view(), ValueView::Pair(..)))
        {
            let class_name = match invocant.view() {
                ValueView::Package(name) => name.resolve(),
                ValueView::Instance { class_name, .. } => class_name.resolve(),
                _ => crate::value::types::what_type_name(&invocant),
            };
            let mro = self.types.class_mro(&class_name);
            // A subclass of a RakuAST node class: rakudo's next
            // candidate is the node class's own `new`, which takes the
            // node's positional fields. mutsu does not yet build that
            // node for a subclass instance.
            // TODO: construct the parent node and carry it on the
            // instance (#9761); until then `bless` keeps building the
            // bare subclass instance, as before, rather than dying.
            let rakuast_parent = mro
                .iter()
                .any(|n| crate::rakuast::is_registered_type_object(n.as_str()));
            if !rakuast_parent
                && !self.types.class_does_baggy_or_setty(&class_name)
                && !super::methods_object_dispatch_new::default_new_accepts_positionals(
                    &mro,
                )
            {
                return Some(Err(
                    super::methods_object_dispatch_new::constructor_positional_error(
                        &class_name,
                    ),
                ));
            }
        }
        Some(self.bless_for_mu_new(invocant, args))
    }

    /// The `self.bless(|%attrinit)` that `Mu.new` is: the class's own `bless`
    /// if it has one, else `Mu`'s.
    // Cost: O(a), a = arguments, plus O(1) probes; then the construction.
    pub(crate) fn bless_for_mu_new(
        &mut self,
        invocant: Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if let ValueView::Package(class) = invocant.view()
            && self.native_ctor_plan(class).has_custom_bless
        {
            return self.run_own_bless(class.as_str(), &invocant, args);
        }
        if self.bless_is_mus_own(&invocant, &args) {
            let built = self.dispatch_bless_call(&invocant, args);
            return self.materialize_exception_message_in_result(built);
        }
        self.call_method_with_values(invocant, "bless", args)
    }

    /// Run the `bless` the class `class_key` declares or inherits, on its type
    /// object. `call_method_with_values` finds `Mu.bless`'s late table row
    /// first and would skip it.
    // Cost: the method's.
    pub(super) fn run_own_bless(
        &mut self,
        class_key: &str,
        target: &Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if let Some(result) = self.try_dispatch_compiled_method_direct(target, "bless", &args) {
            return result;
        }
        self.run_instance_method_at(
            "newdispatch",
            class_key,
            crate::value::AttrMap::new(),
            "bless",
            args,
            None,
        )
        .map(|(result, _updated)| result)
    }

    /// Whether `invocant.bless(|args)` runs `Mu.bless` itself on exactly these
    /// arguments: the class has no `bless` of its own, no wrapper applies, and
    /// every argument is a named one the method dispatch would hand on as it is.
    // Cost: O(a), a = arguments, plus O(1) probes.
    pub(crate) fn bless_is_mus_own(&mut self, invocant: &Value, args: &[Value]) -> bool {
        let (ValueView::Package(class) | ValueView::Instance { class_name: class, .. }) =
            invocant.view()
        else {
            return false;
        };
        crate::vm::vm_bless_lane::bless_lane_args_ok(args)
            && self.native_bless_applies(invocant)
            && !self
                .types
                .method_wrapped_on(class, crate::symbol::wk::bless_method())
    }

    /// `Mu.Numeric`, `Mu.Real` and `Mu.Int`: what a receiver with no `.Numeric`
    /// of its own answers. A bare type object (not one of the concrete numeric
    /// types handled on the fast path: `Int.Int` is the identity, `Num.Int` a
    /// concreteness error) warns "uninitialized ... in numeric context" and
    /// answers `0`; a role keeps its silent `0`; an instance is the
    /// `X::Multi::NoMatch` Rakudo throws for `Numeric`/`Int` and the plain
    /// no-such-method for `Real`. The `Mu.Numeric`/`Mu.Int` base rows
    /// (`method_table::ctors_mop::mu_base`) end here too, as the last candidate
    /// of a user `method Numeric { callsame }`.
    // Cost: O(1).
    pub(crate) fn mu_numeric_coercion(
        &mut self,
        target: &Value,
        method: &str,
    ) -> Result<Value, RuntimeError> {
        let num_name = match target.view() {
            ValueView::Package(name) => Some(name.resolve()),
            ValueView::Str(name) => Some(name.to_string()),
            _ => None,
        };
        if let Some(name) = num_name {
            if self.types.registry().roles.contains_key(&name) {
                Ok(Value::int(0))
            } else {
                // A `Duration` is its own `Real`.
                let zero = match (name.as_str(), method) {
                    ("Duration", "Real") => Self::type_object_numeric_zero(&name),
                    _ => Value::int(0),
                };
                self.numify_type_object(&name, method, zero)
            }
        } else if matches!(method, "Numeric" | "Int" | "Real")
            && let ValueView::Slip(items) = target.view()
        {
            Ok(Value::int(items.len() as i64))
        } else if matches!(method, "Numeric" | "Int" | "Real") && target.is_seq_value() {
            // A List over a `.map` that is still unread counts what it reads.
            self.call_method_with_values(target.clone(), "elems", Vec::new())
        } else if matches!(method, "Numeric" | "Int" | "Real")
            && let ValueView::Instance { attributes, .. } = target.view()
            && (InstanceBacking::Array.is_in(&attributes) || InstanceBacking::Hash.is_in(&attributes))
        {
            // An object of a class derived from `Array` or `Hash` is its
            // count, which the class's own `elems` gives, else its storage.
            if let Some(count) = self.container_subclass_own_count(target, method) {
                return count;
            }
            let map = attributes.as_map();
            let storage = map
                .get(crate::symbol::wk::array_storage())
                .or_else(|| map.get(crate::symbol::wk::hash_storage()))
                .cloned();
            drop(map);
            match storage {
                Some(storage) => self.call_method_with_values(storage, method, Vec::new()),
                None => Ok(Value::int(0)),
            }
        } else if matches!(method, "Int" | "Real")
            && matches!(target.view(), ValueView::Instance { .. })
            && self.type_matches_value("Cool", target)
        {
            // `Cool.Real` is `self.Numeric.Real`.
            let number = self.call_method_with_values(target.clone(), "Numeric", Vec::new())?;
            self.call_method_with_values(number, method, Vec::new())
        } else if method == "Numeric"
            && matches!(target.view(), ValueView::Instance { .. })
            && self.type_matches_value("X::AdHoc", target)
        {
            // `X::AdHoc.Numeric` is the number of what `die` was given; no
            // other exception has one.
            let text = self.call_method_with_values(target.clone(), "Str", Vec::new())?;
            self.call_method_with_values(text, method, Vec::new())
        } else if matches!(method, "Numeric" | "Int" | "Real")
            && crate::runtime::types::value_is_defined(target)
        {
            let type_name = match target.view() {
                ValueView::Instance { class_name, .. } => class_name.resolve().to_string(),
                _ => crate::runtime::utils::value_type_name(target).to_string(),
            };
            Err(crate::runtime::mu_coercion_no_match_error(
                method, &type_name,
            ))
        } else {
            Err(super::methods_signature_errors::method_not_found_for_value(
                method, target,
            ))
        }
    }


    pub(super) fn native_mu_base(
        &mut self,
        frame_invocant: &Value,
        method_name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let invocant = self
            .frame_invocant()
            .unwrap_or_else(|| frame_invocant.clone());
        match method_name {
            // A user `new` deferring on a type object reaches the base
            // constructor of its native ancestor (`class R is Range`'s
            // `nextwith $min, $max`), which is not a `Mu.new` call.
            "new" if self.types.package_has_native_ctor_base(&invocant) => {
                let ctor_target = match invocant.view() {
                    ValueView::Instance { class_name, .. } => Value::package(class_name),
                    _ => invocant,
                };
                Some(self.dispatch_native_new(ctor_target, args.to_vec()))
            }
            // `Mu.bless` is the base candidate of a user `method bless`
            // (`callsame` / `nextsame` / `callwith` inside it).
            "bless" => Some(self.dispatch_bless_call(&invocant, args.to_vec())),
            // A role mixin's `Mu.clone` keeps the composition (`R.new`'s
            // `method clone { nextwith(...) }`).
            "clone" if matches!(invocant.view(), ValueView::Mixin(..)) => self
                .clone_role_mixin(&invocant, args)
                .or_else(|| {
                    let mut full = vec![invocant.clone()];
                    full.extend_from_slice(args);
                    crate::builtins::method_table::invoke_base(self, "Mu", "clone", &full)
                }),
            // A handle's `print`, `put` and `say` write to the handle; `Mu`'s,
            // which come after them, write the invocant to `$*OUT`.
            "print" | "put" | "say"
                if let Some(plain) =
                    self.handle_subclass_base_view(&invocant) =>
            {
                Some(self.call_method_with_values(plain, method_name, args.to_vec()))
            }
            // The text of an `is Pair` object is that of its pair.
            "gist" | "raku" | "Str"
                if let Some(pair) = crate::builtins::native_base::pair_of(&invocant) =>
            {
                Some(self.call_method_with_values(pair, method_name, args.to_vec()))
            }
            // Every other name is `Mu`'s base row of it, if the table has one
            // (`BUILDALL`, `POPULATE`, `CREATE`, `clone`, `new`, `defined`,
            // `gist`, `say`, ...; §9.56, §9.57, §9.223).
            _ => {
                let mut full = vec![invocant];
                full.extend_from_slice(args);
                crate::builtins::method_table::invoke_base(self, "Mu", method_name, &full)
            }
        }
    }

    /// When a user `is Array` subclass overrides a Positional protocol method
    /// (`AT-POS`/`ASSIGN-POS`/`BIND-POS`/`DELETE-POS`/`elems`/`push`/...) and
    /// calls `nextsame`/`nextwith` (or `callsame`/`callwith`), the NATIVE array
    /// behavior on the instance's backing `__mutsu_array_storage` is the final
    /// base candidate — `Array` is not a user-registered class with real
    /// `MethodDef`s, so the regular MRO chain never reaches it (mirrors
    /// `native_mu_base`). Without this, e.g. `Array::Rounded`'s
    /// `method AT-POS($index) { nextwith $index.round }` silently returned Nil.
    pub(crate) fn native_array_storage_base(
        &mut self,
        invocant: &Value,
        method_name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = invocant.view()
        else {
            return None;
        };
        if !InstanceBacking::Array.is_in(&attributes) {
            return None;
        }
        // An `is List` subclass reads through its storage as an `is Array`
        // one does; only an `Array` writes to it.
        let (is_array, is_list) = {
            let mro = self.types.mro_readonly(class_name.as_str());
            (
                mro.iter().any(|n| n == "Array"),
                mro.iter().any(|n| n == "List"),
            )
        };
        if !is_array && !is_list {
            return None;
        }
        // Mutating array methods (push/append/prepend/unshift/pop/shift) must
        // route through the NATIVE mutable-array path, not `try_native_method`
        // (a pure `&Value` dispatch that has no entry for these methods at all
        // and silently returns `None` — the "no error, no effect" symptom this
        // ticket describes). `attributes.with_attr_mut` hands out a `&mut
        // Value` into the instance's SHARED attribute cell, so the mutation is
        // visible to every other holder of the same instance (not a detached
        // copy) — mirrors the direct `$a.push(...)` fast path in
        // `vm_call_method_mut_ops.rs`. Raku's base `Array.push`/`.append`/
        // `.prepend`/`.unshift` return the invocant itself (not the raw backing
        // array), so those four map the mutation's Ok value to `invocant.clone()`
        // — the SAME instance (same id, same attribute cell), so `===` and
        // `.^name` come out right; `pop`/`shift` return the removed element as-is.
        if is_array
            && matches!(
                method_name,
                "push" | "append" | "prepend" | "unshift" | "pop" | "shift" | "splice" | "ASSIGN-POS" | "DELETE-POS" | "STORE"
            )
        {
            let outcome = attributes.with_attr_mut("__mutsu_array_storage", |storage| {
                self.native_array_storage_mut(storage, method_name, args)
            })?;
            if let Some(outcome) = outcome {
                return Some(outcome.map(|value| match method_name {
                    "push" | "append" | "prepend" | "unshift" | "STORE" => invocant.clone(),
                    // The removed elements come in an object of the class.
                    "splice" if matches!(value.view(), ValueView::Array(..)) => {
                        self.box_payload(class_name, "__mutsu_array_storage", value)
                    }
                    _ => value,
                }));
            }
        }
        // `Array.BIND-POS` binds the element in the backing storage's shared
        // node (an overriding `method BIND-POS($i, \v) { nextsame }` reaches
        // it as the base candidate, #15989). A list refuses the bind.
        if is_array
            && method_name == "BIND-POS"
            && let Some(outcome) = attributes.with_attr_mut("__mutsu_array_storage", |storage| {
                crate::runtime::methods_array_pos_rows::array_pos_late(
                    storage,
                    crate::runtime::methods_array_pos_rows::ArrayPosMethod::Bind,
                    args,
                )
            })?
        {
            return Some(outcome);
        }
        let method_sym = Symbol::intern(method_name);
        // `Array.AT-POS` answers the element's container (rw), so an
        // overriding `method AT-POS($i) is rw { callsame }` stays assignable.
        if method_name == "AT-POS"
            && let [idx] = args
            && let idx = crate::runtime::types::unwrap_varref_value(idx.clone())
            && let ValueView::Int(i) = idx.deref_container().view()
            && i >= 0
            && let Some(slot) = attributes.with_attr_mut("__mutsu_array_storage", |storage| {
                storage.array_slot_ref(i as usize, true)
            })?
        {
            return Some(Ok(slot));
        }
        attributes.with_attr_mut("__mutsu_array_storage", |storage| {
            self.try_native_method(storage, method_sym, args)
        })?
    }

    /// The Associative twin of [`Self::native_array_storage_base`]:
    /// when a user `is Hash`/`is Map` subclass overrides an Associative
    /// protocol method (`AT-KEY`/`ASSIGN-KEY`/`DELETE-KEY`/...) and calls
    /// `nextsame`/`nextwith` (or `callsame`/`callwith`), the NATIVE hash
    /// behavior on the instance's backing `__mutsu_hash_storage` is the final
    /// base candidate.
    fn native_hash_storage_base(
        &mut self,
        invocant: &Value,
        method_name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // A `role R is Hash` pun reaches here as a Mixin around its instance.
        let invocant = Self::hash_pun_inner(invocant).unwrap_or_else(|| invocant.clone());
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = invocant.view()
        else {
            return None;
        };
        if !InstanceBacking::Hash.is_in(&attributes)
            || !self
                .types.mro_readonly(class_name.as_str())
                .iter()
                .any(|n| Self::is_associative_base(n))
                && self
                    .types.registry()
                    .role_associative_base(class_name.as_str())
                    .is_none()
        {
            return None;
        }
        let read = {
            let storage = attributes
                .as_map()
                .get(InstanceBacking::Hash.attr_sym())
                .cloned()?;
            match self.storage_key_args(&storage, method_name, args) {
                Ok(read) => read,
                Err(err) => return Some(Err(err)),
            }
        };
        let args = &*read;
        // The keyed mutators (`ASSIGN-KEY`, `DELETE-KEY`, `push`, `append`) are
        // `Hash` rows reached with the backing storage as a detached place; they
        // write the storage's shared node in place (ADR-11276 §9.37).
        if matches!(
            method_name,
            "ASSIGN-KEY" | "DELETE-KEY" | "push" | "append" | "STORE"
        ) {
            let outcome = attributes.with_attr_mut("__mutsu_hash_storage", |storage| {
                let mut place = crate::builtins::method_table::ReceiverPlace::detached(storage);
                crate::builtins::method_table::invoke_mut(
                    self,
                    &mut place,
                    Symbol::intern(method_name),
                    args,
                )
            })?;
            if let Some(result) = outcome {
                return Some(match method_name {
                    "push" | "append" | "STORE" => result.map(|_| invocant.clone()),
                    _ => result,
                });
            }
        }
        let method_sym = Symbol::intern(method_name);
        // `Hash.AT-KEY` answers the element's container (rw), so an overriding
        // `method AT-KEY($k) is rw { callsame }` stays assignable.
        if method_name == "AT-KEY"
            && self.in_lvalue_assignment
            && let [key] = args
            && matches!(key.view(), ValueView::Str(_))
            && let Some(slot) = attributes.with_attr_mut("__mutsu_hash_storage", |storage| {
                storage.hash_slot_ref(&key.to_string_value(), true)
            })?
        {
            return Some(Ok(slot));
        }
        attributes.with_attr_mut("__mutsu_hash_storage", |storage| {
            self.try_native_method(storage, method_sym, args)
        })?
    }
    /// The builtin of a `Mixin`'s native inner value, the last candidate behind
    /// a role's method (`DeferralEntry::Native`). `None` when the inner value
    /// is a user `Instance`, whose MRO is all `MethodDef`s.
    pub(crate) fn mixin_base_native_entry(
        &mut self,
        invocant: &Value,
        method_name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Mixin(inner, _) = invocant.view() else {
            return None;
        };
        // A user-`Instance` inner is handled by the regular MRO chain that
        // `dispatch_mixin_method_call` already builds; only a native inner
        // (no `MethodDef`s at all) needs this bridge.
        if matches!(inner.view(), ValueView::Instance { .. }) {
            return None;
        }
        // `ASSIGN-KEY`/`DELETE-KEY` mutate the hash in place, which
        // `try_native_method` below cannot do (it dispatches pure `&Value`
        // native methods with no mutation story for a bare `Hash`). Write
        // through the inner Gc node directly, mirroring the storage mutation
        // in `native_hash_storage_base` — the `Mixin`'s inner value
        // IS the hash's real backing storage, so this is the same "aliased
        // shared write" as that attribute-cell case, just reached through the
        // Mixin's `Arc<Value>` instead of an instance attribute.
        // A role's `STORE` that `callsame`s reaches the native one, which
        // re-initializes the inner container in place and keeps the Mixin.
        if method_name == "STORE"
            && let Some(stored) = self.native_container_store(invocant, args)
        {
            return Some(stored);
        }
        if matches!(
            method_name,
            "ASSIGN-KEY" | "STORE_AT_KEY" | "BIND-KEY" | "DELETE-KEY"
        ) && matches!(inner.view(), ValueView::Hash(..))
        {
            // `STORE_AT_KEY` stores the value, as `ASSIGN-KEY` does. `BIND-KEY`
            // is the `Hash` row's own bind: a bare value lands in a read-only
            // cell, so a later `ASSIGN-KEY` on the key is refused (Hash::Util's
            // `lock_value`, #16244).
            let method_name = if method_name == "STORE_AT_KEY" {
                "ASSIGN-KEY"
            } else {
                method_name
            };
            // The `Mixin`'s inner value IS the hash's real backing storage, so
            // the `Hash` row writes through its shared node (ADR-11276 §9.37).
            let mut storage = inner.as_ref().clone();
            let mut place = crate::builtins::method_table::ReceiverPlace::detached(&mut storage);
            if let Some(result) = crate::builtins::method_table::invoke_mut(
                self,
                &mut place,
                Symbol::intern(method_name),
                args,
            ) {
                return Some(result);
            }
        }
        if matches!(inner.view(), ValueView::Array(..))
            && matches!(
                method_name,
                "push"
                    | "append"
                    | "prepend"
                    | "unshift"
                    | "pop"
                    | "shift"
                    | "splice"
                    | "ASSIGN-POS"
                    | "BIND-POS"
                    | "DELETE-POS"
                    | "ASSIGN-KEY"
                    | "BIND-KEY"
                    | "DELETE-KEY"
                    | "STORE"
            )
            && let Some(result) =
                self.native_mixin_array_mutation(invocant, inner.as_ref(), method_name, args)
        {
            return Some(result);
        }
        self.try_native_method(inner, Symbol::intern(method_name), args)
    }




    /// The default `gist`/`raku`/`Str` of an instance, the last candidate of a
    /// user override's deferral chain (`DeferralEntry::Native`).
    fn any_base_native_entry(
        &mut self,
        invocant: &Value,
        name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if name == "Str" {
            return Ok(Value::str(invocant.to_string_value()));
        }
        self.default_instance_repr(invocant, name, args)
            .unwrap_or_else(|| Ok(Value::NIL))
    }

    /// A user class that inherits from a *builtin* type (`class LoggedVersion
    /// is Version`) inherits that builtin's `.new` as a real MRO candidate in
    /// rakudo. mutsu implements those constructors natively, so they are not
    /// `MethodDef`s and never appear in `resolve_deferral_expansion` — a
    /// `nextsame` out of the user's `new` override used to skip straight past
    /// them to `Mu.new`/`bless`, producing a bare `LoggedVersion` instance
    /// instead of the constructed `Version`.
    ///
    /// Walk the receiver's MRO past every user-declared class and hand the
    /// call to the nearest builtin ancestor that has a native constructor.
    /// `try_native_builtin_construct` is self-limiting: a builtin with no
    /// native constructor answers `None` and the `bless` fallback still runs.
    fn native_builtin_new_base(
        &mut self,
        invocant: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let class_name = match invocant.view() {
            ValueView::Package(name) => name.resolve(),
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            _ => return None,
        };
        let mro = self.types.class_mro(&class_name);
        for cn in mro.iter() {
            let name = cn.resolve();
            if name == "Any" || name == "Mu" {
                break;
            }
            // A Grammar is a Match/Capture subclass for cursor values, but a
            // grammar's user-defined `new` chain must reach its Mu/bless
            // constructor path. Selecting any builtin cursor ancestor here
            // skips role-provided instance `new` methods and can return a
            // bare cursor while silently discarding grammar attributes.
            if self.class_is_grammar(&class_name) {
                continue;
            }
            if self.types.user_declared_classes.contains(&name) {
                continue;
            }
            // A Proxy subclass whose own `new` `callwith`s `Proxy.new`
            // (AttrX::Mooish's `AttrProxy`) gets an instance of itself, with
            // its attributes, as Rakudo's `nqp::create(self)` gives.
            if name == "Proxy" && class_name != "Proxy" {
                return Some(self.construct_proxy_subclass(&class_name, args));
            }
            // `callsame` in a `new` of an `is Failure` class.
            if name == "Failure" && class_name != "Failure" {
                return Some(self.build_native_failure_of(
                    crate::symbol::Symbol::intern(&class_name),
                    args,
                ));
            }
            // An `is Match` object is built by `bless`, which seeds the match
            // state beside the class's own attributes.
            if name == "Match" && class_name != "Match" {
                return Some(self.dispatch_bless(invocant, args.to_vec()));
            }
            if name.starts_with("RakuAST::") && name != class_name {
                match crate::rakuast_model::construct::construct(&crate::scope::NameScope::default(), &name, "new", args) {
                    Ok(Some(node)) => {
                        return Some(self.dispatch_bless(invocant, args.to_vec()).and_then(
                            |instance| {
                                let ValueView::Instance { attributes, .. } = instance.view() else {
                                    return Err(RuntimeError::new(
                                        "RakuAST subclass construction did not yield an instance",
                                    ));
                                };
                                attributes.set_rakuast_base(node.to_value());
                                Ok(instance)
                            },
                        ));
                    }
                    Ok(None) => {}
                    Err(error) => return Some(Err(error.into())),
                }
            }
            if let Some(res) = self.try_native_builtin_construct(*cn, args) {
                // An Instance-shaped builtin (`Date`, `DateTime`, `Buf`, ...)
                // is minted under the ANCESTOR's name because that is the name
                // the constructor was selected by. rakudo hands back an
                // instance of the *subclass*, so re-tag it — the attributes are
                // already the ones the native constructor computed.
                let receiver = *cn;
                return Some(
                    res.map(|v| rebless_native_ctor_result(v, receiver, &class_name)),
                );
            }
        }
        None
    }


    /// When a user-overridden grammar `parse`/`subparse`/`parsefile` calls
    /// `nextsame`/`nextwith` (or `callsame`/`callwith`) and the user MRO is
    /// exhausted, the NATIVE grammar parse is the final base candidate. It is not
    /// a `MethodDef`, so the regular MRO chain never reaches it (mirrors
    /// `native_metamodel_base`). YAMLish relies on this: its
    /// `method parse` wraps the native parse to inject `:actions(Actions)`.
    pub(super) fn native_grammar_parse_base(
        &mut self,
        invocant: &Value,
        method_name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let mut full = vec![invocant.clone()];
        full.extend_from_slice(args);
        crate::builtins::method_table::invoke_owner_raw(self, &["Grammar"], method_name, &full)
    }

    /// Shared implementation for callsame/nextsame/callwith/nextwith.
    /// `override_args`: if Some, use these args instead of the original.
    /// `tail_call`: if true, raise a return-control exception with the result.
    /// Read the FIRST candidate's live rw-param value during a nextsame/callsame
    /// redispatch. The first candidate's body ran `$x = ...` before deferring, and
    /// under the (B) env-write policy that mutation lands only in its VM local slot
    /// (the env write is skipped) — so read the slot of the currently-executing
    /// frame (`self.current_code`/`self.locals`) first and fall back to env.
    fn first_candidate_rw_value(&self, first_param: &str) -> Option<Value> {
        if self.current_code != 0 {
            // SAFETY: `self.current_code` is the CompiledCode of the frame that is
            // synchronously executing this nextsame/callsame — the first candidate.
            let code = unsafe { &*(self.current_code as *const crate::opcode::CompiledCode) };
            if let Some(slot) = code.locals.iter().position(|n| n == first_param)
                && let Some(val) = self.locals.get(slot)
            {
                return Some(val.clone());
            }
        }
        self.env.get(first_param).cloned()
    }

    /// Give the next candidate the containers that the `\x` parameters of the
    /// running one are bound to, in place of the variables they came from. The
    /// variable's name would be looked up from the running candidate's frame,
    /// where it can name another variable.
    // Cost: O(c + p + a), c = candidates, p = parameters, a = arguments.
    fn hand_on_term_containers(
        &self,
        name: &str,
        candidates: &super::decl_types::MultiRemaining,
        call_args: &mut [Value],
    ) {
        if !call_args.iter().any(Value::is_varref)
            || self
                .routine_stack
                .last()
                .is_none_or(|frame| frame.name.as_str() != name)
        {
            return;
        }
        let Some(running) = candidates.running_selected() else {
            return;
        };
        let positionals = call_args.iter_mut().filter(|arg| {
            !matches!(arg.view(), ValueView::Pair(..)) && !Self::is_callsite_line_marker(arg)
        });
        let params = running
            .param_defs
            .iter()
            .filter(|pd| !pd.named)
            .take_while(|pd| !pd.slurpy && !pd.double_slurpy && !pd.onearg);
        for (arg, pd) in positionals.zip(params) {
            if pd.sigilless
                && arg.is_varref()
                && let Some(bound) =
                    self.first_candidate_rw_value(&crate::term_names::term_key(&pd.name))
                && bound.is_container_ref()
            {
                *arg = bound;
            }
        }
    }

    pub(super) fn dispatch_next_candidate(
        &mut self,
        func_name: &str,
        mut override_args: Option<Vec<Value>>,
        tail_call: bool,
    ) -> Result<Value, RuntimeError> {
        // ADR-0019 E9b-0: resolve to the innermost live dispatch context (by
        // dispatch_token) instead of a fixed wrap-then-method-then-multi order,
        // so an outer sub/method wrap does not shadow a more recently pushed
        // frame on a different stack (and vice versa).
        self.refuse_eval_mainline_redispatch(func_name)?;
        self.materialize_pending_method_dispatch()?;
        let innermost = self.dispatch.innermost_dispatch_stack();
        // Try wrap dispatch stack first (SUB wraps only — ADR-0019 E9b-2 moved
        // method wraps into `method_dispatch_stack` as `DeferralEntry::Wrapper`
        // prefix entries, so this stack no longer carries a `sub_id == 0`
        // entry) — only when it is genuinely the innermost context.
        if innermost == Some(DispatchFrameKind::Wrap)
            && let Some(frame) = self.dispatch.wrap_dispatch_stack.last_mut()
        {
            if let Some(next) = frame.remaining.first().cloned() {
                frame.remaining.remove(0);
                let is_override = override_args.is_some();
                let call_args = override_args.unwrap_or_else(|| frame.args.clone());
                // Restore the original call site's arg-source names: the
                // outermost wrapper's own binding consumed the pending ones, so
                // an `is rw` parameter of the next callee (a wrappee or the
                // original routine) would otherwise have no writable source to
                // name and die with X::Parameter::RW. `callwith`-style override
                // args are a different call, so they keep no sources.
                let frame_arg_sources = frame.arg_sources.clone();
                let restore_sources = !is_override && frame_arg_sources.is_some();
                if restore_sources {
                    self.dispatch.set_pending_call_arg_sources(frame_arg_sources);
                }
                if let ValueView::Sub(data) = next.view() {
                    self.dispatch.wrap_skip_once = Some(data.id);
                }
                // `callwith(...)` gives the next wrapper those arguments: its
                // own `callsame` passes them on, not the original call's.
                let frame_at = self.dispatch.wrap_dispatch_stack.len().saturating_sub(1);
                let outer_args = is_override
                    .then(|| self.dispatch.wrap_dispatch_stack.last_mut())
                    .flatten()
                    .map(|frame| {
                        (
                            std::mem::replace(&mut frame.args, call_args.clone()),
                            frame.arg_sources.take(),
                        )
                    });
                let result = self.call_sub_value(next, call_args);
                if let Some((args, sources)) = outer_args
                    && let Some(frame) = self.dispatch.wrap_dispatch_stack.get_mut(frame_at)
                {
                    frame.args = args;
                    frame.arg_sources = sources;
                }
                let result = result?;
                if tail_call {
                    return Err(RuntimeError::return_signal(result));
                }
                return Ok(result);
            }
            // Remaining is empty: exhausted — return Nil.
            if tail_call {
                return Err(RuntimeError::return_signal(Value::NIL));
            }
            return Ok(Value::NIL);
        }
        // Try method dispatch stack — only when it is genuinely the innermost context.
        // An exhausted mixed-in role method frame
        // (`MethodDispatchFrame::exhausted_falls_through`, #18363) is skipped:
        // the deferral goes on to the no-frame native bases below, and never
        // to an enclosing method's frame.
        if innermost == Some(DispatchFrameKind::Method)
            && self
                .dispatch
                .method_dispatch_stack
                .last()
                .is_some_and(|frame| !(frame.exhausted_falls_through && frame.remaining.is_empty()))
        {
            let frame_idx = self.dispatch.method_dispatch_stack.len() - 1;
            let is_override = override_args.is_some();
            self.dispatch_parent_multis(frame_idx, override_args.as_deref())?;
            // ADR-0019 E9b-2 decision 3: lazy mid-MRO wrap splice. When the
            // front entry is an un-spliced Candidate that itself carries a
            // method-level wrap chain (e.g. `^find_method(...).wrap(...)` on
            // a PARENT method, reached via nextsame/callsame), splice
            // `[Wrapper(chain, outermost included)..., Candidate{
            // wraps_spliced: true}]` in its place so the match below advances
            // into the first Wrapper. Replaces the old mid-MRO
            // peek-and-intercept block entirely (no separate
            // WrapDispatchFrame, no re-entry dance) — S06-advanced/wrap.t
            // GH#2178.
            loop {
                let is_unspliced_candidate = matches!(
                    self.dispatch.method_dispatch_stack[frame_idx]
                        .remaining
                        .first(),
                    Some(DeferralEntry::Candidate {
                        wraps_spliced: false,
                        ..
                    })
                );
                if !is_unspliced_candidate || is_override || !self.types.has_any_wrap_chains() {
                    break;
                }
                let method_name_now = self
                    .dispatch
                    .samewith_context_stack
                    .last()
                    .map(|ctx| ctx.name.clone())
                    .unwrap_or_default();
                if method_name_now.is_empty() {
                    break;
                }
                let Some(DeferralEntry::Candidate { owner, def, .. }) =
                    self.dispatch.method_dispatch_stack[frame_idx]
                        .remaining
                        .first()
                        .cloned()
                else {
                    break;
                };
                let owner_class = owner.resolve();
                let Some(cand_idx) =
                    self.types.find_method_candidate_index(&owner_class, &method_name_now, &def)
                else {
                    break;
                };
                let Some(chain) =
                    self.types.get_method_wrap_chain(&owner_class, &method_name_now, cand_idx)
                else {
                    break;
                };
                // Unlike the winner's own prefix (built once at frame
                // construction, outermost invoked directly), nobody invokes
                // the outermost directly here — the WHOLE chain becomes
                // Wrapper entries, followed by the spliced candidate.
                let mut splice: Vec<DeferralEntry> = Vec::with_capacity(chain.len() + 1);
                for i in (0..chain.len()).rev() {
                    splice.push(DeferralEntry::Wrapper(chain[i].1.clone()));
                }
                splice.push(DeferralEntry::Candidate {
                    owner,
                    def,
                    wraps_spliced: true,
                    unmatched: false,
                });
                self.dispatch.method_dispatch_stack[frame_idx]
                    .remaining
                    .splice(0..1, splice);
                // Loop back: the front entry is now Wrapper(outermost).
            }
            match self.dispatch.method_dispatch_stack[frame_idx]
                .remaining
                .first()
                .cloned()
            {
                None => {
                    // User MRO exhausted. Every native base candidate (grammar
                    // parse, `Mu`, metamodel, grammar built-in rule, container
                    // storage, default rendering) is a `DeferralEntry::Native` the
                    // frame builder pushed, so an empty frame has nowhere left to
                    // defer to. ADR-11276 §9.45.
                    let result = Value::NIL;
                    if tail_call {
                        return Err(RuntimeError::return_signal(result));
                    }
                    return Ok(result);
                }
                Some(DeferralEntry::Wrapper(code)) => {
                    // ADR-0019 E9b-2: advance leg for a wrap-prefix entry —
                    // invoke it with [invocant, ...args] and the (shifted)
                    // wrap-captured call-site arg sources, mirroring today's
                    // (now sub-only) WrapDispatchFrame wrapper leg.
                    self.dispatch.method_dispatch_stack[frame_idx]
                        .remaining
                        .remove(0);
                    let caller_in_wrapper =
                        self.dispatch.method_dispatch_stack[frame_idx].in_wrapper;
                    if let Some(new_args) = override_args {
                        // `callwith`'s args are invocant-INCLUSIVE (element 0
                        // is the new SELF) exactly when the CALLER is itself
                        // a wrapper block — a wrapper's own positional
                        // signature is `(invocant, ...args)`. A candidate
                        // body landing here via a freshly mid-MRO-spliced
                        // wrap chain (decision 3) is NOT a wrapper, so its
                        // override args stay invocant-exclusive
                        // (S06-advanced/dispatching.t "Args to callwith in
                        // wrapper/multi are used by enclosing ...").
                        let frame = &mut self.dispatch.method_dispatch_stack[frame_idx];
                        if caller_in_wrapper {
                            let mut it = new_args.into_iter();
                            if let Some(inv) = it.next() {
                                frame.invocant = inv;
                            }
                            frame.args = it.collect();
                        } else {
                            frame.args = new_args;
                        }
                    }
                    let frame = &mut self.dispatch.method_dispatch_stack[frame_idx];
                    // ADR-0019 E9b-2: unlike the plain-Candidate advance leg
                    // below, this call runs from INSIDE a wrapper block's own
                    // execution, not from a method body — `self.env`'s "self"
                    // binding at this point (if any) is leftover from the
                    // wrapper closure's LEXICAL capture (e.g. OO::Monitors'
                    // wrapper closes over `add_method`'s own `self`, the HOW
                    // instance), not the true invocant. `frame.invocant` is
                    // the correct, stable value captured at frame-push time
                    // (and kept live via the shared attribute cell — no
                    // snapshot to go stale), mirroring how the pre-E9b-2
                    // `WrapDispatchFrame.args[0]` was used unconditionally,
                    // with no env lookup, for every wrap-stack advance.
                    frame.in_wrapper = true;
                    let current_invocant = frame.invocant.clone();
                    let mut call_args = vec![current_invocant];
                    call_args.extend(frame.args.clone());
                    let frame_arg_sources = frame.arg_sources.clone();
                    let restore_sources = !is_override && frame_arg_sources.is_some();
                    if restore_sources {
                        self.dispatch.set_pending_call_arg_sources(frame_arg_sources);
                        self.dispatch.shift_arg_sources_for_wrap_invocant();
                    }
                    if let ValueView::Sub(data) = code.view() {
                        self.dispatch.wrap_skip_once = Some(data.id);
                    }
                    let result = self.call_sub_value(code, call_args)?;
                    if tail_call {
                        return Err(RuntimeError::return_signal(result));
                    }
                    return Ok(result);
                }
                Some(DeferralEntry::Accessor {
                    owner,
                    name,
                    want_container,
                }) => {
                    // An auto-generated accessor has no MethodDef to send
                    // through the ordinary candidate runner. It is the
                    // terminal candidate of a wrapped accessor chain, so read
                    // it directly with the current frame invocant.
                    let (invocant, args) = {
                        let frame = &mut self.dispatch.method_dispatch_stack[frame_idx];
                        frame.remaining.remove(0);
                        let caller_in_wrapper = frame.in_wrapper;
                        let args = match override_args {
                            Some(new_args) if caller_in_wrapper => {
                                let mut it = new_args.into_iter();
                                if let Some(invocant) = it.next() {
                                    frame.invocant = invocant;
                                }
                                frame.args = it.collect();
                                frame.args.clone()
                            }
                            Some(new_args) => {
                                frame.args = new_args;
                                frame.args.clone()
                            }
                            None => frame.args.clone(),
                        };
                        frame.in_wrapper = false;
                        (frame.invocant.clone(), args)
                    };
                    // An lvalue entry into the chain (`A.foo = 7` through a
                    // wrapper) wants the attribute's Scalar, which the rw
                    // wrapper hands straight back to the assignment.
                    let container = match invocant.view() {
                        ValueView::Instance { class_name, .. }
                            if want_container && args.is_empty() =>
                        {
                            self.rw_accessor_container(&invocant, class_name.as_str(), &name)
                        }
                        _ => None,
                    };
                    let result = match container {
                        Some(cell) => cell,
                        None => self
                            .read_public_attribute_accessor(
                                // A role mixed into an instance (`$obj but role {
                                // method m { callsame } }`) defers to the instance's own
                                // accessor, read from the instance under the mixin.
                                &match invocant.view() {
                                    ValueView::Mixin(inner, _) => inner.as_ref().clone(),
                                    _ => invocant.clone(),
                                },
                                &name,
                                &args,
                            )
                            .unwrap_or_else(|| {
                                let owner_name = owner.resolve();
                                Err(
                                    super::methods_signature_errors::make_method_not_found_error(
                                        &name,
                                        if owner_name.is_empty() {
                                            crate::runtime::utils::value_type_name(&invocant)
                                        } else {
                                            owner_name.as_str()
                                        },
                                        false,
                                    ),
                                )
                            })?,
                    };
                    if tail_call {
                        return Err(RuntimeError::return_signal(result));
                    }
                    return Ok(result);
                }
                Some(DeferralEntry::Native { name, base }) => {
                    // The builtin of a core-type receiver behind an augmented
                    // method: the frame's current invocant and args, or the
                    // `callwith` replacement.
                    let (invocant, args, receiver_class) = {
                        let frame = &mut self.dispatch.method_dispatch_stack[frame_idx];
                        frame.remaining.remove(0);
                        if let Some(new_args) = override_args {
                            if frame.in_wrapper {
                                let mut it = new_args.into_iter();
                                if let Some(invocant) = it.next() {
                                    frame.invocant = invocant;
                                }
                                frame.args = it.collect();
                            } else {
                                frame.args = new_args;
                            }
                        }
                        frame.in_wrapper = false;
                        (
                            frame.invocant.clone(),
                            frame.args.clone(),
                            frame.receiver_class.clone(),
                        )
                    };
                    // An exception's `callsame` from a user `gist`/`Str`
                    // reaches `Exception`'s, not `Mu`'s (#21255).
                    let own_text = if args.is_empty()
                        && matches!(name.as_str(), "gist" | "Str" | "Stringy")
                    {
                        self.exception_default_render(&invocant, &name, false)
                    } else {
                        None
                    };
                    // The deferral passed its Seqs on unread; the native base
                    // is the callee that reads them.
                    self.reify_native_method_seq_args(&invocant, Symbol::intern(&name), &args)?;
                    // `Any`'s list methods read the `iterator` or `list` the
                    // class declares.
                    let own_answer =
                        own_text.or_else(|| self.own_iteration_base(&invocant, &name, &args));
                    let bridge = match base {
                        _ if own_answer.is_some() => own_answer,
                        NativeBase::GrammarParse => {
                            self.native_grammar_parse_base(&invocant, &name, &args)
                        }
                        NativeBase::MuBase => self.native_mu_base(&invocant, &name, &args),
                        NativeBase::Metamodel => {
                            self.native_metamodel_base(&receiver_class, &name, args.clone())
                        }
                        NativeBase::GrammarRule => {
                            self.native_grammar_builtin_rule_base(&invocant, &name)
                        }
                        NativeBase::InheritedRule(scope) => self
                            .call_grammar_rule_of(
                                &invocant,
                                Symbol::intern(&receiver_class),
                                scope,
                                Symbol::intern(&name),
                                &args,
                            )
                            .transpose(),
                        NativeBase::InheritedMethod(scope) => {
                            let method = crate::qualified::qualified(scope, Symbol::intern(&name));
                            Some(self.call_method_with_values(
                                invocant.clone(),
                                method.as_str(),
                                args.clone(),
                            ))
                        }
                        NativeBase::Storage => {
                            self.native_storage_base_entry(&invocant, &name, &args)
                        }
                        // A class whose instances carry their state
                        // (`Proc::Async`) answers through its rows' owner; the
                        // by-name call would re-enter the subclass's own
                        // override (#21492).
                        NativeBase::BuiltinAncestor => {
                            crate::builtins::method_table::carried_state::owners_of(&invocant)
                                .and_then(|owners| {
                                    crate::builtins::method_table::invoke_owner(
                                        self,
                                        owners,
                                        &name,
                                        &args,
                                        || invocant.clone(),
                                    )
                                })
                                .or_else(|| {
                                    self.builtin_ancestor_row(
                                        &invocant,
                                        &receiver_class,
                                        &name,
                                        &args,
                                    )
                                })
                                .or_else(|| {
                                    Some(self.run_core_type_builtin(
                                        invocant.clone(),
                                        &name,
                                        args.clone(),
                                    ))
                                })
                        }
                        NativeBase::Value => None,
                    };
                    let result = if let Some(res) = bridge {
                        res?
                    } else if let Some(plain) = plain_io_handle_view(&invocant) {
                        // A role mixed into an open handle (`$*ARGFILES does R`,
                        // reblessed to `IO::Handle+{R}`): the base behind the
                        // role's `callsame` is the native `IO::Handle` method on
                        // the same handle, without the mixin.
                        self.call_method_with_values(plain, &name, args)?
                    } else if let Some(plain) =
                        self.handle_subclass_base_view(&invocant)
                    {
                        // `Any` has a `print` and a `Str` too, but the built-in
                        // handle class comes first.
                        self.call_method_with_values(plain, &name, args)?
                    } else if matches!(invocant.view(), ValueView::Instance { .. }) {
                        // An instance whose class has no storage bridge
                        // (`Storage` handled it above): the default rendering.
                        self.any_base_native_entry(&invocant, &name, &args)?
                    } else if let ValueView::Mixin(inner, _) = invocant.view()
                        && let Some(plain) = plain_io_handle_instance(inner)
                    {
                        // A parameterized role mixed into an open handle or a
                        // cat (`$*ARGFILES does R[:reset]`) stays a mixin
                        // wrapper over the plain handle: the base behind its
                        // `callsame` is the native method on that handle.
                        self.call_method_with_values(plain, &name, args)?
                    } else if let ValueView::Mixin(inner, _) = invocant.view() {
                        // A role mixed into a container-subclass instance
                        // (`$dict but Info`): the instance's own storage is
                        // still the base behind the role's `callsame`.
                        let storage = matches!(inner.view(), ValueView::Instance { .. })
                            .then(|| self.native_storage_base_entry(inner, &name, &args))
                            .flatten();
                        match storage {
                            Some(res) => res?,
                            None => self
                                .mixin_base_native_entry(&invocant, &name, &args)
                                .transpose()?
                                .unwrap_or(Value::NIL),
                        }
                    } else {
                        self.run_core_type_builtin(invocant, &name, args)?
                    };
                    if tail_call {
                        return Err(RuntimeError::return_signal(result));
                    }
                    return Ok(result);
                }
                Some(DeferralEntry::MixinRole { name, after }) => {
                    let (invocant, args) = {
                        let frame = &mut self.dispatch.method_dispatch_stack[frame_idx];
                        frame.remaining.remove(0);
                        if let Some(new_args) = override_args.take() {
                            frame.args = new_args;
                        }
                        (frame.invocant.clone(), frame.args.clone())
                    };
                    let Some(result) = self.dispatch_mixin_role_walk(
                        &invocant,
                        &name,
                        args,
                        None,
                        MixinRoles::After(&after),
                    ) else {
                        // None of those roles takes these arguments: the
                        // entries after this one do.
                        return self.dispatch_next_candidate(func_name, None, tail_call);
                    };
                    let result = result?;
                    if tail_call {
                        return Err(RuntimeError::return_signal(result));
                    }
                    return Ok(result);
                }
                Some(DeferralEntry::Redispatch { name }) => {
                    // The end of a multi DISPATCHER wrap chain: candidate
                    // selection has not happened yet, so re-dispatch the
                    // multi on the frame's current invocant and args (a
                    // wrapper's `callwith` may have replaced both).
                    let (invocant, args) = {
                        let frame = &mut self.dispatch.method_dispatch_stack[frame_idx];
                        frame.remaining.remove(0);
                        if let Some(new_args) = override_args {
                            if frame.in_wrapper {
                                let mut it = new_args.into_iter();
                                if let Some(invocant) = it.next() {
                                    frame.invocant = invocant;
                                }
                                frame.args = it.collect();
                            } else {
                                frame.args = new_args;
                            }
                        }
                        frame.in_wrapper = false;
                        (frame.invocant.clone(), frame.args.clone())
                    };
                    if !is_override
                        && let Some(sources) = self.dispatch.method_dispatch_stack[frame_idx]
                            .arg_sources
                            .clone()
                    {
                        self.dispatch.set_pending_call_arg_sources(Some(sources));
                    }
                    let result = self.redispatch_after_dispatcher_wrap(invocant, &name, args)?;
                    if tail_call {
                        return Err(RuntimeError::return_signal(result));
                    }
                    return Ok(result);
                }
                Some(DeferralEntry::Proto { class, name, .. }) => {
                    let (invocant, args) = {
                        let frame = &mut self.dispatch.method_dispatch_stack[frame_idx];
                        frame.remaining.remove(0);
                        if let Some(new_args) = override_args {
                            frame.args = new_args;
                        }
                        (frame.invocant.clone(), frame.args.clone())
                    };
                    let result = self
                        .run_proto_from_class(&invocant, class.as_str(), &name, &args)
                        .unwrap_or(Ok(Value::NIL))?;
                    if tail_call {
                        return Err(RuntimeError::return_signal(result));
                    }
                    return Ok(result);
                }
                Some(DeferralEntry::Candidate { .. }) => {}
            }
            if let Some(result) =
                self.autothread_next_candidate(frame_idx, func_name, &override_args)?
            {
                if tail_call {
                    return Err(RuntimeError::return_signal(result));
                }
                return Ok(result);
            }
            let (
                receiver_class,
                invocant,
                mut call_args,
                owner_class,
                mut method_def,
                rw_params,
                came_from_wrapper,
                frame_wrap_arg_sources,
            ) = {
                let record_invocant = self.frame_invocant();
                let frame = &mut self.dispatch.method_dispatch_stack[frame_idx];
                let entry = frame.remaining.first().cloned().expect(
                    "ADR-0019 E9b-2: the match above only falls through here for a Candidate",
                );
                let DeferralEntry::Candidate {
                    owner: owner_sym,
                    def: method_def,
                    ..
                } = entry
                else {
                    unreachable!(
                        "ADR-0019 E9b-2: the match above only falls through here for a Candidate"
                    )
                };
                let owner_class = owner_sym.resolve();
                let method_def: std::sync::Arc<crate::runtime::MethodDef> = method_def;
                frame.remaining.remove(0);
                let rw_params = frame.rw_params.clone();
                let frame_wrap_arg_sources = frame.arg_sources.clone();
                // ADR-0019 E9b-2: whether the code CURRENTLY executing (the
                // thing whose callsame/callwith call reached this Candidate)
                // is a wrapper block rather than a real method body — reached
                // either directly from the caller's single outermost wrapper
                // (chain.len() == 1, so no `Wrapper` entry ever ran), from
                // the `Wrapper` advance leg above, or NOT at all when a plain
                // candidate's own nextsame/nextwith lands here in the
                // ordinary (non-wrap) MRO tail.
                let came_from_wrapper = frame.in_wrapper;
                // Use the current `self` from the environment instead of the stale
                // frame invocant.  The method body may have mutated attributes
                // (e.g. `$.tracker ~= "bar,"`) before calling callsame/callwith,
                // so the frame's snapshot is outdated.
                //
                // ADR-0019 E9b-2 exception: when `came_from_wrapper`, the
                // CURRENT execution context is a wrapper BLOCK, not this
                // candidate's own method body, so `self.env`'s "self"
                // binding (if any) is leftover from the wrapper closure's
                // lexical capture (e.g. OO::Monitors' wrapper closes over
                // `add_method`'s own `self`, the HOW instance), not the true
                // invocant — using it here dispatched `bump()` against the
                // HOW and died "no such attribute '$!n'". `frame.invocant`
                // is the correct, stable value (kept live via the shared
                // attribute cell, so there is no staleness to guard against
                // on this leg).
                let base_invocant = if came_from_wrapper {
                    frame.invocant.clone()
                } else {
                    // The dispatch frame's own invocant is the fallback.
                    record_invocant.unwrap_or_else(|| frame.invocant.clone())
                };
                // `callwith`'s args are invocant-INCLUSIVE (element 0 is the
                // new SELF) exactly when the caller is a wrapper block —
                // mirrors the `Wrapper` advance leg's own split above
                // (S06-advanced/dispatching.t "Args to callwith in
                // wrapper/multi are used by enclosing multi and method
                // dispatch").
                let (current_invocant, call_args) = match override_args {
                    Some(new_args) if came_from_wrapper => {
                        let mut it = new_args.into_iter();
                        let inv = it.next().unwrap_or_else(|| base_invocant.clone());
                        (inv, it.collect::<Vec<_>>())
                    }
                    Some(new_args) => (base_invocant, new_args),
                    None => (base_invocant, frame.args.clone()),
                };
                frame.args = call_args.clone();
                frame.invocant = current_invocant.clone();
                frame.in_wrapper = false;
                (
                    frame.receiver_class.clone(),
                    current_invocant,
                    call_args,
                    owner_class,
                    method_def,
                    rw_params,
                    came_from_wrapper,
                    frame_wrap_arg_sources,
                )
            };
            // §B: compile the next MRO candidate on-demand if it has no compiled code
            // (a runtime-added / not-yet-compiled body), so the dispatch below runs it
            // compiled rather than tree-walked — the non-delegation tree-walk arm of
            // `forward_resolved_delegation` was deleted (#3680). Delegation forwarders
            // keep their synthesized empty body uncompiled.
            if method_def.compiled_code.is_none() && method_def.delegation.is_none() {
                let dist = self.module.resolve_package_distribution(&owner_class);
                crate::runtime::accessors_resolve::compile_method_def_in_place_with_dist(std::sync::Arc::make_mut(&mut method_def), &owner_class, dist);
            }
            // ADR-0019 E9b-2: a candidate freshly reached right after a
            // Wrapper group (the former by-name "original" re-entry, or a
            // lazily mid-MRO-spliced wrapped parent) restores the wrap's TRUE
            // outer call-site arg sources directly, instead of the rw_params
            // synthetic self-referential handoff name below — an `is rw`
            // parameter must still write back to the CALLER's variable, not a
            // synthetic name (`t/wrap-invocant-arg-source.t` test E). When the
            // frame carries no wrap arg sources (an ordinary non-wrap
            // nextsame/callsame chain, or a mid-MRO wrap whose winner wasn't
            // itself wrapped), fall back to the pre-existing rw_params
            // chain-forwarding dance unchanged.
            let use_wrap_sources =
                came_from_wrapper && frame_wrap_arg_sources.is_some() && !is_override;
            let mut have_rw_source = false;
            if use_wrap_sources {
                self.dispatch.set_pending_call_arg_sources(frame_wrap_arg_sources);
            } else {
                // nextsame/callsame+rw chaining for methods (§D capstone): the stored
                // method args are plain values (no varref), so without an arg source the
                // next candidate's `is rw` param dies with X::Parameter::RW. Forward the
                // first candidate's CURRENT rw value and name the FIRST candidate's param
                // as the source, so the next candidate writes back into it (env-only, all
                // method candidates run via the interpreter) and the first candidate's own
                // exit writeback then propagates the chained result to the caller.
                let mut rw_sources: Vec<Option<String>> = Vec::new();
                if !rw_params.is_empty() && !is_override {
                    rw_sources = vec![None; call_args.len()];
                    for (pos, first_param) in &rw_params {
                        // An argument that is the caller's container needs no
                        // name to write back to.
                        if call_args.get(*pos).is_none_or(Value::is_container_ref) {
                            continue;
                        }
                        if let Some(cur) = self.first_candidate_rw_value(first_param) {
                            call_args[*pos] = crate::runtime::types::unwrap_varref_value(cur);
                        }
                        rw_sources[*pos] = Some(first_param.clone());
                        have_rw_source = true;
                    }
                }
                if have_rw_source {
                    self.dispatch.set_pending_call_arg_sources(Some(rw_sources));
                }
            }
            // A candidate whose match runs a predicate joined the frame
            // unmatched: match it now, against the arguments it is called
            // with, and defer past it when it does not bind (#20076).
            // A match made here lets the candidate's bind trust it.
            let deferral_matched = self.types.deferral_match_runs_predicate(&method_def);
            if deferral_matched
                && !self.deferred_method_candidate_binds(
                    &receiver_class,
                    &method_def,
                    &call_args,
                    &invocant,
                )?
            {
                self.dispatch.set_pending_call_arg_sources(None);
                return self.dispatch_next_candidate(func_name, None, tail_call);
            }
            // The first method candidate runs as compiled bytecode (VM slots), so
            // its exit flush reads its rw-param slot. Capture its frame code now to
            // write the chain's final value into that slot after the redispatch.
            let caller_code = self.current_code;
            // §B: run the next MRO candidate as compiled bytecode (`call_compiled_method`)
            // when it has compiled code (always, after the on-demand compile above,
            // except a delegation forwarder). Both leave the active
            // `method_dispatch_stack` frame in place (neither pushes a new one), so a
            // further `nextsame`/`callsame` inside the candidate continues this same MRO
            // chain. Methods without compiled code (a delegation forwarder)
            // keep the interpreter path.
            let method_name_for_dispatch = self
                .dispatch
                .samewith_context_stack
                .last()
                .map(|ctx| ctx.name.clone())
                .unwrap_or_default();
            let empty_fns = crate::opcode::CompiledFns::default();
            let fns_ref = method_def.compiled_fns.as_deref().unwrap_or(&empty_fns);
            let dispatch_result = match invocant.view() {
                ValueView::Instance {
                    class_name,
                    attributes,
                    id: target_id,
                } => {
                    if let Some(cc) = method_def.compiled_code.clone() {
                        let owner_sym = crate::symbol::Symbol::intern(&owner_class);
                        let method_sym = crate::symbol::Symbol::intern(&method_name_for_dispatch);
                        // ADR-12875 D4: the candidate's planned frame, unless
                        // an argument's writeback source rides along this call.
                        let planned = if use_wrap_sources || have_rw_source {
                            Err(call_args)
                        } else {
                            self.try_deferred_call_plan(
                                &receiver_class,
                                owner_sym,
                                method_sym,
                                &method_def,
                                &invocant,
                                call_args,
                            )
                        };
                        match planned {
                            Ok(result) => result,
                            Err(call_args) => self.call_compiled_method(
                                &receiver_class,
                                owner_sym,
                                method_sym,
                                &method_def,
                                &cc,
                                crate::vm::vm_method_call_attrs::CallAttrs::Cell(&attributes),
                                call_args,
                                Some(invocant.clone()),
                                fns_ref,
                                deferral_matched,
                            ),
                        }
                        .map(|(result, reconciled)| {
                            // Commit only an adjusted (`:=`-recovered) snapshot, exactly
                            // like `dispatch_compiled_method`: an unadjusted run already
                            // mutated the shared attribute cell in place, so writing the
                            // baseline snapshot back would clobber it (e.g. a parent
                            // `callsame` candidate's `self.x ~= ...`).
                            let new_inv = if let Some(updated) = reconciled {
                                Value::write_back_sharing(
                                    &attributes,
                                    class_name,
                                    updated,
                                    target_id,
                                )
                            } else {
                                invocant.clone()
                            };
                            (result, Some(new_inv))
                        })
                    } else {
                        self.forward_resolved_delegation(
                            &receiver_class,
                            &owner_class,
                            std::sync::Arc::unwrap_or_clone(method_def),
                            attributes.to_map(),
                            call_args,
                            Some(invocant.clone()),
                        )
                        .map(|(result, updated)| {
                            (
                                result,
                                Some(Value::write_back_sharing(
                                    &attributes,
                                    class_name,
                                    updated,
                                    target_id,
                                )),
                            )
                        })
                    }
                }
                _ => {
                    if let Some(cc) = method_def.compiled_code.clone() {
                        self.call_compiled_method(
                            &receiver_class,
                            crate::symbol::Symbol::intern(&owner_class),
                            crate::symbol::Symbol::intern(&method_name_for_dispatch),
                            &method_def,
                            &cc,
                            crate::vm::vm_method_call_attrs::CallAttrs::Empty,
                            call_args,
                            Some(invocant.clone()),
                            fns_ref,
                            deferral_matched,
                        )
                        .map(|(result, _)| (result, None))
                    } else {
                        self.forward_resolved_delegation(
                            &receiver_class,
                            &owner_class,
                            std::sync::Arc::unwrap_or_clone(method_def),
                            AttrMap::new(),
                            call_args,
                            Some(invocant.clone()),
                        )
                        .map(|(result, _)| (result, None))
                    }
                }
            };
            if use_wrap_sources || have_rw_source {
                self.dispatch.set_pending_call_arg_sources(None);
            }
            let (result, updated_invocant) = dispatch_result?;
            // Write the chain's final value (now in env under each first-candidate
            // param name) back into the first (compiled) candidate's VM local slot
            // so its exit flush propagates it instead of its own pre-nextsame value.
            // ADR-0019 E9b-2: skipped for `use_wrap_sources` — that path
            // mirrors the deleted by-name "original" re-entry, which never
            // ran this rw_params-specific chain-forwarding dance either (the
            // wrap's own arg_sources already routed the writeback through the
            // TRUE call-site variable name, not a synthetic per-candidate one).
            if !use_wrap_sources && caller_code != 0 && have_rw_source {
                // SAFETY: caller_code is the address of the CompiledCode of the
                // first (compiled) method candidate, the live ancestor frame
                // currently executing this nextsame/callsame.
                let code = unsafe { &*(caller_code as *const crate::opcode::CompiledCode) };
                for (_pos, first_param) in &rw_params {
                    if let Some(slot) = code.locals.iter().position(|n| n == first_param)
                        && let Some(val) = self.env.get(first_param).cloned()
                    {
                        self.locals[slot] = val;
                    }
                }
            }
            if let Some(new_invocant) = updated_invocant
                && let Some(frame) = self.dispatch.method_dispatch_stack.get_mut(frame_idx)
            {
                frame.invocant = new_invocant;
            }
            if tail_call {
                return Err(RuntimeError::return_signal(result));
            }
            return Ok(result);
        }
        // Try multi dispatch stack — only when it is genuinely the innermost
        // context. Exhaustion semantics stay per-family: an exhausted wrap or
        // method frame does not fall through to an unrelated outer multi.
        if innermost == Some(DispatchFrameKind::Multi)
            && let Some((_name, mut candidates, orig_args, rw_params, dispatch_token)) =
                self.dispatch.multi_dispatch_stack.last().cloned()
        {
            let is_override = override_args.is_some();
            if is_override {
                candidates.note_replaced_args(&orig_args);
            }
            // Kept for the native-base fallback at the exhaustion point below,
            // which needs the override args after `call_args` consumes them.
            let mut call_args = override_args.unwrap_or(orig_args);
            // nextsame/callsame+rw chaining (§D capstone): forward each scalar rw
            // param's CURRENT value (it was mutated by the first candidate's body
            // before it called nextsame) to the next candidate, and record the
            // caller source + first candidate slot so the chain's final value is
            // written back into the first (compiled) candidate's VM local slot —
            // its exit flush reads that slot, so without this the first
            // candidate's own pre-nextsame value clobbers the chained result.
            let caller_code = self.current_code;
            let mut rw_writebacks: Vec<(String, String)> = Vec::new();
            let mut rw_sources: Vec<Option<String>> = Vec::new();
            let mut have_rw_source = false;
            if !rw_params.is_empty() && !is_override {
                rw_sources = vec![None; call_args.len()];
                for (pos, first_param) in &rw_params {
                    let Some(arg) = call_args.get(*pos).cloned() else {
                        continue;
                    };
                    let caller_source =
                        crate::runtime::types::indexed_varref_from_value(&arg).map(|(n, _, _)| n);
                    // The first candidate's live (body-mutated) param value.
                    // A param bound to the caller's own container (ADR-19693
                    // D1) hands that container on: the next candidate binds
                    // and writes the same cell, so there is nothing to copy
                    // back into the first candidate's slot afterwards (a
                    // by-name read of the caller's variable from here can be
                    // a stale copy of it).
                    let mut shares_cell = false;
                    if let Some(cur) = self.first_candidate_rw_value(first_param) {
                        shares_cell = cur.is_container_ref();
                        call_args[*pos] =
                            match crate::runtime::types::indexed_varref_from_value(&arg) {
                                Some((name, _, index)) => {
                                    crate::runtime::types::make_varref_value(name, cur, index)
                                }
                                None => cur,
                            };
                    }
                    if let Some(src) = caller_source {
                        if *pos < rw_sources.len() {
                            rw_sources[*pos] = Some(src.clone());
                        }
                        if !shares_cell {
                            rw_writebacks.push((src, first_param.clone()));
                        }
                        have_rw_source = true;
                    }
                }
            }
            if !is_override {
                self.hand_on_term_containers(&_name, &candidates, &mut call_args);
            }
            // `idx` is the candidate's absolute index in the shared list
            // (#8727), which is what `advanced_past` below consumes.
            let matched = self.next_multi_candidate(&candidates, &call_args)?;
            let Some((idx, next_def, accepted)) = matched else {
                // Core infix operators are implicit final candidates: they do
                // not occur in `candidates`, but `callsame` from a user
                // `infix:<op>` must still reach them.
                let native_op = native_infix_next_candidate(&_name, &call_args)
                    .or_else(|| self.native_prefix_next_candidate(&_name, &call_args))
                    .or_else(|| self.native_subscript_next_candidate(&_name, &call_args));
                if let Some(result) = native_op {
                    let result = result?;
                    // It was the last one: a second `callsame` finds none.
                    if let Some(frame) = self.dispatch.multi_dispatch_stack.last_mut() {
                        frame.0 = String::new();
                    }
                    if tail_call {
                        return Err(RuntimeError::return_signal(result));
                    }
                    return Ok(result);
                }
                // No candidate matches — return Nil (nowhere to defer to)
                if tail_call {
                    return Err(RuntimeError::return_signal(Value::NIL));
                }
                return Ok(Value::NIL);
            };
            let remaining = candidates.advanced_past(idx);
            let stack_len = self.dispatch.multi_dispatch_stack.len();
            // Keep rw_params fixed: it always identifies the FIRST candidate's
            // slots, even as the chain advances through later candidates.
            self.dispatch.multi_dispatch_stack[stack_len - 1] = (
                _name,
                remaining,
                call_args.clone(),
                rw_params,
                dispatch_token,
            );
            if have_rw_source {
                self.dispatch.set_pending_call_arg_sources(Some(rw_sources));
            }
            // Run the next candidate as bytecode — the body the declaration plan
            // compiled, or one on-the-fly compile memoized per candidate — instead
            // of recompiling `next_def.body` on every deferral (ADR-0019 C6d-1).
            //
            // Deliberately NOT `compile_and_call_function_def`: that entry pushes a
            // fresh multi-dispatch frame for the name, and this deferral chain
            // *owns* the frame it just advanced above. Re-pushing it restarts the
            // chain at the first candidate, so the next `nextsame` defers to the
            // same candidate forever (stack overflow in
            // `t/multi-where-otf-dispatch.t`). It also must not push a samewith
            // context, matching the interpreter entry this replaces.
            let result = if let Some(code) = next_def.dispatchee() {
                // An `add_dispatchee` code value runs as itself (#10929).
                self.vm_call_on_value(code.clone(), call_args.clone(), None)
            } else {
                let cf = match next_def.compiled_fn() {
                    Some(compiled) => std::sync::Arc::clone(compiled),
                    None => self.otf_compile_function_def(&next_def),
                };
                // Prefer the candidate's own nested-sub table over an empty one
                // (ADR-0019 C6e-3c) — this deferral chain owns no `CompiledFns` of
                // its own to offer.
                let empty_fns = crate::opcode::CompiledFns::default();
                let fns = cf.compiled_fns.as_deref().unwrap_or(&empty_fns);
                // The match above just ran this candidate's `where` clauses and
                // subset predicates against `call_args`: the bind trusts that
                // verdict, as a resolved winner's does, so a `where` runs once
                // per deferral, as in rakudo (#20064).
                let trusted = accepted
                    && next_def.param_defs.iter().any(|pd| self.types.param_runs_constraint_predicate(pd));
                self.call_compiled_function_named(
                    &cf,
                    call_args.clone(),
                    fns,
                    next_def.package,
                    next_def.name,
                    &crate::runtime::call_site::CallSite::none().trusting_constraints(trusted),
                )
            };
            if have_rw_source {
                self.dispatch.set_pending_call_arg_sources(None);
            }
            let result = result?;
            // Write the chain's final value (now in env under each caller source)
            // back into the first candidate's VM local slot so its exit flush
            // propagates it instead of its own pre-nextsame value.
            if !rw_writebacks.is_empty() {
                // SAFETY: caller_code is the address of the CompiledCode of the
                // first (compiled) candidate, which is the live ancestor frame
                // currently executing this nextsame/callsame.
                let code = (caller_code != 0)
                    .then(|| unsafe { &*(caller_code as *const crate::opcode::CompiledCode) });
                for (caller_source, first_param) in &rw_writebacks {
                    let Some(val) = self.env.get(caller_source).cloned() else {
                        continue;
                    };
                    // Update the first candidate's param both as a VM local slot
                    // (its exit flush reads the slot) and in env (a callsame body
                    // that resumes after the redispatch may read the param by
                    // name), so the chain's final value survives both routes.
                    if let Some(code) = code
                        && let Some(slot) = code.locals.iter().position(|n| n == first_param)
                    {
                        self.locals[slot] = val.clone();
                    }
                    self.env.insert(first_param.clone(), val);
                }
            }
            if tail_call {
                return Err(RuntimeError::return_signal(result));
            }
            return Ok(result);
        }
        // A metamodel-HOW method (user subclass of Metamodel::ClassHOW /
        // Metamodel::GrammarHOW) with no user MRO frame at all: the native
        // metamodel implementation is the next (and last) candidate.
        if let Some(res) = self.native_metamodel_base_no_frame(override_args.clone()) {
            let result = res?;
            if tail_call {
                return Err(RuntimeError::return_signal(result));
            }
            return Ok(result);
        }
        // Fallback: if we are inside a `new` method and nextsame/callsame/
        // nextwith/callwith is called, dispatch to the built-in Mu.new (i.e.,
        // bless) on the current invocant. In Raku, Mu.new(*%attrinit) is
        // always the base candidate in the MRO for `new`. Check both
        // routine_stack (VM path) and samewith_context_stack (interpreter
        // path). `nextsame`/`callsame` (override_args is None) implicitly
        // forward the ORIGINAL call's args rather than an empty list — read
        // them off the method dispatch frame / samewith context, mirroring
        // `native_array_storage_base`'s same fallback for a
        // no-frame single compiled method.
        if matches!(func_name, "nextsame" | "callsame" | "nextwith" | "callwith") {
            let in_new = self
                .routine_stack
                .last()
                .is_some_and(|frame| frame.name == crate::sym!("new"))
                || self
                    .dispatch
                    .samewith_context_stack
                    .last()
                    .is_some_and(|ctx| ctx.name == "new");
            if in_new && let Some(invocant) = self.frame_invocant() {
                let call_args = match override_args {
                    Some(args) => args,
                    None => self
                        .dispatch
                        .method_dispatch_stack
                        .last()
                        .map(|f| f.args.clone())
                        .or_else(|| {
                            self.dispatch
                                .samewith_context_stack
                                .last()
                                .and_then(|c| c.args.as_deref().map(<[Value]>::to_vec))
                        })
                        .unwrap_or_default(),
                };
                // The nearest builtin ancestor's native constructor is the next
                // MRO candidate *before* `Mu.new`/`bless` (`class LoggedVersion
                // is Version { method new(|c) { nextsame } }`).
                if let Some(res) = self.native_builtin_new_base(&invocant, &call_args) {
                    let result = res?;
                    if tail_call {
                        return Err(RuntimeError::return_signal(result));
                    }
                    return Ok(result);
                }
                let result = self.call_method_with_values(invocant, "bless", call_args)?;
                if tail_call {
                    return Err(RuntimeError::return_signal(result));
                }
                return Ok(result);
            }
        }
        // If we're inside a method but there's simply no next candidate in the MRO,
        // return Nil (this is the Raku behavior for callsame/callwith at the end of
        // the MRO).  Plain subs without multi dispatch should still throw.
        // ADR-0019 E9b-2: the `wrap_chain_exhausted` bool (#6349) is retired — a
        // wrapped method now always has a `method_dispatch_stack` frame, so its
        // exhaustion is already handled by the Method branch above.
        if !self.types.method_class_stack.is_empty() {
            if tail_call {
                return Err(RuntimeError::return_signal(Value::NIL));
            }
            return Ok(Value::NIL);
        }
        // A named method called as a function (`$m($obj)`) that no class declares
        // under its name has nothing to defer to.
        if self.in_empty_dispatcher() {
            if tail_call {
                return Err(RuntimeError::return_signal(Value::NIL));
            }
            return Ok(Value::NIL);
        }
        // Not in any dispatch context
        Err(no_dispatcher_error(func_name))
    }

    /// The method candidate `def` of `owner` as a routine taking the invocant
    /// first, as `nextcallee` hands it out.
    // Cost: O(1) after the candidate's first use (its signature is shared).
    fn nextcallee_method_callable(
        &mut self,
        owner: Symbol,
        def: &std::sync::Arc<MethodDef>,
        method_name: &str,
    ) -> Value {
        self.note_nextcallee_candidate(owner, def);
        // Shared per candidate, so the value call compiles the body once
        // rather than on every `nextcallee` (#12875).
        let (params, callable_param_defs) = self.nextcallee_method_signature(owner, def);
        let mut data = Value::sub_data_for_routine(
            owner,
            Symbol::intern(method_name),
            params,
            callable_param_defs,
            def.body.clone(),
            def.is_rw,
            self.env.clone(),
            None,
            Vec::new(),
        );
        // The callee runs the candidate's own compiled body, as a direct
        // dispatch or `.^find_method` would. Compiling its AST on the fly
        // instead compiles it in the unit of whoever called `nextcallee`, so
        // a routine the candidate's module imports was invisible there
        // (#19172: Red's `ScopedDriver.prepare` reaching `Red::Driver.prepare`,
        // which calls the imported `protected-row-query`). The source file
        // makes the call enter the candidate's unit and its backtrace frame
        // name the declaring file.
        if let Some(code) = &def.compiled_code {
            data.compiled_code = Some(code.clone());
            data.compiled_fns = Some(def.compiled_fns.clone().unwrap_or_default());
        }
        data.source_file = def.source_file.as_deref().map(Symbol::intern);
        // An `is raw` candidate hands back its container through the callee
        // too (`my \r := nextcallee()(self, |c)`), as through a direct call.
        data.is_raw = def.is_raw;
        // It is a Method, of the class that declares it.
        data.env.insert_sym(crate::symbol::wk::callable_type(), Value::str_from("Method"));
        Value::sub_value(crate::gc::Gc::new(data))
    }

    pub(super) fn builtin_nextcallee(&mut self) -> Result<Value, RuntimeError> {
        // ADR-0019 E9b-0: resolve to the innermost live dispatch context, same
        // as dispatch_next_candidate/builtin_lastcall.
        self.refuse_eval_mainline_redispatch("nextcallee")?;
        self.materialize_pending_method_dispatch()?;
        let innermost = self.dispatch.innermost_dispatch_stack();
        // Check wrap dispatch stack first (wrapper chains) — only when it is
        // genuinely the innermost context.
        if innermost == Some(DispatchFrameKind::Wrap)
            && let Some(frame) = self.dispatch.wrap_dispatch_stack.last_mut()
        {
            if let Some(next) = frame.remaining.first().cloned() {
                frame.remaining.remove(0);
                // The wrappee returned by nextcallee is the inner code object
                // itself: calling it must run it directly, never re-enter the
                // wrap chain (which would recurse into the wrapper forever).
                if let crate::value::ValueView::Sub(data) = next.view() {
                    let mut direct = crate::value::SubData::clone(&data);
                    direct.is_direct_code = true;
                    return Ok(Value::sub_value(crate::gc::Gc::new(direct)));
                }
                return Ok(next);
            }
            return Ok(Value::NIL);
        }
        // Method dispatch: hand back the next candidate in the MRO deferral
        // frame as a callable, the same way the multi branch below does for a
        // multi's candidate list. `nextcallee` differs from `nextsame` in that
        // the caller supplies the invocant explicitly (`nextone(self, $key)`),
        // so the candidate is returned as a plain routine value.
        if innermost == Some(DispatchFrameKind::Method) {
            // The callee is a candidate itself, so an ancestor's proto body
            // is not run for it.
            if let Some(frame) = self.dispatch.method_dispatch_stack.last_mut() {
                frame.take_candidates_from_protos();
            }
            self.choose_unmatched_parent_multi()?;
            let method_name = self
                .dispatch
                .samewith_context_stack
                .last()
                .map(|c| c.name.clone())
                .unwrap_or_default();
            if let Some(frame) = self.dispatch.method_dispatch_stack.last_mut()
                && let Some(DeferralEntry::Candidate { owner, def, .. }) =
                    frame.remaining.first().cloned()
            {
                frame.remaining.remove(0);
                let receiver_class = frame.receiver_class.clone();
                let rest = frame.remaining.clone();
                let candidate = self.nextcallee_method_callable(owner, &def, &method_name);
                // The callee continues with the candidates after this one,
                // wherever it is called from (`nextcallee_chain`).
                let mut chain = Vec::with_capacity(rest.len());
                for entry in rest {
                    match entry {
                        DeferralEntry::Candidate { owner, def, unmatched, .. } => {
                            let callable = self.nextcallee_method_callable(owner, &def, &method_name);
                            chain.push((callable, unmatched));
                        }
                        DeferralEntry::Wrapper(callable) => chain.push((callable, false)),
                        _ => break,
                    }
                }
                // Each later candidate is itself a continuation of the ones
                // after it, built from the end of the chain.
                let mut rest: Vec<Value> = Vec::new();
                for (later, unmatched) in chain.into_iter().rev() {
                    rest = vec![self.nextcallee_with_chain(later, unmatched, &receiver_class, rest)];
                }
                return Ok(self.nextcallee_with_chain(candidate, false, &receiver_class, rest));
            }
            // Inside a candidate a `nextcallee` continuation runs, the rest of
            // its chain is continuations already (`nextcallee_chain`): the
            // next one is the callee.
            if let Some(frame) = self.dispatch.method_dispatch_stack.last_mut()
                && !frame.in_wrapper
                && let Some(DeferralEntry::Wrapper(next)) = frame.remaining.first().cloned()
            {
                frame.remaining.remove(0);
                return Ok(next);
            }
            // The end of a multi DISPATCHER wrap chain: hand back a callable
            // that re-dispatches the multi on the invocant and args it is
            // given (#11701), as `callsame` does with the frame's own.
            if let Some(frame) = self.dispatch.method_dispatch_stack.last_mut()
                && let Some(DeferralEntry::Redispatch { name }) = frame.remaining.first().cloned()
            {
                frame.remaining.remove(0);
                frame.in_wrapper = false;
                if let Some(callee) = self.dispatcher_redispatch_callee(&name) {
                    return Ok(callee);
                }
            }
            // A role mixed into a value: the older roles' method, or the
            // value's own.
            let mixin_next = self
                .dispatch
                .method_dispatch_stack
                .last()
                .and_then(|frame| match frame.remaining.first()? {
                    DeferralEntry::MixinRole { name, after } => {
                        Some((name.clone(), after.clone()))
                    }
                    DeferralEntry::Native {
                        name,
                        base: NativeBase::Value,
                    } if frame.invocant.is_mixin_value() => Some((name.clone(), String::new())),
                    _ => None,
                });
            if let Some((name, after)) = mixin_next
                && let Some(callee) = self.mixin_next_callee(&name, &after)
            {
                if let Some(frame) = self.dispatch.method_dispatch_stack.last_mut() {
                    frame.remaining.remove(0);
                }
                return Ok(callee);
            }
            // The built-in method a subclass of a built-in type inherits: its
            // method object, which runs the built-in on the invocant it is
            // given without re-dispatching to the override (ADR-11276 slice 4).
            if let Some(frame) = self.dispatch.method_dispatch_stack.last_mut()
                && let Some(DeferralEntry::Native {
                    name,
                    base: NativeBase::BuiltinAncestor,
                }) = frame.remaining.first().cloned()
            {
                frame.remaining.remove(0);
                let receiver_class = frame.receiver_class.clone();
                let mro = self.types.class_mro(&receiver_class);
                if let Some(owner) = crate::runtime::resolution_method_rank::builtin_method_level(&mro, &name).map(|i| mro[i]) {
                    return Ok(self.make_native_method_object(&name, owner.as_str()));
                }
            }
            // MRO exhausted: the native base candidate. For the subscript
            // protocol on a container subclass that is an element `Proxy` —
            // see `runtime::container_element_proxy` for why it must be one.
            if let Some(base) = self.container_element_base_callee() {
                return Ok(base);
            }
            return Ok(Value::NIL);
        }
        if innermost != Some(DispatchFrameKind::Multi) {
            // A method that overrides nothing, as in `dispatch_next_candidate`.
            if !self.types.method_class_stack.is_empty() || self.in_empty_dispatcher() {
                return Ok(Value::NIL);
            }
            return Err(no_dispatcher_error("nextcallee"));
        }
        // Check multi dispatch stack
        let Some((_name, candidates, orig_args, rw_params, dispatch_token)) =
            self.dispatch.multi_dispatch_stack.last().cloned()
        else {
            return Ok(Value::NIL);
        };
        // Find the first candidate that matches the original arguments,
        // mirroring the behavior of dispatch_next_candidate/callsame.
        // This ensures nextcallee returns the candidate that callsame would
        // have dispatched to, skipping non-matching candidates.
        let matched = self.next_multi_candidate(&candidates, &orig_args)?;
        let Some((idx, next_def, _)) = matched else {
            // A `multi method` whose candidate list is exhausted falls back to
            // the same native base candidate the single-method branch above
            // uses (`AccountableBagHash`'s `multi method AT-KEY`).
            if let Some(base) = self.container_element_base_callee() {
                return Ok(base);
            }
            // Behind the last user candidate of an operator is the built-in.
            if crate::runtime::lexical_imports::extends_builtin_operator(&_name) {
                return Ok(self.core_routine_sub(&_name));
            }
            return Ok(Value::NIL);
        };
        // Remove this candidate and all before it from the remaining list
        let remaining = candidates.advanced_past(idx);
        let stack_len = self.dispatch.multi_dispatch_stack.len();
        self.dispatch.multi_dispatch_stack[stack_len - 1] =
            (_name, remaining, orig_args, rw_params, dispatch_token);
        // Return as a callable Sub value
        if let Some(code) = next_def.dispatchee() {
            return Ok(code.clone());
        }
        Ok(Value::make_sub_for_routine(
            next_def.package,
            next_def.name,
            next_def.params.clone(),
            next_def.param_defs.clone(),
            next_def.body.clone(),
            next_def.is_rw,
            self.env.clone(),
            next_def.compiled_fn().cloned(),
        ))
    }
}

/// Return the built-in implementation of an infix operator for the final
/// leg of a `callsame` chain.  Core operators are not represented as
/// `FunctionDef`s in the multi-dispatch list, but Raku still exposes that
/// native candidate after a user-defined operator candidate.  Calling the
/// ordinary infix dispatcher here would select the user candidate again,
/// so use the pure native reduction implementation directly.
fn native_infix_next_candidate(
    name: &str,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    let op = name.strip_prefix("infix:<")?.strip_suffix('>')?;
    if args.len() != 2 {
        return None;
    }
    match crate::runtime::Interpreter::apply_reduction_op(op, &args[0], &args[1]) {
        Ok(value) => Some(Ok(value)),
        Err(error) if error.message.starts_with("Unsupported reduction operator:") => None,
        Err(error) => Some(Err(error)),
    }
}

pub(super) fn no_dispatcher_error(func_name: &str) -> RuntimeError {
    let mut attrs = HashMap::new();
    attrs.insert(
        "message".to_string(),
        Value::str(format!(
            "{func_name} is not in the dynamic scope of a dispatcher"
        )),
    );
    let msg = format!("{func_name} is not in the dynamic scope of a dispatcher");
    let ex = Value::make_instance(crate::sym!("X::NoDispatcher"), attrs);
    RuntimeError {
        exception: Some(Box::new(ex)),
        ..RuntimeError::new(msg)
    }
}

/// Whether `class` is one of the native handle classes, whose methods are
/// rows rather than `MethodDef`s: `IO::Handle`, `IO::CatHandle` and
/// `IO::ArgFiles`.
// Cost: O(1), a fixed-length string compare.
pub(crate) fn is_native_io_handle_class(class: &str) -> bool {
    matches!(class, "IO::Handle" | "IO::CatHandle" | "IO::ArgFiles")
}

/// `value` itself when it is a plain native handle instance (the inner
/// value of a mixin wrapper), else `None`.
// Cost: O(1).
fn plain_io_handle_instance(value: &Value) -> Option<Value> {
    match value.view() {
        ValueView::Instance { class_name, .. }
            if is_native_io_handle_class(class_name.as_str()) =>
        {
            Some(value.clone())
        }
        _ => None,
    }
}

/// A plain view (same cell) of an instance whose class is an `IO::*` handle
/// class with roles mixed in (`IO::Handle+{R}`, `IO::CatHandle+{R}`): the
/// view has the base class, without the mixin. `None` for anything else.
// Cost: O(1).
pub(crate) fn plain_io_handle_view(value: &Value) -> Option<Value> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = value.view()
    else {
        return None;
    };
    let name = class_name.as_str();
    let (base, _) = name.split_once("+{")?;
    base.starts_with("IO::").then(|| {
        Value::instance_sharing_cell(
            &attributes,
            Symbol::intern(base),
            attributes.instance_id(),
        )
    })
}

/// Re-tag an `Instance` produced by a builtin ancestor's native constructor
/// with the subclass the caller actually asked for. Native *scalar* results
/// (`Version`, `Int`, `Num`, ...) carry no class tag and pass through.
fn rebless_native_ctor_result(
    result: Value,
    builtin_class: Symbol,
    target_class_name: &str,
) -> Value {
    let ValueView::Instance {
        class_name,
        attributes,
        id,
    } = result.view()
    else {
        return result;
    };
    if class_name != builtin_class {
        return result;
    }
    let target = Symbol::intern(target_class_name);
    Value::instance_parts(
        target,
        crate::gc::Gc::new(crate::value::InstanceAttrs::new(
            target,
            attributes.to_map(),
            id,
            true,
        )),
        id,
    )
}

impl crate::runtime::dispatch_state::DispatchState {
    /// ADR-0019 E9b-0: `wrap_dispatch_stack`, `method_dispatch_stack`, and
    /// `multi_dispatch_stack` are independent stacks, each stamped with a
    /// shared monotonic `dispatch_token` at push time. `callsame`/`nextsame`/
    /// `lastcall`/`nextcallee` must resolve to the INNERMOST live dynamic
    /// dispatch context — the frame with the highest token among the three
    /// stacks' top frames — rather than a fixed wrap-then-method-then-multi
    /// search order, which lets an outer frame on one stack shadow a more
    /// recently pushed frame on a different stack (e.g. a method deferral
    /// nested inside a sub wrapper, or vice versa).
    fn innermost_dispatch_stack(&self) -> Option<DispatchFrameKind> {
        let mut best: Option<(u64, DispatchFrameKind)> = None;
        if let Some(frame) = self.wrap_dispatch_stack.last() {
            best = Some((frame.dispatch_token, DispatchFrameKind::Wrap));
        }
        if let Some(frame) = self.method_dispatch_stack.last()
            && best.is_none_or(|(t, _)| frame.dispatch_token > t)
        {
            best = Some((frame.dispatch_token, DispatchFrameKind::Method));
        }
        if let Some(entry) = self.multi_dispatch_stack.last()
            && best.is_none_or(|(t, _)| entry.4 > t)
        {
            best = Some((entry.4, DispatchFrameKind::Multi));
        }
        // The frame around an `EVAL` is no context of the code inside it.
        // Nor is one from before the method call in progress, a built-in's
        // that runs a block included.
        let floor = self.eval_dispatch_floor.max(self.method_dispatch_floor).unwrap_or(0);
        best.filter(|(token, _)| *token > floor).map(|(_, kind)| kind)
    }

    /// Record the innermost dynamic samewith context into `env` so a closure
    /// captured from it (today: a lazy `gather` body) can still redispatch.
    /// By the time the body is forced, the declaring routine's dynamic frame
    /// is gone, and the frame on top belongs to whichever routine forces it.
    /// `samewith` is lexical in Rakudo (it re-dispatches `&?ROUTINE`), so the
    /// gather's env carries it (`wk::samewith_lexical_name` and
    /// `wk::samewith_lexical_invocant`, the latter absent for a plain sub).
    pub(crate) fn capture_samewith_context_into(&self, env: &mut crate::env::Env) {
        let Some(ctx) = self.samewith_context_stack.last() else {
            return;
        };
        env.insert_sym(
            crate::symbol::wk::samewith_lexical_name(),
            // An anonymous routine has no name to re-dispatch by: the
            // callable itself is kept in the name's place.
            ctx.callable
                .clone()
                .unwrap_or_else(|| Value::str(ctx.name.to_string())),
        );
        if let Some(inv) = &ctx.invocant {
            env.insert_sym(crate::symbol::wk::samewith_lexical_invocant(), inv.clone());
        }
        if let Some(owner) = ctx.proto_method_owner {
            env.insert_sym(
                crate::symbol::wk::samewith_lexical_proto_owner(),
                Value::package(owner),
            );
        } else {
            env.remove_sym(crate::symbol::wk::samewith_lexical_proto_owner());
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// Re-dispatch to the same multi/method from the top with new arguments.
    /// Whether `method_name` on `invocant`'s class resolves only to non-multi
    /// candidates (and at least one exists). Raku's `samewith` re-calls such a
    /// routine with the invocant spelled out as the first argument, unlike a
    /// multi method, whose dispatcher supplies it.
    // Cost: O(m + c), m = MRO length, c = overloads of the name along the MRO.
    fn method_name_is_only_routine(&mut self, invocant: &Value, method_name: &str) -> bool {
        let class_name = crate::value::what_type_name(invocant);
        let bare = method_name.trim_start_matches('!');
        let mro = self.class_mro(&class_name);
        let mut found = false;
        for cn in mro.iter() {
            let overloads = self
                .registry()
                .get_method_overloads_with_role_fallback(cn.as_str(), bare);
            for def in overloads.into_iter().flatten() {
                if def.is_multi {
                    return false;
                }
                found = true;
            }
        }
        found
    }

    /// When a user BUILDALL/POPULATE/clone method (typically installed by a
    /// custom HOW's `add_method` — OO::Monitors) exhausts the user MRO via
    /// `callsame`/`nextsame`, provide the NATIVE Mu base behavior as the final
    /// candidate: the native build into the allocated object for
    /// BUILDALL/POPULATE, and the native attribute-copying clone for `clone`.
    ///
    /// `new` is the same shape and by far the most common one: `Mu.new
    /// (*%attrinit)` is always the final candidate of a user `method new`'s
    /// MRO, but mutsu implements it natively (`bless`), so it never appears
    /// among the `MethodDef` candidates. `push_method_dispatch_frame`'s
    /// `new_base_override` is what guarantees the frame this leg exhausts.
    /// Whether `invocant`'s class derives from a core type
    /// whose constructor accepts positionals. Its subclass's `new` defers to
    /// that native constructor rather than `Mu.new` (`dispatch_native_new`
    /// builds the payload).
    // Cost: O(m), m = the class's MRO length.
    fn package_has_native_ctor_base(&self, invocant: &Value) -> bool {
        let class_name = match invocant.view() {
            ValueView::Package(name) => name,
            ValueView::Instance { class_name, .. } => class_name,
            _ => return false,
        };
        let name = class_name.resolve();
        let mro = self.class_mro(&name);
        mro.iter()
            .skip(1)
            .any(|c| {
                *c == crate::sym!("Range")
                    || *c == crate::sym!("Pair")
                    || *c == crate::sym!("Seq")
                    // A QuantHash's `new` takes its elements positionally
                    // (Clifford's `class MultiVector is Mix` `callwith`s it).
                    || matches!(
                        c.as_str(),
                        "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash"
                    )
            })
            || crate::runtime::methods_object_dispatch_new::default_new_accepts_positionals(
                mro.get(1..).unwrap_or_default(),
            )
    }
}

impl crate::runtime::dispatch_state::DispatchState {
    /// Re-push the samewith context `env` captured (see
    /// [`crate::runtime::dispatch_state::DispatchState::capture_samewith_context_into`]) for the duration of a lazy
    /// `gather` body's execution, so `samewith` written in that body resolves
    /// to the routine the body was written in. Returns whether a frame was
    /// pushed; the caller must then `pop_captured_samewith_context`.
    ///
    /// Pushing (rather than consulting the env at the `samewith` call) keeps
    /// ordinary stack semantics: a routine *called from* the body pushes its
    /// own frame on top and its `samewith` still means itself.
    pub(crate) fn push_captured_samewith_context(&mut self, env: &crate::env::Env) -> bool {
        // Pre-interned keys: this runs on every gather pull (#19680).
        let Some(name) = env.get_sym(crate::symbol::wk::samewith_lexical_name()) else {
            return false;
        };
        if matches!(name.view(), ValueView::Sub(_)) {
            let callable = name.clone();
            self.push_samewith_callable_context(callable);
            return true;
        }
        let name = name.to_string_value();
        let invocant = env
            .get_sym(crate::symbol::wk::samewith_lexical_invocant())
            .cloned();
        self.push_samewith_context(&name, invocant, None);
        if let Some(context) = self.samewith_context_stack.last_mut() {
            context.proto_method_owner = match env
                .get_sym(crate::symbol::wk::samewith_lexical_proto_owner())
                .map(Value::view)
            {
                Some(ValueView::Package(owner)) => Some(owner),
                _ => None,
            };
        }
        true
    }

    /// Undo a [`Self::push_captured_samewith_context`] that returned `true`.
    pub(crate) fn pop_captured_samewith_context(&mut self, pushed: bool) {
        if pushed {
            self.pop_samewith_context();
        }
    }
}

/// Whether the source name a call site gives for an argument is that of a `$`
/// variable or a term: no topic, attribute, dynamic variable, array or hash,
/// named argument or name made up by the compiler.
// Cost: O(n), n = length of `source`.
fn names_plain_variable(source: &str) -> bool {
    source != "_"
        && source.starts_with(|c: char| c.is_alphabetic() || c == '_' || c == '\\')
        && !source.starts_with("__mutsu_")
        && !source.contains(['=', ':'])
}
