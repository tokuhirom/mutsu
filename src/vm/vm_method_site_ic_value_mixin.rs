//! Method calls on a value with one plain role mixed in (`(5 but R).m`,
//! #25721).
//!
//! A native value has no class a role could be composed into, so it stays a
//! `Mixin` around the value, and every call on it walked the whole method
//! funnel: it listed the mixed-in roles, looked the method up in each, asked
//! what the roles inherit from and built the frame's dispatch state, 20,000 to
//! 50,000 instructions for a method that returns a constant.
//!
//! What a call answers is a function of the role and the method as long as the
//! role is all that was mixed in ([`MixinOverrides::sole_role_shape`]). It is
//! decided once ([`Interpreter::decide_value_mixin`]) and remembered under
//! those two until the registry is next written:
//!
//! * a public attribute's accessor reads the composition's attribute cell;
//! * a method that returns a constant, `self` or one attribute is evaluated;
//! * a method that only works on its own locals, attributes and arguments
//!   runs in an ordinary method frame, entered straight away. Its body cannot
//!   tell the difference: it names nothing of the role's scope (`::?CLASS`, a
//!   type parameter, a `my` of the role body) and does not defer to the next
//!   candidate ([`works_on_own_frame`]);
//! * a pure built-in method the role does not supply is asked of the value
//!   itself.
//!
//! Everything else is remembered as undecided and keeps the full path, as do
//! the names that path answers by special rule (`Str`, `gist`, `clone`, ...).

use super::vm_method_site_ic::site_name_excluded;
use super::vm_method_site_ic_mixin::mixin_answers_itself;
use super::vm_type_object_attributes::is_mixed_in_type_object;
use super::*;
use crate::opcode::frame_needs::FrameNeeds;
use crate::runtime::MethodDef;
use crate::value::{AttrMap, MixinOverrides};

/// The most answers remembered before the table starts over: a program that
/// makes roles at run time adds one shape for each.
const CAPACITY: usize = 4096;

/// What a call of one method answers on a value with one plain role.
#[derive(Debug, Clone)]
pub(crate) enum MixinAnswer {
    /// The role attribute stored under this key.
    Attribute(Symbol),
    /// The value the method's body is.
    Constant(Value),
    /// The mixed value itself.
    Itself,
    /// The method of this role, run in its own frame.
    Method(std::sync::Arc<RoleMethod>),
    /// A pure built-in method of the value the role is mixed into.
    Inner,
    /// The full path answers.
    Undecided,
}

/// A role's method and what running it on a mixin needs.
#[derive(Debug)]
pub(crate) struct RoleMethod {
    role: Symbol,
    name: Symbol,
    def: MethodDef,
    /// The role's attributes, which the frame starts from.
    attributes: Vec<String>,
}

/// Whether `method` is a built-in method of a plain value that only computes
/// a new value from it. A method that may answer the invocant itself (a
/// coercion to the type it has, `.item`, `.floor` of an Int, `.abs`) or that reads it as
/// a list has to see the value with its role.
// Cost: O(1).
fn reads_the_value_alone(method: Symbol) -> bool {
    crate::sym_in!(
        method,
        "sign"
            | "sqrt"
            | "is-prime"
            | "numerator"
            | "denominator"
            | "chr"
            | "chars"
            | "codes"
            | "uc"
            | "lc"
            | "tc"
            | "fc"
            | "flip"
            | "trim"
            | "trim-leading"
            | "trim-trailing"
            | "ord"
            | "defined"
            | "elems"
            | "end"
    )
}

/// Whether a built-in method may ask the value for `name`, so that a role
/// supplying it changes what the others answer (`5 but role { method Str {..}
/// }` has the `.uc` of that text).
// Cost: O(1).
fn read_by_builtins(name: &str) -> bool {
    name.starts_with(char::is_uppercase)
        || matches!(
            name,
            "elems" | "end" | "list" | "iterator" | "defined" | "gist" | "chars"
        )
}

/// The body features a frame entered without the role's dispatch state does
/// not provide.
const METHOD_REFUSES: FrameNeeds = FrameNeeds::NONE
    .with(FrameNeeds::NAMED_SLURPY_READ)
    .with(FrameNeeds::DISPATCHER)
    .with(FrameNeeds::SAMEWITH)
    .with(FrameNeeds::CALLER_FRAME)
    .with(FrameNeeds::NAME_LOOKUP)
    .with(FrameNeeds::STATE)
    .with(FrameNeeds::ONCE);

/// Whether the ops of `code` name nothing but the frame's own locals,
/// attributes and arguments, and hand the frame to nobody.
// Cost: O(n), n = ops.
fn works_on_own_frame(code: &CompiledCode) -> bool {
    let own_slot = |slot: u32| {
        code.locals
            .get(slot as usize)
            .is_some_and(|name| !matches!(name.as_str(), "?CLASS" | "?ROLE"))
    };
    code.closure_compiled_codes.is_empty()
        && !code.frame_needs().any_of(METHOD_REFUSES)
        && code.ops.iter().all(|op| match op {
            OpCode::GetLocal(slot) | OpCode::SetLocal(slot) => own_slot(*slot),
            OpCode::SetLocalDecl { slot, .. } => own_slot(*slot),
            OpCode::SetVarDynamic { local_slot, .. }
            | OpCode::PreIncrement(_, local_slot)
            | OpCode::PreDecrement(_, local_slot)
            | OpCode::PostIncrement(_, local_slot)
            | OpCode::PostDecrement(_, local_slot) => local_slot.is_some_and(own_slot),
            OpCode::CallMethodMut {
                modifier_idx,
                quoted,
                target_slot,
                ..
            } => modifier_idx.is_none() && !quoted && target_slot.is_some_and(own_slot),
            OpCode::CallMethod {
                modifier_idx,
                quoted,
                ..
            } => modifier_idx.is_none() && !quoted,
            OpCode::LoadConst(_)
            | OpCode::LoadNil
            | OpCode::LoadTrue
            | OpCode::LoadFalse
            | OpCode::Add
            | OpCode::Sub
            | OpCode::Mul
            | OpCode::Div
            | OpCode::Mod
            | OpCode::Pow
            | OpCode::NativeIntArithmetic { .. }
            | OpCode::IntDiv
            | OpCode::IntMod
            | OpCode::Negate
            | OpCode::Not
            | OpCode::BoolCoerce
            | OpCode::Concat
            | OpCode::StringConcat(_)
            | OpCode::NumEq
            | OpCode::NumNe
            | OpCode::NumLt
            | OpCode::NumLe
            | OpCode::NumGt
            | OpCode::NumGe
            | OpCode::StrEq
            | OpCode::StrNe
            | OpCode::StrLt
            | OpCode::StrGt
            | OpCode::Jump(_)
            | OpCode::JumpIfFalse(_)
            | OpCode::JumpIfTrue(_)
            | OpCode::Dup
            | OpCode::Pop
            | OpCode::Return
            | OpCode::DerefContainer
            | OpCode::DerefResult
            | OpCode::ReadonlyParamLocal(_)
            | OpCode::CheckReadOnly(_)
            | OpCode::CheckReadOnlyModify(_)
            | OpCode::MarkArrayShareSource(_)
            | OpCode::ContainerizePair => true,
            _ => false,
        })
}

/// Whether a call may enter `def` with nothing but its receiver and plain
/// positional arguments: no trait or signature that the funnel reads first.
// Cost: O(p), p = parameters.
fn plain_signature(def: &MethodDef) -> bool {
    def.delegation.is_none()
        && def.deprecated_message.is_none()
        && def.role_param_bindings.is_none()
        && !def.has_capture()
        && !(def.is_multi || def.is_rw || def.is_raw || def.is_private)
        && !(def.is_submethod || def.is_my)
        && def.param_defs.iter().all(|pd| {
            if pd.slurpy {
                return pd.name == "%_";
            }
            !(pd.named || pd.sigilless || pd.is_invocant)
                && pd.traits.is_empty()
                && pd.type_capture.is_none()
                && !pd.name.starts_with(['@', '%', '&', '!', '.'])
        })
}

/// The method body `code` when it is a single read: its value is known
/// without a frame. `key_of` names the cell key of an attribute.
// Cost: O(1) beyond `key_of`.
fn single_read(
    code: &CompiledCode,
    key_of: impl Fn(&str) -> Option<Symbol>,
) -> Option<MixinAnswer> {
    let read = match code.ops.as_slice() {
        [read] | [read, OpCode::DerefResult | OpCode::DerefContainer] => read,
        _ => return None,
    };
    match read {
        OpCode::LoadConst(idx) => {
            let value = code.constants.get(*idx as usize)?;
            value
                .is_builtin_scalar()
                .then(|| MixinAnswer::Constant(value.clone()))
        }
        OpCode::GetLocal(slot) => match code.locals.get(*slot as usize)?.as_str() {
            "self" => Some(MixinAnswer::Itself),
            name => name
                .strip_prefix('!')
                .and_then(key_of)
                .map(MixinAnswer::Attribute),
        },
        _ => None,
    }
}

impl Interpreter {
    /// Answer the call of `method` at `code.ops[ip]` on a value with one plain
    /// role mixed in. `None`: the full path, with nothing changed.
    // Cost: O(1) for a remembered answer, plus a method's own run; deciding
    // costs as `decide_value_mixin`, once per role, method and registry write.
    pub(super) fn try_value_mixin_site(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        method: Symbol,
        arity: usize,
    ) -> Option<Result<(), RuntimeError>> {
        if !self.method_site_ic_gates_clear() || self.dispatch.raw_invocant_arrival.is_some() {
            return None;
        }
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        let receiver = self.stack[target_idx].clone();
        let ValueView::Mixin(inner, mixins) = receiver.view() else {
            return None;
        };
        // The class of an instance, and the type a type object is, have
        // attributes and methods of their own to ask.
        if inner.is_instance_value() || inner.is_nil() || is_mixed_in_type_object(&receiver) {
            return None;
        }
        let shape = mixins.sole_role_shape()?;
        let generation = self.types.registry_write_generation();
        let known = match self.caches.mixin_answers.get(&(shape, method)) {
            Some((stamp, answer)) if *stamp == generation => Some(answer.clone()),
            _ => None,
        };
        let answer = match known {
            Some(answer) => answer,
            None => {
                let answer = self.decide_value_mixin(&receiver, mixins, method);
                let generation = self.types.registry_write_generation();
                let memo = &mut self.caches.mixin_answers;
                if memo.len() >= CAPACITY {
                    memo.clear();
                }
                memo.insert((shape, method), (generation, answer.clone()));
                answer
            }
        };
        if mixins.added_method(method.as_str()).is_some() {
            return None;
        }
        let value = match answer {
            MixinAnswer::Attribute(key) if arity == 0 => {
                let held = mixins.attributes().as_map().get(key)?.clone();
                held.into_deref()
            }
            MixinAnswer::Constant(value) if arity == 0 => value,
            MixinAnswer::Itself if arity == 0 => receiver.clone(),
            MixinAnswer::Inner if arity == 0 => self.pure_method_of_inner(inner, method)?,
            MixinAnswer::Method(run) => {
                let args = &self.stack[target_idx + 1..];
                if !args.iter().all(Value::is_builtin_scalar) {
                    return None;
                }
                let args = self.stack.split_off(target_idx + 1);
                self.sync_source_line(code, ip);
                self.stack.truncate(target_idx);
                self.leave_mixin_site();
                let result = self.in_method_call(|vm| vm.run_role_method(&run, &receiver, args));
                self.leave_mixin_site();
                match result {
                    Ok(value) => self.stack.push(value),
                    Err(e) => {
                        self.record_call_resume_point(code, ip, &e);
                        return Some(Err(e));
                    }
                }
                self.apply_pending_rw_writeback(code);
                self.drain_pending_local_updates_after_call(code);
                return Some(Ok(()));
            }
            _ => return None,
        };
        self.finish_method_site_ic_kernel(code, ip, target_idx, value);
        self.caches.method_site_ic_site = None;
        Some(Ok(()))
    }

    /// Clear what the call's op left for a callee that reads it: no argument
    /// source reaches a method entered from here.
    // Cost: O(1).
    fn leave_mixin_site(&mut self) {
        self.caches.method_site_ic_site = None;
        self.caches.ctor_lane_candidate = None;
        self.caches.plain_method_lane_candidate = None;
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.call_arg_source_slots.clear();
    }

    /// The built-in `method` of `inner`, a value with a role mixed in that
    /// does not supply it. `None` for a value or a method that needs the full
    /// path (an augmented or wrapped one included).
    // Cost: the built-in method's.
    fn pure_method_of_inner(&mut self, inner: &Value, method: Symbol) -> Option<Value> {
        let name = method.as_str();
        if inner.is_builtin_scalar() {
            if matches!(name, "elems" | "end") || self.types.method_wrapped_for(inner, method) {
                return None;
            }
            return self
                .try_env_pure_scalar_native_dispatch(
                    "mixin-site",
                    inner,
                    name,
                    method,
                    &[],
                    None,
                    false,
                )?
                .ok();
        }
        if !matches!(name, "elems" | "end") {
            return None;
        }
        self.stack.push(inner.clone());
        let counted = self.try_array_count_lane(name, method);
        self.stack.pop();
        counted?.ok()
    }

    /// Run `method`, a role's, on the mixin `receiver`: the role's attributes
    /// go into the frame as the funnel puts them there, and what the body
    /// wrote goes back to the composition's cell.
    // Cost: the method's own, plus O(a), a = attributes of the role.
    fn run_role_method(
        &mut self,
        method: &RoleMethod,
        receiver: &Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let ValueView::Mixin(_, mixins) = receiver.view() else {
            return Err(RuntimeError::new("role method on a value without a role"));
        };
        let role = method.role.as_str();
        let mut attributes = AttrMap::new();
        for name in &method.attributes {
            if let Some(value) = mixins.role_attribute(role, name) {
                attributes.insert(name.clone(), value);
            }
        }
        let (value, updated) = self.run_resolved_method_shared(
            role,
            (method.role, method.name),
            &method.def,
            attributes,
            args,
            Some(receiver.clone()),
        )?;
        self.commit_mixin_role_method_attrs(mixins, role, &method.attributes, None, updated);
        Ok(value)
    }

    /// What a call of `method` answers on `receiver`, whose composition
    /// `mixins` is one plain role.
    // Cost: O(m + n), m = the role's methods, n = ops of the body, plus the
    // classes the role inherits from.
    fn decide_value_mixin(
        &mut self,
        receiver: &Value,
        mixins: &MixinOverrides,
        method: Symbol,
    ) -> MixinAnswer {
        let name = method.as_str();
        let Some((role, _)) = mixins.sole_plain_role() else {
            return MixinAnswer::Undecided;
        };
        if name.starts_with(['!', '^'])
            || site_name_excluded(method)
            || mixin_answers_itself(method)
            || super::vm_call_method_mut_ops::scalar_early_lane_skips(name)
            // (Of the names of that list, a full call reads these two only for
            // a type object or `Nil`, which has no site here.)
            || (super::vm_call_method_mut_prenative::dispatch_branches_before_native_probe(name)
                && !matches!(name, "add" | "remove"))
            || self.types.method_wrapped_on(Symbol::intern(role), method)
            || self
                .types
                .registry()
                .method_entry_proto(role, name)
                .is_some()
        {
            return MixinAnswer::Undecided;
        }
        let supplied = self.types.with_mixin_role_def(mixins, role, |def| {
            let declares = |bare: &str| def.attributes.iter().any(|attr| attr.name == bare);
            if !def.wildcard_handles.is_empty() {
                return Some(MixinAnswer::Undecided);
            }
            let Some(overloads) = def.methods.get(name) else {
                let mut public = def.attributes.iter().filter(|a| a.is_public);
                if public.clone().any(|a| a.name == name) {
                    let key = mixins.role_attribute_key(role, name);
                    return Some(MixinAnswer::Attribute(key));
                }
                let read_elsewhere = def.methods.keys().any(|name| read_by_builtins(name))
                    || public.any(|a| read_by_builtins(&a.name));
                return read_elsewhere.then_some(MixinAnswer::Undecided);
            };
            let [only] = overloads.as_slice() else {
                return Some(MixinAnswer::Undecided);
            };
            let Some(code) = only.compiled_code.as_deref() else {
                return Some(MixinAnswer::Undecided);
            };
            if !plain_signature(only) || Self::is_runtime_stub_method_def(only) {
                return Some(MixinAnswer::Undecided);
            }
            let no_parameters = only.param_defs.iter().all(|pd| pd.slurpy);
            let read = (no_parameters && only.return_type.is_none())
                .then(|| {
                    single_read(code, |bare| {
                        declares(bare).then(|| mixins.role_attribute_key(role, bare))
                    })
                })
                .flatten();
            if read.is_some() {
                return read;
            }
            if !works_on_own_frame(code) {
                return Some(MixinAnswer::Undecided);
            }
            Some(MixinAnswer::Method(std::sync::Arc::new(RoleMethod {
                role: Symbol::intern(role),
                name: method,
                def: only.clone(),
                attributes: def.attributes.iter().map(|a| a.name.clone()).collect(),
            })))
        });
        match supplied {
            Some(Some(answer)) => answer,
            Some(None)
                if reads_the_value_alone(method)
                    && self.classes_from_mixed_in_roles(receiver).is_empty() =>
            {
                MixinAnswer::Inner
            }
            _ => MixinAnswer::Undecided,
        }
    }
}
