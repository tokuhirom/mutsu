//! `CallFunc` of a built-in routine on plain values, answered from the
//! operand stack: `defined $s`, `abs($x)`, `chr($n)`.
//!
//! `vm_native_call_site` remembers per site that the native arm answers a
//! name, but it is reached only after the call op has asked every cache a user
//! routine could be in, and it copies the arguments out for arms that read
//! lists. For defined plain scalars none of those arms acts (`ROUTE_PLAIN`),
//! so the routine can run on the stack's own values.
//!
//! What the site's route does not settle is what can change without a registry
//! write, and is asked per call: a `&name` bound in the environment or by the
//! frame's declaring activation, a wrap, an EXPORT-hook override, and an lvalue
//! context.
//!
//! `defined` is the one routine asked about undefined values as often as about
//! defined ones, so it also takes `Nil`, type objects and plain objects whose
//! class has no `defined` of its own.

use super::*;
use crate::runtime::call_site::CallSite;
use crate::runtime::dispatch_key;

impl Interpreter {
    /// The answer of the `CallFunc` of constant `name_idx` on its `arity`
    /// arguments on top of the stack, which are popped; `None`, with the stack
    /// as it was, when the full call has to make it.
    // Cost: O(a) beyond the routine, a = arguments, plus one `env` probe.
    #[inline]
    pub(super) fn try_plain_builtin_call(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        site: &CallSite,
    ) -> Option<Result<Value, RuntimeError>> {
        if site.arg_kinds.named
            || site.arg_kinds.slip
            || !self.site_is_plain_builtin(code, name_idx)
        {
            return None;
        }
        let start = self.stack.len().checked_sub(arity as usize)?;
        let name = code.const_sym(name_idx);
        let answer = if name == crate::sym!("defined") {
            let [arg] = &self.stack[start..] else {
                return None;
            };
            let arg = arg.deref_container();
            Ok(Value::truth(self.plain_defined(&arg)?))
        } else {
            plain_builtin_answer(name, &self.stack[start..])?
        };
        self.stack.truncate(start);
        crate::vm::vm_stats::record_dispatch_entry_outcome("callfunc", "plain-builtin");
        Some(answer)
    }

    /// Whether the `CallFunc` of constant `name_idx` is known to reach the
    /// native arm of a routine without an arm of its own there, and nothing
    /// bound at run time hides the name.
    // Cost: O(1), plus one `env` probe.
    pub(super) fn site_is_plain_builtin(&self, code: &CompiledCode, name_idx: u32) -> bool {
        let route = code.native_call_sites.cached(
            code.constants.len(),
            name_idx as usize,
            self.types.registry_write_generation(),
        );
        if route != Some(super::vm_native_call_site::ROUTE_PLAIN) || self.in_lvalue_assignment {
            return false;
        }
        let name = code.const_sym(name_idx);
        let env = self.env();
        !(env.chain_has_static_link() && name.with_str(|n| env.frame_activation_binds_routine(n)))
            && env.get_sym(dispatch_key::amp_sym(name)).is_none()
            && !self.dispatch.routine_name_ever_wrapped(name)
            && !self.module.export_amp_override_names.contains(&name)
            && code.lexical_routine_at(name_idx).is_none()
    }

    /// Whether `v` is defined; `None` when user code answers it.
    // Cost: O(1) expected.
    pub(super) fn plain_defined(&mut self, v: &Value) -> Option<bool> {
        match kind_defined(v) {
            Some(answer) => Some(answer),
            None => self.object_defined(v),
        }
    }

    /// `.defined` of a plain object, or of a user class's type object, whose
    /// class has no `defined` of its own.
    // Cost: O(1) expected (memoized probes).
    fn object_defined(&mut self, v: &Value) -> Option<bool> {
        let (class, answer) = match v.plain_instance_class() {
            Some(class) => (class, true),
            None => match v.view() {
                ValueView::Package(class) if self.types.is_lean_nominal_class(class.as_str()) => {
                    (class, false)
                }
                _ => return None,
            },
        };
        (class.as_str() != "Failure"
            && !self.types.find_method_on(class)
            && !self.has_user_method_memo(class, crate::sym!("defined")))
        .then_some(answer)
    }
}

/// Whether every one of `args` is a defined plain scalar and a candidate of
/// the built-in routine `name` takes them.
// Cost: O(a * c), a = arguments, c = its candidates.
pub(super) fn plain_builtin_takes(name: Symbol, args: &[Value]) -> bool {
    args.iter()
        .all(super::vm_native_call_site::is_plain_scalar_arg)
        && crate::runtime::core_sub_candidates_fit::surely_taken(name, args)
}

/// The built-in routine `name` on `args`, when `plain_builtin_takes` them.
// Cost: O(a * c) beyond the routine.
pub(super) fn plain_builtin_answer(
    name: Symbol,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    plain_builtin_takes(name, args).then(|| crate::builtins::native_function(name, args))?
}

/// `.defined` of `v` when its kind alone answers it: a code object, a plain
/// value or `Nil`, and a core type object (no user class can add a
/// `defined` to one). `None` for anything else.
// Cost: O(1).
fn kind_defined(v: &Value) -> Option<bool> {
    match v.view() {
        ValueView::Sub(_)
        | ValueView::Int(_)
        | ValueView::Num(_)
        | ValueView::Str(_)
        | ValueView::Bool(_)
        | ValueView::Hash(_)
        | ValueView::Array(..) => Some(true),
        ValueView::Nil => Some(false),
        ValueView::Package(name)
            if crate::sym_in!(
                name,
                "Any"
                    | "Mu"
                    | "Callable"
                    | "Code"
                    | "Block"
                    | "Sub"
                    | "Int"
                    | "Str"
                    | "Num"
                    | "WhateverCode"
                    | "Whatever"
            ) =>
        {
            Some(false)
        }
        _ => None,
    }
}
