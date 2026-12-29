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
//! `keys(%h)` and the other routines that only call the method on their one
//! collection take the row the method call takes.
//!
//! `defined` is the one routine asked about undefined values as often as about
//! defined ones, so it also takes `Nil`, type objects and plain objects whose
//! class has no `defined` of its own.

use super::vm_native_call_site::ROUTE_PLAIN;
use super::*;
use crate::builtins::method_table::{self, Receiver};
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
        if site.arg_kinds.named || !self.site_is_plain_builtin(code, name_idx) {
            return None;
        }
        let start = self.stack.len().checked_sub(arity as usize)?;
        let name = code.const_sym(name_idx);
        if site.arg_kinds.slip {
            let args = spread_args(code, &self.stack[start..], site.arg_sources_idx)?;
            let answer = plain_builtin_answer(name, &args)?;
            self.stack.truncate(start);
            crate::vm::vm_stats::record_dispatch_entry_outcome("callfunc", "plain-builtin");
            return Some(answer);
        }
        // `sort(@a)`, `reverse(@a)`: the argument is the `Seq` of the element
        // containers, which has to be held here alone (`vm_held_cells_lane`).
        if arity == 1 && self.stack[start].is_seq_value() {
            if !super::vm_held_cells_lane::reads_held_cells(name) {
                return None;
            }
            let target = self.stack.pop()?;
            let answer = self.held_cells_answer(name, &target);
            if answer.is_none() {
                self.stack.push(target);
            }
            return answer;
        }
        let answer = if arity == 1 {
            let arg = bare_arg(&self.stack[start]);
            if name == crate::sym!("defined") {
                Ok(Value::truth(self.plain_defined(&arg)?))
            } else if let Some(answer) = plain_builtin_answer(name, std::slice::from_ref(&arg)) {
                answer
            } else {
                Ok(self.collection_routine_answer(name, &arg)?)
            }
        } else {
            let args = &self.stack[start..];
            if args.iter().any(|a| a.is_varref() || a.is_container_ref()) {
                let args: Vec<Value> = args.iter().map(bare_arg).collect();
                plain_builtin_answer(name, &args)?
            } else {
                plain_builtin_answer(name, args)?
            }
        };
        self.stack.truncate(start);
        crate::vm::vm_stats::record_dispatch_entry_outcome("callfunc", "plain-builtin");
        Some(answer)
    }

    /// `keys(%h)`, `elems(@a)` and their like on a plain Array or Hash: the
    /// pure row of the method, which the routine calls. The receiver checks are
    /// those of the method call's own short way (`vm_list_row_front`).
    // Cost: O(1) plus the row's handler, and the nested-Proxy scan for a row
    // that reads the elements.
    pub(super) fn collection_routine_answer(
        &mut self,
        name: Symbol,
        target: &Value,
    ) -> Option<Value> {
        if !crate::sym_in!(
            name,
            "elems" | "end" | "keys" | "values" | "kv" | "pairs" | "reverse" | "max" | "min"
        ) {
            return None;
        }
        // (`max(%h)` compares its pairs.)
        if crate::sym_in!(name, "max" | "min") && !target.is_array_view_value() {
            return None;
        }
        let (composed, itemized) = match target.view() {
            ValueView::Array(node, kind) => (node.composition.is_composed(), kind.is_itemized()),
            ValueView::Hash(node) => (node.composition.is_composed(), target.hash_is_itemized()),
            _ => return None,
        };
        // The routine lists a native array where the method keeps its type.
        if composed
            || itemized
            || method_table::native_array_result::is_native_array(target)
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || self.accessor_ref().get()
            || self.dispatch.native_base_bypass.is_some()
            || self.types.wrap_chains_may_reach(target)
            || self.native_lever_a_user_override_sym(target, name)
        {
            return None;
        }
        // The one handler `reverse` runs for a list (`builtin_reverse`).
        if name == crate::sym!("reverse") {
            let args = std::slice::from_ref(target);
            return target
                .is_array_view_value()
                .then(|| crate::builtins::native_function(name, args))??
                .ok();
        }
        let receiver = Receiver::of(target).filter(|r| !r.type_object)?;
        let row = method_table::resolve(receiver, name, 0)?;
        let entry = method_table::row(row);
        if !entry.is_pure()
            || entry.flags.contains(method_table::RowFlags::EFFECTS)
            || crate::runtime::proxy_store::row_owes_element_fetch(entry.name_facts(), target)
        {
            return None;
        }
        Some(Self::hllize_value(
            method_table::invoke(row, target, &[])?.ok()?,
        ))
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
        if !matches!(route, Some(ROUTE_PLAIN)) || self.in_lvalue_assignment {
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

/// The value of an argument written as a variable (a `VarRef`, for a routine
/// that binds the variable; no built-in answered here does) or held in a cell.
// Cost: O(1).
fn bare_arg(arg: &Value) -> Value {
    arg.unwrap_varref().clone().into_deref()
}

/// `args` with each `|EXPR` one replaced by its items, or `None` when there is
/// nothing to pass or a slip is not a plain list.
// Cost: O(a + s), a = arguments, s = items of the slips.
fn spread_args(
    code: &CompiledCode,
    args: &[Value],
    arg_sources_idx: Option<u32>,
) -> Option<Vec<Value>> {
    let descriptor = code.constants[arg_sources_idx? as usize].as_array_data()?;
    let mut spread = Vec::with_capacity(args.len());
    for (i, arg) in args.iter().enumerate() {
        let slips = descriptor
            .get(i)
            .is_some_and(crate::opcode::arg_descriptor::arg_source_entry_is_slip);
        match arg.view() {
            ValueView::Slip(items) if slips => spread.extend(items.iter().map(bare_arg)),
            _ if slips => return None,
            _ => spread.push(bare_arg(arg)),
        }
    }
    (!spread.is_empty()).then_some(spread)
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
    if !plain_builtin_takes(name, args) {
        return None;
    }
    // The pure `join` takes one list; plain scalars need no more of
    // `builtin_join` than its last step.
    if let [separator, items @ ..] = args
        && items.len() > 1
        && name == crate::sym!("join")
    {
        let joined = crate::builtins::join_flat(&separator.to_string_value(), items)?;
        return Some(joined.map(Value::str));
    }
    crate::builtins::native_function(name, args)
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
