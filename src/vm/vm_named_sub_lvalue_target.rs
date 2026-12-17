//! The first argument of a `substr-rw($v, ...) = x`, `subbuf-rw($v, ...) = x`
//! or `undefine($v) = x` assignment binds `$v`'s own container (ADR-19693 D1,
//! stage 5).
//!
//! These routines write into their first argument: rakudo declares them with
//! a raw first parameter (`sub substr-rw(\what, ...)`). The assignment reaches
//! the runtime as `__mutsu_assign_named_sub_lvalue(routine, [ARGS], x, "v",
//! slot)`, where `ARGS` holds values only. The runtime used to write the
//! result into the env by the name `v` and queue that name for the caller's
//! by-name writeback drains. Here, where the frame's `code` is in hand, the
//! argument is replaced by the variable's container instead, the same cell the
//! method form `$v.substr-rw(...) = x` binds (`box_raw_lvalue_invocant`), and
//! the routine writes into it. Nothing is written back by name.

use super::*;

impl Interpreter {
    /// Replace the first call argument of a `__mutsu_assign_named_sub_lvalue`
    /// call (`args`) with its variable's container, when the call site named
    /// one and the routine writes into it. A no-op for every other call, and
    /// for a variable that has no container to hand out: a readonly binding
    /// (`my $i := "ro"`, which the routine then refuses) or a name that is no
    /// local of this frame and holds no shared cell (the by-name route keeps
    /// it).
    // Cost: O(a), a = the call's arguments (the packed list is rebuilt once).
    pub(super) fn box_named_sub_lvalue_target(&mut self, code: &CompiledCode, args: &mut [Value]) {
        let Some(crate::lvalue_call_values::ValueLvalueCall::AssignNamedSub(call)) =
            crate::lvalue_call_values::classify_values(crate::lvalue_call::ASSIGN_NAMED_SUB, args)
        else {
            return;
        };
        if !matches!(
            call.routine.as_str(),
            Some("substr-rw" | "subbuf-rw" | "undefine")
        ) {
            return;
        }
        let (Some(name), Some(slot)) = (
            call.target_var.and_then(Value::as_str),
            call.target_slot.and_then(Value::as_int),
        ) else {
            return;
        };
        let ValueView::Array(items, kind) = call.call_args.view() else {
            return;
        };
        let Some(first) = items.first() else {
            return;
        };
        if first.is_container_ref() || name.starts_with(['@', '%', '&']) {
            return;
        }
        if self.name_is_readonly_binding_for(name.trim_start_matches('$'), None) {
            return;
        }
        let slot = u32::try_from(slot).unwrap_or(u32::MAX);
        let cell = if slot != u32::MAX
            && code.locals.get(slot as usize).map(String::as_str) == Some(name)
        {
            self.capture_rw_arg_cell(code, name, first.clone(), Some(slot))
        } else {
            // A captured outer variable: its ADR-0018 cell, when it has one.
            match self.env().get(name) {
                Some(cell) if cell.is_container_ref() => cell.clone(),
                _ => return,
            }
        };
        if !cell.is_container_ref() {
            return;
        }
        let mut items = items.to_vec();
        items[0] = cell;
        args[1] = Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(items)),
            kind,
        );
    }
}
