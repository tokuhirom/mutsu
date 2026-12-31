//! Generated accessors a compiled body is asked for the container of
//! (`SOp::AggAccessor`).
//!
//! The compiler asks for the container of the first operand of
//! `self.w min self.v` when some method of the class writes `$!w`: rakudo
//! hands an operator its operands as containers, so a later operand that
//! writes the attribute shows in the earlier one (`self.w + self.inc`). When
//! the later operand is a generated accessor itself, nothing is written in
//! between and the value serves.

use super::vm_spec_exec::SpecRun;
use super::*;
use std::sync::atomic::Ordering::Relaxed;

/// Whether `op` takes two operands and only reads their values.
// Cost: O(1).
fn reads_two_values(op: &OpCode) -> bool {
    matches!(
        op,
        OpCode::Add
            | OpCode::Sub
            | OpCode::Mul
            | OpCode::Div
            | OpCode::IntDiv
            | OpCode::IntMod
            | OpCode::Mod
            | OpCode::Pow
            | OpCode::DivisibleBy
            | OpCode::NotDivisibleBy
            | OpCode::NumEq
            | OpCode::NumNe
            | OpCode::NumLt
            | OpCode::NumLe
            | OpCode::NumGt
            | OpCode::NumGe
            | OpCode::Cmp
            | OpCode::Spaceship
            | OpCode::Leg
            | OpCode::StrEq
            | OpCode::StrNe
            | OpCode::StrLt
            | OpCode::StrGt
            | OpCode::StrLe
            | OpCode::StrGe
            | OpCode::InfixMin { chained: false }
            | OpCode::InfixMax { chained: false }
            | OpCode::Concat
            | OpCode::StringConcat(2)
    )
}

/// The method of a call without arguments or modifiers.
// Cost: O(1).
fn plain_call(body: &CompiledCode, op: &OpCode) -> Option<Symbol> {
    match op {
        OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        }
        | OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
            named_spec_idx: None,
            ..
        } => Some(body.const_sym(*name_idx)),
        _ => None,
    }
}

impl Interpreter {
    /// Whether `v`, what the generated accessor called at body op `at` of
    /// `target` holds (its lane entry is accessor memo `memo`), serves where
    /// the call is asked for a container: a plain Hash or Array is its own, an
    /// accessor that is not `is rw` has only its value to give
    /// (`try_ref_accessor_site_front`), and an operand may only be read.
    // Cost: O(1).
    pub(super) fn spec_ref_read_ok(
        &mut self,
        run: &SpecRun<'_>,
        (at, memo): (u16, u16),
        target: &Value,
        v: &Value,
    ) -> bool {
        match v.view() {
            ValueView::Hash(h) => !h.composition.is_composed(),
            ValueView::Array(a, crate::value::ArrayKind::Array) => !a.composition.is_composed(),
            _ if !v.is_inert_scalar_store_payload() => false,
            _ => {
                let Some(entry) = run.spec.accessor_slots.get(usize::from(memo)) else {
                    return false;
                };
                !super::vm_accessor_lane::accessor_lane_is_rw(entry.load(Relaxed) as u32)
                    || self.spec_operand_only_read(run.body, usize::from(at), target)
            }
        }
    }

    /// Whether the call at body op `at` is the first operand of an operator
    /// that reads values, and the second is another generated accessor of the
    /// same variable, whose value is a plain scalar.
    // Cost: O(1), one hash probe.
    fn spec_operand_only_read(&mut self, body: &CompiledCode, at: usize, target: &Value) -> bool {
        let Some(from) = at.checked_sub(2) else {
            return false;
        };
        // (`GetLocal`, the marker, the call; `GetLocal`, the call, the operator.)
        let Some(
            [
                OpCode::GetLocal(first),
                _,
                _,
                OpCode::GetLocal(second),
                call,
                op,
            ],
        ) = body.ops.get(from..from + 6)
        else {
            return false;
        };
        if first != second || !reads_two_values(op) {
            return false;
        }
        let Some(method) = plain_call(body, call) else {
            return false;
        };
        let Some((layout_id, entry)) = self.accessor_lane_entry_of(method, target) else {
            return false;
        };
        self.accessor_lane_read(target, layout_id, entry)
            .is_some_and(|v| v.is_inert_scalar_store_payload())
    }
}
