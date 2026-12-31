//! Loop kernels: typed declarations and loop control (ADR-18034 D1, D2).
//!
//! A kernel knows whether each value is an `Int` or a `Num`, so the check of a
//! `my Int $m = ...` is settled when the kernel is compiled: the kinds agree,
//! or the region declines and the generic path raises. What stays for the
//! entry is that the type's name still means the built-in type.

use super::*;
use crate::opcode::kernel_slot::SlotKind;

/// The machine kind of a declared type a kernel slot can hold, and whether it
/// is `int`, whose store unboxes a `Bool`. The narrow and unsigned native types
/// wrap at another width, and a smiley, a subset or a coercion has a check of
/// its own: none of them has a kind.
// Cost: O(1).
pub(super) fn kernel_type_name(name: &str) -> Option<(SlotKind, bool)> {
    match name {
        "int" | "int64" => Some((SlotKind::Int, true)),
        "Int" => Some((SlotKind::Int, false)),
        "num" | "num64" | "Num" => Some((SlotKind::Num, false)),
        _ => None,
    }
}

/// [`kernel_type_name`] of the type constant `idx`.
// Cost: O(1).
pub(super) fn kernel_type(code: &CompiledCode, idx: u32) -> Option<(SlotKind, bool)> {
    match code.constants.get(idx as usize)?.view() {
        ValueView::Str(s) => kernel_type_name(&s),
        _ => None,
    }
}

/// The number of ops of a `my Int $m;` / `my Num $m;` declaration.
pub(super) const UNASSIGNED_DECL_LEN: usize = 5;

/// A `my Int $m;` / `my Num $m;` statement whose `SetVarDynamic` is at `i`: its
/// slot, the kind its assignments must have, and its type constant. The
/// variable holds the type object, for which a kernel has no word, so the
/// typing pass admits it only where nothing can see that.
// Cost: O(1).
pub(super) fn unassigned_decl(code: &CompiledCode, i: usize) -> Option<(u32, SlotKind, u32)> {
    let [
        decl,
        OpCode::SetVarTypeScoped { tc_idx, .. },
        OpCode::LoadNil,
        OpCode::TypeCheck(tc, _, false, false),
        OpCode::SetLocalDecl {
            slot,
            explicit_init: false,
            ..
        },
    ] = code.ops.get(i..i + UNASSIGNED_DECL_LEN)?
    else {
        return None;
    };
    if super::vm_loop_kernel_types::plain_decl(decl) != Some(*slot) || tc != tc_idx {
        return None;
    }
    Some((*slot, kernel_type(code, *tc)?.0, *tc))
}

/// The type constant of a carried slot the region may store into although its
/// variable is typed `Int`, `Num` or `num`: the store keeps the slot's kind,
/// which is the type's.
// Cost: O(1).
pub(super) fn typed_carried(code: &CompiledCode, slot: u32) -> Option<u32> {
    use crate::binding_desc::DeclaredConstraint;
    matches!(
        code.declared_constraint(slot as usize),
        DeclaredConstraint::NativeNum | DeclaredConstraint::NonNative
    )
    .then(|| code.local_constraint(slot as usize))
    .flatten()
    .filter(|&tc| kernel_type(code, tc).is_some())
}

/// Where `next` goes in the loop body starting at `body_start`: the step of a
/// C-style loop, else the end of the body.
// Cost: O(n), n = ops before the body (once per `next`, when compiling).
pub(super) fn next_target(code: &CompiledCode, body_start: usize, body_end: usize) -> usize {
    code.ops[..body_start]
        .iter()
        .rev()
        .find_map(|op| match op {
            OpCode::CStyleLoop {
                cond_end,
                step_start,
                ..
            } if *cond_end as usize == body_start => Some(*step_start as usize),
            _ => None,
        })
        .unwrap_or(body_end)
}

/// The variables of [`unassigned_decl`]s the walk has passed, and which of
/// them still hold their type object on some path to the current op.
#[derive(Default)]
pub(super) struct Unassigned {
    /// `(slot, ip of the declaration)`.
    decls: Vec<(u32, usize)>,
    now: Vec<u32>,
}

impl Unassigned {
    /// `slot` is declared at `ip` and holds its type object.
    // Cost: O(d), d = such declarations.
    pub(super) fn declare(&mut self, slot: u32, ip: usize) {
        if !self.decls.iter().any(|d| d.0 == slot) {
            self.decls.push((slot, ip));
        }
        if !self.now.contains(&slot) {
            self.now.push(slot);
        }
    }

    // Cost: O(d).
    pub(super) fn assign(&mut self, slot: u32) {
        self.now.retain(|s| *s != slot);
    }

    // Cost: O(d).
    pub(super) fn contains(&self, slot: u32) -> bool {
        self.now.contains(&slot)
    }

    pub(super) fn any(&self) -> bool {
        !self.now.is_empty()
    }

    /// The state a jump carries to its target.
    // Cost: O(d).
    pub(super) fn state(&self) -> Vec<u32> {
        self.now.clone()
    }

    /// Two paths meet: what either leaves unassigned is unassigned.
    // Cost: O(d^2).
    pub(super) fn join(&mut self, other: &[u32]) {
        for &s in other {
            if !self.now.contains(&s) {
                self.now.push(s);
            }
        }
    }

    /// Continue from `state` alone (the path before it ended).
    // Cost: O(d).
    pub(super) fn restore(&mut self, state: &[u32]) {
        self.now.clear();
        self.now.extend_from_slice(state);
    }

    /// Whether an iteration of the body `[start, end)` may end here: each of
    /// its own declarations is assigned.
    // Cost: O(d^2).
    pub(super) fn iteration_may_end(&self, start: usize, end: usize) -> bool {
        !self
            .decls
            .iter()
            .any(|&(s, ip)| (start..end).contains(&ip) && self.contains(s))
    }
}

impl Interpreter {
    /// Whether the type names a kernel took as built-in are that now: the
    /// declarations' (`consts`) and the typed loop parameters' (`params`).
    // Cost: O(t) memoized probes, t = names; a parameter's name also probes
    // the registry.
    pub(super) fn kernel_types_plain(
        &self,
        code: &CompiledCode,
        consts: &[u32],
        params: &[&'static str],
    ) -> bool {
        consts.iter().all(|&tc| {
            matches!(code.constants.get(tc as usize).map(Value::view), Some(ValueView::Str(s))
                if self.type_decl_constraint_is_plain_builtin(code, tc, &s))
        }) && params
            .iter()
            .all(|name| self.type_name_is_plain_builtin(name))
    }
}

impl Interpreter {
    /// Declare anew the variable whose declaration starts at `decl_ip`, as the
    /// generic path does before it stores the initial value. A typed one takes
    /// its own type, which the store then checks: an outer variable of the same
    /// name may have another.
    // Cost: O(p), p = the parts of the type's name; O(1) for an untyped one.
    pub(super) fn kernel_declare(
        &mut self,
        code: &CompiledCode,
        decl_ip: usize,
    ) -> Result<(), RuntimeError> {
        self.exec_set_var_dynamic_op(code, &code.ops[decl_ip]);
        let mut ip = decl_ip + 1;
        if let Some(&OpCode::SetVarTypeScoped { name_idx, tc_idx }) = code.ops.get(ip) {
            self.exec_set_var_type(code, &mut ip, name_idx, tc_idx, true, false)?;
        }
        Ok(())
    }
}

impl super::vm_loop_kernel_types::LoopShape {
    /// Whether the op at `ip` is the condition's.
    // Cost: O(1).
    pub(super) fn in_condition(&self, ip: usize) -> bool {
        matches!(*self, Self::While { cond, .. } if (cond.0..cond.1).contains(&ip))
    }

    /// Whether the condition declares a variable that it may skip
    /// (`while $a || (my $x = f)`), which then keeps no value.
    // Cost: O(n), n = the condition's ops.
    pub(super) fn condition_may_skip_a_declaration(&self, code: &CompiledCode) -> bool {
        let Self::While { cond, .. } = *self else {
            return false;
        };
        code.ops[cond.0..cond.1]
            .iter()
            .skip_while(|op| {
                !matches!(
                    op,
                    OpCode::Jump(_)
                        | OpCode::JumpIfFalse(_)
                        | OpCode::JumpIfTrue(_)
                        | OpCode::JumpIfNotNil(_)
                )
            })
            .any(|op| matches!(op, OpCode::SetVarDynamic { .. }))
    }
}
