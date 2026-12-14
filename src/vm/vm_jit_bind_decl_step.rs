//! The JIT shim for a whole `my $x := $y` statement (#17874).
//!
//! A scalar bind declaration whose source is another local compiles to eight
//! ops: `SetVarDynamic` (bind declaration), `GetLocal(src)`,
//! `ContainerizePair`, `WrapVarRef(src)`, the bind, declaration and
//! scalar-bind marks, and `SetLocal(dst)`. A JIT body ran each through its
//! own shim. When both variables are their slots' only homes, the statement
//! only seats one shared cell in both slots, which
//! `Interpreter::try_fused_scalar_alias_bind_decl` does in one step; anything
//! else runs the eight ops as before. Same safety contract as every shim in
//! `vm_jit_helpers`.

use super::vm_bind_decl_lane::ElementBindDecl;
use super::vm_jit::JIT_STATUS_OK;
use super::*;

/// [`scalar_alias_bind_decl`]'s "the fused lane declined" answer from its
/// panic boundary; no `JIT_STATUS_*` uses it.
const DECLINED: u32 = u32::MAX;

/// Ops in the statement shape [`scalar_alias_bind_decl`] serves.
pub(super) const SCALAR_ALIAS_BIND_DECL_LEN: usize = 8;

/// Whether the ops at `i` are a `my $x := $y` statement's eight ops, with no
/// jump target inside them, so one shim may stand for all of them.
// Cost: O(1).
pub(super) fn scalar_alias_bind_decl_at(
    code: &CompiledCode,
    i: usize,
    end: usize,
    is_target: impl Fn(usize) -> bool,
) -> bool {
    let n = SCALAR_ALIAS_BIND_DECL_LEN;
    if i + n > end {
        return false;
    }
    let Some(
        &[
            OpCode::SetVarDynamic {
                dynamic: false,
                local_slot: Some(dst),
                reset: crate::opcode::DeclReset::Fresh,
                type_follows: false,
                bind_declaration: true,
                shadows_by_name: false,
                ..
            },
            OpCode::GetLocal(src),
            OpCode::ContainerizePair,
            OpCode::WrapVarRef { slot, .. },
            OpCode::MarkBindContext,
            OpCode::MarkVarDeclContext,
            OpCode::MarkScalarBindContext,
            OpCode::SetLocal(store),
        ],
    ) = code.ops.get(i..i + n)
    else {
        return false;
    };
    slot == src && store == dst && src != dst && !(i + 1..i + n).any(is_target)
}

/// `extern "C"` shim: the `my $x := $y` statement at `op_idx`
/// ([`scalar_alias_bind_decl_at`]). Its fused lane when it serves, else the
/// eight ops in turn through `step`.
///
/// # Safety
/// As every `vm_jit_helpers` shim: the pointers are the live interpreter,
/// chunk and function table the JIT entry received.
// Cost: O(1) on the fused lane; the eight ops' cost otherwise.
pub(super) unsafe extern "C" fn scalar_alias_bind_decl(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    {
        // SAFETY: see the function's safety contract; the borrows end before
        // `step` re-derives its own.
        let (vm, chunk) = unsafe { (&mut *interp, &*code) };
        let served = super::vm_jit_helpers::panic_boundary(|| {
            if vm.try_fused_scalar_alias_bind_decl(chunk, op_idx as usize) {
                vm.current_code = chunk as *const CompiledCode as usize;
                JIT_STATUS_OK
            } else {
                DECLINED
            }
        });
        if served != DECLINED {
            return served;
        }
    }
    for k in 0..SCALAR_ALIAS_BIND_DECL_LEN as u32 {
        // SAFETY: the same pointers, passed on unchanged, for each op in turn.
        let status = unsafe { super::vm_jit_helpers::step(interp, code, op_idx + k, fns) };
        if status != JIT_STATUS_OK {
            return status;
        }
    }
    JIT_STATUS_OK
}

/// Ops in the statement shape [`element_bind_decl`] serves.
pub(super) const ELEMENT_BIND_DECL_LEN: usize = 10;

/// Whether the ops at `i` are a `my $x := %h<k>` / `my $x := @a[i]`
/// statement's ten ops (a local aggregate, a literal key), with no jump
/// target inside them.
// Cost: O(1).
pub(super) fn element_bind_decl_at(
    code: &CompiledCode,
    i: usize,
    end: usize,
    is_target: impl Fn(usize) -> bool,
) -> bool {
    let n = ELEMENT_BIND_DECL_LEN;
    if i + n > end {
        return false;
    }
    let Some(
        &[
            OpCode::SetVarDynamic {
                dynamic: false,
                local_slot: Some(dst),
                reset: crate::opcode::DeclReset::Fresh,
                type_follows: false,
                bind_declaration: true,
                shadows_by_name: false,
                ..
            },
            OpCode::GetLocal(agg),
            OpCode::LoadConst(_),
            OpCode::IndexAutovivifyLazyTerminal {
                raw_list_elem: true,
                ..
            },
            OpCode::ContainerizePair,
            OpCode::WrapVarRef { slot: u32::MAX, .. },
            OpCode::MarkBindContext,
            OpCode::MarkVarDeclContext,
            OpCode::MarkScalarBindContext,
            OpCode::SetLocal(store),
        ],
    ) = code.ops.get(i..i + n)
    else {
        return false;
    };
    store == dst && agg != dst && !(i + 1..i + n).any(is_target)
}

/// The fused bind-declaration shim for the statement at `i`, and how many
/// ops it stands for.
// Cost: O(1).
pub(super) fn fused_bind_decl_at(
    code: &CompiledCode,
    i: usize,
    end: usize,
    is_target: impl Fn(usize) -> bool,
) -> Option<(usize, usize)> {
    if scalar_alias_bind_decl_at(code, i, end, &is_target) {
        Some((
            scalar_alias_bind_decl as *const () as usize,
            SCALAR_ALIAS_BIND_DECL_LEN,
        ))
    } else if element_bind_decl_at(code, i, end, &is_target) {
        Some((
            element_bind_decl as *const () as usize,
            ELEMENT_BIND_DECL_LEN,
        ))
    } else {
        None
    }
}

/// `extern "C"` shim: the `my $x := %h<k>` statement at `op_idx`
/// ([`element_bind_decl_at`]). Its fused lane when it serves; else the ten
/// ops through `step`, or -- when the lane ran the subscript but its result
/// is no plain element cell -- the declaration and the ops after the
/// subscript. The declaration touches no stack value and the subscript
/// reads neither the declared name nor its slot, so running it after the
/// subscript is unobservable.
///
/// # Safety
/// As [`scalar_alias_bind_decl`].
// Cost: O(1) plus the subscript on the fused lane; the ten ops' cost
// otherwise.
pub(super) unsafe extern "C" fn element_bind_decl(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    let mut outcome = ElementBindDecl::Declined;
    {
        // SAFETY: see the function's safety contract; the borrows end before
        // `step` re-derives its own.
        let (vm, chunk) = unsafe { (&mut *interp, &*code) };
        let status = super::vm_jit_helpers::panic_boundary(|| {
            let r = vm.try_fused_element_bind_decl(chunk, op_idx as usize);
            vm.current_code = chunk as *const CompiledCode as usize;
            match r {
                Ok(o) => {
                    outcome = o;
                    JIT_STATUS_OK
                }
                Err(e) => super::vm_jit_helpers::park_err(vm, e),
            }
        });
        if status != JIT_STATUS_OK || outcome == ElementBindDecl::Done {
            return status;
        }
    }
    let ops: &[u32] = match outcome {
        ElementBindDecl::IndexedOnly => &[0, 4, 5, 6, 7, 8, 9],
        _ => &[0, 1, 2, 3, 4, 5, 6, 7, 8, 9],
    };
    for &k in ops {
        // SAFETY: the same pointers, passed on unchanged, for each op in turn.
        let status = unsafe { super::vm_jit_helpers::step(interp, code, op_idx + k, fns) };
        if status != JIT_STATUS_OK {
            return status;
        }
    }
    JIT_STATUS_OK
}
