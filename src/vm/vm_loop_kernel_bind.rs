//! Binds inside a loop kernel (ADR-9291 D7, the bind part): `$t := @a` /
//! `$t := %h` (`BindLocalAggregate`), `$t := $u` (`BindLocalScalar`) and
//! `$t := <constant>` (`LoadConst` then `BindLocalValue`).
//!
//! Each of these binds leaves the target slot (and, for an aggregate, the
//! source's) in a state that depends only on what the source slot holds,
//! or on the constant. Running the bind again while nothing else touches
//! either slot leaves the same state: an aggregate bind checks that and does
//! nothing (`aggregate_bind_settled`); a scalar bind reseats the same
//! container; a constant bind refills the target's cell with the same value.
//! A region that uses neither slot anywhere else and makes no call (a callee
//! could rebind a captured name) changes none of what the bind wrote. So the
//! kernel runs each such bind once per run, through [`loop_bind_once`] at
//! its place in the first iteration that reaches it, and skips it afterwards.
//!
//! A bail after that first run reruns its iteration on the generic path,
//! which runs the bind again; a second run of a bind is a no-op, so the rerun
//! sees what one run would have left. The flags live in
//! `LoopCtx::binds_done`, one bit per bind site, cleared by every entry.

use super::vm_kernel_elem::{KERNEL_ELEM_DECLINE, KERNEL_ELEM_OK};
use super::vm_loop_kernel_compile::LoopCtx;
use super::*;

/// The most bind sites one kernel takes: the bits of `LoopCtx::binds_done`.
pub(super) const MAX_BIND_SITES: usize = 64;

/// The kinds of bind [`loop_bind_once`] runs, the top bits of its input word.
const BIND_AGGREGATE: u64 = 0;
const BIND_SCALAR: u64 = 1;
const BIND_CONST: u64 = 2;
const BIND_DECL: u64 = 3;
const BIND_SIGILLESS: u64 = 4;

/// Ops of a `my $x := $u` statement ([`decl_bind_at`]).
pub(super) const DECL_BIND_LEN: usize = 8;

/// The target and source slots of a `my $x := $u` statement starting at `ip`
/// (ADR-9291 D11): `SetVarDynamic { bind_declaration: true, local_slot:
/// Some(x), .. }; GetLocal(u); ContainerizePair; WrapVarRef { slot: u };
/// MarkBindContext; MarkVarDeclContext; MarkScalarBindContext; SetLocal(x)`,
/// the shape `try_fused_scalar_alias_bind_decl` serves. A kernel runs it once
/// per run: a fresh `$x` bound to `$u`'s container each iteration is the same
/// binding while nothing else names either slot, and no closure can hold an
/// earlier iteration's `$x` in a region that makes no call (`binds_admitted`).
// Cost: O(1).
pub(super) fn decl_bind_at(code: &CompiledCode, ip: usize) -> Option<(u32, u32)> {
    let [
        OpCode::SetVarDynamic {
            name_idx,
            dynamic: false,
            local_slot: Some(dst),
            reset: crate::opcode::DeclReset::Fresh,
            type_follows: false,
            bind_declaration: true,
            shadows_by_name: false,
        },
        OpCode::GetLocal(src),
        OpCode::ContainerizePair,
        OpCode::WrapVarRef { slot: wrap, .. },
        OpCode::MarkBindContext,
        OpCode::MarkVarDeclContext,
        OpCode::MarkScalarBindContext,
        OpCode::SetLocal(store),
    ] = code.ops.get(ip..ip + DECL_BIND_LEN)?
    else {
        return None;
    };
    (wrap == src
        && store == dst
        && src != dst
        && code.locals_sym.get(*dst as usize).copied() == Some(code.const_sym(*name_idx)))
    .then_some((*dst, *src))
}

/// Ops of a `my \y = $u` statement ([`sigilless_bind_at`]).
pub(super) const SIGILLESS_BIND_LEN: usize = 9;

/// The target and source slots of a `my \y = $u` statement starting at `ip`
/// (#22399): `SetVarDynamic { bind_declaration: true, local_slot: Some(y),
/// .. }; GetLocal(u); ContainerizePair; WrapVarRef { slot: u };
/// MarkSigillessBindSource; MarkBindContext; MarkConstantContext;
/// SetLocalDecl { slot: y, .. }; MarkSigillessBind { .. }`. Like
/// [`decl_bind_at`]'s statement it seats `$u`'s container in `y`, so a kernel
/// runs it once per run (its writability verdict depends only on that
/// container).
// Cost: O(1).
pub(super) fn sigilless_bind_at(code: &CompiledCode, ip: usize) -> Option<(u32, u32)> {
    let [
        OpCode::SetVarDynamic {
            name_idx,
            dynamic: false,
            local_slot: Some(dst),
            reset: crate::opcode::DeclReset::Fresh,
            type_follows: false,
            bind_declaration: true,
            shadows_by_name: false,
        },
        OpCode::GetLocal(src),
        OpCode::ContainerizePair,
        OpCode::WrapVarRef { slot: wrap, .. },
        OpCode::MarkSigillessBindSource,
        OpCode::MarkBindContext,
        OpCode::MarkConstantContext,
        OpCode::SetLocalDecl { slot: store, .. },
        OpCode::MarkSigillessBind { .. },
    ] = code.ops.get(ip..ip + SIGILLESS_BIND_LEN)?
    else {
        return None;
    };
    (wrap == src
        && store == dst
        && src != dst
        && code.locals_sym.get(*dst as usize).copied() == Some(code.const_sym(*name_idx)))
    .then_some((*dst, *src))
}

/// How many ops the bind declaration statement at `ip` spans: `my $x := $u`
/// ([`decl_bind_at`]) or `my \y = $u` ([`sigilless_bind_at`]).
// Cost: O(1).
pub(super) fn decl_bind_len(code: &CompiledCode, ip: usize) -> Option<usize> {
    if decl_bind_at(code, ip).is_some() {
        Some(DECL_BIND_LEN)
    } else if sigilless_bind_at(code, ip).is_some() {
        Some(SIGILLESS_BIND_LEN)
    } else {
        None
    }
}

/// The target and source slots of the bind at `ip`, if it is one a kernel
/// runs once (a constant bind names its target twice).
// Cost: O(1).
pub(super) fn bind_site(code: &CompiledCode, ip: usize) -> Option<(u32, u32)> {
    match code.ops.get(ip)? {
        OpCode::BindLocalAggregate { target, source, .. }
        | OpCode::BindLocalScalar { target, source, .. } => Some((*target, *source)),
        OpCode::BindLocalValue {
            target,
            marks_folded: true,
        } if bind_const(code, ip).is_some() => Some((*target, *target)),
        OpCode::SetVarDynamic { .. } => {
            decl_bind_at(code, ip).or_else(|| sigilless_bind_at(code, ip))
        }
        _ => None,
    }
}

/// The constant a `BindLocalValue` at `ip` binds: the `LoadConst` right
/// before it.
// Cost: O(1).
pub(super) fn bind_const(code: &CompiledCode, ip: usize) -> Option<u32> {
    match code.ops.get(ip.checked_sub(1)?)? {
        OpCode::LoadConst(c) => Some(*c),
        _ => None,
    }
}

/// Whether the binds of a region can run once per kernel run: no call in
/// the region, no other use of a bind's slots (`used`: every slot the
/// region's other ops name), and each bind's [`bind_index`] below
/// [`MAX_BIND_SITES`].
// Cost: O(b * (u + i)), b = binds, u = slots the region uses, i = ops
// before the last bind.
pub(super) fn binds_admitted(
    code: &CompiledCode,
    binds: &[(usize, u32, u32)],
    calls: bool,
    used: &[u32],
    aliases: &[(u32, u32)],
) -> bool {
    // Two binds of one target (`$t := @a` in one branch, `$t := @b` in the
    // other) each change what the other wrote: neither is settled.
    let one_target = |t: u32| binds.iter().filter(|b| b.1 == t).count() == 1;
    binds.is_empty()
        || (!calls
            && binds.iter().all(|&(ip, t, s)| {
                // An alias bind's source is a lane the region uses, and its
                // target's reads are that lane's (`alias_binds`).
                (aliases.contains(&(t, s)) || (!used.contains(&t) && !used.contains(&s)))
                    && one_target(t)
                    && (bind_index(code, ip) as usize) < MAX_BIND_SITES
            }))
}

/// The binds of a region whose target is an alias of its source's lane
/// (#22399): `my $y := $i` ([`decl_bind_at`]) or `$y := $i`
/// (`BindLocalScalar` of a local), with `$i` a scalar the region may read and
/// write, where every other use of `$y` in the region is a plain `GetLocal`
/// (`used` holds one entry per use, `plain_reads` the plain reads by ip)
/// after the bind in its segment, and the bind comes before any jump of that
/// segment. `excluded` are the slots the region declares, iterates or
/// subscripts; `written` the ones it stores into (the source may be one).
///
/// After the bind both slots hold one container, so a read of `$y` is a
/// read of `$i`: the kernel reads `$i`'s lane for it, and runs the bind once
/// per run (its first iteration reaches it before any read of `$y`). The
/// exit's writeback of `$i` stores through the shared container, which is
/// `$y`'s too.
// Cost: O(b * (u + n)), b = binds, u = uses, n = ops of a segment.
pub(super) fn alias_binds(
    code: &CompiledCode,
    segments: &[(usize, usize, usize)],
    binds: &[(usize, u32, u32)],
    (used, plain_reads, written): (&[u32], &[(usize, u32)], &[u32]),
    excluded: &[u32],
) -> Vec<(u32, u32)> {
    let mut out = Vec::new();
    for &(ip, t, s) in binds {
        let scalar = match code.ops.get(ip) {
            Some(OpCode::BindLocalScalar {
                lex_free: false, ..
            }) => true,
            Some(OpCode::SetVarDynamic { .. }) => decl_bind_len(code, ip).is_some(),
            _ => false,
        };
        let uses = |x: u32| used.iter().filter(|&&u| u == x).count();
        let Some(&(seg_start, seg_end, _)) = segments.iter().find(|&&(a, e, _)| a <= ip && ip < e)
        else {
            continue;
        };
        let straight = code.ops[seg_start..ip].iter().all(|op| {
            !matches!(
                op,
                OpCode::Jump(_)
                    | OpCode::JumpIfFalse(_)
                    | OpCode::JumpIfTrue(_)
                    | OpCode::JumpIfNotNil(_)
                    | OpCode::WhileLoop { .. }
                    | OpCode::ForLoop(_)
                    | OpCode::GivenEnter { .. }
            )
        });
        let reads: Vec<usize> = plain_reads
            .iter()
            .filter(|r| r.1 == t)
            .map(|r| r.0)
            .collect();
        if scalar
            && s != t
            && (uses(t) > 0 || uses(s) > 0)
            && straight
            && !excluded.contains(&t)
            && !written.contains(&t)
            && !excluded.contains(&s)
            && uses(t) == reads.len()
            && reads.iter().all(|&r| ip < r && r < seg_end)
            // Neither end is another bind's: a rebound source or a chain
            // of aliases moves what the lane stands for.
            && binds.iter().all(|b| b.0 == ip || (b.1 != t && b.1 != s && b.2 != t))
            && !super::vm_kernel_elem::kernel_elem_slot_ok(code, s)
            && !super::vm_kernel_hash::kernel_hash_slot_ok(code, s)
        {
            out.push((t, s));
        }
    }
    out
}

/// The bit of the bind at `ip` in `LoopCtx::binds_done`: the binds of the
/// code before it. Distinct for distinct binds of one code.
// Cost: O(i), i = ops before `ip` (compile time).
pub(super) fn bind_index(code: &CompiledCode, ip: usize) -> u32 {
    (0..ip).filter(|&i| bind_site(code, i).is_some()).count() as u32
}

/// Run the bind at bind index `b` once. `*out`'s input word is
/// `kind << 33 | name_idx << 1 | flag`: `BindLocalAggregate { target:
/// slot, source: a, name_idx, decont: flag }`, `BindLocalScalar { target:
/// slot, source: a, name_idx, lex_free: flag }`, or constant `a` pushed and bound by
/// `BindLocalValue { target: slot, marks_folded: true }`. Declines (the
/// kernel bails) when the bind raised.
///
/// # Safety
/// `interp` is the live interpreter and `ctx` the loop context the kernel
/// entry passed in, with `ctx.code` the region's code; `out` is readable.
// Cost: the bind's (`exec_bind_local_{aggregate,scalar,value}_op`).
pub(super) unsafe extern "C" fn loop_bind_once(
    interp: *mut Interpreter,
    ctx: *mut LoopCtx,
    slot: u32,
    a: i64,
    b: i64,
    out: *mut u64,
) -> u32 {
    // SAFETY: see the function's safety contract; the kernel holds no other
    // reference into the interpreter or its code while a helper runs.
    let (interp, code, word) = unsafe { (&mut *interp, &*(*ctx).code, *out) };
    let name_idx = ((word >> 1) & 0xffff_ffff) as u32;
    let done = match word >> 33 {
        BIND_AGGREGATE => {
            interp.exec_bind_local_aggregate_op(code, slot, a as u32, (name_idx, word & 1 == 1))
        }
        BIND_SCALAR => {
            let lex_free = word & 1 == 1;
            // A `lex_free` general read looks at the op at the bind's ip: the
            // `b`-th bind site (found once per run; no other bind reads it).
            let ip = if lex_free {
                match (0..code.ops.len())
                    .filter(|&i| bind_site(code, i).is_some())
                    .nth(b as usize)
                {
                    Some(ip) => ip,
                    None => return KERNEL_ELEM_DECLINE,
                }
            } else {
                0
            };
            interp.exec_bind_local_scalar_op(code, slot, a as u32, name_idx, lex_free, ip)
        }
        BIND_SIGILLESS => {
            // The statement's ip: the `b`-th bind site (found once per run).
            // Its nine ops run as compiled; none calls anything.
            let Some(ip) = (0..code.ops.len())
                .filter(|&i| bind_site(code, i).is_some())
                .nth(b as usize)
            else {
                return KERNEL_ELEM_DECLINE;
            };
            let fns = crate::opcode::CompiledFns::default();
            let mut r = Ok(());
            for at in ip..ip + SIGILLESS_BIND_LEN {
                let mut next = at;
                r = interp.exec_one_single(
                    code,
                    &mut next,
                    &fns,
                    crate::vm::vm_poll::DispatchPolls::enter(code),
                );
                if r.is_err() || next != at + 1 {
                    return KERNEL_ELEM_DECLINE;
                }
            }
            r
        }
        BIND_DECL => {
            // The statement's ip: the `b`-th bind site (found once per run).
            let Some(ip) = (0..code.ops.len())
                .filter(|&i| bind_site(code, i).is_some())
                .nth(b as usize)
            else {
                return KERNEL_ELEM_DECLINE;
            };
            if !interp.try_fused_scalar_alias_bind_decl(code, ip) {
                return KERNEL_ELEM_DECLINE;
            }
            Ok(())
        }
        _ => match code.constants.get(a as usize) {
            Some(c) => {
                interp.stack.push(c.clone());
                interp.exec_bind_local_value_op(code, slot, true)
            }
            None => return KERNEL_ELEM_DECLINE,
        },
    };
    if done.is_err() {
        return KERNEL_ELEM_DECLINE;
    }
    // SAFETY: as above.
    unsafe { (*ctx).binds_done |= 1u64 << (b as u64 & 63) };
    KERNEL_ELEM_OK
}

impl super::vm_loop_kernel_emit::Em<'_, '_> {
    /// The bind at `ip` (a [`bind_site`]): a call of [`loop_bind_once`]
    /// unless its bit in `LoopCtx::binds_done` is set; a decline bails.
    // Cost: O(1) instructions; per iteration a load and a test once bound.
    pub(super) fn bind_once_emit(&mut self, ip: usize) -> Option<()> {
        let (target, source, word) = match self.code.ops.get(ip)? {
            OpCode::BindLocalAggregate {
                target,
                source,
                name_idx,
                decont,
            } => (
                *target,
                *source,
                BIND_AGGREGATE << 33 | u64::from(*name_idx) << 1 | u64::from(*decont),
            ),
            OpCode::BindLocalScalar {
                target,
                source,
                name_idx,
                lex_free,
            } => (
                *target,
                *source,
                BIND_SCALAR << 33 | u64::from(*name_idx) << 1 | u64::from(*lex_free),
            ),
            OpCode::BindLocalValue { target, .. } => {
                (*target, bind_const(self.code, ip)?, BIND_CONST << 33)
            }
            OpCode::SetVarDynamic { .. } => match decl_bind_at(self.code, ip) {
                Some((dst, src)) => (dst, src, BIND_DECL << 33),
                None => {
                    let (dst, src) = sigilless_bind_at(self.code, ip)?;
                    (dst, src, BIND_SIGILLESS << 33)
                }
            },
            _ => return None,
        };
        let k = bind_index(self.code, ip);
        let mf = MemFlagsData::trusted();
        let off = std::mem::offset_of!(LoopCtx, binds_done) as i32;
        let done = self.b.ins().load(types::I64, mf, self.ctxp, off);
        let bit = self.b.ins().band_imm_u(done, 1i64 << k);
        let run = self.b.create_block();
        let next = self.b.create_block();
        self.b.ins().brif(bit, next, &[], run, &[]);
        self.b.switch_to_block(run);
        let cell =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        let n = self.b.ins().iconst(types::I64, word as i64);
        self.b.ins().stack_store(self.ptr, n, cell, 0);
        let out = self.b.ins().stack_addr(self.ptr, cell, 0);
        let (interp, _) = self.elem_ptrs();
        let slot_v = self.b.ins().iconst(types::I32, i64::from(target));
        let a = self.b.ins().iconst(types::I64, i64::from(source));
        let b = self.b.ins().iconst(types::I64, i64::from(k));
        let fp = self
            .b
            .ins()
            .iconst(self.ptr, loop_bind_once as *const () as i64);
        let call = self.b.ins().call_indirect(
            self.elem.read2,
            fp,
            &[interp, self.ctxp, slot_v, a, b, out],
        );
        let status = self.b.inst_results(call)[0];
        self.guard_status(status);
        self.b.ins().jump(next, &[]);
        self.b.switch_to_block(next);
        Some(())
    }
}

use cranelift_codegen::ir::{InstBuilder, MemFlagsData, StackSlotData, StackSlotKind, types};
