//! Native int kernels: admission (ADR-19288 D1).
//!
//! Whether a routine may run as a kernel is decided from its signature and its
//! compiled bytecode alone, by a closed op list: an op not matched in [`scan`]
//! declines the routine, so a new opcode can only make kernels rarer, never
//! wrong. The abstract stack holds machine integers and comparison results;
//! control flow is forward-only (a kernel has no loop, so it needs no
//! back-edge poll). A join is either statement-level (nothing on the stack) or
//! an expression join (`$c ?? $a !! $b`): every edge into it carries the same
//! number of machine integers, which become the joined block's parameters.

use super::vm_kernel_compile::MAX_KERNEL_PARAMS;
use super::*;

/// Whether `cf`'s signature is one a kernel can bind: 0..=6 mandatory
/// positional `$` scalars, untyped or `Int`, with nothing else attached. A
/// parameterless routine (`sub answer() { 42 }`) binds nothing; its call
/// site sets the parser's callsite-line marker aside for it.
// Cost: O(p), p = parameters.
pub(super) fn admit_signature(cf: &CompiledFunction) -> Option<Vec<usize>> {
    let n = cf.param_defs.len();
    if n > MAX_KERNEL_PARAMS {
        return None;
    }
    if cf.is_cached
        || cf.is_rw
        || cf.is_raw
        || cf.uses_return_rw
        || cf.deprecated_info.is_some()
        || cf.has_inner_subs
        || cf.declares_inner_routines
        || cf.has_rw_positional_param
        || cf.has_sigilless_positional_param
        || cf.has_copy_positional_param
        || cf.aggregate_positional_params != 0
        || cf.return_smiley.is_some()
        || !matches!(cf.return_type.as_deref(), None | Some("Int"))
    {
        return None;
    }
    for pd in cf.param_defs.iter() {
        // `required` marks an explicit `!` and `multi_invocant` is the default;
        // neither changes how a positional scalar binds. A scalar's name is
        // stored without its `$`; an aggregate or code parameter keeps its sigil.
        let plain = !pd.named
            && !pd.slurpy
            && !pd.double_slurpy
            && !pd.onearg
            && !pd.sigilless
            && !pd.is_invocant
            && !pd.optional_marker
            && pd.default.is_none()
            && pd.where_constraint.is_none()
            && pd.sub_signature.is_none()
            && pd.outer_sub_signature.is_none()
            && pd.code_signature.is_none()
            && pd.literal_value.is_none()
            && pd.type_capture.is_none()
            && pd.traits.is_empty()
            && !pd.name.starts_with(['@', '%', '&', '$'])
            && matches!(pd.type_constraint.as_deref(), None | Some("Int"));
        if !plain {
            return None;
        }
    }
    // A parameterless routine records no slot table.
    if n == 0 {
        return Some(Vec::new());
    }
    let slots = cf.param_local_slots.as_ref()?.clone();
    if slots.len() != n {
        return None;
    }
    Some(slots)
}

/// The kind of an abstract stack entry.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum K {
    Int,
    Bool,
}

/// One forward pass over the ops: the abstract stack's kinds, the slots that
/// are definitely assigned, and the branch targets. `None` declines.
pub(super) struct Shape {
    pub(super) targets: std::collections::BTreeSet<usize>,
    /// Per branch target, how many machine integers every edge into it
    /// carries on the stack (0 for a statement-level join). A target equal
    /// to the op count is the end of the body: the value it carries is the
    /// one that falls off the end.
    pub(super) join_depth: std::collections::BTreeMap<usize, usize>,
    pub(super) self_name: Option<Symbol>,
    /// The value falling off the end is a comparison result (only admitted
    /// by [`scan_predicate`]).
    pub(super) result_bool: bool,
}

/// Whether `op` is a `SetVarDynamic` the kernel may treat as a plain slot
/// declaration: an ordinary non-dynamic `my` with a slot and nothing else.
pub(super) fn plain_decl(op: &OpCode) -> Option<u32> {
    match op {
        OpCode::SetVarDynamic {
            dynamic: false,
            local_slot: Some(slot),
            reset: crate::opcode::DeclReset::Fresh | crate::opcode::DeclReset::SeedIfUnbound,
            type_follows: false,
            bind_declaration: false,
            shadows_by_name: false,
            ..
        } => Some(*slot),
        _ => None,
    }
}

/// The integer constant at `idx`, when it is a plain `Int`.
pub(super) fn int_const(code: &CompiledCode, idx: u32) -> Option<i64> {
    match code.constants.get(idx as usize)?.view() {
        ValueView::Int(n) => Some(n),
        _ => None,
    }
}

// Cost: O(n), n = ops.
pub(super) fn scan(code: &CompiledCode, params: &[usize]) -> Option<Shape> {
    scan_ending(code, params, false, false)
}

/// [`scan`] for a sub kernel, which also admits `ReadonlyParamCell` on an
/// i64: the parameter returned bare, whose Scalar the kernel's result bit
/// carries to the interpreter boundary (ADR-19288 amendment A2). A callback
/// kernel's value is collected by its caller without that boundary, so it
/// keeps declining the op.
// Cost: O(n), n = ops.
pub(super) fn scan_sub(code: &CompiledCode, params: &[usize]) -> Option<Shape> {
    scan_ending(code, params, false, true)
}

/// [`scan`] for a predicate body (a `.grep` callback): the value falling off
/// the end may also be a comparison result.
// Cost: O(n), n = ops.
pub(super) fn scan_predicate(code: &CompiledCode, params: &[usize]) -> Option<Shape> {
    scan_ending(code, params, true, false)
}

fn scan_ending(
    code: &CompiledCode,
    params: &[usize],
    allow_bool: bool,
    allow_param_cell: bool,
) -> Option<Shape> {
    let ops = &code.ops;
    let len = ops.len();
    let mut targets = std::collections::BTreeSet::new();
    for (i, op) in ops.iter().enumerate() {
        if let OpCode::Jump(t) | OpCode::JumpIfFalse(t) | OpCode::JumpIfTrue(t) = op {
            let t = *t as usize;
            // Forward only: a kernel has no loops, so it needs no back-edge poll.
            // `t == len` jumps to the end with the body's value (`?? !!`).
            if t <= i || t > len {
                return None;
            }
            targets.insert(t);
        }
    }
    let nslots = code.locals.len();
    let mut assigned = vec![false; nslots];
    for &p in params {
        *assigned.get_mut(p)? = true;
    }
    // Per target: the assigned set flowing in along jumps (intersection).
    let mut incoming: std::collections::BTreeMap<usize, Vec<bool>> = Default::default();
    // Per target: the stack every edge into it carries (all `K::Int`).
    let mut join_stack: std::collections::BTreeMap<usize, Vec<K>> = Default::default();
    // A value that crosses an expression join loses where it came from, so a
    // routine with one never also tracks parameter cells (amendment A2).
    let mut value_join = false;
    let note_edge = |join_stack: &mut std::collections::BTreeMap<usize, Vec<K>>,
                     value_join: &mut bool,
                     t: usize,
                     carried: &[K]|
     -> Option<()> {
        if carried.iter().any(|k| *k != K::Int) {
            return None;
        }
        *value_join |= !carried.is_empty();
        match join_stack.get(&t) {
            Some(cur) if cur.as_slice() != carried => None,
            Some(_) => Some(()),
            None => {
                join_stack.insert(t, carried.to_vec());
                Some(())
            }
        }
    };
    let mut stack: Vec<K> = Vec::new();
    let mut live = true;
    let mut self_name: Option<Symbol> = None;
    let mut pending_decl: Option<u32> = None;
    let merge =
        |incoming: &mut std::collections::BTreeMap<usize, Vec<bool>>, t: usize, a: &[bool]| {
            incoming
                .entry(t)
                .and_modify(|cur| {
                    for (c, x) in cur.iter_mut().zip(a) {
                        *c &= *x;
                    }
                })
                .or_insert_with(|| a.to_vec());
        };
    for (i, op) in ops
        .iter()
        .enumerate()
        .map(|(i, op)| (i, Some(op)))
        .chain([(len, None)])
    {
        if targets.contains(&i) {
            // Falling through into a join is one more edge into it.
            if live {
                note_edge(&mut join_stack, &mut value_join, i, &stack)?;
            }
            let mut a = incoming.get(&i).cloned();
            if live {
                a = Some(match a {
                    Some(mut x) => {
                        for (c, y) in x.iter_mut().zip(&assigned) {
                            *c &= *y;
                        }
                        x
                    }
                    None => assigned.clone(),
                });
            }
            assigned = a?;
            stack = join_stack.get(&i)?.clone();
            live = true;
        }
        let Some(op) = op else { break };
        if !live {
            continue;
        }
        match op {
            OpCode::GetLocal(s) => {
                if !*assigned.get(*s as usize)? {
                    return None;
                }
                stack.push(K::Int);
            }
            OpCode::ReadonlyParamLocal(s) if allow_param_cell => {
                if !*assigned.get(*s as usize)? {
                    return None;
                }
                stack.push(K::Int);
            }
            OpCode::LoadConst(k) => {
                int_const(code, *k)?;
                stack.push(K::Int);
            }
            OpCode::Add
            | OpCode::Sub
            | OpCode::Mul
            | OpCode::IntDiv
            | OpCode::IntMod
            | OpCode::Mod => {
                if stack.pop()? != K::Int || stack.pop()? != K::Int {
                    return None;
                }
                stack.push(K::Int);
            }
            OpCode::NumLt
            | OpCode::NumLe
            | OpCode::NumGt
            | OpCode::NumGe
            | OpCode::NumEq
            | OpCode::NumNe
            | OpCode::DivisibleBy => {
                if stack.pop()? != K::Int || stack.pop()? != K::Int {
                    return None;
                }
                stack.push(K::Bool);
            }
            // A machine integer is in no container to read (#24881).
            OpCode::ContainerizePair | OpCode::DerefContainer | OpCode::DerefResult => {
                if *stack.last()? != K::Int {
                    return None;
                }
            }
            OpCode::ReadonlyParamCell if allow_param_cell => {
                if *stack.last()? != K::Int {
                    return None;
                }
            }
            OpCode::JumpIfFalse(t) | OpCode::JumpIfTrue(t) => {
                stack.pop()?;
                note_edge(&mut join_stack, &mut value_join, *t as usize, &stack)?;
                merge(&mut incoming, *t as usize, &assigned);
            }
            OpCode::Jump(t) => {
                note_edge(&mut join_stack, &mut value_join, *t as usize, &stack)?;
                merge(&mut incoming, *t as usize, &assigned);
                live = false;
            }
            OpCode::Return => {
                if stack.pop()? != K::Int || !stack.is_empty() {
                    return None;
                }
                live = false;
            }
            OpCode::SetVarDynamic { .. } => {
                let slot = plain_decl(op)?;
                if pending_decl.is_some()
                    || (slot as usize) >= nslots
                    || params.contains(&(slot as usize))
                {
                    return None;
                }
                pending_decl = Some(slot);
            }
            OpCode::SetLocalDecl {
                slot,
                explicit_init: true,
                typechecked: false,
            } => {
                if pending_decl != Some(*slot) || stack.pop()? != K::Int {
                    return None;
                }
                pending_decl = None;
                assigned[*slot as usize] = true;
            }
            OpCode::CallFunc {
                name_idx,
                arity,
                arg_sources_idx: None,
                literal_native_args: 0,
                ..
            } => {
                let sym = code.const_sym(*name_idx);
                if *arity as usize != params.len()
                    || code.lexical_routine_at(*name_idx).is_some()
                    || sym.flags() & crate::symbol::flags::NQP_OP != 0
                    || self_name.is_some_and(|s| s != sym)
                {
                    return None;
                }
                self_name = Some(sym);
                for _ in 0..*arity {
                    if stack.pop()? != K::Int {
                        return None;
                    }
                }
                stack.push(K::Int);
            }
            _ => return None,
        }
    }
    if pending_decl.is_some() {
        return None;
    }
    if value_join
        && ops.iter().any(|op| {
            matches!(
                op,
                OpCode::ReadonlyParamCell | OpCode::ReadonlyParamLocal(_)
            )
        })
    {
        return None;
    }
    // Falling off the end returns the value on top of the stack.
    let result_bool = live && stack.len() == 1 && stack[0] == K::Bool;
    if live && (stack.len() != 1 || (stack[0] != K::Int && !(allow_bool && result_bool))) {
        return None;
    }
    let join_depth = join_stack.iter().map(|(t, k)| (*t, k.len())).collect();
    Some(Shape {
        targets,
        join_depth,
        self_name,
        result_bool,
    })
}
