//! A nested element as a method's argument (`$o.m(%h<a><b>)`) when a level on
//! the way does not exist. The argument is compiled as an ordinary read, whose
//! missing level is `Any` and belongs to nothing; a parameter that binds the
//! element's container needs the location instead. This happens once per
//! element at most, so the ops of the read are run again, as locations, rather
//! than having every such argument ask the callee first.
//!
//! Only ops whose second run shows nothing are run again. The compiler asks
//! the callee up front for every other subscript
//! (`Compiler::compile_nested_method_arg`).

use super::*;
use std::ops::Range;

/// One subscript of the argument's path.
struct Level {
    /// The ops that push its key.
    key: Range<usize>,
    /// Its op.
    at: usize,
    is_positional: bool,
}

/// `(pops, pushes)` of an op that a key may consist of.
// Cost: O(1).
fn key_op_effect(op: &OpCode) -> Option<(usize, usize)> {
    match op {
        OpCode::GetLocal(_)
        | OpCode::GetGlobal(..)
        | OpCode::GetLexFree { .. }
        | OpCode::GetUpvalue { .. }
        | OpCode::LoadConst(_)
        | OpCode::MakeLambda(..) => Some((0, 1)),
        OpCode::Add | OpCode::Sub | OpCode::Mul => Some((2, 1)),
        OpCode::FatalizeCallResult => Some((1, 1)),
        _ => None,
    }
}

/// The first op of the key that ends before `end`.
// Cost: O(n), n = ops of the key.
fn key_start(code: &CompiledCode, end: usize) -> Option<usize> {
    let (mut at, mut wanted) = (end, 1usize);
    while wanted > 0 {
        at = at.checked_sub(1)?;
        let (pops, pushes) = key_op_effect(code.ops.get(at)?)?;
        wanted = wanted.checked_sub(pushes)? + pops;
    }
    Some(at)
}

/// Whether `op` reads a scalar attribute (`$!x`).
// Cost: O(1).
fn reads_attribute(code: &CompiledCode, op: &OpCode) -> bool {
    matches!(op, OpCode::GetLocal(slot)
        if code.locals.get(*slot as usize).is_some_and(|name| name.starts_with('!')))
}

/// The op that reads the root of the path whose last subscript is op `last`,
/// and the subscripts before that one, outermost first. `None` for an argument
/// that is no path of more than one subscript over a variable; the compiler
/// reads the root of a single one as its container itself, but for an
/// attribute's.
// Cost: O(n), n = ops of the argument.
fn path_before(code: &CompiledCode, last: usize) -> Option<(OpCode, usize, Vec<Level>)> {
    let mut levels = Vec::new();
    let mut end = key_start(code, last)?;
    loop {
        let mut at = end.checked_sub(1)?;
        // Under `use fatal` each read is followed by a check of its result.
        while matches!(code.ops.get(at)?, OpCode::FatalizeCallResult) {
            at = at.checked_sub(1)?;
        }
        // A subscript of a captured variable reads it itself; the jump that
        // stands where the read was skips nothing else.
        let (is_positional, captured) = match code.ops.get(at)? {
            OpCode::Index { is_positional } => (*is_positional, None),
            OpCode::IndexUpvalue { index, name_idx } => (true, Some((*index, *name_idx))),
            OpCode::KeyUpvalue { index, name_idx }
            | OpCode::KeyUpvalueAt {
                index, name_idx, ..
            } => (false, Some((*index, *name_idx))),
            root @ (OpCode::GetLocal(_)
            | OpCode::GetGlobal(..)
            | OpCode::GetArrayVar(_)
            | OpCode::GetHashVar(_)
            | OpCode::GetOurVar(_)
            | OpCode::GetLexFree { .. }
            | OpCode::GetUpvalue { .. })
                if !levels.is_empty() || reads_attribute(code, root) =>
            {
                levels.reverse();
                return Some((root.clone(), at, levels));
            }
            _ => return None,
        };
        let start = key_start(code, at)?;
        levels.push(Level {
            key: start..at,
            at,
            is_positional,
        });
        if let Some((index, name_idx)) = captured {
            levels.reverse();
            let read = start.checked_sub(1)?;
            return Some((OpCode::GetUpvalue { index, name_idx }, read, levels));
        }
        end = start;
    }
}

impl Interpreter {
    /// Replace the receiver of the subscript op `last`, below its key on the
    /// stack, with the location its path names. `false`, with the stack as it
    /// was, when the path cannot be read again.
    // Cost: O(n), n = ops of the argument, each at its own cost.
    #[cold]
    #[inline(never)]
    pub(super) fn locate_missing_path(
        &mut self,
        code: &CompiledCode,
        last: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<bool, RuntimeError> {
        let Some((root, root_at, levels)) = path_before(code, last) else {
            return Ok(false);
        };
        let Some(receiver) = self.stack.len().checked_sub(2) else {
            return Ok(false);
        };
        let read = self.stack.split_off(receiver);
        self.read_path_root(code, &root, root_at, compiled_fns)?;
        for level in levels {
            // An object answers its own `AT-KEY`, which must not run twice.
            if self.stack.last().is_some_and(|held| {
                matches!(held.deref_container().view(), ValueView::Instance { .. })
            }) {
                self.stack.truncate(receiver);
                self.stack.extend(read);
                return Ok(false);
            }
            for at in level.key {
                self.run_op_again(code, at, compiled_fns)?;
            }
            self.with_key_site(code, level.at, 0, |vm| {
                vm.exec_index_autovivify_lazy_op(false, level.is_positional)
            })?;
        }
        self.stack.extend(read.into_iter().skip(1));
        Ok(true)
    }

    /// Push the variable `root` reads, as its container while it holds nothing.
    // Cost: as the deferred read of the variable.
    fn read_path_root(
        &mut self,
        code: &CompiledCode,
        root: &OpCode,
        at: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let mut ip = at;
        let (name_idx, upvalue) = match root {
            OpCode::GetLocal(slot) => return self.exec_get_local_deferred_op(code, *slot, at),
            OpCode::GetUpvalue { index, name_idx } => (*name_idx, Some(*index)),
            OpCode::GetLexFree { name_idx, .. } | OpCode::GetGlobal(name_idx, _) => {
                (*name_idx, None)
            }
            _ => return self.run_op_again(code, at, compiled_fns),
        };
        if let Some(index) = upvalue {
            // The op at `at` is a jump when the read was fused.
            self.exec_get_upvalue_op(code, index, name_idx, &mut ip)?;
        } else {
            self.run_op_again(code, at, compiled_fns)?;
        }
        self.root_deferred_element_at_top(code, name_idx, upvalue, at);
        Ok(())
    }

    // Cost: as the op.
    fn run_op_again(
        &mut self,
        code: &CompiledCode,
        at: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let mut ip = at;
        let polls = crate::vm::vm_poll::DispatchPolls::enter(code);
        self.exec_one_single(code, &mut ip, compiled_fns, polls)
    }
}
