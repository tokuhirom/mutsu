//! A block's body with the private attributes it reads as captures
//! (ADR-22989).
//!
//! `{ $_ + $!k }` in a method reads `$!k` from a slot that the full closure
//! call seeds from `self`, after a check that there is one. A compiled body
//! that runs the block itself (`vm_spec_map_decl`) has the receiver at hand:
//! it runs this twin, the same ops at the same places, with every read of such
//! a slot turned into a read of an upvalue after the block's own.

use crate::light_closure_shape::LightClosureShape;
use crate::opcode::{CompiledCode, OpCode, UpvalueKey};
use crate::symbol::Symbol;
use crate::value::Value;

/// Whether `name` is a local's name for a private attribute with a `$`, `@` or
/// `%` sigil (`!k`, `@!l`, `%!h`).
// Cost: O(1).
pub fn is_private_attr_local(name: &str) -> bool {
    let bare = name.strip_prefix(['@', '%']).unwrap_or(name);
    bare.strip_prefix('!')
        .is_some_and(|n| n.starts_with(|c: char| c.is_alphabetic() || c == '_'))
}

impl CompiledCode {
    /// The twin of a block that reads private attributes and otherwise only
    /// computes with its parameters and captures. The upvalues it adds have no
    /// parent slot, and the attribute local's name. Its caller copies the
    /// results: a subscript at the end answers the element's value.
    // Cost: O(n + l), n = the size of the chunk, l = its locals.
    pub fn derive_attr_capture_code(&self) -> Option<CompiledCode> {
        let first = self.locals.iter().position(|n| is_private_attr_local(n))?;
        if self.is_routine
            || self.upvalue_parent_slots.len() != self.upvalue_syms.len()
            || !self.locals[first..]
                .iter()
                .all(|n| is_private_attr_local(n))
        {
            return None;
        }
        let first = first as u32;
        let upvalues = self.upvalue_syms.len() as u32;
        let constants = self.constants.len() as u32;
        let mut ops = Vec::with_capacity(self.ops.len());
        for (ip, op) in self.ops.iter().enumerate() {
            ops.push(match op {
                OpCode::GetLocal(slot) if *slot >= first => OpCode::GetUpvalue {
                    index: upvalues + (slot - first),
                    name_idx: constants + (slot - first),
                },
                // The check that there is a `self`: the caller has one.
                OpCode::GetSelfOrNoSelf(_) if matches!(self.ops.get(ip + 1), Some(OpCode::Pop)) => {
                    OpCode::LoadNil
                }
                OpCode::IndexTailElem { is_positional } => OpCode::Index {
                    is_positional: *is_positional,
                },
                // Every other op names no slot from `first` on.
                OpCode::KeyUpvalueAt {
                    key: UpvalueKey::Local(slot),
                    ..
                }
                | OpCode::ReadonlyParamLocal(slot)
                    if *slot >= first =>
                {
                    return None;
                }
                OpCode::KeyUpvalueAt { .. }
                | OpCode::GetLocal(_)
                | OpCode::GetGlobal(..)
                | OpCode::GetUpvalue { .. }
                | OpCode::IndexUpvalue { .. }
                | OpCode::KeyUpvalue { .. }
                | OpCode::LexImportBuiltinOp { .. }
                | OpCode::Jump(_)
                | OpCode::JumpIfFalse(_)
                | OpCode::JumpIfTrue(_) => op.clone(),
                op if LightClosureShape::op_is_pure(op) => op.clone(),
                _ => return None,
            });
        }
        let mut twin = self.clone();
        twin.ops = ops;
        for name in twin.locals.split_off(first as usize) {
            twin.upvalue_syms.push(Symbol::intern(&name));
            twin.upvalue_parent_slots.push(None);
            twin.constants.push(Value::str(name));
        }
        twin.needs_env_sync.truncate(first as usize);
        twin.restart_memos();
        Some(twin)
    }
}
