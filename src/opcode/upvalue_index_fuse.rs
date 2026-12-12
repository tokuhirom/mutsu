//! Fuse a captured array's element read, `GetUpvalue` ... `Index`, into
//! `OpCode::IndexUpvalue` (ADR-18637), and a captured hash's key read into
//! `OpCode::KeyUpvalue` (#19975), so the VM can read the element or the
//! entry from the captured cell's published snapshot instead of cloning the
//! container.
use super::*;

/// Where [`OpCode::KeyUpvalueAt`] reads its key: the one op the subscript
/// was, folded into the subscript op.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
pub enum UpvalueKey {
    /// `GetLocal(slot)`.
    Local(u32),
    /// `LoadConst(idx)`.
    Const(u32),
}

/// The most ops a fused subscript may span. A subscript that long is no
/// longer the hot shape this fusion is for.
const MAX_SUBSCRIPT_OPS: usize = 8;

/// Stack effect `(pops, pushes)` of an op allowed inside a fused subscript:
/// a read of a local or a constant, or integer arithmetic on them. None of
/// these can write a captured variable, so evaluating the subscript before
/// the upvalue is read (the fused order) observes the same upvalue as
/// evaluating it after (the source order). Any other op stops the fusion.
// Cost: O(1).
fn pure_subscript_op_effect(op: &OpCode) -> Option<(usize, usize)> {
    match op {
        OpCode::GetLocal(_) | OpCode::LoadConst(_) => Some((0, 1)),
        OpCode::Add | OpCode::Sub | OpCode::Mul | OpCode::BitAnd => Some((2, 1)),
        _ => None,
    }
}

impl CompiledCode {
    /// Rewrite each recorded `@var[subscript]` / `%var{subscript}` candidate
    /// (`upvalue_index_candidates`) whose variable read became
    /// `GetUpvalue { index, name_idx }` at `p`, and whose subscript up to the
    /// `Index` at `q` is pure subscript ops only, into `Jump(p + 1)` at `p`
    /// and `IndexUpvalue { index, name_idx }` (positional) or
    /// `KeyUpvalue { index, name_idx }` (associative) at `q`. An associative
    /// subscript that is a single `GetLocal` / `LoadConst` is folded in too:
    /// `Jump(q)` at `p` skips it and `q` becomes `KeyUpvalueAt`, which reads
    /// the key in place (#21212). The rewrite is in place, so no op moves and
    /// no jump target changes. The compiler records a candidate only for a
    /// single-op variable read, so control enters the span only at `p`; the
    /// pure ops hold no jump either.
    // Cost: O(c * MAX_SUBSCRIPT_OPS), c = candidates.
    pub(crate) fn fuse_upvalue_index_reads(&mut self) {
        let candidates = std::mem::take(&mut self.upvalue_index_candidates);
        for (p, q) in candidates {
            let (p, q) = (p as usize, q as usize);
            if q <= p || q - p > MAX_SUBSCRIPT_OPS + 1 || q >= self.ops.len() {
                continue;
            }
            let OpCode::GetUpvalue { index, name_idx } = self.ops[p] else {
                continue;
            };
            let OpCode::Index { is_positional } = self.ops[q] else {
                continue;
            };
            // Every op strictly between the read and the `Index` must be a
            // pure subscript op, never consuming the upvalue's own value, and
            // together they must leave exactly the subscript on the stack.
            let mut depth = Some(0usize);
            for op in &self.ops[p + 1..q] {
                depth = depth.and_then(|d| {
                    let (pops, pushes) = pure_subscript_op_effect(op)?;
                    Some(d.checked_sub(pops)? + pushes)
                });
            }
            if depth != Some(1) {
                continue;
            }
            let key = match (is_positional, q - p, &self.ops[p + 1]) {
                (false, 2, OpCode::GetLocal(slot)) => Some(UpvalueKey::Local(*slot)),
                (false, 2, OpCode::LoadConst(idx)) => Some(UpvalueKey::Const(*idx)),
                _ => None,
            };
            if let Some(key) = key {
                self.ops[p] = OpCode::Jump(q as i32);
                self.ops[q] = OpCode::KeyUpvalueAt {
                    index,
                    name_idx,
                    key,
                };
                continue;
            }
            self.ops[p] = OpCode::Jump((p + 1) as i32);
            self.ops[q] = if is_positional {
                OpCode::IndexUpvalue { index, name_idx }
            } else {
                OpCode::KeyUpvalue { index, name_idx }
            };
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn fused(ops: Vec<OpCode>) -> Vec<OpCode> {
        let mut code = CompiledCode::new();
        let last = ops.len() as u32 - 1;
        code.ops = ops;
        code.upvalue_index_candidates = vec![(0, last)];
        code.fuse_upvalue_index_reads();
        code.ops
    }

    #[test]
    fn fuses_a_pure_subscript() {
        let ops = fused(vec![
            OpCode::GetUpvalue {
                index: 0,
                name_idx: 4,
            },
            OpCode::GetLocal(1),
            OpCode::LoadConst(5),
            OpCode::BitAnd,
            OpCode::Index {
                is_positional: true,
            },
        ]);
        assert!(matches!(ops[0], OpCode::Jump(1)));
        assert!(matches!(
            ops[4],
            OpCode::IndexUpvalue {
                index: 0,
                name_idx: 4
            }
        ));
    }

    #[test]
    fn fuses_an_associative_subscript() {
        let ops = fused(vec![
            OpCode::GetUpvalue {
                index: 0,
                name_idx: 4,
            },
            OpCode::GetLocal(1),
            OpCode::Index {
                is_positional: false,
            },
        ]);
        assert!(matches!(ops[0], OpCode::Jump(2)));
        assert!(matches!(
            ops[2],
            OpCode::KeyUpvalueAt {
                index: 0,
                name_idx: 4,
                key: UpvalueKey::Local(1),
            }
        ));
        let ops = fused(vec![
            OpCode::GetUpvalue {
                index: 0,
                name_idx: 4,
            },
            OpCode::LoadConst(7),
            OpCode::Index {
                is_positional: false,
            },
        ]);
        assert!(matches!(ops[0], OpCode::Jump(2)));
        assert!(matches!(
            ops[2],
            OpCode::KeyUpvalueAt {
                key: UpvalueKey::Const(7),
                ..
            }
        ));
        // A computed key keeps the key on the stack.
        let ops = fused(vec![
            OpCode::GetUpvalue {
                index: 0,
                name_idx: 4,
            },
            OpCode::GetLocal(1),
            OpCode::LoadConst(5),
            OpCode::Add,
            OpCode::Index {
                is_positional: false,
            },
        ]);
        assert!(matches!(ops[0], OpCode::Jump(1)));
        assert!(matches!(
            ops[4],
            OpCode::KeyUpvalue {
                index: 0,
                name_idx: 4
            }
        ));
    }

    #[test]
    fn leaves_other_shapes_alone() {
        // An op that consumes the upvalue's value before any `Index`.
        let ops = fused(vec![
            OpCode::GetUpvalue {
                index: 0,
                name_idx: 4,
            },
            OpCode::LoadConst(5),
            OpCode::Add,
            OpCode::LoadConst(5),
            OpCode::Index {
                is_positional: true,
            },
        ]);
        assert!(matches!(ops[0], OpCode::GetUpvalue { .. }));
        // A subscript that calls something.
        let ops = fused(vec![
            OpCode::GetUpvalue {
                index: 0,
                name_idx: 4,
            },
            OpCode::Jump(3),
            OpCode::LoadConst(5),
            OpCode::Index {
                is_positional: true,
            },
        ]);
        assert!(matches!(ops[0], OpCode::GetUpvalue { .. }));
    }
}
