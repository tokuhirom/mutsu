//! The frameless form of a small closure body over captured scalars:
//! `{ $n++ }`, `{ $sum += $_ }`, `{ $last = $_ if $_ > $last }`, `{ $_ + $k }`.
//!
//! Such a body computes on its arguments, constants and captured variables and
//! stores the results into captured variables. [`CellLeaf::of`] translates it
//! into a list of ops the closure call runs without a frame
//! (`vm/vm_cell_leaf.rs`). The run keeps what the body assigns aside and writes
//! the variables at its end, so until then it can give up with nothing changed
//! and leave the body to the ordinary call.
//!
//! The list is kept in the chunk's JIT state and compiled once per chunk.

use super::int_leaf::IntLeafOp;
use super::{CompiledCode, CompoundBaseOp, OpCode};
use crate::symbol::Symbol;
use crate::value::Value;
use std::sync::atomic::{AtomicU8, Ordering};

/// The most ops a cell leaf may have.
pub const MAX_CELL_LEAF_OPS: usize = 32;
/// The most captured variables it may name.
pub const MAX_CELL_LEAF_CELLS: usize = 4;

/// A numeric comparison of two operands.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CellLeafCmp {
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
}

/// One op of a cell leaf: a stack machine over values.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CellLeafOp {
    /// Do nothing (an op the run has settled beforehand).
    Nop,
    /// Push argument `n`.
    Param(u8),
    /// Push constant `n` of the chunk.
    Const(u32),
    /// Push a truth value.
    Bool(bool),
    /// Push the value of variable `n`.
    Cell(u8),
    /// Pop two operands, push the result.
    Arith(IntLeafOp),
    Compare(CellLeafCmp),
    DivisibleBy {
        negated: bool,
    },
    /// `++`/`--` on variable `cell`, pushing the new or the old value.
    Step {
        cell: u8,
        increment: bool,
        prefix: bool,
    },
    /// Pop an operand, combine it into variable `cell`, push the new value.
    Update {
        cell: u8,
        op: IntLeafOp,
    },
    /// Pop a value into variable `n`.
    Store(u8),
    /// Drop the top value, a plain scalar.
    Drop,
    /// Pop a condition; go on at op `n` when it is false.
    JumpIfFalse(u32),
    /// Go on at op `n`.
    Jump(u32),
    /// End the body with the container of variable `n`.
    AnswerCell(u8),
    /// End the body with the container of the topic, a loop's element.
    AnswerTopic,
}

/// A captured variable the leaf names.
#[derive(Clone, Copy, Debug)]
pub struct CellLeafVar {
    pub sym: Symbol,
    /// Where the chunk's constants hold the name.
    pub name_idx: u32,
    /// Its entry in the closure's upvalue array.
    pub upvalue: Option<u32>,
    pub written: bool,
}

/// A body's cell leaf form.
#[derive(Debug)]
pub struct CellLeaf {
    pub ops: Box<[CellLeafOp]>,
    pub vars: Box<[CellLeafVar]>,
    /// The body ends in the container of its topic ([`CellLeafOp::AnswerTopic`]).
    pub answers_topic: bool,
    /// How many runs in a row gave up.
    misses: AtomicU8,
}

/// After this many runs in a row that gave up, a leaf is not tried again: its
/// body works on values it does not compute with.
const MAX_MISSES: u8 = 32;

/// The variables found so far.
struct Vars<'c> {
    cc: &'c CompiledCode,
    list: Vec<CellLeafVar>,
}

impl Vars<'_> {
    /// The number of the variable constant `name_idx` names.
    // Cost: O(u), u = the chunk's upvalues.
    fn find(&mut self, name_idx: u32, written: bool) -> Option<u8> {
        let sym = self.cc.const_sym(name_idx);
        if let Some(at) = self.list.iter().position(|v| v.sym == sym) {
            self.list[at].written |= written;
            return u8::try_from(at).ok();
        }
        // A slot of the body's own, or a name that is no plain `$` variable.
        if self.list.len() == MAX_CELL_LEAF_CELLS
            || self.cc.locals_sym.contains(&sym)
            || !sym.with_str(crate::light_closure_shape::plain_scalar_name)
        {
            return None;
        }
        let upvalue = self.cc.upvalue_syms.iter().position(|s| *s == sym);
        self.list.push(CellLeafVar {
            sym,
            name_idx,
            upvalue: upvalue.and_then(|i| u32::try_from(i).ok()),
            written,
        });
        u8::try_from(self.list.len() - 1).ok()
    }
}

/// The arithmetic operator of `$x op= ...` this leaf has.
// Cost: O(1).
fn update_op(op: CompoundBaseOp) -> Option<IntLeafOp> {
    match op {
        CompoundBaseOp::Add => Some(IntLeafOp::Add),
        CompoundBaseOp::Sub => Some(IntLeafOp::Sub),
        CompoundBaseOp::Mul => Some(IntLeafOp::Mul),
        _ => None,
    }
}

impl CellLeaf {
    /// The leaf of chunk `cc`, whose slot `s` holds parameter `param_of(s)`.
    /// `None` for a body with any other op, and for one that names no
    /// captured variable.
    // Cost: O(n * u), n = ops of the chunk, u = its upvalues.
    pub fn of(cc: &CompiledCode, param_of: impl Fn(u32) -> Option<usize>) -> Option<Self> {
        if cc.ops.len() > MAX_CELL_LEAF_OPS {
            return None;
        }
        let param = |slot: u32| param_of(slot).and_then(|i| u8::try_from(i).ok());
        let mut vars = Vars {
            cc,
            list: Vec::new(),
        };
        let mut ops = Vec::with_capacity(cc.ops.len());
        let mut answers_topic = false;
        // The furthest op a jump leads to.
        let mut reach = 0usize;
        let mut ip = 0usize;
        while let Some(op) = cc.ops.get(ip) {
            let next = cc.ops.get(ip + 1);
            // A body ends in the container of a variable it has just read.
            if matches!(next, Some(OpCode::WrapVarRef { .. })) {
                if !matches!(cc.ops.get(ip + 2), Some(OpCode::CaptureVarCell))
                    || ip + 3 != cc.ops.len()
                    || (reach > ip && reach < ip + 3)
                {
                    return None;
                }
                ops.push(match op {
                    OpCode::GetUpvalue { name_idx, .. } => {
                        CellLeafOp::AnswerCell(vars.find(*name_idx, false)?)
                    }
                    OpCode::GetLocal(slot) if param(*slot)? == 0 => {
                        answers_topic = true;
                        CellLeafOp::AnswerTopic
                    }
                    _ => return None,
                });
                ops.extend([CellLeafOp::Nop, CellLeafOp::Nop]);
                break;
            }
            let step = |cell, increment, prefix| CellLeafOp::Step {
                cell,
                increment,
                prefix,
            };
            if let OpCode::JumpIfFalse(target) | OpCode::Jump(target) = op {
                reach = reach.max(forward(*target, ip)? as usize);
            }
            ops.push(match op {
                OpCode::GetLocal(slot) | OpCode::ReadonlyParamLocal(slot) => {
                    CellLeafOp::Param(param(*slot)?)
                }
                OpCode::LoadConst(i) => {
                    let value = cc.constants.get(*i as usize)?;
                    if !(value.is_inert_scalar_store_payload() || empty_slip(value)) {
                        return None;
                    }
                    CellLeafOp::Const(*i)
                }
                OpCode::LoadTrue => CellLeafOp::Bool(true),
                OpCode::LoadFalse => CellLeafOp::Bool(false),
                OpCode::GetUpvalue { name_idx, .. } => {
                    CellLeafOp::Cell(vars.find(*name_idx, false)?)
                }
                OpCode::Add => CellLeafOp::Arith(IntLeafOp::Add),
                OpCode::Sub => CellLeafOp::Arith(IntLeafOp::Sub),
                OpCode::Mul => CellLeafOp::Arith(IntLeafOp::Mul),
                OpCode::Mod | OpCode::IntMod => CellLeafOp::Arith(IntLeafOp::Mod),
                OpCode::NumEq => CellLeafOp::Compare(CellLeafCmp::Eq),
                OpCode::NumNe => CellLeafOp::Compare(CellLeafCmp::Ne),
                OpCode::NumLt => CellLeafOp::Compare(CellLeafCmp::Lt),
                OpCode::NumLe => CellLeafOp::Compare(CellLeafCmp::Le),
                OpCode::NumGt => CellLeafOp::Compare(CellLeafCmp::Gt),
                OpCode::NumGe => CellLeafOp::Compare(CellLeafCmp::Ge),
                OpCode::DivisibleBy => CellLeafOp::DivisibleBy { negated: false },
                OpCode::NotDivisibleBy => CellLeafOp::DivisibleBy { negated: true },
                OpCode::PostIncrement(n, None) => step(vars.find(*n, true)?, true, false),
                OpCode::PostDecrement(n, None) => step(vars.find(*n, true)?, false, false),
                OpCode::PreIncrement(n, None) => step(vars.find(*n, true)?, true, true),
                OpCode::PreDecrement(n, None) => step(vars.find(*n, true)?, false, true),
                // The run asks beforehand whether what it writes is writable.
                OpCode::CheckReadOnly(n) | OpCode::CheckReadOnlyModify(n) => {
                    vars.find(*n, true)?;
                    CellLeafOp::Nop
                }
                // For the sake of an array, which the run does not store.
                OpCode::MarkArrayShareSource(_) => CellLeafOp::Nop,
                OpCode::AtomicCompoundVar {
                    name_idx,
                    op,
                    native: None,
                    ..
                } => CellLeafOp::Update {
                    cell: vars.find(*name_idx, true)?,
                    op: update_op(*op)?,
                },
                OpCode::SetUpvalue { name_idx, .. } => {
                    CellLeafOp::Store(vars.find(*name_idx, true)?)
                }
                OpCode::Pop | OpCode::SinkPop(..) => CellLeafOp::Drop,
                OpCode::JumpIfFalse(target) => CellLeafOp::JumpIfFalse(forward(*target, ip)?),
                OpCode::Jump(target) => CellLeafOp::Jump(forward(*target, ip)?),
                _ => return None,
            });
            ip += 1;
        }
        let answers_cell = ops.iter().any(|op| matches!(op, CellLeafOp::AnswerCell(_)));
        if !(answers_cell || vars.list.iter().any(|v| v.written)) {
            return None;
        }
        Some(CellLeaf {
            ops: ops.into_boxed_slice(),
            vars: vars.list.into_boxed_slice(),
            answers_topic,
            misses: AtomicU8::new(0),
        })
    }

    /// Whether a run is worth trying.
    // Cost: O(1).
    #[inline]
    pub fn is_live(&self) -> bool {
        self.misses.load(Ordering::Relaxed) < MAX_MISSES
    }

    /// Note whether a run answered the call.
    // Cost: O(1).
    #[inline]
    pub fn note_run(&self, answered: bool) {
        let misses = self.misses.load(Ordering::Relaxed);
        if !answered {
            self.misses
                .store(misses.saturating_add(1), Ordering::Relaxed);
        } else if misses != 0 {
            self.misses.store(0, Ordering::Relaxed);
        }
    }
}

/// The target of a jump at `ip`, when it leads forward.
// Cost: O(1).
fn forward(target: i32, ip: usize) -> Option<u32> {
    let target = u32::try_from(target).ok()?;
    (target as usize > ip).then_some(target)
}

/// Whether `value` is the `Empty` an `if` without a true branch answers.
// Cost: O(1).
fn empty_slip(value: &Value) -> bool {
    matches!(value.view(), crate::value::ValueView::Slip(items) if items.is_empty_owned())
}
