//! The frameless form of a small closure body over captured scalars:
//! `{ $n++ }`, `{ $sum += $_ }`, `{ $last = $_ if $_ > $last }`, `{ $_ + $k }`.
//!
//! Such a body computes on its arguments, constants, captured variables, if
//! any (`{ $_ + 1 }` has none), and scalars of its own (`{ my $y = $_ + 1; $y * 2 }`) and stores the results
//! into captured variables. [`CellLeaf::of`] translates it
//! into a list of ops the closure call runs without a frame
//! (`vm/vm_cell_leaf.rs`). The run keeps what the body assigns aside and writes
//! the variables at its end, so until then it can give up with nothing changed
//! and leave the body to the ordinary call.
//!
//! The list is kept in the chunk's JIT state and compiled once per chunk.

use super::int_leaf::IntLeafOp;
use super::{CompiledCode, CompoundBaseOp, DeclReset, OpCode};
use crate::symbol::Symbol;
use crate::value::Value;
use std::sync::atomic::{AtomicU8, Ordering};

/// The most ops a cell leaf may have.
pub const MAX_CELL_LEAF_OPS: usize = 32;
/// The most variables it may name, captured ones and its own together.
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
    /// Push argument `n`, which the body answers, in its read-only container.
    AnswerParam(u8),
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
    /// Push a container of its own holding the value of variable `cell`, one
    /// the body declares; constant `name_idx` of the chunk names it.
    AnswerOwn {
        cell: u8,
        name_idx: u32,
    },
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
    /// The captured variables. The numbers behind them are the body's own.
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
    /// The slots of the scalars the body declares.
    own: Vec<u32>,
}

/// The number of the first variable of the body's own while the captured ones
/// are still being counted.
const OWN: u8 = 128;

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

impl Vars<'_> {
    /// Note the declaration of slot `slot`, a plain `$` variable.
    // Cost: O(o), o = the body's own variables.
    fn declare(&mut self, slot: u32) -> Option<()> {
        if !self
            .cc
            .local_sym(slot as usize)?
            .with_str(crate::light_closure_shape::plain_scalar_name)
        {
            return None;
        }
        if !self.own.contains(&slot) {
            self.own.push(slot);
        }
        Some(())
    }

    /// The number of the variable the body has declared in slot `slot`.
    // Cost: O(o), o = the body's own variables.
    fn own(&self, slot: u32) -> Option<u8> {
        let at = self.own.iter().position(|s| *s == slot)?;
        u8::try_from(at).ok()?.checked_add(OWN)
    }

    /// Whether constant `name_idx` names a variable the body has declared.
    // Cost: O(o), o = the body's own variables.
    fn names_own(&self, name_idx: u32) -> bool {
        let sym = self.cc.const_sym(name_idx);
        self.own
            .iter()
            .any(|slot| self.cc.local_sym(*slot as usize) == Some(sym))
    }
}

impl CellLeafOp {
    /// The variable number the op carries.
    // Cost: O(1).
    fn cell_mut(&mut self) -> Option<&mut u8> {
        match self {
            CellLeafOp::Cell(n) | CellLeafOp::Store(n) | CellLeafOp::AnswerCell(n) => Some(n),
            CellLeafOp::Step { cell, .. }
            | CellLeafOp::Update { cell, .. }
            | CellLeafOp::AnswerOwn { cell, .. } => Some(cell),
            _ => None,
        }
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
    /// `None` for a body with any other op.
    // Cost: O(n * u), n = ops of the chunk, u = its upvalues.
    pub fn of(cc: &CompiledCode, param_of: impl Fn(u32) -> Option<usize>) -> Option<Self> {
        if cc.ops.len() > MAX_CELL_LEAF_OPS {
            return None;
        }
        let param = |slot: u32| param_of(slot).and_then(|i| u8::try_from(i).ok());
        let mut vars = Vars {
            cc,
            list: Vec::new(),
            own: Vec::new(),
        };
        let mut ops = Vec::with_capacity(cc.ops.len());
        let mut answers_topic = false;
        // The furthest op a jump leads to.
        let mut reach = 0usize;
        let mut ip = 0usize;
        while let Some(op) = cc.ops.get(ip) {
            let next = cc.ops.get(ip + 1);
            // A variable of the body's own as its value, or a branch's.
            if let (
                OpCode::GetLocal(slot),
                Some(OpCode::WrapVarRef {
                    name_idx,
                    slot: wrapped,
                    ..
                }),
                Some(OpCode::CaptureVarCell),
            ) = (op, next, cc.ops.get(ip + 2))
                && slot == wrapped
                && let Some(cell) = vars.own(*slot)
            {
                if cc.local_sym(*slot as usize) != Some(cc.const_sym(*name_idx))
                    || (reach > ip && reach < ip + 3)
                {
                    return None;
                }
                let name_idx = *name_idx;
                ops.push(CellLeafOp::AnswerOwn { cell, name_idx });
                ops.extend([CellLeafOp::Nop, CellLeafOp::Nop]);
                ip += 3;
                continue;
            }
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
                OpCode::SetVarDynamic {
                    dynamic: false,
                    local_slot: Some(slot),
                    reset: DeclReset::Fresh | DeclReset::SeedIfUnbound,
                    type_follows: false,
                    bind_declaration: false,
                    shadows_by_name: false,
                    ..
                } if param(*slot).is_none() => {
                    vars.declare(*slot)?;
                    CellLeafOp::Nop
                }
                OpCode::SetLocalDecl {
                    slot,
                    typechecked: false,
                    ..
                }
                | OpCode::SetLocal(slot) => CellLeafOp::Store(vars.own(*slot)?),
                OpCode::GetLocal(slot) | OpCode::GetLocalMetaAssign { slot, .. }
                    if vars.own(*slot).is_some() =>
                {
                    CellLeafOp::Cell(vars.own(*slot)?)
                }
                OpCode::PostIncrement(_, Some(slot)) => step(vars.own(*slot)?, true, false),
                OpCode::PostDecrement(_, Some(slot)) => step(vars.own(*slot)?, false, false),
                OpCode::PreIncrement(_, Some(slot)) => step(vars.own(*slot)?, true, true),
                OpCode::PreDecrement(_, Some(slot)) => step(vars.own(*slot)?, false, true),
                OpCode::CheckReadOnly(n) | OpCode::CheckReadOnlyModify(n) if vars.names_own(*n) => {
                    CellLeafOp::Nop
                }
                OpCode::GetLocal(slot) => CellLeafOp::Param(param(*slot)?),
                OpCode::ReadonlyParamLocal(slot) => CellLeafOp::AnswerParam(param(*slot)?),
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
        let (captured, own) = (vars.list.len(), vars.own.len());
        if captured + own > MAX_CELL_LEAF_CELLS {
            return None;
        }
        // The body's own variables come behind the captured ones.
        for n in ops.iter_mut().filter_map(CellLeafOp::cell_mut) {
            if *n >= OWN {
                *n = u8::try_from(captured).ok()? + (*n - OWN);
            }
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
