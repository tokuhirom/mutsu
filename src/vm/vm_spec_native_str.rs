//! String comparisons in a native specialized body (`vm_spec_native`,
//! ADR-22989): `$c eq 'a'`, `$a lt $b`, `$c ge 'a'`.
//!
//! Such a comparison reads its operands where they lie (a positional
//! argument, a `my` scalar, a constant) and gives a Bool, so native code
//! passes their two addresses to one helper and keeps the answer in a
//! register. The executor's arms count references and push and pop for the
//! same three ops.

use super::vm_operator_values::StrCmp;
use super::vm_spec_body::{MAX_SPEC_LOCALS, SOp, SpecBody};
use super::vm_spec_native_ops::{Emit, param_kind_is_positional};
use super::vm_spec_native_words::Word;
use super::vm_spec_str_cmp::{StrFrom, str_cmp};
use super::*;
use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{Block, InstBuilder, Value as ClValue, types};
use cranelift_frontend::FunctionBuilder;

/// The helper's answer for an operand that is no plain `Str`.
const NOT_STRS: u64 = 2;

/// A comparison native code emits, and how many ops it stands for.
#[derive(Clone, Copy)]
pub(super) struct NativeStrCmp {
    cmp: StrCmp,
    left: StrFrom,
    right: StrFrom,
    pub(super) width: usize,
}

/// `*a cmp *b` as 0 or 1; [`NOT_STRS`] leaves the op to the executor's arm.
// Cost: as `str_cmp`.
fn compare(cmp: StrCmp, a: *const Value, b: *const Value) -> u64 {
    // SAFETY: native code passes the addresses of an argument or a local of
    // the run, or of a constant of the code it runs (`NativeCtx`), at an
    // index `addressable` checked. All are live for the whole native call,
    // and nothing writes any of them during this one.
    let (a, b) = unsafe { (&*a, &*b) };
    str_cmp(cmp, a, b).map_or(NOT_STRS, u64::from)
}

macro_rules! compare_fns {
    ($($name:ident $cmp:ident)*) => {
        $(
            // Cost: as `str_cmp`.
            extern "C" fn $name(a: *const Value, b: *const Value) -> u64 {
                compare(StrCmp::$cmp, a, b)
            }
        )*
        /// The helper of `cmp`.
        // Cost: O(1).
        fn compare_fn(cmp: StrCmp) -> *const () {
            match cmp {
                $(StrCmp::$cmp => $name as *const (),)*
            }
        }
    };
}
compare_fns! { str_is Eq str_is_not Ne str_lt Lt str_gt Gt str_le Le str_ge Ge }

/// The comparisons of `spec` that native code emits, by the op they start
/// at: a `StrCmpRead`, or two operand reads and the `StrCmp` over them.
// Cost: O(n), n = ops.
pub(super) fn native_str_cmps(spec: &SpecBody, body: &CompiledCode) -> Vec<Option<NativeStrCmp>> {
    let ops = &spec.ops;
    let mut entered = vec![false; ops.len()];
    for op in ops.iter() {
        let to = match *op {
            SOp::Jump(t) | SOp::JumpIfFalse(t) | SOp::JumpIfTrue(t) | SOp::JumpIfDefined(t) => {
                usize::from(t)
            }
            SOp::ForStart { end, .. } => usize::from(end),
            SOp::ForNext { body, .. } => usize::from(body),
            _ => continue,
        };
        if let Some(e) = entered.get_mut(to) {
            *e = true;
        }
    }
    (0..ops.len())
        .map(|i| {
            let (cmp, left, right, width) = match (ops[i], ops.get(i + 1), ops.get(i + 2)) {
                (SOp::StrCmpRead { cmp, left, right }, ..) => (cmp, left, right, 1),
                // Not where a jump enters between them.
                (a, Some(b), Some(SOp::StrCmp(cmp))) if !entered[i + 1] && !entered[i + 2] => {
                    (*cmp, operand(a, body)?, operand(*b, body)?, 3)
                }
                _ => return None,
            };
            (addressable(left, spec, body) && addressable(right, spec, body)).then_some(
                NativeStrCmp {
                    cmp,
                    left,
                    right,
                    width,
                },
            )
        })
        .collect()
}

/// Where `op` reads the operand it pushes.
// Cost: O(1).
fn operand(op: SOp, body: &CompiledCode) -> Option<StrFrom> {
    match op {
        SOp::Param(i) => Some(StrFrom::Param(u8::try_from(i).ok()?)),
        SOp::LocalGet(k) => Some(StrFrom::Local(k)),
        SOp::Const(c) => {
            body.constants.get(c as usize)?.as_str()?;
            Some(StrFrom::Const(u16::try_from(c).ok()?))
        }
        _ => None,
    }
}

/// Whether `from` has an address native code can form: a local in the run's
/// array, a constant, or an argument no Pair can come before (one would
/// shift it, as in `Emit::param_kind`).
// Cost: O(i) for argument `i`.
fn addressable(from: StrFrom, spec: &SpecBody, body: &CompiledCode) -> bool {
    match from {
        StrFrom::Local(k) => usize::from(k) < MAX_SPEC_LOCALS,
        StrFrom::Const(c) => usize::from(c) < body.constants.len(),
        StrFrom::Param(i) => spec
            .entry_tuple
            .get(..=usize::from(i))
            .is_some_and(|kinds| kinds.iter().all(|k| param_kind_is_positional(*k))),
    }
}

impl Emit {
    /// The address of the operand `from`.
    fn str_at(&self, b: &mut FunctionBuilder, from: StrFrom) -> ClValue {
        let (base, at) = match from {
            StrFrom::Local(k) => (self.ctx_locals, u16::from(k)),
            StrFrom::Param(i) => (self.ctx_args, u16::from(i)),
            StrFrom::Const(c) => (self.ctx_constants, c),
        };
        let base = b.ins().load(self.ptr, self.mf, self.ctxp, base);
        b.ins().iadd_imm_s(base, i64::from(at) * 8)
    }

    /// `op`'s answer, going to `slow` when an operand is no plain `Str`.
    pub(super) fn str_cmp(&self, b: &mut FunctionBuilder, op: NativeStrCmp, slow: Block) -> Word {
        let x = self.str_at(b, op.left);
        let y = self.str_at(b, op.right);
        let answer = self.call_read(b, (self.reads.pair, compare_fn(op.cmp)), &[x, y]);
        let strs = b.ins().icmp_imm_s(IntCC::NotEqual, answer, NOT_STRS as i64);
        Self::guard(b, strs, slow);
        Word::Bool(b.ins().ireduce(types::I8, answer))
    }
}
