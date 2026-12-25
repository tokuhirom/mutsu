//! When an op range is hot enough to compile.
//!
//! Most ranges compile at [`jit_threshold`] entries. A range around a loop, a
//! `given`, a `do` block or a `~~` waits twenty times longer: a shim runs such a
//! statement as one step (`vm_jit_compound_step`), and its body compiles in its
//! own right, so native code around it saves only the dispatch of the ops in
//! between. Compiling costs about 50,000 instructions an op, which that saving
//! takes a few thousand entries to earn back.

use super::vm_jit::jit_threshold;
use crate::opcode::CompiledCode;

/// The entries after which a range that runs statements compiles. 1 when the
/// threshold is 1, so `MUTSU_JIT_THRESHOLD=1` still compiles everything.
// Cost: O(1).
pub(super) fn statement_threshold() -> u32 {
    let t = jit_threshold();
    t.saturating_add(t.saturating_sub(1).saturating_mul(19))
}

/// Whether `[start, end)` holds an op that runs a statement of its own.
// Cost: O(b), b = the range's opcodes.
pub(super) fn runs_statements(code: &CompiledCode, start: usize, end: usize) -> bool {
    code.ops[start..end]
        .iter()
        .any(|op| super::vm_jit_compound_step::compound_end(op).is_some())
}

/// Whether `[start, end)`, entered for the `calls`th time and not compiled
/// yet, stays interpreted. The ops are looked at once, by the entry that
/// reaches [`jit_threshold`]; a range still uncompiled after it is one that
/// waits for [`statement_threshold`].
// Cost: O(1); O(b) once per range, b = its opcodes.
#[inline]
pub(super) fn still_cold(code: &CompiledCode, start: usize, end: usize, calls: u32) -> bool {
    let hot = jit_threshold();
    calls < hot
        || (calls < statement_threshold() && (calls > hot || runs_statements(code, start, end)))
}
