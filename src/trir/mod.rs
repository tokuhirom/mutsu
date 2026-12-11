//! TRIR — the typed, resolved IR of [ADR-0110](../../docs/adr/0110-typed-resolved-ir-for-statically-typed-routines.md).
//!
//! A routine whose variables, types and callees are statically known is
//! compiled a second time, from its own AST, into this instruction set. Where
//! the ordinary bytecode carries a type as the *string* `"int"`, a variable as
//! a *name*, and a callee as a *name*, a [`TrChunk`] carries a slot index, a
//! slot kind settled at compile time, and (Stage 2) a resolved callee. That is
//! the whole of the difference, and per ADR-0110 §1.3 it is the whole of the
//! ~70x gap on `JSON::Fast`: mutsu emits about the right *number* of
//! operations and pays ~211 ns for each one re-discovering what the compiler
//! already knew.
//!
//! # Two banks, no raw words on the `Value` stack
//!
//! ADR-0110 §3.2 describes native operands as raw words sharing the untyped
//! operand stack, with a debug-build stack-kind verifier as the soundness
//! gate. This implementation keeps the *typing* and drops the sharing: native
//! `int`/`num` operands live in their own `Vec<i64>` banks
//! ([`frame::TrStacks::nl`] and [`frame::TrStacks::ns`]), boxed ones in
//! `Vec<Value>` banks beside them. Nothing ever reads a raw word as a
//! `Value`, because no raw word is ever stored where a `Value` lives — the
//! top risk in ADR-0110 §5 is removed structurally rather than contained by a
//! verifier, which is what AGENTS.md's definition of risk ("a mechanism that
//! cannot go flaky" over "an optimization correct only under a static
//! analysis") asks for. GC needs no change either: the native banks hold no
//! references, and the boxed ones are visited as roots
//! ([`frame::TrStacks::boxed_slots`]). The deviation is recorded in
//! ADR-0110's implementation status.
//!
//! # What is NOT here
//!
//! TRIR is not a second interpreter for Raku. It executes only operations
//! whose operand kinds the compiler proved, and [`compile::TrirCompiler`]
//! declines the whole routine the moment it meets anything else — so there is
//! no fallback arm, no slow path, and no second copy of any Raku semantic. A
//! declined routine takes today's path, which is correct (ADR-0110 §4).

pub(crate) mod class_operand;
pub(crate) mod compile;
pub(crate) mod entry;
mod entry_values;
pub(crate) mod exec;
pub(crate) mod exec_call;
mod exec_list;
mod exec_nqp_typed;
mod exec_for;
mod exec_observe;
mod exec_str;
pub(crate) mod forward;
pub(crate) mod frame;
pub(crate) mod gen_link;
mod index_scan;
mod inline_exec;
pub(crate) mod lazy_frames;
mod link;
pub(crate) mod outers;
pub(crate) mod peephole;
mod peephole_copy_loop;
mod routine_frame;
pub(crate) mod stats;

pub(crate) use crate::trir_ir::*;
// `#[path]`-spelled so `scripts/check-panic-surface.py` recognizes the whole
// file as test scaffolding (see its doc comment) rather than charging its
// assertions to the production budget.
#[cfg(test)]
#[path = "tests.rs"]
mod tests;

/// The part of the precompilation cache key that inlining decides
/// (ADR-8673 D2): a compiled chunk carries its inlined callees, so
/// `MUTSU_TRIR_INLINE=0` must not be served a chunk compiled with inlining.
// Cost: O(1).
pub(crate) fn inline_cache_tag() -> &'static str {
    if compile::inlining_enabled() {
        ""
    } else {
        "+noinline"
    }
}
