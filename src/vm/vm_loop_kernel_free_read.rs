//! Free scalar reads of a loop kernel, inline (#17971).
//!
//! `$probe++ while $probe < $len` in a routine-nested sub reads `$len`, the
//! enclosing routine's, on every iteration. The read went through a helper
//! call that took the cell's mutex: ~23 ns, where the comparison itself is
//! under one. The entry now resolves, for each free scalar the region reads,
//! the address of a word that holds the scalar's NaN-boxed bits, and the
//! kernel loads that word and tests it for an inline `Int`:
//!
//! - **A second mutator thread exists**: the word is the cell's own published
//!   word (`cell_publish`), loaded atomically on every iteration, so another
//!   thread's store is seen by the next read, as the generic op sees it.
//! - **No second mutator thread**: nothing outside the region can store into
//!   the cell while the kernel runs, since a kernel runs no user code and
//!   starts no thread. The word is a copy of the value, taken at the entry.
//! - Anything else (a big or non-`Int` value, a value slot the region might
//!   store into) leaves the word 0, which is no value's bits: the kernel then
//!   calls the helper (`vm_kernel_upvalue`), which answers or declines.

use super::vm_loop_kernel_emit::Em;
use super::*;
use crate::opcode::kernel_slot::FreeRead;
use cranelift_codegen::ir::{InstBuilder, MemFlagsData, Value as ClValue, condcodes::IntCC, types};
use std::sync::atomic::{AtomicU64, Ordering};

/// How many distinct free scalars of a region are read inline.
pub(super) const MAX_FREE_READS: usize = 8;

/// The words of a run whose value was copied at the entry.
pub(super) type FreeCopies = [AtomicU64; MAX_FREE_READS];

/// Where the kernel loads each [`FreeRead`]'s word from
/// (`LoopCtx::free_words`).
pub(super) type FreeWords = [*const AtomicU64; MAX_FREE_READS];

impl Interpreter {
    /// The word addresses of `reads` for the run about to start. `frozen`
    /// says the region writes no storage a free scalar could share. The
    /// addresses stay valid while `copies` lives and the bindings stay in
    /// their slots, which a kernel never changes.
    // Cost: O(r), r = reads (at most `MAX_FREE_READS`).
    pub(super) fn free_read_words(
        &self,
        reads: &[FreeRead],
        copies: &FreeCopies,
        frozen: bool,
    ) -> FreeWords {
        let mut words: FreeWords = std::array::from_fn(|k| std::ptr::from_ref(&copies[k]));
        for ((word, copy), read) in words.iter_mut().zip(copies).zip(reads) {
            let binding = match *read {
                // The op declines to its general path while an `our` name
                // escapes, and so does the helper.
                FreeRead::Upvalue(_) if !self.lexicals.escaping_our_lexical_names.is_empty() => {
                    None
                }
                FreeRead::Upvalue(index) => {
                    self.upvalues.get(index as usize).and_then(Option::as_ref)
                }
                FreeRead::LexFree(slot) => self.locals.get(slot as usize),
            };
            let Some(binding) = binding else { continue };
            match binding.view() {
                // A read-only parameter captured as a plain value.
                ValueView::Int(_) => copy.store(binding.nanbox_bits(), Ordering::Relaxed),
                ValueView::ContainerRef(cell) => {
                    if crate::value::container_lock::multi_mutator_threads_live() {
                        *word = std::ptr::from_ref(cell.published_word());
                    } else if frozen {
                        let value = cell.lock().unwrap_or_else(|p| p.into_inner());
                        if matches!(value.view(), ValueView::Int(_)) {
                            // The bits of a boxed big `Int` fail the kernel's
                            // inline test and are never dereferenced.
                            copy.store(value.nanbox_bits(), Ordering::Relaxed);
                        }
                    }
                }
                _ => {}
            }
        }
        words
    }
}

impl Em<'_, '_> {
    /// The `Int` that `read` answers: its word when that is an inline `Int`,
    /// else what `call` (the helper call, which bails on a decline) answers.
    pub(super) fn free_int(
        &mut self,
        read: FreeRead,
        call: impl FnOnce(&mut Self) -> ClValue,
    ) -> ClValue {
        use crate::value::jit_words as w;
        let Some(k) = self.free_reads.iter().position(|r| *r == read) else {
            return call(self);
        };
        let offset = std::mem::offset_of!(super::vm_loop_kernel_compile::LoopCtx, free_words)
            + k * std::mem::size_of::<*const AtomicU64>();
        // The address is fixed for the run, so its load may leave the loop.
        let fixed = MemFlagsData::trusted()
            .with_readonly(true)
            .with_can_move(true);
        let at = self.b.ins().load(self.ptr, fixed, self.ctxp, offset as i32);
        let word = self
            .b
            .ins()
            .atomic_load(types::I64, MemFlagsData::trusted(), at);
        let page = self.b.ins().ushr_imm_u(word, w::PAGE_SHIFT as i64);
        let inline = self
            .b
            .ins()
            .icmp_imm_s(IntCC::Equal, page, w::INT_PAGE as i64);
        let (fast, slow, join) = (
            self.b.create_block(),
            self.b.create_block(),
            self.b.create_block(),
        );
        self.b.append_block_param(join, types::I64);
        self.b.set_cold_block(slow);
        self.b.ins().brif(inline, fast, &[], slow, &[]);
        self.b.switch_to_block(fast);
        let hi = self.b.ins().ishl_imm_u(word, 16);
        let n = self.b.ins().sshr_imm_u(hi, 16);
        self.b.ins().jump(join, &[n.into()]);
        self.b.switch_to_block(slow);
        let n = call(self);
        self.b.ins().jump(join, &[n.into()]);
        self.b.switch_to_block(join);
        self.b.block_params(join)[0]
    }
}
