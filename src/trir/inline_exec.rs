//! Running an inlined callee's region (ADR-8673 D2; the splice is
//! `compile/inline_call.rs`).
//!
//! [`TrOp::InlineEnter`] does at run time what a `CallTr` did around its
//! callee's body, minus the frame: it checks the link, records the callee's
//! deferred routine-stack entry, switches to the callee's package and seeds
//! its free variables after the caller's. [`TrOp::InlineReturn`] undoes it
//! and leaves the result where the call left it. The active regions sit on
//! [`InlineRegions`], so an error or a bail out of the middle of one undoes
//! it too (`exec.rs`), and a `fail` raised inside becomes the callee's
//! `Failure` value, as the callee's routine boundary made it.

use super::exec::TrOutcome;
use super::frame::TrFrame;
use super::{TrChunk, TrOp};
use crate::opcode::CompiledFns;
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value};

/// One inlined callee running now.
#[derive(Debug, Clone, Copy)]
pub(crate) struct ActiveInline {
    pub(crate) region: u32,
    pub(crate) join: u32,
    /// Operand-bank heights at entry, restored on the way out.
    pub(crate) ns_mark: u32,
    pub(crate) os_mark: u32,
    /// Where the callee's free variables start.
    pub(crate) outer_base: u32,
    /// Whether the callee has free variables of its own, which its region
    /// seeded at `outer_base`.
    pub(crate) seeded: bool,
    /// The package to switch back to, when the callee's differs.
    pub(crate) saved_pkg: Option<Symbol>,
}

/// The inlined callees running now, innermost last. A TRIR frame's own
/// regions sit above whatever its callers left, and never nest.
pub(crate) type InlineRegions = Vec<ActiveInline>;

impl Interpreter {
    /// [`Interpreter::run_trir_chunk`] for a body with inlined callees.
    // Cost: O(1) per op executed, plus O(r) per region left by an error, r =
    // active regions.
    pub(super) fn run_trir_chunk_with_regions(
        &mut self,
        chunk: &TrChunk,
        frame: TrFrame,
        compiled_fns: &CompiledFns,
    ) -> Result<TrOutcome, RuntimeError> {
        // A body with inlined callees (ADR-8673 D2): leaving it any way but
        // through a region's own return undoes the regions still active, and
        // a `fail` raised inside one is that callee's `Failure` value, as its
        // routine boundary made it (`run_trir_inner_routine`).
        let base = self.trir.inline.len();
        let mut ip = 0usize;
        loop {
            let outcome = self.run_trir_ops(chunk, frame, compiled_fns, ip);
            match outcome {
                Err(e) if e.is_fail() && self.trir.inline.len() > base => {
                    let Some(a) = self.trir_inline_leave() else {
                        return Err(e);
                    };
                    let callee = chunk
                        .inline_regions
                        .get(a.region as usize)
                        .map(|r| r.link.chunk.name)
                        .unwrap_or(chunk.name);
                    let callable_id = self.registration_clone_id(
                        &self.current_package_sym().resolve(),
                        &callee.resolve(),
                    );
                    self.trir_inline_restore_pkg(&a);
                    if e.fail_passes_frame(callable_id) {
                        self.trir_inline_unwind(base);
                        return Err(e);
                    }
                    let v = self.fail_error_to_failure_value(&e);
                    self.trir.ns.truncate(a.ns_mark as usize);
                    self.trir.os.truncate(a.os_mark as usize);
                    self.trir.os.push(v);
                    if !self.trir_reseed_outers(chunk, frame) {
                        self.trir_inline_unwind(base);
                        return Ok(TrOutcome::Bail);
                    }
                    ip = a.join as usize;
                }
                other => {
                    self.trir_inline_unwind(base);
                    return other;
                }
            }
        }
    }

    /// One of the three region ops: `None` bails, `Some(Some(ip))` jumps to
    /// the region's join.
    // Cost: O(1) plus the outer seeding, O(o), o = the callee's free variables.
    pub(super) fn exec_trir_inline_op(
        &mut self,
        chunk: &TrChunk,
        op: &TrOp,
        frame: TrFrame,
        compiled_fns: &CompiledFns,
    ) -> Option<Option<usize>> {
        let ok = match op {
            TrOp::InlineEnter { region, join } => {
                self.trir_inline_enter(chunk, *region, *join, frame, compiled_fns)
            }
            TrOp::InlineReturn { join, .. } => {
                if !self.trir_inline_return(chunk, frame) {
                    return None;
                }
                return Some(Some(*join as usize));
            }
            TrOp::InlineReseed(_) => self.trir_inline_reseed(chunk, frame),
            _ => false,
        };
        ok.then_some(None)
    }

    /// `InlineEnter`: `false` when the callee cannot be served (wrapped,
    /// replaced, or its free variables cannot be bound), which bails the
    /// chunk as the `CallTr` would have.
    ///
    /// A region that needs no package switch is left pending
    /// ([`super::lazy_frames::PendingRegion`]): its record and its routine
    /// entry are made real only if an op that could see them runs.
    // Cost: O(1) when the callee's free variables are still the ones its last
    // region in this frame seeded; else O(f), f = the callee's free variables.
    pub(super) fn trir_inline_enter(
        &mut self,
        chunk: &TrChunk,
        region: u32,
        join: u32,
        frame: TrFrame,
        compiled_fns: &CompiledFns,
    ) -> bool {
        let Some(r) = chunk.inline_regions.get(region as usize) else {
            return false;
        };
        if self.any_routine_wrapped() && self.routine_is_wrapped(&r.name.resolve()) {
            return false;
        }
        if !r.link.current_in(compiled_fns) {
            return false;
        }
        let current = self.current_package_sym();
        let saved_pkg = r.link.pkg.filter(|p| *p != current).map(|p| {
            self.set_current_package_sym(p);
            current
        });
        // The callee's free variables follow the caller's. A pending region's
        // return leaves them in place (`trir_inline_return`), so a later
        // region of the same callee may find them still current.
        let outer_base = (frame.outer_base as usize + chunk.outers.len()) as u32;
        if !self.trir_seed_region_outers(&r.link.chunk, outer_base, frame) {
            if let Some(p) = saved_pkg {
                self.set_current_package_sym(p);
            }
            return false;
        }
        let active = ActiveInline {
            region,
            join,
            ns_mark: self.trir.ns.len() as u32,
            os_mark: self.trir.os.len() as u32,
            outer_base,
            seeded: !r.link.chunk.outers.is_empty(),
            saved_pkg,
        };
        super::stats::record_inline_entry();
        if saved_pkg.is_none() && super::lazy_frames::lazy_frames_enabled() {
            debug_assert!(
                self.trir.lazy.region.is_none(),
                "regions do not nest, and a region is settled before any call"
            );
            self.trir.lazy.region = Some(super::lazy_frames::PendingRegion::new(
                active,
                &r.link.chunk,
                current,
                self.current_source_line(),
            ));
            return true;
        }
        self.trir.inline.push(active);
        self.trir_defer_routine(&r.link.chunk);
        if !super::lazy_frames::lazy_frames_enabled() {
            self.trir_observe();
        }
        true
    }

    /// Seed `callee`'s free variables at `outer_base`. When the last region
    /// of the same callee at the same base resolved them under the same
    /// lexical generation and package, the bindings it resolved are still the
    /// ones (`trir_outer_cache`'s own validity rule), so only their values are
    /// re-read: a cell's current value, a plain binding as it is. That skips
    /// the cache probe and the per-call checks around it. Answers whether
    /// every one resolved.
    // Cost: O(f), f = the callee's free variables (one cell read each when
    // the bindings are current; else their resolution).
    fn trir_seed_region_outers(
        &mut self,
        callee: &TrChunk,
        outer_base: u32,
        frame: TrFrame,
    ) -> bool {
        let n = callee.outers.len();
        let base = outer_base as usize;
        // A callee with no free variables reads nothing at the base: what a
        // previous region left there stays for that callee's next region.
        if n == 0 {
            return true;
        }
        let lex_gen = self.trir_outer_cache_gen();
        let pkg = self.current_package_sym();
        let key = (callee.id, lex_gen, pkg);
        let activation = self.env().runs_in_activation_frame();
        if !activation
            && self.trir.outers.len() == base + n
            && let Some(m) = self.trir.region_memos.last()
            && m.base == outer_base
            && m.key == key
            && m.bindings.len() == n
        {
            let t = &mut self.trir;
            let m = t.region_memos.last().expect("checked above");
            for (slot, binding) in t.outers[base..].iter_mut().zip(&m.bindings) {
                *slot = super::entry::deref_cell(binding);
            }
            return true;
        }
        self.trir.drop_region_memos(outer_base);
        self.trir.outers.truncate(base);
        let seeding = TrFrame {
            outer_base,
            ..frame
        };
        if !self.trir_seed_outers(callee, seeding) {
            return false;
        }
        // Remember the bindings only when the free-variable cache holds them
        // for this generation and package (it caches nothing in an
        // activation frame, nor a binding the generation does not cover).
        if !activation
            && let Some((g, p, bindings)) = self.trir_outer_cache.get(&callee.id)
            && *g == lex_gen
            && *p == pkg
        {
            let bindings = bindings.clone();
            self.trir.region_memos.push(super::frame::RegionMemo {
                base: outer_base,
                key,
                bindings,
            });
        }
        true
    }

    /// Leave the innermost region: its routine-stack entry and free
    /// variables go. The package is switched back by the caller
    /// ([`Self::trir_inline_restore_pkg`]), after anything that has to run
    /// in the callee's package.
    // Cost: O(f), f = the callee's free variables (dropped).
    pub(super) fn trir_inline_leave(&mut self) -> Option<ActiveInline> {
        let a = self.trir.inline.pop()?;
        if a.seeded {
            self.trir.outers.truncate(a.outer_base as usize);
            self.trir.drop_region_memos(a.outer_base);
        }
        self.trir_finish_deferred_routine();
        Some(a)
    }

    // Cost: O(1).
    pub(super) fn trir_inline_restore_pkg(&mut self, a: &ActiveInline) {
        if let Some(p) = a.saved_pkg {
            self.set_current_package_sym(p);
        }
    }

    /// `InlineReturn`: the callee's value is on the boxed bank. `false` when
    /// the caller's free variables cannot be re-read, which bails as the
    /// `CallTr` would.
    // Cost: O(f + g), f = the callee's free variables, g = the caller's.
    pub(super) fn trir_inline_return(&mut self, chunk: &TrChunk, frame: TrFrame) -> bool {
        let v = self.trir.os.pop().unwrap_or(Value::NIL);
        // A region that stayed pending ran no call and nothing that could
        // see it: there is no record or entry to drop, no package to switch
        // back, and no free variable of the caller's can have been written.
        // Its own free variables stay where they are for the next region of
        // the same callee (`trir_seed_region_outers`).
        if let Some(p) = self.trir.lazy.region.take() {
            self.trir.ns.truncate(p.active.ns_mark as usize);
            self.trir.os.truncate(p.active.os_mark as usize);
            self.trir.os.push(v);
            return true;
        }
        let Some(a) = self.trir_inline_leave() else {
            return false;
        };
        self.trir_inline_restore_pkg(&a);
        self.trir.ns.truncate(a.ns_mark as usize);
        self.trir.os.truncate(a.os_mark as usize);
        self.trir.os.push(v);
        // As after a `CallTr`: the callee may have written a free variable
        // the caller holds a copy of.
        self.trir_reseed_outers(chunk, frame)
    }

    /// `InlineReseed`: re-read the innermost callee's free variables.
    // Cost: O(f), f = the callee's free variables.
    pub(super) fn trir_inline_reseed(&mut self, chunk: &TrChunk, frame: TrFrame) -> bool {
        let Some(a) = self.trir.inline.last().copied() else {
            return false;
        };
        let Some(r) = chunk.inline_regions.get(a.region as usize) else {
            return false;
        };
        let callee = r.link.chunk.clone();
        let seeding = TrFrame {
            outer_base: a.outer_base,
            ..frame
        };
        self.trir_reseed_outers(&callee, seeding)
    }

    /// Undo every region above `base` (a bail or an error leaving the
    /// chunk).
    // Cost: O(r), r = regions undone.
    pub(super) fn trir_inline_unwind(&mut self, base: usize) {
        // A region left pending by an error out of it has nothing to undo:
        // it switched no package and recorded nothing.
        self.trir.lazy.region = None;
        while self.trir.inline.len() > base {
            if let Some(a) = self.trir_inline_leave() {
                self.trir_inline_restore_pkg(&a);
            }
        }
    }
}
