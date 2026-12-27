//! The typed list ops of TRIR (ADR-0112 Step 3, ADR-0116 D2.1) and the
//! operand-bank pops every arm uses.

use super::TrOp;
use crate::runtime::Interpreter;
use crate::runtime::nqp_backing::{
    uni_code_of, with_list_data_mut, with_uni_codes, with_uni_codes_mut,
};
use crate::runtime::to_int;
use crate::value::{RuntimeError, Value};

impl Interpreter {
    /// Run one of the typed list ops. The `*Local` forms read their list
    /// straight out of boxed slot `n`, so they pay no `Value` clone and drop.
    // Cost: O(1) amortized, plus the generic `nqp::elems` for a non-list operand.
    #[inline]
    pub(super) fn trir_list_op(&mut self, op: &TrOp, obase: usize) -> Result<(), RuntimeError> {
        match op {
            TrOp::ElemsO => {
                let v = self.opop();
                let n = self.nqp_elems_count(&v)?;
                self.trir.ns.push(n);
            }
            TrOp::ShiftIO => {
                let v = self.opop();
                let r = crate::runtime::nqp_ops_list::nqp_shift_int(&v)?;
                self.trir.ns.push(r);
            }
            TrOp::PushIO => {
                let i = self.ipop();
                let target = self.opop();
                let r = crate::runtime::nqp_ops_text::push_elem("push_i", &target, Value::int(i))?;
                self.trir.os.push(r);
            }
            TrOp::ElemsLocal(n) => {
                let len = self.trir_local_elems(obase + *n as usize)?;
                self.trir.ns.push(len);
            }
            TrOp::ShiftILocal(n) => {
                let r = self.trir_shift_int_local(obase + *n as usize)?;
                self.trir.ns.push(r);
            }
            TrOp::PushILocal(n) => {
                let i = self.ipop();
                self.trir_push_int_local(obase + *n as usize, i)?;
                self.trir.os.push(Value::int(i));
            }
            TrOp::PushILocalVoid(n) => {
                let i = self.ipop();
                self.trir_push_int_local(obase + *n as usize, i)?;
            }
            _ => {
                return Err(RuntimeError::new(format!(
                    "internal: trir_list_op handed {op:?}, which is not a list op"
                )));
            }
        }
        Ok(())
    }

    /// `nqp::shift_i` off the list in absolute boxed slot `abs`, in place: a
    /// plain list or a `Uni` directly, anything else through the general op.
    // Cost: O(1) amortized.
    // A `Uni` is answered inline; anything else out of line.
    #[inline(always)]
    pub(super) fn trir_shift_int_local(&mut self, abs: usize) -> Result<i64, RuntimeError> {
        let slot = &self.trir.ol[abs];
        if let Some(code) = with_uni_codes_mut(slot, |codes| codes.shift()) {
            return Ok(code.map_or(0, i64::from));
        }
        self.trir_shift_int_local_list(abs)
    }

    /// [`Self::trir_shift_int_local`] for anything but a `Uni`.
    // Cost: O(1) amortized for a list, plus the general op otherwise.
    #[inline(never)]
    fn trir_shift_int_local_list(&mut self, abs: usize) -> Result<i64, RuntimeError> {
        let slot = &self.trir.ol[abs];
        match with_list_data_mut(slot, |data| data.shift_front()) {
            Some(elem) => Ok(elem.map_or(0, |v| v.as_int().unwrap_or_else(|| to_int(&v)))),
            None => crate::runtime::nqp_ops_list::nqp_shift_int(slot),
        }
    }

    /// `nqp::push_i` of `i` onto the list in absolute boxed slot `abs`, in
    /// place: a `Uni`'s packed store or a plain list directly, anything else
    /// (a Buf, an `IterationBuffer`) through the general op.
    // Cost: O(1) amortized.
    // A `Uni` is answered inline; anything else out of line.
    #[inline(always)]
    pub(super) fn trir_push_int_local(&mut self, abs: usize, i: i64) -> Result<(), RuntimeError> {
        let slot = &self.trir.ol[abs];
        if with_uni_codes_mut(slot, |codes| codes.push(uni_code_of(i))).is_some() {
            return Ok(());
        }
        self.trir_push_int_local_list(abs, i)
    }

    /// [`Self::trir_push_int_local`] for anything but a `Uni`.
    // Cost: O(1) amortized for a list, plus the general op otherwise.
    #[inline(never)]
    fn trir_push_int_local_list(&mut self, abs: usize, i: i64) -> Result<(), RuntimeError> {
        let slot = &self.trir.ol[abs];
        if with_list_data_mut(slot, |data| data.push(Value::int(i))).is_none() {
            crate::runtime::nqp_ops_text::push_elem("push_i", slot, Value::int(i))?;
        }
        Ok(())
    }

    /// `nqp::elems` of the list in absolute boxed slot `abs`, read in place.
    // Cost: O(1) for a list, plus the generic `nqp::elems` for anything else.
    // A `Uni` is answered inline; anything else out of line.
    #[inline(always)]
    pub(super) fn trir_local_elems(&mut self, abs: usize) -> Result<i64, RuntimeError> {
        let slot = &self.trir.ol[abs];
        if let Some(len) = with_uni_codes(slot, |codes| codes.len()) {
            return Ok(len as i64);
        }
        self.trir_local_elems_list(abs)
    }

    /// [`Self::trir_local_elems`] for anything but a `Uni`.
    // Cost: O(1) for a list, plus the generic `nqp::elems` otherwise.
    #[inline(never)]
    fn trir_local_elems_list(&mut self, abs: usize) -> Result<i64, RuntimeError> {
        let slot = &self.trir.ol[abs];
        match crate::runtime::nqp_ops_list::nqp_elems_len_of(slot) {
            Some(len) => Ok(len as i64),
            None => {
                let v = slot.clone();
                self.nqp_elems_count(&v)
            }
        }
    }

    /// Run the fused loop op at `ip` ([`TrOp::ShiftCopyRun`],
    /// [`TrOp::ScanAtPosIRef`] or [`TrOp::IndexScanRun`]) in the frame at `nbase`/`obase`/`cbase`,
    /// answering the op to continue at.
    // Cost: O(k * t) for a copy run, k = codepoints copied, t = tests per
    // codepoint; O(k) for a scan, k = codepoints scanned.
    // Out of line: inlined into the op loop, it costs every op registers (#24457).
    #[inline(never)]
    pub(super) fn trir_loop_op(
        &mut self,
        ops: &[TrOp],
        copy_masks: &[u128],
        ip: usize,
        nbase: usize,
        obase: usize,
        cbase: usize,
    ) -> Result<usize, RuntimeError> {
        match ops[ip] {
            TrOp::ShiftCopyRun {
                list,
                slot,
                dst,
                plan,
                bits,
                signed,
                push,
            } => self.trir_shift_copy_run(
                (ops, copy_masks.get(plan as usize).copied().unwrap_or(0)),
                ip,
                (obase + list as usize, obase + dst as usize),
                nbase + slot as usize,
                (slot, bits, signed),
                push as usize,
            ),
            TrOp::ScanAtPosIRef {
                text,
                pos_ref,
                outer,
                on,
                c,
                exit,
            } => {
                let r = self.trir.nl[nbase + pos_ref as usize] as usize;
                let text = obase + text as usize;
                // The table is read once per codepoint: load it once here.
                let table = cbase + outer as usize;
                self.trir.ensure_outer(table);
                self.trir_scan_at_pos_i(text, r, table, on, c)?;
                Ok(exit as usize)
            }
            TrOp::IndexScanRun {
                idx,
                list,
                code,
                plan,
                exit,
            } => self.trir_index_scan_run(
                ip,
                (
                    nbase + idx as usize,
                    obase + list as usize,
                    nbase + code as usize,
                ),
                copy_masks.get(plan as usize).copied().unwrap_or(0),
                exit as usize,
            ),
            _ => Ok(ip + 1),
        }
    }

    /// Run [`TrOp::ShiftCopyRun`] at `ip`: shift a codepoint off the list in
    /// boxed slot `lists.0` into native slot `slot_abs`, walk the tests after
    /// `ip` with it, and push it onto `lists.1` when they lead to `push`;
    /// repeat while the source list is not empty. Answers the op to continue
    /// at: `push + 2` once the list is empty, or wherever a codepoint left
    /// the tests. Exactly the ops the fused one stands for, in the same order
    /// (`peephole_copy_loop.rs` proved the tests read only the slot and only
    /// jump forward, so the walk ends). `ascii` is the loop's mask
    /// ([`super::TrChunk::copy_masks`]), the walk's answer precomputed for
    /// every codepoint below 128.
    // Cost: O(k * t), k = codepoints copied before one leaves the loop,
    // t = tests between the shift and the push.
    fn trir_shift_copy_run(
        &mut self,
        (ops, ascii): (&[TrOp], u128),
        ip: usize,
        (src, dst): (usize, usize),
        slot_abs: usize,
        (slot, bits, signed): (u16, u8, bool),
        push: usize,
    ) -> Result<usize, RuntimeError> {
        // An ASCII codepoint the mask says is copied is answered by one bit
        // test; anything else walks the tests themselves.
        let walk = |v: i64| {
            if (0..128).contains(&v) && ascii >> v & 1 == 1 {
                push
            } else {
                crate::trir_ir::copy_run_walk(ops, ip, slot, v)
            }
        };
        // Two `Uni`s, a non-empty source, and a wrap that leaves every u32
        // codepoint as it is: whole runs at a time.
        if bits == 64 || (bits >= 32 && !signed) {
            while let Some(step) = self.trir_copy_run_batch(src, dst, push, &walk) {
                match step {
                    CopyStep::Exit { code, at } => {
                        self.trir.nl[slot_abs] = code;
                        return Ok(at);
                    }
                    CopyStep::Drained { last } => {
                        self.trir.nl[slot_abs] = last;
                        return Ok(push + 2);
                    }
                    CopyStep::More { last } => self.trir.nl[slot_abs] = last,
                }
            }
        }
        loop {
            let raw = self.trir_shift_int_local(src)?;
            let v = super::exec_str::wrap_sized(raw, bits, signed);
            self.trir.nl[slot_abs] = v;
            let j = walk(v);
            if j != push {
                return Ok(j);
            }
            self.trir_push_int_local(dst, v)?;
            if self.trir_local_elems(src)? == 0 {
                return Ok(push + 2);
            }
        }
    }

    /// One batch of [`Self::trir_shift_copy_run`] on two `Uni`s: up to
    /// [`COPY_BATCH`] codepoints off the front of the source whose walk
    /// leads to `push` are appended to the destination and shifted off,
    /// plus the codepoint that left, if one did. `None`, having changed
    /// nothing, when either list is not a `Uni` or the source is empty (a
    /// shift of an empty list reads 0, which the per-codepoint loop walks).
    ///
    /// Peeking, appending and shifting are three separate borrows, so a
    /// source that is its own destination ends in the state the
    /// per-codepoint loop leaves: the batch is appended, then shifted off
    /// the front.
    // Cost: O(b * t), b = codepoints in the batch, t = tests per codepoint.
    fn trir_copy_run_batch(
        &mut self,
        src: usize,
        dst: usize,
        push: usize,
        walk: &impl Fn(i64) -> usize,
    ) -> Option<CopyStep> {
        self.trir.ol[dst].as_uni()?;
        let mut buf = [0u32; COPY_BATCH];
        let (n, exit, more) = self.trir.ol[src].as_uni().and_then(|uni| {
            let live = uni.codes.as_slice();
            if live.is_empty() {
                return None;
            }
            let mut n = 0;
            for &code in live.iter().take(COPY_BATCH) {
                let at = walk(i64::from(code));
                if at != push {
                    return Some((n, Some((i64::from(code), at)), true));
                }
                buf[n] = code;
                n += 1;
            }
            Some((n, None, live.len() > n))
        })?;
        with_uni_codes_mut(&self.trir.ol[dst], |codes| {
            codes.extend_from_slice(&buf[..n])
        });
        let shifted = n + usize::from(exit.is_some());
        with_uni_codes_mut(&self.trir.ol[src], |codes| codes.advance(shifted));
        Some(match exit {
            Some((code, at)) => CopyStep::Exit { code, at },
            None => {
                let last = i64::from(buf[n - 1]);
                if more {
                    CopyStep::More { last }
                } else {
                    CopyStep::Drained { last }
                }
            }
        })
    }

    /// Pop the native operand stack.
    ///
    /// The compiler balances every bank, so it is never empty here; a
    /// hand-built chunk that got it wrong reads 0 rather than panicking,
    /// which keeps an internal bug from becoming a process abort (#8186).
    #[inline]
    /// [`super::TrOp::CreateO`]: `nqp::create` without the generic op's
    /// argument vector and id dispatch.
    // Cost: as `Interpreter::nqp_create`; O(1) for a core collection or
    // codepoint type.
    pub(super) fn trir_create(&mut self) -> Result<(), RuntimeError> {
        let ty = self.opop();
        // A type whose creation can run program code reads the routine stack:
        // push the deferred entries first (ADR-8673 D1), as `NqpOpGen` does.
        if self.trir.lazy.pending() && !super::lazy_frames::create_never_observes(&ty) {
            self.trir_observe();
        }
        let v = self.nqp_create(ty)?;
        self.trir.os.push(v);
        Ok(())
    }

    pub(super) fn ipop(&mut self) -> i64 {
        self.trir.ns.pop().unwrap_or(0)
    }

    /// Pop the boxed operand stack, with the same contract.
    #[inline]
    pub(super) fn opop(&mut self) -> Value {
        self.trir.os.pop().unwrap_or(Value::NIL)
    }
}

/// The most codepoints one [`Interpreter::trir_copy_run_batch`] peeks at.
const COPY_BATCH: usize = 64;

/// What one batch of a copy run did.
enum CopyStep {
    /// A codepoint left the copy path for op `at`.
    Exit { code: i64, at: usize },
    /// The source is empty; `last` was the final codepoint copied.
    Drained { last: i64 },
    /// The batch was full and the source still has codepoints.
    More { last: i64 },
}
