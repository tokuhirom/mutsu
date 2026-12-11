//! `ForInit` / `ForNext`: a `for` loop with the implicit topic in a TRIR body
//! (ADR-20992 B.2; the compile side is `compile/for_loop.rs`).

use super::TrChunk;
use super::frame::TrFrame;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value};

/// `pos` of a source iterated through its `.iterator`.
const PULLED: i64 = -1;

impl Interpreter {
    /// Start a `for` loop over `iterable`. A plain `List` / `Array` is read in
    /// place by index, as the bytecode loop's live iteration reads it; an
    /// itemized value (`for $(1, 2)`, a sigilless name bound to a `Scalar`)
    /// is one iteration over itself; anything else -- a `Seq`, a `Range`, a
    /// `Hash`, a lazy-tailed `Array`, a user `Iterable` -- is iterated
    /// through its `.iterator`, so a lazy or streamed source keeps its
    /// interleaving with the body.
    // Cost: O(1) for an in-place source; otherwise the `.iterator` call.
    pub(super) fn exec_trir_for_init(
        &mut self,
        chunk: &TrChunk,
        frame: TrFrame,
        iter: u16,
        pos: u16,
    ) -> Result<Option<()>, RuntimeError> {
        let iterable = self.opop();
        let (source, start) = if iterable.is_container_ref() || iterable.as_varref().is_some() {
            (Value::array(vec![iterable]), 0)
        } else if Self::for_source_reads_in_place(&iterable) && !Self::has_lazy_tail(&iterable) {
            (iterable, 0)
        } else {
            // A call out of TRIR, as `MethodGen` is.
            self.trir_observe();
            let it = self.call_method_with_values(iterable, "iterator", Vec::new())?;
            if !self.trir_reseed_outers(chunk, frame) {
                return Ok(None);
            }
            (it, PULLED)
        };
        self.trir.ol[frame.obase as usize + iter as usize] = source;
        self.trir.nl[frame.nbase as usize + pos as usize] = start;
        Ok(Some(()))
    }

    /// Bind the loop's next element to `topic`, answering `false` once the
    /// source is exhausted. `alias` asks for the element's own container from
    /// an aliasable `Array` (`for_alias_array_element`), which the body can
    /// tell from a copy (`topic_alias_unobservable`).
    // Cost: O(1) for an in-place source; otherwise one `pull-one` call.
    pub(super) fn exec_trir_for_next(
        &mut self,
        chunk: &TrChunk,
        frame: TrFrame,
        (iter, pos, topic, alias): (u16, u16, u16, bool),
    ) -> Result<Option<bool>, RuntimeError> {
        let obase = frame.obase as usize;
        let pslot = frame.nbase as usize + pos as usize;
        let at = self.trir.nl[pslot];
        let item = if at == PULLED {
            let it = self.trir.ol[obase + iter as usize].clone();
            self.trir_observe();
            let v = self.call_method_with_values(it, "pull-one", Vec::new())?;
            if !self.trir_reseed_outers(chunk, frame) {
                return Ok(None);
            }
            if v.is_iteration_end() {
                return Ok(Some(false));
            }
            v
        } else {
            let source = &self.trir.ol[obase + iter as usize];
            let idx = at as usize;
            let Some(v) = crate::vm::for_live_array_item(source, idx) else {
                return Ok(Some(false));
            };
            self.trir.nl[pslot] = at + 1;
            if alias {
                Self::for_alias_array_element(source, idx).unwrap_or(v)
            } else {
                v
            }
        };
        self.trir.ol[obase + topic as usize] = item;
        Ok(Some(true))
    }

    /// Whether `v` is an `Array` with a lazy tail still to pull (ADR-19760).
    // Cost: O(1).
    fn has_lazy_tail(v: &Value) -> bool {
        v.with_array_inplace(|data, _| data.lazy_tail.as_deref().is_some_and(|t| !t.done))
            .unwrap_or(false)
    }
}
