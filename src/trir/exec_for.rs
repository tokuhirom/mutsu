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
    /// place by index, as the bytecode loop's live iteration reads it; a
    /// gather `Seq` or a lazy list is pulled one element per iteration, so
    /// its side effects interleave with the body; an itemized value
    /// (`for $(1, 2)`, a sigilless name bound to a `Scalar`) is one iteration
    /// over itself; anything else -- a `Seq`, a `Range`, a `Hash`, a user
    /// `Iterable` -- is iterated through its `.iterator`.
    ///
    /// `via_list` is `for X.list`: `X`'s own `.list` is called first, except
    /// on a gather `Seq`, whose `.list` is the gather read lazily (the
    /// bytecode `CallMethod`'s answer) and is pulled as such.
    // Cost: O(1) for an in-place or lazy source; otherwise the `.iterator`
    // (and `.list`) call.
    // Out of line: inlined into the op loop, it costs every op registers (#24457).
    #[inline(never)]
    pub(super) fn exec_trir_for_init(
        &mut self,
        chunk: &TrChunk,
        frame: TrFrame,
        (iter, pos, via_list): (u16, u16, bool),
    ) -> Result<Option<()>, RuntimeError> {
        let mut iterable = self.opop();
        if via_list {
            let receiver = super::entry::deref_cell(iterable.unwrap_varref());
            iterable = match gather_list_of(&receiver) {
                Some(list) => list,
                None => {
                    // A call out of TRIR, as `MethodGen` is.
                    self.trir_observe();
                    let v = self.call_method_with_values(receiver, "list", Vec::new())?;
                    if !self.trir_reseed_outers(chunk, frame) {
                        return Ok(None);
                    }
                    v
                }
            };
        } else if let Some(list) = gather_list_of(&iterable) {
            // `for $gather` claims the Seq, as the bytecode loop does.
            if let crate::value::ValueView::Seq(body) = iterable.view() {
                body.claim_single_use_once()?;
            }
            iterable = list;
        }
        // An itemized aggregate (`$[1, 2]`, a `$`-wrapped hash) is one item,
        // as `value_to_list` lists it for the bytecode loop.
        let itemized = match iterable.view() {
            crate::value::ValueView::Array(_, kind) => kind.is_itemized(),
            crate::value::ValueView::Hash(_) => iterable.hash_is_itemized(),
            _ => false,
        };
        let (source, start) =
            if itemized || iterable.is_container_ref() || iterable.as_varref().is_some() {
                (Value::array(vec![iterable]), 0)
            } else if matches!(iterable.view(), crate::value::ValueView::LazyList(_))
                || Self::for_source_reads_in_place(&iterable)
            {
                (iterable, 0)
            } else {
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
    // Cost: O(1) for an in-place source; otherwise one `pull-one` call, or
    // the production of one lazy element.
    // Out of line: inlined into the op loop, it costs every op registers (#24457).
    #[inline(never)]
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
        } else if matches!(
            self.trir.ol[obase + iter as usize].view(),
            crate::value::ValueView::LazyList(_)
        ) {
            let source = self.trir.ol[obase + iter as usize].clone();
            let crate::value::ValueView::LazyList(ll) = source.view() else {
                return Ok(Some(false));
            };
            // Pulled one element at a time, so a gather's or a lazy map's
            // side effects interleave with the body, as the bytecode loop's
            // lazy path does. Producing the element runs user code.
            self.trir_observe();
            let idx = at as usize;
            let got = self.force_lazy_list_vm_window(&ll, idx, idx + 1)?;
            if !self.trir_reseed_outers(chunk, frame) {
                return Ok(None);
            }
            match got.into_iter().next() {
                Some(v) if !v.is_iteration_end() => {
                    self.trir.nl[pslot] = at + 1;
                    v
                }
                _ => return Ok(Some(false)),
            }
        } else {
            let idx = at as usize;
            let source = &self.trir.ol[obase + iter as usize];
            if crate::vm::for_live_array_item(source, idx).is_none()
                && crate::vm::has_lazy_tail(source)
            {
                // Producing the element runs user code.
                let array = source.clone();
                self.trir_observe();
                self.reify_array_to(&array, idx + 1)?;
                if !self.trir_reseed_outers(chunk, frame) {
                    return Ok(None);
                }
            }
            let source = &self.trir.ol[obase + iter as usize];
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
}

/// The lazy list behind a gather `Seq` (ADR-11678 §2.4), or `None`.
// Cost: O(1).
fn gather_list_of(v: &Value) -> Option<Value> {
    match v.view() {
        crate::value::ValueView::Seq(body) => body
            .gather_source()
            .filter(|l| matches!(l.view(), crate::value::ValueView::LazyList(_))),
        _ => None,
    }
}
