//! A `.first` whose block runs as light closure calls, without a loop plan:
//! what `vm_light_map_front` is to `.map`.
//!
//! The scan (`try_first_match_batched_in`) copies a chunk of the elements
//! out, turning those of an Array into cells, compiles the block's body and
//! merges its captures into the frame's env before the first element. A block
//! that reads only its parameter's value can see none of that, so its elements
//! are read one at a time here. The first element the light call does not take
//! hands the rest of the scan back.

use super::*;

/// Where [`Interpreter::light_first_front`] left the scan.
pub(crate) enum LightFirst {
    /// The scan is over: the match, as its index and value.
    Done(Option<(usize, Value)>),
    /// The scan goes on: from this index, or from the end down to it
    /// (exclusive). `None`: nothing was scanned.
    From(Option<usize>),
}

/// The scan's answer for the element `item` at `index`: an Array answers the
/// element's own container.
// Cost: O(1).
fn first_answer(target: &Value, live: &LiveItems, index: usize, item: Value) -> LightFirst {
    let array = live.array_or(target);
    let cell = Interpreter::promotable_array_len(&array)
        .filter(|&len| index < len)
        .and_then(|_| array.array_slot_ref(index, true));
    LightFirst::Done(Some((index, cell.unwrap_or(item))))
}

/// [`Interpreter::light_first_front`] for a plain string or integer: a
/// comparison of two words or texts runs no user code, so no element needs a
/// container of its own to be asked. The first element of another type hands
/// the rest of the scan back.
// Cost: O(i) comparisons, i = elements up to the hit.
fn literal_first_scan(
    matcher: &Value,
    target: &Value,
    live: &LiveItems,
    from_end: bool,
) -> LightFirst {
    if !matches!(matcher.view(), ValueView::Str(_) | ValueView::Int(_)) {
        return LightFirst::From(None);
    }
    let mut at = if from_end { live.len() } else { 0 };
    loop {
        let index = match from_end {
            true => at.min(live.len()).checked_sub(1),
            false => Some(at),
        };
        let Some((index, item)) = index.and_then(|index| Some((index, live.get(index)?))) else {
            return LightFirst::Done(None);
        };
        match crate::runtime::seq_helpers::match_aside::literal_element_match(&item, matcher) {
            Some(true) => return first_answer(target, live, index, item),
            Some(false) => at = if from_end { index } else { index + 1 },
            None => return LightFirst::From(Some(at)),
        }
    }
}

impl Interpreter {
    /// Scan `target`, whose elements `live` reads, for the first one the block
    /// `func` accepts (from the last one with `from_end`).
    // Cost: O(s + n), s = the block's top-level statements, n = its ops, plus
    // a light call per element scanned.
    pub(crate) fn light_first_front(
        &mut self,
        func: Option<&Value>,
        target: &Value,
        live: &LiveItems,
        from_end: bool,
    ) -> Result<LightFirst, RuntimeError> {
        let declined = LightFirst::From(None);
        let is_array = matches!(target.view(), ValueView::Array(..));
        if !is_array || crate::value::shaped_array::is_shaped_array(target) {
            return Ok(declined);
        }
        let Some(func) = func else {
            return Ok(declined);
        };
        let ValueView::Sub(data) = func.view() else {
            return Ok(literal_first_scan(func, target, live, from_end));
        };
        // `live` reads the elements' values, and a `\x` is the element.
        if super::vm_closure_light_terms::is_container_term(&data, 0) {
            return Ok(declined);
        }
        let Some((mut block, _)) = self.light_front_block(&data, 1) else {
            return Ok(declined);
        };
        // `next` and `last` in the block end an element or the scan.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        let mut at = if from_end { live.len() } else { 0 };
        loop {
            let index = if from_end {
                match at.min(live.len()).checked_sub(1) {
                    Some(index) => index,
                    None => return Ok(LightFirst::Done(None)),
                }
            } else {
                at
            };
            let Some(item) = live.get(index) else {
                return Ok(LightFirst::Done(None));
            };
            let value = crate::runtime::resolution_map_grep::unobservable_topic(&item);
            let accepted = match self.light_first_item(&mut block, &value) {
                Some(verdict) => verdict?,
                None => return Ok(LightFirst::From(Some(at))),
            };
            if accepted {
                return Ok(first_answer(target, live, index, item));
            }
            at = if from_end { index } else { index + 1 };
        }
    }

    /// Whether `block` accepts `item`, or `None` with nothing changed when the
    /// scan has to run its body itself.
    // Cost: as `call_light_item`, once more per `redo`; a regex the block
    // answers is matched against `item`.
    fn light_first_item(
        &mut self,
        block: &mut super::vm_closure_light_item::LightItemBlock,
        item: &Value,
    ) -> Option<Result<bool, RuntimeError>> {
        // A Hash-sourced `Pair` binds as a positional argument.
        let argument = [crate::runtime::utils::pair_as_positional(item)];
        let pred = loop {
            let when_matched = self.topic_state.when_matched();
            match self.call_light_item(block, &argument)? {
                Ok(pred) => break pred,
                Err(e) if e.is_own_redo() => continue,
                Err(e) if e.is_own_next() => return Some(Ok(false)),
                // `last` answers the element it was reached on.
                Err(e) if e.is_own_last() => return Some(Ok(true)),
                Err(e) if e.is_succeed() => {
                    self.topic_state.set_when_matched(when_matched);
                    break e.return_value.unwrap_or(Value::NIL);
                }
                Err(e) => return Some(Err(e)),
            }
        };
        // The Match a block answers is the caller's `$/`.
        if pred.is_match_instance() {
            self.env_mut()
                .insert_sym(crate::symbol::wk::match_var(), pred.clone());
            self.coherence
                .pending_local_updates
                .push(("/".to_string(), pred.clone()));
            crate::runtime::resolution_map_grep::writeback_current_match_locals(self);
        }
        Some(self.first_predicate_verdict(&pred, item))
    }
}
