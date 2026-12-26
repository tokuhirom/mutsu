//! The per-element call of a block that a built-in asks for each element's key
//! (`.classify`, `.categorize` and their `:as`) as a light closure call
//! (ADR-23196 C2), the way `vm_light_first_front` calls the block of `.first`.

use super::*;

/// The block of a `.classify` or a `.categorize`, when it may run light.
pub(crate) struct LightMapper(Option<super::vm_closure_light_item::LightItemBlock>);

impl Interpreter {
    /// `func` for [`Self::call_light_mapper`], which an element that the light
    /// call does not take retires.
    // Cost: O(s + n), s = the block's top-level statements, n = its ops.
    pub(crate) fn light_mapper(&self, func: Option<&Value>) -> LightMapper {
        let Some(ValueView::Sub(data)) = func.map(Value::view) else {
            return LightMapper(None);
        };
        let block = self.light_front_block(&data, 1).map(|(block, _)| block);
        // A block that lists its topic wants the element's container.
        LightMapper(block.filter(|block| !block.lists_topic()))
    }

    /// What the block of `mapper` answers for `item`, or `None` with nothing
    /// changed when the ordinary call has to run it.
    // Cost: as `call_light_item`.
    pub(crate) fn call_light_mapper(
        &mut self,
        mapper: &mut LightMapper,
        item: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let block = mapper.0.as_mut()?;
        let when_matched = self.topic_state.when_matched();
        let answer = match self.call_light_item(block, std::slice::from_ref(item)) {
            Some(answer) => answer,
            None => {
                mapper.0 = None;
                return None;
            }
        };
        crate::vm::vm_stats::record_dispatch_entry_outcome("classify", "light");
        Some(match answer {
            Ok(value) => Ok(value.deref_container()),
            Err(e) if e.is_succeed() => {
                self.topic_state.set_when_matched(when_matched);
                Ok(e.return_value.unwrap_or(Value::NIL).deref_container())
            }
            Err(e) => Err(e),
        })
    }
}
