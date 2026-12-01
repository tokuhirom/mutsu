//! The public `Mu.bless` signature, distinct from internal construction.

use super::*;

impl Interpreter {
    /// Validate `Mu.bless(*%attrinit)` before entering the constructor.
    // Cost: O(a + c) excluding user BUILD/TWEAK, a = arguments and c = class attributes.
    pub(crate) fn dispatch_bless_call(
        &mut self,
        target: &Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let positional = args
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
            .count();
        if positional != 0 {
            return Err(RuntimeError::new(
                crate::runtime::types::arity_message::too_many_positionals(1, 1, positional + 1),
            ));
        }
        self.dispatch_bless(target, args)
    }
}
