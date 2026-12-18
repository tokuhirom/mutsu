//! `nqp::p6staticouter($do)`: the code a code object was declared in
//! (ADR-11505 §2.6, through ADR-21159's descriptor chain).

use super::*;
use crate::static_code_info::StaticCodeInfo;
use crate::value::ValueView;
use std::sync::Arc;

/// The static descriptor of the code `data` runs: its own chunk's, or for a
/// named routine its compiled routine's.
// Cost: O(1).
pub(crate) fn sub_static_info(data: &crate::value::SubData) -> Option<Arc<StaticCodeInfo>> {
    data.compiled_code
        .as_ref()
        .or_else(|| data.compiled_routine.as_ref().map(|r| &r.code))
        .and_then(|code| code.static_info.clone())
}

impl Interpreter {
    /// `nqp::p6staticouter($do)`: a fresh code object for the code `$do` was
    /// declared in, named as that code (`<unit>` at the top), whose own static
    /// outer continues the chain; `nqp::null` above the outermost unit. The
    /// answer is the descriptor's, not the declaring code's body: it runs
    /// nothing when called (ADR-21159 §2.1).
    // Cost: O(1).
    pub(crate) fn nqp_p6staticouter(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let code = args.first().cloned().unwrap_or(Value::NIL);
        let ValueView::Sub(data) = code.view() else {
            return Err(RuntimeError::new("p6staticouter requires a CodeRef"));
        };
        let Some(outer) = sub_static_info(&data).and_then(|info| info.outer.clone()) else {
            return Ok(Value::NIL);
        };
        let mut chunk = crate::opcode::CompiledCode::new();
        let name = outer.name;
        chunk.static_info = Some(outer);
        let mut answer = crate::runtime::system_introspect::bare_block_sub_data(name, None, None);
        answer.is_bare_block = false;
        answer.is_direct_code = true;
        answer.compiled_code = Some(Arc::new(chunk));
        Ok(Value::sub_value(crate::gc::Gc::new(answer)))
    }
}
