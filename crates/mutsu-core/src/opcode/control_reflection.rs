//! Identify handler bodies whose lexical names can be read reflectively.
//! Direct-slot handlers keep the ordinary inline writeback path; a reflective
//! handler needs the lexical scope captured when its CONTROL was installed.

use super::*;

impl CompiledCode {
    /// Inspect the compiled handler body once, after compilation. Only a
    /// name-based lexical read needs the installation-scope view; caller
    /// inspection keeps its dynamic scope and direct slot reads need no env.
    // Cost: O(k), k = opcodes in the handler body.
    pub fn handler_reads_names_reflectively(&self, start: usize, end: usize) -> bool {
        self.ops[start..end].iter().any(|op| match op {
            OpCode::IndirectTypeLookup { .. }
            | OpCode::IndirectTypeLookupStore
            | OpCode::IndirectCodeLookup(_)
            | OpCode::SymbolicDeref { .. }
            | OpCode::SymbolicDerefStore(_)
            | OpCode::GetLexicalStash { .. } => true,
            OpCode::GetPseudoStash(name_idx) | OpCode::GetPseudoStashKeyed(name_idx) => self
                .constants
                .get(*name_idx as usize)
                .and_then(Value::as_str)
                .is_some_and(pseudo_stash_names_enclosing_scope),
            OpCode::NqpOp { id, .. } => nqp_op_names_lexical(*id, false),
            OpCode::CallFunc { name_idx, .. } | OpCode::CallFuncNamed { name_idx, .. } => {
                self.call_names_eval(*name_idx)
                    || self
                        .constants
                        .get(*name_idx as usize)
                        .and_then(Value::as_str)
                        .is_some_and(|name| name == "repl")
            }
            OpCode::CallMethod { name_idx, .. } | OpCode::CallMethodMut { name_idx, .. } => self
                .constants
                .get(*name_idx as usize)
                .and_then(Value::as_str)
                .is_some_and(compiles_in_caller_scope),
            _ => false,
        })
    }
}
