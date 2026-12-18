//! `IterationBuffer.push` / `.unshift` bind their arguments raw (#17658), and
//! so does `.BIND-POS` its value (#20018).
//!
//! Rakudo declares them `push(IterationBuffer:D: Mu \value)` and
//! `BIND-POS(IterationBuffer:D: int $pos, Mu \value)`: the buffer stores
//! the argument itself, so `$ib.push($x); $x = 6` shows through the buffer, as
//! it does for `nqp::push` (#17957). A built-in method row receives values, not
//! the caller's containers, so before a `push`/`unshift` call site dispatches on
//! a buffer, each argument read from a `$`-scalar variable is replaced by that
//! variable's shared cell -- the cell an `is rw` parameter binds
//! (`capture_rw_arg_cell`). The row then stores the cell, and element reads
//! decontainerize it at their usual chokepoints.

use super::*;

impl Interpreter {
    /// Box the arguments of the method call at `code.ops[ip]` into their
    /// caller variables' shared cells when it is `push`/`unshift` (every
    /// argument) or `BIND-POS` (the value, not the position) on an
    /// `IterationBuffer`. Stack: `[.., receiver, args...]`; the receiver and
    /// the arguments stay where they are, only argument values are replaced.
    // Cost: O(1) unless the call is `push`/`unshift`/`BIND-POS` with argument sources on
    // a buffer; then O(a * l), a = arguments, l = frame locals (the by-name
    // slot fallback of `capture_rw_arg_cell`).
    pub(super) fn bind_iteration_buffer_args_raw(&mut self, code: &CompiledCode, ip: usize) {
        let (name_idx, arity, arg_sources_idx) = match &code.ops[ip] {
            OpCode::CallMethod {
                name_idx,
                arity,
                arg_sources_idx: Some(sources),
                quoted: false,
                ..
            }
            | OpCode::CallMethodMut {
                name_idx,
                arity,
                arg_sources_idx: Some(sources),
                quoted: false,
                ..
            } => (*name_idx, *arity as usize, *sources),
            _ => return,
        };
        // The first argument bound raw: a `BIND-POS` position is a value.
        let first_raw = match crate::vm::vm_value_helpers::const_str(code, name_idx) {
            "push" | "unshift" => 0,
            "BIND-POS" => 1,
            _ => return,
        };
        let len = self.stack.len();
        if arity == 0 || len <= arity {
            return;
        }
        let receiver = self.stack[len - arity - 1].clone().into_deref();
        if !crate::runtime::nqp_ops_list::is_iteration_buffer(&receiver) {
            return;
        }
        let ValueView::Array(entries, ..) = code.constants[arg_sources_idx as usize].view() else {
            return;
        };
        let sources: Vec<(usize, String, Option<u32>)> = entries
            .iter()
            .take(arity)
            .enumerate()
            .skip(first_raw)
            .filter_map(|(i, entry)| {
                let (name, slot) = crate::vm::vm_call_helpers::decode_arg_source_entry(entry)?;
                Some((i, name, slot))
            })
            .collect();
        for (i, name, slot) in sources {
            // An `@`/`%`/`&` variable is its own container; a readonly term or
            // binding has none to share, so its value is what binds.
            if name.starts_with(['@', '%', '&'])
                || slot.is_some_and(|slot| code.readonly_term_slot(slot as usize))
                || self.name_is_readonly_binding(&name)
            {
                continue;
            }
            let pos = len - arity + i;
            let value = self.stack[pos].clone();
            if value.is_string_pair_value() {
                continue;
            }
            self.stack[pos] = self.capture_rw_arg_cell(code, &name, value, slot);
        }
    }
}
