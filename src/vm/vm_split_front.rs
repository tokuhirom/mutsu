//! `$str.split($sep)` and `$str.split(@seps, :v, :skip-empty)` where nothing
//! but the pieces has to be decided: a plain `Str` cut by plain `Str`s, with
//! `Bool` adverbs.
//!
//! The method-table lanes take neither a list argument nor a named one, so
//! such a call went through the general dispatch, which builds a Pair for
//! each adverb and asks every probe a call with arguments may need. A
//! tokenizer (`Text::CSV`) makes one for each line it reads.
//!
//! The pieces are the row's own (`builtins::split`). Everything else declines
//! with nothing changed: a limit, a regex, another adverb or value, an
//! argument spread with `|`, and a `split` of the program's own.

use super::*;
use crate::builtins::split::{SplitOpts, SplitSink, split_by_string, split_by_strings};

impl Interpreter {
    /// The answer to the call at `code.ops[ip]` with `operands`, the receiver
    /// and its arguments as the site stacks them, when it is a plain `split`.
    // Cost: O(1) for a call of another method; else as `split_by_strings`.
    pub(super) fn plain_split_answer(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        operands: &[Value],
    ) -> Option<Value> {
        let (name_idx, sources, spec) = match *code.ops.get(ip)? {
            OpCode::CallMethodMut {
                name_idx,
                modifier_idx: None,
                quoted: false,
                arg_sources_idx,
                named_spec_idx,
                ..
            } => (name_idx, arg_sources_idx, named_spec_idx),
            OpCode::CallMethod {
                name_idx,
                modifier_idx: None,
                quoted: false,
                arg_sources_idx,
                ..
            } => (name_idx, arg_sources_idx, None),
            _ => return None,
        };
        let split = crate::sym!("split");
        let (target, args) = operands.split_first()?;
        if code.const_sym(name_idx) != split
            || !target.is_str_value()
            || sources.is_some_and(|idx| {
                super::vm_call_helpers::decoded_arg_sources(code, idx).is_none_or(|d| d.has_slip)
            })
        {
            return None;
        }
        let entries = match spec {
            Some(idx) => code.named_arg_specs.get(idx as usize)?.entries.as_slice(),
            None => &[],
        };
        let mut opts = SplitOpts::default();
        let mut splitter = None;
        for (at, arg) in args.iter().enumerate() {
            if let Some(entry) = entries.iter().find(|e| e.pos as usize == at) {
                set_adverb(&mut opts, &entry.key, arg)?;
            } else if let ValueView::Pair(key, value) = arg.view() {
                set_adverb(&mut opts, key.as_str(), &value)?;
            } else if splitter.replace(arg).is_some() {
                return None;
            }
        }
        let splitter = splitter?;
        if !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || self.types.wrap_chains_may_reach(target)
            || self.native_lever_a_user_override_sym(target, split)
            // Two adverbs that exclude each other: the row reports it.
            || [opts.v, opts.k, opts.kv, opts.p].iter().filter(|on| **on).count() > 1
        {
            return None;
        }
        let base = crate::value::str_iter::shared_text(target);
        let mut sink = SplitSink::new(&opts, &base);
        match splitter.view() {
            ValueView::Str(sep) => sink.extend(split_by_string(&base, &sep, None)),
            ValueView::Array(items, _) => {
                if items.composition.is_composed()
                    || items.has_native_backing()
                    || items.shape.is_some()
                {
                    return None;
                }
                let items = super::vm_list_assign_contents::private_source(&items);
                let seps = items
                    .iter()
                    .map(|sep| Some(sep.deref_container()).filter(Value::is_str_value))
                    .collect::<Option<Vec<Value>>>()?;
                split_by_strings(&base, &seps, None, &mut sink);
            }
            _ => return None,
        }
        Some(Value::seq_bare_values(sink.finish()))
    }

    /// [`Self::plain_split_answer`] at a site of the interpreter, whose
    /// operands are on the stack: `true` when the answer took their place.
    // Cost: as `plain_split_answer`.
    #[inline]
    pub(super) fn try_split_site_front(&mut self, code: &CompiledCode, ip: usize) -> bool {
        let (OpCode::CallMethodMut {
            name_idx, arity, ..
        }
        | OpCode::CallMethod {
            name_idx, arity, ..
        }) = code.ops[ip]
        else {
            return false;
        };
        arity > 0
            && code.const_sym(name_idx) == crate::sym!("split")
            && self.run_split_site_front(code, ip, arity as usize)
    }

    // Cost: as `plain_split_answer`.
    fn run_split_site_front(&mut self, code: &CompiledCode, ip: usize, arity: usize) -> bool {
        let Some(base) = self.stack.len().checked_sub(arity + 1) else {
            return false;
        };
        let operands = self.stack.split_off(base);
        let Some(answer) = self.plain_split_answer(code, ip, &operands) else {
            self.stack.extend(operands);
            return false;
        };
        self.stack.push(Value::NIL);
        self.finish_scalar_row_front(code, answer);
        true
    }
}

/// Set the adverb `key` of a `split` to `value`. `None` for a name `split`
/// does not read (the row drops it) or a value that is no `Bool`.
// Cost: O(1).
fn set_adverb(opts: &mut SplitOpts, key: &str, value: &Value) -> Option<()> {
    let ValueView::Bool(on) = value.view() else {
        return None;
    };
    *match key {
        "v" => &mut opts.v,
        "k" => &mut opts.k,
        "kv" => &mut opts.kv,
        "p" => &mut opts.p,
        "skip-empty" => &mut opts.skip_empty,
        _ => return None,
    } = on;
    Some(())
}
