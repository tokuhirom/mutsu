//! Sink context for a `Seq` a statement hands back decontainerized (#21448).
//!
//! `my $s = SEQ` itemizes the shared `SeqBody` (`SeqBody::mark_itemized`), and
//! the statement-level `SinkPop` never forces an itemized body: rakudo leaves
//! `$s;` unpulled. But a statement whose value is the same `Seq` with its
//! container stripped -- `$s.Seq;` (a method answering its decontainerized
//! `self`) or `$s<>;` -- leaves a bare `Seq`, which rakudo sinks. The body
//! cannot tell the two apart, so the opcode that strips the container does
//! the pull when the next opcode is the statement's sink.

use super::*;
use crate::value::SeqBody;

impl Interpreter {
    /// The `Seq` receiver of a sunk method-call statement (`$s.Seq;`), when
    /// the call may hand that same `Seq` back as its value (#21448).
    ///
    /// `my $s = SEQ` itemized the shared `SeqBody` (`SeqBody::mark_itemized`),
    /// and sinking an itemized body is a no-op. A method whose value is its own
    /// decontainerized receiver (`Seq.Seq` answers `self`) answers a bare
    /// `Seq`, though, and rakudo sinks that, pulling the iterator. The body
    /// cannot tell the two apart, but the call site can: it saw the receiver
    /// and sees the answer. Only a zero-argument call with no modifier that
    /// the compiler marked as a sunk rvalue (`SinkPop(true, _)` right after
    /// it) on an itemized `Seq` qualifies, and not `.item`, whose answer is
    /// the receiver itemized again (rakudo leaves `$s.item;` unpulled).
    // Cost: O(1): one opcode match on the hot path; a receiver probe only when
    // the next opcode is a sunk-rvalue `SinkPop`.
    #[inline]
    pub(super) fn sunk_seq_receiver(&self, code: &CompiledCode, ip: usize) -> Option<Arc<SeqBody>> {
        if !matches!(code.ops.get(ip + 1), Some(OpCode::SinkPop(true, _))) {
            return None;
        }
        let name_idx = match &code.ops[ip] {
            OpCode::CallMethod {
                name_idx,
                arity: 0,
                modifier_idx: None,
                ..
            }
            | OpCode::CallMethodMut {
                name_idx,
                arity: 0,
                modifier_idx: None,
                named_spec_idx: None,
                ..
            } => *name_idx,
            _ => return None,
        };
        if Self::const_str(code, name_idx) == "item" {
            return None;
        }
        let receiver = self.stack.last()?;
        if !receiver.is_seq_value() {
            return None;
        }
        match receiver.view() {
            ValueView::Seq(body) if body.is_itemized() => Some(Arc::clone(&body)),
            _ => None,
        }
    }

    /// Sink the answer of a sunk method-call statement explicitly when it is
    /// the very `Seq` [`Self::sunk_seq_receiver`] saw as its receiver: the
    /// decontainerized `self` is a bare value, so the itemized exemption the
    /// following `SinkPop` honours does not apply to it (#21448).
    // Cost: O(1) unless it sinks; then the pull of the Seq's source.
    pub(super) fn sink_seq_returned_as_receiver(
        &mut self,
        receiver: Option<Arc<SeqBody>>,
    ) -> Result<(), RuntimeError> {
        let Some(receiver) = receiver else {
            return Ok(());
        };
        let answer = match self.stack.last() {
            Some(answer) if answer.is_seq_value() => answer.view(),
            _ => return Ok(()),
        };
        match answer {
            ValueView::Seq(body) if Arc::ptr_eq(&body, &receiver) => {
                self.sink_seq_body_explicit(&receiver)
            }
            _ => Ok(()),
        }
    }

    /// A sunk `$s<>;` statement (`DeitemizeZen` right before a `SinkPop`):
    /// the zen slice decontainerizes `$s`, and rakudo sinks the bare `Seq`
    /// that leaves, pulling its iterator. The shared body still carries the
    /// itemized mark `my $s = SEQ` put on it, which the `SinkPop` honours, so
    /// the pull happens here (#21448).
    // Cost: O(1) unless it sinks; then the pull of the Seq's source.
    pub(super) fn sink_decontainerized_seq_statement(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Result<(), RuntimeError> {
        if !matches!(code.ops.get(ip + 1), Some(OpCode::SinkPop(..))) {
            return Ok(());
        }
        let body = match self.stack.last() {
            Some(top) if top.is_seq_value() => match top.view() {
                ValueView::Seq(body) if body.is_itemized() => Arc::clone(&body),
                _ => return Ok(()),
            },
            _ => return Ok(()),
        };
        self.sink_seq_body_explicit(&body)
    }
}
