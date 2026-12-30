//! What storing a `Seq` into an `@`/`%` container does to the `Seq` (#23081).
//!
//! Rakudo's `Array.STORE` / `Hash.STORE` iterate the right-hand side, and the
//! iterator of a `Seq` can be handed out once: after `my @a = s` the `Seq` in
//! `s` is consumed, unless something cached it first. The stores here copy the
//! elements out of the body, so they would leave it readable.
//!
//! [`Interpreter::own_seq_for_store`] takes the elements of a `Seq` somebody
//! else still holds and answers a private `Seq` over them, which the store then
//! reads as before. A `Seq` nobody else holds (`my @a = @b.map(...)`, by far
//! the usual case) is left alone: that it was not consumed cannot be observed.

use super::*;
use crate::value::{SeqBody, SeqTaken, SeqView};

impl Interpreter {
    /// The value a store into a container with `sigil` reads for `value`. An
    /// itemized `Seq` is one element to an `@` container, but a `%` container
    /// iterates it all the same (`my %h = $s`), so only the latter consumes it.
    /// Fails with `X::Seq::Consumed` when the `Seq` was already consumed.
    // Cost: O(1) unless `value` is a Seq held elsewhere too, then its pull
    // plus O(n) to copy the n elements.
    #[inline]
    pub(crate) fn own_seq_for_store(
        &mut self,
        value: Value,
        sigil: char,
    ) -> Result<Value, RuntimeError> {
        if !value.is_seq_value() {
            // A `%` container iterates what a `$` holds.
            let held = if sigil == '%' && value.holds_seq_body() {
                value.descalarize().clone()
            } else {
                value
            };
            let held = crate::value::lazy_iterator_use::own_lazy_seq(held)?;
            return self.take_hyper_seq(held);
        }
        self.own_shared_seq(value, sigil)
    }

    /// [`Self::own_seq_for_store`] for the value on top of the stack.
    // Cost: as `own_seq_for_store`.
    #[inline]
    pub(crate) fn own_stack_top_seq_for_store(&mut self, sigil: char) -> Result<(), RuntimeError> {
        if !self.stack.last().is_some_and(Value::holds_seq_body) {
            return Ok(());
        }
        let top = self.stack.pop().expect("checked above");
        let owned = self.own_seq_for_store(top, sigil)?;
        self.stack.push(owned);
        Ok(())
    }

    /// Tell the not yet run `Seq` on top of the stack that the assignment to a
    /// container with `sigil` about to read it copies the values out, so a
    /// `.grep` need not alias its matches to the source, nor the Pairs of a
    /// `.map` that fills a hash their values. Nothing for a `Seq` held
    /// elsewhere too.
    // Cost: O(1).
    pub(super) fn hint_stack_top_seq_copied(&self, sigil: char) {
        if let Some(ValueView::Seq(body)) = self
            .stack
            .last()
            .filter(|top| top.is_seq_value())
            .map(Value::view)
        {
            crate::value::SeqBody::drop_grep_aliasing_if_unshared(&body);
            if sigil == '%' {
                crate::value::SeqBody::copy_pair_values_if_unshared(&body);
            }
        }
    }

    /// Make the `Seq` on top of the stack one that two stores into a container
    /// with `sigil` can both read (`our @a = s` fills the local slot and the
    /// package's variable): a private body that keeps its elements.
    // Cost: as `own_seq_for_store`.
    pub(crate) fn keep_stack_top_seq_for_stores(
        &mut self,
        sigil: char,
    ) -> Result<(), RuntimeError> {
        self.own_stack_top_seq_for_store(sigil)?;
        let Some(ValueView::Seq(body)) = self.stack.last().map(Value::view) else {
            return Ok(());
        };
        let iterated = match body.view() {
            SeqView::Seq => true,
            SeqView::ItemSeq => sigil == '%',
            _ => false,
        };
        // A lazy user iterator is handed to the array whole.
        let body = std::sync::Arc::clone(&body);
        let lazy = match body.unpulled_iterator() {
            Some(iterator) if iterated => self.is_lazy_user_iterator(&iterator)?,
            _ => false,
        };
        if iterated && !lazy {
            body.mark_cache_requested();
        }
        Ok(())
    }

    /// The right-hand side of a list assignment (`my ($a, $b) = s`), which
    /// iterates an itemized `Seq` too. A lazy source stays lazy: the targets
    /// pull what they take.
    // Cost: O(1) unless `value` is a Seq held elsewhere too, then O(n) to copy
    // the n elements it holds.
    pub(crate) fn own_seq_for_list_assign(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if value.holds_seq_body() && !value.is_seq_value() {
            return self.take_hyper_seq(value.descalarize().clone());
        }
        if !matches!(value.view(), ValueView::Seq(body) if SeqBody::is_shared(&body)) {
            return Ok(value);
        }
        self.consume_seq_as_list(value)
    }

    /// The value a `for` loop iterates for `value`: a `Seq` somebody else can
    /// still read gives its elements to the loop and is consumed. An itemized
    /// `Seq` is one iteration of its own and stays.
    // Cost: as `own_seq_for_store`.
    #[inline]
    pub(super) fn own_seq_for_loop(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if !value.is_seq_value() {
            return Ok(value);
        }
        self.own_shared_seq(value, '@')
    }

    #[inline(never)]
    fn own_shared_seq(&mut self, value: Value, sigil: char) -> Result<Value, RuntimeError> {
        let ValueView::Seq(body) = value.view() else {
            return Ok(value);
        };
        let iterated = match body.view() {
            SeqView::Seq => true,
            SeqView::ItemSeq => sigil == '%',
            _ => false,
        };
        if !iterated || !SeqBody::is_shared(&body) {
            return Ok(value);
        }
        // A lazy user iterator makes an `@` container lazy; that path takes
        // the iterator out of the Seq itself (`lazy_array_from_seq`).
        if let Some(iterator) = body.unpulled_iterator()
            && self.is_lazy_user_iterator(&iterator)?
        {
            return Ok(value);
        }
        let (items, outcome) = self.take_seq_body(&body)?;
        Ok(match outcome {
            SeqTaken::Taken if body.has_bare_values() => Value::seq_bare_values(items),
            SeqTaken::Taken if body.has_element_containers() => {
                Value::seq_element_containers(items)
            }
            SeqTaken::Taken => Value::seq(items),
            // Cached or already read: every reader gets the kept elements.
            SeqTaken::Served => value,
        })
    }
}
