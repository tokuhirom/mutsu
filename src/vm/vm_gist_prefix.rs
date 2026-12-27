//! What `.gist` and `say` read of a list that is still being produced.
//!
//! Rakudo's `List.gist` pulls elements until it has more than it shows, so
//! `say gather loop { take $++ }` prints 100 of them and `...`. A list that
//! says it is lazy prints as `(...)` and is not read at all; that is decided
//! elsewhere (`lazy_receiver_pull`).

use super::*;

/// The elements `.gist` shows, and one more to tell that the list goes on.
pub(super) const GIST_PULL: usize = 101;

impl Interpreter {
    /// The first [`GIST_PULL`] elements of `value`, a plain gather, an unread
    /// iterator or a sequence with an endpoint, when it has at least that many.
    /// `None` for a shorter one, whose elements are all produced now, and for
    /// every other value.
    // Cost: producing up to 101 elements; O(1) for a value that is no such list.
    pub(crate) fn gist_prefix(&mut self, value: &Value) -> Result<Option<Value>, RuntimeError> {
        let items = match value.view() {
            ValueView::Seq(body)
                if body.is_gather_source()
                    || (!body.is_lazy() && body.unpulled_iterator().is_some()) =>
            {
                let body = std::sync::Arc::clone(&body);
                // An iterator that calls itself lazy prints as `(...)`.
                self.resolve_seq_iterator_laziness(&body)?;
                if body.is_lazy() {
                    return Ok(None);
                }
                self.reify_seq_body_prefix(&body, GIST_PULL)?;
                body.iter().take(GIST_PULL).cloned().collect()
            }
            ValueView::LazyList(list)
                if !value.is_lazy_match_value()
                    && !list.is_genuinely_lazy()
                    && !list.is_infinite_spec()
                    && list.lazy_pipe.is_none() =>
            {
                self.force_lazy_list_vm_n(&list, GIST_PULL)?
            }
            _ => return Ok(None),
        };
        Ok((items.len() == GIST_PULL).then(|| Value::seq(items)))
    }
}
