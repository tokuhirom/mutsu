//! `@`-array assignment from a user iterator that reports `is-lazy` (#15305).
//!
//! Rakudo reifies such an array on demand, so `my @a = Seq.new($it)` or an
//! `Iterable` instance assigned to `@a` must not drain a never-ending
//! iterator. The array holds a [`crate::value::LazyList`] whose pulls call
//! `pull-one` ([`crate::value::CatPullMode::UserIterator`]).

use super::*;
use crate::core_ext::LazyListLazyPipeCtorsExt;
use crate::value::SeqBody;

impl Interpreter {
    /// Whether `iterator` is a user-defined `does Iterator` instance whose own
    /// `is-lazy` answers True. mutsu's built-in iterators carry their
    /// laziness as data and are handled by the Seq itself.
    // Cost: O(1) plus one user `is-lazy` call.
    pub(crate) fn is_lazy_user_iterator(&mut self, iterator: &Value) -> Result<bool, RuntimeError> {
        let class_name = match iterator.view() {
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            _ => return Ok(false),
        };
        if matches!(
            class_name.as_str(),
            "Iterator" | "FromLoopIterator" | "HeadIterator" | "RegexCombIterator"
        ) || !self.types.class_has_user_method(&class_name, "is-lazy")
        {
            return Ok(false);
        }
        Ok(self
            .try_compiled_method_or_interpret(iterator.clone(), "is-lazy", Vec::new())?
            .truthy())
    }

    /// `my @a = <Seq>`: when the Seq is an unpulled `Seq.new($it)` over a lazy
    /// user iterator, take the iterator and answer the lazy array over it.
    /// `None` leaves the Seq untouched for the ordinary reify.
    // Cost: O(1) plus one user `is-lazy` call.
    pub(crate) fn lazy_array_from_seq(
        &mut self,
        body: &SeqBody,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(iterator) = body.unpulled_iterator() else {
            return Ok(None);
        };
        if !self.is_lazy_user_iterator(&iterator)? {
            return Ok(None);
        }
        Ok(body
            .take_iterator_source()?
            .map(lazy_list_over_user_iterator))
    }

    /// `my @a = $iterable` for an instance with its own `iterator`: the lazy
    /// array over it when that iterator is lazy, else its drained elements.
    // Cost: O(n) for a finite iterator (n = elements), O(1) for a lazy one.
    pub(crate) fn array_from_iterable_instance(
        &mut self,
        iterable: &Value,
    ) -> Result<Value, RuntimeError> {
        let iterator = if let Some(result) =
            self.dispatch_mixin_method_call(iterable, "iterator", Vec::new())
        {
            result?
        } else {
            self.try_compiled_method_or_interpret(iterable.clone(), "iterator", vec![])?
        };
        if self.is_lazy_user_iterator(&iterator)? {
            return Ok(lazy_list_over_user_iterator(iterator));
        }
        let (items, _) = self.drive_iterator_value_items(iterator)?;
        Ok(crate::runtime::coerce_to_array(Value::real_array(items)))
    }
}

/// The unpulled `Seq.new($iterator)` body of `value`, not held in a `$`.
// Cost: O(1).
fn unpulled_seq(value: &Value) -> Option<std::sync::Arc<SeqBody>> {
    if !value.is_seq_value() {
        return None;
    }
    match value.view() {
        ValueView::Seq(body)
            if matches!(body.view(), crate::value::SeqView::Seq)
                && body.unpulled_iterator().is_some() =>
        {
            Some(std::sync::Arc::clone(&body))
        }
        _ => None,
    }
}

/// A pipe that pulls `iterator` one element at a time and keeps what it read.
// Cost: O(1).
fn stream_of_iterator(iterator: Value) -> Value {
    let body = SeqBody::deferred(crate::value::SeqSource::Iterator(iterator));
    body.mark_cache_requested();
    Value::lazy_list(crate::gc::Gc::new(crate::value::LazyList::new_stream_pipe(
        Value::seq_body(body),
    )))
}

/// The List over `iterator`, which has pulled nothing and pulls an element
/// when it is read. It is not lazy: a reader of all elements gets them.
// Cost: O(1).
pub(crate) fn deferred_list_over_iterator(iterator: Value) -> Value {
    let source = crate::value::SeqSource::Gather(stream_of_iterator(iterator));
    let body = SeqBody::deferred(source);
    match body.take_gather_as_list() {
        Some(list) => Value::seq_body(list),
        None => Value::seq_body(body),
    }
}

/// The lazy array value over `iterator`, pulled on demand.
// Cost: O(1).
pub(super) fn lazy_list_over_user_iterator(iterator: Value) -> Value {
    let mut list =
        crate::value::LazyList::new_cat_pull(iterator, crate::value::CatPullMode::UserIterator);
    list.mark_lazy();
    Value::lazy_list(crate::gc::Gc::new(list))
}

impl Interpreter {
    /// Whether a list operator reads `value` by pulling an iterator: an unread
    /// `Seq.new($iterator)`, or an object (a type object too) of a class that
    /// does `Iterable` with an `iterator` of its own, unless a `$` holds it.
    // Cost: O(1) for any other value; else O(1) memoized class probes.
    pub(super) fn pulls_an_iterator(&mut self, value: &Value) -> bool {
        if value.is_lazy_match_value() {
            return false;
        }
        let class = match value.view() {
            ValueView::Seq(_) => return unpulled_seq(value).is_some(),
            ValueView::Instance { class_name, .. } if !value.instance_is_itemized() => class_name,
            ValueView::Package(name) => name,
            _ => return false,
        };
        self.has_user_method_memo(class, crate::sym!("iterator"))
            && (value.is_iterable_instance() || self.class_does_role(class.as_str(), "Iterable"))
    }

    /// `value` as a pipe over the iterator it is read through, when
    /// [`Self::pulls_an_iterator`]. A `Seq` is consumed.
    // Cost: O(1), plus one call of the object's `iterator`.
    pub(super) fn iterator_stream(&mut self, value: &Value) -> Result<Option<Value>, RuntimeError> {
        if !self.pulls_an_iterator(value) {
            return Ok(None);
        }
        let iterator = match unpulled_seq(value) {
            Some(body) => match body.take_iterator_source()? {
                Some(iterator) => iterator,
                None => return Ok(None),
            },
            None => self.user_iterator_of(value)?,
        };
        Ok(Some(stream_of_iterator(iterator)))
    }

    /// `for $instance -> ...` over a bare instance whose class has its own
    /// `iterator` (`for.map` reads `self.iterator`): the lazy list over it
    /// when that iterator is lazy, else the Seq over it, so that a never-ending
    /// iterator is pulled one iteration at a time; `None` when `iterable` is
    /// anything else.
    // Cost: O(1) plus one user `iterator` call and one `is-lazy` call.
    pub(crate) fn lazy_for_source_of_instance(
        &mut self,
        iterable: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = iterable.view()
        else {
            return Ok(None);
        };
        let cn = class_name.resolve();
        if attributes.contains_key(crate::symbol::wk::array_storage())
            || !self.has_user_method(&cn, "iterator")
        {
            return Ok(None);
        }
        let iterator =
            self.try_compiled_method_or_interpret(iterable.clone(), "iterator", vec![])?;
        if self.is_lazy_user_iterator(&iterator)? {
            return Ok(Some(lazy_list_over_user_iterator(iterator)));
        }
        Ok(Some(Value::seq_body(SeqBody::deferred(
            crate::value::SeqSource::Iterator(iterator),
        ))))
    }

    /// Reify a whole `Seq.new($iterator)` the way rakudo's
    /// `List.from-iterator` does when the iterator's class writes its own
    /// `push-all`: one `push-all` into a fresh `IterationBuffer`, whose
    /// elements are the Seq's. ParaSeq's `BufferIterator.push-all` splices its
    /// buffer and hands the rest to its source's `push-all`, where pulling one
    /// element at a time cost a user method call per element (#17337).
    ///
    /// `false` (nothing pulled) when the iterator is a built-in one, or its
    /// `push-all` is the `Iterator` role's default: that one pulls one at a
    /// time, which is what the caller's own loop then does.
    // Cost: O(1) plus the user `push-all` and O(n) to read back its n elements.
    pub(crate) fn push_all_user_iterator_into(
        &mut self,
        iterator: &Value,
        out: &mut crate::value::PullOut,
    ) -> Result<bool, RuntimeError> {
        let Some(class_name) = self.types.user_iterator_class_with(iterator, "push-all") else {
            return Ok(false);
        };
        let target = self.nqp_create(Value::package(crate::sym!("IterationBuffer")))?;
        if self.is_iterator_role_default(&class_name, "push-all", std::slice::from_ref(&target))? {
            return Ok(false);
        }
        self.try_compiled_method_or_interpret(iterator.clone(), "push-all", vec![target.clone()])?;
        out.produced
            .extend(crate::runtime::nqp_ops_list::nqp_elems_of(&target).unwrap_or_default());
        Ok(true)
    }

    /// rakudo's `Seq.sink`: `self.iterator.sink-all`. When the iterator's
    /// class writes its own `sink-all`, that one call runs the Seq for its
    /// side effects (#17628); `false` (nothing run) otherwise, and the caller
    /// pulls the iterator to its end, which is what the `Iterator` role's
    /// default `sink-all` does.
    // Cost: O(1) plus the user `sink-all`.
    pub(crate) fn sink_all_user_iterator(
        &mut self,
        iterator: &Value,
    ) -> Result<bool, RuntimeError> {
        let Some(class_name) = self.types.user_iterator_class_with(iterator, "sink-all") else {
            return Ok(false);
        };
        if self.is_iterator_role_default(&class_name, "sink-all", &[])? {
            return Ok(false);
        }
        self.try_compiled_method_or_interpret(iterator.clone(), "sink-all", vec![])?;
        Ok(true)
    }

    /// Whether the `method` candidate `class_name` dispatches for `args` is
    /// the default the `Iterator`/`PredictiveIterator` role supplies (or no
    /// candidate binds), rather than one the class writes itself.
    // Cost: O(m * c), m = MRO length, c = candidates of `method`.
    fn is_iterator_role_default(
        &mut self,
        class_name: &str,
        method: &str,
        args: &[Value],
    ) -> Result<bool, RuntimeError> {
        let Some((_, def)) = self.resolve_method_with_owner(class_name, method, args)? else {
            return Ok(true);
        };
        Ok([def.original_role.as_deref(), def.role_origin.as_deref()]
            .into_iter()
            .flatten()
            .any(|role| {
                matches!(
                    role.strip_prefix("GLOBAL::").unwrap_or(role),
                    "Iterator" | "PredictiveIterator"
                )
            }))
    }
}

impl crate::runtime::type_state::TypeState {
    /// The class of `iterator` when it is an instance of a user class that
    /// declares or inherits a user `method` -- `None` for a built-in iterator.
    // Cost: O(1) amortized (the memoized user-method probe).
    fn user_iterator_class_with(&mut self, iterator: &Value, method: &str) -> Option<String> {
        let class_name = match iterator.view() {
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            _ => return None,
        };
        if matches!(
            class_name.as_str(),
            "Iterator" | "FromLoopIterator" | "HeadIterator" | "RegexCombIterator"
        ) || !self.class_has_user_method(&class_name, method)
        {
            return None;
        }
        Some(class_name.to_string())
    }
}
