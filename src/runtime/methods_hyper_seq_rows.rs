//! The routines behind the `HyperSeq`/`RaceSeq` rows and the `hyper`/`race`
//! twins that take `:batch`/`:degree` (ADR-11276 §9.137).

use super::*;

impl Interpreter {


    /// `.hyper` / `.race` on a hyper or race sequence: the same elements as
    /// the other flavour (or this one).
    // Cost: O(1).
    pub(crate) fn hyper_seq_rewrap(
        &mut self,
        target: &Value,
        hyper: bool,
    ) -> Result<Value, RuntimeError> {
        let (items, _) = hyper_seq_body(target)
            .ok_or_else(|| RuntimeError::new("hyper/race on a non-hyper sequence"))?;
        Ok(if hyper {
            Value::hyper_seq_body(items)
        } else {
            Value::race_seq_body(items)
        })
    }

    /// `HyperSeq.configuration`: a `HyperConfiguration` exposing the
    /// `.batch`/`.degree` the sequence was hyperized with, or the core
    /// defaults when unspecified (the `hyperize` dist reads it).
    // Cost: O(1).
    pub(crate) fn hyper_seq_configuration(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        let (items, _) = hyper_seq_body(target)
            .ok_or_else(|| RuntimeError::new("configuration on a non-hyper sequence"))?;
        let (batch, degree) = items.hyper_config().unwrap_or((None, None));
        Ok(Self::make_hyper_configuration(batch, degree))
    }

    /// `HyperSeq.iterator`: a hyper or race sequence allows a single iterator
    /// (rakudo #4413), so a second `.iterator` throws `X::Seq::Consumed`,
    /// even though the body is reified from birth. The check and the mark are
    /// one atomic step, so concurrent workers racing for the iterator resolve
    /// to exactly one winner.
    // Cost: O(n), n = elements of the sequence.
    pub(crate) fn hyper_seq_iterator(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        let (items, is_hyper) = hyper_seq_body(target)
            .ok_or_else(|| RuntimeError::new("iterator on a non-hyper sequence"))?;
        if items.claim_hyper_iterator_once().is_err() {
            let type_name = if is_hyper { "HyperSeq" } else { "RaceSeq" };
            return Err(crate::value::seq_consumed_error_for(type_name));
        }
        let list = hyper_seq_as_list(target).unwrap_or(Value::NIL);
        Ok(crate::builtins::iterator_construct::build_iterator_instance(&list))
    }

    /// `HyperSeq.map` / `.grep`: the list's answer, kept a hyper (race)
    /// sequence. A small sequence runs its callbacks on the worker pool, so
    /// inter-item synchronization (a `Promise` await chain) works; a large
    /// one (1000 elements or more) takes the sequential list path, as the
    /// workers' batches would retain every expanded result until their join.
    // Cost: O(n), n = elements of the sequence (one callback call each).
    pub(crate) fn hyper_seq_map_grep(
        &mut self,
        target: &Value,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let (items, is_hyper) = hyper_seq_body(target)
            .ok_or_else(|| RuntimeError::new("map/grep on a non-hyper sequence"))?;
        // `:k`, `:kv`, `:p` need the index within the whole sequence, which a
        // batch does not know.
        let adverbs = method == "grep" && args.len() > 1;
        if let Some(source) = items.hyper_source()
            && matches!(source.view(), ValueView::Array(_, kind) if kind.is_real_array())
            && (items.len() >= 1000 || adverbs)
        {
            if !crate::runtime::utils::is_shaped_array(&source) {
                // The list path writes an Array's elements itself.
                return self.hyper_list_map_grep(source, method, args, is_hyper);
            }
            if let Some((lent, loans)) = super::element_loans::ElementLoans::lend(&source) {
                let list = Value::array_with_kind(
                    Value::array_arc(lent),
                    crate::value::ArrayKind::List,
                );
                let result = self.hyper_list_map_grep(list, method, args, is_hyper);
                self.settle_element_loans(loans)?;
                return result;
            }
        }
        if items.len() < 1000 && !adverbs {
            let block = args.first().cloned().unwrap_or(Value::NIL);
            let result = self.hyper_source_map_grep(&items, block, method == "map", is_hyper)?;
            return Ok(if is_hyper {
                Value::hyper_seq(result)
            } else {
                Value::race_seq(result)
            });
        }
        let list = hyper_seq_as_list(target).unwrap_or(Value::NIL);
        self.hyper_list_map_grep(list, method, args, is_hyper)
    }

    /// The callback over the elements of a small sequence, on the workers. An
    /// Array's elements are lent to it in containers, so what it writes gets
    /// back to the array.
    // Cost: O(n), n = elements of the sequence (one callback call each).
    fn hyper_source_map_grep(
        &mut self,
        items: &crate::value::SeqBody,
        block: Value,
        is_map: bool,
        is_hyper: bool,
    ) -> Result<Vec<Value>, RuntimeError> {
        let config = items.hyper_config();
        let Some(source) = items.hyper_source() else {
            return self.exec_hyper_race_map_grep(items, block, is_map, is_hyper, config);
        };
        let keeps_cells = matches!(block.view(), ValueView::Sub(data)
                if super::callback_containers::callback_needs_element_cells(&data))
            || super::callback_containers::callback_writes_typed_elements(&source, &block);
        let cells = if keeps_cells {
            let _structure =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, &source);
            Self::array_element_cells(&source)
        } else {
            None
        };
        let (mut result, loans) = if let Some(cells) = cells {
            (
                self.exec_hyper_race_map_grep(&cells, block, is_map, is_hyper, config),
                None,
            )
        } else if let Some((lent, loans)) = super::element_loans::ElementLoans::lend(&source) {
            (
                self.exec_hyper_race_map_grep(&lent, block, is_map, is_hyper, config),
                Some(loans),
            )
        } else {
            let bare = super::element_loans::container_less_items(items.to_vec());
            (
                self.exec_hyper_race_map_grep(&bare, block, is_map, is_hyper, config),
                None,
            )
        };
        // What a dying callback wrote before stays written, as in `.map`.
        if let Some(loans) = loans {
            self.settle_element_loans(loans)?;
        }
        if let Ok(values) = &mut result {
            for value in values {
                *value = value.deref_container();
            }
        }
        result
    }

    /// `.map` / `.grep` of `list` on this thread, as a hyper or race sequence.
    // Cost: O(n), n = elements of `list` (one callback call each).
    fn hyper_list_map_grep(
        &mut self,
        list: Value,
        method: &str,
        args: Vec<Value>,
        is_hyper: bool,
    ) -> Result<Value, RuntimeError> {
        let result = if method == "map" {
            self.dispatch_map_method(list, args)?
        } else {
            self.dispatch_grep_method(list, args)
                .unwrap_or_else(|| Err(RuntimeError::new("grep declined")))?
        };
        // ADR-0058: the list's `.map`/`.grep` hands back a Seq whose callback
        // has not run; `value_to_list` reads it through pure code.
        self.reify_map_grep_seq(&result)?;
        let result_items = crate::runtime::utils::value_to_list(&result);
        // ... and so may each element, when the callback itself returned a
        // `.map`/`.grep` Seq: the hyper sequence is built eagerly from them.
        self.reify_map_grep_seq_args(&result_items)?;
        Ok(if is_hyper {
            Value::hyper_seq(result_items)
        } else {
            Value::race_seq(result_items)
        })
    }

    /// The `:batch` / `:degree` of a `.hyper` / `.race` call; a non-positive
    /// one is `X::Invalid::Value`.
    // Cost: O(a), a = arguments of the call.
    pub(crate) fn hyper_adverbs(
        method: &str,
        args: &[Value],
    ) -> Result<(Option<i64>, Option<i64>), RuntimeError> {
        let mut batch: Option<i64> = None;
        let mut degree: Option<i64> = None;
        for arg in args {
            let (key, val) = match arg.view() {
                ValueView::Pair(k, v) => (k.to_string(), crate::runtime::to_int(v)),
                ValueView::ValuePair(k, v) => (k.to_string_value(), crate::runtime::to_int(v)),
                _ => continue,
            };
            if key == "batch" {
                batch = Some(val);
            } else if key == "degree" {
                degree = Some(val);
            }
        }
        for (name, value) in [("batch", batch), ("degree", degree)] {
            if let Some(v) = value
                && v <= 0
            {
                let mut attrs = ValueMap::default();
                attrs.insert("method".to_string(), Value::str(method.to_string()));
                attrs.insert("name".to_string(), Value::str(name.to_string()));
                attrs.insert("value".to_string(), Value::int(v));
                attrs.insert(
                    "message".to_string(),
                    Value::str(format!("Invalid value '{v}' for :{name} on method {method}")),
                );
                return Err(RuntimeError::typed("X::Invalid::Value", attrs));
            }
        }
        Ok((batch, degree))
    }

    /// `.hyper(:$batch, :$degree)` / `.race(...)` on a list: the adverbs
    /// validated (a non-positive one is `X::Invalid::Value`) and remembered
    /// for `.configuration`.
    // Cost: O(n + a), n = elements of the receiver, a = named arguments.
    pub(crate) fn hyperize_with_config(
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let (batch, degree) = Self::hyper_adverbs(method, args)?;
        // The invocant of a method call is its value: `$r.hyper(:4degree)`
        // over `my $r = ^3` batches the range's elements, not one item.
        let source = target.deref_container().deitemize_for_sigil_bind();
        let items = {
            let _structure =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, &source);
            crate::runtime::utils::value_to_list(&source)
        };
        let body = crate::value::SeqBody::reified(items);
        if !args.is_empty() {
            body.set_hyper_config(batch, degree);
        }
        if matches!(source.view(), ValueView::Array(..)) || source.is_range() {
            body.set_hyper_source(source);
        }
        Ok(if method == "hyper" {
            Value::hyper_seq_body(body)
        } else {
            Value::race_seq_body(body)
        })
    }
}

/// The elements of a hyper or race sequence, and whether it is a hyper
/// one; `None` for anything else.
// Cost: O(1).
fn hyper_seq_body(target: &Value) -> Option<(std::sync::Arc<crate::value::SeqBody>, bool)> {
    match target.view() {
        ValueView::HyperSeq(items) => Some((items.clone(), true)),
        ValueView::RaceSeq(items) => Some((items.clone(), false)),
        _ => None,
    }
}

/// The sequence as a plain `List`, which every method a hyper or race
/// sequence does not declare reads.
// Cost: O(n), n = elements of the sequence.
pub(crate) fn hyper_seq_as_list(target: &Value) -> Option<Value> {
    let (items, _) = hyper_seq_body(target)?;
    Some(Value::array_with_kind(
        crate::value::Value::array_arc(items.to_vec()),
        crate::value::ArrayKind::List,
    ))
}
