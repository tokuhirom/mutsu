//! The routines behind the `HyperSeq`/`RaceSeq` rows and the `hyper`/`race`
//! twins that take `:batch`/`:degree` (ADR-11276 §9.137).

use super::*;
use crate::value::HyperCall;

impl Interpreter {


    /// `.hyper` / `.race` on a hyper or race sequence: the same elements as
    /// the other flavour, read with its one iterator, or this very sequence.
    // Cost: O(1) for this flavour, or when nothing has read the sequence; else
    // O(n), n = its elements.
    pub(crate) fn hyper_seq_rewrap(
        &mut self,
        target: &Value,
        hyper: bool,
    ) -> Result<Value, RuntimeError> {
        let (items, is_hyper) = hyper_seq_body(target)
            .ok_or_else(|| RuntimeError::new("hyper/race on a non-hyper sequence"))?;
        if hyper == is_hyper {
            return Ok(target.clone());
        }
        let unread = items.is_hyper_stage();
        if !items.read_hyper(crate::value::HyperRead::Iterator) {
            return Err(crate::builtins::method_table::hyper_seq_consumed_error(target));
        }
        // One nothing has read runs when the new sequence is read.
        let body = if unread {
            crate::value::SeqBody::deferred(crate::value::SeqSource::HyperMapGrep(Box::new(
                crate::value::HyperStage {
                    source: target.clone(),
                    call: HyperCall::Batch,
                    args: Vec::new(),
                    fatal: false,
                },
            )))
        } else {
            crate::value::SeqBody::reified(items.to_vec())
        };
        let (batch, degree) = items.hyper_config().unwrap_or((None, None));
        body.set_hyper_config(batch, degree);
        if let Some(source) = items.hyper_source() {
            body.set_hyper_source(source);
        }
        Ok(if hyper {
            Value::hyper_seq_body(body)
        } else {
            Value::race_seq_body(body)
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
        let (items, _) = hyper_seq_body(target)
            .ok_or_else(|| RuntimeError::new("iterator on a non-hyper sequence"))?;
        self.reify_map_grep_seq(target)?;
        if !items.read_hyper(crate::value::HyperRead::Iterator) {
            return Err(crate::builtins::method_table::hyper_seq_consumed_error(target));
        }
        let list = hyper_seq_as_list(target).unwrap_or(Value::NIL);
        Ok(crate::builtins::iterator_construct::build_iterator_instance(&list))
    }

    /// `HyperSeq.map` / `.grep`: a hyper (race) sequence of the same
    /// configuration whose callbacks run when it is read.
    // Cost: O(1).
    pub(crate) fn hyper_seq_map_grep(
        &mut self,
        target: &Value,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let (items, is_hyper) = hyper_seq_body(target)
            .ok_or_else(|| RuntimeError::new("map/grep on a non-hyper sequence"))?;
        let args = if method == "map" {
            super::loop_handler_depth::label_of_method_loop(args)
        } else {
            args
        };
        let body = crate::value::SeqBody::deferred(crate::value::SeqSource::HyperMapGrep(
            Box::new(crate::value::HyperStage {
                source: target.clone(),
                call: if method == "map" {
                    HyperCall::Map
                } else {
                    HyperCall::Grep
                },
                args,
                fatal: self.module.fatal_mode,
            }),
        ));
        let (batch, degree) = items.hyper_config().unwrap_or((None, None));
        body.set_hyper_config(batch, degree);
        Ok(if is_hyper {
            Value::hyper_seq_body(body)
        } else {
            Value::race_seq_body(body)
        })
    }

    /// The elements of a deferred `.map` / `.grep` of a hyper or race
    /// sequence. A small sequence runs its callbacks on the worker pool, so
    /// inter-item synchronization (a `Promise` await chain) works; a large
    /// one (1000 elements or more) takes the sequential list path, as the
    /// workers' batches would retain every expanded result until their join.
    // Cost: O(n), n = elements of the sequence (one callback call each).
    pub(crate) fn run_hyper_stage(
        &mut self,
        stage: &crate::value::HyperStage,
    ) -> Result<Vec<Value>, RuntimeError> {
        let saved = std::mem::replace(&mut self.module.fatal_mode, stage.fatal);
        let result = self.run_hyper_stage_inner(stage);
        self.module.fatal_mode = saved;
        result
    }

    // Cost: as `run_hyper_stage`.
    fn run_hyper_stage_inner(
        &mut self,
        stage: &crate::value::HyperStage,
    ) -> Result<Vec<Value>, RuntimeError> {
        let is_map = stage.call == HyperCall::Map;
        if stage.call == HyperCall::Batch {
            let Some(body) = stage.source.seq_body_of() else {
                return Ok(crate::runtime::utils::value_to_list(&stage.source));
            };
            self.pull_seq_body(&body)?;
            return Ok(body.to_vec());
        }
        let Some((items, is_hyper)) = hyper_seq_body(&stage.source) else {
            // `@a.grep(&f, :k)`.
            self.reify_map_grep_seq(&stage.source)?;
            let found = self.grep_now(stage.source.clone(), &stage.args)?;
            return Ok(crate::runtime::utils::value_to_list(&found));
        };
        self.reify_map_grep_seq(&stage.source)?;
        let args = stage.args.clone();
        // `:k`, `:kv`, `:p` need the index within the whole sequence, which a
        // batch does not know.
        let adverbs = !is_map && args.len() > 1;
        if let Some(source) = items.hyper_source()
            && matches!(source.view(), ValueView::Array(_, kind) if kind.is_real_array())
            && (items.len() >= 1000 || adverbs)
        {
            if !crate::runtime::utils::is_shaped_array(&source) {
                // The list path writes an Array's elements itself.
                return self.hyper_list_map_grep(source, is_map, args);
            }
            if let Some((lent, loans)) = super::element_loans::ElementLoans::lend(&source) {
                let list = Value::array_with_kind(
                    Value::array_arc(lent),
                    crate::value::ArrayKind::List,
                );
                let result = self.hyper_list_map_grep(list, is_map, args);
                self.settle_element_loans(loans)?;
                return result;
            }
        }
        if items.len() < 1000 && !adverbs {
            let block = args.first().cloned().unwrap_or(Value::NIL);
            return self.hyper_source_map_grep(&items, block, is_map, is_hyper);
        }
        let list = hyper_seq_as_list(&stage.source).unwrap_or(Value::NIL);
        self.hyper_list_map_grep(list, is_map, args)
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

    /// The elements of `.map` / `.grep` of `list` on this thread.
    // Cost: O(n), n = elements of `list` (one callback call each).
    fn hyper_list_map_grep(
        &mut self,
        list: Value,
        is_map: bool,
        args: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        let result = if is_map {
            self.dispatch_map_method(list, args)?
        } else {
            self.dispatch_grep_method(list, args)
                .unwrap_or_else(|| Err(RuntimeError::new("grep declined")))?
        };
        // ADR-0058: the list's `.map`/`.grep` hands back a Seq whose callback
        // has not run; `value_to_list` reads it through pure code.
        self.reify_map_grep_seq(&result)?;
        let items = crate::runtime::utils::value_to_list(&result);
        // ... and so may each element, when the callback itself returned a
        // `.map`/`.grep` Seq: the elements are read through pure code.
        self.reify_map_grep_seq_args(&items)?;
        Ok(items)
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
    // Cost: O(n + a), n = elements of the receiver, a = named arguments;
    // O(a) for a `Seq` nothing has read.
    pub(crate) fn hyperize_with_config(
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let (batch, degree) = Self::hyper_adverbs(method, args)?;
        // A `Seq` nothing has read runs when the sequence is first read
        // (#24307), and the call spends it. A cached or partly read one stays
        // readable, and the sequence reads it as it is.
        if let ValueView::Seq(unread) = target.view()
            && (unread.is_map_grep_source() || unread.is_gather_source())
        {
            let source = crate::vm::vm_gather_seq::gather_stream_source(target)
                .or_else(|| unread.take_map_grep_as_seq().map(Value::seq_body))
                .unwrap_or_else(|| target.clone());
            let body = crate::value::SeqBody::deferred(crate::value::SeqSource::HyperMapGrep(
                Box::new(crate::value::HyperStage {
                    source,
                    call: HyperCall::Batch,
                    args: Vec::new(),
                    fatal: false,
                }),
            ));
            if !args.is_empty() {
                body.set_hyper_config(batch, degree);
            }
            return Ok(if method == "hyper" {
                Value::hyper_seq_body(body)
            } else {
                Value::race_seq_body(body)
            });
        }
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
