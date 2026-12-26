//! `Z`, `X` and the list routines (`zip`, `flat`, ...) over a `.map` / `.grep` nothing has read yet (#24307).
//!
//! Rakudo reads the operands as the rows are read, which a callback with an
//! effect shows: `(@a.map({ say $_; $_ }) Z 1..2).head(1)` prints one line.
//! Such an operand is pulled by the lazy row stage (`PipeAdaptor::Zip` /
//! `Cross`) an operand without an end uses. A callback nobody can see running
//! ([`Interpreter::map_grep_is_silent`]) stays with the bulk loops.

use super::vm_helpers_lazy_adaptor::{is_unbounded_operand, pull_operand_of};
use super::vm_zip_rows::zip_operand_list;
use super::*;
use crate::compiled_operator::MetaKind;
use crate::core_ext::LazyListLazyPipeCtorsExt;
use crate::value::{PipeAdaptor, PullOperand, RowCombine, SeqBody, SeqSource, SeqView};

/// The body of `value`, a `.map` / `.grep` Seq nothing has read.
// Cost: O(1).
fn unread_body(value: &Value) -> Option<std::sync::Arc<SeqBody>> {
    if !value.is_seq_value() {
        return None;
    }
    match value.view() {
        ValueView::Seq(body)
            if matches!(body.view(), SeqView::Seq)
                && body.has_map_grep_stream_source()
                && !body.is_hyper_stage() =>
        {
            Some(std::sync::Arc::clone(&body))
        }
        _ => None,
    }
}

impl Interpreter {
    /// The rows of `operands` as a Seq that reads its operands as it is read,
    /// when one of them is a `.map` / `.grep` whose callback can be seen
    /// running. `None` leaves the operands alone, for the usual paths.
    // Cost: O(n) for n operands none of which is an unread `.map` / `.grep`;
    // else O(b + e), b = bytecode of the callbacks, e = elements of the
    // finite operands, and O(n) pulls per row read later.
    pub(super) fn rows_over_unread(
        &mut self,
        meta: MetaKind,
        operands: &[Value],
        combine: &RowCombine,
    ) -> Result<Option<Value>, RuntimeError> {
        let streams = |this: &Self, value: &Value| {
            unread_body(value).is_some_and(|body| !this.map_grep_is_silent(&body))
        };
        if !operands.iter().any(|value| streams(self, value)) {
            return Ok(None);
        }
        let zip = matches!(meta, MetaKind::Zip);
        let cells = matches!(combine, RowCombine::List);
        let mut columns = Vec::with_capacity(operands.len());
        for operand in operands {
            if let Some(pipe) = unread_body(operand).and_then(|body| self.map_grep_stream(&body)) {
                columns.push(PullOperand::Source(pipe));
                continue;
            }
            let operand = crate::value::container_read::read_operand(operand.clone());
            let operand = Self::lazy_array_view(&operand).unwrap_or(operand);
            let operand = self.iterated_operand(operand, true, false)?;
            self.reify_map_grep_seq(&operand)?;
            columns.push(if is_unbounded_operand(&operand) {
                pull_operand_of(&operand)
            } else {
                let items = if !zip {
                    self.cross_items(&operand, cells)?
                } else {
                    cells
                        .then(|| Self::zip_column_element_cells(&operand))
                        .flatten()
                        .unwrap_or_else(|| zip_operand_list(&operand))
                };
                PullOperand::Source(Value::array(items))
            });
        }
        let combine = combine.clone();
        let adaptor = if zip {
            PipeAdaptor::Zip {
                operands: columns,
                combine,
            }
        } else {
            PipeAdaptor::Cross {
                pos: vec![0; columns.len()],
                operands: columns,
                combine,
                started: false,
            }
        };
        let rows = LazyList::new_adaptor_pipe(Value::NIL, Value::NIL, adaptor);
        Ok(Some(read_once(Value::lazy_list(crate::gc::Gc::new(rows)))))
    }

    /// The core routine `name` over `args`, one of which is a `.map` /
    /// `.grep` whose callback can be seen running, as a Seq that reads it as
    /// it is read itself. `None` for any other routine or argument list.
    // Cost: O(a + b), a = arguments, b = bytecode of the callbacks, then as
    // `rows_over_unread` for `zip` and `cross`; O(1) for any other routine.
    pub(super) fn routine_over_unread(
        &mut self,
        name: Symbol,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let name = name.as_str();
        if !matches!(
            name,
            "zip" | "cross" | "roundrobin" | "flat" | "unique" | "squish" | "repeated"
        ) {
            return Ok(None);
        }
        let (named, listed): (Vec<Value>, Vec<Value>) =
            args.iter().cloned().partition(Value::is_any_pair_value);
        if !listed
            .iter()
            .any(|arg| unread_body(arg).is_some_and(|body| !self.map_grep_is_silent(&body)))
        {
            return Ok(None);
        }
        match name {
            "zip" | "cross" if listed.len() > 1 => {
                let combine = match named.as_slice() {
                    [] => RowCombine::List,
                    [with] => match with.view() {
                        ValueView::Pair(key, func) if key == "with" => {
                            RowCombine::With { func: func.clone() }
                        }
                        _ => return Ok(None),
                    },
                    _ => return Ok(None),
                };
                let meta = if name == "zip" {
                    MetaKind::Zip
                } else {
                    MetaKind::Cross
                };
                self.rows_over_unread(meta, &listed, &combine)
            }
            // One argument alone is the list of the columns.
            "roundrobin" if listed.len() > 1 => {
                let mut args = self.streamed_args(&listed)?;
                args.extend(named);
                self.builtin_roundrobin(&args).map(read_once).map(Some)
            }
            "flat" if named.is_empty() => {
                let args = self.streamed_args(&listed)?;
                self.flat_around_streams(&args)
            }
            // The method form, over the pipe.
            "unique" | "squish" | "repeated" if listed.len() == 1 => {
                let args = self.streamed_args(&listed)?;
                Ok(self.lazy_stream(&args[0], name, &named))
            }
            _ => Ok(None),
        }
    }

    /// Before the row or `flat` stage `list` is read to its end: run a
    /// `.map` / `.grep` it reads in one bulk loop, as far as the stage reads
    /// it, where the order of the calls stays the same. The stage then steps
    /// over the elements the Seq keeps.
    // Cost: O(p) for p operands, plus the callback calls the stage would make.
    pub(super) fn run_operands_ahead(&mut self, list: &LazyList) -> Result<(), RuntimeError> {
        let (sources, rows) = {
            let Some(spec) = &list.lazy_pipe else {
                return Ok(());
            };
            let spec = spec
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            match spec.adaptor.as_deref() {
                // The parts are read one after another.
                Some(PipeAdaptor::Concat { parts, .. }) => (parts.clone(), None),
                Some(PipeAdaptor::Zip { operands, combine }) => {
                    let Some(sources) = sources_of(operands, combine) else {
                        return Ok(());
                    };
                    (sources, Some(true))
                }
                Some(PipeAdaptor::Cross {
                    operands, combine, ..
                }) => {
                    let Some(sources) = sources_of(operands, combine) else {
                        return Ok(());
                    };
                    (sources, Some(false))
                }
                _ => return Ok(()),
            }
        };
        let Some(zip) = rows else {
            for body in sources.iter().filter_map(kept_body) {
                self.pull_seq_body(&body)?;
            }
            return Ok(());
        };
        // Two callbacks take turns, and so does one with a gather.
        let mut streams = sources
            .iter()
            .filter(|source| !matches!(source.view(), ValueView::Array(..)));
        let (Some(stream), None) = (streams.next(), streams.next()) else {
            return Ok(());
        };
        let Some(body) = kept_body(stream) else {
            return Ok(());
        };
        let shortest = sources
            .iter()
            .filter_map(|source| match source.view() {
                ValueView::Array(items, _) => Some(items.len()),
                _ => None,
            })
            .min();
        match shortest {
            // The round that ends the zip reads every column too.
            Some(rows) if zip => self.reify_seq_body_prefix(&body, rows + 1),
            Some(0) | None => Ok(()),
            Some(_) => self.pull_seq_body(&body),
        }
    }

    /// `args` with every unread `.map` / `.grep` as a pipe that runs it an
    /// element at a time, or run to its end when nobody can see it running.
    // Cost: O(a + b), a = arguments, b = bytecode of the callbacks, plus the
    // callbacks that are run.
    fn streamed_args(&mut self, args: &[Value]) -> Result<Vec<Value>, RuntimeError> {
        args.iter()
            .map(|arg| {
                if let Some(pipe) = unread_body(arg).and_then(|body| self.map_grep_stream(&body)) {
                    return Ok(pipe);
                }
                self.reify_map_grep_seq(arg)?;
                Ok(arg.clone())
            })
            .collect()
    }
}

/// The stage `stage` as the single-use Seq a list routine returns; a stage
/// without an end stays the lazy list it is.
// Cost: O(n), n = the operands of the stage.
fn read_once(stage: Value) -> Value {
    let ValueView::LazyList(list) = stage.view() else {
        return stage;
    };
    if list.is_genuinely_lazy() {
        return stage;
    }
    if let Some(spec) = &list.lazy_pipe {
        spec.lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .over_map_grep = true;
    }
    Value::seq_deferred(SeqSource::Gather(stage.clone()))
}

/// The operands of a row stage that combines its rows by an operator or into
/// lists: a `:with` callable runs between the reads of the operands.
// Cost: O(n), n = operands.
fn sources_of(operands: &[PullOperand], combine: &RowCombine) -> Option<Vec<Value>> {
    if matches!(combine, RowCombine::With { .. }) {
        return None;
    }
    operands
        .iter()
        .map(|operand| match operand {
            PullOperand::Source(source) => Some(source.clone()),
            _ => None,
        })
        .collect()
}

/// The body of the `.map` / `.grep` that `source`, a pipe of single-source
/// stages, reads, when it keeps its elements and none was read.
// Cost: O(p), p = pipe stages, one lock read each.
fn kept_body(source: &Value) -> Option<std::sync::Arc<SeqBody>> {
    let mut source = source.clone();
    loop {
        let below = match source.view() {
            ValueView::LazyList(list) => {
                let spec = list
                    .lazy_pipe
                    .as_ref()?
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                if spec.adaptor.is_some() || spec.index_transform.is_none() || spec.source_idx != 0
                {
                    return None;
                }
                spec.source.clone()
            }
            ValueView::Seq(body) => {
                if body.is_cached_map_grep_source() && body.is_empty() {
                    return Some(std::sync::Arc::clone(&body));
                }
                body.gather_source()?
            }
            _ => return None,
        };
        source = below;
    }
}
