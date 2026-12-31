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
use crate::value::{
    IndexTransform, PipeAdaptor, PullOperand, RowCombine, SeqBody, SeqSource, SeqView,
};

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
    /// `value`, a gather nothing has run to its end or a `.map` / `.grep`
    /// nothing has read whose callback can be seen running, as a pipe that
    /// pulls it an element at a time. The Seq is consumed. `None` for every
    /// other body, which is left alone.
    // Cost: O(b), b = bytecode of the callback.
    pub(crate) fn unread_stream(&self, value: &Value, body: &SeqBody) -> Option<Value> {
        if body.is_gather_source() {
            let stream = self.gather_stream(value.clone());
            return stream.is_lazy_list_value().then_some(stream);
        }
        if !matches!(body.view(), SeqView::Seq | SeqView::ItemSeq) || body.is_hyper_stage() {
            return None;
        }
        self.map_grep_stream(body)
    }

    /// The first `n` elements of the unread `value` as a Seq that reads them
    /// when it is read, for `.head($n)`. `None` as for [`Self::unread_stream`].
    // Cost: O(b), b = bytecode of the callback.
    pub(super) fn unread_head(&self, value: &Value, body: &SeqBody, n: usize) -> Option<Value> {
        let source = self.unread_stream(value, body)?;
        let taken = LazyList::new_adaptor_pipe(source, Value::NIL, PipeAdaptor::Take { n });
        super::vm_map_grep_silent::note_source(&taken);
        Some(Value::seq_deferred(SeqSource::Gather(Value::lazy_list(
            crate::gc::Gc::new(taken),
        ))))
    }

    /// Whether the operators here read `value` as their result is read: a
    /// `.map` / `.grep` whose callback can be seen running, or an iterator of
    /// the program.
    // Cost: O(b), b = bytecode of the callback; O(1) for an object.
    pub(super) fn is_read_late(&mut self, value: &Value) -> bool {
        match unread_body(value) {
            Some(body) => !self.map_grep_is_silent(&body),
            None => self.pulls_an_iterator(value),
        }
    }

    /// The rows of `operands` as a Seq that reads its operands as it is read,
    /// when one of them is a `.map` / `.grep` whose callback can be seen
    /// running, or an iterator of the program. `None` leaves the operands alone, for the usual paths.
    // Cost: O(n) for n operands none of which is an unread `.map` / `.grep`;
    // else O(b + e), b = bytecode of the callbacks, e = elements of the
    // finite operands, and O(n) pulls per row read later.
    pub(super) fn rows_over_unread(
        &mut self,
        meta: MetaKind,
        operands: &[Value],
        combine: &RowCombine,
    ) -> Result<Option<Value>, RuntimeError> {
        if !operands.iter().any(|value| self.is_read_late(value)) {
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
            if let Some(pipe) = self.iterator_stream(operand)? {
                columns.push(PullOperand::Source(pipe));
                continue;
            }
            let operand = if cells {
                crate::value::container_read::read_sharing_operand(operand.clone())
            } else {
                crate::value::container_read::read_operand(operand.clone())
            };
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
        if !listed.iter().any(|arg| self.is_read_late(arg)) {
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
                self.flat_args_around_streams(&args)
            }
            // The method form, over the pipe.
            "unique" | "squish" | "repeated" if listed.len() == 1 => {
                let args = self.streamed_args(&listed)?;
                self.lazy_stream(&args[0], name, &named)
            }
            _ => Ok(None),
        }
    }

    /// Every element of the unread row or `flat` stage `list`: the `.map` /
    /// `.grep` it reads runs in one bulk loop, as far as the stage reads it,
    /// and the elements are combined here. `None` when that would change the
    /// order of the calls; the stage is then stepped (over the elements the
    /// Seq keeps, when only the flattening declines).
    // Cost: the callback calls the stage would make, plus O(e + r), e =
    // elements of the operands, r = rows (one operator call each).
    pub(super) fn whole_rows(
        &mut self,
        list: &LazyList,
    ) -> Option<Result<Vec<Value>, RuntimeError>> {
        let (operands, combine, zip) = {
            let spec = list
                .lazy_pipe
                .as_ref()?
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if spec.source_idx != 0 || spec.done {
                return None;
            }
            match spec.adaptor.as_deref()? {
                PipeAdaptor::Concat { parts, part: 0, .. } => {
                    let parts = parts.clone();
                    drop(spec);
                    return self.whole_parts(&parts).transpose();
                }
                PipeAdaptor::Zip { operands, combine } => {
                    (sources_of(operands, combine)?, combine.clone(), true)
                }
                PipeAdaptor::Cross {
                    operands,
                    combine,
                    started: false,
                    ..
                } => (sources_of(operands, combine)?, combine.clone(), false),
                _ => return None,
            }
        };
        // Two callbacks take turns, and so does one with a gather.
        let mut streams = operands
            .iter()
            .filter(|operand| !matches!(operand.view(), ValueView::Array(..)));
        let (Some(stream), None) = (streams.next(), streams.next()) else {
            return None;
        };
        let (body, false) = kept_body(stream)? else {
            return None;
        };
        let shortest = operands
            .iter()
            .filter_map(|operand| match operand.view() {
                ValueView::Array(items, _) => Some(items.len()),
                _ => None,
            })
            .min()?;
        // The round that ends a zip reads every column too.
        let read = match (zip, shortest) {
            (true, rows) => self.reify_seq_body_prefix(&body, rows + 1),
            (false, 0) => return None,
            (false, _) => self.pull_seq_body(&body),
        };
        if let Err(e) = read {
            return Some(Err(e));
        }
        let columns: Vec<Vec<Value>> = operands
            .iter()
            .map(|operand| match operand.view() {
                ValueView::Array(items, _) => items.to_vec(),
                _ => body.to_vec(),
            })
            .collect();
        Some(self.combine_columns(&columns, &combine, zip))
    }

    /// The rows of `columns`, zipped or as the cross product (the last column
    /// fastest), each combined by `combine`.
    // Cost: O(r * c), r = rows, c = columns, plus one operator call per row.
    fn combine_columns(
        &mut self,
        columns: &[Vec<Value>],
        combine: &RowCombine,
        zip: bool,
    ) -> Result<Vec<Value>, RuntimeError> {
        let rows = if zip {
            columns.iter().map(Vec::len).min().unwrap_or(0)
        } else {
            columns
                .iter()
                .fold(1usize, |rows, column| rows.saturating_mul(column.len()))
        };
        let mut out = Vec::new();
        for row in 0..rows {
            let mut cells = Vec::with_capacity(columns.len());
            if zip {
                cells.extend(columns.iter().map(|column| column[row].clone()));
            } else {
                let mut rest = row;
                for column in columns.iter().rev() {
                    cells.push(column[rest % column.len()].clone());
                    rest /= column.len();
                }
                cells.reverse();
            }
            out.push(self.combine_row(combine, cells)?);
        }
        Ok(out)
    }

    /// The elements of `parts`, read one part after another; `None` when a
    /// part is neither a list nor an unread `.map` / `.grep` of values whose
    /// flattening runs no code.
    // Cost: the callbacks' calls plus O(e), e = elements of the parts.
    fn whole_parts(&mut self, parts: &[Value]) -> Result<Option<Vec<Value>>, RuntimeError> {
        let bodies: Vec<_> = parts.iter().map(kept_body).collect();
        let listed = |part: &Value| match part.view() {
            ValueView::Array(..) => true,
            ValueView::Seq(body) => body.holds_eager_elements(),
            _ => false,
        };
        if !parts
            .iter()
            .zip(&bodies)
            .all(|(part, body)| body.is_some() || listed(part))
        {
            return Ok(None);
        }
        let mut plain = true;
        for (body, flat) in bodies.iter().flatten() {
            self.pull_seq_body(body)?;
            plain &= !*flat || body.iter().all(super::vm_map_grep_silent::flattens_plainly);
        }
        if !plain {
            return Ok(None);
        }
        let mut out = Vec::new();
        for (part, body) in parts.iter().zip(&bodies) {
            match (body, part.view()) {
                (Some((body, true)), _) => {
                    crate::builtins::flat_val(&Value::array(body.to_vec()), &mut out, true)
                }
                (Some((body, false)), _) => out.extend(body.iter().cloned()),
                (None, ValueView::Array(items, _)) => out.extend(items.iter().cloned()),
                (None, ValueView::Seq(items)) => out.extend(items.iter().cloned()),
                _ => return Ok(None),
            }
        }
        Ok(Some(out))
    }

    /// `args` with every unread `.map` / `.grep` as a pipe that runs it an
    /// element at a time, or run to its end when nobody can see it running.
    // Cost: O(a + b), a = arguments, b = bytecode of the callbacks, plus the
    // callbacks that are run.
    pub(super) fn streamed_args(&mut self, args: &[Value]) -> Result<Vec<Value>, RuntimeError> {
        args.iter()
            .map(|arg| {
                if let Some(pipe) = unread_body(arg).and_then(|body| self.map_grep_stream(&body)) {
                    return Ok(pipe);
                }
                if let Some(pipe) = self.iterator_stream(arg)? {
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
pub(super) fn read_once(stage: Value) -> Value {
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
/// stages, reads, when it keeps its elements and none was read, and whether a
/// stage flattens them. `None` when a stage does anything else.
// Cost: O(p), p = pipe stages, one lock read each.
fn kept_body(source: &Value) -> Option<(std::sync::Arc<SeqBody>, bool)> {
    let mut source = source.clone();
    let mut flat = false;
    loop {
        let below = match source.view() {
            ValueView::LazyList(list) => {
                let spec = list
                    .lazy_pipe
                    .as_ref()?
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                if spec.adaptor.is_some() || spec.source_idx != 0 {
                    return None;
                }
                match spec.index_transform? {
                    IndexTransform::Identity => {}
                    IndexTransform::Flat => flat = true,
                    _ => return None,
                }
                spec.source.clone()
            }
            ValueView::Seq(body) => {
                if body.is_cached_map_grep_source() && body.is_empty() {
                    return Some((std::sync::Arc::clone(&body), flat));
                }
                body.gather_source()?
            }
            _ => return None,
        };
        source = below;
    }
}
