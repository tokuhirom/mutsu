//! `:p`, `:kv`, `:k` and `:v` of a `[ ]` subscript on an object with its own
//! `AT-POS` (#24736): the object is asked for the elements the subscript names
//! and for no other, one `EXISTS-POS` and one `AT-POS` (`DELETE-POS` with
//! `:delete`) per index, as Rakudo does.

use super::*;

/// What a slice adverb answers per index.
#[derive(Clone, Copy)]
enum Row {
    Pair,
    KeyValue,
    Key,
    Value,
}

/// `:p`, `:!kv`, ... as the row it asks for and whether a missing element has
/// one too.
// Cost: O(1).
fn row_of_mode(mode: &str) -> Option<(Row, bool)> {
    Some(match mode {
        "p" => (Row::Pair, false),
        "not-p" | "p0" => (Row::Pair, true),
        "kv" => (Row::KeyValue, false),
        "not-kv" | "kv0" => (Row::KeyValue, true),
        "k" => (Row::Key, false),
        "not-k" | "k0" => (Row::Key, true),
        "v" => (Row::Value, false),
        "not-v" | "v0" => (Row::Value, true),
        _ => return None,
    })
}

/// The arguments of `__mutsu_subscript_adverb` after the variable's name.
struct Extras {
    positional: bool,
    delete: bool,
    /// The condition of `:p($condition)`.
    condition: Option<bool>,
}

// Cost: O(a), a = arguments.
fn extras_of(args: &[Value]) -> Extras {
    let mut extras = Extras {
        positional: false,
        delete: false,
        condition: None,
    };
    let mut rest = args.iter().skip(4);
    while let Some(extra) = rest.next() {
        match extra.view() {
            ValueView::Pair(key, value) if key == "delete" => extras.delete = value.truthy(),
            ValueView::ValuePair(key, value) if key.to_string_value() == "delete" => {
                extras.delete = value.truthy();
            }
            ValueView::Str(text) if text.as_ref() == "__adverb_cond__" => {
                extras.condition = rest.next().map(Value::truthy);
            }
            ValueView::Str(text) if text.as_ref() == crate::ast::SUBSCRIPT_POSITIONAL_MARKER => {
                extras.positional = true;
            }
            _ => {}
        }
    }
    extras
}

/// Whether the adverb `args` ask for also answers for a missing element.
// Cost: O(a), a = arguments.
pub(super) fn answers_missing(args: &[Value]) -> bool {
    match extras_of(args).condition {
        Some(condition) => !condition,
        None => args
            .get(2)
            .and_then(|mode| row_of_mode(&mode.to_string_value()))
            .is_some_and(|(_, missing)| missing),
    }
}

/// Whether the adverb `args` ask for needs the values of the elements: all but
/// `:k` do.
// Cost: O(1).
pub(super) fn answers_values(args: &[Value]) -> bool {
    args.get(2)
        .and_then(|mode| row_of_mode(&mode.to_string_value()))
        .is_none_or(|(row, _)| !matches!(row, Row::Key))
}

impl Interpreter {
    /// The answer of the subscript adverb `args` ask for, when their target is
    /// an object with its own `AT-POS` and the subscript a `[ ]` with no list
    /// inside its list. `None` for any other call.
    // Cost: O(1) to decline (memoized class probes); O(n) method calls, n =
    // indices.
    pub(super) fn object_positional_adverb(
        &mut self,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let object = args[0].deref_container().descalarize().clone();
        if !matches!(object.view(), ValueView::Instance { .. } | ValueView::Mixin(..)) {
            return None;
        }
        let extras = extras_of(args);
        let (row, missing) = row_of_mode(&args[2].to_string_value())?;
        if !extras.positional
            || !(self.declares_element_accessor(&object, "AT-POS")
                || self.declares_element_accessor(&object, "EXISTS-POS"))
        {
            return None;
        }
        let missing = extras.condition.map_or(missing, |condition| !condition);
        let index = args[1].deref_container();
        if let ValueView::Junction { kind, values } = index.view() {
            return Some(self.object_adverb_of_junction(args, kind, &values));
        }
        // A list in a `$` is one index: how many elements it has.
        let index = match index.view() {
            ValueView::Array(items, kind) if kind.is_itemized() => Value::int(items.len() as i64),
            _ => index,
        };
        let nested = |index: &Value| {
            matches!(
                index.view(),
                ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_) | ValueView::LazyList(_)
            ) || index.is_range()
        };
        let slice = match index.view() {
            ValueView::Array(items, kind) if !kind.is_itemized() => {
                if items.lazy_tail.is_some() || items.iter().any(nested) {
                    return None;
                }
                true
            }
            ValueView::Whatever => true,
            ValueView::Seq(_) | ValueView::LazyList(_) => return None,
            _ if index.is_range() => match index.view() {
                ValueView::Range(_, end) if end != i64::MAX => true,
                ValueView::RangeExcl(_, end) if end != i64::MAX => true,
                _ => return None,
            },
            _ => false,
        };
        Some(self.object_adverb_rows(&object, &index, slice, (row, missing), extras.delete))
    }

    /// The adverb asked of each index in a Junction.
    // Cost: O(n) times the cost of one, n = values of the Junction.
    fn object_adverb_of_junction(
        &mut self,
        args: &[Value],
        kind: crate::value::JunctionKind,
        values: &[Value],
    ) -> Result<Value, RuntimeError> {
        let mut answers = Vec::with_capacity(values.len());
        for value in values {
            let mut args = args.to_vec();
            args[1] = value.clone();
            answers.push(self.builtin_subscript_adverb(&args)?);
        }
        Ok(Value::junction(kind, answers))
    }

    // Cost: O(n) method calls, n = indices.
    fn object_adverb_rows(
        &mut self,
        object: &Value,
        index: &Value,
        slice: bool,
        (row, missing): (Row, bool),
        delete: bool,
    ) -> Result<Value, RuntimeError> {
        let indices = match index.view() {
            ValueView::Whatever => {
                // `0 .. $obj.end`, whichever `.end` the object answers.
                let end = self.call_method_with_values(object.clone(), "end", vec![])?;
                (0..=crate::runtime::to_int(&end)).map(Value::int).collect()
            }
            _ if slice => crate::runtime::utils::value_to_list(index),
            _ => vec![index.clone()],
        };
        let mut rows = Vec::with_capacity(indices.len());
        for written in indices {
            let written = if matches!(written.view(), ValueView::Sub(_)) {
                let elems = self.call_method_with_values(object.clone(), "elems", vec![])?;
                self.call_index_code(&written, crate::runtime::to_int(&elems))?
            } else {
                written.deref_container()
            };
            let at = if crate::vm::vm_positional_index_key::is_int_as_written(&written) {
                written.clone()
            } else {
                let at = crate::vm::vm_positional_index_key::positional_store_index(written.clone())?;
                crate::vm::vm_positional_index_key::positional_index_as_int(at)
            };
            let exists = missing
                || self
                    .call_method_with_values(object.clone(), "EXISTS-POS", vec![at.clone()])?
                    .truthy();
            if !exists {
                continue;
            }
            // One of a slice is reported as the index the object was handed.
            let written = if slice { at.clone() } else { written };
            let value = match (row, delete) {
                (Row::Key, false) => Value::NIL,
                (_, true) => {
                    self.call_method_with_values(object.clone(), "DELETE-POS", vec![at])?
                }
                // The element's container, where `AT-POS` hands one out.
                (_, false) => {
                    let read =
                        self.try_compiled_method_or_interpret(object.clone(), "AT-POS", vec![at])?;
                    if matches!(read.view(), ValueView::ContainerRef(_)) {
                        read
                    } else {
                        read.deref_container()
                    }
                }
            };
            match row {
                Row::Pair => rows.push(Value::value_pair(written, value)),
                Row::KeyValue => rows.extend([written, value]),
                Row::Key => rows.push(written),
                Row::Value => rows.push(value),
            }
        }
        if !slice && rows.len() == 1 {
            return Ok(rows.swap_remove(0));
        }
        Ok(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(rows)),
            crate::value::ArrayKind::List,
        ))
    }
}
