//! The elements a `Buf` or `Blob` is given: which arguments are lists of them,
//! and the refusal of a value that is no `Int` (#23277).
//!
//! Rakudo's `Blob.new`, `Buf.push` and the methods beside them take native
//! integers. An argument is an element, or the one list of elements; a value
//! that is no `Int` is an `X::TypeCheck` naming the operation and, in a list,
//! the position. Nothing is converted: `buf8.new(1.5)` and `buf8.new("7")` die.

use super::*;
use crate::runtime::native_pos_ref::NativeRefKind;
use crate::symbol::Symbol;
use crate::value::ElemKind;
use crate::value::value_buf::{buf_elem_type_name, buf_elems_or_empty, elem_type};

/// An operation that stores elements, as its type-check message names it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum BufFill {
    New,
    Push,
    Append,
    Unshift,
    Prepend,
    Splice,
    Allocate,
}

impl BufFill {
    /// The operation storing one value, then the one storing an element of a
    /// list.
    // Cost: O(1).
    fn names(self) -> (&'static str, &'static str) {
        match self {
            Self::New => ("initializing", "initializing"),
            Self::Push => ("push", "pushing"),
            Self::Append => ("append", "appending"),
            Self::Unshift => ("unshift", "unshifting"),
            Self::Prepend => ("prepend", "prepending"),
            Self::Splice => ("splice", "splicing"),
            Self::Allocate => ("allocate", "initializing"),
        }
    }

    /// Whether the elements are stored last to first.
    // Cost: O(1).
    fn stores_backwards(self) -> bool {
        matches!(self, Self::Unshift | Self::Prepend)
    }
}

/// Elements refused part way: the error, and the elements the operation had
/// stored by then (rakudo leaves them in the buffer).
pub(crate) struct Refused {
    pub(crate) error: RuntimeError,
    pub(crate) stored: Vec<Value>,
}

impl From<RuntimeError> for Refused {
    // Cost: O(1).
    fn from(error: RuntimeError) -> Self {
        Self {
            error,
            stored: Vec::new(),
        }
    }
}

/// `v` out of the containers it is held in.
// Cost: O(1).
fn bare(v: &Value) -> Value {
    v.deref_container().descalarize().clone()
}

/// Whether `v` is a list of values rather than one value.
// Cost: O(1).
fn is_list(v: &Value) -> bool {
    matches!(
        v.view(),
        ValueView::Array(..)
            | ValueView::Seq(_)
            | ValueView::HyperSeq(_)
            | ValueView::RaceSeq(_)
            | ValueView::Slip(_)
            | ValueView::LazyList(_)
            | ValueView::Hash(_)
    ) || v.is_range()
}

/// Whether the list `v` has no end.
// Cost: O(1).
fn is_endless(v: &Value) -> bool {
    let infinite = |end: i64| end == i64::MAX;
    match v.view() {
        ValueView::LazyList(list) => list.is_lazy_now(),
        ValueView::Array(_, kind) => kind.is_lazy(),
        ValueView::Range(_, end)
        | ValueView::RangeExcl(_, end)
        | ValueView::RangeExclStart(_, end)
        | ValueView::RangeExclBoth(_, end) => infinite(end),
        ValueView::GenericRange { end, .. } => match end.as_ref().view() {
            ValueView::Whatever | ValueView::HyperWhatever => true,
            ValueView::Num(n) => n == f64::INFINITY,
            _ => false,
        },
        _ => false,
    }
}

/// Whether `v` is a type object (`Nil` included).
// Cost: O(1).
pub(crate) fn is_type_object(v: &Value) -> bool {
    v.is_nil() || matches!(v.view(), ValueView::Package(_))
}

/// Whether `v` is an `Int` or a subtype of it (`Bool`, `IntStr`, an integer
/// enum, a class that is an `Int`), the `Int` type object included.
// Cost: O(1).
pub(crate) fn is_int(v: &Value) -> bool {
    match v.view() {
        ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Bool(_) => true,
        ValueView::Enum { value, .. } => matches!(value, crate::value::EnumValue::Int(_)),
        ValueView::Package(name) => name.as_str() == "Int",
        ValueView::Mixin(inner, _) => is_int(inner),
        _ => crate::value::numeric_payload::numeric_subclass_payload(v)
            .is_some_and(|payload| matches!(payload.view(), ValueView::Int(_) | ValueView::BigInt(_))),
    }
}

/// The elements of a `Buf`, `Blob` or `CArray`, held in a Scalar or not, as an
/// Array; `None` for any other value.
// Cost: O(1) for another value; else O(e), e = elements.
pub(crate) fn native_elements_array(value: &Value) -> Option<Value> {
    value.with_deref(|held| match held.descalarize().view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if crate::runtime::utils::is_native_elems_class(class_name.as_str()) => {
            crate::value::value_buf::buf_elems_as_array(
                &attributes.as_map(),
                crate::value::ArrayKind::Array,
            )
        }
        _ => None,
    })
}

/// The elements of `v` when it is a buffer.
// Cost: O(e), e = elements.
fn buffer_elements(v: &Value) -> Option<Vec<Value>> {
    match v.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if crate::runtime::utils::is_buf_or_blob_class(class_name.as_str()) => {
            Some(buf_elems_or_empty(&attributes))
        }
        _ => None,
    }
}

impl Interpreter {
    /// The items of the list `v`, one level deep.
    // Cost: O(n) plus running a list not read yet, n = items.
    fn buf_list_items(&mut self, class: &str, fill: BufFill, v: &Value) -> Result<Vec<Value>, RuntimeError> {
        if is_endless(v) {
            let action = if fill == BufFill::New { "store" } else { fill.names().0 };
            let exception = crate::runtime::utils::cannot_lazy_exception(action, class);
            let mut error = RuntimeError::new(format!("Cannot {action} a lazy list onto a {class}"));
            error.exception = Some(Box::new(exception));
            return Err(error);
        }
        self.pull_argument_seq(v, true)?;
        // Iterating a multi-dimensional array yields its leaves, not its rows.
        if let Some(leaves) = crate::runtime::utils::shaped_array_iteration_leaves(v) {
            return Ok(leaves);
        }
        Ok(match v.view() {
            ValueView::LazyList(list) => self.force_lazy_list_vm(&list)?,
            ValueView::Array(items, _) => items.to_vec(),
ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
 items.to_vec()
}
            ValueView::Slip(items) => items.to_vec(),
            _ => crate::runtime::utils::value_to_list(v),
        })
    }

    /// The arguments of a slurpy `*@` flattened, as rakudo binds them.
    // Cost: O(n) plus running the lists not read yet, n = elements.
    fn buf_slurpy_items(&mut self, class: &str, fill: BufFill, args: &[Value]) -> Result<Vec<Value>, RuntimeError> {
        let mut items = Vec::with_capacity(args.len());
        for arg in args {
            if is_endless(arg) || arg.is_lazy_list_value() {
                items.extend(self.buf_list_items(class, fill, arg)?);
                continue;
            }
            self.pull_argument_seq(arg, true)?;
            self.pull_nested_slurpy_seqs(arg, false)?;
            crate::runtime::types::flatten_into_slurpy(std::slice::from_ref(arg), &mut items);
        }
        Ok(items)
    }

    /// The `X::TypeCheck` of `got` as an element of a buffer of class `class`.
    // Cost: as `type_check_got_repr`.
    fn buf_type_check_error(&mut self, class: &str, operation: &str, got: &Value) -> RuntimeError {
        let elem = buf_elem_type_name(class);
        let any;
        let got = if got.is_nil() {
            any = Value::package(crate::symbol::wk::any());
            &any
        } else {
            got
        };
        let operation = format!("{operation} to {class}");
        let message = format!(
            "Type check failed in {operation}; expected {elem} but got {} {}",
            crate::runtime::utils::got_type_name(got),
            self.type_check_got_repr(got)
        );
        let mut attrs = crate::value::ValueMap::default();
        attrs.insert("operation".to_string(), Value::str(operation));
        attrs.insert("got".to_string(), got.clone());
        attrs.insert("expected".to_string(), Value::package(Symbol::intern(&elem)));
        attrs.insert("message".to_string(), Value::str(message));
        RuntimeError::typed("X::TypeCheck", attrs)
    }

    /// `v` as an element of a buffer of class `class`; `operation` names what
    /// stores it.
    // Cost: O(1) for an `Int`; O(|class|) for any other value.
    fn buf_element(
        &mut self,
        class: &str,
        operation: impl FnOnce() -> String,
        v: &Value,
    ) -> Result<Value, RuntimeError> {
        if let ValueView::Int(_) = v.view() {
            return Ok(v.clone());
        }
        let mut v = bare(v);
        if v.is_proxy_value() {
            v = self.auto_fetch_proxy(&v)?;
        }
        if matches!(v.view(), ValueView::Int(_)) {
            return Ok(v);
        }
        // Rakudo has no buffer of floating point numbers; ours converts.
        if elem_type(class).1 == ElemKind::Float {
            return Ok(v);
        }
        if !is_int(&v) {
            return Err(self.buf_type_check_error(class, &operation(), &v));
        }
        let kind = NativeRefKind::of_buf_class(class);
        match kind.unbox_error(&v) {
            Some(error) => Err(error),
            None => Ok(kind.native(&v)),
        }
    }

    /// Every one of `items` as an element, in the order `fill` stores them.
    // Cost: O(n), n = items.
    fn buf_checked_items(&mut self, class: &str, fill: BufFill, mut items: Vec<Value>) -> Result<Vec<Value>, Refused> {
        let count = items.len();
        let each = fill.names().1;
        // `allocate` fills through a `Blob` of its own.
        let class_shown = if fill == BufFill::Allocate { "Blob" } else { class };
        for step in 0..count {
            let i = if fill.stores_backwards() { count - 1 - step } else { step };
            let item = std::mem::replace(&mut items[i], Value::NIL);
            match self.buf_element(class_shown, || format!("{each} element #{i}"), &item) {
                Ok(element) => items[i] = element,
                Err(error) => {
                    // The buffer had grown to its new length already, except at
                    // the front, where each element is a store of its own.
                    let stored = if fill.stores_backwards() {
                        items.split_off(i + 1)
                    } else {
                        items.truncate(i);
                        items.resize(count, Value::int(0));
                        items
                    };
                    return Err(Refused { error, stored });
                }
            }
        }
        Ok(items)
    }

    /// The elements `args` give a new buffer of class `class` (`Blob.new`).
    // Cost: O(n), n = elements.
    pub(crate) fn buf_new_elements(&mut self, class: &str, args: &[Value]) -> Result<Vec<Value>, RuntimeError> {
        // `Blob.new` has an implicit `*%_`: a call-site named is no element.
        let named = args.iter().any(Value::is_string_pair_value);
        let positional: Vec<Value>;
        let args = if named {
            positional = args.iter().filter(|a| !a.is_string_pair_value()).cloned().collect();
            &positional[..]
        } else {
            args
        };
        let items = match args {
            [only] => {
                let only = bare(only);
                if let Some(elements) = buffer_elements(&only) {
                    return Ok(elements);
                }
                if is_list(&only) {
                    self.buf_list_items(class, BufFill::New, &only)?
                } else if matches!(only.view(), ValueView::Instance { .. })
                    && (self.type_matches_value("Iterable", &only)
                        || self.type_matches_value("Positional", &only))
                {
                    let list = self.call_method_with_values(only, "Seq", vec![])?;
                    self.buf_list_items(class, BufFill::New, &list)?
                } else {
                    vec![only]
                }
            }
            _ => self.buf_slurpy_items(class, BufFill::New, args)?,
        };
        self.buf_checked_items(class, BufFill::New, items)
            .map_err(|refused| refused.error)
    }

    /// The elements `args` add to a buffer of class `class` through `push`,
    /// `append`, `unshift` or `prepend`.
    // Cost: O(n), n = elements added.
    pub(crate) fn buf_added_elements(
        &mut self,
        class: &str,
        fill: BufFill,
        args: &[Value],
    ) -> Result<Vec<Value>, Refused> {
        let takes_list = matches!(fill, BufFill::Append | BufFill::Prepend);
        if let [only] = args {
            let mut only = bare(only);
            if only.is_proxy_value() {
                only = self.auto_fetch_proxy(&only)?;
            }
            if let Some(elements) = buffer_elements(&only) {
                return Ok(elements);
            }
            if takes_list && is_list(&only) && !matches!(only.view(), ValueView::Hash(_)) {
                let items = self.buf_list_items(class, fill, &only)?;
                return self.buf_checked_items(class, fill, items);
            }
            if takes_list
                && matches!(only.view(), ValueView::Instance { .. })
                && self.type_matches_value("Positional", &only)
            {
                let list = self.call_method_with_values(only, "list", vec![])?;
                let items = self.buf_list_items(class, fill, &list)?;
                return self.buf_checked_items(class, fill, items);
            }
            // A type object is an element of the slurpy candidate's list.
            let undefined = is_type_object(&only);
            let operation = if undefined {
                format!("{} element #0", fill.names().1)
            } else {
                fill.names().0.to_string()
            };
            return Ok(vec![self.buf_element(class, || operation, &only)?]);
        }
        let items = if takes_list {
            self.buf_slurpy_items(class, fill, args)?
        } else {
            // `**@values`: only a `Slip` comes apart.
            let mut items = Vec::with_capacity(args.len());
            for arg in args {
                match arg.view() {
                    ValueView::Slip(slip) => items.extend(slip.to_vec()),
                    _ => items.push(arg.clone()),
                }
            }
            items
        };
        self.buf_checked_items(class, fill, items)
    }

    /// The elements `Buf.splice` puts in, from its third argument.
    // Cost: O(n), n = elements.
    pub(crate) fn buf_spliced_elements(&mut self, class: &str, arg: &Value) -> Result<Vec<Value>, RuntimeError> {
        let arg = bare(arg);
        if let Some(elements) = buffer_elements(&arg) {
            return Ok(elements);
        }
        if is_list(&arg) {
            let items = self.buf_list_items(class, BufFill::Splice, &arg)?;
            return self
                .buf_checked_items(class, BufFill::Splice, items)
                .map_err(|refused| refused.error);
        }
        Ok(vec![self.buf_element(class, || "splice".to_string(), &arg)?])
    }

    /// The pattern `Blob.allocate` repeats, from its second argument.
    // Cost: O(n), n = the pattern's elements.
    pub(crate) fn buf_fill_pattern(&mut self, class: &str, arg: &Value) -> Result<Vec<Value>, RuntimeError> {
        let arg = bare(arg);
        if let Some(elements) = buffer_elements(&arg) {
            return Ok(elements);
        }
        if is_list(&arg) {
            let items = self.buf_list_items(class, BufFill::Allocate, &arg)?;
            return self
                .buf_checked_items(class, BufFill::Allocate, items)
                .map_err(|refused| refused.error);
        }
        Ok(vec![self.buf_element(class, || "allocate".to_string(), &arg)?])
    }

    /// The elements of a buffer `target` as references, when `method` hands
    /// them to a callback that may see their container (`$buf.map({ $_++ })`).
    // Cost: O(m) for another method, m = its name; O(b) for a callback that
    // cannot see it, b = AST nodes of its body; O(n) otherwise, n = elements.
    pub(crate) fn buf_callback_elements(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Value> {
        if !matches!(method, "map" | "grep" | "first")
            || !args.first().is_some_and(may_see_item_container)
        {
            return None;
        }
        self.element_reference(target, &Value::WHATEVER, true)
    }
}

/// Whether the block `callback` may write to the item it is given or hand its
/// container on: it takes the item as `$_` and does more than read it, or
/// declares an `is rw` or `is raw` parameter.
// Cost: O(b + p), b = AST nodes of the body, p = parameters.
fn may_see_item_container(callback: &Value) -> bool {
    let ValueView::Sub(data) = callback.view() else {
        return false;
    };
    if crate::runtime::resolution_map_grep::implicit_topic_block(&data) {
        return !crate::runtime::resolution_map_grep::topic_slot_candidate(&data);
    }
    data.param_defs
        .iter()
        .any(|def| def.sigilless || def.traits.iter().any(|t| t == "rw" || t == "raw"))
}

/// The refusal of a store into the element `pos` of a `Blob`, or into a slice
/// of it (`None`).
// Cost: O(1).
pub(crate) fn blob_store_refusal(attributes: &crate::value::InstanceAttrs, pos: Option<i64>) -> RuntimeError {
    let Some(pos) = pos else {
        return RuntimeError::immutable_value();
    };
    match usize::try_from(pos)
        .ok()
        .and_then(|i| crate::value::value_buf::buf_elem_at(attributes, i))
    {
        Some(held) => RuntimeError::assignment_ro_value(held),
        None => blob_out_of_range(attributes, pos),
    }
}

/// The error of a position that no element of a buffer has.
// Cost: O(1).
pub(crate) fn blob_out_of_range(attributes: &crate::value::InstanceAttrs, pos: i64) -> RuntimeError {
    let last = crate::value::value_buf::buf_len_or_zero(attributes) as i64 - 1;
    RuntimeError::out_of_range("Index", Value::int(pos), &format!("0..{last}"))
}

/// Whether `value` is a `Buf` or `Blob`, whose elements have no container to
/// bind.
// Cost: O(1).
pub(crate) fn is_buffer_with_elements(value: &Value) -> bool {
    matches!(value.view(), ValueView::Instance { class_name, attributes, .. }
        if crate::runtime::utils::is_buf_or_blob_class(class_name.as_str())
            && crate::value::value_buf::has_buf_elems(&attributes))
}
