//! What a call site's argument descriptor (the `arg_sources` constant the
//! compiler emits) says about its arguments, read without decoding it. Moved
//! below the VM for the core crate split (ADR-22524 D2): the VM's call paths
//! and the light-closure shape analysis share it.

use crate::opcode::CompiledCode;
use crate::value::{Value, ValueView};

/// What a call site's argument descriptor says about its arguments
/// ([`stack_arg_kinds`]).
#[derive(Clone, Copy, Default)]
pub struct CallArgKinds {
    /// A syntactically named argument (ADR-0021).
    pub named: bool,
    /// A `|EXPR` argument-list interpolation (ADR-0054).
    pub slip: bool,
}

/// Whether this call site contains a syntactically named argument, and
/// whether it contains a `|EXPR` one (the VM's `stack_args_have_slip`), in
/// one pass over the call site's descriptor (#12526).
///
/// ADR-0021 makes namedness a call-site property. `FALSE` is the compact
/// descriptor for a named argument without an rw source; an array whose
/// first element is `FALSE` carries the ordinary rw-source descriptor in
/// its second element. This is deliberately separate from the runtime
/// Pair flavour, which cannot distinguish `f(:x)` from a positional Pair
/// by the time the positional-light binder sees the value.
// Cost: O(a), a = the call's compiled arguments.
#[inline]
pub fn stack_arg_kinds(code: &CompiledCode, arg_sources_idx: Option<u32>) -> CallArgKinds {
    let mut kinds = CallArgKinds::default();
    let Some(idx) = arg_sources_idx else {
        return kinds;
    };
    let Some(items) = code.constants[idx as usize].as_array_data() else {
        return kinds;
    };
    for item in items.iter() {
        kinds.named |= arg_source_entry_is_named(item);
        kinds.slip |= arg_source_entry_is_slip(item);
    }
    kinds
}

/// Whether the entry marks a syntactically named argument.
// Cost: O(1).
#[inline]
pub fn arg_source_entry_is_named(item: &Value) -> bool {
    item.as_bool() == Some(false)
        || item
            .as_array_data()
            .and_then(|items| items.first())
            .is_some_and(|marker| marker.as_bool() == Some(false))
}

/// Whether the entry marks a `|EXPR` argument: `TRUE`, or `[TRUE, source]`
/// when it slips a variable.
// Cost: O(1).
#[inline]
pub fn arg_source_entry_is_slip(item: &Value) -> bool {
    item.as_bool() == Some(true)
        || item
            .as_array_data()
            .and_then(|items| items.first())
            .is_some_and(|marker| marker.as_bool() == Some(true))
}

/// The variable a slip entry names, `[TRUE, source]`.
// Cost: O(1).
pub fn arg_source_entry_slip_source(item: &Value) -> Option<&Value> {
    let items = item.as_array_data()?;
    (items.first()?.as_bool() == Some(true)).then(|| items.get(1))?
}

/// The native type of an argument the call site knows to be a native value,
/// `[TYPE, source]`.
// Cost: O(1), one intern.
pub fn arg_source_native_type(item: &Value) -> Option<crate::symbol::Symbol> {
    match item.as_array_data()?.first()?.view() {
        ValueView::Str(native) => Some(crate::symbol::Symbol::intern(native.as_str())),
        _ => None,
    }
}

/// The variable the entry's argument is, which an `is rw`/`is raw` parameter
/// can write: `f $y`, and `f :p($y)` alike. `None` for any other argument,
/// and for a slipped variable, which is read and never written through its
/// own container.
// Cost: O(|name|).
pub fn arg_source_variable(item: &Value) -> Option<String> {
    if arg_source_entry_is_slip(item) {
        return None;
    }
    // Entries are `Str(name)` or `Pair(name, Int(slot))`; a named argument
    // wraps its descriptor as `[FALSE, descriptor]`
    // (`add_arg_sources_constant`).
    let descriptor = match item.view() {
        ValueView::Array(parts, ..) if parts.len() == 2 => parts[1].clone(),
        _ => item.clone(),
    };
    let name = match descriptor.view() {
        ValueView::Str(s) => s.to_string(),
        ValueView::Pair(k, _) => k.to_string(),
        _ => return None,
    };
    // A named argument's source is encoded `key=var`.
    Some(match name.split_once('=') {
        Some((_, var)) => var.to_string(),
        None => name,
    })
}

/// Whether any argument of the call site names a source variable, which is
/// what `decode_arg_sources` would report as a `Some` -- answered from the
/// descriptor without decoding (allocating) the names.
// Cost: O(a), a = arguments of the call site.
pub fn arg_sources_name_any(code: &CompiledCode, arg_sources_idx: Option<u32>) -> bool {
    let Some(idx) = arg_sources_idx else {
        return false;
    };
    let ValueView::Array(items, ..) = code.constants[idx as usize].view() else {
        return false;
    };
    items.iter().any(arg_source_entry_names_source)
}

/// The VM's `decode_arg_source_entry(..).is_some()`, without the decode.
#[inline]
fn arg_source_entry_names_source(item: &Value) -> bool {
    match item.view() {
        ValueView::Str(_) | ValueView::Pair(..) => true,
        ValueView::Array(items, ..)
            if items.first().is_some_and(|marker| {
                matches!(marker.view(), ValueView::Bool(false) | ValueView::Str(_))
            }) =>
        {
            items.get(1).is_some_and(arg_source_entry_names_source)
        }
        _ => false,
    }
}
