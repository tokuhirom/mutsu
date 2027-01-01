//! Native positional references for `nqp::atposref_i`, `_u`, `_n` and the
//! elements a loop aliases in a native array (including `StrPosRef`).
//!
//! An element of a plain array is a `Value` slot, and `atposref_*` on one
//! hands out that slot's shared cell (`array_slot_ref`). An element of native
//! storage -- a `Buf`, or a `CArray` whose `nqp::create` gave it a
//! [`BufData`](crate::value::BufData) node -- is a few bytes, with no cell to
//! share. MoarVM answers with a native reference container (its
//! `IntPosRef`, `UIntPosRef`, `NumPosRef` types), whose read decodes the
//! element and whose write encodes into it. Upstream `NativeCall::Types`'
//! typed `CArray` roles return exactly that from `AT-POS ... is raw`, so a
//! write through `my $r := $a[1]` lands in the array.
//!
//! mutsu's container with code on read and write is `Proxy`, so the
//! reference is a `Proxy` subclass named after MoarVM's type, whose FETCH
//! and STORE are the two routines below and whose attributes are the
//! storage holder and the index. Both read the live storage on every access:
//! nothing is copied, so the reference never goes stale.

use super::*;
use crate::symbol::Symbol;

/// The routine every native positional reference FETCHes through.
const FETCH: &str = "__mutsu_native_posref_fetch";
/// The routine every native positional reference STOREs through.
const STORE: &str = "__mutsu_native_posref_store";

/// How a native reference reads and writes its element.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum NativeRefKind {
    Int,
    UInt,
    Num,
    Str,
}

impl NativeRefKind {
    // Cost: O(1).
    pub(crate) fn of_element(ty: &str) -> Option<Self> {
        if !crate::native_types::is_native_array_element_type(ty) {
            return None;
        }
        Some(match crate::native_types::native_family(ty)? {
            "int" => Self::Int,
            "uint" => Self::UInt,
            "num" => Self::Num,
            "str" => Self::Str,
            _ => return None,
        })
    }

    /// The kind `nqp::atposref_{i,u,n}` asks for.
    // Cost: O(1).
    pub(crate) fn of_op(op: &str) -> Self {
        match op {
            "atposref_u" => Self::UInt,
            "atposref_n" => Self::Num,
            _ => Self::Int,
        }
    }

    /// The kind of the elements a `Buf` class keeps.
    // Cost: O(|class|).
    pub(crate) fn of_buf_class(class: &str) -> Self {
        use crate::value::ElemKind;
        match crate::value::value_buf::elem_type(class).1 {
            ElemKind::Int => Self::Int,
            ElemKind::Uint => Self::UInt,
            ElemKind::Float => Self::Num,
        }
    }

    /// `Num` in the name of the reference, `NumPosRef`.
    // Cost: O(1).
    fn type_prefix(self) -> &'static str {
        match self {
            Self::Int => "Int",
            Self::UInt => "UInt",
            Self::Num => "Num",
            Self::Str => "Str",
        }
    }

    /// The error rakudo raises for storing `v` where this kind of native
    /// integer is wanted, `None` for a value that is one (or for a `num`).
    // Cost: O(1); O(d) for a BigInt, d = its digits.
    pub(crate) fn unbox_error(self, v: &Value) -> Option<RuntimeError> {
        let (what, of) = match self {
            Self::Int => ("integer", "a native int"),
            Self::UInt => ("unsigned integer", "an unsigned int"),
            Self::Num | Self::Str => return None,
        };
        if v.as_int().is_some() {
            return None;
        }
        // An allomorph (`<7>`) or an `Int` with a role mixed in.
        if let ValueView::Mixin(inner, _) = v.view()
            && super::buf_elements::is_int(inner)
        {
            return self.unbox_error(inner);
        }
        if let Some(error) = super::box_native::unbox_type_object_error(v, of) {
            return Some(error);
        }
        let payload = crate::value::numeric_payload::numeric_subclass_payload(v);
        let message = match payload.as_ref().unwrap_or(v).view() {
            ValueView::Int(_)
            | ValueView::Bool(_)
            | ValueView::Enum {
                value: crate::value::EnumValue::Int(_),
                ..
            } => return None,
            ValueView::BigInt(n) => {
                let fits = i64::try_from(&**n).is_ok()
                    || (self == Self::UInt && u64::try_from(&**n).is_ok());
                if fits {
                    return None;
                }
                if self == Self::UInt && n.sign() == num_bigint::Sign::Minus {
                    "Cannot unbox negative bigint into native unsigned integer".to_string()
                } else {
                    format!(
                        "Cannot unbox {} bit wide bigint into native integer. Did you mix int and Int or literals?",
                        n.bits()
                    )
                }
            }
            ValueView::Instance { class_name, .. }
                if crate::value::buf_class_names::is_buf_like_class(class_name.as_str()) =>
            {
                let int = if self == Self::Int { "a native int" } else { "an unsigned native int" };
                format!(
                    "This representation (VMArray) cannot unbox to {int} (for type {})",
                    crate::value::type_name::unbox_debug_name(v)
                )
            }
            _ => format!(
                "This type cannot unbox to a native {what}: P6opaque, {}",
                crate::value::type_name::unbox_debug_name(v)
            ),
        };
        Some(RuntimeError::new(message))
    }

    /// The kind the typed `CArray` role `role` of `NativeCall/Types.rakumod`
    /// reads its elements as (`IntTypedCArray[int32]` is `Int`). `None` for
    /// any other role, `TypedCArray` included.
    // Cost: O(|role|).
    pub(crate) fn of_typed_carray_role(role: &str) -> Option<Self> {
        let rest = role.strip_prefix("NativeCall::Types::CArray::")?;
        let (kind, rest) = if let Some(rest) = rest.strip_prefix("IntTypedCArray") {
            (Self::Int, rest)
        } else if let Some(rest) = rest.strip_prefix("UIntTypedCArray") {
            (Self::UInt, rest)
        } else {
            (Self::Num, rest.strip_prefix("NumTypedCArray")?)
        };
        // A lexical (`my`) role's name carries its `\0<id>` disambiguator,
        // a parameterization its `[...]`.
        matches!(rest.as_bytes().first(), None | Some(b'\0' | b'[')).then_some(kind)
    }

    /// MoarVM's name for this reference type, which `.VAR.^name` reports.
    // Cost: O(1).
    pub(crate) fn type_name(self) -> &'static str {
        match self {
            Self::Int => "IntPosRef",
            Self::UInt => "UIntPosRef",
            Self::Num => "NumPosRef",
            Self::Str => "StrPosRef",
        }
    }

    /// The kind a reference type name stands for.
    // Cost: O(1).
    fn of_type_name(name: &str) -> Option<Self> {
        Some(match name {
            "IntPosRef" => Self::Int,
            "UIntPosRef" => Self::UInt,
            "NumPosRef" => Self::Num,
            "StrPosRef" => Self::Str,
            _ => return None,
        })
    }

    /// `v` as this kind's native value.
    // Cost: O(1) for a machine-word value; O(d), d = digits of a BigInt.
    pub(crate) fn native(self, v: &Value) -> Value {
        match self {
            Self::Int => Value::int(crate::runtime::to_int(v)),
            Self::UInt => super::nqp_ops_native::uint64_value(v),
            Self::Num => Value::num(v.to_f64()),
            Self::Str => v.clone(),
        }
    }

    /// This kind's zero, what an element past the end reads as.
    // Cost: O(1).
    fn zero(self) -> Value {
        match self {
            Self::Num => Value::num(0.0),
            Self::Str => Value::str_from(""),
            _ => Value::int(0),
        }
    }
}

/// Whether `name` is one of the two routines a native reference calls.
// Cost: O(1).
pub(crate) fn is_native_pos_ref_routine(name: &str) -> bool {
    name == FETCH || name == STORE
}

/// The symbols a native reference is made of, interned once per process: a
/// `CArray.list` made five `Symbol::intern` calls (a thread-local string-hash
/// round trip each) per element (#16215).
struct RefSymbols {
    empty: Symbol,
    fetch: Symbol,
    store: Symbol,
    target: Symbol,
    index: Symbol,
    type_names: [Symbol; 4],
}

fn ref_symbols() -> &'static RefSymbols {
    static SYMBOLS: std::sync::OnceLock<RefSymbols> = std::sync::OnceLock::new();
    SYMBOLS.get_or_init(|| RefSymbols {
        empty: crate::sym!(""),
        fetch: Symbol::intern(FETCH),
        store: Symbol::intern(STORE),
        target: crate::sym!("target"),
        index: crate::sym!("index"),
        type_names: [
            Symbol::intern(NativeRefKind::Int.type_name()),
            Symbol::intern(NativeRefKind::UInt.type_name()),
            Symbol::intern(NativeRefKind::Num.type_name()),
            Symbol::intern(NativeRefKind::Str.type_name()),
        ],
    })
}

/// A loop holds a native element by index even when shift or splice moves
/// values. A boxed element keeps its own cell. The caller holds the array's
/// structure guard through this lookup.
// Cost: O(1).
pub(crate) fn loop_slot_ref(arr: &Value, idx: usize) -> Option<Value> {
    if let ValueView::Array(data, _) = arr.view()
        && let Some(kind) = data.value_type.as_deref().and_then(NativeRefKind::of_element)
    {
        return Some(native_pos_ref(arr.clone(), idx as i64, kind));
    }
    arr.array_slot_ref(idx, true)
}

/// A reference to element `idx` of `holder`'s native storage.
// Cost: O(1).
pub(crate) fn native_pos_ref(holder: Value, idx: i64, kind: NativeRefKind) -> Value {
    let syms = ref_symbols();
    let mut attrs = crate::value::AttrMap::new();
    attrs.insert(syms.target, holder);
    attrs.insert(syms.index, Value::int(idx));
    let type_name = syms.type_names[kind as usize];
    Value::proxy_parts(
        Value::routine_parts(syms.empty, syms.fetch, false),
        Value::routine_parts(syms.empty, syms.store, false),
        Some((type_name, crate::value::proxy_subclass_attrs(type_name, attrs))),
        false,
    )
}

/// Whether `v` is a native positional reference.
// Cost: O(1).
pub(crate) fn is_native_pos_ref(v: &Value) -> bool {
    v.is_proxy_value()
        && matches!(
            v.view(),
            ValueView::Proxy { subclass: Some((name, _)), .. }
                if NativeRefKind::of_type_name(name.as_str()).is_some()
        )
}

/// The element value `v` currently addresses when `v` is one of these
/// references, `None` for any other value. For a caller that has no interpreter
/// to run the Proxy's FETCH with (`Blob.new($carray[^4])`).
// Cost: O(1).
pub(crate) fn fetch_native_pos_ref(v: &Value) -> Option<Value> {
    if is_native_pos_ref(v) {
        fetch(std::slice::from_ref(v)).ok()
    } else {
        None
    }
}

/// The refusal of `value` as an element of a `Buf` of class `class`, whose
/// elements are native integers; `None` for a value that is one, and for a
/// class that is no `Buf` (a `CArray` converts what it is given).
// Cost: O(|class|); O(d) more for a BigInt, d = its digits.
pub(crate) fn buf_element_refusal(class: &str, value: &Value) -> Option<RuntimeError> {
    if !crate::value::buf_class_names::is_buf_like_class(class) {
        return None;
    }
    let held;
    let value = if value.is_container_ref() {
        held = value.deref_container();
        &held
    } else {
        value
    };
    NativeRefKind::of_buf_class(class).unbox_error(value.descalarize())
}

/// The cell of the array element that `v` refers to, promoted in place, for an
/// operation that needs a lock on the element: the reads and stores of the
/// reference go through it from then on. `None` for any other value, for the
/// storage of a buffer, and past the end.
// Cost: O(1).
pub(crate) fn element_cell(v: &Value) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
    if !is_native_pos_ref(v) {
        return None;
    }
    let (target, idx, _) = parts(v).ok()?;
    let idx = usize::try_from(idx).ok()?;
    let _guard = crate::value::container_lock::ContainerStructGuard::acquire_for(None, &target);
    let (data, _) = target.as_array()?;
    if idx >= data.len() || data.native_storage_node().is_some() {
        return None;
    }
    match target.array_slot_ref(idx, true)?.view() {
        ValueView::ContainerRef(cell) => Some(cell.clone()),
        _ => None,
    }
}

/// The refusal of the atomic operation `what` (`"an atomic load"`) on the
/// native reference `v`: only an element of an `int` array has them. `None`
/// for such an element and for any other value.
// Cost: O(1).
pub(crate) fn atomic_refusal(v: &Value, what: &str) -> Option<RuntimeError> {
    let (target, _, kind) = parts(v).ok()?;
    if kind != NativeRefKind::Int {
        return Some(RuntimeError::new(format!(
            "A {}PosRef container does not know how to do {what}",
            kind.type_prefix()
        )));
    }
    let (data, _) = target.as_array()?;
    let ty = data.value_type.as_deref()?;
    super::builtins_atomic_target::is_narrow_declared_type(ty)
        .then(|| super::builtins_atomic_target::narrow_atomic_refusal("@"))
}

/// Whether `v` refers to an element of an `int` array.
// Cost: O(1).
pub(crate) fn is_int_ref(v: &Value) -> bool {
    parts(v).is_ok_and(|(_, _, kind)| kind == NativeRefKind::Int)
}

/// The storage holder, index and kind a native reference addresses.
// Cost: O(1).
fn parts(proxy: &Value) -> Result<(Value, i64, NativeRefKind), RuntimeError> {
    if let ValueView::Proxy {
        subclass: Some((name, attrs)),
        ..
    } = proxy.view()
        && let Some(kind) = NativeRefKind::of_type_name(name.as_str())
    {
        let attrs = attrs.as_map();
        if let (Some(target), Some(index)) = (attrs.get("target"), attrs.get("index")) {
            return Ok((target.clone(), crate::runtime::to_int(index), kind));
        }
    }
    Err(RuntimeError::new(
        "a native positional reference was invoked without its element",
    ))
}

/// FETCH: the element's current value, read from the storage.
// Cost: O(1) (one element decoded at the storage's own width).
fn fetch(args: &[Value]) -> Result<Value, RuntimeError> {
    let (target, idx, kind) = parts(args.first().unwrap_or(&Value::NIL))?;
    let _guard = target.is_array_view_value().then(|| crate::value::container_lock::ContainerStructGuard::acquire_for(None, &target));
    Ok(crate::runtime::nqp_backing::elem_at(&target, idx)?
        .map_or_else(|| kind.zero(), |v| kind.native(&v.into_deref())))
}

/// References to the elements a native array has now; `None` for any other value.
// Cost: O(e), e = elements.
pub(crate) fn element_refs(array: &Value) -> Option<Vec<Value>> {
    let (data, _) = array.as_array()?;
    let kind = NativeRefKind::of_element(data.value_type.as_deref()?)?;
    let len = {
        let _guard = crate::value::container_lock::ContainerStructGuard::acquire_for(None, array);
        data.len()
    };
    Some((0..len).map(|idx| native_pos_ref(array.clone(), idx as i64, kind)).collect())
}

/// Store `values` into the first elements of the native array `target`, one by
/// one and as many as it has now, under one stripe: what other threads added
/// stays. `None` for any other value.
// Cost: O(v), v = values.
pub(crate) fn store_elements(target: &Value, values: &[Value]) -> Option<Result<(), RuntimeError>> {
    let (data, _) = target.as_array()?;
    let ty = data.value_type.clone()?;
    let kind = NativeRefKind::of_element(&ty)?;
    let store_all = || {
        let encoded = values
            .iter()
            .map(|value| super::native_elements::plain_native_element(&ty, value.deref_container()))
            .collect::<Result<Vec<_>, _>>()?;
        let _guard = crate::value::container_lock::ContainerStructGuard::acquire_for(None, target);
        for (idx, value) in (0..).zip(encoded).take(data.len()) {
            crate::runtime::nqp_backing::bind_elem("bindpos", target, idx, value, kind.zero())?;
        }
        Ok(())
    };
    Some(store_all())
}

/// STORE: encode the value into the element (growing the storage when the
/// index is past the end, as `nqp::bindpos_*` does). Answers the value stored.
// Cost: O(1) amortized; O(i - e) when growing, i = index, e = elements.
fn store(args: &[Value]) -> Result<Value, RuntimeError> {
    let (target, idx, kind) = parts(args.first().unwrap_or(&Value::NIL))?;
    let val = args.get(1).cloned().unwrap_or(Value::NIL).deref_container();
    let _guard = target.is_array_view_value().then(|| crate::value::container_lock::ContainerStructGuard::acquire_for(None, &target));
    if let Some((data, _)) = target.as_array()
        && let Some(ty) = data.value_type.as_deref()
        && NativeRefKind::of_element(ty).is_some()
    {
        let val = super::native_elements::plain_native_element(ty, val)?;
        // An explicit binding may already have promoted this slot. Keep
        // that binding live when writing through the positional reference.
        if let Some(slot) = data.get(idx as usize)
            && let ValueView::ContainerRef(cell) = slot.view()
        {
            Value::store_through_cell(&cell, &val);
            return Ok(val);
        }
        return crate::runtime::nqp_backing::bind_elem("bindpos", &target, idx, val, kind.zero());
    }
    // A `Buf` element takes an integer only; a `CArray` one converts.
    if crate::value::value_buf::buf_target(&target).is_some()
        && let Some(error) = kind.unbox_error(&val)
    {
        return Err(error);
    }
    let val = kind.native(&val);
    crate::runtime::nqp_backing::bind_elem("bindpos", &target, idx, val, kind.zero())
}

impl Interpreter {
    /// Dispatch one of the two routines a native reference calls; `None` for
    /// any other name.
    // Cost: O(1) per element access (see `fetch` / `store`).
    pub(crate) fn try_native_pos_ref_routine(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        match name {
            FETCH => Some(fetch(args)),
            STORE => Some(store(args)),
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reference_writes_and_reads_the_storage() {
        let buf = crate::value::value_buf::make_buf(
            crate::sym!("Buf[int32]"),
            vec![Value::int(1), Value::int(2)],
        );
        let r = native_pos_ref(buf.clone(), 1, NativeRefKind::Int);
        assert_eq!(fetch(std::slice::from_ref(&r)).unwrap(), Value::int(2));
        store(&[r.clone(), Value::int(-9)]).unwrap();
        assert_eq!(fetch(&[r]).unwrap(), Value::int(-9));
        // Past the end reads as zero.
        let far = native_pos_ref(buf, 5, NativeRefKind::Num);
        assert_eq!(fetch(&[far]).unwrap(), Value::num(0.0));
    }
}
