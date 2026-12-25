use super::*;
use crate::symbol::Symbol;
use crate::value::value_buf::make_buf;


pub(crate) fn is_native_buf_constructible(cn: &str) -> bool {
    !matches!(cn, "utf8" | "utf16" | "utf32") && crate::runtime::utils::is_buf_or_blob_class(cn)
}

/// The class a `Buf`/`Blob` name constructs: the short sized names are the
/// parametric classes (`buf8` is `Buf[uint8]`).
// Cost: O(|class_name|).
pub(crate) fn canonical_buf_class(class_name: Symbol) -> Symbol {
    match class_name.as_str() {
        "buf8" => crate::sym!("Buf[uint8]"),
        "buf16" => crate::sym!("Buf[uint16]"),
        "buf32" => crate::sym!("Buf[uint32]"),
        "buf64" => crate::sym!("Buf[uint64]"),
        "blob8" => crate::sym!("Blob[uint8]"),
        "blob16" => crate::sym!("Blob[uint16]"),
        "blob32" => crate::sym!("Blob[uint32]"),
        "blob64" => crate::sym!("Blob[uint64]"),
        _ => class_name,
    }
}

impl Interpreter {
    /// `Blob.new` (`Buf`, `utf8` and the sized names included): the elements
    /// `args` give, encoded at the element type's width.
    // Cost: O(n), n = elements.
    pub(crate) fn build_native_buf_value(
        &mut self,
        class_name: Symbol,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let class = canonical_buf_class(class_name);
        let elements = self.buf_new_elements(class.as_str(), args)?;
        Ok(make_buf(class, elements))
    }
}

/// Build a `Uni` value from `.new` arguments as pure data: flatten each
/// argument into a sequence of codepoints and collect them as a string.
/// (Flattening now also covers `Range`s — `Uni.new(65..67)` -> "ABC" — which
/// the old interpreter arm missed, leaving it to stringify the whole Range;
/// the shared helper fixes that to match raku and the sibling `utf8` arm.)
pub(crate) fn build_native_uni_value(args: &[Value]) -> Result<Value, RuntimeError> {
    let mut flat_args: Vec<Value> = Vec::new();
    for a in args {
        match a.view() {
            ValueView::Array(items, ..) => flat_args.extend(items.iter().cloned()),
            ValueView::Seq(items) => {
                flat_args.extend(items.iter().cloned());
            }
            ValueView::Slip(items) => {
                flat_args.extend(items.iter().cloned());
            }
            ValueView::Range(start, end) => {
                flat_args.extend((start..=end).map(Value::int));
            }
            ValueView::RangeExcl(start, end) => {
                flat_args.extend((start..end).map(Value::int));
            }
            _ => flat_args.push(a.clone()),
        }
    }
    let mut text = String::new();
    for a in &flat_args {
        let cp = match a.view() {
            ValueView::Int(i) => i,
            ValueView::Num(f) => f as i64,
            ValueView::Bool(b) => i64::from(b),
            // An `IntStr` is its number.
            ValueView::Mixin(inner, _) if matches!(inner.view(), ValueView::Int(_)) => to_int(a),
            _ => {
                return Err(RuntimeError::new(format!(
                    "This type cannot unbox to a native integer: P6opaque, {}",
                    crate::value::types::what_type_name(a)
                )));
            }
        };
        text.push(crate::builtins::str_prim::codepoint::uni_char(cp)?);
    }
    Ok(Value::uni(String::new(), text))
}

/// Coerce one `Complex.new` positional argument to its `f64` component
/// (Int/Num/Rat directly, anything else via `to_float_value`). Mirrors the
/// interpreter's `Complex` constructor arm exactly.
fn complex_component(v: Option<&Value>) -> f64 {
    match v.map(Value::view) {
        Some(ValueView::Int(i)) => i as f64,
        Some(ValueView::Num(f)) => f,
        Some(ValueView::Rat(n, d)) if d != 0 => crate::value::rat_to_f64(n, d),
        Some(_) => to_float_value(v.unwrap()).unwrap_or(0.0),
        _ => 0.0,
    }
}

/// Build a `Complex` from `.new` arguments as pure data: `Complex.new(re,
/// im)` -> `re + im*i`, each component coerced via `complex_component`
/// (missing components default to `0`). Behaviour matches the interpreter
/// (`native_ctor::arguments` has refused any count but none or two).
pub(crate) fn build_native_complex_value(args: &[Value]) -> Value {
    Value::complex(
        complex_component(args.first()),
        complex_component(args.get(1)),
    )
}

/// Build an `Int` from `.new(value)` as pure data: `to_int`-coerce the
/// argument (default `0`). A type-object argument is an error, matching the
/// interpreter's basic-type `.new` arm.
pub(crate) fn build_native_int_value(
    interp: &mut crate::runtime::Interpreter,
    args: &[Value],
) -> Result<Value, RuntimeError> {
    // Int.new accepts at most one positional (`new()` / `new($value)`); named
    // args are ignored. Two or more positionals resolve to no candidate and
    // must throw X::Multi::NoMatch (roast .../multi-no-match.t) rather than
    // silently taking the first.
    let positional: Vec<&Value> = args.iter().filter(|a| !a.is_string_pair_value()).collect();
    if positional.len() > 1 {
        return Err(super::methods_signature_errors::builtin_method_no_match(
            &Value::package(crate::sym!("Int")),
            "new",
            args,
        ));
    }
    let Some(arg) = positional.first() else {
        return Ok(Value::int(0));
    };
    if let ValueView::Package(name) = arg.view() {
        return Err(RuntimeError::new(format!(
            "Cannot create an Int from a '{}' type object",
            name.resolve()
        )));
    }
    interp.int_new_argument(arg)
}

impl crate::runtime::Interpreter {
    /// The Int that `Int.new(value)` answers, or boxes into a subclass: it is
    /// `value.Int`, and a `Failure` of that (`"abc"`, `NaN`) is thrown.
    // Cost: O(1) for an Int; else as `value.Int`.
    pub(crate) fn int_new_argument(&mut self, value: &Value) -> Result<Value, RuntimeError> {
        if matches!(value.view(), ValueView::Int(_) | ValueView::BigInt(_)) {
            return Ok(value.clone());
        }
        let int = self.call_method_with_values(value.clone(), "Int", vec![])?;
        Self::sink_failure_to_error(int)
    }

    /// Replace the first of a constructor's positional arguments by the Int it
    /// gives when the class (`mro`) is one of `Int`'s subclasses.
    // Cost: O(m), m = MRO entries, plus `int_new_argument`.
    pub(crate) fn int_payload_argument(
        &mut self,
        mro: &[crate::symbol::Symbol],
        positional: &mut [Value],
    ) -> Result<(), RuntimeError> {
        if let Some(first) = positional.first_mut()
            && !matches!(first.view(), ValueView::Package(_))
            && mro.contains(&crate::symbol::wk::int_type())
        {
            *first = self.int_new_argument(first)?;
        }
        Ok(())
    }
}

/// Build a `Num` from `.new(value)` as pure data: coerce the argument to
/// f64 (default `0e0`). A type-object or non-coercible argument is an error,
/// matching the interpreter's basic-type `.new` arm.
pub(crate) fn build_native_num_value(args: &[Value]) -> Result<Value, RuntimeError> {
    if let Some(arg) = args.first() {
        if matches!(arg.view(), ValueView::Package(_)) {
            return Err(RuntimeError::new(
                "Cannot coerce to Num: no .Num method found",
            ));
        }
        match crate::runtime::to_float_value(arg) {
            Some(f) => Ok(Value::num(f)),
            None => Err(RuntimeError::new(
                "Cannot coerce to Num: no .Num method found",
            )),
        }
    } else {
        Ok(Value::num(0.0))
    }
}

/// Build a `Rat` from `.new(numerator, denominator)` as pure data
/// (defaults `0/1`). A `BigInt` argument routes through `make_big_rat` to
/// avoid truncation; otherwise the components are `to_int`-coerced.
pub(crate) fn build_native_rat_value(args: &[Value]) -> Value {
    use num_bigint::BigInt;
    let has_big = args
        .iter()
        .take(2)
        .any(|v| matches!(v.view(), ValueView::BigInt(_)));
    if has_big {
        let a = match args.first().map(Value::view) {
            Some(ValueView::BigInt(bi)) => (**bi).clone(),
            Some(_) => BigInt::from(to_int(args.first().unwrap())),
            None => BigInt::from(0),
        };
        let b = match args.get(1).map(Value::view) {
            Some(ValueView::BigInt(bi)) => (**bi).clone(),
            Some(_) => BigInt::from(to_int(args.get(1).unwrap())),
            None => BigInt::from(1),
        };
        return crate::value::make_big_rat(a, b);
    }
    let a = args.first().map(to_int).unwrap_or(0);
    let b = args.get(1).map(to_int).unwrap_or(1);
    make_rat(a, b)
}

/// Build a `FatRat` from `.new(numerator, denominator)` as pure data
/// (defaults `0/1`), always via the BigInt path (`make_big_fat_rat`).
pub(crate) fn build_native_fatrat_value(args: &[Value]) -> Value {
    use crate::value::make_big_fat_rat;
    use num_bigint::BigInt;
    let a = match args.first().map(Value::view) {
        Some(ValueView::BigInt(bi)) => (**bi).clone(),
        Some(_) => BigInt::from(to_int(args.first().unwrap())),
        None => BigInt::from(0),
    };
    let b = match args.get(1).map(Value::view) {
        Some(ValueView::BigInt(bi)) => (**bi).clone(),
        Some(_) => BigInt::from(to_int(args.get(1).unwrap())),
        None => BigInt::from(1),
    };
    let r = make_big_fat_rat(a, b);
    if let ValueView::Rat(n, d) = r.view() {
        return Value::fat_rat_raw(n, d);
    }
    r
}

/// Build a `Pair` from `.new(:key, :value)` or `.new(key, value)` as pure
/// data. A `Str` key uses `Pair` (string-keyed); any other key type uses
/// `ValuePair`, mirroring the `=>` operator and positional `Pair.new`.
pub(crate) fn build_native_pair_value(args: &[Value]) -> Result<Value, RuntimeError> {
    let mut named_key: Option<Value> = None;
    let mut named_value: Option<Value> = None;
    let mut positional = Vec::new();
    for a in args {
        match a.view() {
            ValueView::Pair(k, v) if k == "key" => named_key = Some(v.deref_container()),
            ValueView::Pair(k, v) if k == "value" => named_value = Some(v.deref_container()),
            ValueView::Pair(..) => { /* extra named args are ignored by bless */ }
            _ => positional.push(a.clone()),
        }
    }
    // Pair.new has two candidates: `($key, $value)` (exactly two positionals)
    // and `(:$key, :$value)` (both named, no positionals). Anything else —
    // one/three positionals, a lone :key or :value — resolves to no
    // candidate and must throw X::Multi::NoMatch rather than silently
    // filling in Nil (roast APPENDICES/.../multi-no-match.t).
    let (key, value) = if positional.len() == 2 {
        // The positional candidate keeps the key without its container:
        // `Pair.new($k, 5)` is `$k => 5`.
        (positional[0].clone().deitemize_element(), positional[1].clone())
    } else if positional.is_empty() && named_key.is_some() && named_value.is_some() {
        (named_key.unwrap(), named_value.unwrap())
    } else {
        return Err(super::methods_signature_errors::builtin_method_no_match(
            &Value::package(crate::sym!("Pair")),
            "new",
            args,
        ));
    };
    // ADR-0021 I2: `Pair.new(...)` is a data constructor, not
    // argument-list syntax — the result is always positional-flavour.
    Ok(Value::value_pair(key, value))
}

/// Build an `IterationBuffer` from `.new(...)` as pure data: flatten each
/// argument (an Array/Seq/Slip, or another buffer -- a storage view -- is
/// spread, anything else is a single element) into a fresh storage node.
pub(crate) fn build_native_iterationbuffer_value(class_name: Symbol, args: &[Value]) -> Value {
    let mut items = Vec::new();
    for arg in args {
        match arg.view() {
            ValueView::Array(vals, ..) => items.extend(vals.iter().cloned()),
            ValueView::Seq(vals) => items.extend(vals.iter().cloned()),
            ValueView::Slip(vals) => items.extend(vals.iter().cloned()),
            _ => items.push(arg.clone()),
        }
    }
    // `IterationBuffer` itself is a view of its storage node (ADR-12700
    // §3.1); a `VMArray`-REPR subclass keeps its elements in an attribute.
    if class_name == crate::symbol::wk::iteration_buffer_class() {
        return Value::iteration_buffer_view(crate::gc::Gc::new(crate::value::ArrayData::new(
            items,
        )));
    }
    let mut attrs = HashMap::new();
    attrs.insert(
        "__mutsu_iterationbuffer_items".to_string(),
        Value::real_array(items),
    );
    Value::make_instance(class_name, attrs)
}
