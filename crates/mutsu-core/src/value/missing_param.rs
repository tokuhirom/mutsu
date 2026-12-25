//! The value an omitted optional parameter binds (moved below the runtime
//! for the core crate split, ADR-22524): pure functions of the parameter's
//! declaration, shared by the binder, the VM's light bind and the parser's
//! host hooks.

use crate::ast::ParamDef;
use crate::native_types;
use crate::symbol::Symbol;
use crate::value::Value;

/// Strip a type smiley suffix (:U, :D, :_) from a constraint string.
/// Returns (base_type, smiley) where smiley is Some(":U"), Some(":D"), Some(":_") or None.
#[inline]
pub fn strip_type_smiley(constraint: &str) -> (&str, Option<&str>) {
    for smiley in [":U", ":D", ":_"] {
        if let Some(base) = constraint.strip_suffix(smiley)
            && !base.ends_with(':')
        {
            return (base, Some(smiley));
        }
    }
    (constraint, None)
}

/// The type object an unwritten element of a container of `element`s reads as:
/// `my Int:D @a` and `my Int() @a` give `Int`. Only a container made by its
/// written type (`Array[Int:D].new`, the `declared` one) gives `Int:D` itself.
// Cost: O(t), t = length of the type names.
pub fn hole_type_object(declared: Option<&str>, element: &str) -> Value {
    if declared.is_some_and(|d| d.contains('[')) {
        return Value::package(Symbol::intern(element));
    }
    let bare = strip_type_smiley(element).0;
    let nominal = crate::type_smiley::split_coercion(bare).map_or(bare, |(target, _)| target);
    Value::package(Symbol::intern(strip_type_smiley(nominal).0))
}

pub fn optional_type_object_name(constraint: &str) -> String {
    let bytes = constraint.as_bytes();
    let mut end = constraint.len();
    let mut idx = 0;
    while idx < bytes.len() {
        match bytes[idx] {
            b'[' | b'(' => {
                end = idx;
                break;
            }
            b':' => {
                // `::` is a namespace separator (e.g. `IO::Path`), NOT a type
                // smiley — keep it as part of the name. A lone `:` starts a
                // smiley (`:D`/`:U`/`:_`), so truncate there.
                if bytes.get(idx + 1) == Some(&b':') {
                    idx += 2;
                    continue;
                }
                end = idx;
                break;
            }
            _ => idx += 1,
        }
    }
    // The unset parameter binds the type object of the core type: a
    // `CORE::` pin (`CORE::Int`) or a revision package (`CORE::v6c::Int`)
    // is only a spelling of where to look it up.
    let name = &constraint[..end];
    for revision in ["CORE::v6c::", "CORE::v6d::", "CORE::v6e::"] {
        if let Some(plain) = name.strip_prefix(revision) {
            return plain.to_string();
        }
    }
    match name.strip_prefix("CORE::") {
        Some(plain) if !crate::qualified::is_qualified_str(plain) => plain.to_string(),
        _ => name.to_string(),
    }
}

pub fn missing_optional_param_value(pd: &ParamDef) -> Value {
    // An unsupplied `@`/`%` param binds a fresh anonymous container whose
    // rakudo container-descriptor name is "element" — tag the value so
    // `.VAR.name` reports it (Text::CSV's `@kh.VAR.name ne "element"`
    // guard, its rakudo#2483 workaround). The tag travels with the value,
    // so both the light and slow bind paths are covered here.
    if pd.name.starts_with('@') {
        return Value::element_descriptor_array();
    }
    if pd.name.starts_with('%') {
        return Value::element_descriptor_hash();
    }
    if pd.name.starts_with('&') && pd.type_constraint.is_none() {
        // An unsupplied `&`-sigil param's implicit nominal type is
        // `Callable` (not `Any`) — `&cb ~~ Callable` must be True even
        // when unbound, e.g. `Logger.new(:routine(&log-routine))` inside
        // Template::Mustache passing an unsupplied `:&log-routine` into
        // a `Callable :$routine` constructor param.
        return Value::package(crate::sym!("Callable"));
    }
    if let Some(constraint) = &pd.type_constraint {
        // A native int type has no undefined state (`int8 $x;` is 0, not
        // an uninitialized `Int`), so an unpassed `int8 :$id` / `int8 $y?`
        // must bind the native zero, not a type object — mirrors how
        // `wrap_native_int_for_binding` special-cases native ints when a
        // real value IS passed.
        let (base, _) = strip_type_smiley(constraint);
        if native_types::is_native_int_type(base) {
            return Value::int(0);
        }
        // Likewise a native `num` / `str` binds its zero (`0e0` / `""`):
        // `sub f(num $v?) { $v }; f()` is `0e0`, not the `num` type name.
        match base {
            "num" | "num32" | "num64" => return Value::num(0.0),
            "str" => return Value::str(String::new()),
            _ => {}
        }
        // A parameterised constraint (`Positional[Int]`, `CArray[int32]`)
        // keeps its type arguments, as `my Positional[Int] $x` does, so
        // binding the unset parameter into a same-typed slot passes.
        if base.ends_with(']') {
            return Value::package(Symbol::intern(base));
        }
        return Value::package(Symbol::intern(&optional_type_object_name(constraint)));
    }
    // An unpassed untyped optional binds the parameter's implicit nominal
    // type object: Any for routines, Mu for pointy/bare blocks.
    Value::package(Symbol::intern(if pd.block_param { "Mu" } else { "Any" }))
}
