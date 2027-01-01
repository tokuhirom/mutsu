use super::*;
use crate::runtime::builtins_operators_fallback::enum_no_value_failure;
use crate::value::ValueView;
use num_traits::ToPrimitive;

/// Check if a Value is a Failure instance.
pub(crate) fn is_failure_value(value: &Value) -> bool {
    crate::value::failure_class::is_failure_value(value)
}

/// Parse a coercion type like "Int()" or "Int(Rat)".
/// Returns Some((target_type, optional_source_type)) if it's a coercion type.
pub(crate) fn parse_coercion_type(constraint: &str) -> Option<(&str, Option<&str>)> {
    crate::type_smiley::split_coercion(constraint)
        .map(|(target, source)| (target, (!source.is_empty()).then_some(source)))
}

#[inline]
pub(crate) fn is_coercion_constraint(constraint: &str) -> bool {
    let bytes = constraint.as_bytes();
    bytes.last() == Some(&b')') && bytes.contains(&b'(')
}

/// The type name to report for `value` in a diagnostic. `value_type_name`
/// returns a `&'static str`, so it answers a flat "Any" for every instance and
/// type object; a message that names the user's actual class is far more
/// useful ("Impossible coercion from 'Supply'", not "... from 'Any'").
pub(crate) fn diagnostic_type_name(value: &Value) -> String {
    match value.view() {
        ValueView::Instance { class_name, .. } => {
            crate::value::user_facing_type_name(&class_name.resolve()).into_owned()
        }
        ValueView::Package(name) => {
            crate::value::user_facing_type_name(&name.resolve()).into_owned()
        }
        ValueView::Enum { .. } => crate::value::what_type_name(value),
        _ => crate::runtime::value_type_name(value).to_string(),
    }
}

pub(crate) fn coerce_impossible_error(target: &str, got: &Value) -> RuntimeError {
    let target = crate::value::user_facing_type_name(target);
    let msg = format!(
        "Impossible coercion from '{}' into '{}': no acceptable coercion method found",
        diagnostic_type_name(got),
        target
    );
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    attrs.insert("from".to_string(), got.clone());
    attrs.insert("to".to_string(), Value::str(target.to_string()));
    let ex = Value::make_instance(crate::sym!("X::Coerce::Impossible"), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

/// Coerce a value to the target type.
pub(crate) fn coerce_value(target: &str, value: Value) -> Value {
    // An argument read from an array element or a variable reaches a raw
    // (sigilless) coercion parameter as its container; the coercion is of what
    // the container holds, and the result is a fresh value, not the container.
    // A value the coercion leaves as it is keeps its container.
    if value.is_container_ref() {
        let inner = value.deref_container();
        let coerced = coerce_value(target, inner.clone());
        return if crate::runtime::value_type_name(&coerced)
            == crate::runtime::value_type_name(&inner)
        {
            value
        } else {
            coerced
        };
    }
    let base_target = if target.ends_with(":D") || target.ends_with(":U") || target.ends_with(":_")
    {
        &target[..target.len() - 2]
    } else {
        target
    };
    // A Str coerces to a numeric type exactly as the `Str.Int`/`.Num`/`.Rat`/
    // `.Complex` method does (ADR-0117: one implementation per primitive):
    // radix and rational forms parse through the full numeric grammar, and a
    // non-numeric string yields the lazy `X::Str::Numeric` Failure rather than
    // a silent 0 (`sub f(Int() $o)` given "x", #11291). So does a Num to an
    // Int: `NaN` and `Inf` give a Failure, and a large one a big integer.
    if (matches!(base_target, "Int" | "Num" | "Rat" | "Complex") && value.is_str_value()
        || base_target == "Int" && matches!(value.view(), ValueView::Num(_)))
        && let Some(Ok(coerced)) =
            crate::builtins::methods_0arg::native_method_0arg(&value, Symbol::intern(base_target))
    {
        return coerced;
    }
    match base_target {
        "Int" => match value.view() {
            ValueView::Int(_) => value,
            ValueView::Rat(_, 0) => {
                RuntimeError::divide_by_zero_failure_for_method("Int")
            }
            ValueView::Rat(n, d) => Value::int(n / d),
            ValueView::FatRat(_, 0) => {
                RuntimeError::divide_by_zero_failure_for_method("Int")
            }
            ValueView::FatRat(n, d) => Value::int(n / d),
            ValueView::Bool(b) => Value::int(if b { 1 } else { 0 }),
            _ => value,
        },
        "Num" => match value.view() {
            ValueView::Num(_) => value,
            ValueView::Int(n) => Value::num(n as f64),
            ValueView::Rat(n, d) => Value::num(crate::value::rat_to_f64(n, d)),
            _ => value,
        },
        "Str" => Value::str(crate::runtime::utils::coerce_to_str(&value)),
        // The value's own `.Array` answers, so an itemized list spreads as a
        // bare one does (`my $x = (1, 2); f($x)` for `Array() $a`).
        "Array" => crate::runtime::utils::coerce_to_array(
            value.descalarize().clone().deitemize_element(),
        ),
        // `List(...)` makes a List, not an Array (`--> List(Seq)`, `List()
        // $x`): the same elements, in a fresh immutable list.
        "List" => {
            let array = crate::runtime::utils::coerce_to_array(
                value.descalarize().clone().deitemize_element(),
            );
            let as_list = match array.view() {
                ValueView::Array(items, crate::value::ArrayKind::Array) => {
                    Some(Value::array(items.iter().cloned().collect()))
                }
                _ => None,
            };
            as_list.unwrap_or(array)
        }
        "Hash" if value.descalarize().is_quanthash() => {
            crate::builtins::map_hash_coerce::quanthash_object_hash(value.descalarize(), false)
        }
        "Hash" => crate::runtime::utils::coerce_to_hash(value),
        "Rat" => {
            match value.view() {
                ValueView::Rat(_, _) => value,
                ValueView::Int(n) => Value::rat_raw(n, 1),
                // A Num is left to its `Rat` method (`Inf` is `<1/0>`).
                _ => value,
            }
        }
        "Complex" => match value.view() {
            ValueView::Complex(_, _) => value,
            ValueView::Int(n) => Value::complex(n as f64, 0.0),
            ValueView::Num(n) => Value::complex(n, 0.0),
            ValueView::Rat(n, d) if d != 0 => Value::complex(crate::value::rat_to_f64(n, d), 0.0),
            ValueView::FatRat(n, d) if d != 0 => {
                Value::complex(crate::value::rat_to_f64(n, d), 0.0)
            }
            ValueView::BigInt(n) => Value::complex(n.to_f64().unwrap_or(0.0), 0.0),
            ValueView::BigRat(n, d) if d != &num_bigint::BigInt::from(0) => {
                Value::complex(crate::value::bigrat_to_f64(n, d), 0.0)
            }
            _ => value,
        },
        "Bool" => Value::truth(value.truthy()),
        _ => value,
    }
}

/// `*COERCION-TYPE` interned once: a coercion into a user class binds it.
fn coercion_type_key() -> Symbol {
    static KEY: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
    *KEY.get_or_init(|| crate::sym!("*COERCION-TYPE"))
}

/// The method that coerces into `target`: the type's name, which for a `my`
/// class under its storage name (`Pkg::T\u{0}<id>`) is `T`.
// Cost: O(n), n = the length of `target`.
fn coercion_method_name(target: &str) -> std::borrow::Cow<'_, str> {
    if !target.contains('\u{0}') {
        return std::borrow::Cow::Borrowed(target);
    }
    let shown = crate::value::user_facing_type_name(target).into_owned();
    std::borrow::Cow::Owned(
        crate::qualified::last_segment(Symbol::intern(&shown)).resolve(),
    )
}

impl Interpreter {
    /// The method of user class `class` that coerces into `target`, as
    /// Rakudo names it: the target type's full name (`method
    /// NativeCall::Types::Pointer { ... }` answers `Pointer()`, as
    /// Font::FreeType's `Face` does; `method M::T` answers `M::T()`), with a
    /// written name that aliases another type (`constant Pointer = ...`)
    /// resolved first. The name as written is the fallback; a `my` class goes
    /// by its short name. `None` when the class declares neither.
    // Cost: O(m), m = the class's MRO, per name probed.
    fn user_coercion_method(&mut self, class: &str, target: &str) -> Option<String> {
        if let Some(full) = self.resolve_type_alias_chain(target)
            && full != target
            && self.types.class_has_user_method(class, &full)
        {
            return Some(full);
        }
        let method = coercion_method_name(target);
        self.types.class_has_user_method(class, &method)
            .then(|| method.into_owned())
    }

    /// Call coercion method `method` on `value`. A qualified name (`M::T`)
    /// names the method literally, so it goes through the VM's dispatch by
    /// name: `call_method_with_values` would read it as a qualified call to
    /// `M`'s `T`.
    // Cost: one method dispatch.
    fn call_coercion_method(&mut self, value: Value, method: &str) -> Result<Value, RuntimeError> {
        if crate::qualified::is_qualified_str(method) {
            self.try_compiled_method_or_interpret_sym(value, Symbol::intern(method), vec![])
        } else {
            self.call_method_with_values(value, method, vec![])
        }
    }

    /// What coercing the undefined `value` into the core type `base_target`
    /// answers where that is not the ordinary coercion's answer.
    // Cost: O(1) plus the warning's handlers.
    fn coerce_undefined(
        &mut self,
        base_target: &str,
        target: &str,
        value: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        use crate::vm::vm_protocol_verdicts::{NilPredispatchVerdict, nil_predispatch_verdict};
        if !target.ends_with(":D") && self.matches_coercion_target(base_target, value) {
            return Some(Ok(value.clone()));
        }
        let ValueView::Package(name) = value.view() else {
            match base_target {
                "List" => return Some(Ok(Value::array(vec![Value::NIL]))),
                "Str" => {
                    return Some(self.raise_resumable_warning(
                        "Use of Nil in string context",
                        Value::str(String::new()),
                    ));
                }
                _ => {}
            }
            return match nil_predispatch_verdict(base_target, &[])? {
                NilPredispatchVerdict::Error(err) => Some(Err(err)),
                NilPredispatchVerdict::Warn { message, resume } => {
                    Some(self.raise_resumable_warning(&message, resume))
                }
            };
        };
        match base_target {
            // `Str` has a `Version` of its own, for instances alone.
            "Version" if name == crate::sym!("Str") => Some(self.call_method_with_values(
                value.clone(),
                "Version",
                vec![],
            )),
            // `Version.new` takes the text of it, which is empty.
            "Version" => Some(
                self.warn_type_object_string_context(name.as_str(), false)
                    .map(|_| Value::version(Vec::new(), false, false)),
            ),
            "Str" => Some(
                self.warn_type_object_string_context(name.as_str(), false)
                    .map(|_| Value::str(String::new())),
            ),
            "Int" => crate::runtime::type_invocation::no_int_of_type_object(name.as_str()).map(Err),
            _ => None,
        }
    }

    /// Coerce a value to the target type, trying built-in coercions first,
    /// then falling back to target class COERCE when available.
    pub(in crate::runtime) fn try_coerce_value_with_method(
        &mut self,
        target: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let base_target =
            if target.ends_with(":D") || target.ends_with(":U") || target.ends_with(":_") {
                &target[..target.len() - 2]
            } else {
                target
            };
        // `Bool(Mu)` (Test's `proclaim`) is a boolean chokepoint like `?` and
        // `if`: `Value::truthy` cannot pull, so a not-yet-run `gather`/`.map`
        // Seq must have its first element read first, or it coerces to False
        // (`ok find(...)` of File::Find's lazy result).
        if base_target == "Bool" {
            let _ = self.pull_for_truth(&value);
        }
        if matches!(base_target, "Str" | "Stringy") {
            self.reify_for_pure_text(&value)?;
        }
        // A coercion type only converts a value that is not already of its
        // target type (Rakudo: `sub f(List() $l)` binds an itemized `$[1, 2]`
        // as that Array). Coercing the item container instead wrapped the
        // Array in a one-element list. Only a container or collection is
        // checked here: a plain scalar reaches the same verdict through the
        // `coerce_value` + `type_matches_value` pair below, and probing every
        // `Bool(Mu)` coercion twice cost a Test assertion two interns (#7766).
        if matches!(
            value.view(),
            ValueView::Scalar(_)
                | ValueView::Array(..)
                | ValueView::Seq(..)
                | ValueView::Slip(..)
                | ValueView::Hash(..)
        ) && self.holds_declared_elements(base_target, value.descalarize())
            && self.matches_coercion_target(base_target, value.descalarize())
        {
            return Ok(value);
        }
        // A `Bool` already is an `Int` (and `Numeric`, `Real`, `Cool`), and an
        // allomorph (`IntStr`, a `Mixin` view) already is both of its types:
        // `Int(Bool)` given `True` and `Str(Int)` given `<1>` bind the value
        // unchanged, as rakudo does, where `coerce_value` below would rebuild
        // a plain `Int` / `Str` from it (#18856). `Bool(Mu)` given a Bool
        // answers without the type check.
        match value.view() {
            ValueView::Bool(_) if base_target == "Bool" => return Ok(value),
            ValueView::Bool(_) | ValueView::Mixin(..)
                if self.matches_coercion_target(base_target, &value) =>
            {
                return Ok(value);
            }
            _ => {}
        }
        // An Instance that already satisfies the target type needs no coercion
        // (e.g. re-coercing an IO::Path for an `IO(Cool)` constraint, which the
        // declaration path can trigger on an already-coerced value). Returning it
        // directly avoids re-dispatching a coercion method that may not exist on
        // the native type via the slow path.
        if matches!(value.view(), ValueView::Instance { .. })
            && self.matches_coercion_target(base_target, &value)
        {
            return Ok(value);
        }
        // The `Str` of an exception is its message, which a method may compute.
        if base_target == "Str" && self.types.value_is_exception_instance(&value) {
            return self.call_method_with_values(value, "Str", vec![]);
        }
        if let ValueView::Instance { class_name, .. } = value.view()
            && let Some(method) = self.user_coercion_method(class_name.as_str(), base_target)
        {
            let coerced = self.call_coercion_method(value.clone(), &method)?;
            return self.checked_coercion(base_target, target, &value, &method, coerced);
        }
        // A `%?RESOURCES` entry answers `.IO` natively, so `IO()` coerces it
        // to the IO::Path of its file (`sub f(IO() $css)` given `%?RESOURCES<x.css>`).
        if base_target == "IO"
            && let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = value.view()
            && class_name == crate::sym!("Distribution::Resource")
        {
            let path = attributes
                .as_map()
                .get(crate::sym!("path"))
                .map(|v| v.to_string_value())
                .unwrap_or_default();
            return Ok(self.make_io_path_instance(&path));
        }
        // The same rule for a TYPE OBJECT. A coercion type calls the named
        // method on its argument, and a method call on a type object dispatches
        // like any other, so `sub f(Str() $g)` given `class C { method Str
        // {'foo'} }` binds "foo" — not the "" a bare type object stringifies to.
        // Only a class that actually defines the method takes this path; a plain
        // type object falls through to the ordinary coercion below (`Str(Int)`
        // stays ""), which is what rakudo does.
        if let ValueView::Package(class_name) = value.view()
            && let Some(method) = self.user_coercion_method(class_name.as_str(), base_target)
        {
            // One that is of the target type already is the answer itself:
            // `Kid(Co)` given `Kid` calls no `method Kid` it inherits.
            if !target.ends_with(":D") && self.matches_coercion_target(base_target, &value) {
                return Ok(value);
            }
            let coerced = self.call_coercion_method(value.clone(), &method)?;
            return self.checked_coercion(base_target, target, &value, &method, coerced);
        }
        // A value already boxed by `coerce_into_builtin_inheriting_class`
        // (`class CM is Str {}; CM('x')`) re-coerces from its own backing
        // payload rather than from the empty attribute set an ordinary
        // `Instance` presents -- e.g. re-coercing a `CM` for a further
        // `Int(CM)` constraint.
        if let ValueView::Instance { .. } = value.view()
            && let Some(inner) = crate::runtime::types::native_backed_class::native_backing_value(&value)
            && let Ok(coerced) = self.try_coerce_value_with_method(target, inner)
            && self.matches_coercion_target(base_target, &coerced)
        {
            return Ok(coerced);
        }
        // A Str-inheriting instance constructed the OTHER way -- `SStr.new:
        // :value("42")`, storing the string as an ordinary (undeclared)
        // attribute literally named "value" rather than through the COERCE
        // protocol above -- re-coerces from that attribute the same way
        // (`roast/S12-coercion/coercion-types.t`'s "coercions from a Str
        // subclass works", predating `coerce_into_builtin_inheriting_class`).
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = value.view()
            && self
                .types.class_mro(class_name.as_str())
                .iter()
                .any(|c| *c == crate::sym!("Str"))
            && let Some(inner) = attributes.as_map().get(crate::sym!("value")).cloned()
            && !inner.is_nil()
            && let Ok(coerced) = self.try_coerce_value_with_method(target, inner)
            && self.matches_coercion_target(base_target, &coerced)
        {
            return Ok(coerced);
        }
        let enum_key = self.resolve_enum_type_key(base_target);
        let variants = enum_key
            .as_deref()
            .and_then(|key| self.types.registry().enum_types.get(key).cloned());
        if let (Some(key), Some(variants)) = (enum_key.as_deref(), variants)
        {
            // The value may still sit in its element's container (`sub f(Map
            // (E(Str) :$e))` given a slurpy `%a`, #23380).
            let value = value.deref_container().into_descalarized();
            // Already of the type: `E` itself passed on by a caller that got no
            // value (#23458).
            if self.type_matches_value(key, &value) {
                return Ok(value);
            }
            // A `Cool` value has a method `Order`, the sign of its `Int`.
            if key == "Order"
                && !value.is_package_value()
                && !value.is_nil()
                && !matches!(value.view(), ValueView::Enum { .. })
                && self.type_matches_value("Cool", &value)
            {
                return self.call_method_with_values(value, "Order", vec![]);
            }
            return Ok(self
                .coerce_to_enum_variant(key, &variants, value.clone())
                .unwrap_or_else(|| enum_no_value_failure(key, value)));
        }
        // `Hash()` of a type object is empty, and any other object answers its
        // own `.Hash`, which refuses one that is no list of pairs.
        if base_target == "Hash" {
            match value.view() {
                ValueView::Package(_) => {
                    return Ok(if self.matches_coercion_target(base_target, &value) {
                        value
                    } else {
                        Value::hash(ValueMap::default())
                    });
                }
                ValueView::Instance { .. } if !value.is_match_instance() => {
                    return self.coerce_object_to_hash(value);
                }
                ValueView::Instance { .. }
                | ValueView::Set(..)
                | ValueView::Bag(..)
                | ValueView::Mix(..) => {
                    let coerced = self.call_method_with_values(value.clone(), "Hash", vec![])?;
                    return self.checked_coercion(base_target, target, &value, "Hash", coerced);
                }
                _ => {}
            }
        }
        if base_target == "Hash"
            && let Some(err) = crate::builtins::map_hash_coerce::hash_coercion_odd_error(&value)
        {
            return Err(err);
        }
        // An encoded string decodes, any other buffer refuses.
        if base_target == "Str" && Self::is_buf_value(&value) {
            return crate::vm::vm_coerce_concat_ops::concat_operand_stringy_via(value, "Str");
        }
        if answers_own_collection(base_target, &value) {
            let coerced = self.call_method_with_values(value.clone(), base_target, vec![])?;
            return self.checked_coercion(base_target, target, &value, base_target, coerced);
        }
        // `List() $x` given a `.map` that has not run yet reads its elements.
        self.reify_map_grep_seq(&value)?;
        // An undefined value answers as it does for a call written in the
        // program: `Nil.Num` is 0 with a warning, `Str.Int` is refused.
        let undefined = value.is_nil() || matches!(value.view(), ValueView::Package(_));
        if undefined && let Some(answer) = self.coerce_undefined(base_target, target, &value) {
            return answer;
        }
        // A handled Failure answers for itself (`.Int` is `Int`, `.Num` NaN);
        // an unhandled one was thrown before this.
        if is_failure_value(&value)
            && value.is_failure_handled()
            && crate::core_type_names::contains(base_target)
        {
            return self.call_method_with_values(value, &coercion_method_name(base_target), vec![]);
        }
        let result = coerce_value(target, value.clone());
        // If the coercion returned a Failure, propagate it directly
        if is_failure_value(&result) {
            return Ok(result);
        }
        if self.matches_coercion_target(base_target, &result) {
            return Ok(result);
        }
        let method = coercion_method_name(base_target);
        let answer = if undefined && crate::core_type_names::contains(base_target) {
            self.try_compiled_method_or_interpret_sym(value.clone(), Symbol::intern(&method), vec![])
        } else {
            self.call_method_with_values(value.clone(), &method, vec![])
        };
        match answer {
            Ok(coerced) => {
                // If the method returned a Failure, propagate it directly
                if is_failure_value(&coerced) {
                    return Ok(coerced);
                }
                return self.checked_coercion(base_target, target, &value, &method, coerced);
            }
            // What the method itself throws is the answer (`Date()` given
            // "xx": "Invalid Date string"); only a missing method goes on.
            // A qualified target (`IO::Path`) names no method of that name.
            Err(err)
                if !crate::qualified::is_qualified_str(&method) && !coercion_method_absent(&err, &method) =>
            {
                return Err(err);
            }
            // `Int` and `Num` are methods of `Mu`, which have no candidate for
            // most objects: what the call died with is the answer.
            Err(err) if matches!(base_target, "Int" | "Num") => return Err(err),
            // `Nil` answers `Nil` for a method it has not.
            Err(_) if value.is_nil() && crate::core_type_names::contains(base_target) => {
                return self.checked_coercion(base_target, target, &value, &method, Value::NIL);
            }
            Err(_) => {}
        }
        // `Numeric` has no `DateTime` method: `DateTime.new(0)` takes it.
        if let Some(made) = self.coerce_by_core_new(base_target, std::slice::from_ref(&value)) {
            return made;
        }
        // Buf/Blob (and their typed variants) are native types with no
        // registry::classes entry, so the user-class `new` fallback below
        // never reaches them. `Blob() :$key!`-style coercion of a list of
        // integers (e.g. Crypt::RC4's `submethod TWEAK(Blob() :$key!)`)
        // needs the same construction `.new(@list)` already uses.
        if crate::runtime::methods_object_native_ctors_buf_num::is_native_buf_constructible(base_target) {
            let coerced = self.build_native_buf_value(
                Symbol::intern(base_target),
                std::slice::from_ref(&value),
            )?;
            if self.matches_coercion_target(base_target, &coerced) {
                return Ok(coerced);
            }
        }
        // `base_target` is the coercion target as WRITTEN in the source (e.g.
        // `R[StrContainer:D(Int)]` role-parameterization binds `T` to the
        // literal string "StrContainer:D"), but a lexical class registers
        // under a mangled storage name (ADR-0047 P1: `Foo\u{0}<decl-id>`)
        // while `env` binds the bare name written here to it. Remap before
        // the registry probe below, or a coercion target that is a `my
        // class` never matches `registry().classes` and every such coercion
        // falls straight through to `X::Coerce::Impossible`
        // (`roast/S12-coercion/parameterized.t`).
        let remapped_base_target = self.coercion_target_storage(base_target);
        if self.types.registry().classes.contains_key(&remapped_base_target) {
            // Wrap Pair values in a Scalar container so they are passed as
            // positional arguments to COERCE/new rather than being flattened
            // into named arguments by the method dispatch logic.
            let coerce_arg = match value.view() {
                ValueView::Pair(..) | ValueView::ValuePair(..) => Value::scalar(value.clone()),
                _ => value.clone(),
            };
            // Try COERCE method first
            match self.try_compiled_method_or_interpret(
                Value::package(Symbol::intern(&remapped_base_target)),
                "COERCE",
                vec![coerce_arg.clone()],
            ) {
                Ok(coerced) => {
                    return self.checked_coercion(
                        &remapped_base_target,
                        target,
                        &value,
                        "COERCE",
                        coerced,
                    );
                }
                // An exception the method itself throws propagates (#13077);
                // only "no such COERCE / no matching candidate" falls through.
                Err(err) if !coerce_method_absent(&err) => return Err(err),
                Err(_) => {}
            }
            // Fallback: try calling `new` on the target class with the value,
            // but only if there's an explicit `new` variant that accepts a
            // positional parameter matching the value type.  The default
            // constructor (named-only params) must NOT be used for coercion.
            // A class whose MRO declares no user `new` at all is a NATIVE class
            // (`IO::Path`, `Version`, ...). `class_has_new_accepting_positional`
            // only inspects user overloads, so it can never say yes for one, and
            // its `new` is a native constructor whose signature is not in the
            // registry to inspect. Rakudo's coercion protocol ends in
            // `TargetType.new($value)` either way — `IO::Path(Str)` binds through
            // `IO::Path.new("...")` (`XML`'s
            // `multi sub open-xml (IO::Path(Str) $src where :f)`), which mutsu
            // used to reject with X::Coerce::Impossible. The result still has to
            // type-match the target, so a `new` that does not build one falls
            // through to the error below exactly as before.
            let try_new = self.class_has_new_accepting_positional(&remapped_base_target, &value)
                || !self.types.class_declares_user_new(&remapped_base_target);
            if try_new {
                match self.call_method_with_values(
                    Value::package(Symbol::intern(&remapped_base_target)),
                    "new",
                    vec![coerce_arg],
                ) {
                    // A native constructor that builds something else is no
                    // coercion method.
                    Ok(coerced)
                        if self.types.class_declares_user_new(&remapped_base_target)
                            || self.type_matches_value(&remapped_base_target, &coerced) =>
                    {
                        return self.checked_coercion(
                            &remapped_base_target,
                            target,
                            &value,
                            "new",
                            coerced,
                        );
                    }
                    // What a `new` that takes the value throws is the answer
                    // (`Date()` given "xx": "Invalid Date string"), as for
                    // `COERCE` above. One that takes no positional is absent.
                    Err(err)
                        if !coercion_method_absent(&err, "new")
                            && !constructor_takes_no_positional(&err) =>
                    {
                        return Err(err);
                    }
                    _ => {}
                }
            }
        }
        if let Some(coerced) = self.coerce_into_builtin_inheriting_class(base_target, &value) {
            return coerced;
        }
        // So is it on the pun of a role with arguments
        // (`my ByteString['hex-string']() $o`, #24455).
        if base_target.ends_with(']') {
            let applied = self.type_arg_value_from_name(base_target);
            if let Some(answer) =
                self.coerce_by_applied_role(&applied, base_target, target, &value)
            {
                return answer;
            }
        }
        // A role target that declares `COERCE` (PDF's `role PDF::IO` with a
        // `proto method COERCE` and one `multi` per source type): Rakudo calls
        // it on the role's pun, and the result has to do the role.
        if self.types.has_role(&remapped_base_target)
            && self.types.role_or_parent_has_method(&remapped_base_target, "COERCE")
        {
            let coerced = match self.try_compiled_method_or_interpret(
                Value::package(Symbol::intern(&remapped_base_target)),
                "COERCE",
                vec![value.clone()],
            ) {
                Ok(coerced) => coerced,
                Err(err) if !coerce_method_absent(&err) => return Err(err),
                Err(_) => return Err(coerce_impossible_error(target, &value)),
            };
            return self.checked_coercion(
                &remapped_base_target,
                target,
                &value,
                "COERCE",
                coerced,
            );
        }
        if let Some(coerced) = self.coerce_into_builtin_inheriting_role(base_target, &value) {
            return coerced;
        }
        // `Array[T]()` builds the typed array from the value's elements, as
        // `Array[T].new(|$value)` does: a `Seq` into `Array[Str]()`, or into a
        // `subset Names of Array[Name]` target's refinee (Physics::Unit's
        // `method names(--> Names())`). An element outside `T` fails its own
        // typed-array check.
        // `Hash[T]()` likewise, from a Hash or a list of pairs.
        let builds = match value.descalarize().view() {
            ValueView::Seq(..)
            | ValueView::Array(..)
            | ValueView::LazyList(..)
            | ValueView::Hash(..) => is_typed_aggregate(base_target),
            ValueView::Nil | ValueView::Package(_) => false,
            _ => is_typed_aggregate(base_target) && base_target.starts_with("Array["),
        };
        if builds {
            let type_object = Value::package(Symbol::intern(base_target));
            let built = self.call_method_with_values(type_object, "new", vec![value.clone().deitemize_for_sigil_bind()])?;
            if self.matches_coercion_target(base_target, &built) {
                return Ok(built);
            }
        }
        Err(coerce_impossible_error(target, &value))
    }

    /// Whether `value` may be of the type `target` as far as its elements go: an
    /// `Array[T]` or `Hash[T]` is a container that was declared with a type,
    /// whatever an untyped one happens to hold.
    // Cost: O(1).
    fn holds_declared_elements(&self, target: &str, value: &Value) -> bool {
        !is_typed_aggregate(target)
            || self
                .types
                .container_type_metadata(value)
                .is_some_and(|info| !info.value_type.is_empty())
    }

    /// Coerce into a role that INHERITS a built-in type (`role Markup is Str
    /// {}`): the result is that built-in value carrying the role.
    ///
    /// Such a role says "a Str that also does Markup", and mutsu already
    /// represents exactly that -- a non-`Instance` value with a mixed-in role
    /// rides in the mixin wrapper, because an `Int`/`Str` has no shared
    /// attribute node to rebless (see `types::role_mixin_class`). So the
    /// coercion is the role composed onto the value once the value has been
    /// coerced to the built-in parent.
    ///
    /// `Air::Functional` hands every rendered tag back through one of these
    /// (`method HTML(--> Markup())`, `role Taggable is Str`), and before this
    /// the role offered no `COERCE`/`new` to reach and the coercion died with
    /// X::Coerce::Impossible.
    ///
    /// Returns `None` when the target is not such a role, so the caller's own
    /// error path is unchanged. The CLASS twin (`class C is Str {}; C('x')`)
    /// is `coerce_into_builtin_inheriting_class`
    /// (`types::native_backed_class`), which boxes the coerced payload into
    /// an ordinary `Instance` attribute instead of a wrapper, since a class
    /// instance already has a shared attribute node to hold it.
    pub(in crate::runtime) fn coerce_into_builtin_inheriting_role(
        &mut self,
        role_name: &str,
        value: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if !self.types.has_role(role_name) {
            return None;
        }
        let parents: Vec<String> = self
            .types.registry()
            .role_parents_of(role_name)
            .into_iter()
            .map(|parent| crate::runtime::class::role_base_name(&parent).to_string())
            .collect();
        let builtin_parent = parents.into_iter().find(|parent| {
            !self.types.has_role(parent)
                && !self.types.has_class(parent)
                && crate::runtime::utils::is_known_type_constraint(parent)
        })?;
        let coerced = self
            .try_coerce_value_for_constraint(&builtin_parent, value.clone())
            .ok()?;
        if !self.type_matches_value(&builtin_parent, &coerced) {
            return None;
        }
        let role = Value::package(Symbol::intern(role_name));
        Some(
            self.check_role_alone(&coerced, &role)
                .and_then(|()| self.compose_role_on_value(coerced, role_name, &[], false)),
        )
    }

    pub(crate) fn coerce_value_for_constraint(&mut self, constraint: &str, value: Value) -> Value {
        self.try_coerce_value_for_constraint(constraint, value.clone())
            .unwrap_or(value)
    }

    pub(crate) fn try_coerce_value_for_constraint(
        &mut self,
        constraint: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let (constraint, _) = strip_type_smiley(constraint);
        if let Some((target, source)) = parse_coercion_type(constraint) {
            let target = target.strip_prefix("CORE::").unwrap_or(target);
            if is_failure_value(&value) && !self.matches_coercion_target(target, &value) {
                // A Failure is false, and any other method of it throws it.
                if strip_type_smiley(target).0 == "Bool" {
                    return self.call_method_with_values(value, "Bool", vec![]);
                }
                if let Some(error) = self.failure_to_runtime_error_if_unhandled(&value) {
                    return Err(error);
                }
            }
            // `Str(Num(S))`: a value that is a Str already does not go through
            // the inner coercion.
            if source.is_some_and(is_coercion_constraint) && self.type_matches_value(target, &value)
            {
                return Ok(value);
            }
            let intermediate = if let Some(src) = source {
                self.try_coerce_value_for_constraint(src, value)?
            } else {
                value
            };
            let resolved_target = if self.coercion_target_is_settled(target) {
                std::borrow::Cow::Borrowed(target)
            } else {
                self.resolve_constraint_alias(target)
            };
            // A target declared in the running package under a nested name
            // (`module Pk { class Column::List {...}; sub f(Column::List(Any)
            // $c) {...} }` registers `Pk::Column::List`) is found the way a
            // bareword type is, or its `COERCE` is never looked up.
            //
            // Only a nested name needs this: a plain `Bool`/`Str`/`Int` target
            // (every `Test` assertion coerces `Bool(Mu)`) is not package-relative,
            // and the lookup interns its name (`named_call_intern_budget`).
            let resolved_target = if !crate::qualified::is_qualified_str(&resolved_target)
                || self.has_type_direct(&resolved_target)
            {
                resolved_target
            } else if let Some(found) = self.resolve_type_in_current_package(&resolved_target) {
                std::borrow::Cow::Owned(found)
            } else {
                resolved_target
            };
            // A subset target (`my subset S of N where ...; my S() $x`)
            // coerces to its refinee and then checks the refinement, as
            // Rakudo's coercion protocol does: a value already in the subset
            // stays, any other goes through the refinee's own coercion
            // (`N.COERCE`), and a result outside the subset is impossible.
            let subset_base = self
                .types.registry()
                .subsets
                .get(strip_type_smiley(&resolved_target).0)
                .map(|subset| subset.base.clone())
                // `UInt`, the subset of the core that is in no registry.
                .or_else(|| (&*resolved_target == "UInt").then(|| "Int".to_string()));
            if let Some(base) = subset_base
                && base != *resolved_target
            {
                // The type at the bottom of the subsets coerces; the check of
                // the target covers every `where` on the way.
                let base = match self.types.resolve_subset_base_type(&base) {
                    bottom if crate::type_smiley::strip_type_smiley(&bottom) == "UInt" => "Int".to_string(),
                    bottom => bottom,
                };
                if self.matches_coercion_target(&resolved_target, &intermediate) {
                    return Ok(intermediate);
                }
                let mut coerced = self.try_coerce_value_for_constraint(
                    &format!("{base}()"),
                    intermediate.clone(),
                )?;
                // The refinee's method is called on a Bool too: `True.Int` is 1.
                if let ValueView::Bool(b) = coerced.view()
                    && strip_type_smiley(&base).0 == "Int"
                {
                    coerced = Value::int(i64::from(b));
                }
                let method = strip_type_smiley(&base).0;
                return self.checked_coercion(&resolved_target, target, &intermediate, method, coerced);
            }
            // Rakudo runs a user target's `COERCE`/`new` with `$*COERCION-TYPE`
            // bound to the coercion type itself (`C1(Any)`, not `C1`) — roast
            // `S12-coercion/coercion-methods.t`. Builtin targets (`Bool(Mu)`,
            // `Str()`, ...) run no user code that could observe it, so they
            // skip the binding (it would cost two interns per Test assertion).
            // A `my class` registers under a mangled name, hence the remap.
            let class_key = self.coercion_target_storage(&resolved_target);
            if !self.types.registry().classes.contains_key(class_key.as_str()) {
                let coerced =
                    self.try_coerce_value_with_method(&resolved_target, intermediate.clone())?;
                // `Int:D()` takes no type object, though `Int` is an `Int`.
                if matches!(coerced.view(), ValueView::Package(_))
                    && let (base, Some(":D")) = strip_type_smiley(&resolved_target)
                {
                    let method = coercion_method_name(base).into_owned();
                    return self.checked_coercion(
                        &resolved_target,
                        target,
                        &intermediate,
                        &method,
                        coerced,
                    );
                }
                return Ok(coerced);
            }
            let key = coercion_type_key();
            let saved = self.env.get_sym(key).cloned();
            self.env
                .insert_sym(key, Value::package(Symbol::intern(constraint)));
            let result = self.try_coerce_value_with_method(&resolved_target, intermediate);
            match saved {
                Some(v) => self.env.insert_sym(key, v),
                None => self.env.remove_sym(key),
            };
            return result;
        }
        // `my str $k = $x.WHICH`: an `ObjAt` unboxes to its string (rakudo
        // stores a native `str`), so the container holds a plain Str.
        if constraint == "str"
            && let ValueView::Instance { class_name, .. } = value.view()
            && matches!(class_name.as_str(), "ObjAt" | "ValueObjAt")
        {
            return Ok(Value::str(value.to_string_value()));
        }
        // A registry with no subsets (most programs) has nothing to walk — and
        // that settles the whole rest of the function, alias resolution
        // included, so the test belongs ABOVE it rather than after.
        //
        // Past the coercion arm the only thing that can still change `value` is
        // a subset redirect. `resolve_constraint_alias` cannot produce one: it
        // answers with a *package name* (`ValueView::Package`), which carries
        // no `(...)` and so cannot re-enter the coercion arm on the recursion —
        // every alias hop lands right back here and returns `Ok(value)`
        // unchanged. Asking first costs one `is_empty`; asking after cost a
        // `Symbol::lookup` (a thread-local `HashMap<String, _>` probe, ~159
        // instructions) plus an `Env::get_sym` (~115) on every typed
        // assignment in the program.
        //
        // A core scalar type's own name is settled too, unless a subset was
        // declared under one: nothing redirects it.
        if self.types.registry().subsets.is_empty()
            || (self.types.subsets_keep_core_names()
                && crate::runtime::types::is_core_scalar_check_name(constraint))
        {
            return Ok(value);
        }
        let resolved_constraint = self.resolve_constraint_alias(constraint);
        if resolved_constraint != constraint {
            return self.try_coerce_value_for_constraint(&resolved_constraint, value);
        }
        let subset = self.types.registry().subsets.get(&*resolved_constraint).cloned();
        if let Some(subset) = subset
            && subset.base != *resolved_constraint
        {
            let coerced = self.try_coerce_value_for_constraint(&subset.base, value.clone())?;
            // `subset S of Str:D(Any)` refuses a coercion that answers a type
            // object, as a parameter written `Str:D(Any)` does.
            if let Some((target, _)) = parse_coercion_type(&subset.base)
                && strip_type_smiley(target).1.is_some()
                && !crate::value::failure_class::is_failure_value(&coerced)
                && !self.type_matches_value(target, &coerced)
            {
                return Err(coerce_impossible_error(&subset.base, &value));
            }
            return Ok(coerced);
        }
        Ok(value)
    }
}

/// Whether the method `target` of `value` itself (`List`, `Str`, ...) answers
/// the coercion, where `coerce_value` knows only the common values.
// Cost: O(1).
fn answers_own_collection(target: &str, value: &Value) -> bool {
    let is_buffer = || {
        matches!(value.view(), ValueView::Instance { class_name, .. }
            if crate::value::buf_class_names::is_buf_like_class(class_name.as_str()))
    };
    let is_regex = || Interpreter::is_regex_like_value(value);
    match target {
        "List" | "Array" => {
            is_buffer() || crate::builtins::methods_0arg::is_infinite_range(value)
        }
        "Str" => {
            is_regex() || matches!(value.view(), ValueView::Rat(_, 0) | ValueView::FatRat(_, 0))
        }
        "Hash" => {
            is_regex()
                || crate::builtins::map_hash_coerce::is_code_or_regex(value)
                || matches!(
                    value.view(),
                    ValueView::Complex(..)
                        | ValueView::Mixin(..)
                        | ValueView::Version { .. }
                        | ValueView::Whatever
                        | ValueView::Capture { .. }
                )
        }
        _ => false,
    }
}

/// Whether `target` names an `Array[...]` or a `Hash[...]`.
// Cost: O(1).
fn is_typed_aggregate(target: &str) -> bool {
    target.ends_with(']') && (target.starts_with("Array[") || target.starts_with("Hash["))
}

/// Whether `err` says the `COERCE` method has no candidate for the value (or
/// does not exist), as opposed to an exception the method body threw.
fn coerce_method_absent(err: &RuntimeError) -> bool {
    coercion_method_absent(err, "COERCE")
}

/// Whether `err` is the default constructor refusing a positional argument.
// Cost: O(1).
fn constructor_takes_no_positional(err: &RuntimeError) -> bool {
    err.exception.as_deref().is_some_and(|ex| {
        matches!(ex.view(), ValueView::Instance { class_name, .. }
            if class_name.as_str() == "X::Constructor::Positional")
    })
}

/// [`coerce_method_absent`] for the coercion method `method`.
pub(crate) fn coercion_method_absent(err: &RuntimeError, method: &str) -> bool {
    if err.is_multi_no_match() {
        return true;
    }
    // Only the method itself being missing counts: a method the body calls that
    // does not exist (`self.new` reaching a FALLBACK that dies with
    // X::Method::NotFound for another name) is the body's own exception and
    // propagates, as on rakudo.
    if err.is_method_not_found() {
        return err.is_method_not_found_for(method);
    }
    if let Some(ex) = err.exception.as_deref()
        && let ValueView::Instance { class_name, .. } = ex.view()
    {
        // A binding failure is the coercion call's own signature rejecting the
        // value (a submethod `COERCE(Numeric:D $v)` given an Array): no
        // acceptable candidate, not an exception the body threw.
        return class_name.as_str() == "X::TypeCheck::Binding::Parameter";
    }
    false
}
