use super::*;
use crate::value::ValueView;

impl Interpreter {
    /// The container-type coercion calls `Array(...)` / `List(...)` / `Hash(...)` /
    /// `Seq(...)` (several arguments are the elements of a `Seq`, one argument is
    /// `x.Seq`).
    /// Each argument becomes one element (Raku does not deep-flatten these:
    /// `Array((1,2), 3).elems` is 2), so the args list is materialized directly.
    /// A lone argument instead coerces like the method form (`List(x)` is
    /// `x.List`), per the single-argument rule.
    // Cost: O(n), n = elements of the result (one argument: as its `.List` / `.Array`).
    pub(super) fn builtin_container_coerce(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // `Seq()` is the coercion type term `Seq(Any)`; a lone argument is its
        // `.Seq`; several arguments are the elements of a fresh Seq.
        if name == "Seq" {
            return match args {
                [] => Ok(Value::package(crate::sym!("Seq(Any)"))),
                [only] => {
                    if self.type_matches_value("Seq", only.descalarize()) {
                        Ok(only.descalarize().clone())
                    } else {
                        self.call_method_with_values(only.clone(), "Seq", vec![])
                    }
                }
                _ => Ok(Value::seq(args.to_vec())),
            };
        }
        // A lone argument follows the single-argument rule: `List(x)` and
        // `Array(x)` coerce it like the method form (`x.List` / `x.Array`), so
        // an Iterable -- itemized or not -- contributes its elements
        // (`List((1, 2))` is `(1 2)`, #11299).
        // A value already of the target type is returned as is, like any
        // coercion type (`List([1, 2])` stays the Array `[1 2]`).
        if args.len() == 1 && matches!(name, "Array" | "List") {
            if self.type_matches_value(name, args[0].descalarize()) {
                return Ok(args[0].descalarize().clone());
            }
            return self.call_method_with_values(args[0].clone(), name, vec![]);
        }
        // So is a Hash (`Hash(%h)` is `%h` itself).
        if let [only] = args
            && name == "Hash"
            && self.type_matches_value("Hash", only.descalarize())
        {
            return Ok(only.descalarize().clone());
        }
        // These have a `Hash` of their own.
        if let [only] = args
            && name == "Hash"
            && (only.is_match_instance()
                || matches!(
                    only.descalarize().view(),
                    ValueView::Set(..)
                        | ValueView::Bag(..)
                        | ValueView::Mix(..)
                        | ValueView::Capture { .. }
                ))
        {
            return self.call_method_with_values(only.descalarize().clone(), "Hash", vec![]);
        }
        // `Hash(...)` consumes its arguments in list context, so an Array or
        // List supplied as the sole argument contributes its elements. This
        // is what makes `Hash(@pairs)` and `Hash(do for ...)` useful for the
        // common list-of-Pairs construction. Several `Array(...)` / `List(...)`
        // arguments keep one element each (`Array(1, (2, 3))` is `[1 (2 3)]`).
        let items: Vec<Value> = if name == "Hash" {
            args.iter().flat_map(Self::value_to_list).collect()
        } else {
            args.to_vec()
        };
        Ok(match name {
            "Array" => Value::real_array(items),
            "List" => Value::array(items),
            "Hash" => self.build_hash_from_items_warning(items)?,
            _ => Value::real_array(items),
        })
    }

    /// Build a Map from call-position arguments. Unlike Hash(...), the
    /// immutable map constructor keeps its values unitemized, so share the
    /// same flattening and metadata-aware implementation as Map.new(...).
    pub(crate) fn builtin_map_coerce(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.is_empty() {
            return Ok(Value::package(crate::sym!("Map(Any)")));
        }
        // `Map($list)` and `Map(set("a"))` read the entries as `.Map` does;
        // `Map.new` takes either as one item.
        if let [arg] = args {
            let given = arg.deref_container();
            let in_item = match given.view() {
                ValueView::Scalar(held) => matches!(held.view(), ValueView::Array(..)),
                ValueView::Array(_, kind) => arg.is_container_ref() || kind.is_itemized(),
                _ => false,
            };
            if in_item || given.is_quanthash() {
                return self.map_of_assigned(given);
            }
        }
        self.try_native_hash_construct(crate::sym!("Map"), &None, args)
    }

    // Cost: O(1) dispatch plus the delegated method's cost (`Int(x)` is `x.Int`).
    pub(super) fn builtin_coerce(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let Some(value) = args.first().cloned() else {
            // `Int()` with no args is a coercion type term `Int(Any)`, not a call.
            return Ok(Value::package(Symbol::intern(&format!("{name}(Any)"))));
        };
        if is_buf_coercer(name) {
            // A buffer already of the target type is the coercion's result
            // itself, as for any coercion type (`Blob($utf8)` is `$utf8`).
            if args.len() == 1 && self.buf_coercion_keeps(name, &value) {
                return Ok(value);
            }
            return self.build_native_buf_value(Symbol::intern(name), args);
        }
        // Several arguments are one List to coerce (`Int(3, 4)` is 2).
        let value = match args {
            [_] => value,
            _ if name == "Uni" => value,
            _ => Value::array(args.to_vec()),
        };
        let coerced = match name {
            // `Rat($x)` / `FatRat($x)` / `Complex($x)` delegate to the method
            // form (`$x.Rat` …), which carries the full native coercion logic
            // incl. Failure semantics for invalid strings (JSON::Unmarshal's
            // `multi _unmarshal(Any:D $json, Rat) { Rat($json) }`).
            // `Real($x)` / `Numeric($x)` likewise delegate to the method form
            // (`$x.Real` / `$x.Numeric`), which handles every numeric variant
            // and string parsing with Failure semantics.
            //
            // `Int($x)` / `Num($x)` do the same, so a List or Seq numifies to
            // its element count (`Int((1, 2))` is 2, #11299).
            // A value already of the target type is returned unchanged, as a
            // coercion type does (`Int(True)` is `True`).
            "Int" | "Num" | "Rat" | "FatRat" | "Complex" | "Real" | "Numeric" => {
                if self.type_matches_value(name, &value) {
                    return Ok(value);
                }
                let result = self.call_method_with_values(value.clone(), name, vec![]);
                // An object without the method is no value of the type at all.
                if let Err(err) = &result
                    && matches!(name, "Rat" | "FatRat" | "Complex" | "Real" | "Numeric")
                    && (err.is_method_not_found_for(name)
                        || !value.is_instance_value() && is_no_match_for(err, name, &value)
                        || value.is_instance_value()
                            && matches!(name, "Real" | "Numeric")
                            && self.require_instance_number(&value, name).is_err())
                {
                    return Err(super::types::coerce_impossible_error(name, &value));
                }
                return self.settle_native_warning(result);
            }
            // An allomorph is a Str already.
            "Str" if matches!(value.view(), ValueView::Mixin(..))
                && self.type_matches_value("Str", &value) =>
            {
                value
            }
            "Str" => {
                let result = self.call_method_with_values(value, "Str", vec![]);
                self.settle_native_warning(result)?
            }
            "Bool" => match self.truth_by_own_defined(&value) {
                Some(truth) => Value::truth(truth?),
                None => Value::truth(self.eval_truthy_result(&value)?),
            },
            "Uni" => {
                // `Uni(65, 66)`: one codepoint an argument.
                crate::runtime::methods_object_native_ctors_buf_num::build_native_uni_value(args)?
            }
            _ => Value::NIL,
        };
        Ok(coerced)
    }
}

/// Whether `err` says that the method `name` of `value` itself, not of
/// something it asked, has no candidate.
// Cost: O(n), n = length of the message.
fn is_no_match_for(err: &RuntimeError, name: &str, value: &Value) -> bool {
    err.is_multi_no_match()
        && err.message.starts_with(&format!(
            "Cannot resolve caller {name}({}:",
            crate::runtime::types::diagnostic_type_name(value)
        ))
}

/// Whether `name` is a core type whose call has an arm of its own in
/// `call_function_arms`.
// Cost: O(n), n = name length.
pub(super) fn is_core_coercer(name: &str) -> bool {
    matches!(
        name,
        "Int" | "Num" | "Str" | "Bool" | "Uni" | "Rat" | "FatRat" | "Complex" | "Real"
            | "Numeric" | "IO" | "Array" | "List" | "Hash" | "Seq" | "Map" | "Slip"
            | "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash"
    ) || is_buf_coercer(name)
}

/// Whether calling the type `name` coerces to a buffer: `Buf`, `Blob`, their
/// short sized names, or a parameterization (`Buf[uint8]`, `Blob[int16]`).
// Cost: O(n), n = name length.
pub(super) fn is_buf_coercer(name: &str) -> bool {
    matches!(
        name,
        "Buf"
            | "Blob"
            | "buf8"
            | "buf16"
            | "buf32"
            | "buf64"
            | "blob8"
            | "blob16"
            | "blob32"
            | "blob64"
    ) || ["Buf[", "Blob["]
        .iter()
        .any(|p| name.starts_with(p) && name.ends_with(']'))
}

impl Interpreter {
    /// Whether coercing `value` to the buffer type `name` answers `value`
    /// itself: it already is one. A parameterized target is compared by
    /// its element type (`Blob[uint8]` keeps a `utf8` or a `Buf[uint8]`),
    /// since a plain `Blob` value is not a `Blob[uint8]` (rakudo builds a
    /// new one there).
    // Cost: O(n), n = type-name length.
    fn buf_coercion_keeps(&mut self, name: &str, value: &Value) -> bool {
        use crate::runtime::utils::normalize_buf_type_name;
        if matches!(name, "Buf" | "Blob") {
            return self.type_matches_value(name, value);
        }
        let ValueView::Instance { class_name, .. } = value.view() else {
            return false;
        };
        let target = normalize_buf_type_name(name);
        let own = normalize_buf_type_name(class_name.as_str());
        own == target
            || target
                .strip_prefix("Blob")
                .is_some_and(|param| own.strip_prefix("Buf") == Some(param) && param.starts_with('['))
    }
}
