//! A type object given to a built-in that only one class has in this form:
//! the paths of `IO::Path`, `Match.replace-with`, `Blob.decode`, the counts of
//! a `BagHash`, and `log`/`atan2`/`roots` of an invocant that is no `Real`
//! (#25189).
//!
//! Each reads the argument with a coercion of its own, so the type warns and
//! stands for `""` or `0`, or is refused as the parameter refuses it. Measured
//! against rakudo 2026.11.

use super::Interpreter;
use crate::runtime::methods_signature_errors::builtin_method_no_match;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

/// Whether [`Interpreter::receiver_type_object_argument`] may know `method`.
// Cost: O(1).
pub(super) fn may_read(method: Symbol) -> bool {
    crate::sym_in!(
        method,
        "add"
            | "child"
            | "sibling"
            | "relative"
            | "absolute"
            | "replace-with"
            | "decode"
            | "in-timezone"
            | "grab"
            | "grabpairs"
            | "log"
            | "atan2"
            | "roots"
            | "sort"
            | "unpolar"
    )
}

impl Interpreter {
    /// Instant.from-posix reads the seconds twice, for the whole second
    /// and its fraction. Undefined Cool values warn at both reads.
    // Cost: O(a), a = arguments, plus two numeric conversions.
    pub(super) fn undefined_posix_seconds(&mut self, args: &[Value]) -> Result<Option<Vec<Value>>, RuntimeError> {
        let mut positional = args.iter().enumerate().filter(|(_, v)| !v.is_string_pair_value());
        let Some((at, seconds)) = positional.next() else { return Ok(None) };
        if let Some((_, prefer)) = positional.next()
            && (!matches!(prefer.deref_container().view(), ValueView::Bool(_)) || positional.next().is_some())
        {
            return Ok(None);
        }
        let seconds = seconds.deref_container();
        let seconds = seconds.descalarize();
        if let ValueView::Package(name) = seconds.view() {
            if matches!(name.as_str(), "Mu" | "Any" | "Int" | "Num" | "Rat" | "FatRat") {
                return Ok(None);
            }
            if !self.type_matches_value("Cool", seconds) {
                return Err(RuntimeError::meta_method_not_found("floor", name.as_str()));
            }
            if self.type_matches_value("Int", seconds) {
                return Err(RuntimeError::parameter_invalid_concreteness(
                    "Int", name.as_str(), "floor", "self", true, true,
                ));
            }
        } else if !seconds.is_nil() {
            return Ok(None);
        }
        let mut read = args.to_vec();
        self.type_object_reads_as(seconds, "Numeric")?;
        read[at] = self.type_object_reads_as(seconds, "Numeric")?;
        Ok(Some(read))
    }

    /// The value the type object `arg`, positional argument `nth` of the
    /// built-in `method` of `target`, stands for. `None` when the call is none
    /// of the ones this file is about.
    // Cost: O(1) type checks, plus the warning and the methods of a class of
    // the program.
    pub(super) fn receiver_type_object_argument(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
        nth: usize,
        arg: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        // `Any:U.sort` is refused by the caller.
        if !may_read(method) || crate::sym_in!(method, "sort") {
            return None;
        }
        let nil = arg.is_nil();
        let of_any = nil || self.type_matches_value("Any", arg);
        if crate::sym_in!(method, "add") {
            return Self::is_io_path_value(target).then(|| self.type_object_reads_as(arg, "Str"));
        }
        if nth > 0 {
            return None;
        }
        let refused = |interp: &mut Self, parameter: &str, wanted: &str| {
            Some(Err(interp.typecheck_binding_parameter_failure(
                parameter, wanted, arg,
            )))
        };
        let no_candidate = || Some(Err(builtin_method_no_match(target, method.as_str(), args)));
        let is_text = |interp: &mut Self| !nil && interp.type_matches_value("Str", arg);
        let unboxed = || Some(Err(RuntimeError::new("Cannot unbox a type object (Str) to a str.")));
        if crate::sym_in!(method, "child" | "sibling" | "relative" | "absolute") {
            if !Self::is_io_path_value(target) {
                return None;
            }
            return match method.as_str() {
                "child" if !of_any => refused(self, "child", "Any"),
                "child" => Some(self.type_object_reads_as(arg, "Str")),
                "sibling" if !of_any => refused(self, "sibling", "Str(Any)"),
                "sibling" if is_text(self) => unboxed(),
                "sibling" => Some(self.type_object_reads_as(arg, "Str")),
                "relative" if !of_any => refused(self, "$CWD", "Any"),
                "relative" if is_text(self) => unboxed(),
                "relative" => {
                    // `Nil` leaves the parameter `Any`.
                    let shown = if nil {
                        "Any".to_string()
                    } else {
                        crate::value::what_type_name(arg)
                    };
                    Some(self.warn_type_object_string_context_named(&shown, Some("$base"), false))
                }
                _ if !of_any => no_candidate(),
                _ => Some(Ok(Value::str_from(""))),
            };
        }
        if crate::sym_in!(method, "replace-with") {
            if !target.is_match_instance() {
                return None;
            }
            if !of_any {
                return refused(self, "$replacement", "Str(Any)");
            }
            return Some(self.type_object_reads_as(arg, "Str"));
        }
        if crate::sym_in!(method, "decode") {
            if !Self::is_buf_value(target) {
                return None;
            }
            if !of_any {
                return no_candidate();
            }
            return Some(Ok(Value::str_from("utf-8")));
        }
        if crate::sym_in!(method, "grab" | "grabpairs") {
            if !super::quanthash_elem_ref::is_mutable_quanthash(target) {
                return None;
            }
            if !of_any {
                return if crate::sym_in!(method, "grabpairs") {
                    no_candidate()
                } else {
                    None
                };
            }
            if !nil && self.type_matches_value("Real", arg) {
                return None;
            }
            return Some(self.type_object_reads_as(arg, "Numeric"));
        }
        if crate::sym_in!(method, "in-timezone") {
            if !nil && !self.type_matches_value("Cool", arg) {
                return refused(self, "$timezone", "Int(Cool)");
            }
            return Some(self.type_object_as_int(arg));
        }
        if crate::sym_in!(method, "roots") {
            if !self.type_matches_value("Complex", target) {
                return None;
            }
            if !of_any {
                return refused(self, "$n", "Int(Any)");
            }
            return Some(self.type_object_as_int(arg));
        }
        // `Cool.log($base)`, `Cool.atan2($x)` and `Cool.unpolar($angle)` call the argument's `Numeric`.
        if self.type_matches_value("Numeric", target) {
            return None;
        }
        if !of_any {
            return match method.as_str() {
                "atan2" => refused(self, "$y", "Any"),
                "unpolar" => refused(self, "$n", "Any"),
                _ => no_candidate(),
            };
        }
        Some(self.type_object_reads_as(arg, "Numeric"))
    }

    /// The type object `arg` bound to an `Int()` parameter whose value is
    /// compared.
    // Cost: O(1) type checks, plus the warning or a method of the program.
    fn type_object_as_int(&mut self, arg: &Value) -> Result<Value, RuntimeError> {
        if arg.is_nil() {
            return self.type_object_reads_as(arg, "Int");
        }
        let shown = crate::value::what_type_name(arg);
        if self.type_matches_value("Int", arg) {
            return Err(RuntimeError::numeric_uninitialized(&shown));
        }
        if matches!(shown.as_str(), "Str" | "Num" | "Rat" | "FatRat" | "Complex") {
            return Err(RuntimeError::new(format!(
                "Cannot create an Int from a '{shown}' type object"
            )));
        }
        self.type_object_reads_as(arg, "Int")
    }
}
