//! Native constructors: numeric family (lifted from `dispatch_new_unallocated`).

use super::CtorCall;
use crate::runtime::*;

impl Interpreter {
    /// `Version`.
    pub(super) fn ctor_version(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            let arg = args.first().cloned().unwrap_or(Value::NIL);
            // `Version.new(Str() $s)`: an undefined one warns and names no part.
            let held = arg.deref_container();
            let held = held.descalarize();
            if held.is_nil() && !args.is_empty() || held.is_package_value() {
                if !held.is_nil() && !self.type_matches_value("Any", held) {
                    return Err(methods_signature_errors::builtin_type_no_match(
                        "Version", false, "new", &args,
                    ));
                }
                if !held.is_nil() && self.type_matches_value("Str", held) {
                    return Err(RuntimeError::new("Cannot unbox a type object (Str) to a str."));
                }
                self.type_object_reads_as(held, "Str")?;
                return Ok(Value::version(Vec::new(), false, false));
            }
            let text = if held.is_instance_value() {
                self.text_of_object(held)?
            } else {
                arg
            };
            Ok(Self::version_from_value(text))
    }

    /// `Duration`.
    pub(super) fn ctor_duration(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            let args = self.duration_seconds(args)?;
        if let Some(ValueView::Rat(_, 0) | ValueView::FatRat(_, 0)) = args.first().map(Value::view) {
            return Ok(RuntimeError::divide_by_zero_failure_for_method("Int"));
        }
            // Shared with the VM's native fast path (pure Rational build;
            // a bad string arg is the one fallible built-in builder).
            crate::runtime::methods_object_native_ctors_temporal::build_native_duration_value(&args)
    }

    /// The seconds `Duration.new` is given as a number: an undefined real
    /// number is refused, any other undefined value warns and counts as 0, and
    /// a value that is no number answers its `Numeric`.
    // Cost: O(1), plus the warning or the method.
    pub(crate) fn duration_seconds(&mut self, args: Vec<Value>) -> Result<Vec<Value>, RuntimeError> {
        let Some(seconds) = args.first() else {
            return Ok(args);
        };
        if !seconds.is_nil() && !seconds.is_package_value() {
            let number = seconds.deref_container();
            if number.is_numeric() {
                return Ok(args);
            }
            let number = self.call_method_with_values(number, "Numeric", vec![])?;
            Self::unhandled_failure_error(&number)?;
            // An `Instant` is its own `Numeric`.
            return Ok(vec![match number.view() {
                ValueView::Instance { .. } => {
                    self.call_method_with_values(number, "Rat", vec![])?
                }
                _ => number,
            }]);
        }
        if !seconds.is_nil() && self.type_matches_value("Real", seconds) {
            let shown = crate::value::what_type_name(seconds);
            return Err(RuntimeError::numeric_uninitialized(&shown));
        }
        Ok(vec![self.type_object_reads_as(seconds, "Numeric")?])
    }

    /// `StrDistance`.
    pub(super) fn ctor_strdistance(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            // Shared with the VM's native fast path.
            Ok(crate::runtime::methods_object_native_ctors_misc::build_native_strdistance_value(&args))
    }

    /// `utf8`, `utf16`.
    pub(super) fn ctor_utf8(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let class_name = &c.class_name;
            self.build_native_buf_value(*class_name, &args)
    }

    /// `Buf`, `buf8`, `Buf[uint8]`, `Blob`, `blob8`, `Blob[uint8]`, `buf16`, `buf32`, `buf64`, `blob16`, `blob32`, `blob64`.
    pub(super) fn ctor_buf(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let class_name = &c.class_name;
            self.build_native_buf_value(*class_name, &args)
    }

    /// `Rat`.
    pub(super) fn ctor_rat(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            // Shared with the VM's native fast path (pure component build).
            Ok(crate::runtime::methods_object_native_ctors_buf_num::build_native_rat_value(&args))
    }

    /// `FatRat`.
    pub(super) fn ctor_fatrat(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            // Shared with the VM's native fast path.
            Ok(crate::runtime::methods_object_native_ctors_buf_num::build_native_fatrat_value(&args))
    }

    /// `Complex`.
    pub(super) fn ctor_complex(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            // Shared with the VM's native fast path (pure component build).
            // An object that does `Real` is the number it bridges to.
            let args = args
                .into_iter()
                .map(|arg| {
                    if arg.is_instance_value() {
                        self.coerce_numeric_bridge_value(arg)
                    } else {
                        Ok(arg)
                    }
                })
                .collect::<Result<Vec<_>, _>>()?;
            Ok(crate::runtime::methods_object_native_ctors_buf_num::build_native_complex_value(&args))
    }
}
