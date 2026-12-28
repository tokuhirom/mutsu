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
            Ok(Self::version_from_value(arg))
    }

    /// `Duration`.
    pub(super) fn ctor_duration(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            // Shared with the VM's native fast path (pure Rational build;
            // a bad string arg is the one fallible built-in builder).
            crate::runtime::methods_object_native_ctors_temporal::build_native_duration_value(&args)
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
            Ok(crate::runtime::methods_object_native_ctors_buf_num::build_native_complex_value(&args))
    }
}
