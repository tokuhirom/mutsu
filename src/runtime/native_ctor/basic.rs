//! Native constructors: basic value types (`Int`, `Str`, allomorphs, ...).

use super::CtorCall;
use crate::runtime::*;

impl Interpreter {
    /// `Int`.
    pub(super) fn ctor_int(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        crate::runtime::methods_object_native_ctors_buf_num::build_native_int_value(self, &args)
    }

    /// `Num`.
    pub(super) fn ctor_num(
        &mut self,
        _c: &CtorCall<'_>,
        mut args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        args.retain(|arg| !arg.is_string_pair_value());
        // `Num.new(\value)` stores `value.Num`.
        if let Some(arg) = args.first_mut()
            && crate::runtime::to_float_value(arg).is_none()
        {
            let num = self.call_method_with_values(arg.clone(), "Num", vec![])?;
            *arg = Self::sink_failure_to_error(num)?;
        }
        crate::runtime::methods_object_native_ctors_buf_num::build_native_num_value(&args)
    }

    /// `Str`: the text of `:value`, or the empty string.
    /// `Bool` is intentionally not here: it is an enum, so `Bool.new` errors in
    /// `dispatch_new` before the basic-type arm.
    pub(super) fn ctor_str(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let value = args.iter().rev().find_map(|arg| match arg.view() {
            ValueView::Pair(key, value) if key == "value" => Some(value.to_str_context()),
            _ => None,
        });
        Ok(Value::str(value.unwrap_or_default()))
    }

    /// `IntStr`, `NumStr`, `RatStr`, `ComplexStr`: `.new(numeric, string)` is
    /// pure data assembly (a numeric value mixed with a `Str` override).
    pub(super) fn ctor_allomorph(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        crate::runtime::methods_object_native_ctors_misc::build_native_allomorph_value(c.class_name.as_str(), &args)
    }

    /// `ObjAt`, `ValueObjAt`: stores the stringified first positional as `WHICH`.
    pub(super) fn ctor_objat(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        crate::runtime::methods_object_native_ctors_misc::build_native_objat_value(c.class_name, &args)
    }

    /// `Failure` (reads `$!` / the MRO).
    pub(super) fn ctor_failure(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.build_native_failure_value(&args)
    }

    /// `Capture.new` is named-only (`Mu.new`). Its build
    /// signature is `:@list, :%hash`, so a `list`/`hash` named arg populates the
    /// Capture's positional/named parts; every other named arg is dropped (bless
    /// ignores unknown attributes), yielding an empty `\()`.
    // Cost: O(a + p + n), a = arguments, p = positional items, n = named entries.
    pub(super) fn ctor_capture(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let mut positional = Vec::new();
        let mut named = ValueMap::default();
        for a in &args {
            if let ValueView::Pair(k, v) = a.view() {
                let v = v.deref_container().deitemize_for_sigil_bind();
                match k.as_str() {
                    "list" => positional = Self::value_to_list(&v),
                    "hash" => {
                        if let ValueView::Hash(h) = v.view() {
                            for (hk, hv) in h.iter() {
                                named.insert(hk.clone(), hv.clone());
                            }
                        }
                    }
                    _ => {}
                }
            }
        }
        Ok(Value::capture(positional, named))
    }
}
