//! The exception a `use` raises while its unit compiles (#22484).

use super::*;

impl Interpreter {
    /// `err`, raised while a `use` loaded or imported its module, as the
    /// compile-time error it is in rakudo, where every `use` runs while its
    /// unit compiles: its exception does `X::Comp` (`X::AdHoc+{X::Comp}` for
    /// a `die` in the module's mainline or its `sub EXPORT`). One that already
    /// does `X::Comp`, a control exception and an error with no exception to
    /// carry the role are kept as they are.
    // Cost: O(1) besides the role mixin.
    pub(crate) fn use_error_as_compile_time(&mut self, mut err: RuntimeError) -> RuntimeError {
        if err.code().is_some() {
            return err;
        }
        let exception = err.exception_value();
        if !matches!(exception.view(), ValueView::Instance { .. })
            || !self.type_matches_value("Exception", &exception)
            || self.type_matches_value("X::Comp", &exception)
            || self.type_matches_value("X::Control", &exception)
        {
            return err;
        }
        let comp = Value::package(crate::sym!("X::Comp"));
        if let Ok(mixed) = self.eval_does_values(exception, comp) {
            err.exception = Some(Box::new(mixed));
        }
        err
    }

    /// A bind the compiler of an `EVAL` refused, or a method it saw twice, or a
    /// placeholder in a method, or a worry about a Whatever under `use fatal`,
    /// as the compile error it is: rakudo throws `X::Bind::Rebind+{X::Comp}`,
    /// with the position on the role. Classes that do `X::Comp` themselves,
    /// and every other error, are kept as they are.
    // Cost: O(1) besides the role mixin.
    pub(super) fn refusal_as_compile_time(&mut self, err: &mut RuntimeError) {
        let Some(exception) = err.exception.as_deref() else {
            return;
        };
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = exception.view()
        else {
            return;
        };
        if !matches!(
            class_name.as_str(),
            "X::Bind"
                | "X::Bind::Rebind"
                | "X::Method::Duplicate"
                | "X::Whatever::ShortCircuit"
                | "X::WhateverCode::SmartMatch::LHS"
        ) && !(class_name == crate::sym!("X::AdHoc")
            && attributes.as_map().contains_key("placeholder"))
        {
            return;
        }
        attributes.store_through_container("is-compile-time", Value::TRUE);
        let file = attributes.as_map().get("filename").cloned();
        let exception = exception.clone();
        let comp = Value::package(crate::sym!("X::Comp"));
        if let Ok(mixed) = self.eval_does_values(exception.clone(), comp)
            && self
                .set_comp_role_position(&exception, &mixed, file.as_ref())
                .is_ok()
        {
            err.exception = Some(Box::new(mixed));
        }
    }
}
