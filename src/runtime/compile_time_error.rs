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
        if err.is_unsatisfied_dependency() || err.code().is_some() {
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
        let comp = Value::package(Symbol::intern("X::Comp"));
        if let Ok(mixed) = self.eval_does_values(exception, comp) {
            err.exception = Some(Box::new(mixed));
        }
        err
    }
}
