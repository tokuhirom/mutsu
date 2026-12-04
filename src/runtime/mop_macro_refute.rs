//! The refutation of a MOP macro's call form with other than one argument
//! (`compiler/mop_macro_call.rs`).

use super::*;

impl Interpreter {
    /// `WHAT()`, `DEFINITE(1, 2)`, ...: rakudo's setting declares each as
    /// `sub NAME(Mu \x)`, so the call can never bind. The error is rakudo's
    /// `X::TypeCheck::Argument`, naming the arguments' types.
    // Cost: O(a), a = arguments.
    pub(super) fn mop_macro_call_refuted(name: &str, args: &[Value]) -> RuntimeError {
        let types: Vec<&str> = args
            .iter()
            .map(crate::runtime::utils::value_type_name)
            .collect();
        let message = format!(
            "Calling {name}({}) will never work with declared signature (Mu \\x)",
            types.join(", ")
        );
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("message".to_string(), Value::str(message.clone()));
        let exception = Value::make_instance(Symbol::intern("X::TypeCheck::Argument"), attrs);
        let mut err = RuntimeError::new(format!("X::TypeCheck::Argument: {message}"));
        err.exception = Some(Box::new(exception));
        err
    }
}
