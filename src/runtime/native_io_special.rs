use super::*;
use crate::value::AttrMap;
use std::collections::HashMap;

impl Interpreter {

    /// Handle method dispatch on IO::Special instances: `new` is the
    /// constructor; every other method `IO::Special` declares is a row of the
    /// method table, reached through its owner (ADR-11276 §9.22).
    // Cost: O(1) to find the row, plus the handler's own cost.
    pub(super) fn native_io_special(
        &mut self,
        attributes: &AttrMap,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // `Mu.perl` is `self.raku`.
        // `new` is the constructor below, not `Mu.new`'s late row, which
        // answers the receiver's MRO walk (§9.141).
        if method != "new"
            && let Some(result) = crate::builtins::method_table::invoke_owner(
            self,
            &["IO::Special", "Mu"],
            method,
            &args,
            || Value::make_instance(crate::sym!("IO::Special"), attributes.clone()),
        ) {
            return result;
        }
        match method {
            "new" => {
                // IO::Special.new("<STDOUT>")
                if let Some(arg) = args.first() {
                    let w = arg.to_string_value();
                    let mut new_attrs = HashMap::new();
                    new_attrs.insert("what".to_string(), Value::str(w));
                    Ok(Value::make_instance(
                        crate::sym!("IO::Special"),
                        new_attrs,
                    ))
                } else {
                    Err(RuntimeError::new(
                        "IO::Special.new requires a string argument",
                    ))
                }
            }
            "isa" if args.len() == 1 => {
                let special =
                    Value::make_instance(crate::sym!("IO::Special"), attributes.clone());
                let isa = self.types.mu_isa_late(&special, &args[0]);
                Ok(isa.unwrap_or(Value::FALSE))
            }
            "Bool" => Ok(Value::TRUE),
            "defined" => Ok(Value::TRUE),
            _ => Err(RuntimeError::new(format!(
                "No native method '{}' on IO::Special",
                method
            ))),
        }
    }
}

/// Create an IO::Special instance for standard handles (STDIN, STDOUT, STDERR).
pub(super) fn make_io_special_instance(name: &str) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert("what".to_string(), Value::str(format!("<{}>", name)));
    Value::make_instance(crate::sym!("IO::Special"), attrs)
}
