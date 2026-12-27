//! The arguments of `IO::Socket::Async`'s methods: what each accepts.

use crate::runtime::types::arity_message::{too_few_positionals, too_many_positionals};
use crate::runtime::utils::typecheck_binding_parameter_where;
use crate::runtime::{Interpreter, RuntimeError};
use crate::value::{Value, ValueView};

/// Refuse a call with other than `n` positional arguments, or up to `more`
/// optional ones above them, and answer those there are.
// Cost: O(a), a = arguments.
pub(crate) fn positionals(
    args: &[Value],
    n: usize,
    more: usize,
) -> Result<Vec<Value>, RuntimeError> {
    let given: Vec<Value> = args
        .iter()
        .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
        .cloned()
        .collect();
    // The messages count the invocant.
    let (min, max, got) = (n + 1, n + more + 1, given.len() + 1);
    if got < min {
        return Err(RuntimeError::new(too_few_positionals(min, Some(max), got)));
    }
    if got > max {
        return Err(RuntimeError::new(too_many_positionals(min, max, got)));
    }
    Ok(given)
}

impl Interpreter {
    /// The parameters `Str() $host, Int() $port where 0..65535`, the first two
    /// of `given`.
    // Cost: O(n), n = length of the host's text.
    pub(crate) fn async_host_and_port(
        &mut self,
        given: &[Value],
    ) -> Result<(String, u16), RuntimeError> {
        let host = self.render_str_value_checked(&given[0])?;
        let port = if self.type_matches_value("Int", &given[1]) {
            given[1].clone()
        } else {
            self.call_method_with_values(given[1].clone(), "Int", Vec::new())?
        };
        let number = port.as_int().and_then(|n| u16::try_from(n).ok());
        match number {
            Some(number) => Ok((host, number)),
            None => Err(typecheck_binding_parameter_where("$port", &port)),
        }
    }

    /// The bytes of the parameter `Blob $b`.
    // Cost: O(n), n = bytes.
    pub(crate) fn async_blob_bytes(&mut self, value: &Value) -> Result<Vec<u8>, RuntimeError> {
        if !self.type_matches_value("Blob", value) {
            return Err(self.typecheck_binding_parameter_failure("$b", "Blob", value));
        }
        Ok(super::socket_helpers::extract_bytes(value).unwrap_or_default())
    }
}

/// The error of a send over a socket that is closed.
// Cost: O(1).
pub(crate) fn closed_socket() -> RuntimeError {
    RuntimeError::new("Cannot write to a closed socket")
}
