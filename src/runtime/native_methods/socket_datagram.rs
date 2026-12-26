//! `IO::Socket::Async::Datagram`: what the `Supply(:datagram)` of a UDP socket
//! emits, the data of one datagram and the address it came from (#23533).

use crate::runtime::{Interpreter, RuntimeError};
use crate::value::{Value, ValueView};
use std::collections::HashMap;
use std::net::SocketAddr;

/// The class's name in the catalogue.
pub(crate) const DATAGRAM: &str = "IO::Socket::Async::Datagram";

/// Its public attributes, in the order rakudo renders them.
pub(crate) const DATAGRAM_ATTRIBUTES: [&str; 3] = ["data", "hostname", "port"];

/// A datagram holding `data`, received from `peer`.
// Cost: O(1), besides the text of the address.
pub(super) fn make_datagram(data: Value, peer: SocketAddr) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert("data".to_string(), data);
    attrs.insert("hostname".to_string(), Value::str(peer.ip().to_string()));
    attrs.insert("port".to_string(), Value::int(i64::from(peer.port())));
    Value::make_instance(crate::sym!("IO::Socket::Async::Datagram"), attrs)
}

impl Interpreter {
    /// `Datagram.encode` / `.decode`: a copy of the datagram whose data went
    /// through the method of that name with the same arguments.
    // Cost: O(n), n = the length of the data.
    pub(crate) fn datagram_recode(
        &mut self,
        datagram: &Value,
        args: Vec<Value>,
        encode: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance { attributes, .. } = datagram.view() else {
            return None;
        };
        let mut attrs = attributes.to_map();
        let data = attrs.get("data").cloned().unwrap_or(Value::NIL);
        let is_text = matches!(data.view(), ValueView::Str(_));
        let refusal = match (encode, is_text) {
            (false, true) => Some("Cannot decode a datagram with Str data"),
            (true, false) => Some("Cannot encode a datagram with Blob data"),
            _ => None,
        };
        if let Some(message) = refusal {
            return Some(Err(RuntimeError::new(message)));
        }
        let method = if encode { "encode" } else { "decode" };
        Some(self.call_method_with_values(data, method, args).map(|data| {
            attrs.insert("data", data);
            Value::make_instance(crate::sym!("IO::Socket::Async::Datagram"), attrs)
        }))
    }
}
