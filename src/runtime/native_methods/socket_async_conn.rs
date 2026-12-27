use crate::runtime::*;

use super::socket_async_args::{closed_socket, positionals};
use super::state::*;
use crate::value::AttrMap;

impl Interpreter {


    /// `IO::Socket::Async.native-descriptor`: the OS-level file descriptor of
    /// the underlying TCP stream, used by NativeCall consumers
    /// (Cro::TCP::NoDelay's setsockopt); -1 when there is none.
    // Cost: O(1).
    pub(crate) fn async_socket_native_descriptor(attributes: &AttrMap) -> Value {
        #[cfg(unix)]
        if let Some(id) = async_conn_id(attributes)
            && let Some(stream) = get_tcp_stream(id)
            && let Ok(s) = stream.lock()
        {
            use std::os::unix::io::AsRawFd;
            return Value::int(s.as_raw_fd() as i64);
        }
        #[cfg(not(unix))]
        let _ = attributes;
        Value::int(-1)
    }

    /// `IO::Socket::Async.close`: `True`, also when it was closed before.
    // Cost: O(1), plus O(s) for a UDP socket, s = its supplies.
    pub(crate) fn async_socket_close(&mut self, attributes: &AttrMap) -> Value {
        if async_socket_is_udp(attributes) {
            self.udp_socket_close(attributes);
        } else if let Some(id) = async_conn_id(attributes) {
            if let Some(stream) = get_tcp_stream(id)
                && let Ok(s) = stream.lock()
            {
                let _ = s.shutdown(std::net::Shutdown::Both);
            }
            remove_tcp_stream(id);
        }
        Value::TRUE
    }

    /// `IO::Socket::Async.Supply(:bin, :enc)`: what the socket receives.
    // Cost: O(1) to set up; the reads run on a worker.
    pub(crate) fn async_socket_supply(
        &mut self,
        attributes: &AttrMap,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if async_socket_is_udp(attributes) {
            return self.udp_socket_supply(attributes, args);
        }
        self.async_socket_supply_real_tcp(async_conn_id(attributes), args, attributes)
    }

    /// `IO::Socket::Async.write($buf)` / `.print($str)` on a TCP connection.
    // Cost: O(n), n = bytes sent.
    pub(crate) fn async_socket_send(
        &mut self,
        attributes: &AttrMap,
        args: &[Value],
        text: bool,
    ) -> Result<Value, RuntimeError> {
        if async_socket_is_udp(attributes) {
            return Err(RuntimeError::new(
                "Cannot write bytes asynchronously to this kind of handle",
            ));
        }
        let given = positionals(args, 1, 0)?;
        let bytes = if text {
            let text = self.render_str_value_checked(&given[0])?;
            // `.print` encodes with the socket's `:enc`, so a latin-1 socket
            // puts one byte per codepoint on the wire rather than UTF-8.
            self.encode_with_encoding(&text, &socket_encoding(args, attributes))?
        } else {
            self.async_blob_bytes(&given[0])?
        };
        let promise = SharedPromise::new();
        match write_to_stream(async_conn_id(attributes), &bytes) {
            // The promise is kept with the number of bytes sent.
            Ok(()) => promise.keep(Value::int(bytes.len() as i64), String::new(), String::new()),
            Err(e) => promise.break_with(e.exception_value(), String::new(), String::new()),
        }
        Ok(Value::promise(promise))
    }

    fn async_socket_supply_real_tcp(
        &mut self,
        conn_id: Option<u64>,
        args: &[Value],
        attributes: &AttrMap,
    ) -> Result<Value, RuntimeError> {
        let id = conn_id.ok_or_else(|| RuntimeError::new("Missing async conn-id"))?;
        // `.Supply(:bin)` must emit `Buf[uint8]` chunks (raw bytes), not decoded
        // `Str`. This is the exact point HTTP::Server::Tiny's handler needs: it
        // feeds the emitted value to `parse-http-request`, which expects a Blob.
        let is_bin = crate::runtime::call_helpers::named_bool(args, "bin");
        let enc = socket_encoding(args, attributes);
        let supply_id = next_supply_id();
        let (tx, rx) = super::supply_channel::supply_event_channel();
        // A connection's read Supply is NOT a broadcast point: rakudo hands
        // each incoming chunk to exactly one of its taps (measured 2026-09-07
        // against v2026.07 -- tapping `$conn.Supply` twice gives one tap the
        // bytes and the other nothing, with the winner varying between runs).
        // Mark it exclusive so `take_supply_channel` keeps handing the whole
        // stream to the first consumer instead of fanning out (ADR-0074).
        rx.mark_exclusive();
        if let Ok(mut map) = supply_channel_map().lock() {
            map.insert(supply_id, rx);
        }
        // Read the connection into the Supply (see `socket_reader`). One that
        // is closed has nothing to read: its Supply is done.
        let Some(stream) = get_tcp_stream(id) else {
            let _ = tx.send(super::SupplyEvent::Done);
            return Ok(channel_supply(supply_id));
        };
        {
            let reader = super::socket_reader::SocketReader::new(stream, tx, is_bin, enc);
            // A refused reader thread (#9401) is a catchable X::AdHoc.
            if let Err(e) = super::socket_reader::start_socket_reader(reader) {
                discard_supply_channel(supply_id);
                return Err(e);
            }
        }
        Ok(channel_supply(supply_id))
    }
}

/// Send `bytes` over the connection `conn_id`.
// Cost: O(n), n = bytes.
fn write_to_stream(conn_id: Option<u64>, bytes: &[u8]) -> Result<(), RuntimeError> {
    use std::io::Write;
    let stream = conn_id.and_then(get_tcp_stream).ok_or_else(closed_socket)?;
    if bytes.is_empty() {
        return Ok(());
    }
    let mut stream = stream
        .lock()
        .map_err(|_| RuntimeError::new("Failed to lock TCP stream"))?;
    stream
        .write_all(bytes)
        .and_then(|()| stream.flush())
        .map_err(|e| RuntimeError::new(crate::runtime::native_io::fs_errors::libuv_text(&e)))
}

/// The live Supply of the event channel `supply_id`.
// Cost: O(1).
pub(super) fn channel_supply(supply_id: u64) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert("values".to_string(), Value::array(Vec::new()));
    attrs.insert("taps".to_string(), Value::array(Vec::new()));
    attrs.insert("live".to_string(), Value::TRUE);
    attrs.insert("supply_id".to_string(), Value::int(supply_id as i64));
    Value::make_instance(crate::sym!("Supply"), attrs)
}

/// The id of a TCP connection's stream, `None` for a UDP socket.
// Cost: O(1).
fn async_conn_id(attributes: &AttrMap) -> Option<u64> {
    attributes
        .get("conn-id")
        .and_then(|v| v.as_int().map(|i| i as u64))
}

/// Whether an `IO::Socket::Async` receiver is a UDP socket (made by
/// `bind-udp` / `udp`).
// Cost: O(1).
pub(crate) fn async_socket_is_udp(attributes: &AttrMap) -> bool {
    attributes.get("is-udp").and_then(Value::as_bool) == Some(true)
}

/// The socket's text encoding: `.Supply(:enc(...))` / `.print(:enc(...))`
/// wins over the `:enc` the socket was created with, which defaults to
/// UTF-8.
pub(super) fn socket_encoding(args: &[Value], attributes: &AttrMap) -> String {
    crate::runtime::call_helpers::named_value(args, "enc")
        .map(|v| v.to_string_value())
        .or_else(|| attributes.get("enc").map(Value::to_string_value))
        .unwrap_or_else(|| "utf8".to_string())
        .to_lowercase()
}
