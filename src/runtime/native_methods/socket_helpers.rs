use crate::grapheme_break::UnicodeSegmentation;
use crate::runtime::*;

/// The most bytes one read from a socket asks for.
const SOCKET_CHUNK: usize = 65535;

/// What a read from a socket found.
pub(in crate::runtime) enum SocketRead {
    /// Bytes, now in the handle's `read_ahead`.
    Bytes,
    /// The other end has closed.
    End,
    /// Nothing has arrived, and the read was not to wait.
    NothingYet,
}

impl IoHandleState {
    /// Read up to `limit` bytes from the socket into `read_ahead`, waiting for
    /// the first one when `wait` is set. The outer error is a handle with no
    /// connection.
    // Cost: O(n), n = `limit`.
    fn fill_from_socket(
        &mut self,
        wait: bool,
        limit: usize,
    ) -> Result<std::io::Result<SocketRead>, RuntimeError> {
        use std::io::{ErrorKind, Read};
        let stream = self
            .socket
            .as_mut()
            .ok_or_else(|| super::socket_inet::socket_not_available())?;
        let mut chunk = vec![0u8; limit];
        if !wait && let Err(e) = stream.set_nonblocking(true) {
            return Ok(Err(e));
        }
        let read = loop {
            match stream.read(&mut chunk) {
                Err(e) if e.kind() == ErrorKind::Interrupted => {}
                read => break read,
            }
        };
        if !wait && let Err(e) = stream.set_nonblocking(false) {
            return Ok(Err(e));
        }
        Ok(match read {
            Ok(0) if limit > 0 => Ok(SocketRead::End),
            Ok(n) => {
                self.read_ahead.extend_from_slice(&chunk[..n]);
                Ok(SocketRead::Bytes)
            }
            Err(e) if !wait && e.kind() == ErrorKind::WouldBlock => Ok(SocketRead::NothingYet),
            Err(e) => Err(e),
        })
    }
}

impl Interpreter {

    /// `recv($limit?, :bin)`: up to `limit` characters or bytes. Waits for the
    /// first one only; what was read past them stays with the socket for the
    /// next call.
    // Cost: O(n), n = bytes received.
    pub(in crate::runtime) fn socket_recv(
        &mut self,
        handle_id: usize,
        limit: Option<usize>,
        bin_mode: bool,
    ) -> Result<Value, RuntimeError> {
        let handle = self.socket_handle(handle_id)?;
        let mut guard = io_handles::write(&handle);
        let limit = limit.unwrap_or(SOCKET_CHUNK);
        let failed = |e: std::io::Error| {
            let reason = crate::runtime::native_io::fs_errors::strerror_text(&e);
            RuntimeError::new(format!("Could not receive data from socket: {reason}"))
        };
        if bin_mode {
            if guard.read_ahead.is_empty() {
                guard.fill_from_socket(true, limit)?.map_err(failed)?;
            }
            let taken = guard.read_ahead.len().min(limit);
            return Ok(Self::make_buf(guard.read_ahead.drain(..taken).collect()));
        }
        let mut ended = false;
        loop {
            let (taken, more) =
                self.socket_text_length(&guard.read_ahead, &guard.encoding, limit, ended)?;
            if more && !ended {
                // The last character may go on in bytes still to come, and
                // the caller may want more than there is: take what has
                // arrived, and wait only when there is nothing at all.
                match guard.fill_from_socket(taken == 0, SOCKET_CHUNK)?.map_err(failed)? {
                    SocketRead::Bytes => continue,
                    SocketRead::End => {
                        ended = true;
                        continue;
                    }
                    SocketRead::NothingYet => {}
                }
            }
            let bytes: Vec<u8> = guard.read_ahead.drain(..taken).collect();
            return Ok(Value::str(self.decode_with_encoding(&bytes, &guard.encoding)?));
        }
    }

    /// How many bytes of `bytes` hold its first `limit` characters, and whether
    /// more bytes could change that: there are fewer characters, or the last of
    /// them reaches the end. `ended`: nothing follows `bytes`.
    // Cost: O(n), n = bytes of the characters.
    fn socket_text_length(
        &self,
        bytes: &[u8],
        encoding: &str,
        limit: usize,
        ended: bool,
    ) -> Result<(usize, bool), RuntimeError> {
        let name = encoding.to_ascii_lowercase();
        if matches!(name.as_str(), "utf8" | "utf-8") {
            // The end may cut a character in two.
            let whole = match std::str::from_utf8(bytes) {
                Ok(_) => bytes.len(),
                Err(e) if e.error_len().is_none() && !ended => e.valid_up_to(),
                // Not UTF-8: the decoder reports it.
                Err(_) => return Ok((bytes.len(), false)),
            };
            let text = std::str::from_utf8(&bytes[..whole]).unwrap_or_default();
            return Ok(match text.grapheme_indices(true).nth(limit) {
                Some((at, _)) => (at, false),
                None => (whole, true),
            });
        }
        // Two-byte units.
        let whole = if name.starts_with("utf16") || name.starts_with("utf-16") {
            bytes.len() & !1
        } else {
            bytes.len()
        };
        let text = self.decode_with_encoding(&bytes[..whole], encoding)?;
        Ok(match text.grapheme_indices(true).nth(limit) {
            Some((at, _)) => (self.encode_with_encoding(&text[..at], encoding)?.len(), false),
            None => (whole, true),
        })
    }

    /// `read($bytes)`: that many bytes, fewer only when the other end closes.
    // Cost: O(n), n = bytes read.
    pub(in crate::runtime) fn socket_read_bytes(
        &mut self,
        handle_id: usize,
        nbytes: usize,
    ) -> Result<Value, RuntimeError> {
        let handle = self.socket_handle(handle_id)?;
        let mut guard = io_handles::write(&handle);
        while guard.read_ahead.len() < nbytes {
            let missing = nbytes - guard.read_ahead.len();
            let read = guard
                .fill_from_socket(true, missing)?
                .map_err(|e| RuntimeError::new(format!("read failed: {e}")))?;
            if matches!(read, SocketRead::End) {
                break;
            }
        }
        let taken = guard.read_ahead.len().min(nbytes);
        Ok(Self::make_buf(guard.read_ahead.drain(..taken).collect()))
    }

    /// `get`: the next line without its end, or Nil at the end of the stream.
    // Cost: O(l * s), l = bytes of the line, s = separators.
    pub(in crate::runtime) fn socket_get_line(
        &mut self,
        handle_id: usize,
    ) -> Result<Value, RuntimeError> {
        let handle = self.socket_handle(handle_id)?;
        let mut guard = io_handles::write(&handle);
        let encoding = guard.encoding.clone();
        let mut separators = Vec::with_capacity(guard.line_separators.len());
        for separator in &guard.line_separators {
            let written = String::from_utf8_lossy(separator);
            // One the encoding cannot write is never in the text.
            if let Ok(bytes) = self.encode_with_encoding(&written, &encoding) {
                separators.push(bytes);
            }
        }
        let mut scanned = 0;
        loop {
            let found = (scanned + 1..=guard.read_ahead.len()).find_map(|end| {
                separators
                    .iter()
                    .filter(|sep| !sep.is_empty() && guard.read_ahead[..end].ends_with(sep))
                    .map(|sep| sep.len())
                    .max()
                    .map(|len| (end - len, end))
            });
            let (line, end) = match found {
                Some(found) => found,
                None => {
                    scanned = guard.read_ahead.len();
                    let read = guard
                        .fill_from_socket(true, SOCKET_CHUNK)?
                        .map_err(|e| RuntimeError::new(format!("get failed: {e}")))?;
                    if !matches!(read, SocketRead::End) {
                        continue;
                    }
                    if guard.read_ahead.is_empty() {
                        return Ok(Value::NIL);
                    }
                    (guard.read_ahead.len(), guard.read_ahead.len())
                }
            };
            let taken: Vec<u8> = guard.read_ahead.drain(..end).collect();
            return Ok(Value::str(self.decode_with_encoding(&taken[..line], &encoding)?));
        }
    }

    /// `lines`: every line up to the end of the stream.
    // Cost: O(n * s), n = bytes read, s = separators.
    pub(in crate::runtime) fn socket_lines(
        &mut self,
        handle_id: usize,
    ) -> Result<Value, RuntimeError> {
        let mut lines = Vec::new();
        loop {
            let line = self.socket_get_line(handle_id)?;
            if line.is_nil() {
                return Ok(Value::seq(lines));
            }
            lines.push(line);
        }
    }

    // Cost: O(1).
    fn socket_handle(
        &self,
        handle_id: usize,
    ) -> Result<io_handles::SharedIoHandle, RuntimeError> {
        self.io
            .io_handles()
            .get(handle_id)
            .ok_or_else(|| RuntimeError::new("Invalid socket handle"))
    }

    /// Create a Buf instance from raw bytes
    pub(crate) fn make_buf(bytes: Vec<u8>) -> Value {
        crate::value::value_buf::make_buf_from_bytes(
            crate::sym!("Buf[uint8]"),
            &bytes,
        )
    }
}

/// Extract bytes from a Buf/Blob instance or array
pub(in crate::runtime) fn extract_bytes(val: &Value) -> Option<Vec<u8>> {
    match val.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if {
            let cn = class_name.resolve();
            crate::runtime::utils::is_buf_or_blob_class(&cn)
        } =>
        {
            Some(crate::value::value_buf::buf_bytes_or_empty(&attributes))
        }
        ValueView::Array(elems, ..) => Some(
            elems
                .iter()
                .map(|v| match v.view() {
                    ValueView::Int(i) => i as u8,
                    _ => 0,
                })
                .collect(),
        ),
        _ => None,
    }
}
