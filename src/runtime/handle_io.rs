//! Interpreter-side handle output: text/byte writes, the `with_handle_mut`
//! confined-borrow helpers, line-separator parsing, and `close`.
use super::native_io::io_handle_readiness::{missing_handle, unwritable};
use super::*;
use num_traits::ToPrimitive;

impl Interpreter {





    /// Run `f` with a mutable borrow of the handle's `IoHandleState`, returning
    /// whatever the closure produces. The `&mut IoHandleState` borrow is
    /// confined to the closure body, so a caller can never hold it across
    /// another `self.*` handle operation. That re-entry-free discipline is what
    /// makes a later `Arc<RwLock>` lift (PR-B) safe: the lock is taken, the
    /// closure runs, the lock is released — no same-thread re-acquisition.
    ///
    /// Returns `Err("Expected IO::Handle" / "Invalid IO::Handle")` when the
    /// value is not a usable handle. Use [`Self::with_handle_mut_opt`] instead when a
    /// missing handle should fall back to a default rather than error.
    pub(super) fn with_handle_mut<R>(
        &mut self,
        handle_value: &Value,
        f: impl FnOnce(&mut IoHandleState) -> Result<R, RuntimeError>,
    ) -> Result<R, RuntimeError> {
        let id = handle_id_from_value(handle_value)
            .ok_or_else(|| RuntimeError::new("Expected IO::Handle"))?;
        // The handle's write guard is held across `f`, which may perform
        // blocking IO but (by construction — `f` only receives
        // `&mut IoHandleState`, never `self`) cannot re-enter another handle
        // op. Only this handle waits for it; the debug reentry guard catches
        // any same-thread re-acquire.
        self.io.io_handles()
            .with_mut(id, f)
            .unwrap_or_else(|| Err(RuntimeError::new("Invalid IO::Handle")))
    }

    /// Like [`Self::with_handle_mut`], but yields `Ok(None)` when the value is not a
    /// live handle (instead of an error). Errors raised *inside* the closure
    /// still propagate as `Err`, so callers can distinguish "no such handle"
    /// (`Ok(None)`) from "the operation failed" (`Err`).
    pub(super) fn with_handle_mut_opt<R>(
        &mut self,
        handle_value: &Value,
        f: impl FnOnce(&mut IoHandleState) -> Result<R, RuntimeError>,
    ) -> Result<Option<R>, RuntimeError> {
        let Some(id) = handle_id_from_value(handle_value) else {
            return Ok(None);
        };
        self.io.io_handles().with_mut(id, f).transpose()
    }

    pub(super) fn write_to_handle_value(
        &mut self,
        handle_value: &Value,
        content: &str,
        newline: bool,
    ) -> Result<(), RuntimeError> {
        self.write_to_handle_value_trying(handle_value, content, newline, "print")
    }

    pub(super) fn write_to_handle_value_trying(
        &mut self,
        handle_value: &Value,
        content: &str,
        newline: bool,
        trying: &str,
    ) -> Result<(), RuntimeError> {
        // Phase 1: validate the handle, build the payload (appending the
        // handle's `nl_out` when requested) and account the bytes. Done inside
        // a confined borrow so no `&mut IoHandleState` is held across the
        // self-re-entrant `encode_with_encoding` / `emit_output` calls below.
        let prepared = self.with_handle_mut_opt(handle_value, |state| {
            state.require_text(trying)?;
            let mut payload = String::from(content);
            if newline {
                payload.push_str(&state.nl_out);
            }
            state.bytes_written += payload.len() as i64;
            Ok((state.target, state.encoding.clone(), payload))
        })?;
        let Some((target, encoding, payload)) = prepared else {
            return Err(missing_handle(handle_value, trying));
        };

        // Phase 2: encode (only File targets honour a non-UTF-8 encoding). This
        // re-enters `self`, hence it must run outside the handle borrow.
        let needs_encoding =
            !encoding.is_empty() && encoding != "utf-8" && encoding != "utf8" && encoding != "bin";
        let encoded_bytes = if needs_encoding && matches!(target, IoHandleTarget::File) {
            Some(self.encode_with_encoding(&payload, &encoding)?)
        } else {
            None
        };

        // Phase 3: dispatch. Stdout/Stderr touch `self`; File/Socket touch only
        // the handle state (a fresh confined borrow).
        match target {
            IoHandleTarget::Stdout => {
                self.io.emit_output(&payload);
                Ok(())
            }
            IoHandleTarget::Stderr => {
                self.io.output_sink_mut().emit_stderr(&payload);
                Ok(())
            }
            IoHandleTarget::File => self.with_handle_mut(handle_value, |state| {
                let payload_bytes = if let Some(ref enc_bytes) = encoded_bytes {
                    enc_bytes.as_slice()
                } else {
                    payload.as_bytes()
                };
                state.write_file_payload(payload_bytes)
            }),
            IoHandleTarget::Socket => self.with_handle_mut(handle_value, |state| {
                if let Some(sock) = state.socket.as_mut() {
                    sock.write_all(payload.as_bytes()).map_err(|err| {
                        RuntimeError::new(format!("Failed to write to socket: {}", err))
                    })?;
                    Ok(())
                } else {
                    Err(RuntimeError::new("Socket not connected"))
                }
            }),
            IoHandleTarget::Stdin if payload.is_empty() => Ok(()),
            IoHandleTarget::Stdin => Err(unwritable(payload.len())),
        }
    }

    pub(super) fn write_bytes_to_handle_value(
        &mut self,
        handle_value: &Value,
        bytes: &[u8],
    ) -> Result<(), RuntimeError> {
        // Validate + account the bytes inside a confined borrow, then dispatch.
        // Stdout/Stderr re-enter `self`, so the handle borrow is dropped first.
        let target = self.with_handle_mut_opt(handle_value, |state| {
            if state.closed {
                return Err(RuntimeError::io_closed("write"));
            }
            if matches!(state.mode, IoHandleMode::Read) {
                return Err(unwritable(bytes.len()));
            }
            state.bytes_written += bytes.len() as i64;
            Ok(state.target)
        })?
        .ok_or_else(|| missing_handle(handle_value, "write"))?;
        match target {
            IoHandleTarget::Stdout => {
                // `$*OUT.write($blob)` writes RAW bytes — a lossy UTF-8 round-trip
                // corrupts non-UTF-8 binary (`Blob.new(0x65,0xD6,0xFF)` must emit
                // `65 D6 FF`, not `65 EF BF BD EF BF BD`; roast S17-procasync/
                // encoding.t needs the child to emit the real bytes). Mirror the
                // Stderr branch: bytes straight through when stdout is immediate;
                // only the TAP-capture buffer path decodes lossily.
                if self.io.output_sink().immediate_stdout {
                    use std::io::Write;
                    let _ = std::io::stdout().write_all(bytes);
                    let _ = std::io::stdout().flush();
                } else {
                    let content = String::from_utf8_lossy(bytes).to_string();
                    self.io.emit_output(&content);
                }
                Ok(())
            }
            IoHandleTarget::Stderr => {
                if self.io.output_sink().immediate_stdout {
                    use std::io::Write;
                    let _ = std::io::stderr().write_all(bytes);
                    let _ = std::io::stderr().flush();
                } else {
                    let content = String::from_utf8_lossy(bytes).to_string();
                    self.io.output_sink_mut().stderr_output.push_str(&content);
                }
                Ok(())
            }
            IoHandleTarget::File => {
                self.with_handle_mut(handle_value, |state| state.write_all_to_file(bytes))
            }
            IoHandleTarget::Socket => self.with_handle_mut(handle_value, |state| {
                if let Some(sock) = state.socket.as_mut() {
                    sock.write_all(bytes).map_err(|err| {
                        RuntimeError::new(format!("Failed to write to socket: {}", err))
                    })?;
                    Ok(())
                } else {
                    Err(RuntimeError::new("Socket not connected"))
                }
            }),
            IoHandleTarget::Stdin => Err(unwritable(bytes.len())),
        }
    }

    pub(super) fn close_handle_value(
        &mut self,
        handle_value: &Value,
    ) -> Result<bool, RuntimeError> {
        self.with_handle_mut(handle_value, |state| state.close())
    }

    /// Whether `handle_value` is the private handle `IO::Path.lines` /
    /// `.words` opened for its Seq (#9257) -- one no user code can reach.
    // Cost: O(1).
    pub(crate) fn is_seq_private_handle(&self, handle_value: &Value) -> bool {
        handle_id_from_value(handle_value).is_some_and(|id| {
            self.io.io_handles()
                .with(id, |state| state.seq_reader.is_some())
                .unwrap_or(false)
        })
    }

    /// Close `handle_value` if it is a Seq's private handle. Called once the
    /// Seq that owns it can no longer be read (a consuming `.head` / `.first`,
    /// or a `for` loop that claimed it), so an abandoned read does not keep
    /// its fd open for the rest of the program. A user's own handle is left
    /// alone.
    // Cost: O(1).
    pub(crate) fn close_if_seq_private_handle(&mut self, handle_value: &Value) {
        if self.is_seq_private_handle(handle_value) {
            let _ = self.close_handle_value(handle_value);
        }
    }
}

/// The capacity an `:out-buffer` value asks for; a plain `:out-buffer` is
/// `True` and stands for 8 KiB. `None` for a value that names no size.
// Cost: O(1).
pub(crate) fn parse_out_buffer_size(value: &Value) -> Option<usize> {
    match value.view() {
        ValueView::Bool(on) => Some(if on { 8192 } else { 0 }),
        ValueView::Int(i) if i >= 0 => Some(i as usize),
        ValueView::BigInt(i) if i.sign() != num_bigint::Sign::Minus => i.to_usize(),
        _ => None,
    }
}

/// The separators a handle cuts its lines at, the longest first. An empty one
/// ends no line, and none at all leaves the whole file one line. A text read
/// turns a CR-LF into `\n`, so a separator with a `\n` matches a CR-LF there too.
// Cost: O(s log s + b), s = separators, b = their bytes.
pub(super) fn normalize_line_separators(mut separators: Vec<Vec<u8>>) -> Vec<Vec<u8>> {
    separators.retain(|sep| !sep.is_empty());
    let with_cr_lf: Vec<Vec<u8>> = separators
        .iter()
        .filter(|sep| sep.contains(&b'\n') && !sep.windows(2).any(|pair| pair == b"\r\n"))
        .map(|sep| {
            let mut wide = Vec::with_capacity(sep.len() + 1);
            for &byte in sep {
                if byte == b'\n' {
                    wide.push(b'\r');
                }
                wide.push(byte);
            }
            wide
        })
        .collect();
    separators.extend(with_cr_lf);
    separators.sort_by_key(|sep| std::cmp::Reverse(sep.len()));
    separators.dedup();
    separators
}

// Cost: O(s + b), s = separators, b = separator bytes copied.
pub(super) fn parse_nl_in_value(value: &Value) -> Vec<Vec<u8>> {
    let value = value.deref_container();
    match value.view() {
        ValueView::Array(items, _) => items
            .iter()
            .map(|item| item.to_string_value().into_bytes())
            .collect(),
        _ => vec![value.to_string_value().into_bytes()],
    }
}

pub(crate) fn handle_id_from_value(value: &Value) -> Option<usize> {
    if let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = value.view()
        && (class_name == crate::sym!("IO::Handle") || class_name == crate::sym!("IO::Socket::INET"))
        && let Some(ValueView::Int(id)) = attributes.as_map().get(crate::sym!("handle")).map(Value::view)
        && id >= 0
    {
        return Some(id as usize);
    }
    None
}

impl crate::runtime::io_state::IoState {
    pub(super) fn default_line_separators(&self) -> Vec<Vec<u8>> {
        match self.newline_mode {
            NewlineMode::Lf => vec![b"\r\n".to_vec(), b"\n".to_vec()],
            NewlineMode::Cr => vec![b"\r".to_vec()],
            NewlineMode::Crlf => vec![b"\r\n".to_vec()],
        }
    }
}
