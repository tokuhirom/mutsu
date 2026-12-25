//! Whether an `IO::Handle` can do what a method asks of it.
//!
//! Rakudo's text methods go through the handle's decoder, which a closed
//! handle, one that was never opened and one in binary mode lack: they die with
//! `X::IO::Closed` or `X::IO::BinaryMode`, naming the method that was called.
//! The rows of `IO::Handle` ask here first, so that no reader below them has to
//! know on whose behalf it reads.

use super::*;

/// Bytes `.read` takes when no count is given (`$*DEFAULT-READ-ELEMS`).
pub(crate) const DEFAULT_READ_ELEMS: usize = 65536;

impl IoHandleState {
    /// Whether the handle has no encoding: `:bin`, or `.encoding(Nil)`.
    // Cost: O(1).
    pub(crate) fn is_binary(&self) -> bool {
        self.bin || self.encoding == "bin"
    }

    /// Refuse the text method `trying` on a closed or a binary handle.
    // Cost: O(1).
    pub(crate) fn require_text(&self, trying: &str) -> Result<(), RuntimeError> {
        if self.closed {
            return Err(RuntimeError::io_closed(trying));
        }
        if self.is_binary() {
            return Err(RuntimeError::io_binary_mode(trying));
        }
        Ok(())
    }
}

impl Interpreter {
    /// Refuse the text method `trying` unless `handle` is open and has an
    /// encoding.
    // Cost: O(1).
    pub(crate) fn require_text_handle(
        &mut self,
        handle: &Value,
        trying: &str,
    ) -> Result<(), RuntimeError> {
        self.with_handle_mut_opt(handle, |state| state.require_text(trying))?
            .ok_or_else(|| missing_handle(handle, trying))
    }

    /// Refuse the byte method `trying` unless `handle` is open.
    // Cost: O(1).
    pub(crate) fn require_open_handle(
        &mut self,
        handle: &Value,
        trying: &str,
    ) -> Result<(), RuntimeError> {
        self.with_handle_mut_opt(handle, |state| {
            if state.closed {
                return Err(RuntimeError::io_closed(trying));
            }
            Ok(())
        })?
        .ok_or_else(|| missing_handle(handle, trying))
    }

    /// Whether `handle` is attached to an open file, stream or socket.
    // Cost: O(1).
    pub(crate) fn handle_is_open(&mut self, handle: &Value) -> Result<bool, RuntimeError> {
        Ok(self
            .with_handle_mut_opt(handle, |state| Ok(state.is_opened()))?
            .unwrap_or(false))
    }
}

/// The error of the method `trying` on a value with no entry in the handle
/// table: a handle that was never opened is as closed as one that was closed.
// Cost: O(1).
pub(crate) fn missing_handle(handle: &Value, trying: &str) -> RuntimeError {
    match handle.view() {
        // A pipe that reached a method of an output handle.
        ValueView::Instance { class_name, .. } if class_name == crate::sym!("IO::Pipe") => {
            RuntimeError::new("This pipe was opened for reading, not writing")
        }
        ValueView::Instance { .. } => RuntimeError::io_closed(trying),
        _ => RuntimeError::new("Expected IO::Handle"),
    }
}

/// MoarVM's error for writing `bytes` bytes to a handle opened for reading.
// Cost: O(1).
pub(crate) fn unwritable(bytes: usize) -> RuntimeError {
    RuntimeError::new(format!(
        "Failed to write {bytes} bytes to filehandle: Bad file descriptor"
    ))
}

/// MoarVM's error for reading a handle opened for writing.
// Cost: O(1).
pub(crate) fn unreadable() -> RuntimeError {
    RuntimeError::new("Reading from filehandle failed: Bad file descriptor")
}
