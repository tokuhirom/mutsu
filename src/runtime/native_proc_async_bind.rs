//! `Proc::Async.bind-stdin`, `.bind-stdout` and `.bind-stderr`: what a bound
//! handle, or another process's output, is to the child that `start` spawns.

use super::*;
use std::fs::File;
use std::io::Read;

impl Interpreter {
    /// The bytes left to read in a bound input handle; `None` when the value
    /// is not one that is read here.
    // Cost: O(n), n = bytes left.
    pub(super) fn proc_async_bound_handle_bytes(
        &mut self,
        value: &Value,
    ) -> Result<Option<Vec<u8>>, RuntimeError> {
        if let ValueView::Instance { class_name, .. } = value.view()
            && class_name == crate::sym!("IO::Pipe")
        {
            let left = self.call_method_with_values(
                value.clone(),
                "slurp",
                vec![Value::pair("bin".to_string(), Value::TRUE)],
            )?;
            return Ok(match left.view() {
                ValueView::Instance { attributes, .. } => {
                    Some(crate::value::value_buf::buf_bytes_or_empty(&attributes))
                }
                _ => None,
            });
        }
        let Some(handle_id) = crate::runtime::handle_io::handle_id_from_value(value) else {
            return Ok(None);
        };
        let Some(handle) = self.io.io_handles().get(handle_id) else {
            return Err(RuntimeError::new("Invalid IO::Handle"));
        };
        let mut state = io_handles::write(&handle);
        let Some(file) = state.file.as_mut() else {
            return Ok(None);
        };
        let mut bytes = Vec::new();
        file.read_to_end(&mut bytes)
            .map_err(|err| RuntimeError::new(format!("Failed to read bound handle: {}", err)))?;
        Ok(Some(bytes))
    }

    /// The descriptor the child reads as its stdin: the parent's own for
    /// `$*IN`, and for another process's output the pipe that process's bytes
    /// are forwarded into. `None` for what is read here and written to a pipe.
    // Cost: O(1).
    pub(super) fn proc_async_bound_input_file(
        &mut self,
        value: Option<&Value>,
        source_supply: Option<u64>,
    ) -> Option<File> {
        #[cfg(unix)]
        {
            use std::os::fd::{AsFd, FromRawFd};
            let value = value?;
            if let ValueView::Instance { attributes, .. } = value.view()
                && attributes.as_map().contains_key(crate::sym!("proc_pipe"))
                && let Some(fd) = source_supply
                    .and_then(crate::runtime::native_methods::request_native_descriptor)
            {
                // SAFETY: the descriptor was just opened for this caller, who
                // owns it from here on.
                return Some(unsafe { File::from_raw_fd(fd as i32) });
            }
            let handle_id = crate::runtime::handle_io::handle_id_from_value(value)?;
            let handle = self.io.io_handles().get(handle_id)?;
            if matches!(io_handles::read(&handle).target, IoHandleTarget::Stdin) {
                return std::io::stdin().as_fd().try_clone_to_owned().ok().map(File::from);
            }
        }
        let _ = (value, source_supply);
        None
    }

    /// The file a bound output handle writes, for the child to write itself.
    // Cost: O(b), b = bytes still in the handle's `:out-buffer`.
    pub(super) fn proc_async_bound_output_file(
        &mut self,
        value: Option<&Value>,
    ) -> Result<Option<File>, RuntimeError> {
        let Some(value) = value else {
            return Ok(None);
        };
        let Some(handle_id) = crate::runtime::handle_io::handle_id_from_value(value) else {
            return Ok(None);
        };
        let Some(handle) = self.io.io_handles().get(handle_id) else {
            return Err(RuntimeError::new("Invalid IO::Handle"));
        };
        let mut state = io_handles::write(&handle);
        #[cfg(unix)]
        {
            use std::os::fd::AsFd;
            let stream = match state.target {
                IoHandleTarget::Stdout => Some(std::io::stdout().as_fd().try_clone_to_owned()),
                IoHandleTarget::Stderr => Some(std::io::stderr().as_fd().try_clone_to_owned()),
                _ => None,
            };
            if let Some(Ok(fd)) = stream {
                return Ok(Some(File::from(fd)));
            }
        }
        // What the parent printed before stands before what the child prints.
        state.flush_buffer()?;
        let Some(file) = state.file.as_mut() else {
            return Ok(None);
        };
        file.try_clone()
            .map(Some)
            .map_err(|err| RuntimeError::new(format!("Failed to clone bound handle: {}", err)))
    }

}
