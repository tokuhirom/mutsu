use super::io_pipe_read::PipeReader;
use super::*;
use crate::value::AttrMap;

impl Interpreter {
    pub(crate) fn native_io_pipe(
        &mut self,
        attributes: &AttrMap,
        method: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // Check if this is a writable stdin pipe (from run :in)
        if let Some(ValueView::Int(pid)) = attributes.get("proc-pid").map(Value::view) {
            let pid_u32 = pid as u32;
            match method {
                "print" => {
                    // Write to the child's stdin
                    if let Ok(map) = super::native_methods::proc_stdin_map().lock()
                        && let Some(stdin_arc) = map.get(&pid_u32)
                        && let Ok(mut guard) = stdin_arc.lock()
                        && let Some(ref mut stdin) = *guard
                    {
                        use std::io::Write;
                        for arg in args {
                            let s = arg.to_string_value();
                            let _ = stdin.write_all(s.as_bytes());
                        }
                        let _ = stdin.flush();
                    }
                    return Ok(Value::TRUE);
                }
                "say" => {
                    // Write to the child's stdin with a trailing newline
                    if let Ok(map) = super::native_methods::proc_stdin_map().lock()
                        && let Some(stdin_arc) = map.get(&pid_u32)
                        && let Ok(mut guard) = stdin_arc.lock()
                        && let Some(ref mut stdin) = *guard
                    {
                        use std::io::Write;
                        for arg in args {
                            let s = arg.to_string_value();
                            let _ = stdin.write_all(s.as_bytes());
                        }
                        let _ = stdin.write_all(b"\n");
                        let _ = stdin.flush();
                    }
                    return Ok(Value::TRUE);
                }
                "put" => {
                    // Same as say for IO handles
                    if let Ok(map) = super::native_methods::proc_stdin_map().lock()
                        && let Some(stdin_arc) = map.get(&pid_u32)
                        && let Ok(mut guard) = stdin_arc.lock()
                        && let Some(ref mut stdin) = *guard
                    {
                        use std::io::Write;
                        for arg in args {
                            let s = arg.to_string_value();
                            let _ = stdin.write_all(s.as_bytes());
                        }
                        let _ = stdin.write_all(b"\n");
                        let _ = stdin.flush();
                    }
                    return Ok(Value::TRUE);
                }
                "flush" => {
                    if let Ok(map) = super::native_methods::proc_stdin_map().lock()
                        && let Some(stdin_arc) = map.get(&pid_u32)
                        && let Ok(mut guard) = stdin_arc.lock()
                        && let Some(ref mut stdin) = *guard
                    {
                        use std::io::Write;
                        let _ = stdin.flush();
                    }
                    return Ok(Value::TRUE);
                }
                "write" => {
                    // Write binary data (Buf/Blob/utf8) to stdin
                    if let Ok(map) = super::native_methods::proc_stdin_map().lock()
                        && let Some(stdin_arc) = map.get(&pid_u32)
                        && let Ok(mut guard) = stdin_arc.lock()
                        && let Some(ref mut stdin) = *guard
                    {
                        use std::io::Write;
                        for arg in args {
                            match arg.view() {
                                ValueView::Instance {
                                    class_name,
                                    attributes,
                                    ..
                                } if crate::runtime::utils::is_buf_or_blob_class(
                                    class_name.as_str(),
                                ) =>
                                {
                                    // Buf storage first, then a `data` attribute
                                    // (what a user-built stand-in carries).
                                    let map = attributes.as_map();
                                    let bytes = crate::value::value_buf::buf_raw_bytes_in(&map)
                                        .or_else(|| match map.get("data").map(Value::view) {
                                            Some(ValueView::Array(items, ..)) => Some(
                                                items.iter().map(|v| v.to_f64() as u8).collect(),
                                            ),
                                            _ => None,
                                        });
                                    if let Some(bytes) = bytes {
                                        let _ = stdin.write_all(&bytes);
                                    }
                                }
                                _ => {
                                    let s = arg.to_string_value();
                                    let _ = stdin.write_all(s.as_bytes());
                                }
                            }
                        }
                    }
                    return Ok(Value::TRUE);
                }
                "close" => {
                    // Close the child's stdin (drop it)
                    if let Ok(map) = super::native_methods::proc_stdin_map().lock()
                        && let Some(stdin_arc) = map.get(&pid_u32)
                        && let Ok(mut guard) = stdin_arc.lock()
                    {
                        *guard = None; // Drop the ChildStdin
                    }
                    // `.close` on a Proc pipe returns the owning Proc.
                    if let Ok(map) = super::builtins_system::proc_by_pid_map().lock()
                        && let Some(proc) = map.get(&pid)
                    {
                        return Ok(proc.clone());
                    }
                    return Ok(Value::TRUE);
                }
                // rakudo hands a `run :in` pipe out without a descriptor.
                "native-descriptor" => {
                    return Err(RuntimeError::new(
                        "This pipe does not have an associated native descriptor",
                    ));
                }
                _ => {}
            }
        }
        let Some(pipe) = PipeReader::of(attributes) else {
            return Err(no_native_method(method));
        };
        if let Some(result) = self.io_pipe_read_method(&pipe, method, args) {
            return result;
        }
        match method {
            // Both answer the owning Proc: `$pipe.close === $proc`.
            "close" => {
                pipe.close();
                Ok(pipe.owner().unwrap_or(Value::TRUE))
            }
            "proc" => Ok(pipe.owner().unwrap_or(Value::NIL)),
            // The type object: a pipe has no path.
            "IO" | "path" => Ok(Value::package(crate::sym!("IO::Path"))),
            "native-descriptor" => {
                live_descriptor(attributes).map(Value::int).ok_or_else(|| {
                    RuntimeError::new("native-descriptor: pipe has no file descriptor")
                })
            }
            _ => Err(no_native_method(method)),
        }
    }
}

// Cost: O(1).
fn no_native_method(method: &str) -> RuntimeError {
    RuntimeError::new(format!("No native method '{method}' on IO::Pipe"))
}

/// The OS descriptor of a live child's stdout/stderr pipe end, as rakudo's
/// `IO::Pipe.native-descriptor` answers it: a caller can add it to an epoll
/// set and wait for it to be readable (epoll). Reads still go through the
/// pipe.
// Cost: O(1).
#[cfg(unix)]
fn live_descriptor(attributes: &AttrMap) -> Option<i64> {
    use std::os::unix::io::AsRawFd;
    let pid = attributes.get("live-pid")?.as_int()?;
    let map = crate::runtime::builtins_system::live_proc_map().lock().ok()?;
    let state = map.get(&pid)?;
    let is_err = attributes
        .get("pipe-type")
        .is_some_and(|v| v.to_string_value() == "err");
    let fd = if is_err {
        state.child.stderr.as_ref()?.as_raw_fd()
    } else {
        state.child.stdout.as_ref()?.as_raw_fd()
    };
    Some(i64::from(fd))
}

#[cfg(not(unix))]
fn live_descriptor(_attributes: &AttrMap) -> Option<i64> {
    None
}
