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
                "print" | "say" | "put" => {
                    let mut bytes = Vec::new();
                    for arg in args {
                        bytes.extend(self.encode_pipe_text(attributes, &arg.to_string_value())?);
                    }
                    if method != "print" {
                        bytes.extend(self.encode_pipe_text(attributes, "\n")?);
                    }
                    if let Ok(map) = super::native_methods::proc_stdin_map().lock()
                        && let Some(stdin_arc) = map.get(&pid_u32)
                        && let Ok(mut guard) = stdin_arc.lock()
                        && let Some(ref mut stdin) = *guard
                    {
                        use std::io::Write;
                        let _ = stdin.write_all(&bytes);
                        let _ = stdin.flush();
                    }
                    return Ok(Value::TRUE);
                }
                "encoding" => return Ok(self.pipe_input_encoding(attributes)),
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
            "print" | "say" | "put" | "printf" | "print-nl" | "spurt" | "write" | "WRITE" => Err(
                RuntimeError::new("This pipe was opened for reading, not writing"),
            ),
            "flush" => Ok(Value::TRUE),
            "t" => Ok(Value::FALSE),
            "out-buffer" if args.is_empty() => Ok(Value::int(0)),
            "nl-in" if args.is_empty() => Ok(Value::str(pipe.separator().to_string())),
            "nl-out" if args.is_empty() => Ok(Value::str_from("\n")),
            _ => Err(no_native_method(method)),
        }
    }
}

impl Interpreter {
    /// `.encoding` of the pipe to a child's stdin; Nil for a binary one.
    // Cost: O(e), e = registered encodings.
    fn pipe_input_encoding(&self, attributes: &AttrMap) -> Value {
        if attributes.get("bin").is_some_and(Value::truthy) {
            return Value::NIL;
        }
        match attributes.get("enc") {
            Some(enc) => Value::str(self.pipe_encoding_name(&enc.to_string_value())),
            None => Value::str_from("utf8"),
        }
    }

    /// `text` as the pipe to a child's stdin sends it.
    // Cost: O(n + e), n = length of the text, e = registered encodings.
    fn encode_pipe_text(
        &self,
        attributes: &AttrMap,
        text: &str,
    ) -> Result<Vec<u8>, RuntimeError> {
        match attributes.get("enc") {
            Some(enc) => self.encode_with_encoding(text, &enc.to_string_value()),
            None => Ok(text.as_bytes().to_vec()),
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
