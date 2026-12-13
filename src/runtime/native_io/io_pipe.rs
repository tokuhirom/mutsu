use super::*;
use crate::value::AttrMap;

impl Interpreter {
    pub(crate) fn native_io_pipe(
        &self,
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
                                    &class_name.resolve(),
                                ) =>
                                {
                                    // Buf element storage first, then a `data`
                                    // attribute (what a user-built stand-in carries).
                                    let map = attributes.as_map();
                                    let bytes = crate::value::value_buf::buf_elems_in(&map)
                                        .or_else(|| match map.get("data").map(Value::view) {
                                            Some(ValueView::Array(items, ..)) => {
                                                Some(items.to_vec())
                                            }
                                            _ => None,
                                        });
                                    if let Some(bytes) = bytes {
                                        let data: Vec<u8> =
                                            bytes.iter().map(|v| v.to_f64() as u8).collect();
                                        let _ = stdin.write_all(&data);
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
        // Handle "live" IO::Pipe from a live Proc (has `live-pid`).
        // `run(..., :nl($sep))`: the separator `lines`/`get` split on.
        let nl = attributes
            .get("nl")
            .map(|v| v.to_string_value())
            .filter(|s| !s.is_empty())
            .unwrap_or_else(|| "\n".to_string());
        if let Some(ValueView::Int(live_pid)) = attributes.get("live-pid").map(Value::view) {
            let pipe_type = attributes
                .get("pipe-type")
                .map(|v| v.to_string_value())
                .unwrap_or_else(|| "out".to_string());
            let finalize_and_get_content = || -> String {
                let pid = live_pid;
                if let Ok(mut map) = super::builtins_system::live_proc_map().lock()
                    && let Some(mut state) = map.remove(&pid)
                {
                    // Do NOT close stdin here -- let the explicit .close handle it.
                    // Closing stdin prematurely breaks concurrent writes from `start` blocks.
                    // What a line-at-a-time `get` read ahead precedes the
                    // rest of the pipe.
                    let with_pending = |is_err: bool, rest: Option<String>| {
                        let pending = crate::runtime::live_pipe_lines::take_pending(pid, is_err);
                        if pending.is_empty() {
                            return rest;
                        }
                        let mut text = String::from_utf8_lossy(&pending).into_owned();
                        text.push_str(&rest.unwrap_or_default());
                        Some(text)
                    };
                    let captured_out: Option<String> = if state.capture_out {
                        with_pending(
                            false,
                            state.child.stdout.take().and_then(|s| crate::runtime::exit_aware_read::slurp_pipe(s).ok()),
                        )
                    } else {
                        None
                    };
                    let captured_err: Option<String> = if state.capture_err {
                        with_pending(
                            true,
                            state.child.stderr.take().and_then(|s| crate::runtime::exit_aware_read::slurp_pipe(s).ok()),
                        )
                    } else {
                        None
                    };
                    let (exitcode, signal): (i64, i64) = match crate::runtime::builtins_system_proc_wait::wait_child(&mut state.child)
                    // A pending worker `exit` (#13092): the interpreter is
                    // halted and unwinds; the status read here is discarded.
                    .unwrap_or_else(|_| Err(std::io::Error::other("exit pending")))
                {
                        Ok(status) => super::builtins_system::exit_status_parts(&status),
                        Err(_) => (-1i64, 0i64),
                    };
                    if let Ok(mut fmap) = super::builtins_system::finalized_proc_map().lock() {
                        fmap.insert(
                            pid,
                            super::builtins_system::FinalizedProc {
                                exitcode,
                                signal,
                                captured_out,
                                captured_err,
                            },
                        );
                    }
                }
                if let Ok(fmap) = super::builtins_system::finalized_proc_map().lock()
                    && let Some(finalized) = fmap.get(&pid)
                {
                    let text = match pipe_type.as_str() {
                        "out" => finalized.captured_out.clone().unwrap_or_default(),
                        "err" => finalized.captured_err.clone().unwrap_or_default(),
                        _ => String::new(),
                    };
                    // A text-mode pipe reads the CR-LF grapheme as "\n".
                    let pipe_is_bin = matches!(
                        attributes.get("bin").map(Value::view),
                        Some(ValueView::Bool(true))
                    );
                    if !pipe_is_bin && text.contains("\r\n") {
                        text.replace("\r\n", "\n")
                    } else {
                        text
                    }
                } else {
                    String::new()
                }
            };
            match method {
                "slurp" | "slurp-rest" | "Str" | "gist" => {
                    let has_bin = Self::named_bool(args, "bin");
                    let pipe_bin = matches!(
                        attributes.get("bin").map(Value::view),
                        Some(ValueView::Bool(true))
                    );
                    let content = finalize_and_get_content();
                    if has_bin || pipe_bin {
                        return Ok(Self::make_buf(content.into_bytes()));
                    }
                    return Ok(Value::str(content));
                }
                "lines" => {
                    let content = Self::pipe_recode(finalize_and_get_content(), attributes);
                    let lines = Self::pipe_split_lines(&content, &nl);
                    // `IO::Handle.lines` is a Seq, on a pipe as on a file.
                    return Ok(Value::seq(lines));
                }
                // A line at a time while the child runs: it may answer a
                // line and then wait on its stdin for the parent.
                "get" => {
                    if nl == "\n"
                        && let Some(line) = crate::runtime::live_pipe_lines::read_line(
                            live_pid,
                            pipe_type == "err",
                        )
                    {
                        return Ok(line.map(Value::str).unwrap_or(Value::NIL));
                    }
                    let content = finalize_and_get_content();
                    let line = if nl == "\n" {
                        content.lines().next().unwrap_or("")
                    } else {
                        content.split(nl.as_str()).next().unwrap_or("")
                    };
                    return Ok(Value::str(line.to_string()));
                }
                "close" => {
                    let _ = finalize_and_get_content();
                    // `.close` on a Proc pipe returns the owning Proc.
                    if let Ok(map) = super::builtins_system::proc_by_pid_map().lock()
                        && let Some(proc) = map.get(&live_pid)
                    {
                        return Ok(proc.clone());
                    }
                    return Ok(Value::TRUE);
                }
                "encoding" => return Ok(Value::str("utf8".to_string())),
                "IO" | "path" => {
                    return Ok(Value::package(crate::symbol::Symbol::intern("IO::Path")));
                }
                // The OS descriptor of the child's stdout/stderr pipe end, as
                // rakudo's `IO::Pipe.native-descriptor` answers it: a caller
                // can add it to an epoll set and wait for it to be readable
                // (epoll). Reads still go through this handle.
                "native-descriptor" => {
                    #[cfg(unix)]
                    {
                        use std::os::unix::io::AsRawFd;
                        if let Ok(map) = super::builtins_system::live_proc_map().lock()
                            && let Some(state) = map.get(&live_pid)
                        {
                            let fd = if pipe_type == "err" {
                                state.child.stderr.as_ref().map(|s| s.as_raw_fd())
                            } else {
                                state.child.stdout.as_ref().map(|s| s.as_raw_fd())
                            };
                            if let Some(fd) = fd {
                                return Ok(Value::int(fd as i64));
                            }
                        }
                    }
                    return Err(RuntimeError::new(
                        "native-descriptor: pipe has no file descriptor",
                    ));
                }
                _ => {}
            }
        }

        // Look up persistent per-pipe cursor state (if any). Repeated calls
        // on the same logical IO::Pipe share this so `.get` / `.lines` can
        // advance through buffered content line by line.
        let pipe_id = attributes.get("pipe-id").and_then(|v| {
            if let ValueView::Int(i) = v.view() {
                Some(i)
            } else {
                None
            }
        });
        if let Some(id) = pipe_id {
            match method {
                "get" => {
                    if let Ok(mut map) = super::builtins_system::io_pipe_state_map().lock()
                        && let Some(state) = map.get_mut(&id)
                    {
                        if state.closed {
                            return Err(RuntimeError::io_closed("get"));
                        }
                        if state.cursor >= state.content.len() {
                            return Ok(Value::NIL);
                        }
                        let rest = &state.content[state.cursor..];
                        let (line, advance) = if let Some(pos) = rest.find(nl.as_str()) {
                            let line = rest[..pos].trim_end_matches('\r').to_string();
                            (line, pos + nl.len())
                        } else {
                            (rest.to_string(), rest.len())
                        };
                        state.cursor += advance;
                        return Ok(Value::str(line));
                    }
                    return Ok(Value::NIL);
                }
                "lines" => {
                    if let Ok(mut map) = super::builtins_system::io_pipe_state_map().lock()
                        && let Some(state) = map.get_mut(&id)
                    {
                        if state.closed {
                            return Err(RuntimeError::io_closed("lines"));
                        }
                        let rest = state.content[state.cursor..].to_string();
                        state.cursor = state.content.len();
                        let rest = Self::pipe_recode(rest, attributes);
                        let lines = Self::pipe_split_lines(&rest, &nl);
                        return Ok(Value::seq(lines));
                    }
                    return Ok(Value::seq(vec![]));
                }
                "eof" => {
                    if let Ok(map) = super::builtins_system::io_pipe_state_map().lock()
                        && let Some(state) = map.get(&id)
                    {
                        return Ok(Value::truth(state.cursor >= state.content.len()));
                    }
                    return Ok(Value::TRUE);
                }
                // `.slurp` / `.slurp-rest` read from the current cursor to the
                // end (so `$p.out.get; $p.out.slurp-rest` yields the remainder)
                // and leave the pipe drained, like IO::Handle.
                "slurp" | "slurp-rest" => {
                    let close = Self::named_bool(args, "close");
                    let rest = {
                        let Ok(mut map) = super::builtins_system::io_pipe_state_map().lock() else {
                            return Ok(Value::str(String::new()));
                        };
                        let Some(state) = map.get_mut(&id) else {
                            return Ok(Value::str(String::new()));
                        };
                        let rest = state.content[state.cursor..].to_string();
                        state.cursor = state.content.len();
                        if close {
                            state.closed = true;
                        }
                        rest
                    };
                    let has_bin = Self::named_bool(args, "bin");
                    let pipe_bin = matches!(
                        attributes.get("bin").map(Value::view),
                        Some(ValueView::Bool(true))
                    );
                    if has_bin || pipe_bin {
                        return Ok(Self::make_buf(rest.into_bytes()));
                    }
                    return Ok(Value::str(rest));
                }
                _ => {}
            }
        }
        let content = attributes
            .get("content")
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        match method {
            "slurp" | "slurp-rest" | "Str" | "gist" => {
                let has_bin = Self::named_bool(args, "bin");
                let pipe_bin = matches!(
                    attributes.get("bin").map(Value::view),
                    Some(ValueView::Bool(true))
                );
                if has_bin || pipe_bin {
                    return Ok(Self::make_buf(content.into_bytes()));
                }
                Ok(Value::str(content))
            }
            "encoding" => Ok(Value::str("utf8".to_string())),
            "close" => {
                if let Some(id) = pipe_id
                    && let Ok(mut map) = super::builtins_system::io_pipe_state_map().lock()
                    && let Some(state) = map.get_mut(&id)
                {
                    state.closed = true;
                }
                // Return the parent Proc object so that `$pipe.close === $proc`
                if let Some(id) = pipe_id
                    && let Ok(map) = super::builtins_system::pipe_proc_map().lock()
                    && let Some(proc_val) = map.get(&id)
                {
                    return Ok(proc_val.clone());
                }
                Ok(Value::TRUE)
            }
            "proc" => {
                // Return the parent Proc object
                if let Some(id) = pipe_id
                    && let Ok(map) = super::builtins_system::pipe_proc_map().lock()
                    && let Some(proc_val) = map.get(&id)
                {
                    return Ok(proc_val.clone());
                }
                Ok(Value::NIL)
            }
            "IO" | "path" => {
                // Returns the IO::Path type object (not an instance)
                Ok(Value::package(crate::symbol::Symbol::intern("IO::Path")))
            }
            "split" => {
                // Basic split for IO::Pipe
                let separator = args
                    .first()
                    .map(|v| v.to_string_value())
                    .unwrap_or_default();
                let skip_empty = args
                    .iter()
                    .any(|a| matches!(a.view(), ValueView::Pair(k, v) if k == "skip-empty" && v.truthy()));
                let parts: Vec<Value> = content
                    .split(&separator)
                    .filter(|s| !skip_empty || !s.is_empty())
                    .map(|s| Value::str(s.to_string()))
                    .collect();
                Ok(Value::array(parts))
            }
            _ => Err(RuntimeError::new(format!(
                "No native method '{}' on IO::Pipe",
                method
            ))),
        }
    }

    /// A text pipe's remaining content as its lines: split on `nl`, without
    /// a trailing empty line, each line's CR dropped.
    // Cost: O(n), n = content length.
    fn pipe_split_lines(content: &str, nl: &str) -> Vec<Value> {
        let trimmed = content.strip_suffix(nl).unwrap_or(content);
        if trimmed.is_empty() {
            return Vec::new();
        }
        trimmed
            .split(nl)
            .map(|s| Value::str(s.trim_end_matches('\r').to_string()))
            .collect()
    }

    /// The captured text (read as UTF-8) in the pipe's `:enc`: a single-byte
    /// encoding reads each byte of that UTF-8 as one character.
    // Cost: O(n), n = content length; O(1) without a single-byte `:enc`.
    fn pipe_recode(content: String, attributes: &AttrMap) -> String {
        let Some(enc) = attributes.get("enc").map(|v| v.to_string_value()) else {
            return content;
        };
        match enc.to_ascii_lowercase().as_str() {
            "iso-8859-1" | "latin-1" | "latin1" | "iso_8859-1" => {
                content.bytes().map(char::from).collect()
            }
            "ascii" => content.bytes().map(|b| char::from(b & 0x7f)).collect(),
            _ => content,
        }
    }
}
