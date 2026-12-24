use super::pipe_buffer::IoPipeState;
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
                            let s = self.encode_for_pipe(attributes, &arg.to_string_value())?;
                            let _ = stdin.write_all(&s);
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
                            let s = self.encode_for_pipe(attributes, &arg.to_string_value())?;
                            let _ = stdin.write_all(&s);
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
                            let s = self.encode_for_pipe(attributes, &arg.to_string_value())?;
                            let _ = stdin.write_all(&s);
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
        // `run(..., :nl($sep))`: the separator `lines`/`get` split on.
        let nl = attributes
            .get("nl")
            .map(|v| v.to_string_value())
            .filter(|s| !s.is_empty())
            .unwrap_or_else(|| "\n".to_string());
        let chomp = chomps_lines(attributes);
        // A pipe of a live Proc is known by the child's pid: a read that
        // needs all of the output reaps the child first.
        let live = attributes.get("live-pid").and_then(Value::as_int).map(|pid| {
            let is_err = attributes
                .get("pipe-type")
                .is_some_and(|v| v.to_string_value() == "err");
            (pid, is_err)
        });
        if let Some((pid, is_err)) = live {
            match method {
                // A line at a time while the child runs: it may answer a
                // line and then wait on its stdin for the parent.
                "get" if nl == "\n" => {
                    if let Some(line) = crate::runtime::live_pipe_lines::read_line(pid, is_err, chomp) {
                        let Some(line) = line else {
                            return Ok(Value::NIL);
                        };
                        return Ok(Value::str(self.decode_from_pipe(attributes, None, &line)?));
                    }
                }
                "close" => {
                    super::native_methods::finalize_live_proc(pid, false);
                    // `.close` on a Proc pipe returns the owning Proc.
                    if let Ok(map) = super::builtins_system::proc_by_pid_map().lock()
                        && let Some(proc) = map.get(&pid)
                    {
                        return Ok(proc.clone());
                    }
                    return Ok(Value::TRUE);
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
                            && let Some(state) = map.get(&pid)
                        {
                            let fd = if is_err {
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
                "encoding" | "IO" | "path" | "proc" => {}
                _ => super::native_methods::finalize_live_proc(pid, false),
            }
        }

        // The captured output and how far it is read, shared by every copy of
        // this pipe.
        let pipe_id = match live {
            Some((pid, is_err)) => Some(super::builtins_system::live_pipe_id(pid, is_err)),
            None => attributes.get("pipe-id").and_then(Value::as_int),
        };
        match method {
            "close" | "proc" => {
                if method == "close"
                    && let Some(id) = pipe_id
                    && let Ok(mut map) = super::builtins_system::io_pipe_state_map().lock()
                    && let Some(state) = map.get_mut(&id)
                {
                    state.closed = true;
                }
                // `$pipe.close === $proc`
                if let Some(id) = pipe_id
                    && let Ok(map) = super::builtins_system::pipe_proc_map().lock()
                    && let Some(proc_val) = map.get(&id)
                {
                    return Ok(proc_val.clone());
                }
                return Ok(if method == "close" { Value::TRUE } else { Value::NIL });
            }
            // The IO::Path type object (not an instance)
            "IO" | "path" => return Ok(Value::package(crate::sym!("IO::Path"))),
            _ => {}
        }
        let Ok(mut map) = super::builtins_system::io_pipe_state_map().lock() else {
            return Ok(Value::NIL);
        };
        let mut nothing = IoPipeState::new(Vec::new());
        let state = pipe_id.and_then(|id| map.get_mut(&id)).unwrap_or(&mut nothing);
        self.read_captured_pipe(state, attributes, method, args, &nl)
    }

    /// `method` on the captured output of a child.
    // Cost: O(n), n = bytes left (they are decoded once), for a read of all of
    // them; O(r) for a later text read, r = bytes read.
    fn read_captured_pipe(
        &self,
        state: &mut IoPipeState,
        attributes: &AttrMap,
        method: &str,
        args: &[Value],
        nl: &str,
    ) -> Result<Value, RuntimeError> {
        let named = |name| crate::runtime::call_helpers::named_bool(args, name);
        let count = args.iter().find(|arg| !arg.is_string_pair_value()).map(crate::runtime::to_int);
        let count = count.map(|n| usize::try_from(n).unwrap_or(0));
        let is_bin = attributes.get("bin").is_some_and(Value::truthy) && state.encoding.is_none();
        if state.closed && matches!(method, "get" | "lines" | "words" | "getc" | "readchars" | "read") {
            return Err(RuntimeError::io_closed(method));
        }
        let chomp = chomps_lines(attributes);
        let encoding = state.encoding.clone();
        let decode = |bytes: &[u8]| self.decode_from_pipe(attributes, encoding.as_deref(), bytes);
        let encode = |text: &str| self.encode_for_pipe(attributes, text);
        match method {
            // From the current position to the end, as of any handle.
            "slurp" | "slurp-rest" => {
                let close = named("close");
                let value = if named("bin") || is_bin {
                    Self::make_buf(state.take_bytes(None, encode)?)
                } else {
                    Value::str(state.read_text(decode, |text| (text.to_string(), text.len()))?)
                };
                state.closed |= close;
                Ok(value)
            }
            "read" => Ok(Self::make_buf(
                state.take_bytes(Some(count.unwrap_or(65536)), encode)?,
            )),
            "Str" | "gist" => {
                if is_bin {
                    return Ok(Self::make_buf(state.all_bytes().to_vec()));
                }
                Ok(Value::str(decode(state.all_bytes())?))
            }
            "get" => {
                if state.at_end() {
                    return Ok(Value::NIL);
                }
                Ok(Value::str(state.read_text(decode, |text| {
                    match text.find(nl) {
                        Some(at) => {
                            let read = at + nl.len();
                            (text[..if chomp { at } else { read }].to_string(), read)
                        }
                        None => (text.to_string(), text.len()),
                    }
                })?))
            }
            "lines" => {
                let lines = state.read_text(decode, |text| pipe_split_lines(text, nl, count, chomp))?;
                state.closed |= named("close");
                Ok(Value::seq(lines))
            }
            "words" => {
                let words = state.read_text(decode, |text| {
                    (text.split_whitespace().map(Value::str_from).collect(), text.len())
                })?;
                state.closed |= named("close");
                Ok(Value::seq(words))
            }
            "getc" | "readchars" => {
                if method == "getc" && state.at_end() {
                    return Ok(Value::NIL);
                }
                let chars = if method == "getc" { 1 } else { count.unwrap_or(65536) };
                Ok(Value::str(state.read_text(decode, |text| {
                    use crate::grapheme_break::UnicodeSegmentation;
                    let end = text.graphemes(true).take(chars).map(str::len).sum();
                    (text[..end].to_string(), end)
                })?))
            }
            // What is left, in chunks of `:size` bytes or characters.
            "Supply" => {
                let size = crate::runtime::call_helpers::named_value(args, "size")
                    .map_or(65536, |size| usize::try_from(crate::runtime::to_int(&size)).unwrap_or(0))
                    .max(1);
                let chunks: Vec<Value> = if is_bin {
                    let bytes = state.take_bytes(None, encode)?;
                    bytes.chunks(size).map(|chunk| Self::make_buf(chunk.to_vec())).collect()
                } else {
                    state.read_text(decode, |text| {
                        use crate::grapheme_break::UnicodeSegmentation;
                        let chars: Vec<&str> = text.graphemes(true).collect();
                        let chunks = chars.chunks(size).map(|chunk| Value::str(chunk.concat()));
                        (chunks.collect(), text.len())
                    })?
                };
                let attrs = HashMap::from([
                    ("live".to_string(), Value::FALSE),
                    ("values".to_string(), Value::array(chunks)),
                ]);
                Ok(Value::make_instance(crate::sym!("Supply"), attrs))
            }
            "eof" => Ok(Value::truth(state.at_end())),
            "encoding" => {
                if let Some(name) = args.iter().find(|arg| !arg.is_string_pair_value()) {
                    state.encoding = Some(name.to_string_value());
                }
                let name = match &state.encoding {
                    Some(name) => name.clone(),
                    None if is_bin => return Ok(Value::NIL),
                    None => pipe_encoding(attributes),
                };
                Ok(Value::str(match self.io.find_encoding(&name) {
                    Some(entry) => entry.name.clone(),
                    None => name,
                }))
            }
            "split" => {
                let separator = args
                    .first()
                    .map(|v| v.to_string_value())
                    .unwrap_or_default();
                let skip_empty = named("skip-empty");
                let content = decode(state.all_bytes())?;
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

    /// The text of `bytes` from a pipe, in `encoding` or else the pipe's own.
    /// A text handle reads the CR-LF grapheme as `"\n"`.
    // Cost: O(n), n = bytes.
    fn decode_from_pipe(
        &self,
        attributes: &AttrMap,
        encoding: Option<&str>,
        bytes: &[u8],
    ) -> Result<String, RuntimeError> {
        let text = match encoding {
            Some(name) => self.decode_with_encoding(bytes, name)?,
            None => self.decode_with_encoding(bytes, &pipe_encoding(attributes))?,
        };
        Ok(if text.contains("\r\n") {
            text.replace("\r\n", "\n")
        } else {
            text
        })
    }

    /// The bytes of `text` in the pipe's encoding.
    // Cost: O(n), n = bytes of `text`.
    fn encode_for_pipe(&self, attributes: &AttrMap, text: &str) -> Result<Vec<u8>, RuntimeError> {
        self.encode_with_encoding(text, &pipe_encoding(attributes))
    }
}

/// The name in the `:enc` of the call that made the pipe.
// Cost: O(1).
fn pipe_encoding(attributes: &AttrMap) -> String {
    attributes
        .get("enc")
        .map_or_else(|| "utf8".to_string(), |v| v.to_string_value())
}

/// Whether `lines` and `get` drop the separator: all but `:!chomp` pipes.
// Cost: O(1).
fn chomps_lines(attributes: &AttrMap) -> bool {
    attributes.get("chomp").is_none_or(Value::truthy)
}

/// The first `limit` lines of a text pipe's remaining content (all without
/// one), split on `nl`, without a trailing empty line; and the bytes read.
/// Without `chomp` a line keeps its separator.
// Cost: O(r), r = bytes read.
fn pipe_split_lines(content: &str, nl: &str, limit: Option<usize>, chomp: bool) -> (Vec<Value>, usize) {
    let mut lines = Vec::new();
    let mut at = 0;
    while at < content.len() && limit.is_none_or(|limit| lines.len() < limit) {
        let rest = &content[at..];
        let (line, read) = match rest.find(nl) {
            Some(end) if chomp => (&rest[..end], end + nl.len()),
            Some(end) => (&rest[..end + nl.len()], end + nl.len()),
            None => (rest, rest.len()),
        };
        lines.push(Value::str_from(line));
        at += read;
    }
    (lines, at)
}
