//! Reading the output of a child process: the `out`/`err` pipes of
//! `run`/`shell`. Every read goes through the pipe's [`PipeBuffer`], for a
//! child that already ended and for a live one (`run(..., :in)`) alike.

use super::*;
use crate::runtime::live_pipe_lines;
use crate::runtime::pipe_buffer::PipeBuffer;
use crate::value::AttrMap;

/// Where a readable pipe's output is kept.
#[derive(Clone, Copy)]
enum PipeKey {
    /// Collected when the child ended, by pipe id.
    Collected(i64),
    /// A child started with `:in`, reaped at the first read that needs all of
    /// its output.
    Live { pid: i64, is_err: bool },
}

/// What the pipe's `run`/`shell` call said about reading it.
#[derive(Clone)]
pub(super) struct PipeReader {
    key: PipeKey,
    bin: bool,
    chomp: bool,
    nl: String,
    enc: Option<String>,
}

/// A read that takes part of the pipe's text: the value it answers and how
/// many bytes of the text it read.
type Taken<T> = (T, usize);

impl PipeReader {
    /// The reader of `attributes`' pipe; `None` for a child's stdin.
    // Cost: O(1).
    pub(super) fn of(attributes: &AttrMap) -> Option<Self> {
        let int = |name: &str| attributes.get(name).and_then(|v| v.as_int());
        let text = |name: &str| {
            attributes
                .get(name)
                .map(|v| v.to_string_value())
                .filter(|s| !s.is_empty())
        };
        let key = match (int("live-pid"), int("pipe-id")) {
            (Some(pid), _) => PipeKey::Live {
                pid,
                is_err: text("pipe-type").as_deref() == Some("err"),
            },
            (None, Some(id)) => PipeKey::Collected(id),
            (None, None) => return None,
        };
        Some(Self {
            key,
            bin: attributes.get("bin").is_some_and(|v| v.truthy()),
            chomp: attributes.get("chomp").is_none_or(|v| v.truthy()),
            nl: text("nl").unwrap_or_else(|| "\n".to_string()),
            enc: text("enc"),
        })
    }

    /// What ends a line of the pipe's text (`:nl`).
    // Cost: O(1).
    pub(super) fn separator(&self) -> &str {
        &self.nl
    }

    /// Run `f` over the pipe's buffer, reaping a live child first. `None`
    /// when the output was not captured.
    // Cost: O(1), plus the wait for a live child and its output.
    fn with_buffer<R>(&self, f: impl FnOnce(&mut PipeBuffer) -> R) -> Option<R> {
        match self.key {
            PipeKey::Collected(id) => {
                let mut map = crate::runtime::builtins_system::io_pipe_state_map().lock().ok()?;
                map.get_mut(&id).map(f)
            }
            PipeKey::Live { pid, is_err } => {
                // Closing the child's stdin is left to its own `.close`: a
                // `start` block may still be writing to it.
                crate::runtime::native_methods::finalize_live_proc(pid, false);
                let mut map = crate::runtime::builtins_system::finalized_proc_map().lock().ok()?;
                let finalized = map.get_mut(&pid)?;
                let buffer = if is_err {
                    finalized.captured_err.as_mut()
                } else {
                    finalized.captured_out.as_mut()
                };
                buffer.map(f)
            }
        }
    }

    /// Fail when the pipe was closed.
    // Cost: O(1).
    fn check_open(&self, method: &str) -> Result<(), RuntimeError> {
        match self.key {
            PipeKey::Collected(_) if self.with_buffer(|b| b.closed) == Some(true) => {
                Err(RuntimeError::io_closed(method))
            }
            _ => Ok(()),
        }
    }

    /// Whether `.close` (or a reading `:close`) was called.
    // Cost: O(1) for a collected pipe; a live one is only looked up.
    fn is_closed(&self) -> bool {
        match self.key {
            PipeKey::Collected(_) => self.with_buffer(|b| b.closed).unwrap_or(false),
            PipeKey::Live { pid, is_err } => {
                crate::runtime::builtins_system::finalized_proc_map()
                    .lock()
                    .ok()
                    .and_then(|map| {
                        let finalized = map.get(&pid)?;
                        let buffer = if is_err {
                            finalized.captured_err.as_ref()
                        } else {
                            finalized.captured_out.as_ref()
                        };
                        buffer.map(|b| b.closed)
                    })
                    .unwrap_or(false)
            }
        }
    }

    // Cost: O(1), plus the wait for a live child.
    pub(super) fn close(&self) {
        self.with_buffer(|b| b.closed = true);
    }

    /// The parent Proc, which `.close` and `.proc` answer.
    // Cost: O(1).
    pub(super) fn owner(&self) -> Option<Value> {
        let (map, key) = match self.key {
            PipeKey::Collected(id) => (crate::runtime::builtins_system::pipe_proc_map(), id),
            PipeKey::Live { pid, .. } => (crate::runtime::builtins_system::proc_by_pid_map(), pid),
        };
        map.lock().ok()?.get(&key).cloned()
    }

    /// The line without its separator, unless the pipe keeps it (`:!chomp`).
    // Cost: O(n), n = the line's length.
    fn chomped(&self, line: &str) -> Value {
        let line = if self.chomp {
            line.strip_suffix(self.nl.as_str()).unwrap_or(line)
        } else {
            line
        };
        Value::str(line.to_string())
    }
}

impl Interpreter {
    /// `bytes` in the pipe's encoding, a CR-LF read as LF unless the pipe is
    /// binary.
    // Cost: O(n), n = bytes.
    fn decode_pipe_text(&self, pipe: &PipeReader, bytes: &[u8]) -> Result<String, RuntimeError> {
        let text = match pipe.enc.as_deref().map(|e| self.pipe_encoding_name(e)) {
            Some(enc) if enc != "utf8" => self.decode_with_encoding(bytes, &enc)?,
            _ => crate::builtins::decode_utf8_handle_text(bytes)?,
        };
        Ok(if pipe.bin {
            text
        } else {
            crate::runtime::utils::translate_nl_in(text)
        })
    }

    /// The registered name of the encoding `enc` (`latin1` is `iso-8859-1`).
    // Cost: O(e), e = registered encodings.
    pub(super) fn pipe_encoding_name(&self, enc: &str) -> String {
        match self.io.find_encoding(enc) {
            Some(entry) => entry.name.to_string(),
            None => enc.to_lowercase(),
        }
    }

    /// Take from the pipe's unread text what `take` picks.
    // Cost: O(n) for the first text read, n = bytes left, then `take`'s cost.
    fn take_pipe_text<T: Default>(
        &self,
        pipe: &PipeReader,
        take: impl FnOnce(&str) -> Taken<T>,
    ) -> Result<T, RuntimeError> {
        pipe.with_buffer(|buffer| {
            let (value, read) = take(buffer.rest_text(|bytes| self.decode_pipe_text(pipe, bytes))?);
            buffer.advance(read);
            Ok(value)
        })
        .unwrap_or_else(|| Ok(T::default()))
    }

    // Cost: O(n), n = bytes left.
    fn slurp_pipe_text(&self, pipe: &PipeReader) -> Result<String, RuntimeError> {
        self.take_pipe_text(pipe, |rest| (rest.to_string(), rest.len()))
    }

    /// The next line, separator included. A live child's lines are read one
    /// at a time: it may answer a line and then wait on its stdin.
    // Cost: O(l), l = the line's length; the first text read of a collected
    // pipe decodes all of it.
    fn next_pipe_line(&self, pipe: &PipeReader) -> Result<Option<Value>, RuntimeError> {
        if let PipeKey::Live { pid, is_err } = pipe.key
            && pipe.nl == "\n"
            && let Some(line) = live_pipe_lines::read_line(pid, is_err)
        {
            return line
                .map(|bytes| Ok(pipe.chomped(&self.decode_pipe_text(pipe, &bytes)?)))
                .transpose();
        }
        self.take_pipe_text(pipe, |rest| {
            if rest.is_empty() {
                return (None, 0);
            }
            let end = rest
                .find(pipe.nl.as_str())
                .map_or(rest.len(), |at| at + pipe.nl.len());
            (Some(pipe.chomped(&rest[..end])), end)
        })
    }

    /// The first `count` characters left.
    // Cost: O(n), n = bytes left at the first text read, else the characters
    // taken.
    fn take_pipe_chars(&self, pipe: &PipeReader, count: usize) -> Result<String, RuntimeError> {
        use crate::grapheme_break::UnicodeSegmentation;
        self.take_pipe_text(pipe, |rest| {
            let end = rest
                .grapheme_indices(true)
                .nth(count)
                .map_or(rest.len(), |(at, _)| at);
            (rest[..end].to_string(), end)
        })
    }

    /// `.encoding($name)` on `target` when it is a pipe that can be read: its
    /// text is read in that encoding from now on, or as bytes for a `Nil`.
    // Cost: O(e), e = registered encodings.
    pub(crate) fn set_pipe_encoding(
        &self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let name = args.first()?;
        let ValueView::Instance { attributes, .. } = target.view() else {
            return None;
        };
        PipeReader::of(&attributes.as_map())?;
        if name.is_nil() {
            attributes.insert("bin".to_string(), Value::TRUE);
            return Some(Ok(Value::NIL));
        }
        let name = name.to_string_value();
        Some(self.require_encoding(&name).map(|()| {
            attributes.insert("bin".to_string(), Value::FALSE);
            attributes.insert("enc".to_string(), Value::str(name.clone()));
            Value::str(self.pipe_encoding_name(&name))
        }))
    }

    /// `method` on `target` when it is a pipe that can be read: a pipe reaches
    /// the `IO::Handle` rows it inherits, but has no entry in the handle table.
    // Cost: see [`Self::io_pipe_read_method`].
    pub(super) fn pipe_text_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance { attributes, .. } = target.view() else {
            return None;
        };
        let pipe = PipeReader::of(&attributes.as_map())?;
        self.io_pipe_read_method(&pipe, method, args)
    }

    /// A reading method of a child's `out`/`err` pipe; `None` for a method
    /// that is not one.
    // Cost: O(n), n = the output left, plus the wait for a live child.
    pub(super) fn io_pipe_read_method(
        &mut self,
        pipe: &PipeReader,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let closing = matches!(
            method,
            "slurp" | "slurp-rest" | "lines" | "words" | "split" | "comb"
        ) && crate::runtime::call_helpers::named_bool(args, "close");
        let result = self.io_pipe_read(pipe, method, args)?;
        if closing {
            pipe.close();
        }
        Some(result)
    }

    // Cost: see [`Self::io_pipe_read_method`].
    fn io_pipe_read(
        &mut self,
        pipe: &PipeReader,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let count = args
            .iter()
            .find(|a| !matches!(a.view(), ValueView::Pair(..)))
            .and_then(numeric_limit_arg);
        // A `:bin` pipe has no decoder, which Rakudo reports as a closed handle.
        if pipe.bin
            && matches!(
                method,
                "get" | "getc" | "lines" | "words" | "readchars" | "split" | "comb"
            )
        {
            return Some(Err(RuntimeError::io_closed(method)));
        }
        // `.lines(:!chomp)` says it for this call.
        let own_chomp;
        let pipe = match crate::runtime::call_helpers::named_value(args, "chomp") {
            Some(chomp) if method == "lines" => {
                own_chomp = PipeReader {
                    chomp: chomp.truthy(),
                    ..pipe.clone()
                };
                &own_chomp
            }
            _ => pipe,
        };
        Some(match method {
            "slurp" | "slurp-rest" | "Str" => {
                if pipe.bin || crate::runtime::call_helpers::named_bool(args, "bin") {
                    let bytes = pipe.with_buffer(PipeBuffer::take_bytes);
                    Ok(Self::make_buf(bytes.unwrap_or_default()))
                } else {
                    self.slurp_pipe_text(pipe).map(Value::str)
                }
            }
            "get" => pipe
                .check_open(method)
                .and_then(|()| self.next_pipe_line(pipe))
                .map(|line| line.unwrap_or(Value::NIL)),
            "lines" => pipe.check_open(method).and_then(|()| {
                let mut lines = Vec::new();
                match count {
                    Some(limit) => {
                        while lines.len() < limit
                            && let Some(line) = self.next_pipe_line(pipe)?
                        {
                            lines.push(line);
                        }
                    }
                    None => {
                        let text = self.slurp_pipe_text(pipe)?;
                        lines.extend(
                            text.split_inclusive(pipe.nl.as_str())
                                .map(|line| pipe.chomped(line)),
                        );
                    }
                }
                Ok(Value::seq(lines))
            }),
            // `words` reads the pipe to its end, whatever its limit.
            "words" => self.slurp_pipe_text(pipe).map(|text| {
                let words = text.split_whitespace().take(count.unwrap_or(usize::MAX));
                Value::seq(words.map(|w| Value::str(w.to_string())).collect())
            }),
            "getc" => self.take_pipe_chars(pipe, 1).map(|c| {
                if c.is_empty() {
                    Value::NIL
                } else {
                    Value::str(c)
                }
            }),
            "readchars" => self
                .take_pipe_chars(pipe, count.unwrap_or(usize::MAX))
                .map(Value::str),
            "read" => {
                let limit = count.unwrap_or(65536);
                let live = match pipe.key {
                    PipeKey::Live { pid, is_err } => live_pipe_lines::read_bytes(pid, is_err, limit),
                    PipeKey::Collected(_) => None,
                };
                let bytes = live.or_else(|| {
                    pipe.with_buffer(|buffer| {
                        let rest = buffer.rest_bytes();
                        let bytes = rest[..limit.min(rest.len())].to_vec();
                        buffer.advance(bytes.len());
                        bytes
                    })
                });
                Ok(Self::make_buf(bytes.unwrap_or_default()))
            }
            "eof" => {
                let live = match pipe.key {
                    PipeKey::Live { pid, is_err } => live_pipe_lines::at_end(pid, is_err),
                    PipeKey::Collected(_) => None,
                };
                Ok(Value::truth(
                    live.or_else(|| pipe.with_buffer(|b| b.at_end())).unwrap_or(true),
                ))
            }
            "split" => self.slurp_pipe_text(pipe).and_then(|text| {
                self.handle_split_method(Value::str(text), without_close(args))
            }),
            "comb" => self.slurp_pipe_text(pipe).and_then(|text| {
                self.dispatch_comb_with_args(Value::str(text), &without_close(args))
                    .unwrap_or_else(|| Ok(Value::seq(Vec::new())))
            }),
            "Supply" => {
                let values = if pipe.bin {
                    let bytes = pipe.with_buffer(PipeBuffer::take_bytes).unwrap_or_default();
                    if bytes.is_empty() {
                        Vec::new()
                    } else {
                        vec![Self::make_buf(bytes)]
                    }
                } else {
                    match self.slurp_pipe_text(pipe) {
                        Ok(text) if text.is_empty() => Vec::new(),
                        Ok(text) => vec![Value::str(text)],
                        Err(err) => return Some(Err(err)),
                    }
                };
                let mut attrs = HashMap::new();
                attrs.insert("live".to_string(), Value::FALSE);
                attrs.insert("values".to_string(), Value::array(values));
                Ok(Value::make_instance(crate::sym!("Supply"), attrs))
            }
            "opened" => Ok(Value::truth(!pipe.is_closed())),
            "gist" => Ok(Value::str_from(if pipe.is_closed() {
                "IO::Pipe<(IO)>(closed)"
            } else {
                "IO::Pipe<(IO)>(opened)"
            })),
            "encoding" => Ok(if pipe.bin {
                Value::NIL
            } else {
                Value::str(self.pipe_encoding_name(pipe.enc.as_deref().unwrap_or("utf8")))
            }),
            _ => return None,
        })
    }
}

/// `args` without the `:close` that `split` and `comb` take on a handle.
// Cost: O(a), a = arguments.
fn without_close(args: &[Value]) -> Vec<Value> {
    args.iter()
        .filter(|a| !matches!(a.view(), ValueView::Pair(k, _) if k == "close"))
        .cloned()
        .collect()
}
