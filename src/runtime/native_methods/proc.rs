use crate::runtime::*;

use super::state::proc_stdin_map;
use crate::value::AttrMap;

/// The `X::Proc::Unsuccessful` that sinking `val` throws: `val` is a
/// finished `Proc` whose child exited non-zero or was killed by a signal.
/// `None` for anything else, including a still-live Proc (`run(:in, ...)`
/// carries a placeholder exit code of -1 until it is finalized). Shared by
/// the sink statement (`OpCode::SinkPop`) and the `.sink` method, which
/// rakudo's `sink` prefix calls.
// Cost: O(1), plus O(c) to render the message, c = the command's length.
pub(crate) fn proc_unsuccessful_sink_error(val: &Value) -> Option<RuntimeError> {
    // A tag probe first: almost every sunk value is not an Instance at all,
    // and a lazy Match (never a Proc) stays unforced.
    if !is_proc_object(val, val.plain_instance_class()?) {
        return None;
    }
    let ValueView::Instance { attributes, .. } = val.view() else {
        return None;
    };
    let attrs = attributes.as_map();
    // A signal-killed child reports `exitcode = 0` (see `exit_status_parts`),
    // so the signal is the only evidence that it was unsuccessful.
    let (exitcode, signal) = crate::value::proc_status::exit_status(&attrs);
    let has_run = attrs.get("exitcode").is_some_and(|code| matches!(code.view(), ValueView::Int(_)));
    if !has_run || (exitcode, signal) == (0, 0) {
        return None;
    }
    // Rakudo names the program (`$.proc.command[0]`), not the whole command line.
    let command = attrs
        .get("command")
        .and_then(|v| {
            crate::runtime::utils::value_to_list(v)
                .first()
                .map(|p| p.to_string_value())
        })
        .unwrap_or_default();
    // When the command could not be spawned at all (exit code -1), rakudo
    // reports the underlying OS error in the message.
    let os_error = attrs
        .get("os-error")
        .and_then(|v| v.as_str().map(str::to_string));
    let msg = match &os_error {
        Some(oe) => format!(
            "The spawned command '{command}' exited unsuccessfully (exit code: {exitcode}, signal: {signal})\n(OS error = {oe})"
        ),
        None => format!(
            "The spawned command '{command}' exited unsuccessfully (exit code: {exitcode}, signal: {signal})"
        ),
    };
    let mut ex_attrs = std::collections::HashMap::new();
    ex_attrs.insert("message".to_string(), Value::str(msg.clone()));
    ex_attrs.insert("proc".to_string(), val.clone());
    let exception = Value::make_instance(crate::sym!("X::Proc::Unsuccessful"), ex_attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(exception));
    Some(err)
}

/// The attribute writes a re-run makes, for `InstanceAttrs::write_keys`.
pub(crate) type AttrWrites = Vec<(Symbol, Option<Value>)>;

/// The attribute of a `Proc` that holds the stream options its constructor was
/// given, as named arguments (`Interpreter::ctor_proc`).
pub(crate) const PROC_OPTIONS: &str = "__mutsu_proc_options";

/// Whether an object of a class derived from `Proc` has been made.
static HAS_DERIVED_PROC: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Note that an object of a class derived from `Proc` is being made.
// Cost: O(1).
pub(crate) fn note_derived_proc() {
    HAS_DERIVED_PROC.store(true, std::sync::atomic::Ordering::Relaxed);
}

/// Whether `val`, an instance of `class`, is a `Proc` or an object of a class
/// derived from it.
// Cost: O(1), one relaxed load for a program without such a class.
pub(crate) fn is_proc_object(val: &Value, class: Symbol) -> bool {
    class == crate::sym!("Proc")
        || HAS_DERIVED_PROC.load(std::sync::atomic::Ordering::Relaxed)
            && matches!(val.view(), ValueView::Instance { attributes, .. }
                if attributes.contains_key(PROC_OPTIONS))
}

impl Interpreter {
    /// `Proc.spawn` / `Proc.shell` of a Proc with `attributes`: run a command
    /// with the stream options the Proc was made with and answer the attributes
    /// that change, with whether the program started. They never answer the
    /// Proc itself, so using them in sink context does not throw
    /// X::Proc::Unsuccessful. A program that did not start leaves the previous
    /// `.pid` untouched, whereas `shell` always starts a shell.
    // Cost: the child's run, plus O(a) for a = the attributes copied.
    pub(crate) fn proc_respawn(
        &mut self,
        attributes: &AttrMap,
        args: &[Value],
        shell: bool,
    ) -> Result<(Value, AttrWrites), RuntimeError> {
        let mut args = args.to_vec();
        if let Some(options) = attributes.get(PROC_OPTIONS) {
            args.extend(crate::runtime::utils::value_to_list(options));
        }
        let new_proc = if shell {
            self.builtin_shell(&args)?
        } else {
            self.builtin_run(&args)?
        };
        let ValueView::Instance {
            attributes: new_attrs,
            ..
        } = new_proc.view()
        else {
            return Ok((Value::FALSE, Vec::new()));
        };
        let new_attrs = new_attrs.as_map();
        // Without a pid the program could not be started at all.
        let has_started = matches!(new_attrs.get("pid").map(Value::view), Some(ValueView::Int(1..)));
        let keys: &[&str] = if has_started {
            // `live` and the options of its pipes are those of a child whose
            // input is written while it runs.
            &["pid", "command", "in", "out", "err", "exitcode", "signal", "live", "bin", "nl", "enc", "chomp"]
        } else {
            &["command", "exitcode", "signal", "os-error"]
        };
        let updates = keys
            .iter()
            .filter(|key| new_attrs.contains_key(**key) || (has_started && attributes.contains_key(**key)))
            .map(|key| {
                let value = new_attrs.get(*key).cloned();
                // A pipe read before the program started stays the Proc's pipe.
                let kept = value.as_ref().and_then(|new| {
                    let waiting = attributes.get(*key)?;
                    match (waiting.view(), new.view()) {
                        (
                            ValueView::Instance { attributes: old, class_name, .. },
                            ValueView::Instance { attributes: new, .. },
                        ) if class_name == crate::sym!("IO::Pipe") && !attributes.contains_key("live") => {
                            old.write_keys(new.to_map().iter().map(|(k, v)| (*k, Some(v.clone()))).collect());
                            Some(waiting.clone())
                        }
                        _ => None,
                    }
                });
                (Symbol::intern(key), kept.or(value))
            })
            .collect();
        Ok((Value::truth(has_started), updates))
    }

    // --- Proc::Async immutable ---

    pub(in crate::runtime) fn native_proc_async_read(
        &self,
        attributes: &AttrMap,
        op: crate::runtime::native_proc_async::ProcAsyncOp,
    ) -> Result<Value, RuntimeError> {
        use crate::runtime::native_proc_async::ProcAsyncOp;
        match op {
            ProcAsyncOp::Command => {
                let mut cmd = attributes
                    .get("cmd")
                    .cloned()
                    .unwrap_or(Value::array(Vec::new()));
                let replacement = if let ValueView::Array(items, ..) = cmd.view()
                    && items.len() == 1
                {
                    match items[0].view() {
                        ValueView::Array(inner, kind) => {
                            Some(Value::array_with_kind(inner.clone(), kind))
                        }
                        ValueView::Seq(inner) => Some(Value::real_array(inner.to_vec())),
                        ValueView::Slip(inner) => Some(Value::real_array(inner.to_vec())),
                        _ => None,
                    }
                } else {
                    None
                };
                if let Some(r) = replacement {
                    cmd = r;
                }
                // .command returns a List in Raku
                let list_items = if let ValueView::Array(items, _) = cmd.view() {
                    Some(items.clone())
                } else {
                    None
                };
                if let Some(items) = list_items {
                    Ok(Value::array_with_kind(items, ArrayKind::List))
                } else {
                    Ok(cmd)
                }
            }
            // The array `.command` is a List of.
            ProcAsyncOp::Args => {
                let command = self.native_proc_async_read(attributes, ProcAsyncOp::Command)?;
                Ok(match command.view() {
                    ValueView::Array(items, _) => Value::real_array(items.to_vec()),
                    _ => command,
                })
            }
            ProcAsyncOp::Enc => {
                let enc = attributes.get("enc").cloned();
                // Rakudo's default is `utf8`, mutsu's own spelling `utf-8`.
                Ok(match enc {
                    Some(enc) if enc.to_string_value() != "utf-8" => enc,
                    _ => Value::str_from("utf8"),
                })
            }
            ProcAsyncOp::TranslateNl => {
                Ok(attributes.get("translate-nl").cloned().unwrap_or(Value::TRUE))
            }
            // Rakudo's (deprecated) `.path`: the program, `.command`'s first
            // element (Proc::Async::Timeout reports it).
            ProcAsyncOp::Path => {
                let command = self.native_proc_async_read(attributes, ProcAsyncOp::Command)?;
                Ok(match command.view() {
                    ValueView::Array(items, _) => items.first().cloned().unwrap_or(Value::NIL),
                    _ => command,
                })
            }
            ProcAsyncOp::Started => Ok(attributes.get("started").cloned().unwrap_or(Value::FALSE)),
            // `Any` unless `:w` was passed.
            ProcAsyncOp::W => Ok(attributes
                .get("w")
                .cloned()
                .unwrap_or_else(|| Value::package(crate::sym!("Any")))),
            ProcAsyncOp::Arg0 => match attributes.get("arg0") {
                Some(name) => Ok(name.clone()),
                None => self.native_proc_async_read(attributes, ProcAsyncOp::Path),
            },
            ProcAsyncOp::WinVerbatimArgs => Ok(attributes
                .get("win-verbatim-args")
                .cloned()
                .unwrap_or(Value::FALSE)),
            ProcAsyncOp::Pid => {
                if let Some(ValueView::Int(pid)) = attributes.get("pid").map(Value::view) {
                    let promise = SharedPromise::new();
                    promise.keep(Value::int(pid), String::new(), String::new());
                    Ok(Value::promise(promise))
                } else if let Some(p) = attributes.get("ready_promise")
                    && matches!(p.view(), ValueView::Promise(_))
                {
                    Ok(p.clone())
                } else {
                    Ok(Value::promise(SharedPromise::new()))
                }
            }
            _ => Ok(Value::NIL),
        }
    }

    // --- Proc immutable ---

    /// The finalized `exitcode`, `signal`, `out` or `err` of a live proc (one
    /// run with `:in`), whose child is reaped on the first such read; `in`
    /// answers its stdin pipe. `None` for a proc that is not live.
    // Cost: O(o), o = bytes of output collected when the child is reaped.
    pub(crate) fn proc_live_stream(attributes: &AttrMap, field: ProcStream) -> Option<Value> {
        let is_live = matches!(
            attributes.get("live").map(Value::view),
            Some(ValueView::Bool(true))
        );
        if !is_live {
            return None;
        }
        let pid = match attributes.get("pid").map(Value::view) {
            Some(ValueView::Int(p)) => p,
            _ => -1,
        };
        match field {
            // .in returns the stored IO::Pipe for stdin
            ProcStream::In => return Some(attributes.get("in").cloned().unwrap_or(Value::NIL)),
            // .out / .err on a live proc: return a "live" IO::Pipe
            ProcStream::Out | ProcStream::Err => {
                let kind = if field == ProcStream::Out { "out" } else { "err" };
                // Set only for a stream that is not captured.
                if let Some(absent) = attributes.get(kind) {
                    return Some(absent.clone());
                }
                let mut pipe_attrs = HashMap::new();
                pipe_attrs.insert("live-pid".to_string(), Value::int(pid));
                pipe_attrs.insert("pipe-type".to_string(), Value::str_from(kind));
                for key in ["nl", "enc", "chomp"] {
                    if let Some(v) = attributes.get(key) {
                        pipe_attrs.insert(key.to_string(), v.clone());
                    }
                }
                if matches!(
                    attributes.get("bin").map(Value::view),
                    Some(ValueView::Bool(true))
                ) {
                    pipe_attrs.insert("bin".to_string(), Value::TRUE);
                }
                return Some(Value::make_instance(
                    crate::sym!("IO::Pipe"),
                    pipe_attrs,
                ));
            }
            ProcStream::Exitcode | ProcStream::Signal => {}
        }
        let (exitcode, signal) = reap_live_proc(pid)?;
        Some(Value::int(match field {
            ProcStream::Signal => signal,
            _ => exitcode,
        }))
    }

}

/// The exit code and the signal of the live child `pid`, reaped by the first
/// call. `None` for a pid that is no live child's.
// Cost: O(o), o = bytes of output collected by the first call, plus the wait.
pub(crate) fn reap_live_proc(pid: i64) -> Option<(i64, i64)> {
    finalize_live_proc(pid, true);
    let reaped = super::super::builtins_system::finalized_proc_map().lock().ok()?;
    let child = reaped.get(&pid)?;
    Some((child.exitcode, child.signal))
}

/// Reap the live child `pid` once: collect its output and cache its status in
/// the finalized-proc map, closing its stdin first if `close_stdin`.
// Cost: O(o), o = bytes of output collected.
pub(crate) fn finalize_live_proc(pid: i64, close_stdin: bool) {
    use crate::runtime::pipe_buffer::PipeBuffer;
    // The map stays locked until the results are cached: another thread asking
    // about this child waits for them.
    let Ok(mut live) = super::super::builtins_system::live_proc_map().lock() else {
        return;
    };
    let Some(mut state) = live.remove(&pid) else {
        return;
    };
    if close_stdin && let Ok(mut stdin_map) = proc_stdin_map().lock() {
        stdin_map.remove(&(pid as u32));
    }
    // What a line-at-a-time read took ahead precedes the rest of the pipe.
    let collect = |is_err: bool, rest: Option<Vec<u8>>| {
        let mut bytes = crate::runtime::live_pipe_lines::take_pending(pid, is_err);
        bytes.extend(rest.unwrap_or_default());
        PipeBuffer::new(bytes)
    };
    let stdout = state.capture_out.then(|| state.child.stdout.take()).flatten();
    let stderr = state.capture_err.then(|| state.child.stderr.take()).flatten();
    let (out, err) =
        crate::runtime::exit_aware_read::slurp_pipes(stdout, stderr).unwrap_or_default();
    let captured_out = state.capture_out.then(|| collect(false, out));
    let captured_err = state.capture_err.then(|| collect(true, err));
    let (exitcode, signal): (i64, i64) =
        match crate::runtime::builtins_system_proc_wait::wait_child(&mut state.child)
            // A pending worker `exit` (#13092): the interpreter is
            // halted and unwinds; the status read here is discarded.
            .unwrap_or_else(|_| Err(std::io::Error::other("exit pending")))
        {
            Ok(status) => super::super::builtins_system::exit_status_parts(&status),
            Err(_) => (-1i64, 0i64),
        };
    if let Ok(mut finalized) = super::super::builtins_system::finalized_proc_map().lock() {
        finalized.insert(
            pid,
            super::super::builtins_system::FinalizedProc {
                exitcode,
                signal,
                captured_out,
                captured_err,
            },
        );
    }
}

/// The streams and status of a live proc that its child's reaping decides.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum ProcStream {
    Exitcode,
    Signal,
    Out,
    Err,
    In,
}
