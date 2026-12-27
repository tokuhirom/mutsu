use super::native_methods::*;
use super::*;
use crate::symbol::Symbol;
use super::native_proc_async_stream::{ChunkSinks, StreamOptions, read_output_stream};
use crate::runtime::proc_spawn::{ProcOutput, ProcStdin};
use crate::value::AttrMap;
use std::io::Write;

/// Build a thrown `X::Proc::Async::*` error.
///
/// The exception instance carries only its genuine Raku attributes (`method` /
/// `handle` / `use`); the human-readable text is produced by
/// [`crate::value::exception_message::format_exception_message`] — the very
/// table `.message` / `.Str` / `.gist` consult when an exception has no
/// `message` attribute. Deliberately NOT storing a `message` attribute is what
/// makes the thrown value and a user-constructed
/// `X::Proc::Async::MustBeStarted.new(:method<say>)` render identically; the
/// old code stored the bare class name there, which shadowed the formatter and
/// made every one of these exceptions stringify as its own type name.
/// A method of `Proc::Async`, as its rows in
/// `method_table/io_concurrency/proc_async.rs` name it (ADR-11276 §9.128).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ProcAsyncOp {
    Start,
    Kill,
    Write,
    CloseStdin,
    BindStdin,
    BindStdout,
    BindStderr,
    Ready,
    Stdout,
    Stderr,
    Supply,
    Print,
    Put,
    Say,
    Command,
    Args,
    Enc,
    TranslateNl,
    /// `.path`: the program, the command's first element.
    Path,
    /// `.arg0`: the name the child sees itself called by.
    Arg0,
    WinVerbatimArgs,
    Started,
    W,
    Pid,
    Pty,
    ResizePty,
}

impl ProcAsyncOp {
    /// The method's name, for the exceptions that report it.
    // Cost: O(1).
    pub(crate) fn name(self) -> &'static str {
        match self {
            ProcAsyncOp::Start => "start",
            ProcAsyncOp::Kill => "kill",
            ProcAsyncOp::Write => "write",
            ProcAsyncOp::CloseStdin => "close-stdin",
            ProcAsyncOp::BindStdin => "bind-stdin",
            ProcAsyncOp::BindStdout => "bind-stdout",
            ProcAsyncOp::BindStderr => "bind-stderr",
            ProcAsyncOp::Ready => "ready",
            ProcAsyncOp::Stdout => "stdout",
            ProcAsyncOp::Stderr => "stderr",
            ProcAsyncOp::Supply => "Supply",
            ProcAsyncOp::Print => "print",
            ProcAsyncOp::Put => "put",
            ProcAsyncOp::Say => "say",
            ProcAsyncOp::Command => "command",
            ProcAsyncOp::Args => "args",
            ProcAsyncOp::Enc => "enc",
            ProcAsyncOp::TranslateNl => "translate-nl",
            ProcAsyncOp::Path => "path",
            ProcAsyncOp::Arg0 => "arg0",
            ProcAsyncOp::WinVerbatimArgs => "win-verbatim-args",
            ProcAsyncOp::Started => "started",
            ProcAsyncOp::W => "w",
            ProcAsyncOp::Pid => "pid",
            ProcAsyncOp::Pty => "pty",
            ProcAsyncOp::ResizePty => "resize-pty",
        }
    }
}

pub(in crate::runtime) fn proc_async_error(
    class_name: &str,
    attrs: &[(&str, Value)],
) -> RuntimeError {
    let ex_attrs: AttrMap = attrs.iter().map(|(k, v)| (*k, v.clone())).collect();
    let message = crate::value::exception_message::format_exception_message(class_name, &ex_attrs)
        .unwrap_or_else(|| class_name.to_string());
    let ex = Value::make_instance(Symbol::intern(class_name), ex_attrs);
    RuntimeError {
        exception: Some(Box::new(ex)),
        ..RuntimeError::new(message)
    }
}

impl Interpreter {
    /// `publish` is the receiver's cross-thread publish point. `start` needs it:
    /// it keeps the `.ready` promise as soon as the child is spawned, and whatever
    /// wakes on that promise reads `started`/`pid` off the instance straight away
    /// — long before this handler returns and the dispatcher commits. Publishing
    /// those two *before* the keep is what makes `await $p.ready; $p.kill`
    /// well-defined (tokuhirom/mutsu#7923).
    /// Run `op` on a `Proc::Async` instance: the handler of every row of
    /// `Proc::Async`. The handler works on a copy of the attributes and
    /// commits it through the instance's shared cell; a handler that must
    /// make a write visible before it returns (`start` keeps `.ready` while
    /// it spawns) publishes it through the same cell (ADR-11276 §9.128).
    // Cost: the method's own (`start` spawns the child).
    pub(crate) fn proc_async_call(
        &mut self,
        attributes: &crate::value::InstanceAttrs,
        op: ProcAsyncOp,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let working = attributes.to_map();
        let mut publisher =
            crate::runtime::native_methods::AttrPublisher::new(Some(attributes), working.bits_image());
        let (result, updated) = self.native_proc_async_mut(working, op, args, &mut publisher)?;
        publisher.commit(&updated);
        Ok(result)
    }

    fn native_proc_async_mut(
        &mut self,
        mut attrs: AttrMap,
        op: ProcAsyncOp,
        args: Vec<Value>,
        publish: &mut crate::runtime::native_methods::AttrPublisher<'_>,
    ) -> Result<(Value, AttrMap), RuntimeError> {
        let method = op.name();
        match op {
            // Whether the child runs behind a pseudo-terminal (`:pty`).
            ProcAsyncOp::Pty => Ok((
                if crate::runtime::proc_pty::pty_size_of(&attrs).is_some() {
                    Value::TRUE
                } else {
                    Value::FALSE
                },
                attrs,
            )),
            ProcAsyncOp::ResizePty => {
                let value = self.proc_async_resize_pty(&mut attrs, &args)?;
                Ok((value, attrs))
            }
            ProcAsyncOp::Command
            | ProcAsyncOp::Args
            | ProcAsyncOp::Enc
            | ProcAsyncOp::TranslateNl
            | ProcAsyncOp::Path
            | ProcAsyncOp::Started
            | ProcAsyncOp::W
            | ProcAsyncOp::Arg0
            | ProcAsyncOp::WinVerbatimArgs
            | ProcAsyncOp::Pid => {
                let value = self.native_proc_async_read(&attrs, op)?;
                Ok((value, attrs))
            }
            ProcAsyncOp::Start => {
                if attrs.get("started").is_some_and(|v| v.truthy()) {
                    return Err(proc_async_error("X::Proc::Async::AlreadyStarted", &[]));
                }
                attrs.insert("started".to_string(), Value::TRUE);
                // Publish `started` now, not at commit time: spawning the child is
                // the slow part of this method and it keeps the `.ready` promise
                // on the way, so a thread blocked on `await $p.ready` can read
                // `$p.started` while we are still in here. Rakudo sets its
                // `$!started` attribute first thing in `start` for the same
                // reason, and that write is on the shared object too.
                publish.publish(&attrs);

                // The merged Supply may have been fetched before `.start()`;
                // its later `.tap`/`whenever` registration must still reject
                // the race even though it no longer has the Proc instance.
                if let Some(ValueView::Instance { attributes, .. }) =
                    attrs.get("supply").map(Value::view)
                    && let Some(ValueView::Int(supply_id)) =
                        attributes.as_map().get(crate::sym!("supply_id")).map(Value::view)
                {
                    crate::runtime::native_methods::mark_proc_async_merged_supply_started(
                        supply_id as u64,
                    );
                }

                // Extract command and args
                let mut cmd_arr = match attrs.get("cmd").map(Value::view) {
                    Some(ValueView::Array(arr, ..)) => arr.to_vec(),
                    _ => Vec::new(),
                };
                if let Some(first) = cmd_arr.first().cloned() {
                    let expanded = match first.view() {
                        ValueView::Array(items, ..) => Some(items.to_vec()),
                        ValueView::Seq(items) => Some(items.to_vec()),
                        ValueView::Slip(items) => Some(items.to_vec()),
                        _ => None,
                    };
                    if let Some(mut items) = expanded {
                        if cmd_arr.len() > 1 {
                            items.extend(cmd_arr.into_iter().skip(1));
                        }
                        cmd_arr = items;
                    }
                }
                let (program, cmd_args): (String, Vec<String>) = if cmd_arr.is_empty() {
                    return Err(RuntimeError::new("Proc::Async: no command specified"));
                } else {
                    let prog = cmd_arr[0].to_string_value();
                    let a: Vec<String> = cmd_arr[1..].iter().map(|v| v.to_string_value()).collect();
                    (prog, a)
                };

                // Get stdout/stderr supply IDs
                let stdout_supply_id = attrs.get("stdout").and_then(|v| {
                    if let ValueView::Instance { attributes, .. } = v.view()
                        && let Some(ValueView::Int(id)) =
                            attributes.as_map().get(crate::sym!("supply_id")).map(Value::view)
                    {
                        return Some(id as u64);
                    }
                    None
                });
                let stderr_supply_id = attrs.get("stderr").and_then(|v| {
                    if let ValueView::Instance { attributes, .. } = v.view()
                        && let Some(ValueView::Int(id)) =
                            attributes.as_map().get(crate::sym!("supply_id")).map(Value::view)
                    {
                        return Some(id as u64);
                    }
                    None
                });
                let merged_supply_id = attrs.get("supply").and_then(|v| {
                    if let ValueView::Instance { attributes, .. } = v.view()
                        && let Some(ValueView::Int(id)) =
                            attributes.as_map().get(crate::sym!("supply_id")).map(Value::view)
                    {
                        return Some(id as u64);
                    }
                    None
                });

                // Check if stdout/stderr should deliver binary (Buf) data
                // and how to read it as text otherwise.
                let stdout_options = StreamOptions::of(&attrs, "stdout");
                let stderr_options = StreamOptions::of(&attrs, "stderr");

                // Check if :w flag is set (stdin should be piped)
                let w_flag = attrs.get("w").map(|v| v.truthy()).unwrap_or(false);
                let bound_stdin = attrs.get("stdin_bind").cloned();
                let bound_stdout = attrs.get("stdout_bind").cloned();
                let bound_stderr = attrs.get("stderr_bind").cloned();
                let stdin_bytes = match bound_stdin.as_ref() {
                    Some(value) => self.proc_async_bound_handle_bytes(value)?,
                    None => None,
                };
                let stdin_supply_id = bound_stdin
                    .as_ref()
                    .and_then(proc_async_supply_id_from_value);
                // A bound file is the child's own descriptor, so what it writes
                // arrives as it is, in the order it was written.
                let bound_stdout_file =
                    self.proc_async_bound_output_file(bound_stdout.as_ref())?;
                let bound_stderr_file =
                    self.proc_async_bound_output_file(bound_stderr.as_ref())?;
                let bound_stdin_file =
                    self.proc_async_bound_input_file(bound_stdin.as_ref(), stdin_supply_id);
                let stdin_supply_id = stdin_supply_id.filter(|_| bound_stdin_file.is_none());

                // A stream is captured only when the program actually claimed
                // it: `.stdout`/`.stderr` (which sets `<h>_selected`), the
                // merged `.Supply`, or `bind-stdout`/`bind-stderr`. Rakudo
                // decides exactly this way — at accessor time, not tap time
                // (a Supply fetched before `.start` and tapped after it still
                // receives the output), and an unclaimed stream simply
                // inherits the parent's real fd. mutsu used to pipe both
                // streams unconditionally, so an unclaimed stream's output was
                // read into a channel nobody ever drained and silently
                // vanished instead of appearing on the parent's stdout/stderr.
                // `get_supply_taps` is folded in as a belt-and-braces union,
                // because not every claim goes through a `<h>_selected` write:
                // the read-only `native_proc_async` accessor path has no
                // `&mut self`, and `whenever $proc { ... }` reaches the merged
                // Supply by coercion rather than through the `.Supply` method
                // arm that sets `supply_selected`. A tap on any of the three
                // supplies therefore counts as a claim on its own — losing a
                // claim here would silently drop the output.
                let merged_claimed = attrs.get("supply_selected").is_some_and(|v| v.truthy())
                    || merged_supply_id.is_some_and(|sid| !get_supply_taps(sid).is_empty());
                let claimed = |selected_key: &str, bound: &Option<Value>, sid: Option<u64>| {
                    merged_claimed
                        || attrs.get(selected_key).is_some_and(|v| v.truthy())
                        || bound.as_ref().is_some_and(|v| !v.is_nil())
                        || sid.is_some_and(|sid| !get_supply_taps(sid).is_empty())
                };
                let capture_stdout = claimed("stdout_selected", &bound_stdout, stdout_supply_id);
                let capture_stderr = claimed("stderr_selected", &bound_stderr, stderr_supply_id);

                // Spawn child process synchronously so we get the PID immediately.
                //
                // Honor `.start(:$cwd, :$ENV)`. zef's tar/git/curl shell-outs run
                // with `:cwd($archive.parent)` and a *relative* path
                // (`./foo.tar.gz`), so an ignored `:cwd` made every `zef` extract
                // (and any relative-path child) run in the wrong directory and
                // fail. `:ENV` replaces the child's whole environment with the
                // given hash (Raku semantics), matching Rakudo's `Proc::Async`.
                let mut cwd = None;
                let mut env = None;
                for arg in &args {
                    if let ValueView::Pair(key, val) = arg.view() {
                        match key.as_str() {
                            "cwd" => cwd = Some(val.to_string_value()),
                            "ENV" => {
                                // Accepts anything `.hash` would coerce, not
                                // only a literal Hash -- `:ENV(%*ENV,
                                // |%extra)` parses as a `List` (a Hash
                                // followed by a `Slip` of Pairs); rakudo lets
                                // it through by coercing with hash semantics
                                // (issue #9085).
                                let coerced = crate::runtime::utils::coerce_to_hash(val.clone());
                                if let ValueView::Hash(map) = coerced.view() {
                                    env = Some(
                                        map.iter()
                                            .map(|(k, v)| (k.to_string(), v.to_string_value()))
                                            .collect(),
                                    );
                                }
                            }
                            _ => {}
                        }
                    }
                }
                // No `:ENV` override: explicitly apply mutsu's own `%*ENV`
                // rather than relying on `Command::spawn()`'s default (inherit
                // the OS process environment). `%*ENV` is an ordinary hash that
                // is never mirrored into the process environment (#11241), as
                // in rakudo, so it is the child's whole environment.
                if env.is_none()
                    && let Some(env_hash) = self.process_env_hash()
                    && let ValueView::Hash(map) = env_hash.view()
                {
                    env = Some(
                        map.iter()
                            .map(|(k, v)| (k.to_string(), v.to_string_value()))
                            .collect(),
                    );
                }
                let spawn = crate::runtime::proc_spawn::ProcSpawn {
                    program: program.clone(),
                    args: cmd_args.clone(),
                    cwd,
                    env,
                    arg0: attrs.get("arg0").map(Value::to_string_value),
                    stdin: match bound_stdin_file {
                        Some(file) => ProcStdin::File(file),
                        None if w_flag || bound_stdin.is_some() => ProcStdin::Piped,
                        None => ProcStdin::Inherit,
                    },
                    stdout: match bound_stdout_file {
                        Some(file) => ProcOutput::File(file),
                        None => ProcOutput::piped_if(capture_stdout),
                    },
                    stderr: match bound_stderr_file {
                        Some(file) => ProcOutput::File(file),
                        None => ProcOutput::piped_if(capture_stderr),
                    },
                };
                // `:pty(:rows, :cols)`: the child runs behind a pseudo-terminal
                // whose master the parent reads and writes (`proc_pty`).
                let pty_size = crate::runtime::proc_pty::pty_size_of(&attrs);
                let child_result = match pty_size {
                    Some(size) => spawn
                        .spawn_with_pty(size)
                        .map(|(child, master)| (child, Some(master))),
                    None => spawn.spawn().map(|child| (child, None)),
                };

                // If spawn failed, break all promises with X::OS and return
                if let Err(e) = child_result {
                    let os_error_msg =
                        crate::runtime::native_io::fs_errors::spawn_failure_text(&program, &e);
                    let mut ex_attrs = HashMap::new();
                    ex_attrs.insert("os-error".to_string(), Value::str(os_error_msg.clone()));
                    ex_attrs.insert(
                        "message".to_string(),
                        Value::str(os_error_msg),
                    );
                    let os_error = Value::make_instance(crate::sym!("X::OS"), ex_attrs);
                    attrs.insert("spawn_error".to_string(), os_error.clone());
                    // Published before the break below, for the same reason as
                    // `started`: whoever wakes on the broken `.ready` promise may
                    // ask this object about the failure before we return.
                    publish.publish(&attrs);

                    // Break ready promise if set
                    if let Some(ValueView::Promise(ready)) =
                        attrs.get("ready_promise").map(Value::view)
                    {
                        ready.break_with(os_error.clone(), String::new(), String::new());
                    }

                    // Send Quit to stdout/stderr supply channels so react blocks die
                    if let Some(sid) = stdout_supply_id {
                        let (tx, rx) =
                            super::native_methods::supply_channel::supply_event_channel();
                        if let Ok(mut map) = supply_channel_map().lock() {
                            map.insert(sid, rx);
                        }
                        let _ = tx.send(SupplyEvent::Quit(os_error.clone()));
                    }
                    if let Some(sid) = stderr_supply_id {
                        let (tx, rx) =
                            super::native_methods::supply_channel::supply_event_channel();
                        if let Ok(mut map) = supply_channel_map().lock() {
                            map.insert(sid, rx);
                        }
                        let _ = tx.send(SupplyEvent::Quit(os_error.clone()));
                    }

                    // Return a broken promise
                    let promise = SharedPromise::new();
                    promise.break_with(os_error, String::new(), String::new());
                    return Ok((Value::promise(promise), attrs));
                }

                let (mut child, pty_master) = child_result.unwrap();

                let pid = child.id();
                attrs.insert("pid".to_string(), Value::int(pid as i64));
                // Same reason as `started` above: the `.ready` keep a few lines
                // down hands the pid to another thread, which may then ask this
                // object for it.
                publish.publish(&attrs);

                // Resolve ready promise if set
                if let Some(ValueView::Promise(ready)) = attrs.get("ready_promise").map(Value::view)
                {
                    ready.try_keep(Value::int(pid as i64)).ok();
                }

                // Store stdin in global registry if piped
                let mut stdin_spawned: std::io::Result<()> = Ok(());
                // Behind a pty the writes go to its master, `:w` or not, as in
                // rakudo.
                let stdin_sink = match &pty_master {
                    Some(master) => master
                        .try_clone()
                        .ok()
                        .map(super::native_methods::ProcStdinSink::Pty),
                    None => child
                        .stdin
                        .take()
                        .map(super::native_methods::ProcStdinSink::Pipe),
                };
                if let Some(stdin) = stdin_sink {
                    let stdin_arc = std::sync::Arc::new(std::sync::Mutex::new(Some(stdin)));
                    if (w_flag || pty_master.is_some())
                        && let Ok(mut map) = proc_stdin_map().lock()
                    {
                        map.insert(pid, stdin_arc.clone());
                    }
                    if let Some(bytes) = stdin_bytes {
                        let stdin_arc = stdin_arc.clone();
                        // Deliberately UNREGISTERED: this thread touches only
                        // plain bytes (`Vec<u8>` + `Arc<Mutex<ChildStdin>>`),
                        // never a `Gc` value, and the pipe write can block
                        // indefinitely — registering it would starve the GC's
                        // stop-the-world instead.
                        stdin_spawned = std::thread::Builder::new()
                            .name("proc-stdin".to_string())
                            .spawn(move || {
                                if let Ok(mut guard) = stdin_arc.lock()
                                    && let Some(ref mut stdin) = *guard
                                {
                                    let _ = stdin.write_all(&bytes);
                                    let _ = stdin.flush();
                                }
                                if let Ok(mut guard) = stdin_arc.lock() {
                                    *guard = None;
                                }
                            })
                            .map(drop);
                    } else if let Some(source_supply_id) = stdin_supply_id {
                        let stdin_arc = stdin_arc.clone();
                        // Receives `Value`s (Gc nodes) from the supply channel:
                        // must be a registered GC mutator, with the blocking
                        // recv as a quiescent safe region. Runs no user VM
                        // code, so the default stack suffices.
                        stdin_spawned =
                            crate::runtime::builtins_system::try_spawn_gc_helper_thread(
                                "proc-in",
                                move || {
                                    if let Some(rx) = take_supply_channel(source_supply_id) {
                                        while let Ok(event) =
                                            crate::gc::block_quiescent(|| rx.recv())
                                        {
                                            match event {
                                                SupplyEvent::Emit(value) => {
                                                    if let Ok(mut guard) = stdin_arc.lock()
                                                        && let Some(ref mut stdin) = *guard
                                                    {
                                                        let _ = stdin.write_all(
                                                            value.to_string_value().as_bytes(),
                                                        );
                                                        let _ = stdin.flush();
                                                    }
                                                }
                                                SupplyEvent::Done | SupplyEvent::Quit(_) => break,
                                            }
                                        }
                                    } else {
                                        loop {
                                            if let Some(collected) =
                                                get_supply_collected_output(source_supply_id)
                                            {
                                                if let Ok(mut guard) = stdin_arc.lock()
                                                    && let Some(ref mut stdin) = *guard
                                                {
                                                    let _ = stdin.write_all(collected.as_bytes());
                                                    let _ = stdin.flush();
                                                }
                                                break;
                                            }
                                            crate::gc::block_quiescent(|| {
                                                std::thread::sleep(
                                                    std::time::Duration::from_millis(10),
                                                )
                                            });
                                        }
                                    }
                                    if let Ok(mut guard) = stdin_arc.lock() {
                                        *guard = None;
                                    }
                                },
                            )
                            .map(drop);
                    }
                }
                // A refused stdin feeder (#9401): the child would wait for
                // input that never comes, so end it and break the promise.
                if let Err(e) = stdin_spawned {
                    let _ = child.kill();
                    let _ = child.wait();
                    if let Ok(mut map) = proc_stdin_map().lock() {
                        map.remove(&pid);
                    }
                    let promise = SharedPromise::new();
                    promise.break_with(
                        super::native_proc_async_refusal::refused_thread_exception(e),
                        String::new(),
                        String::new(),
                    );
                    return Ok((Value::promise(promise), attrs));
                }

                // Create streaming channels for stdout/stderr
                // These will be consumed by the react event loop. An unclaimed
                // (inherited) stream has no pipe and therefore no reader
                // thread, so it gets no channel either — otherwise a receiver
                // nobody can ever feed would be left parked in the global map.
                let stdout_channel = stdout_supply_id.filter(|_| capture_stdout).map(|sid| {
                    let (tx, rx) = super::native_methods::supply_channel::supply_event_channel();
                    if let Ok(mut map) = supply_channel_map().lock() {
                        map.insert(sid, rx);
                    }
                    tx
                });
                let stderr_channel = stderr_supply_id.filter(|_| capture_stderr).map(|sid| {
                    let (tx, rx) = super::native_methods::supply_channel::supply_event_channel();
                    if let Ok(mut map) = supply_channel_map().lock() {
                        map.insert(sid, rx);
                    }
                    tx
                });
                // The merged `.Supply` gets a channel of its own, fed by BOTH
                // reader threads. Without it the merge had no live producer at
                // all and could only be served after the child exited, by
                // `replay_proc_taps` off the resulting `Proc` — which the react
                // drive loop never reaches (it settles a `whenever <Promise>`
                // through `is_resolved`/`result_blocking` directly), so
                // `react { whenever $proc { ... } }` collected the output and
                // threw it away. Only created when the merge is actually
                // claimed; an unclaimed one would park a receiver nobody drains.
                let merged_channel = merged_supply_id.filter(|_| merged_claimed).map(|sid| {
                    let (tx, rx) = super::native_methods::supply_channel::supply_event_channel();
                    if let Ok(mut map) = supply_channel_map().lock() {
                        map.insert(sid, rx);
                    }
                    tx
                });
                // Set by a reader that ends its stream with an encoding `quit`:
                // `proc-wait` must not then follow it with a merged `Done`.
                let merged_quit = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));

                // A tap registered on `.stdout`/`.stderr` before `.start()` (the
                // normal order — `X::Proc::Async::TapBeforeSpawn` rejects a
                // `.stdout`/`.stderr` accessor call after start, though a Supply
                // fetched early and tapped late is not itself rejected, so this
                // is a best-effort pass, not the only delivery path) can drain
                // this stream's channel live as the reader thread below produces
                // chunks, instead of waiting for the whole run to finish and
                // replaying it as one chunk (see
                // todo/tickets/procasync-stdout-is-not-incremental.md). Take the
                // channel back out immediately — nothing else has run yet to
                // race for it — and hand it to the same live act-loop pump
                // ordinary channel-backed supplies (signals, sockets, …) use.
                // The handles are joined below, alongside the reader threads,
                // before the child's exit is observed by `await`/`.result` —
                // otherwise a caller could see the Promise settle before the
                // last chunk (or the tap's `done =>`) was actually delivered.
                //
                // Skipped for a `whenever $p.stdout { ... }` registered inside a
                // `react`/`supply` block (`!self.async_state.supply_emit_buffer.is_empty() ||
                // self.async_state.react_active > 0` — the same condition
                // `subtest.rs`'s whenever-registration path itself checks to
                // decide "am I in react mode"; `react_active` alone is not
                // enough because a `whenever`'s SOURCE expression, including
                // this `.start()` call when it is `whenever $p.start { ... }`,
                // runs during react's collection pass, before the drive loop
                // that bumps `react_active` even starts). A `whenever` body
                // there shares lexicals with sibling `whenever`s through the
                // react loop's own single-threaded dispatch, not through a
                // general cross-thread cell — running this tap's callback on
                // a genuinely separate OS thread (as the live pump below
                // does) can leave a write invisible to a sibling `whenever`
                // that reads it (e.g. `whenever $p.stdout { $out ~= $_ }` /
                // `whenever $p.start { … $out … }`; see
                // `t/proc-async.t`'s chained-stdin cases, and
                // `todo/tickets/procasync-stdout-is-not-incremental.md`'s
                // notes on this guard). Plain `.tap()` outside `react` — the
                // shape that ticket reports — is unaffected and still
                // streams live.
                //
                // Also skipped for an `:enc` the reader thread's streaming
                // decoder has no codec for (`get_supply_enc`, set by the "tap"
                // handler from the tap's own effective encoding), a registered
                // `Encoding` of the program's own. The
                // await/result-time replay already decodes the raw bytes
                // with the stream's real encoding (`decode_proc_stream`), so
                // falling back to it here is correct, just not incremental
                // for that (uncommon) case.
                let mut live_tap_handles = Vec::new();
                for sid in [stdout_supply_id, stderr_supply_id, merged_supply_id]
                    .into_iter()
                    .flatten()
                {
                    if !self.async_state.supply_emit_buffer.is_empty()
                        || self.async_state.react_active > 0
                    {
                        continue;
                    }
                    if let Some(enc) = get_supply_enc(sid)
                        && crate::builtins::stream_decoder::Codec::from_label(&enc).is_none()
                    {
                        continue;
                    }
                    // Every registered tap gets its own act loop over its own
                    // subscriber (ADR-0074). Serving only the first one was why
                    // `$p.stdout.tap(...)` twice fed the first tap and left the
                    // second empty, where Raku gives both the whole stream.
                    let tap_cbs = get_supply_taps(sid);
                    if tap_cbs.is_empty() {
                        continue;
                    }
                    let line_modes = get_supply_tap_line_modes(sid);
                    let mut quit_cbs = get_supply_quit_taps(sid).into_iter();
                    let mut done_cbs = get_supply_done_taps(sid).into_iter();
                    for (cb, line_mode) in tap_cbs.into_iter().zip(line_modes) {
                        let Some(rx) = take_supply_channel(sid) else {
                            continue;
                        };
                        let quit_cb = quit_cbs.next();
                        let done_cb = done_cbs.next().filter(|d| !d.is_nil());
                        let thread_interp = self.fork_for_callback();
                        let close_flag = rx.close_flag();
                        let close_id = register_act_loop_close(close_flag.clone());
                        // Consumer-side tap callback: raku does not route its
                        // failure to its own quit handler, so no producer id.
                        live_tap_handles.push(
                            crate::runtime::native_methods::ActLoop {
                                done_cb,
                                quit_cb,
                                close: Some((close_id, close_flag)),
                                is_lines: line_mode.is_some(),
                                line_chomp: line_mode.unwrap_or(true),
                                ..crate::runtime::native_methods::ActLoop::new(thread_interp, cb)
                            }
                            .start(rx, None),
                        );
                    }
                }

                // Take stdout/stderr handles before moving child into thread
                // Behind a pty both of the child's output streams are the
                // master, read as `.stdout`; `.stderr` stays silent.
                let child_stdout: Option<Box<dyn std::io::Read + Send>> = match pty_master {
                    Some(master) => Some(Box::new(crate::runtime::proc_pty::PtyReader(master))),
                    None => child
                        .stdout
                        .take()
                        .map(|out| Box::new(out) as Box<dyn std::io::Read + Send>),
                };
                let child_stderr = child.stderr.take();

                let promise = SharedPromise::new();
                let ret = Value::promise(promise.clone());
                let cmd_arr_clone = cmd_arr.clone();

                // Both readers emit into the merged Supply; each also into its
                // own per-stream Supply. `proc-wait` keeps the last sender clone
                // so it can close the merge after joining both readers.
                let stdout_sinks = ChunkSinks {
                    stream: stdout_channel,
                    merged: merged_channel.clone(),
                };
                let stderr_sinks = ChunkSinks {
                    stream: stderr_channel,
                    merged: merged_channel.clone(),
                };

                // Builds Proc `Value`s (Gc nodes) and resolves the promise:
                // registered GC mutator; its child-wait / joins are quiescent.
                // Runs no user VM code (`keep` dispatches waiters to a fresh
                // user thread), so the default stack suffices.
                let promise_on_refusal = promise.clone();
                let replay_bin = (stdout_options.bin, stderr_options.bin);
                let replay_nl = (stdout_options.translate_nl, stderr_options.translate_nl);
                let spawned = crate::runtime::builtins_system::try_spawn_gc_helper_thread(
                    "proc-wait",
                    move || {
                        // A reader the OS refused (#9401) leaves its stream
                        // unread; the child is killed below and the promise
                        // broken instead of kept.
                        let mut refused: Option<std::io::Error> = None;
                        // One reader thread for each captured stream. They emit
                        // Buf `Value`s (Gc nodes): registered mutators, pipe
                        // reads quiescent. No user VM code: default stack.
                        let mut spawn_reader =
                            |name: &str,
                             reader: Box<dyn std::io::Read + Send>,
                             sinks: ChunkSinks,
                             options: StreamOptions,
                             sid: Option<u64>| {
                                let merged_quit = merged_quit.clone();
                                crate::runtime::builtins_system::try_spawn_gc_helper_thread(
                                    name,
                                    move || {
                                        read_output_stream(reader, &sinks, &options, sid, &merged_quit)
                                    },
                                )
                                .map_err(|e| refused.get_or_insert(e))
                                .ok()
                            };
                        let stdout_handle = child_stdout.and_then(|stdout| {
                            spawn_reader(
                                "proc-out",
                                stdout,
                                stdout_sinks,
                                stdout_options,
                                stdout_supply_id,
                            )
                        });
                        let stderr_handle = child_stderr.and_then(|stderr| {
                            spawn_reader(
                                "proc-err",
                                Box::new(stderr),
                                stderr_sinks,
                                stderr_options,
                                stderr_supply_id,
                            )
                        });

                        if refused.is_some() {
                            let _ = child.kill();
                        }
                        // Wait for child to exit (quiescent for the GC's STW)
                        let status = crate::gc::block_quiescent(|| child.wait());
                        let (exit_code, signal) = status
                            .as_ref()
                            .map(super::builtins_system::exit_status_parts)
                            .unwrap_or((-1, 0));

                        // Join reader threads and collect output
                        let collected_stdout = stdout_handle
                            .and_then(|h| crate::gc::block_quiescent(|| h.join()).ok())
                            .unwrap_or_default();
                        let collected_stderr = stderr_handle
                            .and_then(|h| crate::gc::block_quiescent(|| h.join()).ok())
                            .unwrap_or_default();

                        // The merge ends only once BOTH readers have finished, so
                        // its `Done` belongs here, after the joins above — never in
                        // either reader, which would close the merged Supply while
                        // the other stream was still producing. Skipped when a
                        // reader already `quit` the merge on an encoding error.
                        if let Some(tx) = merged_channel
                            && !merged_quit.load(std::sync::atomic::Ordering::Acquire)
                        {
                            let _ = tx.send(SupplyEvent::Done);
                        }

                        // Join any live tap consumers spawned above: the reader
                        // threads only guarantee the raw bytes were *read*, not that
                        // a live-tapped stream's last chunk (and `done =>`) was
                        // actually delivered to its callback yet.
                        for handle in live_tap_handles {
                            handle.wait();
                        }

                        // Clean up stdin registry
                        if let Ok(mut map) = proc_stdin_map().lock() {
                            map.remove(&pid);
                        }
                        if let Some(sid) = stdout_supply_id {
                            set_supply_collected_output(sid, collected_stdout.clone());
                        }
                        if let Some(sid) = stderr_supply_id {
                            set_supply_collected_output(sid, collected_stderr.clone());
                        }
                        let collected_merged = format!("{}{}", collected_stdout, collected_stderr);
                        if let Some(sid) = merged_supply_id {
                            set_supply_collected_output(sid, collected_merged.clone());
                        }
                        let stdout_taps = stdout_supply_id.map(get_supply_taps).unwrap_or_default();
                        let stderr_taps = stderr_supply_id.map(get_supply_taps).unwrap_or_default();
                        let supply_taps = merged_supply_id.map(get_supply_taps).unwrap_or_default();

                        let mut proc_attrs = HashMap::new();
                        proc_attrs.insert("exitcode".to_string(), Value::int(exit_code));
                        proc_attrs.insert("signal".to_string(), Value::int(signal));
                        proc_attrs.insert(
                            "command".to_string(),
                            Value::array_with_kind(
                                crate::gc::Gc::new(crate::value::ArrayData::new(cmd_arr_clone)),
                                crate::value::ArrayKind::List,
                            ),
                        );
                        proc_attrs.insert("pid".to_string(), Value::int(pid as i64));
                        proc_attrs
                            .insert("stdout_bin".to_string(), Value::truth(replay_bin.0));
                        proc_attrs
                            .insert("stderr_bin".to_string(), Value::truth(replay_bin.1));
                        proc_attrs.insert("stdout_nl".to_string(), Value::truth(replay_nl.0));
                        proc_attrs.insert("stderr_nl".to_string(), Value::truth(replay_nl.1));
                        if let Some(sid) = stdout_supply_id {
                            proc_attrs
                                .insert("stdout_supply_id".to_string(), Value::int(sid as i64));
                        }
                        if let Some(sid) = stderr_supply_id {
                            proc_attrs
                                .insert("stderr_supply_id".to_string(), Value::int(sid as i64));
                        }
                        proc_attrs
                            .insert("collected_stdout".to_string(), Value::str(collected_stdout));
                        proc_attrs
                            .insert("collected_stderr".to_string(), Value::str(collected_stderr));
                        proc_attrs
                            .insert("collected_merged".to_string(), Value::str(collected_merged));
                        proc_attrs.insert("stdout_taps".to_string(), Value::array(stdout_taps));
                        proc_attrs.insert("stderr_taps".to_string(), Value::array(stderr_taps));
                        if let Some(sid) = merged_supply_id {
                            proc_attrs.insert("supply_id".to_string(), Value::int(sid as i64));
                        }
                        proc_attrs.insert("supply_taps".to_string(), Value::array(supply_taps));
                        let proc_val = Value::make_instance(crate::sym!("Proc"), proc_attrs);

                        match refused {
                            Some(e) => promise.break_with(
                                super::native_proc_async_refusal::refused_thread_exception(e),
                                String::new(),
                                String::new(),
                            ),
                            None => promise.keep(proc_val, String::new(), String::new()),
                        }
                    },
                );
                // A refused `proc-wait` (#9401): nothing will ever wait for
                // the child or feed its streams, so end it and break the
                // promise. Its stream channels close with the dropped closure.
                if let Err(e) = spawned {
                    super::native_proc_async_refusal::kill_and_reap(pid);
                    if let Ok(mut map) = proc_stdin_map().lock() {
                        map.remove(&pid);
                    }
                    promise_on_refusal.break_with(
                        super::native_proc_async_refusal::refused_thread_exception(e),
                        String::new(),
                        String::new(),
                    );
                }

                Ok((ret, attrs))
            }
            ProcAsyncOp::Kill => {
                // `started` and `pid` are written into `.start`'s own copy of
                // the instance attributes, so a thread that did not call
                // `.start` never sees them -- `start { await $p.ready; $p.kill }`
                // raised X::Proc::Async::MustBeStarted against a running
                // process (roast/S17-procasync/kill.t). The ready promise is
                // shared by reference and `.start` keeps it with the pid, so it
                // is the cross-thread source of truth for both facts.
                let ready_pid = match attrs.get("ready_promise").map(Value::view) {
                    Some(ValueView::Promise(ready)) if ready.status() == "Kept" => {
                        match ready.result_blocking().view() {
                            ValueView::Int(pid) => Some(pid),
                            _ => None,
                        }
                    }
                    _ => None,
                };
                let started =
                    attrs.get("started").is_some_and(|v| v.truthy()) || ready_pid.is_some();
                let pid = match attrs.get("pid").map(Value::view) {
                    Some(ValueView::Int(pid)) => Some(pid),
                    _ => ready_pid,
                };
                if !started {
                    return Err(proc_async_error(
                        "X::Proc::Async::MustBeStarted",
                        &[("method", Value::str_from("kill"))],
                    ));
                }
                let sig = self.proc_async_signal(args.first())?;
                if pid.is_none() {
                    return Ok((Value::NIL, attrs));
                }
                #[cfg(feature = "native")]
                if let (Some(pid), Ok(sig)) = (pid, i32::try_from(sig)) {
                    // SAFETY: plain syscall on the pid of a child of ours.
                    unsafe {
                        libc::kill(pid as i32, sig);
                    }
                }
                Ok((Value::int(sig), attrs))
            }
            ProcAsyncOp::Write => {
                if !attrs.get("w").is_some_and(|v| v.truthy())
                    && crate::runtime::proc_pty::pty_size_of(&attrs).is_none()
                {
                    return Err(proc_async_error(
                        "X::Proc::Async::OpenForWriting",
                        &[("method", Value::str_from("write"))],
                    ));
                }
                let started = attrs.get("started").is_some_and(|v| v.truthy());
                let has_pid = attrs.contains_key("pid");
                let spawn_failed = attrs.contains_key("spawn_error");
                if !started || (!has_pid && !spawn_failed) {
                    return Err(proc_async_error(
                        "X::Proc::Async::MustBeStarted",
                        &[("method", Value::str_from("write"))],
                    ));
                }
                // If process failed to spawn, die with the spawn error
                if let Some(err) = attrs.get("spawn_error").cloned() {
                    let p = SharedPromise::new();
                    p.break_with(err, String::new(), String::new());
                    return Ok((Value::promise(p), attrs));
                }

                // Write bytes (Buf) to the process's stdin
                let data = args.first().cloned().unwrap_or(Value::NIL);
                let bytes: Vec<u8> = match data.view() {
                    ValueView::Instance {
                        class_name,
                        attributes,
                        ..
                    } if {
                        let cn = class_name.resolve();
                        crate::runtime::utils::is_buf_or_blob_class(&cn)
                    } =>
                    {
                        if crate::value::value_buf::buf_elem_width(&class_name.resolve()) != 1 {
                            return Err(RuntimeError::new(
                                "asyncwritebytes requires a native array of uint8 or int8",
                            ));
                        }
                        crate::value::value_buf::buf_bytes_or_empty(&attributes)
                    }
                    _ => Vec::new(),
                };

                if let Some(ValueView::Int(pid)) = attrs.get("pid").map(Value::view) {
                    let promise =
                        super::native_proc_async_write::write_child_stdin(pid as u32, &bytes);
                    return Ok((promise, attrs));
                }

                // Return a kept Promise
                let p = SharedPromise::new();
                p.keep(Value::TRUE, String::new(), String::new());
                Ok((Value::promise(p), attrs))
            }
            ProcAsyncOp::CloseStdin => {
                if !attrs.get("w").is_some_and(|v| v.truthy())
                    && crate::runtime::proc_pty::pty_size_of(&attrs).is_none()
                {
                    return Err(proc_async_error(
                        "X::Proc::Async::OpenForWriting",
                        &[("method", Value::str_from("close-stdin"))],
                    ));
                }
                let started = attrs.get("started").is_some_and(|v| v.truthy());
                let has_pid = attrs.contains_key("pid");
                if !started {
                    return Err(proc_async_error(
                        "X::Proc::Async::MustBeStarted",
                        &[("method", Value::str_from("close-stdin"))],
                    ));
                }
                if !has_pid {
                    return Ok((Value::TRUE, attrs));
                }
                if let Some(ValueView::Int(pid)) = attrs.get("pid").map(Value::view) {
                    let pid = pid as u32;
                    if let Ok(map) = proc_stdin_map().lock()
                        && let Some(stdin_arc) = map.get(&pid).cloned()
                    {
                        drop(map);
                        if let Ok(mut guard) = stdin_arc.lock() {
                            *guard = None; // Drop the ChildStdin to close it
                        }
                    }
                }
                Ok((Value::TRUE, attrs))
            }
            ProcAsyncOp::BindStdin => {
                if attrs.get("w").is_some_and(|v| v.truthy()) {
                    return Err(proc_async_error(
                        "X::Proc::Async::BindOrUse",
                        &[
                            ("handle", Value::str_from("stdin")),
                            ("use", Value::str_from("use :w")),
                        ],
                    ));
                }
                let bound = args.first().cloned().unwrap_or(Value::NIL);
                attrs.insert("stdin_bind".to_string(), bound);
                Ok((Value::NIL, attrs))
            }
            ProcAsyncOp::BindStdout | ProcAsyncOp::BindStderr => {
                let handle_name = if op == ProcAsyncOp::BindStdout {
                    "stdout"
                } else {
                    "stderr"
                };
                // Rakudo distinguishes the two ways the stream was already
                // claimed: the merged `.Supply` reads as "the output Supply",
                // the per-stream accessor as "the <handle> Supply".
                if attrs.get("supply_selected").is_some_and(|v| v.truthy()) {
                    return Err(proc_async_error(
                        "X::Proc::Async::BindOrUse",
                        &[
                            ("handle", Value::str_from(handle_name)),
                            ("use", Value::str_from("get the output Supply")),
                        ],
                    ));
                }
                if attrs
                    .get(format!("{}_selected", handle_name))
                    .is_some_and(|v| v.truthy())
                {
                    return Err(proc_async_error(
                        "X::Proc::Async::BindOrUse",
                        &[
                            ("handle", Value::str_from(handle_name)),
                            ("use", Value::str(format!("get the {} Supply", handle_name))),
                        ],
                    ));
                }
                let bound = args.first().cloned().unwrap_or(Value::NIL);
                attrs.insert(format!("{}_bind", handle_name), bound);
                Ok((Value::NIL, attrs))
            }
            ProcAsyncOp::Ready => {
                // If spawn failed, return a broken promise with the error
                if let Some(err) = attrs.get("spawn_error").cloned() {
                    let promise = SharedPromise::new();
                    promise.break_with(err, String::new(), String::new());
                    return Ok((Value::promise(promise), attrs));
                }
                // Returns the Promise `.start` keeps with the PID once the
                // process has been spawned. It is built by the constructor, not
                // here: creating it lazily stored it through this handler's own
                // copy of the instance attributes, so `start { await $p.ready }`
                // running before (or on another thread from) `.start` awaited a
                // promise nobody held and deadlocked.
                let ready = match attrs.get("ready_promise").map(Value::view) {
                    Some(ValueView::Promise(p)) => p.clone(),
                    // A Proc::Async built by some other path still gets a working
                    // promise, kept immediately when the process already runs.
                    _ => {
                        let p = SharedPromise::new();
                        attrs.insert("ready_promise".to_string(), Value::promise(p.clone()));
                        p
                    }
                };
                if let Some(ValueView::Int(pid)) = attrs.get("pid").map(Value::view) {
                    ready.try_keep(Value::int(pid)).ok();
                }
                Ok((Value::promise(ready), attrs))
            }
            ProcAsyncOp::Stdout | ProcAsyncOp::Stderr => {
                if attrs
                    .get(format!("{}_bind", method))
                    .is_some_and(|v| !v.is_nil())
                {
                    return Err(proc_async_error(
                        "X::Proc::Async::BindOrUse",
                        &[
                            ("handle", Value::str_from(method)),
                            ("use", Value::str(format!("get the {} Supply", method))),
                        ],
                    ));
                }
                if attrs.get("supply_selected").is_some_and(|v| v.truthy()) {
                    return Err(proc_async_error("X::Proc::Async::SupplyOrStd", &[]));
                }
                let requested_bin = args.iter().any(
                    |arg| matches!(arg.view(), ValueView::Pair(key, value) if key == "bin" && value.truthy()),
                );
                let mode_key = format!("{}_mode", method);
                if let Some(prev) = attrs.get(&mode_key).and_then(|v| match v.view() {
                    ValueView::Str(s) => Some(s.to_string()),
                    _ => None,
                }) {
                    let requested = if requested_bin { "bin" } else { "text" };
                    if prev != requested {
                        return Err(proc_async_error(
                            "X::Proc::Async::CharsOrBytes",
                            &[("handle", Value::str_from(method))],
                        ));
                    }
                }
                if op == ProcAsyncOp::Stdout {
                    attrs.insert("stdout_selected".to_string(), Value::TRUE);
                } else {
                    attrs.insert("stderr_selected".to_string(), Value::TRUE);
                }
                attrs.insert(
                    mode_key,
                    Value::str_from(if requested_bin { "bin" } else { "text" }),
                );
                if attrs.get("started").is_some_and(|v| v.truthy()) {
                    return Err(proc_async_error(
                        "X::Proc::Async::TapBeforeSpawn",
                        &[("handle", Value::str_from(method))],
                    ));
                }
                StreamOptions::record(&mut attrs, method, &args);
                // A per-tap `:enc` (e.g. `$proc.stdout(:enc('latin-1'))`) overrides
                // the constructor `:enc` for this stream's decode. Return a Supply
                // whose `enc` attribute carries the override so the tap records it.
                let value = attrs.get(method).cloned().unwrap_or(Value::NIL);
                let value = if let Some(enc_pair) = args.iter().find_map(|arg| match arg.view() {
                    ValueView::Pair(key, v) if key == "enc" => Some(v.to_string_value()),
                    _ => None,
                }) {
                    if let ValueView::Instance {
                        class_name,
                        attributes,
                        ..
                    } = value.view()
                    {
                        let mut new_attrs = attributes.as_map().clone();
                        new_attrs.insert("enc".to_string(), Value::str(enc_pair));
                        Value::make_instance(class_name, new_attrs)
                    } else {
                        value
                    }
                } else {
                    value
                };
                Ok((value, attrs))
            }
            ProcAsyncOp::Supply => {
                if attrs.get("stdout_bind").is_some_and(|v| !v.is_nil()) {
                    return Err(proc_async_error(
                        "X::Proc::Async::BindOrUse",
                        &[
                            ("handle", Value::str_from("stdout")),
                            ("use", Value::str_from("get the output Supply")),
                        ],
                    ));
                }
                if attrs.get("stderr_bind").is_some_and(|v| !v.is_nil()) {
                    return Err(proc_async_error(
                        "X::Proc::Async::BindOrUse",
                        &[
                            ("handle", Value::str_from("stderr")),
                            ("use", Value::str_from("get the output Supply")),
                        ],
                    ));
                }
                if attrs.get("stdout_selected").is_some_and(|v| v.truthy())
                    || attrs.get("stderr_selected").is_some_and(|v| v.truthy())
                {
                    return Err(proc_async_error("X::Proc::Async::SupplyOrStd", &[]));
                }
                attrs.insert("supply_selected".to_string(), Value::TRUE);
                // `.Supply(:bin)` delivers the merged output as `Buf`s: both
                // readers emit bytes into the merged channel.
                let requested_bin = args.iter().any(
                    |arg| matches!(arg.view(), ValueView::Pair(key, value) if key == "bin" && value.truthy()),
                );
                if requested_bin {
                    attrs.insert("stdout_mode".to_string(), Value::str_from("bin"));
                    attrs.insert("stderr_mode".to_string(), Value::str_from("bin"));
                }
                StreamOptions::record(&mut attrs, "stdout", &args);
                StreamOptions::record(&mut attrs, "stderr", &args);
                Ok((attrs.get("supply").cloned().unwrap_or(Value::NIL), attrs))
            }
            ProcAsyncOp::Print | ProcAsyncOp::Put | ProcAsyncOp::Say => {
                if !attrs.get("w").is_some_and(|v| v.truthy())
                    && crate::runtime::proc_pty::pty_size_of(&attrs).is_none()
                {
                    return Err(proc_async_error(
                        "X::Proc::Async::OpenForWriting",
                        &[("method", Value::str_from(method))],
                    ));
                }
                let started = attrs.get("started").is_some_and(|v| v.truthy());
                let has_pid = attrs.contains_key("pid");
                let spawn_failed = attrs.contains_key("spawn_error");
                if !started || (!has_pid && !spawn_failed) {
                    return Err(proc_async_error(
                        "X::Proc::Async::MustBeStarted",
                        &[("method", Value::str_from(method))],
                    ));
                }
                if let Some(err) = attrs.get("spawn_error").cloned() {
                    let p = SharedPromise::new();
                    p.break_with(err, String::new(), String::new());
                    return Ok((Value::promise(p), attrs));
                }
                // Write string to stdin of process, encoded with the constructor
                // `:enc` (`say`/`put` add a trailing newline).
                let s = self.proc_async_stdin_text(op, &args)?;
                let enc = attrs
                    .get("enc")
                    .map(Value::to_string_value)
                    .unwrap_or_else(|| "utf-8".to_string());
                let bytes = self
                    .encode_with_encoding(&s, &enc)
                    .unwrap_or_else(|_| s.as_bytes().to_vec());
                if let Some(ValueView::Int(pid)) = attrs.get("pid").map(Value::view) {
                    let promise =
                        super::native_proc_async_write::write_child_stdin(pid as u32, &bytes);
                    return Ok((promise, attrs));
                }
                let p = SharedPromise::new();
                p.keep(Value::TRUE, String::new(), String::new());
                Ok((Value::promise(p), attrs))
            }
        }
    }
}

fn proc_async_supply_id_from_value(value: &Value) -> Option<u64> {
    if let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = value.view()
        && crate::value::supply_class::is_supply_class(class_name)
        && let Some(ValueView::Int(sid)) = attributes.as_map().get(crate::sym!("supply_id")).map(Value::view)
        && sid >= 0
    {
        return Some(sid as u64);
    }
    None
}
