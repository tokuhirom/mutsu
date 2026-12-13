use super::builtins_system::*;
use super::*;

impl Interpreter {
    #[cfg(all(unix, feature = "native"))]
    fn make_merged_output_pipe()
    -> Result<(std::process::Stdio, std::process::Stdio, std::fs::File), RuntimeError> {
        use std::os::fd::{FromRawFd, OwnedFd};

        let fds = super::cloexec_pipe::cloexec_pipe()
            .map_err(|err| RuntimeError::new(format!("Cannot create :merge pipe: {err}")))?;
        // SAFETY: both fds were just created and are owned by nobody else;
        // ownership moves to the Rust types below.
        let reader = unsafe { std::fs::File::from_raw_fd(fds[0]) };
        let writer = unsafe { OwnedFd::from_raw_fd(fds[1]) };
        let stderr_writer = writer
            .try_clone()
            .map_err(|err| RuntimeError::new(format!("Cannot duplicate :merge pipe: {err}")))?;
        Ok((
            std::process::Stdio::from(writer),
            std::process::Stdio::from(stderr_writer),
            reader,
        ))
    }

    /// `run`'s object arguments as their `.Str` (rakudo stringifies every
    /// argument): an `IO::Path` with a role mixed in (`$p does R`, Temp::Path's
    /// `make-temp-path`) or a user class names its file, not its type. A plain
    /// `IO::Path` program stays as it is, so `builtin_run` still sees it.
    // Cost: O(a) for a = the arguments, plus one `.Str` call per object.
    pub(super) fn stringify_run_object_args(
        &mut self,
        args: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        let mut out = Vec::with_capacity(args.len());
        for (idx, arg) in args.into_iter().enumerate() {
            let plain = arg.unwrap_varref();
            let stringify = match plain.view() {
                ValueView::Instance { class_name, .. } => idx > 0 || class_name != crate::sym!("IO::Path"),
                _ => false,
            };
            if stringify {
                out.push(Value::str(self.stringify_value(plain.clone())?));
            } else {
                out.push(arg);
            }
        }
        Ok(out)
    }

    /// `run(...)`: [`Self::run_proc`], then the `:nl` separator onto the Proc
    /// and its captured pipes.
    pub(super) fn builtin_run(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        let proc = self.run_proc(args)?;
        let opts = Self::extract_proc_options(args, 0);
        Ok(Self::tag_proc_nl(proc, opts.nl, opts.enc))
    }

    /// Record `:nl` and `:enc` on a Proc and on the `out`/`err` pipes it
    /// already holds: a pipe's `lines`/`get` split on the separator and
    /// decode with the encoding (Shell::Capture's `:nl('#')`,
    /// `:enc('ISO-8859-1')`). A live Proc's pipes are made later from the
    /// Proc, which passes both on.
    // Cost: O(1).
    fn tag_proc_nl(proc: Value, nl: Option<String>, enc: Option<String>) -> Value {
        let tags: Vec<(&str, String)> = [("nl", nl), ("enc", enc)]
            .into_iter()
            .filter_map(|(k, v)| v.map(|v| (k, v)))
            .collect();
        if tags.is_empty() {
            return proc;
        }
        if let ValueView::Instance { attributes, .. } = proc.view() {
            let pipes: Vec<Value> = {
                let map = attributes.as_map();
                ["out", "err"].iter().filter_map(|s| map.get(*s).cloned()).collect()
            };
            for pipe in pipes {
                if let ValueView::Instance { attributes: pa, .. } = pipe.view() {
                    for (k, v) in &tags {
                        pa.insert(k.to_string(), Value::str(v.clone()));
                    }
                }
            }
            for (k, v) in tags {
                attributes.insert(k.to_string(), Value::str(v));
            }
        }
        proc
    }

    fn run_proc(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.is_empty() {
            return Ok(Self::make_proc_instance(
                -1,
                0,
                0,
                Value::str(String::new()),
                None,
                None,
            ));
        }

        // Collect positional string args and named options
        let mut positional: Vec<String> = Vec::new();
        let mut first_arg_io_path = false;
        for (idx, arg) in args.iter().enumerate() {
            let arg = arg.unwrap_varref();
            match arg.view() {
                ValueView::Hash(_) | ValueView::Pair(_, _) => {}
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } if idx == 0 && class_name.resolve() == "IO::Path" => {
                    first_arg_io_path = true;
                    if let Some(path) = attributes.as_map().get("path").map(Value::to_string_value)
                    {
                        positional.push(path);
                    } else {
                        positional.push(arg.to_string_value());
                    }
                }
                ValueView::Array(elems, _) => {
                    for elem in elems.iter() {
                        positional.push(Value::to_string_value(elem));
                    }
                }
                // A Seq/Slip (e.g. from `run (|@cmd).grep(...)`) is an iterable and
                // flattens into the argument list just like an Array, matching Raku's
                // slurpy `*@args` behavior for `run`.
                ValueView::Seq(elems) | ValueView::HyperSeq(elems) | ValueView::RaceSeq(elems) => {
                    for elem in elems.iter() {
                        positional.push(Value::to_string_value(elem));
                    }
                }
                ValueView::Slip(elems) => {
                    for elem in elems.iter() {
                        positional.push(Value::to_string_value(elem));
                    }
                }
                _ => {
                    positional.push(arg.to_string_value());
                }
            }
        }

        let mut opts = Self::extract_proc_options(args, 0);
        // Rakudo's :merge captures the combined stdout/stderr stream in .out
        // for run() when no explicit :out(False) disables capture. Keep this
        // separate from capture_err: a merged Proc exposes the data through
        // .out and leaves .err undefined.
        if opts.merge && !opts.out_explicit {
            opts.capture_out = true;
        }

        if positional.is_empty() {
            return Ok(Self::make_proc_instance(
                -1,
                0,
                0,
                Value::str(String::new()),
                opts.capture_err.then(String::new),
                opts.capture_out.then(String::new),
            ));
        }

        let program = &positional[0];
        let rest_args = &positional[1..];

        // Build the command tuple for .command attribute
        let command_val = Value::array(positional.iter().map(|s| Value::str(s.clone())).collect());
        // run() defaults the child's working directory to the dynamic $*CWD
        // (set by `indir`), not the interpreter process's actual cwd.
        let opts_cwd = opts
            .cwd
            .clone()
            .or_else(|| self.get_dynamic_string("$*CWD"));
        // No `:env` override: explicitly apply mutsu's own `%*ENV` rather than
        // relying on `Command::spawn()`'s default OS-level inheritance —
        // `%*ENV` is an ordinary hash that is never mirrored into the process
        // environment (#11241), as in rakudo (`native_proc_async.rs`'s
        // `.start()` does the same for `Proc::Async`).
        // The hash is the child's whole environment, as in rakudo: a key
        // deleted from `%*ENV` must not be inherited from the process
        // environment, which `%*ENV` writes never touch (#11241).
        let opts_env: Option<HashMap<String, String>> = if opts.env_explicit {
            Some(opts.env.clone())
        } else {
            match self.process_env_hash().as_ref().map(Value::view) {
                Some(ValueView::Hash(map)) => Some(
                    map.iter()
                        .map(|(k, v)| (k.clone(), v.to_string_value()))
                        .collect(),
                ),
                _ => None,
            }
        };

        let mut cmd = Command::new(program);
        Self::apply_run_args(&mut cmd, rest_args, opts.win_verbatim_args);

        // Handle :out with IO::Handle — redirect stdout to that file
        let mut stdout_file_for_merge: Option<std::fs::File> = None;
        let merge_to_capture = opts.merge && opts.capture_out && opts.out_handle_id.is_none();
        let mut merged_output_reader: Option<std::fs::File> = None;
        if let Some(handle_id) = opts.out_handle_id {
            let (cloned, merge_file) = self.out_handle_files(handle_id, opts.merge)?;
            stdout_file_for_merge = merge_file;
            cmd.stdout(std::process::Stdio::from(cloned));
        } else if merge_to_capture {
            #[cfg(all(unix, feature = "native"))]
            {
                let (stdout, stderr, reader) = Self::make_merged_output_pipe()?;
                merged_output_reader = Some(reader);
                cmd.stdout(stdout);
                cmd.stderr(stderr);
            }
            #[cfg(not(all(unix, feature = "native")))]
            {
                // The native Unix path above uses one OS pipe for both file
                // descriptors. Keep the capture behavior on targets without
                // that primitive; those targets do not provide the same
                // process support as the native build.
                cmd.stdout(std::process::Stdio::piped());
                cmd.stderr(std::process::Stdio::piped());
            }
        } else if opts.capture_out {
            cmd.stdout(std::process::Stdio::piped());
        } else if opts.out_explicit {
            cmd.stdout(std::process::Stdio::null());
        } else {
            cmd.stdout(std::process::Stdio::inherit());
        }
        if opts.merge && !merge_to_capture {
            if let Some(file) = stdout_file_for_merge {
                cmd.stderr(std::process::Stdio::from(file));
            } else {
                // :merge without :out(file) — stderr goes to same pipe as stdout
                cmd.stderr(std::process::Stdio::piped());
            }
        } else if merge_to_capture {
            // Both streams were configured above with the shared capture pipe.
        } else if let Some(handle_id) = opts.err_handle_id {
            let (file, _) = self.out_handle_files(handle_id, false)?;
            cmd.stderr(std::process::Stdio::from(file));
        } else if opts.capture_err {
            cmd.stderr(std::process::Stdio::piped());
        } else if opts.err_explicit {
            cmd.stderr(std::process::Stdio::null());
        } else {
            cmd.stderr(std::process::Stdio::inherit());
        }
        let mut piped_from_live = false;
        if let Some(src_pid) = opts.in_pipe_pid {
            let mut child_stdout: Option<std::process::ChildStdout> = None;
            if let Ok(mut map) = live_proc_map().lock()
                && let Some(state) = map.get_mut(&src_pid)
            {
                child_stdout = state.child.stdout.take();
            }
            if let Some(stdout) = child_stdout {
                cmd.stdin(std::process::Stdio::from(stdout));
                piped_from_live = true;
            } else {
                cmd.stdin(std::process::Stdio::piped());
            }
        } else if let Some(handle_id) = opts.in_handle_id {
            let (file, _) = self.out_handle_files(handle_id, false)?;
            cmd.stdin(std::process::Stdio::from(file));
        } else if opts.capture_in || opts.in_pipe_content.is_some() {
            cmd.stdin(std::process::Stdio::piped());
        }

        if let Some(cwd) = opts_cwd.clone() {
            cmd.current_dir(cwd);
        }
        if let Some(env) = &opts_env {
            cmd.env_clear();
            cmd.envs(env);
        }

        match cmd.spawn() {
            Ok(mut child) => {
                let pid = child.id() as i64;
                // `Command` retains its Stdio configuration after spawn. Drop
                // it before reading our merged pipe so the parent's duplicate
                // write descriptors do not keep the reader open after the
                // child exits.
                drop(cmd);

                if let Some(content) = &opts.in_pipe_content
                    && let Some(mut stdin) = child.stdin.take()
                {
                    use std::io::Write;
                    let _ = stdin.write_all(content.as_bytes());
                }

                let needs_live =
                    (opts.capture_in && opts.in_pipe_content.is_none()) || piped_from_live;
                if needs_live {
                    let stdin_handle = child.stdin.take();
                    // Store child in global map for later access
                    if let Ok(mut map) = live_proc_map().lock() {
                        map.insert(
                            pid,
                            LiveProcState {
                                child,
                                capture_out: opts.capture_out,
                                capture_err: opts.capture_err,
                                bin: opts.bin,
                            },
                        );
                    }
                    // Create an IO::Pipe for stdin
                    let in_pipe = if let Some(stdin) = stdin_handle {
                        // Store in proc_stdin_map for .print/.close
                        if let Ok(mut map) = super::native_methods::proc_stdin_map().lock() {
                            map.insert(
                                pid as u32,
                                std::sync::Arc::new(std::sync::Mutex::new(Some(
                                    crate::runtime::native_methods::ProcStdinSink::Pipe(stdin),
                                ))),
                            );
                        }
                        let mut in_attrs = HashMap::new();
                        in_attrs.insert("proc-pid".to_string(), Value::int(pid));
                        Value::make_instance(Symbol::intern("IO::Pipe"), in_attrs)
                    } else {
                        Value::NIL
                    };
                    let mut attrs = HashMap::new();
                    attrs.insert("exitcode".to_string(), Value::int(-1));
                    attrs.insert("signal".to_string(), Value::int(0));
                    attrs.insert("pid".to_string(), Value::int(pid));
                    attrs.insert("command".to_string(), command_val);
                    attrs.insert("in".to_string(), in_pipe);
                    attrs.insert("live".to_string(), Value::TRUE);
                    if opts.bin {
                        attrs.insert("bin".to_string(), Value::TRUE);
                    }
                    let proc = Value::make_instance(Symbol::intern("Proc"), attrs);
                    if let Ok(mut map) = proc_by_pid_map().lock() {
                        map.insert(pid, proc.clone());
                    }
                    return Ok(proc);
                }

                let captured_out = if let Some(reader) = merged_output_reader.as_mut() {
                    Some(super::exit_aware_read::slurp_pipe(reader)?)
                } else if opts.capture_out {
                    child.stdout.take().map(super::exit_aware_read::slurp_pipe).transpose()?
                } else {
                    None
                };
                let captured_err =
                    if opts.capture_err || (merge_to_capture && merged_output_reader.is_none()) {
                        child.stderr.take().map(super::exit_aware_read::slurp_pipe).transpose()?
                    } else {
                        None
                    };
                let (captured_err, captured_out) =
                    if merge_to_capture && merged_output_reader.is_none() {
                        (
                            None,
                            captured_out
                                .map(|out| format!("{}{}", out, captured_err.unwrap_or_default())),
                        )
                    } else {
                        (captured_err, captured_out)
                    };
                match super::builtins_system_proc_wait::wait_child(&mut child)? {
                    Ok(status) => {
                        let (exitcode, signal) = super::builtins_system::exit_status_parts(&status);
                        Ok(Self::make_proc_instance_bin(
                            exitcode,
                            signal,
                            pid,
                            command_val,
                            captured_err,
                            captured_out,
                            opts.bin,
                        ))
                    }
                    Err(_) => Ok(Self::make_proc_instance_bin(
                        -1,
                        0,
                        pid,
                        command_val,
                        captured_err,
                        captured_out,
                        opts.bin,
                    )),
                }
            }
            Err(err) => {
                let os_error = err.to_string();
                // Fallback for cases where $*EXECUTABLE is passed as an IO::Path-ish value
                // that stringifies ambiguously. Retry with current_exe.
                if first_arg_io_path || program == "$*EXECUTABLE" {
                    let fallback = Some(
                        Self::resolved_current_executable_path()
                            .to_string_lossy()
                            .to_string(),
                    );
                    if let Some(exe) = fallback {
                        let mut retry = Command::new(exe);
                        Self::apply_run_args(&mut retry, rest_args, opts.win_verbatim_args);
                        if opts.capture_out {
                            retry.stdout(std::process::Stdio::piped());
                        } else if opts.out_explicit {
                            retry.stdout(std::process::Stdio::null());
                        } else {
                            retry.stdout(std::process::Stdio::inherit());
                        }
                        if opts.capture_err {
                            retry.stderr(std::process::Stdio::piped());
                        } else if opts.err_explicit {
                            retry.stderr(std::process::Stdio::null());
                        } else {
                            retry.stderr(std::process::Stdio::inherit());
                        }
                        if let Some(cwd) = opts_cwd {
                            retry.current_dir(cwd);
                        }
                        if let Some(env) = &opts_env {
                            retry.env_clear();
                            retry.envs(env);
                        }
                        if let Ok(mut child) = retry.spawn() {
                            let pid = child.id() as i64;
                            let captured_out = if opts.capture_out {
                                child.stdout.take().map(super::exit_aware_read::slurp_pipe).transpose()?
                            } else {
                                None
                            };
                            let captured_err = if opts.capture_err {
                                child.stderr.take().map(super::exit_aware_read::slurp_pipe).transpose()?
                            } else {
                                None
                            };
                            return match super::builtins_system_proc_wait::wait_child(&mut child)? {
                                Ok(status) => {
                                    let (exitcode, signal) =
                                        super::builtins_system::exit_status_parts(&status);
                                    Ok(Self::make_proc_instance(
                                        exitcode,
                                        signal,
                                        pid,
                                        command_val,
                                        captured_err,
                                        captured_out,
                                    ))
                                }
                                Err(_) => Ok(Self::make_proc_instance(
                                    -1,
                                    0,
                                    pid,
                                    command_val,
                                    captured_err,
                                    captured_out,
                                )),
                            };
                        }
                    }
                }
                let mut proc = Self::make_proc_instance(
                    -1,
                    0,
                    0,
                    command_val,
                    opts.capture_err.then(String::new),
                    opts.capture_out.then(String::new),
                );
                Self::attach_proc_os_error(&mut proc, &os_error);
                Ok(proc)
            }
        }
    }

    /// Record the OS-level spawn error on a failed Proc so that
    /// `X::Proc::Unsuccessful.message` can report it (e.g. command-not-found
    /// produces "exit code: -1, ... OS error = No such file or directory").
    fn attach_proc_os_error(proc: &mut Value, os_error: &str) {
        if let ValueView::Instance { attributes, .. } = proc.view() {
            attributes.insert("os-error".to_string(), Value::str(os_error.to_string()));
        }
    }

    /// The file a child's stdout is redirected to for `:out($handle)`, as a
    /// duplicate of the handle's descriptor, plus a second duplicate for
    /// `:merge` (stderr follows stdout into the same file). Shared by `run` and
    /// `shell`.
    // Cost: O(1), two dup(2) calls and one handle-table lookup.
    fn out_handle_files(
        &self,
        handle_id: usize,
        want_merge_copy: bool,
    ) -> Result<(std::fs::File, Option<std::fs::File>), RuntimeError> {
        let handle = self
            .io_handles()
            .get(handle_id)
            .ok_or_else(|| RuntimeError::new("Invalid IO::Handle for :out/:err"))?;
        let state = io_handles::read(&handle);
        let file = state
            .file
            .as_ref()
            .ok_or_else(|| RuntimeError::new(":out IO::Handle has no file"))?;
        let cloned = file
            .try_clone()
            .map_err(|e| RuntimeError::new(format!("Cannot dup file for :out: {e}")))?;
        let merge_copy = if want_merge_copy {
            Some(
                cloned
                    .try_clone()
                    .map_err(|e| RuntimeError::new(format!("Cannot dup file for :merge: {e}")))?,
            )
        } else {
            None
        };
        Ok((cloned, merge_copy))
    }

    pub(super) fn builtin_shell(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        let proc = self.shell_proc(args)?;
        let opts = Self::extract_proc_options(args, 1);
        Ok(Self::tag_proc_nl(proc, opts.nl, opts.enc))
    }

    fn shell_proc(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        let command_str = args
            .first()
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        if command_str.is_empty() {
            return Ok(Self::make_proc_instance(
                -1,
                0,
                0,
                Value::str(String::new()),
                None,
                None,
            ));
        }

        let opts = Self::extract_proc_options(args, 1);

        let command_val = Value::str(command_str.clone());

        let mut command = if cfg!(windows) {
            let mut cmd = Command::new("cmd");
            cmd.arg("/C").arg(&command_str);
            cmd
        } else {
            let mut cmd = Command::new("sh");
            cmd.arg("-c").arg(&command_str);
            cmd
        };

        // `:out($handle)` redirects the child's stdout into that file, as for
        // `run`; with `:merge` stderr follows it.
        let mut stdout_file_for_merge: Option<std::fs::File> = None;
        if let Some(handle_id) = opts.out_handle_id {
            let (cloned, merge_file) = self.out_handle_files(handle_id, opts.merge)?;
            stdout_file_for_merge = merge_file;
            command.stdout(std::process::Stdio::from(cloned));
        } else if opts.capture_out {
            command.stdout(std::process::Stdio::piped());
        } else if opts.out_explicit {
            command.stdout(std::process::Stdio::null());
        } else {
            command.stdout(std::process::Stdio::inherit());
        }
        if let Some(file) = stdout_file_for_merge {
            command.stderr(std::process::Stdio::from(file));
        } else if let Some(handle_id) = opts.err_handle_id {
            let (file, _) = self.out_handle_files(handle_id, false)?;
            command.stderr(std::process::Stdio::from(file));
        } else if opts.capture_err {
            command.stderr(std::process::Stdio::piped());
        } else if opts.err_explicit {
            command.stderr(std::process::Stdio::null());
        } else {
            command.stderr(std::process::Stdio::inherit());
        }

        if let Some(handle_id) = opts.in_handle_id {
            let (file, _) = self.out_handle_files(handle_id, false)?;
            command.stdin(std::process::Stdio::from(file));
        }

        // shell() defaults the child's working directory to the dynamic $*CWD
        // (set by `indir`), matching run().
        if let Some(cwd) = opts
            .cwd
            .clone()
            .or_else(|| self.get_dynamic_string("$*CWD"))
        {
            command.current_dir(cwd);
        }
        // See the matching comment in `builtin_run` above: no `:env` override
        // means explicitly apply mutsu's own `%*ENV` rather than relying on
        // default OS-level inheritance; either hash is the whole environment.
        if opts.env_explicit {
            command.env_clear();
            for (k, v) in opts.env {
                command.env(k, v);
            }
        } else if let Some(ValueView::Hash(map)) = self.process_env_hash().as_ref().map(Value::view) {
            command.env_clear();
            for (k, v) in map.iter() {
                command.env(k, v.to_string_value());
            }
        }

        match command.spawn() {
            Ok(mut child) => {
                let pid = child.id() as i64;
                let captured_out = if opts.capture_out {
                    child.stdout.take().map(super::exit_aware_read::slurp_pipe).transpose()?
                } else {
                    None
                };
                let captured_err = if opts.capture_err {
                    child.stderr.take().map(super::exit_aware_read::slurp_pipe).transpose()?
                } else {
                    None
                };
                match super::builtins_system_proc_wait::wait_child(&mut child)? {
                    Ok(status) => {
                        let (exitcode, signal) = super::builtins_system::exit_status_parts(&status);
                        Ok(Self::make_proc_instance(
                            exitcode,
                            signal,
                            pid,
                            command_val,
                            captured_err,
                            captured_out,
                        ))
                    }
                    Err(_) => Ok(Self::make_proc_instance(
                        -1,
                        0,
                        pid,
                        command_val,
                        captured_err,
                        captured_out,
                    )),
                }
            }
            Err(_) => Ok(Self::make_proc_instance(-1, 0, 0, command_val, None, None)),
        }
    }
}
