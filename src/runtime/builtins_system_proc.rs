use super::builtins_system::*;
use super::*;
use crate::value::ValueView;

impl Interpreter {
    pub(super) fn builtin_gethost(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        let host_str = args.first().map(|v| v.to_string_value());
        let hostname = host_str.unwrap_or_else(Self::hostname);
        let addrs = Self::resolve_host(&hostname);
        Ok(Self::make_os_name_value(hostname, addrs))
    }

    pub(super) fn builtin_chroot(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let path_str = args
            .first()
            .map(|v| v.to_string_value())
            .or_else(|| {
                self.get_dynamic_string("$*CWD")
                    .or_else(|| self.get_dynamic_string("$*CHROOT"))
            })
            .unwrap_or_else(|| ".".to_string());
        let path_buf = PathBuf::from(path_str);
        if !path_buf.is_dir() {
            return Ok(Value::FALSE);
        }
        let canonical = path_buf.canonicalize().unwrap_or_else(|_| path_buf.clone());
        if std::env::set_current_dir(&canonical).is_err() {
            return Ok(Value::FALSE);
        }
        self.io.chroot_root = Some(canonical.clone());
        let repr = Self::stringify_path(&canonical);
        self.env
            .insert("$*CHROOT".to_string(), Value::str(repr.clone()));
        self.env
            .insert("*CHROOT".to_string(), Value::str(repr.clone()));
        let cwd_val = self.make_io_path_instance(&repr);
        self.env.insert("$*CWD".to_string(), cwd_val.clone());
        self.env.insert("*CWD".to_string(), cwd_val);
        Ok(Value::TRUE)
    }

    /// Helper to create a Proc instance from process execution results.
    pub(super) fn make_proc_instance(
        exitcode: i64,
        signal: i64,
        pid: i64,
        command: Value,
        captured_err: Option<String>,
        captured_out: Option<String>,
    ) -> Value {
        Self::make_proc_instance_bin(
            exitcode,
            signal,
            pid,
            command,
            captured_err,
            captured_out,
            false,
        )
    }

    pub(super) fn make_proc_instance_bin(
        exitcode: i64,
        signal: i64,
        pid: i64,
        command: Value,
        captured_err: Option<String>,
        captured_out: Option<String>,
        bin: bool,
    ) -> Value {
        let mut attrs = HashMap::new();
        attrs.insert("exitcode".to_string(), Value::int(exitcode));
        attrs.insert("signal".to_string(), Value::int(signal));
        attrs.insert("pid".to_string(), Value::int(pid));
        attrs.insert("command".to_string(), command);
        if bin {
            attrs.insert("bin".to_string(), Value::TRUE);
        }
        let mut pipe_ids = Vec::new();
        if let Some(err_content) = captured_err {
            let pipe = Self::make_io_pipe_bin(err_content, bin);
            if let ValueView::Instance { attributes: a, .. } = pipe.view()
                && let Some(id) = a.as_map().get("pipe-id").and_then(|v| v.as_int())
            {
                pipe_ids.push(id);
            }
            attrs.insert("err".to_string(), pipe);
        }
        if let Some(out_content) = captured_out {
            let pipe = Self::make_io_pipe_bin(out_content, bin);
            if let ValueView::Instance { attributes: a, .. } = pipe.view()
                && let Some(id) = a.as_map().get("pipe-id").and_then(|v| v.as_int())
            {
                pipe_ids.push(id);
            }
            attrs.insert("out".to_string(), pipe);
        }
        let proc_val = Value::make_instance(Symbol::intern("Proc"), attrs);
        if !pipe_ids.is_empty()
            && let Ok(mut map) = pipe_proc_map().lock()
        {
            for id in pipe_ids {
                map.insert(id, proc_val.clone());
            }
        }
        proc_val
    }

    /// Create an IO::Pipe instance wrapping captured content.
    pub(super) fn make_io_pipe_bin(content: String, bin: bool) -> Value {
        use std::sync::atomic::{AtomicI64, Ordering};
        // A text-mode handle reads the CR-LF grapheme as "\n" (universal
        // newline), a pipe included: `run(...).out.slurp` of "x\r\ny" is "x\ny".
        let content = if !bin && content.contains("\r\n") {
            content.replace("\r\n", "\n")
        } else {
            content
        };
        static NEXT_PIPE_ID: AtomicI64 = AtomicI64::new(1);
        let id = NEXT_PIPE_ID.fetch_add(1, Ordering::SeqCst);
        if let Ok(mut map) = io_pipe_state_map().lock() {
            map.insert(
                id,
                IoPipeState {
                    content: content.clone(),
                    cursor: 0,
                    closed: false,
                },
            );
        }
        let mut attrs = HashMap::new();
        attrs.insert("content".to_string(), Value::str(content));
        attrs.insert("pipe-id".to_string(), Value::int(id));
        if bin {
            attrs.insert("bin".to_string(), Value::TRUE);
        }
        Value::make_instance(Symbol::intern("IO::Pipe"), attrs)
    }

    /// Extract named options (cwd, env, :err, :out) from arguments.
    pub(super) fn extract_proc_options(args: &[Value], skip: usize) -> ProcOptions {
        let mut opts = ProcOptions {
            cwd: None,
            env: HashMap::new(),
            env_explicit: false,
            capture_err: false,
            err_explicit: false,
            capture_out: false,
            out_explicit: false,
            capture_in: false,
            in_pipe_pid: None,
            in_pipe_content: None,
            bin: false,
            nl: None,
            enc: None,
            win_verbatim_args: false,
            out_handle_id: None,
            err_handle_id: None,
            in_handle_id: None,
            merge: false,
        };
        for value in args.iter().skip(skip) {
            if let ValueView::Hash(map) = value.view() {
                for (key, inner) in map.iter() {
                    match key.as_str() {
                        "cwd" => {
                            opts.cwd = Some(inner.to_string_value());
                        }
                        "env" => {
                            opts.env_explicit = true;
                            Self::extract_env_option(inner, &mut opts);
                        }
                        "err" => {
                            opts.err_explicit = true;
                            Self::extract_err_option(inner, &mut opts);
                        }
                        "out" => {
                            opts.out_explicit = true;
                            Self::extract_out_option(inner, &mut opts);
                        }
                        "in" => {
                            Self::extract_in_option(inner, &mut opts);
                        }
                        "bin" => {
                            opts.bin = inner.truthy();
                        }
                        "merge" => {
                            opts.merge = inner.truthy();
                        }
                        "nl" | "nl-in" => {
                            opts.nl = Some(inner.to_string_value());
                        }
                        "enc" => {
                            opts.enc = Some(inner.to_string_value());
                        }
                        "win-verbatim-args" => {
                            opts.win_verbatim_args = inner.truthy();
                        }
                        _ => {}
                    }
                }
            }
            if let ValueView::Pair(key, inner) = value.view() {
                match key.as_str() {
                    "cwd" => opts.cwd = Some(inner.to_string_value()),
                    "env" => {
                        opts.env_explicit = true;
                        Self::extract_env_option(inner, &mut opts);
                    }
                    "err" => {
                        opts.err_explicit = true;
                        Self::extract_err_option(inner, &mut opts);
                    }
                    "out" => {
                        opts.out_explicit = true;
                        Self::extract_out_option(inner, &mut opts);
                    }
                    "in" => Self::extract_in_option(inner, &mut opts),
                    "bin" => opts.bin = inner.truthy(),
                    "merge" => opts.merge = inner.truthy(),
                    "nl" | "nl-in" => opts.nl = Some(inner.to_string_value()),
                    "enc" => opts.enc = Some(inner.to_string_value()),
                    "win-verbatim-args" => opts.win_verbatim_args = inner.truthy(),
                    _ => {}
                }
            }
        }
        opts
    }

    /// `:env(...)` accepts anything `.hash` would coerce, not only a literal
    /// Hash -- `:env(%*ENV, |%extra)` parses as a `List` (a Hash followed by
    /// a `Slip` of Pairs), and rakudo lets it through by coercing with hash
    /// semantics before building the child environment (issue #9085).
    /// `coerce_to_hash` already implements exactly that flattening (nested
    /// Hashes expand to their pairs, a later same-named entry wins).
    fn extract_env_option(value: &Value, opts: &mut ProcOptions) {
        // An element of a hash that is splatted into the call
        // (`run |@cmd, |%opts` with `%opts<env> = %env`) arrives wrapped in
        // its container reference.
        let value = value.unwrap_varref();
        let value = if value.is_container_ref() {
            value.deref_container()
        } else {
            value.clone()
        };
        let coerced = crate::runtime::utils::coerce_to_hash(value);
        if let ValueView::Hash(env_map) = coerced.view() {
            for (ek, ev) in env_map.iter() {
                opts.env.insert(ek.clone(), ev.to_string_value());
            }
        }
    }

    fn extract_in_option(value: &Value, opts: &mut ProcOptions) {
        // A variable argument (`:out($fh)` in a call that also splats a
        // list) arrives wrapped in its container reference.
        let deref;
        let value = {
            let v = value.unwrap_varref();
            if v.is_container_ref() {
                deref = v.deref_container();
                &deref
            } else {
                v
            }
        };
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = value.view()
            && class_name.resolve() == "IO::Handle"
            && let Some(id) = attributes.as_map().get("handle").and_then(|v| v.as_int())
        {
            opts.in_handle_id = Some(id as usize);
            return;
        }
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = value.view()
            && class_name.resolve() == "IO::Pipe"
        {
            opts.capture_in = true;
            if let Some(pid) = attributes.as_map().get("live-pid").and_then(|v| v.as_int()) {
                opts.in_pipe_pid = Some(pid);
                return;
            }
            if let Some(pid) = attributes.as_map().get("proc-pid").and_then(|v| v.as_int()) {
                opts.in_pipe_pid = Some(pid);
                return;
            }
            let content = if let Some(id) =
                attributes.as_map().get("pipe-id").and_then(|v| v.as_int())
                && let Ok(mut map) = io_pipe_state_map().lock()
                && let Some(state) = map.get_mut(&id)
            {
                let c = state.content[state.cursor..].to_string();
                state.cursor = state.content.len();
                c
            } else {
                attributes
                    .as_map()
                    .get("content")
                    .map(|v| v.to_string_value())
                    .unwrap_or_default()
            };
            opts.in_pipe_content = Some(content);
            return;
        }
        opts.capture_in = value.truthy();
    }

    fn extract_err_option(value: &Value, opts: &mut ProcOptions) {
        // A variable argument (`:out($fh)` in a call that also splats a
        // list) arrives wrapped in its container reference.
        let deref;
        let value = {
            let v = value.unwrap_varref();
            if v.is_container_ref() {
                deref = v.deref_container();
                &deref
            } else {
                v
            }
        };
        // :err can be an IO::Handle (redirect stderr to that file handle)
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = value.view()
            && class_name.resolve() == "IO::Handle"
            && let Some(id) = attributes.as_map().get("handle").and_then(|v| v.as_int())
        {
            opts.err_handle_id = Some(id as usize);
            return;
        }
        opts.capture_err = value.truthy();
    }

    fn extract_out_option(value: &Value, opts: &mut ProcOptions) {
        // A variable argument (`:out($fh)` in a call that also splats a
        // list) arrives wrapped in its container reference.
        let deref;
        let value = {
            let v = value.unwrap_varref();
            if v.is_container_ref() {
                deref = v.deref_container();
                &deref
            } else {
                v
            }
        };
        // :out can be an IO::Handle (redirect stdout to that file handle)
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = value.view()
            && class_name.resolve() == "IO::Handle"
            && let Some(id) = attributes.as_map().get("handle").and_then(|v| v.as_int())
        {
            opts.out_handle_id = Some(id as usize);
            return;
        }
        opts.capture_out = value.truthy();
    }

    #[cfg(windows)]
    pub(super) fn apply_run_args(cmd: &mut Command, args: &[String], win_verbatim_args: bool) {
        use std::os::windows::process::CommandExt;

        if win_verbatim_args {
            if !args.is_empty() {
                // Raku's :win-verbatim-args forwards argv payload without Win32 quoting.
                cmd.raw_arg(args.join(" "));
            }
        } else {
            cmd.args(args);
        }
    }

    #[cfg(not(windows))]
    pub(super) fn apply_run_args(cmd: &mut Command, args: &[String], _win_verbatim_args: bool) {
        cmd.args(args);
    }

    pub(super) fn builtin_qx(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let command = args
            .first()
            .map(|v| v.to_string_value())
            .unwrap_or_default();

        let shell_args = vec![
            Value::str(command),
            Value::pair("out".to_string(), Value::TRUE),
            Value::pair("err".to_string(), Value::TRUE),
        ];
        let proc_value = self.builtin_shell(&shell_args)?;

        if let ValueView::Instance { attributes, .. } = proc_value.view() {
            if let Some(err_pipe) = attributes.as_map().get("err") {
                let stderr = self.call_method_with_values(err_pipe.clone(), "slurp", vec![])?;
                let stderr_text = stderr.to_string_value();
                if !stderr_text.is_empty() {
                    eprint!("{}", stderr_text);
                    let _ = std::io::Write::flush(&mut std::io::stderr());
                }
            }
            if let Some(out_pipe) = attributes.as_map().get("out") {
                return self.call_method_with_values(out_pipe.clone(), "slurp", vec![]);
            }
        }

        Ok(Value::str(String::new()))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn extract_proc_options_reads_win_verbatim_pair() {
        let args = vec![Value::pair("win-verbatim-args".to_string(), Value::TRUE)];
        let opts = Interpreter::extract_proc_options(&args, 0);
        assert!(opts.win_verbatim_args);
    }

    #[test]
    fn extract_proc_options_reads_win_verbatim_hash() {
        let mut map = ValueMap::default();
        map.insert("win-verbatim-args".to_string(), Value::TRUE);
        let args = vec![Value::hash(map)];
        let opts = Interpreter::extract_proc_options(&args, 0);
        assert!(opts.win_verbatim_args);
    }
}
