use super::main_args::MainDispatch;
use super::main_capture::ParsedMainArgs;
use super::*;

impl Interpreter {
    /// The `RUN-MAIN(&main, $mainline, :$in-as-argsfiles)` core sub. Gives a
    /// program complete control over `MAIN` handling. Reconstructs Rakudo's
    /// dispatch order:
    ///
    /// 1. If a `MAIN_HELPER` sub is in scope and neither new-interface hook
    ///    (`ARGS-TO-CAPTURE` / `GENERATE-USAGE`) is, use the old interface: call
    ///    `MAIN_HELPER` and return.
    /// 2. Otherwise build a `Capture` from `@*ARGS` — via a user-provided
    ///    `ARGS-TO-CAPTURE` if present, else the default arg parser — and try to
    ///    dispatch `&main` with it.
    /// 3. On a failed dispatch, generate a usage message (`GENERATE-USAGE`, else
    ///    the old `USAGE`, else the default), then exit via `&*EXIT` with code 0
    ///    when help was requested (a truthy `help` named arg) or 2 otherwise.
    ///
    /// The dynamic `&*ARGS-TO-CAPTURE` / `&*GENERATE-USAGE` are installed as
    /// callable `Sub` values so a user override can introspect them, and
    /// `&*EXIT` (which the caller may override) is honoured on exit.
    pub(crate) fn builtin_run_main(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // Program manages MAIN itself: suppress mutsu's implicit end-of-program
        // dispatch so MAIN is not run a second time.
        self.eval.explicit_run_main = true;
        let main = args.first().cloned().unwrap_or(Value::NIL);
        let mainline = args.get(1).cloned().unwrap_or(Value::NIL);

        self.run_main(main, mainline)?;
        Ok(Value::NIL)
    }

    /// The body of `RUN-MAIN`, which the implicit `MAIN` handling shares.
    pub(super) fn run_main(&mut self, main: Value, mainline: Value) -> Result<(), RuntimeError> {
        let has_args_to_capture = self.resolve_function("ARGS-TO-CAPTURE").is_some();
        // A `my sub GENERATE-USAGE` beside the caller is a code value.
        let lexical_generate_usage = self.own_routine_value("GENERATE-USAGE");
        let has_generate_usage =
            lexical_generate_usage.is_some() || self.resolve_function("GENERATE-USAGE").is_some();

        // Install the default `&*ARGS-TO-CAPTURE` / `&*GENERATE-USAGE` dynamics
        // (unless the caller already set them) as real `Sub` values so
        // `&*ARGS-TO-CAPTURE ~~ Sub` holds.
        self.install_default_main_dynamics();

        // Old MAIN_HELPER interface: only when no new-interface hook is present.
        if !has_args_to_capture
            && !has_generate_usage
            && self.resolve_function("MAIN_HELPER").is_some()
        {
            // Rakudo calls the old helper with a single positional; its value is
            // irrelevant (both `($a = 0)` and `($, $a = 0)` bind one arg).
            self.call_function("MAIN_HELPER", vec![mainline])?;
            return Ok(());
        }

        let (main_package, main_name) = self.run_main_routine_name(&main);
        let mut candidates = self.collect_cli_candidates(&main_name);
        let lexical = lexical_candidates(&main, &main_name, &candidates);
        let handed = lexical.is_some().then_some(&main);
        let usage_candidates = match lexical {
            Some(lexical) => {
                candidates = lexical;
                self.usage_candidates_of(&candidates)
            }
            None => self.usage_candidates(&main_package, &main_name, candidates.first()),
        };
        self.warn_rw_main_params(&candidates);
        let usage_text = self.generate_usage(&usage_candidates, None);
        self.set_usage_var(&usage_text);

        // Build the dispatch Capture.
        let args_val = self.respelled_main_args();
        let parsed = if has_args_to_capture {
            // Pass `@*ARGS` itself (an Array) so a user ARGS-TO-CAPTURE sees the
            // same value `@*ARGS.Array` yields.
            let capture =
                self.call_function("ARGS-TO-CAPTURE", vec![main.clone(), args_val])?;
            capture_parts(&capture)
        } else {
            self.default_args_to_capture(&main_arg_strings(&args_val), &candidates)?
        };
        if let MainDispatch::Called = self.dispatch_main_args((&main_name, handed), &candidates, &parsed)?
        {
            return Ok(());
        }

        // Failed dispatch: generate usage and exit.
        let help_requested = parsed.wants_help();
        if !has_generate_usage
            && !has_args_to_capture
            && self.resolve_function("USAGE").is_some()
        {
            self.call_function("USAGE", vec![])?;
        } else {
            let usage = if has_generate_usage {
                let mut args = vec![main];
                args.extend(parsed.call_args());
                match lexical_generate_usage {
                    Some(code) => self.vm_call_on_value(code, args, None)?,
                    None => self.call_function("GENERATE-USAGE", args)?,
                }
                .to_string_value()
            } else {
                // The default generator sees the capture, so a sub-command's
                // usage narrows to the candidates its first argument selects.
                self.generate_usage(&usage_candidates, parsed.positional.first())
            };
            if help_requested {
                self.io.emit_output(&format!("{usage}\n"));
            } else {
                self.write_to_named_handle("$*ERR", &usage, true)?;
            }
        }
        self.run_main_exit(if help_requested { 0 } else { 2 })
    }

    /// The routine `name` that the program declares, as a code value. Looked up
    /// as `&::("NAME")` is: a block's routine nobody mentions has no entry in
    /// the environment.
    // Cost: O(len(name)) lookups.
    pub(super) fn own_routine_value(&mut self, name: &str) -> Option<Value> {
        Some(self.resolve_code_var(name))
            .map(|code| code.deref_container())
            .filter(|code| matches!(code.view(), ValueView::Sub(_)))
    }

    /// `@*ARGS`, after respelling its elements the way `%*SUB-MAIN-OPTS` asks
    /// for. As in rakudo the respelling is of `@*ARGS` itself, so `MAIN` sees
    /// it there too.
    fn respelled_main_args(&mut self) -> Value {
        let args = self
            .env
            .get("@*ARGS")
            .cloned()
            .unwrap_or_else(|| Value::real_array(Vec::new()));
        let Some(respelled) = self.read_sub_main_opts().respell(&main_arg_strings(&args)) else {
            return args;
        };
        let args = Value::real_array(respelled.into_iter().map(Value::str).collect());
        self.env.insert("@*ARGS".to_string(), args.clone());
        args
    }

    /// The package and name of the routine handed to `RUN-MAIN`, whose
    /// candidates are dispatched to and described by the usage message. An
    /// anonymous callable falls back to `MAIN`.
    fn run_main_routine_name(&self, main: &Value) -> (String, String) {
        let (package, name) = match main.view() {
            ValueView::Sub(data) => (data.package.resolve(), data.name.resolve()),
            ValueView::Routine { package, name, .. } => (package.resolve(), name.resolve()),
            _ => (String::new(), String::new()),
        };
        if name.is_empty() {
            (self.current_package(), "MAIN".to_string())
        } else {
            (package, name)
        }
    }

    /// Install default `&*ARGS-TO-CAPTURE` / `&*GENERATE-USAGE` dynamics as
    /// callables, unless the caller already provided them.
    ///
    /// Each is the real default, so a user hook can delegate to it: an
    /// `ARGS-TO-CAPTURE` that rewrites `@args` first
    /// (`&*ARGS-TO-CAPTURE(&main, @new)`, as CSS::Minifier's CLI does), a
    /// `GENERATE-USAGE` that adds to the generated text.
    fn install_default_main_dynamics(&mut self) {
        for (dynamic, routine) in [
            ("&*ARGS-TO-CAPTURE", crate::sym!("__mutsu_default_args_to_capture")),
            ("&*GENERATE-USAGE", crate::sym!("__mutsu_default_generate_usage")),
        ] {
            if self.env.get(dynamic).is_none() {
                let default = Value::routine_parts(crate::sym!("GLOBAL"), routine, false);
                self.env.insert(dynamic.to_string(), default);
            }
        }
    }

    /// The default `&*ARGS-TO-CAPTURE(&main, @args)`: parse `@args` the way
    /// the implicit MAIN dispatch does, against `&main`'s candidates.
    // Cost: O(a + c), a = arguments, c = MAIN candidates.
    pub(crate) fn builtin_default_args_to_capture(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let main = args.first().cloned().unwrap_or(Value::NIL);
        let words = args.get(1).map(main_arg_strings).unwrap_or_default();
        let (_, main_name) = self.run_main_routine_name(&main);
        let candidates = self.collect_cli_candidates(&main_name);
        let candidates = lexical_candidates(&main, &main_name, &candidates).unwrap_or(candidates);
        Ok(self.default_args_to_capture(&words, &candidates)?.to_capture())
    }

    /// The default `&*GENERATE-USAGE(&main, |capture)`.
    // Cost: as `generate_usage`.
    pub(crate) fn builtin_default_generate_usage(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let main = args.first().cloned().unwrap_or(Value::NIL);
        let (package, name) = self.run_main_routine_name(&main);
        let candidates = self.collect_cli_candidates(&name);
        let usage_candidates = match lexical_candidates(&main, &name, &candidates) {
            Some(lexical) => self.usage_candidates_of(&lexical),
            None => self.usage_candidates(&package, &name, candidates.first()),
        };
        let first = args
            .iter()
            .skip(1)
            .find(|arg| !matches!(arg.view(), ValueView::Pair(..)));
        Ok(Value::str(self.generate_usage(&usage_candidates, first)))
    }

    /// Perform the exit at the end of a failed `RUN-MAIN` dispatch. Honours a
    /// caller-installed `&*EXIT` dynamic (used by tests to intercept the exit);
    /// otherwise sets the process exit code.
    fn run_main_exit(&mut self, code: i64) -> Result<(), RuntimeError> {
        if let Some(exit_fn) = self.env.get("&*EXIT").cloned()
            && matches!(
                exit_fn.view(),
                ValueView::Sub(_) | ValueView::Routine { .. } | ValueView::WeakSub(_)
            )
        {
            self.call_sub_value(exit_fn, vec![Value::int(code)])?;
            return Ok(());
        }
        self.control.exit_code = code;
        Ok(())
    }
}

/// The candidates of the code value `main`, when it is not the routine `name`
/// finds: a `my sub` of a routine or a block, or an anonymous sub. Running one
/// of them calls the value, with the lexicals it closed over.
// Cost: O(c * l + b), c = candidates of `main`, l = `live`, b = the size of
// their bodies.
fn lexical_candidates(main: &Value, name: &str, live: &[FunctionDef]) -> Option<Vec<FunctionDef>> {
    let ValueView::Sub(data) = main.view() else {
        return None;
    };
    let codes = Interpreter::captured_dispatch_candidates(&data)
        .unwrap_or_else(|| vec![main.clone()]);
    let is_live = |code: &Value| {
        live.iter()
            .any(|live| super::resolution_call_sub::is_same_candidate(code, live))
    };
    if codes.iter().all(is_live) {
        return None;
    }
    codes
        .iter()
        .map(|code| super::dispatch_proto_dispatchee::dispatchee_function_def(code, name))
        .collect()
}

/// The arguments in the `Capture` an `ARGS-TO-CAPTURE` returned, the named
/// ones sorted by name.
fn capture_parts(capture: &Value) -> ParsedMainArgs {
    let ValueView::Capture { positional, named } = capture.view() else {
        return ParsedMainArgs::default();
    };
    let mut named: Vec<(String, Value)> =
        named.iter().map(|(k, v)| (k.clone(), v.clone())).collect();
    named.sort_by(|a, b| a.0.cmp(&b.0));
    ParsedMainArgs {
        positional: positional.to_vec(),
        named,
    }
}

/// The words of `@*ARGS`.
fn main_arg_strings(args: &Value) -> Vec<String> {
    Interpreter::value_to_list(args)
        .iter()
        .map(Value::to_string_value)
        .collect()
}
