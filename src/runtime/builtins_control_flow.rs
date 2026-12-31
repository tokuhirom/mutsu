use super::*;
use std::sync::atomic::{AtomicBool, AtomicI64, Ordering};

/// Global flag set by `exit()` from any thread.  `sleep()` polls this
/// so the main thread can wake up when a spawned thread calls `exit`.
static GLOBAL_EXIT_REQUESTED: AtomicBool = AtomicBool::new(false);
static GLOBAL_EXIT_CODE: AtomicI64 = AtomicI64::new(0);

/// Set the global exit flag (called by `exit()` from any thread).
pub(crate) fn set_global_exit_flag(code: i64) {
    GLOBAL_EXIT_CODE.store(code, Ordering::SeqCst);
    GLOBAL_EXIT_REQUESTED.store(true, Ordering::SeqCst);
}

/// Check whether a global exit has been requested and return the exit code.
pub(crate) fn global_exit_requested() -> Option<i64> {
    if GLOBAL_EXIT_REQUESTED.load(Ordering::SeqCst) {
        Some(GLOBAL_EXIT_CODE.load(Ordering::SeqCst))
    } else {
        None
    }
}

/// The role `die $payload, :without-backtrace` mixes into its exception: the
/// report of an uncaught one is the message alone.
pub(crate) const WITHOUT_BACKTRACE_ROLE: &str = "X::AdHoc::without-backtrace";

/// `args`, each read out of the container a call may have answered it in
/// (`die f($x)`).
// Cost: O(n), n = arguments; copies only when one is a container.
fn read_containers(args: &[Value]) -> std::borrow::Cow<'_, [Value]> {
    if args.iter().any(Value::is_container_ref) {
        args.iter().map(Value::deref_container).collect()
    } else {
        args.into()
    }
}

impl Interpreter {
    /// The payload of `die LIST` with ONE list argument (`die <x y>`,
    /// `die @a`, `die (1, 2)`): an `X::AdHoc` whose payload is the list and
    /// whose message is the list's `.Str` (`x y`). Several arguments
    /// (`die 1, 2`) never get here -- they are concatenated by the caller.
    // Cost: O(n), n = elements of the list.
    pub(crate) fn die_single_list_arg(&mut self, val: Value) -> Value {
        let ValueView::Array(items, _) = val.view() else {
            return val;
        };
        if items.is_empty() {
            return val;
        }
        let mut parts = Vec::with_capacity(items.len());
        for item in items.iter() {
            let s = if item.is_nil() || matches!(item.view(), ValueView::Package(_)) {
                self.type_object_text(item)
            } else {
                self.call_method_with_values(item.clone(), "Str", vec![])
                    .map(|v| v.to_string_value())
                    .unwrap_or_else(|_| item.to_string_value())
            };
            parts.push(s);
        }
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("payload".to_string(), val.clone());
        attrs.insert("message".to_string(), Value::str(parts.join(" ")));
        Value::make_instance(crate::sym!("X::AdHoc"), attrs)
    }

    pub(super) fn builtin_die(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let args = &read_containers(args)[..];
        // Of the named arguments, `:without-backtrace` alone gets this far
        // (`core_named_refusal`).
        let without_backtrace = args
            .iter()
            .any(|arg| matches!(arg.view(), ValueView::Pair(_, flag) if flag.truthy()));
        let positional: Vec<Value>;
        let args = if args.iter().any(|arg| matches!(arg.view(), ValueView::Pair(..))) {
            positional = args
                .iter()
                .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
                .cloned()
                .collect();
            &positional[..]
        } else {
            args
        };
        // Several arguments are one list of messages (`die "a", "b"` is `ab`);
        // a single List argument (`die <x y>`, `die @a`) is one value whose
        // message is its `.Str` (`x y`).
        let rewritten;
        let args = if args.len() > 1 {
            rewritten = [self.dispatch_adhoc_from_slurpy(args)?];
            &rewritten[..]
        } else if let [one] = args
            && matches!(one.view(), ValueView::Array(items, _) if !items.is_empty())
        {
            rewritten = [self.die_single_list_arg(one.clone())];
            &rewritten[..]
        } else {
            args
        };
        if let Some(value) = args.first()
            && let Some(outcome) = self.die_with_built_control(value)
        {
            return outcome;
        }
        let err = if let Some(value) = args.first() {
            self.types.forget_earlier_throw_site(value);
            self.runtime_error_from_exception_value(value.clone(), false)
        } else if let Some(current) = self.env.get("!").map(Value::deref_container).filter(|c| !c.is_nil()) {
            self.runtime_error_from_exception_value(current, false)
        } else {
            // die() with no args and $! not set: X::AdHoc with "Died" message
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("payload".to_string(), Value::str("Died".to_string()));
            attrs.insert("message".to_string(), Value::str("Died".to_string()));
            let exception = Value::make_instance(crate::sym!("X::AdHoc"), attrs);
            let mut err = RuntimeError::new("Died");
            err.exception = Some(Box::new(exception));
            err
        };
        // Capture the backtrace here, at the throw site, as the `Die` opcode
        // does: a CATCH run inline below sees the exception before the
        // dispatch loop's generic attach would add one.
        let mut err = err;
        if without_backtrace
            && let Some(exception) = err.exception.take()
        {
            let given_an_exception = args.first().is_some_and(|arg| *arg == *exception);
            err.exception = Some(Box::new(if given_an_exception {
                *exception
            } else {
                self.eval_does_values(
                    *exception,
                    Value::package(crate::symbol::Symbol::intern(WITHOUT_BACKTRACE_ROLE)),
                )?
            }));
        }
        self.attach_lazy_backtrace_to_error(&mut err, &["throw", "die"]);
        // ADR-0072: `die` in *expression* position (`my $x = die "..."`) compiles
        // to a call, so this is the resumable throw site for that form. A
        // resume-capable CATCH several frames up runs INLINE here; on `.resume`
        // the call's value is `Nil`, matching rakudo.
        self.try_catch_inline(err).map(|_resumed| Value::NIL)
    }

    pub(super) fn builtin_fail_signal(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let args = &read_containers(args)[..];
        // `fail "a", "b"`: one exception with the text of them all.
        if args.len() > 1 {
            let exception = self.dispatch_adhoc_from_slurpy(args)?;
            return Err(self.runtime_error_from_exception_value(exception, true));
        }
        if let Some(v) = args.first().cloned() {
            // When fail() receives a Failure:D, extract the inner exception
            // and re-arm it (Raku behavior: fail(Failure:D) re-arms, even a
            // handled one — roast S04-exceptions/fail.t pins
            // `foo() orelse fail $_`. The METHOD form `.fail` on a handled
            // Failure throws instead; that lives in the method dispatch.)
            if let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = v.view()
                && crate::value::failure_class::is_failure_class(class_name)
                && let Some(exc) = attributes.as_map().get(crate::sym!("exception")).cloned()
            {
                return Err(self.runtime_error_from_exception_value(exc, true));
            }
            return Err(self.runtime_error_from_exception_value(v, true));
        }
        if let Some(current) = self.env.get("!").map(Value::deref_container)
            && !current.is_nil()
        {
            return Err(self.runtime_error_from_exception_value(current, true));
        }
        let mut err = RuntimeError::new("Failed");
        err.control = Some(crate::value::Control::Fail);
        Err(err)
    }

    /// `take $value`: hand `value` to the innermost `gather` collecting on
    /// this thread, or raise the `CX::Take` control signal for a lazily
    /// driven one (or a CONTROL handler) further out.
    // Cost: O(1) amortized (one push onto the gather's buffer).
    pub(super) fn builtin_take_value(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if self.offer_take(&value)? {
            return Ok(value);
        }
        if self.async_state.taking_gather().is_some() {
            if let Err(e) = self.take_value(value.clone()) {
                // A bounded lazy pull suspends here: the resumed expression
                // continues with what this call returns (#19830).
                if e.message == Self::LAZY_GATHER_TAKE_LIMIT_SIGNAL {
                    self.async_state.gather_take_return = Some(value);
                }
                return Err(e);
            }
            Ok(value)
        } else {
            Err(RuntimeError::take_signal(value))
        }
    }

    // Cost: O(n), n = number of arguments (copied into the payload List).
    pub(super) fn builtin_succeed(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // `succeed(5, 6)` leaves the whole argument List, as rakudo's
        // `succeed(| --> Nil)` candidate does; one argument is passed as is.
        Err(self.succeed_error(Self::succeed_value(args)))
    }

    // Cost: O(n), n = number of arguments.
    fn succeed_value(args: &[Value]) -> Option<Value> {
        match args {
            [] => None,
            [single] => Some(single.clone()),
            multiple => Some(Value::array(multiple.to_vec())),
        }
    }

    /// A `succeed` that the compiler found in a block with a `when` of its
    /// own: that block, in the same frame, takes the signal.
    // Cost: O(n), n = number of arguments.
    pub(super) fn succeed_of_when_block(&mut self, args: &[Value]) -> RuntimeError {
        self.note_control_raise();
        let mut signal = RuntimeError::succeed_signal();
        signal.return_value = Self::succeed_value(args);
        signal
    }

    pub(super) fn builtin_return_rw(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // `return-rw $a, $b` returns the whole list, exactly as `return $a, $b`
        // does (the plain form is lowered to `Stmt::Return(ArrayLiteral)` by the
        // parser; `return-rw` stays a call, so build the list here).
        let value = match args {
            [] => Value::NIL,
            [single] => {
                // rakudo runs a returned Proxy's FETCH once as `return-rw`
                // hands it back (the Proxy itself is still what returns).
                // Red's `.^create` relies on it to materialize the new row.
                if single.is_proxy_value() || single.deref_container().is_proxy_value() {
                    self.auto_fetch_proxy(single)?;
                }
                single.clone()
            }
            multiple => Value::array(multiple.to_vec()),
        };
        Err(RuntimeError::return_signal(value))
    }


    pub(crate) fn builtin_leave(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        self.builtin_leave_with_target(None, args)
    }

    pub(crate) fn builtin_leave_method(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.builtin_leave_with_target(Some(target), args)
    }

    /// The error of `.leave` on code that is not running (`{ 1 }.leave`): there
    /// is nothing to leave, so rakudo's own answer stands. `None` when `target`
    /// runs, and for a target that is no code value.
    // Cost: O(c), c = caller frames.
    fn refuse_leave_of_idle_code(&self, target: &Value) -> Option<RuntimeError> {
        match target.view() {
            // A regex and a method object are never left.
            ValueView::Regex(_)
            | ValueView::RegexWithAdverbs(..)
            | ValueView::Routine { is_regex: true, .. } => {}
            ValueView::Instance { class_name, .. }
                if crate::sym_in!(class_name, "Method" | "Submethod") => {}
            _ => {
                let data = target.as_sub()?;
                let runs_in = |env: &crate::env::Env| {
                    env.callable_id().is_some_and(|id| id as u64 == data.id)
                        || env.get("&?BLOCK").is_some_and(|block| match block.view() {
                            ValueView::WeakSub(weak) => {
                                weak.upgrade().is_some_and(|sub| sub.id == data.id)
                            }
                            ValueView::Sub(sub) => sub.id == data.id,
                            _ => false,
                        })
                };
                if runs_in(&self.env) || self.caller_envs().any(runs_in) {
                    return None;
                }
            }
        }
        let class = match target.view() {
            ValueView::Instance { class_name, .. } => Some(class_name),
            _ => None,
        };
        let kind = class
            .as_ref()
            .map_or_else(|| crate::value::type_name::value_type_name(target), |class| class.as_str());
        Some(if kind == "Block" || kind == "WhateverCode" {
            super::methods_signature_errors::make_method_not_found_error("leave", kind, false)
        } else {
            let feature = format!("{kind}.leave()");
            let message = format!("{feature} not yet implemented. Sorry.");
            RuntimeError::typed(
                "X::NYI",
                [
                    ("feature".to_string(), Value::str(feature)),
                    ("message".to_string(), Value::str(message)),
                ]
                .into_iter()
                .collect(),
            )
        })
    }

    pub(super) fn builtin_leave_with_target(
        &mut self,
        target: Option<Value>,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if let Some(target) = &target
            && let Some(refusal) = self.refuse_leave_of_idle_code(target)
        {
            return Err(refusal);
        }
        let mut sig = RuntimeError::last_signal();
        sig.is_leave = true;
        sig.return_value = leave_return_value(args);

        let current_callable_id = self
            .env
            .callable_id()
            .filter(|i| *i > 0)
            .map(|i| i as u64);
        let current_block_id = self.env.get("&?BLOCK").and_then(|v| match v.view() {
            ValueView::WeakSub(weak) => weak.upgrade().map(|sub| sub.id),
            ValueView::Sub(sub) => Some(sub.id),
            _ => None,
        });

        match target.as_ref().map(Value::view) {
            None => {}
            Some(ValueView::WeakSub(weak)) => {
                if let Some(sub) = weak.upgrade() {
                    if Some(sub.id) != current_callable_id && Some(sub.id) != current_block_id {
                        sig.set_leave_callable_id(Some(sub.id));
                    }
                } else {
                    return Err(RuntimeError::new("Callable has been freed"));
                }
            }
            Some(ValueView::Sub(data)) => {
                if Some(data.id) != current_callable_id && Some(data.id) != current_block_id {
                    sig.set_leave_callable_id(Some(data.id));
                }
            }
            Some(ValueView::Routine { package, name, .. }) => {
                sig.set_leave_routine(Some(
                    crate::qualified::qualified(package, name)
                        .as_str()
                        .to_string(),
                ));
            }
            Some(ValueView::Nil) => {}
            Some(ValueView::Package(name)) if name == crate::sym!("Any") => {}
            Some(ValueView::Package(name)) if name == crate::sym!("Sub") => {
                let caller_callable_id = self
                    .last_caller_env()
                    .and_then(|env| env.callable_id())
                    .filter(|i| *i > 0)
                    .map(|i| i as u64);
                if let Some(id) = caller_callable_id {
                    sig.set_leave_callable_id(Some(id));
                } else if let Some(frame) = self.routine_stack_top() {
                    sig.set_leave_routine(Some(
                        crate::qualified::qualified(frame.package, frame.name)
                            .as_str()
                            .to_string(),
                    ));
                }
            }
            Some(ValueView::Package(name)) if name == crate::sym!("Block") => {}
            Some(ValueView::Str(label)) => {
                sig.label = Some(label.to_string());
            }
            Some(_)
                if let Some(label) = crate::value::label::label_name(target.as_ref().unwrap()) =>
            {
                sig.label = Some(label);
            }
            Some(_) => {
                sig.label = Some(target.as_ref().unwrap().to_string_value());
            }
        }

        Err(sig)
    }


    /// A sunk `start` block died and nothing can observe its promise any more
    /// (#9767). Rakudo's scheduler reports it ("Unhandled exception in code
    /// scheduled on thread N", the message, the backtrace) and exits with
    /// status 1, on whichever thread finds out: the worker when the promise was
    /// sunk before it broke, the sinking thread when it broke first. The
    /// worker's buffered output is written first, since it came first.
    // Cost: O(o + m), o = the buffered output, m = the report's length.
    pub(crate) fn die_of_unhandled_break(
        &mut self,
        unhandled: crate::value::UnhandledBreak,
    ) -> Result<(), RuntimeError> {
        if !unhandled.output.is_empty() {
            self.io.emit_output(&unhandled.output);
        }
        if !unhandled.stderr_output.is_empty() {
            self.emit_stderr(&unhandled.stderr_output);
        }
        let report = crate::value::unhandled_promise_text(&unhandled.result, unhandled.thread_id);
        self.emit_stderr(&report);
        self.builtin_exit(&[Value::int(1)]).map(|_| ())
    }

    pub(super) fn builtin_exit(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let code = match args.first().map(Value::view) {
            Some(ValueView::Int(i)) => i,
            Some(ValueView::Bool(b)) => {
                if b {
                    1
                } else {
                    0
                }
            }
            Some(ValueView::Num(f)) => f as i64,
            Some(_) => args.first().unwrap().to_f64() as i64,
            _ => 0,
        };
        // rakudo's `exit` is overridable through the dynamic `&*EXIT` hook: when
        // a caller has one in scope, `exit` CALLS it with the status instead of
        // ending the process. In statement (sink) position the call then LEAVES
        // the enclosing block, which returns Nil, exactly like `leave` (measured
        // against raku 2026.11: `sub f { my &*EXIT = -> $c { say "trapped $c" };
        // exit 7; say "continues"; 42 }; say f()` prints `trapped 7` then `Nil`,
        // and at the mainline the rest of the unit is skipped with status 0).
        // The genuine upstream `Test.rakumod`'s `exits-ok` is built entirely on
        // this hook, but it is a plain language feature, nothing Test-specific.
        // TODO: rakudo leaves only the innermost block (an `if`/bare block/loop
        // iteration), mutsu leaves the routine or the unit. Also only a sunk
        // `exit` leaves in rakudo; `my $x = exit 1` keeps going
        // and yields the hook's value. This leaves in every position.
        if let Some(hook) = self.env.get("&*EXIT").cloned()
            && is_exit_hook_callable(&hook)
        {
            self.call_sub_value(hook, vec![Value::int(code)])?;
            return self.builtin_leave(&[]);
        }
        // Roast has an `exit` in a CHECK phaser run the unit's END phasers
        // (S04-phasers/exit-in-check.t), as one in the mainline does.
        if self.control.check_phaser_kinds.last() == Some(&"CHECK") {
            self.control.mainline_unstarted = false;
        }
        self.request_process_exit(code);
        Ok(Value::NIL)
    }

    /// End the program with status `code`: the shared tail of `exit` and
    /// `nqp::exit` (which skips the `&*EXIT` hook and, via
    /// `ControlState::skip_end_phasers`, the END phasers).
    pub(super) fn request_process_exit(&mut self, code: i64) {
        // An `exit` raised while the process is already exiting (an END phaser's
        // own `exit`) still unwinds, but the status was decided by the first
        // one — rakudo's `the-end-is-nigh` latch. See `finish`.
        let code = if self.control.exit_status_locked {
            self.control.exit_code
        } else {
            code
        };
        self.control.halted = true;
        self.control.exit_code = code;
        // Signal any sleeping threads that the process should exit.
        // This is used when exit() is called from a `start` block or
        // signal handler -- the main thread may be blocked in sleep()
        // and needs to wake up.
        if !self.eval.nested_mode {
            set_global_exit_flag(code);
            // `exit` terminates the PROCESS in raku, wherever it is called,
            // and the process runs its END phasers on the way out. Those
            // belong to the main program's interpreter, so a worker hands its
            // `exit` over to it (ADR-11617) instead of returning.
            if self.io.output_sink().is_thread_clone {
                self.io.exit_from_worker(code);
            }
        }
    }


    pub(super) fn builtin_warn(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let args = &read_containers(args)[..];
        let mut message = String::new();
        // The messages are a slurpy: a list among them is its elements.
        let spread;
        let args = if args
            .iter()
            .any(|arg| matches!(arg.view(), ValueView::Array(_, kind) if !kind.is_itemized()))
        {
            let mut items = Vec::new();
            crate::runtime::types::flatten_into_slurpy(args, &mut items);
            spread = items;
            &spread[..]
        } else {
            args
        };
        for arg in args {
            message.push_str(&match arg.view() {
                ValueView::Package(class) if self.has_user_method(class.as_str(), "Str") => {
                    self.type_object_text(arg)
                }
                // Making the text of a type object warns by itself.
                ValueView::Package(class) => self
                    .warn_type_object_string_context(class.as_str(), false)?
                    .to_string_value(),
                ValueView::Nil => String::new(),
                // Each argument gives its `.Str`, an object in a list too.
                _ => self
                    .coerce_stringy_operand(arg.clone())?
                    .to_string_value()
                    .to_string(),
            });
        }
        if message.is_empty() {
            message = "Warning: something's wrong".to_string();
        }
        // Append the innermost backtrace frame (`  in sub f at FILE line N`) so
        // the stderr output names the routine and file the `warn` ran in
        // (#13379); Rakudo prints that one frame only, not the callers. The
        // callsite line was set by the VM right before dispatching this
        // builtin; a warn with no live frame falls back to the unit.
        message.push('\n');
        message.push_str(&self.warning_location());
        // When no CONTROL handler is active (`control_handler_depth == 0`), this
        // warn's only possible fate is the default handler: print to stderr and
        // resume. Handle it inline here, at the raise site, rather than returning
        // an `Err` that unwinds the Rust call stack. Unwinding loses every frame
        // between here and the top-level loop, so a `warn` raised deep inside a
        // method/sub chain (e.g. `render -> log -> &warn.()`) would abandon the
        // whole computation instead of resuming it (cross-frame warn). Because
        // `control_handler_depth == 0` guarantees there is no `CONTROL`/`when
        // CX::Warn` block on the stack, there is no `succeed`/unwind target to
        // honour, so resolving the warn locally is complete and correct here.
        // Rakudo's `warn` answers 0 once the warning is resumed, whoever
        // resumes it (the default handler, `quietly`, a CONTROL block's
        // `.resume`): `$fh || warn(...)` is then 0 (Git::Config).
        if self.control.control_handler_depth == 0 {
            if !self.io.warning_suppressed() {
                self.write_warn_to_stderr(&message);
            }
            return Ok(Value::int(0));
        }
        // A CONTROL handler is active somewhere up the dynamic call stack. Run
        // it INLINE here, at the raise site, as rakudo does (#9510): returning
        // an `Err` instead would unwind the Rust call stack to the CONTROL
        // block's frame, destroying every frame between here and there, so a
        // resuming handler could not continue the computation after the
        // `warn`. A handler that ends its region without resuming (`when
        // CX::Warn { }`) comes back as a warn signal stamped with that region's
        // verdict, which the region applies as it unwinds.
        self.try_control_inline(&message).map(|_| Value::int(0))
    }

    /// The `Str` COERCION of a `Regex`, or `None` when `v` is not one.
    ///
    /// rakudo refuses to hand back a regex's source text in string context: it
    /// warns "Regex object coerced to string (please use .gist or .raku to do
    /// that)" and resumes with the regex's `.name` -- which is the EMPTY string
    /// for an anonymous `/.../`, `rx/.../` or `rx:i/.../`, and the declared name
    /// for a `regex`/`token`/`rule` routine (`~&foo` is `"foo"`, matching
    /// `Code.Str`). `.gist` and `.raku` legitimately show the source and are
    /// untouched -- the two consumers used to share one answer
    /// (`to_string_value`), which is what made `(/a/).Str` be `"/a/"`.
    ///
    /// It matters beyond the coercion itself: a smartmatch of a `Regex`
    /// against a `Regex` stringifies the LHS to give the RHS a subject, and
    /// `"/a/"` really does contain an `a`, so `$_ ~~ $_` on a regex topic
    /// reported a spurious `Match` where rakudo answers `Nil`.
    ///
    /// The named case is what lets the vendored `Test`'s `is` compare two
    /// regex routines: its `$got eq $expected` stringifies both, and returning
    /// the empty string for every one of them made *any* two named regexes
    /// compare equal to each other and unequal to nothing
    /// (roast S02-magicals/sub.t, `&?ROUTINE is correct inside a regex`).
    pub(crate) fn regex_str_coercion(&mut self, v: &Value) -> Option<Result<Value, RuntimeError>> {
        if !Self::is_regex_like_value(v) || self.types.mixin_composes_method(v, "Str") {
            return None;
        }
        // Only a `Routine` carries a declared name; the two anonymous shapes
        // stringify to the empty string, as rakudo's nameless `Code.Str` does.
        let name = match v.clone().without_regex_roles().view() {
            ValueView::Routine {
                is_regex: true,
                name,
                ..
            } => name.resolve(),
            _ => String::new(),
        };
        Some(self.raise_resumable_warning(
            &format!(
                "{} object coerced to string (please use .gist or .raku to do that)",
                crate::value::types::what_type_name(v)
            ),
            Value::str(name),
        ))
    }

    /// The three value shapes a `Regex` can take: an anonymous `/.../`, one
    /// carrying adverbs, and a named `regex`/`token`/`rule` routine; roles may
    /// be mixed into each.
    pub(crate) fn is_regex_like_value(v: &Value) -> bool {
        v.is_regex_shape()
            || (v.is_mixin_value() && v.clone().without_regex_roles().is_regex_shape())
    }

    /// Raise a resumable warning from an arbitrary raise site: print-and-resume
    /// inline when no CONTROL handler is active (returning `resume` as the
    /// expression's value), or offer it to the active CONTROL handlers inline
    /// (`try_control_inline`). Op-level warn sites (e.g. the `+Any` numeric
    /// coercion) must use this instead of returning a bare
    /// `warn_signal_with_resume` error: the unwinding signal carries its resume
    /// value in `return_value`, which function-call boundaries treat as an
    /// explicit `return` — silently swallowing the warning and abandoning the
    /// rest of the callee body (#9510).
    pub(crate) fn raise_resumable_warning(
        &mut self,
        message: &str,
        resume: Value,
    ) -> Result<Value, RuntimeError> {
        if self.control.control_handler_depth == 0 {
            if !self.io.warning_suppressed() {
                self.write_warn_to_stderr(message);
            }
            return Ok(resume);
        }
        self.try_control_inline(message).map(|_| resume)
    }



    // Cost: O(m), m = length of the message.
    pub(super) fn builtin_stub_die_signal(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let ex = make_stub_exception(stub_message(args));
        // Raku's `...` uses `fail` semantics: the stub returns a Failure to
        // its direct caller rather than throwing immediately.  At the top
        // level (or when sunk outside a sub boundary) the Failure propagates
        // as an exception, matching rakudo's behaviour.
        Err(self.runtime_error_from_exception_value(ex, true))
    }

    /// `!!!`: unlike `...`, the stub dies at once instead of failing.
    // Cost: O(m), m = length of the message.
    pub(super) fn builtin_stub_fatal(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let ex = make_stub_exception(stub_message(args));
        Err(self.runtime_error_from_exception_value(ex, false))
    }

    /// Compile-target for constructs the parser recognizes as an undeclared
    /// bare variable (e.g. `%::{''}` — rakudo's "Variable '%' is not
    /// declared"). Raises X::Undeclared with symbol/what/line attributes.
    pub(super) fn builtin_undeclared_var_die(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let symbol = args.first().map(Value::to_string_value).unwrap_or_default();
        let msg = format!(
            "Variable '{symbol}' is not declared. Perhaps you forgot a 'sub' if this was\nintended to be part of a signature?"
        );
        let mut attrs = ValueMap::default();
        attrs.insert("symbol".to_string(), Value::str(symbol));
        attrs.insert("what".to_string(), Value::str_from("Variable"));
        attrs.insert("line".to_string(), Value::int(self.cur_source_line));
        attrs.insert("message".to_string(), Value::str(msg));
        Err(RuntimeError::typed("X::Undeclared", attrs))
    }

    pub(super) fn builtin_stub_warn(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let message = stub_message(args);
        // Resolve inline (like `builtin_warn`) rather than returning a bare
        // `warn_signal` error: `???` now parses at list-prefix precedence
        // (#9780) and can appear as the left operand of `or`/`andthen`/...,
        // where the following bytecode expects a pushed value. The top-level
        // `is_warn()` recovery path only pushes a signal's `return_value` (see
        // `vm_run_loop.rs`), which `warn_signal` never carries — harmless for
        // a bare stub statement (`SinkPop` tolerates an empty stack) but a
        // hard VM panic (`Dup` on an empty stack) once combined with `or`.
        // Its value is the 0 of a resumed `warn`: `??? $x or say "c"` warns and
        // then runs the `or`'s right side.
        let text = match message.view() {
            ValueView::Package(_) | ValueView::Nil => "Something went wrong in (StubCode)".into(),
            _ => message.to_string_value(),
        };
        self.raise_resumable_warning(&text, Value::int(0))
    }

    pub(super) fn builtin_incdec_nomatch(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        let caller = args
            .first()
            .map(Value::to_string_value)
            .unwrap_or_else(|| "postfix:<++>".to_string());
        // The operand, evaluated by the call (`++(++$x)` steps `$x` first).
        let operand = args.get(1).map(|v| v.clone().deref_container());
        Err(crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
            &caller,
            operand.as_ref(),
        ))
    }

    /// The hash a prefix hyper over the hash `source` answers: one of its type,
    /// whose elements that type accepts, without its default.
    // Cost: O(n) type checks for a typed hash, n = entries.
    fn hyper_hash_answer(
        &mut self,
        source: &crate::gc::Gc<crate::value::HashData>,
        entries: ValueMap,
    ) -> Result<Value, RuntimeError> {
        if let Some(of) = source.value_type.clone().filter(|of| !matches!(of.as_str(), "Any" | "Mu")) {
            for value in entries.values() {
                if !self.declared_type_accepts(&of, value)? {
                    return Err(self.typecheck_assignment_failure(&of, value, None));
                }
            }
        }
        let mut answer = hash_of_same_type(source, entries);
        if source.default.is_some() {
            answer.with_hash_mut(|hash| crate::gc::Gc::make_mut(hash).default = None);
        }
        Ok(answer)
    }

    pub(super) fn builtin_hyper_prefix(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // A junction threads the operator over its eigenstates.
        if let [op, operand] = args
            && let ValueView::Junction { kind, values } = operand.deref_container().view()
        {
            let mut results = Vec::with_capacity(values.len());
            for eigenstate in values.iter() {
                results.push(self.builtin_hyper_prefix(&[op.clone(), eigenstate.clone()])?);
            }
            return Ok(Value::junction(kind, results));
        }
        if args.len() < 2 {
            return Ok(Value::array(vec![]));
        }
        let own_operand;
        let args = if matches!(args[0].as_str(), Some("++" | "--")) {
            args
        } else {
            // Other threads may restructure the list (ADR-0068). The steps
            // write to its elements.
            own_operand = [
                args[0].clone(),
                crate::value::container_read::read_operand(args[1].clone()),
            ];
            &own_operand[..]
        };
        if args[0].as_str() == Some("|") {
            return Ok(hyper_slip(&args[1]));
        }
        // The operator descends into an element that is an unread Seq.
        self.reify_nested_map_grep_for_read(&args[1])?;
        if let Some(object) = Self::hyper_container_object(&args[1])
            && let Some(elements) = self.hyper_container_elements(&object)
        {
            let answer = self.builtin_hyper_prefix(&[args[0].clone(), elements])?;
            return Ok(self.hyper_answer_of_class(&object, answer, false));
        }
        // A `Positional`-but-not-`Iterable` object (a NativeCall `CArray`) hypers as
        // its `.list`: a unary hyper has no second operand for the candidates to tie on.
        // A `Buf`/`Blob` rebuilds the result with its own type (#21538).
        if let Some((class, elems)) = crate::value::value_buf::buf_hyper_operand(&args[1]) {
            let routine = format!("prefix:<{}>", args[0].to_string_value());
            let mut results = Vec::with_capacity(elems.len());
            for elem in elems {
                results.push(self.call_function(&routine, vec![elem])?);
            }
            return Ok(crate::value::value_buf::buf_hyper_result(class, results));
        }
        let mut expanded;
        let args = if let Some(list) = self.hyper_unary_object_list(&args[1])? {
            expanded = vec![args[0].clone(), list];
            &expanded[..]
        } else if crate::builtins::method_table::receiver_step::is_supply(&args[1])
            || args[1].is_match_instance()
        {
            expanded = args.to_vec();
            expanded[1] = self.try_compiled_method_or_interpret(
                args[1].deref_container(),
                "list",
                vec![],
            )?;
            &expanded[..]
        } else {
            args
        };
        // A role mixed into a list does not hide its elements.
        let mixed_in;
        let args = if let Some(elements) = self.types.mixed_in_elements(&args[1]) {
            mixed_in = [args[0].clone(), elements];
            &mixed_in[..]
        } else {
            args
        };
        // The candidates iterate the operand: the item it was read from
        // (`-«$list`) does not reach the result.
        let args = &[args[0].clone(), args[1].clone().deitemize_element()][..];
        let op = args[0].to_string_value();
        let routine = format!("prefix:<{}>", op);
        if let Some(result) = self.hyper_prefix_quanthash(&op, &routine, &args[1])? {
            return Ok(result);
        }
        fn apply_hyper_prefix(
            interp: &mut Interpreter,
            routine: &str,
            value: Value,
        ) -> Result<Value, RuntimeError> {
            // An element in a container of its own (`$n»++` leaves such) is the
            // list it holds.
            let holds_list = |inner: &Value| {
                matches!(inner.view(), ValueView::Array(..) | ValueView::Hash(_))
            };
            // An element that is not there is read, unless it is stepped.
            if value.names_missing_element()
                && !matches!(routine, "prefix:<++>" | "prefix:<-->")
            {
                let read = value.deref_container().hash_entry_read();
                return apply_hyper_prefix(interp, routine, read);
            }
            if value.with_deref(holds_list) && !holds_list(&value) {
                return apply_hyper_prefix(interp, routine, value.deref_container());
            }
            if let Some(object) = Interpreter::hyper_container_object(&value)
                && let Some(elements) = interp.hyper_container_elements(&object)
            {
                let answer = apply_hyper_prefix(interp, routine, elements)?;
                return Ok(interp.hyper_answer_of_class(&object, answer, false));
            }
            if let Some(list) =
                value.with_deref(crate::vm::vm_hyper_modified_call::nested_range_list)
            {
                return apply_hyper_prefix(interp, routine, list);
            }
            match value.view() {
                ValueView::Array(items, kind) => {
                    let mut mapped = Vec::with_capacity(items.len());
                    for (at, item) in items.iter().enumerate() {
                        mapped.push(apply_to_element(interp, routine, &value, item, at)?);
                    }
                    // `++«@a` steps a nested array where it is stored, so
                    // every other holder of that array sees it.
                    if kind.is_real_array() && matches!(routine, "prefix:<++>" | "prefix:<-->") {
                        let stored = stepped_elements(&items, &mapped);
                        Interpreter::array_inplace_reassign_inheriting_meta(&items, &stored, kind);
                    }
                    let answer = interp.hyper_nested_answer(&value, mapped)?;
                    Ok(if kind.is_itemized() { answer.item() } else { answer })
                }
                ValueView::Hash(map) => {
                    let mut mapped = ValueMap::default();
                    let mut stored = ValueMap::default();
                    // As for an array: `++«@a` steps the hash itself.
                    let steps = matches!(routine, "prefix:<++>" | "prefix:<-->");
                    for (key, item) in map.iter() {
                        let answer = apply_to_element(interp, routine, &value, item, 0)?;
                        if steps {
                            let kept = if item.is_container_ref() { item } else { &answer };
                            stored.insert(key.clone(), kept.clone());
                        }
                        mapped.insert(key.clone(), answer);
                    }
                    let answer = interp.hyper_hash_answer(&map, mapped)?;
                    if steps {
                        let stored = hash_of_same_type(&map, stored);
                        Interpreter::container_rebuild_in_place(&value, &stored);
                    }
                    Ok(answer.item())
                }
                ValueView::Seq(items) => {
                    let mut mapped = Vec::with_capacity(items.len());
                    for item in items.iter() {
                        mapped.push(apply_hyper_prefix(interp, routine, item.clone())?);
                    }
                    // The operator answers a List, as `».` does.
                    Ok(Value::array(mapped))
                }
                ValueView::Slip(items) => {
                    let mut mapped = Vec::with_capacity(items.len());
                    for item in items.iter() {
                        mapped.push(apply_hyper_prefix(interp, routine, item.clone())?);
                    }
                    Ok(Value::slip_arc(std::sync::Arc::new(mapped)))
                }
                _ => match interp.wrapped_builtin_operator(routine) {
                    Some(wrapped) => interp.call_sub_value(wrapped, vec![value.clone()]),
                    None => {
                        let value = interp.hyper_prefix_item(routine, value.clone())?;
                        interp.call_function(routine, vec![value])
                    }
                },
            }
        }
        /// [`apply_hyper_prefix`] for `item`, the element at `at` of `source`,
        /// which a warning about an undefined one names.
        fn apply_to_element(
            interp: &mut Interpreter,
            routine: &str,
            source: &Value,
            item: &Value,
            at: usize,
        ) -> Result<Value, RuntimeError> {
            if item.with_deref(Value::is_package_value) {
                let name =
                    crate::vm::vm_element_operand_name::list_element_name(source, item, at);
                interp.io.element_operand_names = Some(Box::new([name, None]));
            }
            refuse_step_of_list_item(routine, source, item)?;
            let result = apply_hyper_prefix(interp, routine, item.clone());
            interp.io.element_operand_names = None;
            result
        }
        // Auto-increment/decrement prefix hyper ops mutate the operand in place,
        // so the original container variable must be written back (e.g.
        // `--<<%h` and `--<<@a` both decrement the stored elements). Negation
        // (`-<<`) and other non-mutating prefixes only return a new container.
        let mutating = op == "++" || op == "--";
        // Handle hashes: apply the operation to values, preserving hash structure
        if let ValueView::Hash(map) = args[1].view() {
            let mut result_map = ValueMap::default();
            let mut stored = ValueMap::default();
            for (k, v) in map.iter() {
                let new_val = apply_to_element(self, &routine, &args[1], v, 0)?;
                if mutating {
                    let kept = matches!(v.view(), ValueView::ContainerRef(_));
                    stored.insert(k.clone(), if kept { v.clone() } else { new_val.clone() });
                }
                result_map.insert(k.clone(), new_val);
            }
            let result = self.hyper_hash_answer(&map, result_map)?;
            if mutating {
                let stored = hash_of_same_type(&map, stored);
                self.overwrite_hash_bindings_by_identity(&map, stored);
            }
            return Ok(result);
        }
        // Handle arrays: preserve the array kind and write the mutation back to
        // the original variable for auto-increment/decrement.
        if let ValueView::Array(items, kind) = args[1].view() {
            let mut results = Vec::with_capacity(items.len());
            for (at, item) in items.iter().enumerate() {
                results.push(apply_to_element(self, &routine, &args[1], item, at)?);
            }
            if crate::value::shaped_array::shaped_array_has_rows(&args[1]) {
                results = results
                    .iter()
                    .flat_map(crate::value::shaped_array::shaped_array_leaves)
                    .collect();
            }
            let mut refused = None;
            if mutating {
                Self::wrap_native_elements(items.value_type.as_deref(), &mut results)?;
                refused = self.check_rewritten_elements(&args[1], items.iter(), &mut results)?;
            }
            if mutating && let Some(shape) = crate::value::shaped_array::shaped_array_shape(&args[1]) {
                // A row was stepped where it is stored.
                if shape.len() == 1 {
                    let stepped = crate::value::shaped_array::replace_shaped_leaves(&args[1], &results);
                    self.overwrite_array_bindings_by_identity(&items, stepped);
                }
            } else if mutating {
                let stored = Value::array_with_kind(stepped_elements(&items, &results), kind);
                self.overwrite_array_bindings_by_identity(&items, stored);
            }
            if let Some(refused) = refused {
                return Err(refused);
            }
            return self.hyper_array_answer(&args[1], results, false);
        }
        let items = crate::runtime::value_to_list(&args[1]);
        let mut results = Vec::with_capacity(items.len());
        for item in items {
            results.push(apply_hyper_prefix(self, &routine, item)?);
        }
        Ok(Value::array(results))
    }
}

/// A hash with the type, the default and the traits of `source` that holds
/// `entries`.
// Cost: O(n), n = entries, besides the copy of `source`'s header.
fn hash_of_same_type(
    source: &crate::gc::Gc<crate::value::HashData>,
    entries: ValueMap,
) -> Value {
    let mut data = (**source).clone();
    data.map = entries;
    crate::vm::settle_answered_entries(&mut data);
    Value::hash_with_data(crate::gc::Gc::new(data))
}

/// Refuse `++«` and `--«` on an element of the `List` or `Map` `source` that has
/// no container of its own, as `++1` is refused.
// Cost: O(1).
fn refuse_step_of_list_item(
    routine: &str,
    source: &Value,
    item: &Value,
) -> Result<(), RuntimeError> {
    let is_list = matches!(source.view(), ValueView::Array(_, kind)
        if !kind.is_real_array() && !kind.is_shaped())
        || source.is_immutable_map();
    // An object may have a candidate of its own, and a list is descended into.
    let is_plain = !matches!(
        item.view(),
        ValueView::ContainerRef(_)
            | ValueView::HashEntryRef { .. }
            | ValueView::Array(..)
            | ValueView::Hash(_)
            | ValueView::Seq(_)
            | ValueView::Slip(_)
            | ValueView::Instance { .. }
            | ValueView::Mixin(..)
    );
    if is_list && is_plain && matches!(routine, "prefix:<++>" | "prefix:<-->") {
        return Err(crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
            routine,
            Some(item),
        ));
    }
    Ok(())
}

/// What an array holds after `++«` or `--«` stepped its elements to `results`:
/// a nested array was stepped where it is stored, so it stays the same array,
/// and so does the container of an element that has one (`@a[0] := $c`).
// Cost: O(n), n = elements of the array.
fn stepped_elements(
    items: &[Value],
    results: &[Value],
) -> crate::gc::Gc<crate::value::ArrayData> {
    let stored = items.iter().zip(results).map(|(item, result)| {
        let stepped_in_place = match item.view() {
            ValueView::Array(_, kind) => kind.is_real_array(),
            ValueView::ContainerRef(_) => true,
            _ => false,
        };
        if stepped_in_place { item.clone() } else { result.clone() }
    });
    crate::gc::Gc::new(crate::value::ArrayData::new(stored.collect()))
}

/// `|<< $operand`: the operand with `|` applied to each element, as any other
/// hyper prefix. A `Buf`/`Blob` element gives its own elements; a list element
/// is descended into and stays one element. The answer is a list, not a `Slip`.
// Cost: O(n), n = elements at every level.
fn hyper_slip(operand: &Value) -> Value {
    use crate::value::ArrayKind;
    fn slip_elements(items: &[Value]) -> Vec<Value> {
        let mut slipped = Vec::with_capacity(items.len());
        for item in items {
            let item = item.deref_container();
            if let Some((_, elements)) = crate::value::value_buf::buf_hyper_operand(&item) {
                slipped.extend(elements);
                continue;
            }
            match item.view() {
                ValueView::Array(inner, kind) => slipped.push(Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(slip_elements(&inner))),
                    kind.itemize(),
                )),
                ValueView::Slip(inner) => slipped.extend(slip_elements(&inner)),
                _ if item.is_range() || matches!(item.view(), ValueView::Seq(_)) => {
                    let inner = slip_elements(&crate::runtime::value_to_list(&item));
                    slipped.push(Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(inner)),
                        ArrayKind::List.itemize(),
                    ));
                }
                _ => slipped.push(item),
            }
        }
        slipped
    }
    let operand = operand.deref_container();
    if matches!(operand.view(), ValueView::Hash(_))
        || crate::value::value_buf::buf_hyper_operand(&operand).is_some()
    {
        return operand;
    }
    let kind = match operand.view() {
        ValueView::Array(_, kind) if kind.is_real_array() => ArrayKind::Array,
        _ => ArrayKind::List,
    };
    let items = match crate::runtime::utils::shaped_array_iteration_leaves(&operand) {
        Some(leaves) => leaves,
        None => crate::runtime::value_to_list(&operand),
    };
    Value::array_with_kind(
        crate::gc::Gc::new(crate::value::ArrayData::new(slip_elements(&items))),
        kind,
    )
}

pub(super) fn leave_return_value(args: &[Value]) -> Option<Value> {
    match args {
        [] => None,
        [single] => Some(single.clone()),
        _ => Some(Value::slip_arc(std::sync::Arc::new(args.to_vec()))),
    }
}

/// Whether a `&*EXIT` slot actually holds something `exit` can invoke. A
/// declared-but-unassigned `my &*EXIT;` holds the `Callable` type object,
/// which must NOT swallow the exit.
fn is_exit_hook_callable(v: &Value) -> bool {
    matches!(
        v.view(),
        ValueView::Sub(_) | ValueView::Routine { .. } | ValueView::WeakSub(_)
    )
}

pub(super) fn make_stub_exception(message: Value) -> Value {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), message);
    Value::make_instance(crate::sym!("X::StubCode"), attrs)
}

/// The message of a stub operator: its arguments joined, or
/// `ast::stub::DEFAULT_MESSAGE` when the source wrote none.
/// What `... MESSAGE` was given: `X::StubCode.message` answers it as it is, so
/// an undefined one leaves the exception without a text.
// Cost: O(m), m = length of the message.
fn stub_message(args: &[Value]) -> Value {
    match args {
        [] => Value::str_from(crate::ast::stub::DEFAULT_MESSAGE),
        [message] => message.deref_container(),
        _ => Value::str(args.iter().map(Value::to_string_value).collect()),
    }
}

impl crate::runtime::io_state::IoState {
    /// End the process from a worker thread with status `code` (ADR-11617).
    /// The worker's buffered output is written first, since it came first; then
    /// the main program's interpreter is asked to adopt the `exit` — unwind,
    /// run END, exit with `code`. The main thread may be stuck in a long native
    /// computation that never polls (`start { sleep 2; exit }; EVAL 'say
    /// 1.0000001 ** 10**8'`, A01-limits/overflow.t), so if nobody adopts the
    /// `exit` within `exit_handover::GRACE` the worker ends the process itself,
    /// without END, as it did before the handover existed.
    // Cost: O(o), o = this thread's buffered output, plus the wait.
    pub(crate) fn exit_from_worker(&mut self, code: i64) -> ! {
        use std::io::Write;
        let (out, err, shared_out, shared_err) = {
            let mut sink = self.output_sink_mut();
            (
                std::mem::take(&mut sink.output),
                std::mem::take(&mut sink.stderr_output),
                sink.shared_thread_output.clone(),
                sink.shared_thread_stderr.clone(),
            )
        };
        // Taken, not copied: the main thread drains the shared buffers again
        // in `finish` once it adopts the `exit`.
        let mut stdout = std::io::stdout();
        if let Some(so) = shared_out {
            let _ = stdout.write_all(std::mem::take(&mut *so.lock().unwrap()).as_bytes());
        }
        let _ = stdout.write_all(out.as_bytes());
        let _ = stdout.flush();
        let mut stderr_h = std::io::stderr();
        if let Some(se) = shared_err {
            let _ = stderr_h.write_all(std::mem::take(&mut *se.lock().unwrap()).as_bytes());
        }
        let _ = stderr_h.write_all(err.as_bytes());
        let _ = stderr_h.flush();
        // The browser build runs `start` blocks on its one thread: there is no
        // main thread to wait for.
        #[cfg(target_arch = "wasm32")]
        crate::native_exit_gate::exit_process(code as i32);
        #[cfg(not(target_arch = "wasm32"))]
        match crate::exit_handover::request(code) {
            crate::exit_handover::Request::Made => {
                // Quiescent while waiting and parked: the main thread may
                // need a stop-the-world collection on its way to END.
                let adopted = crate::gc::block_quiescent(|| {
                    crate::exit_handover::await_adoption(crate::exit_handover::GRACE)
                });
                if !adopted {
                    crate::native_exit_gate::exit_process(code as i32);
                }
                crate::gc::block_quiescent(|| crate::exit_handover::park_forever())
            }
            // An earlier `exit` owns the status; the main thread (or that
            // worker's fallback) ends the process.
            crate::exit_handover::Request::AlreadyExiting => {
                crate::gc::block_quiescent(|| crate::exit_handover::park_forever())
            }
            crate::exit_handover::Request::Closed => crate::native_exit_gate::exit_process(code as i32),
        }
    }
}
