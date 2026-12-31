//! `Exception`'s and `Failure`'s control methods (`throw`, `rethrow`, `die`,
//! `fail`, `resume`, `Failure`), the handlers of their rows (ADR-11276 §9.163).

use super::*;

/// The owners whose control-method rows an exception or a `Failure` reaches.
const CONTROL_OWNERS: [&str; 2] = ["Exception", "Failure"];


/// Whether `class` is one of the built-in control exceptions.
// Cost: O(1), a scan of a constant list.
pub(super) fn is_control_class(class: &str) -> bool {
    payload_free_control(class).is_some()
        || matches!(
            class,
            "CX::Done" | "CX::Emit" | "CX::Return" | "CX::Take" | "CX::Warn"
        )
}

/// Whether `target` is a control exception the program built with `.new`: one
/// a construct raised carries the backtrace of where that happened.
// Cost: O(1).
pub(crate) fn is_hand_built_control(target: &Value) -> bool {
    matches!(target.view(), ValueView::Instance { class_name, attributes, .. }
        if is_control_class(class_name.as_str())
            && !attributes.as_map().contains_key(crate::sym!("backtrace"))
            && !attributes.as_map().contains_key(crate::sym!("label")))
}

/// Whether `target` is a control exception that a construct (`next`, `warn`)
/// raised, as a `CONTROL` block gets it.
// Cost: O(1).
fn is_raised_control(target: &Value) -> bool {
    matches!(target.view(), ValueView::Instance { class_name, attributes, .. }
        if is_control_class(class_name.as_str())
            && attributes.as_map().contains_key(crate::sym!("backtrace")))
}

/// The error for a control exception that no `CONTROL` block is there to take.
// Cost: O(1).
pub(crate) fn no_control_handler() -> RuntimeError {
    RuntimeError::typed_msg("X::ControlFlow", "control exception without handler")
}

/// The control signal a built-in `CX::*` class stands for, when the signal
/// needs nothing but its label to travel on.
// Cost: O(1).
fn payload_free_control(class: &str) -> Option<crate::value::Control> {
    use crate::value::Control;
    Some(match class {
        "CX::Next" => Control::Next,
        "CX::Last" => Control::Last,
        "CX::Redo" => Control::Redo,
        "CX::Proceed" => Control::Proceed,
        "CX::Succeed" => Control::Succeed,
        _ => return None,
    })
}

impl Interpreter {
    /// Answer a control method of `Exception` or `Failure` from its row, for
    /// an instance or type object whose MRO reaches that owner (a user
    /// subclass included). `None` when neither owner has an interpreter row
    /// for the call, or the receiver is neither.
    // Cost: O(k) to find the row, k = rows named `method`; then one MRO read,
    // O(d), d = its length, plus the handler's own cost.
    pub(super) fn exception_control_by_mro(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // Any other call skips the row lookup, which would otherwise intern the
        // name and probe both owners on every method call. The control rows
        // themselves say which names those are.
        if !crate::builtins::method_table::exception_control::declares(method) {
            return None;
        }
        let class = match target.view() {
            ValueView::Instance { class_name, .. } if !target.is_match_instance() => class_name,
            ValueView::Package(name) => name,
            _ => return None,
        };
        let method_sym = Symbol::intern(method);
        let has_row = |owner: &str| {
            crate::builtins::method_table::owner_row(Symbol::intern(owner), method_sym, args.len())
                .is_some_and(|id| {
                    matches!(
                        crate::builtins::method_table::row(id).handler(),
                        crate::builtins::method_table::Handler::Interp(_)
                    )
                })
        };
        if !CONTROL_OWNERS.into_iter().any(has_row) {
            return None;
        }
        let class = class.resolve();
        let mro = self.types.class_mro(&class);
        // Some built-in `X::`/`CX::` classes have catalog MROs (such as
        // `CX::Take`) that do not list Exception.
        let builtin_exception = class.starts_with("X::") || class.starts_with("CX::");
        let owner = CONTROL_OWNERS.into_iter().find(|&owner| {
            has_row(owner)
                && (class == owner
                    || (owner == "Exception" && builtin_exception)
                    || mro.iter().any(|p| p.as_str() == owner))
        })?;
        crate::builtins::method_table::invoke_mro_late(self, &[owner], method, args, target)
    }

    /// Answer `message`, `gist`, `Str`, `Stringy`, `backtrace` or `payload` of a
    /// built-in exception instance from its owner's row
    /// (`method_table::exception`). A class with a method of its own, or one
    /// whose message the interpreter must compute, keeps its ordinary dispatch.
    // Cost: O(1) to decline a method with no row; otherwise one class-registry
    // probe plus the row's handler.
    pub(crate) fn exception_rows_by_owner(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !args.is_empty()
            || !matches!(
                method,
                "message" | "gist" | "Str" | "Stringy" | "backtrace" | "payload"
                    | "explain" | "operation" | "gotn" | "expectedn" | "priors"
            )
        {
            return None;
        }
        if let ValueView::Package(name) = target.view() {
            if method == "message"
                && let Some(text) = crate::value::exception_message::type_object_message(name.as_str())
            {
                return Some(Ok(Value::str(text)));
            }
            return self.exception_type_object_refusal(name.as_str(), method).map(Err);
        }
        if !target.instance_is_exception_by_name() {
            return None;
        }
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        let cn = class_name.resolve();
        if self.has_user_method(&cn, method) {
            return None;
        }
        // An `X::AdHoc` message is `$!payload.Str`; an object payload's `Str`
        // may be user code, which the pure rows cannot run (#19083).
        if cn == "X::AdHoc"
            && let Some(payload) = adhoc_object_payload(target)
            && let Some(answer) = self.adhoc_object_payload_text(target, &payload, method)
        {
            return Some(answer);
        }
        if cn == "X::AdHoc"
            && let ValueView::Instance { attributes, .. } = target.view()
            && let Some(payload) = attributes.as_map().get("payload").cloned()
            && let Err(error) = self.reify_elements_of_args(std::slice::from_ref(&payload))
        {
            return Some(Err(error));
        }
        if (matches!(method, "gist" | "Str" | "Stringy")
            && self.exception_render_needs_interpreter(target, &cn))
        {
            return None;
        }
        crate::builtins::method_table::exception::answer(target, method)
    }

    /// The refusal an exception type object (`Exception`, a built-in `X::`/`CX::`
    /// class, or a user subclass) gets for a method `Exception` declares with a
    /// `:D` invocant (`Exception.backtrace`), unless the class has a method of
    /// its own by that name.
    // Cost: O(1) to decline a method whose row admits a type object; otherwise
    // O(m) for the class's MRO, m = its length, plus the message's.
    fn exception_type_object_refusal(&mut self, class: &str, method: &str) -> Option<RuntimeError> {
        let refusal = crate::builtins::method_table::exception::type_object_refusal(class, method)?;
        let is_exception = class == "Exception"
            || class.starts_with("X::")
            || class.starts_with("CX::")
            || self.types.class_mro(class).iter().any(|p| *p == crate::sym!("Exception"));
        (is_exception && !self.has_user_method(class, method)).then_some(refusal)
    }


    /// `message`, `Str`, `Stringy` or `gist` of an `X::AdHoc` whose text is
    /// its object payload's `Str`; `None` for another method.
    // Cost: the payload's `Str` call, plus O(b) for `gist`, b = chars of the
    // backtrace.
    fn adhoc_object_payload_text(
        &mut self,
        target: &Value,
        payload: &Value,
        method: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(method, "message" | "Str" | "Stringy" | "gist") {
            return None;
        }
        // A `Str` that dies makes `message` die, as in rakudo; `print`'s
        // renderer would swallow it.
        let text = match payload.view() {
            // The payload an exception wraps is asked, not the exception.
            ValueView::Instance { .. } => self
                .call_method_with_values(payload.clone(), "Str", vec![])
                .and_then(|r| crate::runtime::unbox_str_answer(&r)),
            _ => self.render_str_value_checked(payload),
        };
        let text = match text {
            Ok(text) => text,
            Err(err) => return Some(Err(err)),
        };
        let backtrace = match target.view() {
            ValueView::Instance { attributes, .. } if method == "gist" => attributes
                .as_map()
                .get(crate::sym!("backtrace"))
                .map(Value::to_string_value)
                .unwrap_or_default(),
            _ => String::new(),
        };
        Some(Ok(Value::str(if backtrace.is_empty() {
            text
        } else {
            format!("{text}\n{backtrace}")
        })))
    }

    /// `Exception.throw`, `rethrow`, `die`, `fail` and `resume` on an exception
    /// instance, a user subclass's included: raise it (as a control exception
    /// for a class doing `X::Control`, as a warning for a `CX::Warn`), return a
    /// `Failure` carrying it, or signal its handler to resume.
    ///
    /// The text is `$exc.message`, never the raw attribute; a user
    /// `method message` is not run at the throw site, since Rakudo evaluates it
    /// lazily (`X.new.throw` under `dies-ok` never runs it, #12625).
    // Cost: O(d + m + s), d = the class's MRO length, m = chars of the message,
    // s = routine-stack depth (the backtrace of a built-in exception thrown
    // without one).
    /// `$exception.throw($backtrace)`: throw it carrying the given backtrace,
    /// not the throw site's (a mapped driver exception keeps the original one).
    // Cost: O(1) plus [`Self::exception_control`].
    pub(crate) fn exception_throw_with_backtrace(
        &mut self,
        target: &Value,
        backtrace: &Value,
    ) -> Result<Value, RuntimeError> {
        let target = match target.view() {
            ValueView::Instance {
                class_name,
                attributes,
                id,
            } if !backtrace.is_nil() && self.types.value_is_exception_instance(target) => {
                let mut attrs = attributes.as_map().clone();
                attrs.insert("backtrace".to_string(), backtrace.clone());
                Value::write_back_sharing(&attributes, class_name, attrs, id)
            }
            _ => target.clone(),
        };
        self.raise_exception(&target, "throw", false)
    }

    /// `throw` / `rethrow` / `die` / `fail` / `resume` on an exception. A
    /// plain `.throw` stamps the exception with this throw site's frames, a
    /// re-throw included; `.rethrow` keeps the ones it has (#20191).
    // Cost: as [`Self::raise_exception`].
    pub(crate) fn exception_control(
        &mut self,
        target: &Value,
        method: &str,
    ) -> Result<Value, RuntimeError> {
        self.raise_exception(target, method, method == "throw")
    }

    /// `die $value` of a control exception the program built: what its `.throw`
    /// does. `None` for any other value.
    // Cost: O(1) for another value, else as [`Self::exception_control`].
    pub(crate) fn die_with_built_control(
        &mut self,
        value: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        self.throws_as_control(value)
            .then(|| self.exception_control(value, "throw"))
    }

    /// Whether throwing `value` offers it to the CONTROL handlers: a control
    /// exception the program built, or an instance of a class of its own that
    /// does `X::Control`. A subclass of `CX::Warn` is a warning.
    // Cost: O(1) for a value that is no instance of a user class; O(d)
    // otherwise, d = its MRO.
    pub(crate) fn throws_as_control(&mut self, value: &Value) -> bool {
        if is_hand_built_control(value) {
            return true;
        }
        let ValueView::Instance { class_name, .. } = value.view() else {
            return false;
        };
        let class = class_name.as_str();
        if !self.types.registry().classes.contains_key(class) {
            return false;
        }
        let warn = crate::sym!("CX::Warn");
        self.class_does_role(class, "X::Control") && !self.types.class_mro(class).contains(&warn)
    }

    /// `self!throw` of the Failure `value` when it carries a control exception,
    /// which is offered to the CONTROL handlers first. `Ok` when one of them
    /// resumed it; `None` for any other value. A handled Failure counts only
    /// with `include_handled`.
    // Cost: O(1) unless `value` is such a Failure; then as
    // [`Self::exception_control`].
    pub(crate) fn throw_failed_control(
        &mut self,
        value: &Value,
        include_handled: bool,
    ) -> Option<Result<(), RuntimeError>> {
        let held = value.deref_container();
        if !crate::value::failure_class::is_failure_value(&held)
            || (!include_handled && held.is_failure_handled())
        {
            return None;
        }
        let ValueView::Instance { attributes, .. } = held.view() else {
            return None;
        };
        let exception = attributes
            .as_map()
            .get(crate::sym!("exception"))
            .cloned()?;
        if !self.throws_as_control(&exception) {
            return None;
        }
        held.mark_failure_handled();
        Some(self.exception_control(&exception, "throw").map(drop))
    }

    /// `.resume` of `target`. Only the exception a running handler was given
    /// resumes, and never one that leaves a loop or a routine.
    // Cost: O(1).
    fn resume_exception(&self, target: &Value) -> RuntimeError {
        let has_backtrace = matches!(target.view(), ValueView::Instance { attributes, .. }
            if attributes.as_map().contains_key(crate::sym!("backtrace")));
        if self.control.handled_exceptions.is_empty() {
            return RuntimeError::new(if has_backtrace {
                "Too late to resume this exception"
            } else {
                "Can only resume an exception object"
            });
        }
        let leaves = matches!(target.view(), ValueView::Instance { class_name, .. }
            if matches!(class_name.as_str(), "CX::Next" | "CX::Last" | "CX::Redo" | "CX::Return"));
        // One the program built and threw goes on after its `.throw`.
        if leaves && Interpreter::has_empty_backtrace(target) {
            return RuntimeError::new("This exception is not resumable");
        }
        RuntimeError::resume_signal()
    }

    /// [`Self::exception_control`], with `restamp` saying whether a backtrace
    /// the exception already carries is replaced by this throw site's.
    // Cost: O(d + m + s), d = the class's MRO length, m = chars of the
    // message, s = routine-stack depth when a backtrace is built.
    fn raise_exception(
        &mut self,
        target: &Value,
        method: &str,
        restamp: bool,
    ) -> Result<Value, RuntimeError> {
        if method == "resume" {
            return Err(self.resume_exception(target));
        }
        // `$exc.fail` is `fail $exc`: a Failure carrying the exception, which
        // throws only when sunk or used unhandled.
        if method == "fail" {
            // `try self.throw` gives the Failure its exception: for a control
            // exception that no handler takes, the error saying so.
            if self.throws_as_control(target) {
                return match self.exception_control(target, "throw") {
                    Err(err) if err.control.is_none() && err.exception.is_some() => {
                        self.builtin_fail(&[err.exception_value()])
                    }
                    other => other,
                };
            }
            return self.builtin_fail(std::slice::from_ref(target));
        }
        // `.throw` and `.die` of the exception a CONTROL block was given throw
        // it as an ordinary exception; `.rethrow` sends it on (#24273).
        if matches!(method, "throw" | "die") && is_raised_control(target) {
            let target = self.with_throw_site_backtrace(target, method, true);
            let error = self.runtime_error_from_exception_value(target, false);
            return self.try_catch_inline(error);
        }
        let hand_built =
            matches!(method, "throw" | "die") && is_hand_built_control(target);
        let target = self.with_throw_site_backtrace(target, method, restamp);
        let cn = match target.view() {
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            _ => String::new(),
        };
        // A user subclass of `CX::Warn` is a control exception too (it is
        // delivered to `CONTROL { when TheClass {...} }` as itself).
        // `class C is X::Control` inherits the role's pun (#20633), so the
        // role is found by a role check, not by name in the MRO.
        let does_x_control = cn == "X::Control"
            || self
                .types.class_mro(&cn)
                .iter()
                .any(|p| *p == crate::sym!("X::Control") || *p == crate::sym!("CX::Warn"))
            || (!cn.is_empty() && self.class_does_role(&cn, "X::Control"));
        let target = self.stamp_thrown_exception_dynamics(&target);
        // A hand-built `X::TypeCheck::Assignment` without a `symbol` has a
        // `message` that dies (rakudo); it is no message to stamp, and
        // `Str` falls back to `Something went wrong in (Assignment)` (#16047).
        let message_dies = cn == "X::TypeCheck::Assignment"
            && !self.has_user_method(&cn, "message")
            && self.exception_message_text(&target).is_none();
        let defer_message = message_dies || self.has_user_method(&cn, "message");
        let msg = if message_dies {
            "Something went wrong in (Assignment)".to_string()
        } else if defer_message {
            format!("Died with {cn}")
        } else {
            self.exception_message_or_died_with(&target)
        };
        // No construct is waiting for a control exception the program built: a
        // `CONTROL` block takes it, or nothing does (#23645).
        if hand_built {
            if self.control.control_handlers.is_empty() {
                return Err(no_control_handler());
            }
            let mut err = RuntimeError::new(msg);
            err.control = Some(crate::value::Control::Done);
            err.exception = Some(Box::new(target));
            return self.try_control_inline_signal(err);
        }
        let mut err = RuntimeError::new(msg);
        // A class doing `X::Control` throws as a control exception, so a
        // `CONTROL` block catches it instead of `CATCH`.
        if does_x_control {
            err.control = Some(crate::value::Control::Done);
        }
        // Throwing a `CX::Warn` re-raises it as a warning: the default handler
        // writes it to stderr and execution continues.
        if cn == "CX::Warn" {
            err.control = Some(crate::value::Control::Warn);
        }
        // `.rethrow` of a `take`'s or `emit`'s in a CONTROL block sends it on to
        // the next handler out; `offer_control_signal` has the value.
        if method == "rethrow" {
            match cn.as_str() {
                "CX::Take" => return Err(RuntimeError::take_signal(Value::NIL)),
                "CX::Emit" => return Err(RuntimeError::emit_signal(Value::NIL)),
                _ => {}
            }
        }
        // `.rethrow` of a loop's or a `when`'s own signal in a CONTROL block
        // sends it on to the construct it belongs to.
        if let Some(control) = payload_free_control(&cn) {
            err.control = Some(control);
            if let ValueView::Instance { attributes, .. } = target.view()
                && let Some(label) = attributes.as_map().get(crate::sym!("label"))
                && !label.is_nil()
            {
                err.label = Some(label.to_string_value());
            }
            return Err(err);
        }
        err.exception = Some(Box::new(if defer_message {
            target
        } else {
            crate::runtime::exception_message::stamp_thrown_exception_message(&target, &err.message)
        }));
        let warn_subclass = cn != "CX::Warn" && self.types.class_mro(&cn).iter().any(|p| *p == crate::sym!("CX::Warn"));
        if does_x_control
            && !warn_subclass
            && method == "throw"
            && self.control.control_handlers.is_empty()
            && self.types.registry().classes.contains_key(&cn)
        {
            return Err(no_control_handler());
        }
        // A control exception of a user-declared class runs the active CONTROL
        // handlers at the throw site, so a handler's `.resume` continues after
        // the `.throw` (the built-in `CX::*` signals unwind as before).
        if does_x_control
            && method == "throw"
            && !self.control.control_handlers.is_empty()
            && self.types.registry().classes.contains_key(&cn)
        {
            let outcome = self.try_control_inline_signal(err);
            // Every handler declined a thrown `CX::Warn` subclass: the default
            // handler prints it and the throw returns, as for any warning.
            return match outcome {
                Err(e) if warn_subclass && e.catch_inline_verdict().is_none() => {
                    let text = match e.exception.as_deref() {
                        Some(ex) => self.exception_message_or_died_with(ex),
                        None => e.message.to_string(),
                    };
                    self.default_warn_handler(&text);
                    Ok(Value::NIL)
                }
                other => other,
            };
        }
        if warn_subclass && method == "throw" {
            let text = match err.exception.as_deref() {
                Some(ex) => self.exception_message_or_died_with(ex),
                None => err.message.to_string(),
            };
            self.default_warn_handler(&text);
            return Ok(Value::NIL);
        }
        Err(err)
    }

    /// The default handler of a warning: write it to stderr (unless the
    /// region is quiet) and let the raise expression continue.
    // Cost: O(m), m = chars of the message.
    fn default_warn_handler(&mut self, message: &str) {
        if !self.io.warning_suppressed() {
            self.write_warn_to_stderr(message);
        }
    }

    /// `Failure.rethrow`, `die` and `fail`: Rakudo's `Failure` answers each
    /// through its `FALLBACK`, which throws the exception it carries,
    /// handled or not (`open(...) orelse .die`; DBDish's
    /// `with self!handle-errors { ... } else { .fail }`). `None` for a Failure
    /// with no exception.
    // Cost: O(m), m = chars of the message.
    pub(crate) fn failure_control(
        &mut self,
        target: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance { attributes, .. } = target.view() else {
            return None;
        };
        let exc = attributes.as_map().get(crate::sym!("exception")).cloned()?;
        let msg = self.exception_message_or_died_with(&exc);
        let mut err = RuntimeError::new(msg);
        err.exception = Some(Box::new(exc));
        Some(Err(err))
    }


    /// A built-in exception raised by a method call carries the frames of the
    /// call site, written into the exception itself (Rakudo's `throw` sets
    /// the invocant's backtrace, so `$e.throw; $e === $!`), as the `die`/`fail` opcodes give theirs (so
    /// `.backtrace.list` is not empty). One that already has a backtrace keeps
    /// it unless `restamp` (a plain `.throw`, which rakudo re-stamps).
    // Cost: O(s), s = routine-stack depth, when a backtrace is built.
    fn with_throw_site_backtrace(&mut self, target: &Value, method: &str, restamp: bool) -> Value {
        // By the MRO, not the spelling: a user `class E is Exception`, or an
        // `X::...` class declared inside a package (`Mod::X::Denied`), is an
        // exception too (#19244, Rakuish's `X::Rakuish::*`).
        if !self.types.value_is_exception_instance(target) {
            return target.clone();
        }
        let ValueView::Instance {
            class_name,
            attributes,
            id,
        } = target.view()
        else {
            return target.clone();
        };
        if !restamp && attributes.as_map().contains_key(crate::sym!("backtrace")) {
            return target.clone();
        }
        let mut attrs = attributes.as_map().clone();
        attrs.insert(
            "backtrace".to_string(),
            self.build_backtrace_value_with_leading(&[method]),
        );
        if let Some(line) = self.current_source_line() {
            attrs
                .entry("line".to_string())
                .or_insert_with(|| Value::int(line as i64));
        }
        if let Some(file) = self.current_source_file() {
            attrs
                .entry("file".to_string())
                .or_insert_with(|| Value::str_from(&file));
        }
        Value::write_back_sharing(&attributes, class_name, attrs, id)
    }
}

/// The payload of an `X::AdHoc` without a stored `message` when it is an
/// object or type object, whose `Str` the interpreter must call.
// Cost: O(1).
pub(super) fn adhoc_object_payload(target: &Value) -> Option<Value> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    let map = attributes.as_map();
    if map.get("message").is_some_and(|m| !m.is_nil()) {
        return None;
    }
    map.get("payload")
        .filter(|p| matches!(p.view(), ValueView::Instance { .. } | ValueView::Package(_)))
        .cloned()
}


impl crate::runtime::type_state::TypeState {
    /// `die $exception` throws it as `.throw` does, stamping it with this
    /// throw site's frames: forget the backtrace an earlier throw left, so the
    /// `die` site attaches its own (#20191). A `Failure` keeps its origin.
    // Cost: O(d), d = the class's MRO length.
    pub(crate) fn forget_earlier_throw_site(&mut self, value: &Value) {
        if !self.value_is_exception_instance(value) {
            return;
        }
        if let ValueView::Instance { class_name, attributes, .. } = value.view()
            && !crate::value::failure_class::is_failure_class(class_name)
            && attributes.contains_key("backtrace")
        {
            attributes.with_map_mut(|map| {
                map.remove("backtrace");
            });
        }
    }
}

#[cfg(test)]
mod tests {
    use super::CONTROL_OWNERS;
    use crate::builtins::method_table::exception_control::declares;
    use crate::symbol::Symbol;

    /// `declares` is the early exit of `exception_control_by_mro`: every name
    /// it accepts must be a row of a control owner, and the methods the pure
    /// exception rows or the ordinary dispatch answer must stay out of it.
    #[test]
    fn control_rows_name_exactly_the_control_methods() {
        for method in ["throw", "rethrow", "die", "fail", "resume", "Failure"] {
            assert!(declares(method), "`{method}` must be a control row");
            assert!(
                CONTROL_OWNERS.iter().any(|owner| {
                    crate::builtins::method_table::owner_declares_late(
                        Symbol::intern(owner),
                        Symbol::intern(method),
                    )
                }),
                "`{method}` must be a late row of a control owner"
            );
        }
        for method in [
            "new",
            "message",
            "gist",
            "Str",
            "payload",
            "backtrace",
            "handled",
            "raku",
            "WHAT",
        ] {
            assert!(!declares(method), "`{method}` must not be a control method");
        }
    }
}
