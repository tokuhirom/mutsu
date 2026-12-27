//! The default `Exception.message` / `.gist` / `.Str` of an exception
//! instance, for the classes only the interpreter can recognise as exceptions
//! (a user `class E is Exception`): split out of the instance dispatch so a
//! user `method gist { callsame }` can defer to it (#21255).

use super::*;

impl Interpreter {
    /// The default rendering of `target` for `gist`/`Str`/`Stringy`/`message`
    /// when it is an exception instance, `None` otherwise (and for a method
    /// the default does not answer). With `defer_to_user`, a class declaring
    /// `method` itself is left to its own method; the deferral bridge passes
    /// `false`, being that method's `callsame`.
    ///
    /// An Exception instance stringifies (.Str/.gist/~) and reports via its
    /// `.message` (raku: Exception.Str and .gist both return .message). It is
    /// detected via the MRO so a user `class E is Exception` (whose name is
    /// not `X::*`/`*Exception`) is covered too.
    // Cost: O(m) for the class's MRO, m = its length, plus a user `message`.
    pub(crate) fn exception_default_render(
        &mut self,
        target: &Value,
        method: &str,
        defer_to_user: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(method, "gist" | "Str" | "Stringy" | "message") {
            return None;
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        let target = target.clone();
        let cn = class_name.resolve();
        let is_exception = !target.is_match_instance()
            && (target.instance_is_exception_by_name()
                || cn.ends_with("Exception")
                || self
                    .types.class_mro(&cn)
                    .iter()
                    .any(|p| *p == crate::sym!("Exception") || *p == crate::sym!("Failure")));
        if is_exception {
            // This arm is only the DEFAULT implementation of
            // `Exception.message`/`.gist`/`.Str`. A class that defines
            // the method itself must win, so fall through to the normal
            // user-method resolution further down instead of answering
            // from the stored attribute. (Until 2026-07-25 the guard read
            // `method != "message"`, which made a user `method message`
            // unreachable through this path: an exception that computes
            // its message reported the literal text `(Any)`.)
            // raku's `Exception.gist` is the message *plus the
            // backtrace*; `.Str`/`.message` are the bare message. The
            // native `X::*` arm in `methods_0arg` already appends it —
            // this is the same rule for the classes only the
            // interpreter can recognise as exceptions (a user
            // `class E is Exception`).
            let with_backtrace = |target: &Value, msg: String| -> Value {
                if method != "gist" {
                    return Value::str(msg);
                }
                match Self::exception_backtrace_text(target) {
                    // `Backtrace.Str` ends each frame with a newline.
                    Some(bt) => Value::str(format!("{msg}\n{}\n", bt.trim_end_matches('\n'))),
                    None => Value::str(msg),
                }
            };
            if defer_to_user && self.has_user_method(&cn, method) {
                // fall through to user-method dispatch
            } else if method != "message" && self.has_user_method(&cn, "message") {
                // For .Str/.gist, prefer a user-defined `message` method
                // (it may interpolate attributes).
                // A `message` that dies is no message (rakudo's `Str` and
                // `gist` swallow it, #16066): `Str` names the class's last
                // name part, `gist` the same as for no message at all.
                let msg =
                    match self.call_method_with_values(target.clone(), "message", vec![]) {
                        Ok(msg) => msg.to_string_value(),
                        Err(_) if method == "gist" => {
                            if attributes.as_map().contains_key(crate::sym!("backtrace")) {
                                format!("Died with {}", crate::value::user_facing_type_name(&cn))
                            } else {
                                format!(
                                    "Unthrown {} with no message",
                                    crate::value::user_facing_type_name(&cn)
                                )
                            }
                        }
                        Err(_) => crate::builtins::method_table::exception_no_message_text(&cn),
                    };
                return Some(Ok(with_backtrace(&target, msg)));
            } else if let Some(msg) = attributes.as_map().get(crate::sym!("message"))
                // A declared-but-undefined `has $.message` is not a
                // message; rendering it would print the literal `(Any)`.
                // `.message` itself falls through to the accessor (raku
                // returns the undefined value), `.gist`/`.Str` take the
                // no-message rendering below.
                && !msg.is_nil()
                && !matches!(msg.view(), ValueView::Package(_))
            {
                let msg = msg.to_string_value();
                return Some(Ok(with_backtrace(&target, msg)));
            } else if let Some(text) =
                self.types.inherited_builtin_exception_message(&cn, &attributes.as_map())
            {
                // A user subclass of a built-in `X::` class inherits
                // its `message` (#18730).
                return Some(Ok(with_backtrace(&target, text)));
            } else if method == "message" {
                // A class that reaches Exception through a role still
                // has Exception.message even when it has no stored
                // message attribute. rakudo stubs `Exception.message`
                // (`method message() { ... }`), so a class that never
                // implemented it answers the `X::StubCode` Failure, not
                // the empty text and not "No such method". The built-in
                // `X::AdHoc` (an empty payload is the empty text) and
                // `X::OS` keep answering as before.
                // TODO: `Exception.new.message` is a Failure in rakudo too;
                // the built-in rows answer an empty `Str` for it.
                if matches!(cn.as_str(), "X::AdHoc" | "X::OS" | "Exception") {
                    return Some(Ok(Value::str(String::new())));
                }
                return Some(Ok(RuntimeError::stub_code_failure()));
            } else if (cn == "X::AdHoc"
                // ... and a user subclass of it (`class X::P is X::AdHoc`).
                || self.types.class_mro(&cn).iter().any(|p| *p == crate::sym!("X::AdHoc")))
                // `X::AdHoc` (what `die "..."` builds) carries its text in
                // `payload`, not `message`.
                && let Some(payload) = attributes.as_map().get(crate::sym!("payload"))
                && let msg = crate::value::exception_message::adhoc_payload_text(payload)
                && !msg.is_empty()
            {
                return Some(Ok(with_backtrace(&target, msg)));
            } else if let Some(formatted) =
                crate::value::exception_message::format_exception_message(
                    &cn,
                    &(attributes).as_map(),
                )
            {
                return Some(Ok(with_backtrace(&target, formatted)));
            } else if method != "message" {
                // raku's `Exception.gist` for an exception with nothing
                // to say: it names the class instead of stringifying the
                // undefined `message` attribute. `.throw` stamps a
                // `backtrace` attribute, which is what distinguishes a
                // thrown exception from one that was merely constructed.
                // (`X::AdHoc`'s payload and the class-specific formatted
                // messages were already tried above.)
                let thrown = attributes.as_map().contains_key(crate::sym!("backtrace"));
                let shown = crate::value::user_facing_type_name(&cn);
                let msg = if method != "gist" {
                    crate::builtins::method_table::exception_no_message_text(&shown)
                } else if thrown {
                    format!("Died with {shown}")
                } else {
                    format!("Unthrown {shown} with no message")
                };
                return Some(Ok(with_backtrace(&target, msg)));
            }
        }
        None
    }
}
