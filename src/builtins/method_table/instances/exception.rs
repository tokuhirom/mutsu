//! `Exception`'s, `X::AdHoc`'s, `CX::Warn`'s and `X::TypeCheck::Assignment`'s
//! rows (ADR-11276 §9.39).
//!
//! An exception is an instance of a built-in class named `Exception`, `X::...` or
//! `CX::...` whose state is attributes (`message`, `payload`, `backtrace`, and
//! the typed ones `format_exception_message` renders a message from). Every
//! handler reads those attributes, so they are pure rows. The classes are many
//! and open-ended (every `X::Foo` is one), so none has a shape: the rows are
//! reached through their owner, and [`answer`] is that lookup for the interpreter's entry,
//! which walks the instance's owner chain (`X::AdHoc` and `CX::Warn` answer
//! some names themselves, every other class answers as `Exception`).

#[path = "exception_type_check.rs"]
mod type_check;

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

macro_rules! row {
    ($owner:literal, $name:literal, $handler:path) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: 0,
            handler: Handler::Narrow($handler),
            flags: RowFlags::OWNER_ONLY,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    row!("Exception", "message", message),
    row!("Exception", "gist", gist),
    row!("Exception", "Str", str_row),
    // `method backtrace(Exception:D:)`: a type object is refused
    // ([`type_object_refusal`]).
    MethodRow {
        owner: "Exception",
        name: "backtrace",
        arity: 0,
        handler: Handler::Narrow(backtrace),
        flags: RowFlags::OWNER_ONLY.or(RowFlags::DEFINITE),
        named: &[],
    },
    row!("Exception", "vault-backtrace", vault_backtrace),
    row!("Exception", "is-compile-time", is_compile_time),
    row!("X::AdHoc", "message", message),
    row!("X::AdHoc", "payload", payload),
    row!("CX::Warn", "message", message),
    row!("X::TypeCheck::Assignment", "message", message),
    row!("X::TypeCheck", "explain", type_check::explain),
    row!("X::TypeCheck", "operation", type_check::operation),
    row!("X::TypeCheck", "gotn", type_check::gotn),
    row!("X::TypeCheck", "expectedn", type_check::expectedn),
    row!("X::TypeCheck", "priors", type_check::priors),
];

/// An `X::AdHoc` subclass inherits these methods, but their answer depends on
/// its own declarations and attributes. Keep the receiver-state path in rows
/// so both native and by-name dispatch use the same entry.
macro_rules! inherited_row {
    ($name:literal) => {
        MethodRow {
            owner: "X::AdHoc",
            name: $name,
            arity: 0,
            handler: Handler::Interp({
                fn handler(
                    interp: &mut Interpreter,
                    target: &Value,
                    args: &[Value],
                    _named: Named<'_>,
                ) -> Option<Result<Value, RuntimeError>> {
                    interp.inherited_adhoc_method(target, $name, args).map(Ok)
                }
                handler
            }),
            flags: RowFlags::OWNER_ONLY.or(RowFlags::PREEMPTS_PURE),
            named: &[],
        }
    };
}

static INHERITED_ROWS: &[MethodRow] = &[
    inherited_row!("payload"),
    inherited_row!("message"),
    inherited_row!("gist"),
    inherited_row!("Str"),
    inherited_row!("Stringy"),
];

/// Ask the inherited receiver-state row before a pure exception row answers.
// Cost: O(m + r), m = receiver MRO length, r = rows of this group, plus the message of an
// `X::TypeCheck` subclass.
pub(crate) fn inherited_answer(
    interp: &mut Interpreter,
    target: &Value,
    method: &str,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    if let Some(row) = ROWS
        .iter()
        .find(|row| row.owner == "X::TypeCheck" && row.name == method)
    {
        // A built-in class below `X::TypeCheck` is found by its name.
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        let class = class_name.as_str();
        if !interp.types.user_declared_classes.contains(class)
            || interp.has_user_method(class, method)
        {
            return None;
        }
        // The rows know the message of the built-in classes only.
        let base = interp
            .types
            .class_mro(class)
            .iter()
            .copied()
            .find(|class| type_check::is_type_check(class.as_str()))?;
        let as_base = Value::make_instance(base, attributes.as_map().clone());
        return match row.handler {
            Handler::Narrow(handler) => handler(&as_base, args),
            _ => None,
        };
    }
    let row = INHERITED_ROWS.iter().find(|row| row.name == method)?;
    let Handler::Interp(handler) = row.handler else {
        return None;
    };
    handler(interp, target, args, Named::NONE)
}

/// The answer of the row for `method` on an exception instance, or `None` when
/// `target` is not one or no row of its owner chain declares the method.
// Cost: O(r), r = rows of this group (a scan by owner and name).
pub(crate) fn answer(target: &Value, method: &str) -> Option<Result<Value, RuntimeError>> {
    if !target.instance_is_exception_by_name() {
        return None;
    }
    let ValueView::Instance { class_name, .. } = target.view() else {
        return None;
    };
    let class = class_name.resolve();
    let own = match class.as_str() {
        "X::AdHoc" => "X::AdHoc",
        "CX::Warn" => "CX::Warn",
        "X::TypeCheck::Assignment" => "X::TypeCheck::Assignment",
        _ => "",
    };
    let parent = if type_check::is_type_check(&class) {
        "X::TypeCheck"
    } else {
        ""
    };
    [own, parent, "Exception"]
        .into_iter()
        .filter(|owner| !owner.is_empty())
        .find_map(|owner| {
            ROWS.iter()
                .find(|row| row.owner == owner && row.name == method)
        })
        .and_then(|row| match row.handler {
            Handler::Narrow(f) => f(target, &[]),
            _ => None,
        })
}

/// Whether `Exception` itself has a pure row named `method`: the cheap probe a
/// caller makes before it walks the receiver's MRO for [`subclass_answer`].
// Cost: O(r), r = rows of this group.
pub(crate) fn exception_declares(method: &str) -> bool {
    ROWS.iter()
        .any(|row| row.owner == "Exception" && row.name == method)
}

/// The refusal the exception type object `type_name` gets for `method` when
/// `Exception`'s row for it has a `:D` invocant (`Exception.backtrace`); `None`
/// when no row declares the name or the row admits a type object. The caller
/// has checked that `type_name` is an exception type with no `method` of its
/// own.
// Cost: O(1) to find the row (a hash lookup), plus the message's.
pub(crate) fn type_object_refusal(type_name: &str, method: &str) -> Option<RuntimeError> {
    use crate::symbol::Symbol;
    let id = crate::builtins::method_table::owner_row(
        crate::sym!("Exception"),
        Symbol::intern(method),
        0,
    )?;
    crate::builtins::method_table::row(id).type_object_refusal(type_name)
}

/// The answer of `Exception`'s own row for `method` on an instance of a user
/// subclass (`class E is Exception`), which [`answer`] does not recognise by
/// name. The caller has checked the receiver's MRO and that the class declares
/// no `method` of its own; `None` when `Exception` has no pure row of the name.
// Cost: O(r), r = rows of this group (a scan by owner and name).
pub(crate) fn subclass_answer(target: &Value, method: &str) -> Option<Result<Value, RuntimeError>> {
    ROWS.iter()
        .find(|row| row.owner == "Exception" && row.name == method)
        .and_then(|row| match row.handler {
            Handler::Narrow(f) => f(target, &[]),
            _ => None,
        })
}

fn attr(target: &Value, name: &str) -> Option<Value> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    attributes.as_map().get(name).cloned()
}

/// Whether `target` is an `X::AdHoc` with no message of its own whose payload
/// is an object or type object: its text is the payload's `Str`, which may be
/// user code the pure rows cannot run (#19083).
// Cost: O(1).
fn adhoc_object_payload(target: &Value) -> bool {
    class_of(target) == "X::AdHoc"
        && message_attr(target).is_none()
        && attr(target, "payload")
            .is_some_and(|p| matches!(p.view(), ValueView::Instance { .. } | ValueView::Package(_)))
}

fn class_of(target: &Value) -> String {
    match target.view() {
        ValueView::Instance { class_name, .. } => class_name.resolve(),
        _ => String::new(),
    }
}

/// The message attribute when it holds one: a declared-but-undefined
/// `has $.message` is not a message (it would print the literal `(Any)`).
fn message_attr(target: &Value) -> Option<Value> {
    attr(target, "message").filter(|v| !v.is_nil() && !matches!(v.view(), ValueView::Package(_)))
}

/// The message built from the typed attributes of a built-in `X::` class.
pub(crate) fn formatted(target: &Value) -> Option<String> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    let class = class_of(target);
    let attrs = attributes.as_map();
    if class == "X::Method::NotFound" {
        return Some(crate::runtime::did_you_mean::not_found_text(&attrs));
    }
    crate::value::exception_message::format_exception_message(&class, &attrs)
}

/// `Exception.message` (and its `X::AdHoc`, `CX::Warn`, `X::TypeCheck::Assignment`
/// forms): the `message` attribute, an `X::AdHoc`'s `payload`, or the message
/// built from the typed attributes.
// Cost: O(m), m = chars of the message built.
fn message(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if let Some(msg) = attr(target, "message") {
        return Some(Ok(msg));
    }
    if class_of(target) == "X::AdHoc"
        && let Some(payload) = attr(target, "payload")
    {
        // rakudo's `X::AdHoc.message` is `$!payload.Str`: a list payload
        // renders as its space-joined elements, not its gist (#18984). An
        // object payload's `Str` may be user code: the interpreter answers it
        // (#19083).
        if adhoc_object_payload(target) {
            return None;
        }
        return Some(Ok(Value::str(payload.to_string_value())));
    }
    if class_of(target) == "CX::Warn" {
        return Some(Ok(Value::str(String::new())));
    }
    if let Some(text) = crate::value::exception_message::control_text(&class_of(target)) {
        return Some(Ok(Value::str(text)));
    }
    // A hand-built `X::TypeCheck::Assignment` without a `symbol` dies in
    // rakudo's `message` (it calls `.name` on the undefined symbol), #16047.
    if class_of(target) == "X::TypeCheck::Assignment" && formatted(target).is_none() {
        return Some(Err(crate::runtime::did_you_mean::method_not_found(
            "name", "Mu",
        )));
    }
    match formatted(target) {
        Some(text) => Some(Ok(Value::str(text))),
        // A class that is an `Exception` but never implemented `message` inherits
        // rakudo's stubbed `method message() { ... }`: it fails `X::StubCode`.
        // The built-in classes below keep answering the empty text.
        None if matches!(class_of(target).as_str(), "X::AdHoc" | "X::OS") => {
            Some(Ok(Value::str(String::new())))
        }
        None => Some(Ok(RuntimeError::stub_code_failure())),
    }
}

/// `X::AdHoc.payload`: what `die` was given (the message when there is no payload).
// Cost: O(1).
fn payload(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(Ok(attr(target, "payload")
        .or_else(|| attr(target, "message"))
        .unwrap_or_else(|| Value::str(String::new()))))
}

/// The text `Str` and `gist` share: the message, an `X::AdHoc`'s payload, or the
/// typed message; `unthrown`/`unexplained` are what a bare `Exception` and an
/// `X::AdHoc` without a payload say, and `fallback` what any other class without
/// a message says.
fn text(target: &Value, unthrown: &str, unexplained: &str) -> String {
    let class = class_of(target);
    if let Some(msg) = message_attr(target) {
        let msg = msg.to_string_value();
        if !msg.is_empty() {
            return msg;
        }
    }
    if class == "CX::Warn" {
        return match attr(target, "backtrace") {
            Some(_) => String::new(),
            None => "Unthrown CX::Warn with no message".to_string(),
        };
    }
    if let Some(text) = crate::value::exception_message::control_text(&class) {
        return text;
    }
    if class == "Exception" {
        return unthrown.to_string();
    }
    if class == "X::AdHoc" {
        if let Some(payload) = attr(target, "payload") {
            return crate::value::exception_message::adhoc_payload_text(&payload);
        }
        return unexplained.to_string();
    }
    formatted(target).unwrap_or_else(|| {
        let class = crate::value::user_facing_type_name(&class);
        match attr(target, "backtrace") {
            Some(_) => format!("Died with {class}"),
            None => format!("Unthrown {class} with no message"),
        }
    })
}

/// `Exception.gist`: the message, then the backtrace when there is one.
// Cost: O(m + b), m = chars of the message, b = chars of the backtrace.
fn gist(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if adhoc_object_payload(target) {
        return None;
    }
    let msg = text(
        target,
        if attr(target, "backtrace").is_some() {
            "Died with Exception"
        } else {
            "Unthrown Exception with no message"
        },
        "Unexplained error",
    );
    if let Some(report) = compile_time_gist(target, &msg, None) {
        return Some(Ok(Value::str(report)));
    }
    let trace = attr(target, "backtrace").filter(|v| !matches!(v.view(), ValueView::Package(_)));
    let backtrace = trace
        .as_ref()
        .map(|v| v.to_string_value())
        .unwrap_or_default();
    // A `next` has a backtrace without frames, which is still a line.
    let frameless_control = trace.is_some()
        && crate::value::exception_message::control_text(&class_of(target)).is_some();
    Some(Ok(Value::str(if backtrace.is_empty() {
        if frameless_control {
            format!("{msg}\n")
        } else {
            msg
        }
    } else {
        // `Backtrace.Str` ends each frame with a newline.
        format!("{msg}\n{}\n", backtrace.trim_end_matches('\n'))
    })))
}

/// `X::Comp.gist` of an exception raised at compile time (`.is-compile-time`):
/// the `===SORRY!===` heading, the message, `at FILE:LINE` and the excerpt
/// around `<HERE>` (#19994). An `X::Undeclared::Symbols` report names each
/// symbol's line itself, so its gist is the heading and the message alone.
/// `unit` is the file of an exception that names none.
// Cost: O(m + h), m = chars of the message, h = chars of the excerpt and
// the expectations.
fn compile_time_gist(target: &Value, message: &str, unit: Option<&str>) -> Option<String> {
    let set = |name: &str| {
        attr(target, name)
            .map(|v| v.deref_container())
            .filter(|v| !v.is_nil() && !matches!(v.view(), ValueView::Package(_)))
    };
    if !set("is-compile-time")?.truthy() {
        return None;
    }
    let file = set("filename")
        .map(|f| f.to_string_value())
        .or_else(|| unit.map(str::to_string));
    if class_of(target) == "X::Comp::Group"
        && let Some(report) = group_gist(target, file.as_deref())
    {
        return Some(report);
    }
    let mut out = match &file {
        Some(file) => format!("===SORRY!=== Error while compiling {file}\n"),
        None => "===SORRY!=== Error while compiling:\n".to_string(),
    };
    out.push_str(message);
    if class_of(target) == "X::Undeclared::Symbols" {
        return Some(out);
    }
    let line = set("line").map(|l| l.to_string_value()).unwrap_or_default();
    out.push_str(&format!("\nat {}:{line}", file.unwrap_or_default()));
    if let Some(pre) = set("pre") {
        let post = set("post").map(|p| p.to_string_value()).unwrap_or_default();
        out.push_str(&format!("\n------> {}<HERE>{post}", pre.to_string_value()));
    }
    let expected = set("highexpect")
        .map(|h| crate::value::to_list::value_to_list(&h))
        .unwrap_or_default();
    if !expected.is_empty() {
        out.push_str("\n    expecting any of:");
        for one in expected {
            out.push_str(&format!("\n        {}", one.to_string_value()));
        }
    }
    if let Some(details) = begin_time_details(
        target,
        set("filename").map(|f| f.to_string_value()).as_deref(),
    ) {
        out.push('\n');
        out.push_str(&details);
    }
    Some(out)
}

/// What an `X::Comp::BeginTime` adds to its own report: that of the exception
/// that left the phaser, with the routines it came through, or with its place
/// when it has one. `None` for another exception.
// Cost: O(m + b), m = chars of the messages, b = chars of the backtrace.
pub(crate) fn begin_time_details(target: &Value, unit: Option<&str>) -> Option<String> {
    if class_of(target) != "X::Comp::BeginTime" {
        return None;
    }
    // Its message is that of the exception after the line that names the phaser.
    let message = attr(target, "message")?.to_string_value();
    let (_, message) = message.split_once('\n')?;
    let raised = attr(target, "exception").map(crate::value::rat_parts::unwrap_mixin);
    let report = raised.and_then(|raised| {
        if class_of(&raised) == "X::Comp::BeginTime" {
            return None;
        }
        compile_time_gist(&raised, message, unit).or_else(|| {
            let trace = attr(&raised, "backtrace").filter(|trace| !trace.is_nil())?;
            Some(format!("{message}\n{}", trace.to_string_value()))
        })
    });
    let mut out = "Exception details:".to_string();
    for line in report.as_deref().unwrap_or(message).trim_end().lines() {
        out.push_str(&format!("\n  {line}"));
    }
    Some(out)
}

/// `X::Comp::Group.gist` of a group whose errors all have a position: a bare
/// heading, then each error with its own. `file` is the unit of an error that
/// names none.
// Cost: O(e + m), e = errors in the group, m = chars of their messages and
// excerpts.
fn group_gist(target: &Value, file: Option<&str>) -> Option<String> {
    let mut parts = crate::value::to_list::value_to_list(&attr(target, "sorrows")?);
    parts.push(attr(target, "panic")?);
    let worries = attr(target, "worries")
        .map(|worries| crate::value::to_list::value_to_list(&worries))
        .unwrap_or_default();
    let mut out = "===SORRY!===".to_string();
    for part in &parts {
        out.push_str(&positioned_part(part, file)?);
    }
    if !worries.is_empty() {
        out.push_str("\nOther potential difficulties:");
        for worry in &worries {
            for line in positioned_part(worry, file)?.lines().skip(1) {
                // The message of a worry keeps its own indentation.
                out.push_str("\n    ");
                out.push_str(line.strip_prefix("    ").unwrap_or(line));
            }
        }
    }
    Some(out)
}

/// One error or worry of a group, on lines of its own: its message, `at
/// FILE:LINE` and the excerpt. `None` when it has no position.
// Cost: O(m), m = chars of the message and the excerpt.
fn positioned_part(part: &Value, file: Option<&str>) -> Option<String> {
    let part = part.deref_container();
    let part = match part.view() {
        ValueView::Mixin(inner, _) => inner.as_ref().clone(),
        _ => part.clone(),
    };
    let text = |name: &str| attr(&part, name).map(|v| v.deref_container().to_string_value());
    let message = text("message")?;
    // It names the line of each symbol itself.
    if class_of(&part) == "X::Undeclared::Symbols" {
        return Some(format!("\n{message}"));
    }
    let mut out = format!(
        "\n{message}\nat {}:{}",
        text("filename").as_deref().or(file).unwrap_or_default(),
        text("line")?
    );
    if let Some(pre) = text("pre") {
        out.push_str(&format!(
            "\n------> {pre}<HERE>{}",
            text("post").unwrap_or_default()
        ));
    }
    Some(out)
}

/// Rakudo's `Exception.Str` placeholder for an exception with no usable
/// message: the class's last name part in parentheses.
// Cost: O(|class|), one interned lookup.
pub(crate) fn no_message_text(class: &str) -> String {
    let short = crate::qualified::unqualified_part(crate::symbol::Symbol::intern(class));
    format!("Something went wrong in ({})", short.as_str())
}

/// `Exception.Str`: the message.
// Cost: O(m), m = chars of the message.
fn str_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if adhoc_object_payload(target) {
        return None;
    }
    if class_of(target) == "CX::Warn" {
        return Some(Ok(
            attr(target, "message").unwrap_or(Value::str(String::new()))
        ));
    }
    let class = class_of(target);
    if let Some(text) = crate::value::exception_message::control_text(&class) {
        return Some(Ok(Value::str(text)));
    }
    // Rakudo's `Str` falls back to the class's last name part when `message`
    // has nothing (or dies): `Something went wrong in (Assignment)`.
    let fallback = no_message_text(&class);
    if !matches!(class.as_str(), "Exception" | "X::AdHoc" | "CX::Warn")
        && message_attr(target).is_none_or(|m| m.to_string_value().is_empty())
        && formatted(target).is_none()
    {
        return Some(Ok(Value::str(fallback)));
    }
    Some(Ok(Value::str(text(target, &fallback, "Unexplained error"))))
}

/// `Exception.backtrace`: the backtrace attribute, `Nil` for an unthrown one.
// Cost: O(1).
fn backtrace(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(Ok(attr(target, "backtrace")
        .filter(|trace| !matches!(trace.view(), ValueView::Package(_)))
        .unwrap_or(Value::NIL)))
}

/// `Exception.vault-backtrace`: the compiler keeps no second backtrace here, so
/// there is none to give, as for every exception Rakudo's own code made.
// Cost: O(1).
fn vault_backtrace(_target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(Ok(Value::NIL))
}

/// `Exception.is-compile-time`: False, unless the compiler raised it (the
/// attribute `X::Comp` carries).
// Cost: O(1).
fn is_compile_time(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(Ok(attr(target, "is-compile-time").unwrap_or(Value::FALSE)))
}
