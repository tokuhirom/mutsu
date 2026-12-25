//! Deriving an exception instance's human-readable message.
//!
//! raku has exactly one answer to "what does this exception say": `$exc.message`.
//! `Exception.message` merely *defaults* to the stored `$!message` attribute, so
//! a class that overrides it — `method message { $!message //= "…" }`, the
//! common way to compute a message from other attributes — must win everywhere.
//!
//! mutsu used to read the `message` attribute directly in each of the four
//! places that render an exception (`.throw`, `.rethrow`, the native `.throw`
//! fast path and `throws-like`'s matcher). A class that declares `has $.message`
//! and fills it in from its own `method message` therefore reported the literal
//! text `(Any)`: the attribute exists but is undefined until the method runs,
//! and none of those paths ran it. This module is the single place that answers
//! the question for all of them.

use super::Interpreter;
use crate::value::{Value, ValueView};

impl Interpreter {
    /// Cost: O(m), m = the receiver class's MRO length.
    pub(crate) fn inherited_adhoc_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Value> {
        if !matches!(method, "payload" | "message" | "gist" | "Str" | "Stringy") || !args.is_empty()
        {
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
        let cn = class_name.as_str();
        if cn == "X::AdHoc"
            || self.has_user_method(cn, method)
            || (method != "payload" && self.has_user_method(cn, "message"))
            || !self.types.class_mro(cn).iter().any(|name| *name == crate::sym!("X::AdHoc"))
        {
            return None;
        }
        let attrs = attributes.as_map();
        // A compile-time `X::Comp::AdHoc` gists as `X::Comp` does (#19994):
        // `Exception`'s row renders it.
        if method == "gist"
            && attrs
                .get("is-compile-time")
                .is_some_and(|v| v.deref_container().truthy())
        {
            return None;
        }
        let payload = attrs.get("payload").or_else(|| attrs.get("message"));
        if method == "payload" {
            return Some(
                payload
                    .cloned()
                    .unwrap_or_else(|| Value::str(String::new())),
            );
        }
        let message = payload
            .map(crate::value::exception_message::adhoc_payload_text)
            .unwrap_or_else(|| "Unexplained error".to_string());
        if method == "gist"
            && let Some(backtrace) = attrs.get("backtrace")
            && !backtrace.to_string_value().is_empty()
        {
            // `Backtrace.Str` ends each frame with a newline.
            return Some(Value::str(format!(
                "{message}\n{}\n",
                backtrace.to_string_value().trim_end_matches('\n')
            )));
        }
        Some(Value::str(message))
    }

    /// Preserve the few dynamic switches used by standard exception message
    /// methods while an exception crosses an unwinding boundary.  Raku keeps
    /// those bindings visible to the exception's later `.message` call; mutsu
    /// otherwise restores the throwing frame before the method is rendered.
    pub(crate) fn stamp_thrown_exception_dynamics(&mut self, target: &Value) -> Value {
        let ValueView::Instance {
            class_name,
            attributes,
            id,
        } = target.view()
        else {
            return target.clone();
        };
        let mut attrs = attributes.as_map().clone();
        for name in ["*DEFAULT-CLEAR", "*DEFAULT-UP", "*DEFAULT-DOWN"] {
            if let Ok(value) = self.get_dynamic_var(name) {
                attrs.insert(
                    format!("__mutsu_thrown_dynamic_{}", name.trim_start_matches('*')),
                    value,
                );
            }
        }
        Value::write_back_sharing(&attributes, class_name, attrs, id)
    }


    fn call_message_with_thrown_dynamics(
        &mut self,
        target: &Value,
    ) -> Result<Value, crate::value::RuntimeError> {
        let mut saved = Vec::new();
        if let ValueView::Instance { attributes, .. } = target.view() {
            for name in ["*DEFAULT-CLEAR", "*DEFAULT-UP", "*DEFAULT-DOWN"] {
                let attr = format!("__mutsu_thrown_dynamic_{}", name.trim_start_matches('*'));
                if let Some(value) = attributes.as_map().get(&attr) {
                    saved.push((name.to_string(), self.env().get(name).cloned()));
                    self.env_mut().insert(name.to_string(), value.clone());
                }
            }
        }
        let result = self.call_method_with_values(target.clone(), "message", vec![]);
        for (name, previous) in saved {
            if let Some(value) = previous {
                self.env_mut().insert(name, value);
            } else {
                self.env_mut().remove(&name);
            }
        }
        result
    }

    /// The message of an exception instance, derived the way raku derives it: a
    /// user-defined `method message` wins over the stored attribute, which is
    /// only the default implementation.
    ///
    /// `None` when the exception carries no message at all (no user method, an
    /// absent or undefined `message` attribute, and no class-specific formatted
    /// message), so callers can fall back to raku's "Died with `<class>`"
    /// rendering instead of stringifying `Any`.
    pub(crate) fn exception_message_text(&mut self, target: &Value) -> Option<String> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        // A user-defined `message` can depend on a dynamic variable that was
        // active at `.throw` time.  The VM has already evaluated that message
        // to construct the RuntimeError; retain that value so rendering the
        // exception after unwinding does not re-evaluate it outside the
        // dynamic scope.
        if let Some(msg) = attributes.as_map().get(crate::sym!("__mutsu_thrown_message"))
            && !msg.is_nil()
        {
            return Some(msg.to_string_value());
        }
        let cn = class_name.resolve();
        // A user `method message` is the authority: it may compute the text from
        // the exception's other attributes and cache it into `$!message`.
        if self.has_user_method(&cn, "message")
            && let Ok(v) = self.call_message_with_thrown_dynamics(target)
            && !v.is_nil()
            && !matches!(v.view(), ValueView::Package(_))
        {
            return Some(v.to_string_value());
        }
        {
            let map = attributes.as_map();
            // A declared-but-undefined `has $.message` is not a message — that is
            // the state a computing `method message` starts from.
            if let Some(msg) = map.get("message")
                && !msg.is_nil()
                && !matches!(msg.view(), ValueView::Package(_))
            {
                let text = msg.to_string_value();
                if !text.is_empty() {
                    return Some(text);
                }
            }
        }
        // `X::AdHoc` carries `die`'s argument in `payload`, not `message`; its
        // message is `$!payload.Str`, a user `Str` included (#19083).
        let adhoc_payload = (cn == "X::AdHoc")
            .then(|| attributes.as_map().get(crate::sym!("payload")).cloned())
            .flatten();
        if let Some(payload) = adhoc_payload {
            // A type object has no text (`die Any`), unless its class gives it
            // one (`die F` where F has a `method Str`).
            let text = match payload.view() {
                ValueView::Package(class) if !self.has_user_method(class.as_str(), "Str") => {
                    String::new()
                }
                _ if payload.is_nil() => String::new(),
                _ => self.render_str_value(&payload),
            };
            return Some(text);
        }
        {
            let map = attributes.as_map();
            if cn != "X::AdHoc"
                && map.contains_key("payload")
                && let Some(text) = self.inherited_adhoc_method(target, "message", &[])
            {
                return Some(text.to_string_value());
            }
            // The row table's own builder first: it names the values of a
            // hand-built `X::TypeCheck::Assignment` (the thrown message is
            // stamped from here, #16047).
            if let Some(formatted) =
                crate::builtins::method_table::exception_formatted_message(target)
            {
                return Some(formatted);
            }
            if let Some(formatted) = self.types.inherited_builtin_exception_message(&cn, &map) {
                return Some(formatted);
            }
        }
        None
    }



    /// True when rendering `method` on this exception instance must go through
    /// the interpreter instead of the pure-value native fast path.
    ///
    /// The native path (`native_method_0arg` → `Value::to_string_value`) can only
    /// read the stored `message` attribute. That is the wrong answer twice over:
    /// a class that COMPUTES its message leaves the attribute undefined until its
    /// `method message` runs, and an exception with no message at all renders as
    /// the literal `(Any)`. Both need the class registry, which only the
    /// interpreter has.
    ///
    /// Kept cheap for the hot `.gist` path: the caller has already matched the
    /// method name, and an instance that is neither named like an exception nor
    /// carries a `message` attribute is rejected on two map/string checks, before
    /// any MRO or registry work.
    pub(crate) fn exception_render_needs_interpreter(&mut self, target: &Value, cn: &str) -> bool {
        let ValueView::Instance { attributes, .. } = target.view() else {
            return false;
        };
        if target.is_match_instance() {
            return false;
        }
        let stored = {
            let map = attributes.as_map();
            let looks_like_exception = cn == "Exception"
                || cn.starts_with("X::")
                || cn.starts_with("CX::")
                || cn.ends_with("Exception")
                || map.contains_key("message");
            if !looks_like_exception {
                return false;
            }
            map.get("message").cloned()
        };
        // A declared-but-UNDEFINED `message` attribute is the one thing the
        // native path reads as a message and must not: it renders `(Any)`. An
        // ABSENT one is fine there — it falls through to `X::AdHoc`'s payload,
        // the class-specific formatted message and the placeholder texts, all of
        // which are pure-value decisions.
        matches!(&stored, Some(v) if v.is_nil() || matches!(v.view(), ValueView::Package(_)))
            || self.has_user_method(cn, "message")
            // An object payload renders through its `Str` (#19083).
            || (cn == "X::AdHoc" && crate::runtime::exception_control::adhoc_object_payload(target).is_some())
    }

    /// [`Self::exception_message_text`] with raku's fallback for an exception
    /// that has nothing to say: `Exception.gist` renders `Died with <class>`
    /// rather than stringifying the undefined `message` attribute.
    pub(crate) fn exception_message_or_died_with(&mut self, target: &Value) -> String {
        if let Some(msg) = self.exception_message_text(target) {
            return msg;
        }
        match target.view() {
            ValueView::Instance { class_name, .. } => {
                format!("Died with {}", class_name.resolve())
            }
            _ => target.to_string_value(),
        }
    }
}

/// Cache the message computed at the throw site.  This is intentionally
/// separate from the public `message` attribute: user exception classes
/// may define a method with that name, and the cache is an interpreter
/// detail used only to avoid re-running it outside its dynamic scope.
///
/// Only the renderer reads it ([`crate::runtime::Interpreter::exception_message_text`]); it
/// never answers a Raku-level `.message` call, which is an ordinary
/// method call on the exception (ADR-21132 D2).
pub(crate) fn stamp_thrown_exception_message(target: &Value, message: &str) -> Value {
    let ValueView::Instance {
        class_name,
        attributes,
        id,
    } = target.view()
    else {
        return target.clone();
    };
    let mut attrs = attributes.as_map().clone();
    attrs.insert(
        "__mutsu_thrown_message".to_string(),
        Value::str(message.to_string()),
    );
    Value::write_back_sharing(&attributes, class_name, attrs, id)
}

impl crate::runtime::type_state::TypeState {
    /// The message the first built-in exception class in `cn`'s MRO builds
    /// from `attrs`: a user `class E is X::OutOfRange` inherits
    /// `X::OutOfRange.message` (#18730). `cn` itself comes first.
    // Cost: O(d), d = the class's MRO length, plus the message built.
    pub(crate) fn inherited_builtin_exception_message(
        &mut self,
        cn: &str,
        attrs: &crate::value::AttrMap,
    ) -> Option<String> {
        if let Some(text) = crate::value::exception_message::format_exception_message(cn, attrs) {
            return Some(text);
        }
        self.class_mro(cn).iter().skip(1).find_map(|parent| {
            crate::value::exception_message::format_exception_message(parent.as_str(), attrs)
        })
    }

    /// True when this value is an instance of a class the MRO identifies as an
    /// exception. The name-gated native arms (`methods_0arg`) only recognise
    /// `Exception`/`X::*`/`CX::*` spellings, so a user `class E is Exception`
    /// needs the class registry to be seen as one at all.
    pub(crate) fn value_is_exception_instance(&mut self, target: &Value) -> bool {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return false;
        };
        if target.is_match_instance() {
            return false;
        }
        let cn = class_name.resolve();
        target.instance_is_exception_by_name()
            || cn.ends_with("Exception")
            || self
                .class_mro(&cn)
                .iter()
                .any(|p| *p == crate::sym!("Exception") || *p == crate::sym!("Failure"))
    }
}
