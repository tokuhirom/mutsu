//! The `RAKU_EXCEPTIONS_HANDLER=JSON` rendering of an uncaught exception:
//! `{"<type name>":{"message":…,<public attribute>:<value>,…}}`.

use super::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

/// What mutsu keeps on an exception that is no attribute of its class: where
/// it was thrown.
const BOOKKEEPING: [&str; 2] = ["backtrace", "file"];

impl Interpreter {
    /// The uncaught `err` as a JSON document. `message` comes first and is
    /// `null` when the exception has none; the attributes follow by name.
    // Cost: O(n) besides the exception's `method message`, n = values reached
    // from its attributes.
    pub fn render_uncaught_json(&mut self, err: &RuntimeError) -> String {
        let Some(exception) = err.exception.as_deref() else {
            let message = json_string(&err.message);
            return format!("{{\"X::AdHoc\":{{\"message\":{message}}}}}");
        };
        let mut inner = exception;
        while let ValueView::Mixin(value, _) = inner.view() {
            inner = value;
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = inner.view()
        else {
            let message = json_string(&exception.to_string_value());
            return format!("{{\"X::AdHoc\":{{\"message\":{message}}}}}");
        };
        let compile_time = err.code().is_some() || self.type_matches_value("X::Comp", exception);
        let declared = self.types.collect_class_attributes(class_name.as_str());
        let mut fields: Vec<(String, String)> = Vec::new();
        for (name, value) in attributes.as_map().iter() {
            let name = name.resolve();
            let shown = match declared.iter().find(|attr| attr.name == name) {
                // A built-in class has no private attribute here.
                Some(attr) => attr.is_public || attr.declaring_package.is_none(),
                None => {
                    !name.starts_with("__mutsu")
                        && !BOOKKEEPING.contains(&name.as_str())
                        && (name != "line" || compile_time)
                }
            };
            if shown && name != "message" {
                fields.push((name, json_value(value)));
            }
        }
        fields.sort();
        // `Died with X` is what rakudo's `.gist` says for an exception that has
        // no `method message`; there is no message then.
        let has_none = format!("Died with {class_name}");
        let mut message = self.exception_message_text(exception);
        if message.is_none() {
            message = self.exception_message_text(inner);
        }
        let message = message
            .filter(|text| {
                *text != has_none || self.has_user_method(class_name.as_str(), "message")
            })
            .map_or_else(|| "null".to_string(), |text| json_string(&text));
        let mut document = format!(
            "{{{}:{{\"message\":{message}",
            json_string(&crate::value::types::what_type_name(exception))
        );
        for (name, value) in fields {
            document.push_str(&format!(",{}:{value}", json_string(&name)));
        }
        document.push_str("}}");
        document
    }
}

/// Encode a Rust string as a JSON string literal (with surrounding quotes).
// Cost: O(n), n = length of the text.
fn json_string(s: &str) -> String {
    let mut out = String::with_capacity(s.len() + 2);
    out.push('"');
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if (c as u32) < 0x20 => out.push_str(&format!("\\u{:04x}", c as u32)),
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

/// Encode a runtime Value as a JSON value for the exception handler.
// Cost: O(n), n = values reached from `v`.
fn json_value(v: &Value) -> String {
    match v.view() {
        ValueView::Nil => "null".to_string(),
        ValueView::Bool(b) => b.to_string(),
        ValueView::Int(n) => n.to_string(),
        ValueView::Num(f) => {
            if f.is_finite() {
                f.to_string()
            } else {
                "null".to_string()
            }
        }
        ValueView::Str(s) => json_string(&s),
        ValueView::Array(items, _) => {
            let elems: Vec<String> = items.iter().map(json_value).collect();
            format!("[{}]", elems.join(","))
        }
        ValueView::Hash(map) => {
            let mut keys: Vec<&String> = map.keys().collect();
            keys.sort();
            let pairs: Vec<String> = keys
                .iter()
                .map(|k| format!("{}:{}", json_string(k), json_value(&map[*k])))
                .collect();
            format!("{{{}}}", pairs.join(","))
        }
        ValueView::Rat(..) if v.to_f64().is_finite() => v.to_string_value(),
        ValueView::Package(..) => "null".to_string(),
        _ => json_string(&v.to_string_value()),
    }
}
