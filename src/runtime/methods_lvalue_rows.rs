//! The stores of the lvalue rows (`method_table::lvalue`, ADR-11276 §9.239):
//! what `$obj.method = $value` does for a built-in `rw` method. Each returns
//! `None` for a receiver it does not cover, so the assignment goes on down the
//! MRO and then down the rest of the lvalue path.

use super::*;
use crate::builtins::method_table::LvalueCall;

type Answer = Option<Result<Value, RuntimeError>>;

impl Interpreter {
    /// `Failure.handled = value`: set the handled state in the global registry.
    // Cost: O(1).
    pub(crate) fn lvalue_failure_handled(&mut self, call: &LvalueCall<'_>) -> Answer {
        let ValueView::Instance { class_name, id, .. } = call.target.view() else {
            return None;
        };
        if !call.args.is_empty() || !crate::value::failure_class::is_failure_class(class_name) {
            return None;
        }
        let handled = call.value.truthy();
        crate::value::set_failure_handled(id, handled);
        Some(Ok(Value::truth(handled)))
    }

    /// `IO::Handle.out-buffer = size`: the method's own setter form.
    // Cost: as `IO::Handle.out-buffer($size)`.
    pub(crate) fn lvalue_handle_out_buffer(&mut self, call: &LvalueCall<'_>) -> Answer {
        let ValueView::Instance { class_name, .. } = call.target.view() else {
            return None;
        };
        if class_name != crate::sym!("IO::Handle") || !call.args.is_empty() {
            return None;
        }
        Some(
            self.call_method_with_values(call.target.clone(), "out-buffer", vec![call.value.clone()])
                .map(|_| call.value.clone()),
        )
    }

    /// `nl-in = $sep` (or a list of separators) on an open `IO::Handle` or
    /// `IO::Socket::INET`: the handle's line separators; on a user subclass of
    /// `IO::Handle` with no OS handle, the instance attribute.
    // Cost: O(s), s = total length of the separators.
    pub(crate) fn lvalue_handle_nl_in(&mut self, call: &LvalueCall<'_>) -> Answer {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = call.target.view()
        else {
            return None;
        };
        if (class_name == crate::sym!("IO::Socket::INET")
            || class_name == crate::sym!("IO::Handle"))
            && let Some(ValueView::Int(handle_id)) =
                attributes.as_map().get("handle").map(Value::view)
        {
            let id = handle_id as usize;
            let new_seps = match call.value.view() {
                ValueView::Str(s) => vec![s.as_bytes().to_vec()],
                ValueView::Array(items, ..) => items
                    .iter()
                    .map(|v| v.to_string_value().into_bytes())
                    .collect(),
                _ => vec![call.value.to_string_value().into_bytes()],
            };
            self.io_handles()
                .with_mut(id, |state| state.line_separators = new_seps);
            return Some(Ok(call.value.clone()));
        }
        self.lvalue_user_handle_attr(call, "nl-in")
    }

    /// `nl-out = $str` on an open `IO::Handle`: the handle's line ending; on a
    /// user subclass with no OS handle, the instance attribute.
    // Cost: O(n), n = chars of the line ending.
    pub(crate) fn lvalue_handle_nl_out(&mut self, call: &LvalueCall<'_>) -> Answer {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = call.target.view()
        else {
            return None;
        };
        if class_name == crate::sym!("IO::Handle")
            && let Some(ValueView::Int(handle_id)) =
                attributes.as_map().get("handle").map(Value::view)
        {
            let id = handle_id as usize;
            let new_nl_out = call.value.to_string_value();
            self.io_handles()
                .with_mut(id, |state| state.nl_out = new_nl_out);
            return Some(Ok(call.value.clone()));
        }
        self.lvalue_user_handle_attr(call, "nl-out")
    }

    /// `encoding = $enc` on a user subclass of `IO::Handle` with no OS handle:
    /// the instance attribute the user I/O path reads.
    // Cost: O(1).
    pub(crate) fn lvalue_handle_encoding(&mut self, call: &LvalueCall<'_>) -> Answer {
        self.lvalue_user_handle_attr(call, "encoding")
    }

    /// `nl-in`/`nl-out`/`encoding` of a USER SUBCLASS of `IO::Handle` that
    /// overrides `READ`/`WRITE`/`EOF` and has no OS handle: store the value in
    /// the instance attribute through the shared cell, so the user I/O path
    /// (`.lines`/`.get`, the output path) sees it. See
    /// `try_user_io_handle_method`.
    // Cost: O(d) for the MRO check, d = MRO depth.
    fn lvalue_user_handle_attr(&mut self, call: &LvalueCall<'_>, method: &str) -> Answer {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = call.target.view()
        else {
            return None;
        };
        let cn = class_name.resolve();
        if attributes.as_map().get("handle").is_some()
            || cn == "IO::Handle"
            || !self
                .class_mro(&cn)
                .iter()
                .any(|c| *c == crate::sym!("IO::Handle"))
        {
            return None;
        }
        attributes.insert(method.to_string(), call.value.clone());
        Some(Ok(call.value.clone()))
    }

    /// `chomp = $bool` on an open `IO::Handle`: the handle's line chomping,
    /// mirrored into the instance attribute so `.open` inherits it. On a
    /// pure-Raku subclass (`class Text::IO::String is IO::Handle`) with no
    /// native handle, the inherited `$.chomp is rw` attribute itself, which the
    /// reader in `methods_call_dispatch` answers from (default True).
    // Cost: O(a) to rewrite the instance's attributes, a = attributes.
    pub(crate) fn lvalue_handle_chomp(&mut self, call: &LvalueCall<'_>) -> Answer {
        let ValueView::Instance {
            class_name,
            attributes,
            id: inst_id,
        } = call.target.view()
        else {
            return None;
        };
        if class_name == crate::sym!("IO::Handle")
            && let Some(ValueView::Int(handle_id)) =
                attributes.as_map().get("handle").map(Value::view)
        {
            let hid = handle_id as usize;
            let new_chomp = call.value.truthy();
            self.io_handles()
                .with_mut(hid, |state| state.line_chomp = new_chomp);
            let mut new_attrs = attributes.to_map();
            new_attrs.insert("chomp".to_string(), Value::truth(new_chomp));
            attributes.commit_attrs(new_attrs);
            if let Some(var_name) = call.target_var {
                self.env.insert_through(
                    var_name.to_string(),
                    Value::instance_sharing_cell(&attributes, class_name, inst_id),
                );
            }
            return Some(Ok(call.value.clone()));
        }
        let cn = class_name.resolve();
        if !call.args.is_empty()
            || class_name == crate::sym!("IO::Handle")
            || self.class_has_user_method(&cn, "chomp")
            || !self
                .class_mro(&cn)
                .iter()
                .any(|c| *c == crate::sym!("IO::Handle"))
        {
            return None;
        }
        let mut new_attrs = attributes.to_map();
        new_attrs.insert("chomp".to_string(), call.value.clone());
        attributes.commit_attrs(new_attrs);
        if let Some(var_name) = call.target_var {
            self.env.insert_through(
                var_name.to_string(),
                Value::instance_sharing_cell(&attributes, class_name, inst_id),
            );
        }
        Some(Ok(call.value.clone()))
    }
}
