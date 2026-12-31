//! The text an object contributes to a pattern: `$obj`, `<$obj>` and the
//! elements of `@objs` are read through the `Str` (or `Stringy`) the object's
//! class declares (#24805).
//!
//! A pattern is parsed with a shared borrow of the interpreter, which cannot
//! run a user method. The parse therefore notes the object it met
//! ([`noted_object`]); [`Interpreter::with_object_texts`] asks the noted
//! objects for their text and runs the parse again, which then finds it.
//!
//! A `.map` or another source that nothing has read yet is noted in the same
//! way: its elements are read, and the parse then finds them in it (#25842).

use super::super::*;
use std::cell::{Cell, RefCell};

/// An object a parse met: the object, and whether an assertion (`<$obj>`)
/// reads it, which asks for `Stringy` where an interpolation asks for `Str`.
#[derive(Clone)]
struct Noted {
    object: Value,
    asserted: bool,
}

thread_local! {
    /// Whether [`WANTED`] holds anything.
    static ANY_WANTED: Cell<bool> = const { Cell::new(false) };
    /// The objects met since the last look whose text is not known.
    static WANTED: RefCell<Vec<Noted>> = const { RefCell::new(Vec::new()) };
    /// The texts of the objects asked for by the calls of
    /// `with_object_texts` that are running.
    static TEXTS: RefCell<Vec<(Noted, Value)>> = const { RefCell::new(Vec::new()) };
}

/// `value`, or the text of the object it is. An object whose text is not
/// known yet is noted and stays itself, and so is a list with unread elements.
// Cost: O(1) for no object, else O(t), t = the texts known; a junction asks
// for each of its values.
pub(super) fn noted_object(value: Value, asserted: bool) -> Value {
    let value = value.into_descalarized().into_deref();
    let is_object = match value.view() {
        ValueView::Junction { kind, values } => {
            let read: Vec<Value> = values
                .iter()
                .map(|v| noted_object(v.clone(), asserted))
                .collect();
            return Value::junction(kind, read);
        }
        // A regex or another routine with a role, or a wrapped one, is called.
        ValueView::Mixin(inner, _) => {
            !matches!(
                inner.view(),
                ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
            ) && !Interpreter::is_regex_like_value(inner)
                && !Interpreter::is_regex_like_value(&value)
        }
        _ => value.plain_instance_class().is_some(),
    };
    if !is_object && !value.awaits_reading() {
        return value;
    }
    let known = TEXTS.with(|texts| {
        texts
            .borrow()
            .iter()
            .find(|(noted, _)| noted.asserted == asserted && same_object(&noted.object, &value))
            .map(|(_, text)| text.clone())
    });
    if let Some(text) = known {
        return text;
    }
    ANY_WANTED.with(|any| any.set(true));
    WANTED.with(|wanted| {
        wanted.borrow_mut().push(Noted {
            object: value.clone(),
            asserted,
        });
    });
    value
}

/// Whether `a` and `b` are one object.
// Cost: O(1) for instances, else the comparison of the values.
fn same_object(a: &Value, b: &Value) -> bool {
    match (a.view(), b.view()) {
        (ValueView::Instance { id: a, .. }, ValueView::Instance { id: b, .. }) => a == b,
        (ValueView::Seq(a), ValueView::Seq(b)) => a.identity() == b.identity(),
        _ => a == b,
    }
}

impl Interpreter {
    /// What `read` answers once the objects it meets are known by their text.
    // Cost: `read`, and for each round that met new objects their `Str` and
    // `read` once more.
    pub(in crate::runtime) fn with_object_texts<R>(&mut self, read: impl Fn(&mut Self) -> R) -> R {
        // A match that has died already asks nothing more.
        if crate::runtime::regex_parse::PENDING_REGEX_ERROR.with(|e| e.borrow().is_some()) {
            return read(self);
        }
        let known = TEXTS.with(|texts| texts.borrow().len());
        let outer = WANTED.with(|wanted| std::mem::take(&mut *wanted.borrow_mut()));
        ANY_WANTED.with(|any| any.set(false));
        let mut result = read(self);
        while ANY_WANTED.with(|any| any.replace(false)) {
            let wanted = WANTED.with(|wanted| std::mem::take(&mut *wanted.borrow_mut()));
            // What went wrong while an object stood for its text is moot.
            crate::runtime::regex_parse::PENDING_REGEX_ERROR.with(|e| e.borrow_mut().take());
            for noted in wanted {
                let Some(text) = self.object_text(&noted) else {
                    TEXTS.with(|texts| texts.borrow_mut().truncate(known));
                    return result;
                };
                TEXTS.with(|texts| texts.borrow_mut().push((noted, text)));
            }
            result = read(self);
        }
        TEXTS.with(|texts| texts.borrow_mut().truncate(known));
        if !outer.is_empty() {
            WANTED.with(|wanted| *wanted.borrow_mut() = outer);
            ANY_WANTED.with(|any| any.set(true));
        }
        result
    }

    /// The text of `noted`; `None` with the error parked when its method dies.
    // Cost: two method probes, and the user's method.
    fn object_text(&mut self, noted: &Noted) -> Option<Value> {
        let object = &noted.object;
        if object.awaits_reading() {
            return match self.reify_nested_map_grep_for_read_element(object) {
                Ok(()) => Some(object.clone()),
                Err(e) => {
                    self.park_regex_code_error(e);
                    None
                }
            };
        }
        let own = match object.view() {
            ValueView::Mixin(..) => true,
            _ => object.plain_instance_class().is_some_and(|class| {
                self.has_user_method(class.as_str(), "Str")
                    || noted.asserted && self.has_user_method(class.as_str(), "Stringy")
            }),
        };
        if !own {
            return Some(Value::str(object.to_string_value()));
        }
        let method = if noted.asserted { "Stringy" } else { "Str" };
        let answer = self.run_regex_sub_eval_here(None, |me| {
            me.call_method_with_values(object.clone(), method, Vec::new())
        });
        match answer {
            Ok(text) => Some(Value::str(text.to_string_value())),
            Err(e) => {
                self.park_regex_code_error(e);
                None
            }
        }
    }
}
