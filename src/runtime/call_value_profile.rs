//! The arguments of a refused multi call as `X::Multi::NoMatch` spells them.
//!
//! Rakudo names their types (`f(Int:D)`), unless one of the candidates has a
//! `where`: then the types may well fit, and the message shows the values
//! (`f(5)`), each cut to a short text.

use super::*;

/// How many characters of a value the message shows whole.
const SHORT_TEXT: usize = 23;

/// Whether one of the rendered candidate signatures `sigs` has a condition,
/// so that the message shows values. Rakudo looks for the word, too.
// Cost: O(n), n = length of the signatures.
pub(crate) fn signatures_have_where(sigs: &[String]) -> bool {
    sigs.iter().any(|sig| sig.contains("where"))
}

/// `text`, or its first 20 characters and `...` when it is longer than
/// [`SHORT_TEXT`].
// Cost: O(1): it reads the first 24 characters.
fn shortened(text: String) -> String {
    match text.char_indices().nth(SHORT_TEXT) {
        Some(_) => text.chars().take(SHORT_TEXT - 3).chain("...".chars()).collect(),
        None => text,
    }
}

impl Interpreter {
    /// One value as the message shows it: its shortened `.gist`, or its type
    /// name when `.gist` dies. A `.gist` whose own call is refused does not
    /// render values again: that message would be built by asking for it.
    // Cost: O(g), g = the gist of `value`.
    pub(crate) fn call_value_text(&mut self, value: &Value) -> String {
        let value = value.deref_container();
        let gist = if std::mem::replace(&mut self.dispatch.rendering_call_values, true) {
            None
        } else {
            let gist = self.with_catch_marker(|this| this.render_gist_value(&value));
            self.dispatch.rendering_call_values = false;
            gist.ok()
        };
        gist.map_or_else(|| crate::value::what_type_name(&value), shortened)
    }

    /// The arguments of a call, positional ones first: `5, "a", :x(3), :!y`.
    // Cost: O(a * g), a = arguments, g = the gist of one.
    pub(crate) fn call_values_profile(&mut self, args: &[Value]) -> String {
        let mut positional = Vec::new();
        let mut named = Vec::new();
        for arg in args {
            let arg = match arg.view() {
                ValueView::VarRef { value, .. } => value.clone(),
                _ => arg.clone(),
            };
            match arg.view() {
                ValueView::Pair(key, value) if matches!(value.view(), ValueView::Bool(_)) => {
                    named.push(format!(":{}{key}", if value.truthy() { "" } else { "!" }));
                }
                ValueView::Pair(key, value) => {
                    named.push(format!(":{key}({})", self.call_value_text(value)));
                }
                _ => positional.push(self.call_value_text(&arg)),
            }
        }
        positional.append(&mut named);
        positional.join(", ")
    }

    /// The `X::Multi::NoMatch` of a method call when a candidate among `sigs`
    /// has a condition: the invocant and the arguments by value.
    // Cost: O(a * g + s), a = arguments, g = the gist of one, s = length of
    // the signatures.
    pub(crate) fn valued_method_no_match(
        &mut self,
        target: &Value,
        method_name: &str,
        args: &[Value],
        sigs: &[String],
    ) -> Option<RuntimeError> {
        if !signatures_have_where(sigs) {
            return None;
        }
        let invocant = self.call_value_text(target);
        let values = self.call_values_profile(args);
        let sigs: String = sigs.iter().map(|sig| format!("\n    {sig}")).collect();
        Some(super::methods_signature_errors::make_no_match_error_with_message(format!(
            "Cannot resolve caller {method_name}({invocant}: {values}); none of these signatures matches:{sigs}"
        )))
    }
}
