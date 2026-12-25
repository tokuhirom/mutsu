//! What `.WHY` answers for something without documentation: `Nil` with the
//! role `Mu::Suggestion` mixed in, whose `gist` says so and, for a core type,
//! where its documentation may be.
use super::*;
use super::did_you_mean::naive_word_wrap;
use crate::meta_ns::MetaNs;
use crate::value::ValueMap;

/// The name of the role, which has the type of the invocant as its parameter.
const SUGGESTION: &str = "Mu::Suggestion";
/// The attribute of the role that holds the text of its `gist`.
const TEXT: &str = "!text";
/// The width a message is wrapped at.
const COLUMNS: usize = 72;

impl Interpreter {
    /// `Mu.WHY`: the documentation of `target`, or the suggestion.
    // Cost: as `Interpreter::dispatch_why`, plus a call of `target`'s `name`.
    pub(crate) fn why_or_suggestion(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        // A value of an enum is documented by the enum.
        let documented = match target.view() {
            ValueView::Enum { enum_type, .. } => Value::package(enum_type),
            _ => target.clone(),
        };
        let why = self.dispatch_why(&documented)?;
        if !why.is_nil() || self.answers_plain_nil(target) {
            return Ok(why);
        }
        let type_name = self.dispatch_caret_name(&documented)?.to_string_value();
        let text = self.no_documentation_text(&documented, &type_name)?;
        let mut mixins = ValueMap::default();
        mixins.insert(
            MetaNs::Role.owned_key_for_str(&format!("{SUGGESTION}[{type_name}]")),
            Value::TRUE,
        );
        mixins.insert(MetaNs::Attr.owned_key_for_str(TEXT), Value::str(text));
        Ok(Value::mixin(Value::NIL, mixins))
    }

    /// A parameter and a metaobject have a `WHY` of their own, without the
    /// suggestion.
    // Cost: O(d), d = the ancestors of the class.
    fn answers_plain_nil(&mut self, target: &Value) -> bool {
        matches!(target.view(), ValueView::Instance { class_name, .. }
            if class_name == crate::sym!("Parameter")
                || Self::is_metamodel_how(&class_name)
                || self.is_metamodel_how_class(class_name.as_str()))
            || matches!(target.view(), ValueView::Package(name)
                if name.as_str().starts_with("Metamodel::"))
    }

    // Cost: O(n), n = the length of the text, plus a call of `name`.
    fn no_documentation_text(
        &mut self,
        target: &Value,
        type_name: &str,
    ) -> Result<String, RuntimeError> {
        let own_name = self.own_name(target, type_name)?;
        let subject = match own_name.as_deref() {
            Some("") => {
                let kind = crate::qualified::last_segment(Symbol::intern(type_name));
                format!("this nameless {}", kind.as_str().to_lowercase())
            }
            Some(name) => name.to_string(),
            None => type_name.to_string(),
        };
        let mut text = format!("Sorry, no documentation is attached to {subject}.");
        if !crate::qualified::is_qualified_str(&subject)
            && !subject.contains(['[', '+', ':'])
            && crate::ast::core_named_type::is_core_type_name(&subject)
        {
            let section = if own_name.is_some() { "routine" } else { "type" };
            text.push_str(&format!(
                " Perhaps it can be found at https://docs.raku.org/{section}/{subject}.html"
            ));
        }
        Ok(naive_word_wrap(&text, COLUMNS))
    }

    /// What the `name` of an object that has one says: a routine, a variable's
    /// array or hash, an attribute, or a user's object.
    // Cost: O(m), m = the methods of the type, plus the call.
    fn own_name(
        &mut self,
        target: &Value,
        type_name: &str,
    ) -> Result<Option<String>, RuntimeError> {
        let has_name = match target.view() {
            ValueView::Sub(_)
            | ValueView::WeakSub(_)
            | ValueView::Routine { .. }
            | ValueView::Regex(_)
            | ValueView::RegexWithAdverbs(_) => true,
            // A native array has no `name`.
            ValueView::Array(..) if type_name.starts_with("array") => false,
            ValueView::Array(..) | ValueView::Hash(..) | ValueView::Instance { .. } => {
                !self.collect_can_methods(target, "name").is_empty()
            }
            _ => false,
        };
        if !has_name {
            return Ok(None);
        }
        let name = self.call_method_with_values(target.clone(), "name", vec![])?;
        let name = name.to_string_value();
        // An array or hash that no variable holds.
        if name.is_empty() && matches!(target.view(), ValueView::Array(..) | ValueView::Hash(..)) {
            return Ok(Some("element".to_string()));
        }
        Ok(Some(name))
    }
}

/// The text of the `gist` of what [`Interpreter::why_or_suggestion`] answers
/// for something without documentation.
// Cost: O(1).
pub(crate) fn suggestion_text(mixins: &crate::value::MixinOverrides) -> Option<&Value> {
    mixins.get(MetaNs::Attr.str_key_for_str(TEXT))
}
