//! Calling the action method a reduced grammar node dispatches to.
//!
//! The post-parse action walk makes one method call per reduced node that
//! the actions class answers — on a YAML document, one per matched space or
//! quote character as well as one per scalar, key and map. Every such call
//! used to go through `call_method_with_values`, the general by-value method
//! funnel, which runs dozens of name-keyed interceptors (`emit`, `ACCEPTS`,
//! `sum`, the IO::Handle and Pair-subclass accessors, ...) before it reaches
//! the user method. An action method is a user method on a user class whose
//! name is a rule name, so the funnel always ended in the same place: the
//! compiled-method resolution of `try_dispatch_compiled_method_direct`. On
//! `benchmarks/bench-yaml-parse-big.raku` that walk to the method cost
//! ~25,000 instructions per action call, more than most action bodies do.
//!
//! [`Interpreter::call_grammar_action_method`] resolves the method directly
//! and falls back to the funnel only when no compiled user method answers
//! (a native or role-mixin receiver, an on-demand compile failure), so the
//! answer a call gets does not change — only the probes in front of it go.

use super::*;

impl Interpreter {
    /// The action-method name the winning proto-regex variant dispatches to.
    ///
    /// The winning-variant marker records only the adverb's *value* (`num`),
    /// which two different declaration spellings share:
    ///
    /// | declaration | action method |
    /// | --- | --- |
    /// | `token pair:sym<num>` | `method pair:sym<num>` |
    /// | `token pair:num` (bare adverb) | `method pair:num` |
    ///
    /// So the name is recovered by asking the actions class which of the two it
    /// actually declares, preferring the `:sym<...>` spelling (by far the more
    /// common one, and the only one that binds a `<sym>` literal). With no
    /// actions class to ask, the `:sym<...>` spelling is assumed.
    pub(crate) fn variant_action_method_name(
        &mut self,
        actions_class: Option<&str>,
        rule_name: &str,
        sym_val: &str,
    ) -> String {
        let bracketed = if sym_val.contains('<') || sym_val.contains('>') {
            join_variant_name(rule_name, ":sym\u{ab}", sym_val, "\u{bb}")
        } else {
            join_variant_name(rule_name, ":sym<", sym_val, ">")
        };
        let Some(cn) = actions_class else {
            return bracketed;
        };
        if self.has_user_method(cn, &bracketed) {
            return bracketed;
        }
        let bare = join_variant_name(rule_name, ":", sym_val, "");
        if self.has_user_method(cn, &bare) {
            return bare;
        }
        // A shorthand proto candidate (`rule modifier:<null>`) has the same
        // runtime variant value as `rule modifier:sym<null>`, but its grammar
        // action method keeps the shorthand spelling. Try that spelling after
        // the established `:sym<>` and bare-adverb forms so existing action
        // dispatch remains preferred when both declarations are present.
        let shorthand = join_variant_name(rule_name, ":<", sym_val, ">");
        if self.has_user_method(cn, &shorthand) {
            return shorthand;
        }
        // `method t:sym«bar»` is `method t:sym<bar>`.
        let french = join_variant_name(rule_name, ":sym\u{ab}", sym_val, "\u{bb}");
        if self.has_user_method(cn, &french) {
            return french;
        }
        bracketed
    }

    /// Call the action method for one reduced node: the proto variant's
    /// `rule:sym<...>` method when the node carries one and the actions class
    /// answers it, else the plain `rule_name` method. Returns whether an
    /// action method was called at all, and its result; a node the actions
    /// class has no method for answers `(false, Ok(match_obj))`.
    ///
    /// A `X::Method::NotFound` for the variant method itself (an actions
    /// class answering the name through a mechanism the existence probe
    /// cannot see) falls back to the plain rule method, as before.
    // Cost: up to two `actions_answer_method_of` probes and one
    // generation-cached method resolution, plus the action call.
    pub(crate) fn call_grammar_action_method(
        &mut self,
        actions: &Value,
        rule_name: &str,
        sym_method_name: Option<&str>,
        match_obj: &Value,
    ) -> (bool, Result<Value, RuntimeError>) {
        let actions_class_name = match actions.view() {
            ValueView::Instance { class_name, .. } => Some(class_name),
            // A stateless `:actions(Actions)` grammar action is often passed
            // as the bare type object, not an instance.
            ValueView::Package(name) => Some(name),
            _ => None,
        };
        if let Some(sym_name) = sym_method_name
            && actions_class_name
                .is_none_or(|class| self.actions_answer_method_of(class, Symbol::intern(sym_name)))
        {
            let result = self.call_action_method(actions, sym_name, match_obj);
            return match result {
                Err(e) if e.is_method_not_found_for(sym_name) => {
                    // Fall back to the plain rule name.
                    if actions_class_name.is_none_or(|class| {
                        self.actions_answer_method_of(class, Symbol::intern(rule_name))
                    })
                    {
                        (true, self.call_action_method(actions, rule_name, match_obj))
                    } else {
                        (true, Ok(match_obj.clone()))
                    }
                }
                other => (true, other),
            };
        }
        if actions_class_name
            .is_none_or(|class| self.actions_answer_method_of(class, Symbol::intern(rule_name)))
        {
            return (true, self.call_action_method(actions, rule_name, match_obj));
        }
        (false, Ok(match_obj.clone()))
    }

    /// `actions.<method>(match_obj)`: the compiled user method when one
    /// resolves, else the general method funnel.
    // Cost: O(1) when the method resolves from the generation-keyed resolve
    // cache; the funnel fallback is the general call's own cost.
    pub(super) fn call_action_method(
        &mut self,
        actions: &Value,
        method: &str,
        match_obj: &Value,
    ) -> Result<Value, RuntimeError> {
        match self.try_dispatch_compiled_method_direct(
            actions,
            method,
            std::slice::from_ref(match_obj),
        ) {
            Some(result) => result,
            None => self.call_method_with_values(actions.clone(), method, vec![match_obj.clone()]),
        }
    }

    /// [`Self::call_action_method`] for a method the caller already resolved
    /// to its compiled user definition.
    // Cost: O(1) beyond the method's own call.
    pub(super) fn call_action_method_resolved(
        &mut self,
        actions: &Value,
        method: Symbol,
        owner: Symbol,
        def: &std::sync::Arc<crate::runtime::MethodDef>,
        match_obj: &Value,
    ) -> Result<Value, RuntimeError> {
        let Some(code) = def.compiled_code.clone() else {
            return self.call_action_method(actions, method.as_str(), match_obj);
        };
        let Some(class) = crate::runtime::methods_grammar_action_walk::actions_class_sym(actions) else {
            return self.call_action_method(actions, method.as_str(), match_obj);
        };
        if let Some(result) = self.try_action_method_plan(actions, (method, owner), def, match_obj) {
            return result;
        }
        self.dispatch_compiled_method(
            class,
            owner,
            method,
            def,
            &code,
            actions.clone(),
            vec![match_obj.clone()],
            None,
            false,
        )
    }
}

/// `rule_name` + `open` + `sym_val` + `close` in one exact-size allocation.
/// An action call asks for up to three such names; through `format!` each
/// cost ~1.2k instructions, most of it the formatting machinery.
// Cost: O(n), n = the joined length.
pub(crate) fn join_variant_name(rule_name: &str, open: &str, sym_val: &str, close: &str) -> String {
    let mut name = String::with_capacity(rule_name.len() + open.len() + sym_val.len() + close.len());
    name.push_str(rule_name);
    name.push_str(open);
    name.push_str(sym_val);
    name.push_str(close);
    name
}
