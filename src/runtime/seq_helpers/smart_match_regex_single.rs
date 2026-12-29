//! The single-match `Str ~~ /regex/` arm of smartmatch, shared by the
//! generic dispatcher (`smart_match_inner`) and the VM's pure-regex-literal
//! lane (`vm_smartmatch_pure_regex.rs`, #19683).
use super::super::*;
use crate::symbol::Symbol;
use crate::value::ValueMap;
use crate::value::ValueView;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;

impl Interpreter {
    /// Match `right` (a plain `Regex`, or a `RegexWithAdverbs` without
    /// `:g`/`:ex`/`:ov`) once against `left`, binding `$/` and the capture
    /// variables. `set_topic` makes `$_` the subject for the duration of the
    /// match; a caller that already topicalized `left` passes `false`.
    // Cost: `Str ~~ /rx/`: O(1) setup for a `Str` topic already matched
    // recently (its MatchTarget is cached per payload), O(n) the first time,
    // n = chars of the topic; plus the search, plus O(c) for c captures.
    pub(crate) fn regex_single_match(&mut self, left: &Value, right: &Value, set_topic: bool) -> bool {
        let text_val = if matches!(left.view(), ValueView::Str(_)) {
            Value::str_arc(crate::runtime::MatchTarget::primed_subject(left))
        } else {
            Value::str(self.regex_match_text(left))
        };
        // `Value::str` always constructs a `Str`, so the fallback is
        // unreachable; spelling it as one rather than as an assertion
        // keeps this path off the panic surface (#8186).
        let text: &str = text_val.as_str().unwrap_or_default();
        // Set $_ to the match target so $( $_ ) works inside regex.
        // Symbol-keyed throughout: the by-name `Env` API re-interns its
        // literal on every call, and interning `_` three times per
        // match cost more than running the matcher did (#8269).
        let topic = crate::symbol::wk::topic();
        let saved_topic = if set_topic {
            let saved = self.env.get_sym(topic).cloned();
            // A regex that captured its defining scope's `$_` keeps it
            // (installed by `install_regex_closure_scope`).
            let subject_topic = right
                .regex_captured_topic()
                .map(|t| t.deref_container())
                .unwrap_or_else(|| text_val.clone());
            self.env.insert_sym(topic, subject_topic);
            Some(saved)
        } else {
            None
        };
        // The engine builds its target from this payload rather than
        // copying `text` (`MatchTarget::pin_subject`); the pin also
        // covers the `target_or_new` below.
        let _pin = match text_val.view() {
            ValueView::Str(subject) => Some(crate::runtime::MatchTarget::pin_subject(&subject)),
            _ => None,
        };
        let match_result = self.regex_match_with_captures_value(right, text);
        match saved_topic {
            Some(Some(v)) => {
                self.env.insert_sym(topic, v);
            }
            Some(None) => {
                self.env.remove_sym(topic);
            }
            None => {}
        }
        if let Some(captures) = match_result {
            self.file_single_match(captures, left, text);
            return true;
        }
        self.clear_match_state();
        false
    }

    /// Make `captures`, the one match of `left` (whose text is `text`), the
    /// current match: `$/`, `$0`.. and the named capture variables. Every
    /// smartmatch that answers one Match files it here (a plain one, `:c`,
    /// `:p`, `:nth(2)`), so they all show the same object.
    // Cost: O(c) for c captures, plus the actions `reduce_regex_captures_made` runs.
    pub(super) fn file_single_match(
        &mut self,
        mut captures: RegexCaptures,
        left: &Value,
        text: &str,
    ) {
        // Reset stale numeric/named capture vars from any previous match.
        self.reset_capture_env_vars();
        // Set positional captures as strings first (needed by code blocks).
        // An unbound slot (alternation padding, unmatched `(x)?`) has
        // no text: it stays Nil, and the Match upgrade below may never
        // visit it once trailing unbound slots are dropped.
        for (i, v) in captures.positional.iter().enumerate() {
            if v.nil {
                continue;
            }
            self.env.insert_sym(
                crate::symbol::wk::capture_index(i),
                Value::str(captures.slot_text(v)),
            );
        }
        // Clear any previous `made` value before executing code blocks
        // (Probed first: a removal writes the frame's overlay even when
        // there is nothing to remove.)
        if self.env.get_sym(crate::symbol::wk::made()).is_some() {
            self.env.remove_sym(crate::symbol::wk::made());
        }
        // Reduce-time inline actions: run each subrule's `{ make … }`
        // once (children first) and commit per-node `.made`.
        let starget = captures.target_or_new(text);
        self.reduce_regex_captures_made(&mut captures, Some(&starget));
        // Merge hash captures into named for Match object
        let mut named_with_hash = captures.named.clone();
        for hash_name in captures.hash_captures().keys() {
            // Don't overwrite existing named captures; an empty
            // placeholder slot makes the builder create the key.
            named_with_hash.slot_mut(Symbol::intern(hash_name));
        }
        let match_obj = Value::make_match_object_full_visible(
            captures.from as i64,
            captures.to as i64,
            &captures.positional,
            &named_with_hash,
            starget.clone(),
        )
        .with_match_cursor_pos(captures.narrowed_pos());
        // Apply hash captures: set named entries to Hash values
        if !captures.hash_captures().is_empty()
            && let ValueView::Instance { attributes, .. } = match_obj.view()
        {
            attributes.with_attr_mut("named", |named| {
                named.with_hash_mut(|named_hash| {
                    let named_hash = crate::gc::Gc::make_mut(named_hash);
                    for (hash_name, entries) in captures.hash_captures() {
                        let mut hash_map: ValueMap = ValueMap::default();
                        for (key, value) in entries {
                            let val = match value {
                                Some(v) => Value::str(v.clone()),
                                None => Value::NIL,
                            };
                            hash_map.insert(key.clone(), val);
                        }
                        named_hash.insert(
                            hash_name.clone(),
                            Value::hash_bare_values(hash_map),
                        );
                    }
                });
            });
        }
        // If the original value is not a Str, store the original value
        // as the `orig` attribute so .orig preserves the type; if
        // `make` was called in a code block, set the ast attribute.
        // (This was the one site that mutated a live Match's
        // attributes in place; the identity-keeping rebuild is
        // equivalent — the object is freshly built and unshared.)
        let mut updates: Vec<(&str, Value)> = Vec::new();
        if !left.is_str_value() {
            updates.push(("orig", left.clone()));
            if left.is_instance_value() {
                updates.push(("target", Value::str(text.to_string())));
            }
        }
        if let Some(made_val) = self.env.get_sym(crate::symbol::wk::made()).cloned() {
            updates.push(("ast", made_val));
        }
        let match_obj = if updates.is_empty() {
            match_obj
        } else {
            match_obj
                .match_with_attrs_keeping_id(updates)
                .unwrap_or(match_obj)
        };
        // Upgrade positional and named capture env vars to Match
        // objects without forcing the parent capture map. Hash
        // captures still use the materialized map because their
        // values are rewritten above from the capture payload.
        if captures.hash_captures().is_empty() {
            let visible_len =
                crate::runtime::PosSlot::visible_len(&captures.positional);
            for (i, slot) in captures.positional[..visible_len].iter().enumerate() {
                self.env.insert_sym(
                    crate::symbol::wk::capture_index(i),
                    // The same object `$/[i]` hands out.
                    match_obj
                        .lazy_match_positional_capture(i)
                        .unwrap_or_else(|| Value::pos_slot_value(slot, &starget)),
                );
            }
            for (k, slot) in &named_with_hash {
                if k.starts_with(crate::runtime::SILENT_ACTION_MARKER_PREFIX) {
                    continue;
                }
                self.env.insert(
                    format!("<{}>", k.resolve()),
                    Value::named_slot_value(slot, &starget),
                );
            }
        } else {
            let list_v = match_obj.match_list();
            if let Some(ValueView::Array(list, _)) = list_v.as_ref().map(Value::view) {
                for (i, v) in list.iter().enumerate() {
                    self.env
                        .insert_sym(crate::symbol::wk::capture_index(i), v.clone());
                }
            }
            let named_v = match_obj.match_named();
            if let Some(ValueView::Hash(named_hash)) = named_v.as_ref().map(Value::view)
            {
                for (k, v) in named_hash.iter() {
                    self.env.insert(format!("<{}>", k), v.clone());
                }
            }
        }
        self.env.assign_match_var(match_obj);
    }
}
