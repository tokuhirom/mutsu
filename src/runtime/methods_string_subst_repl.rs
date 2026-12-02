use super::*;

/// The match context a substitution's replacement blocks have replaced:
/// the first value of `$/` and of each capture name, held from the first
/// match's publish to [`Interpreter::finish_subst_context`] after the last.
#[derive(Default)]
pub(super) struct SubstContextScope {
    slash: Option<crate::env::SavedMatchVar>,
    saved: Vec<(Symbol, Option<Value>)>,
}

/// A `.subst` replacement: the value given (a block, a callable or a
/// string), whether it is called per match, its string form, and the case
/// adverbs applied to what it produces.
pub(super) struct SubstReplacement<'a> {
    pub value: &'a Option<Value>,
    pub is_closure: bool,
    pub text: &'a str,
    pub transforms: SubstCaseTransforms,
}

/// The `:samecase`/`:samemark`/`:samespace` substitution adverbs, applied to a
/// computed replacement against the matched text (shared with the `s///`
/// operator via `apply_subst_case_transforms`).
#[derive(Clone, Copy, Default)]
pub(super) struct SubstCaseTransforms {
    pub samecase: bool,
    pub samemark: bool,
    pub sigspace: bool,
    pub samespace: bool,
}

impl SubstCaseTransforms {
    fn any(&self) -> bool {
        // `:sigspace`/`:samespace` imply `:samemark` (see
        // `apply_subst_case_transforms`), so a bare `:s` still needs the transform.
        self.samecase || self.samemark || self.samespace || self.sigspace
    }

    pub(super) fn apply(&self, replacement: &str, matched: &str) -> String {
        if !self.any() {
            return replacement.to_string();
        }
        crate::vm::vm_string_regex_ops::apply_subst_case_transforms(
            replacement,
            matched,
            self.samecase,
            self.samemark,
            self.sigspace,
            self.samespace,
        )
    }
}

impl Interpreter {
    /// The leftmost, non-overlapping matches of `pattern` in `text` from char
    /// position `from`, the way `m:g` and the `.subst(:g)` fast path find them:
    /// one search per match over a single shared [`MatchTarget`], resuming after
    /// each match (one char further after an empty one). Stops after `limit`
    /// matches. With `anchor` (`:p(N)`) the first match must start exactly
    /// there; `None` means it does not.
    ///
    /// This replaced enumerating every possible end at every start and then
    /// keeping the longest per start, which was O(n^2) for `/a+/` even when
    /// only one match was wanted, and forced a frugal `.*?` to its greedy
    /// length (#9143).
    //
    // A static pattern is looked up once for the whole walk
    // (`regex_walk_pattern`, as `split` does): no user code runs between the
    // searches here (replacements are evaluated after the scan), so nothing can
    // change what the per-match lookup would return. A dynamic pattern keeps the
    // per-match lookup.
    // Cost: O(n + r + p) plus per-match engine work, n = chars of `text`,
    // r = matches, p = the pattern's length (one lookup).
    pub(super) fn subst_scan_matches(
        &mut self,
        pattern: &str,
        text: &str,
        from: usize,
        anchor: Option<usize>,
        limit: Option<usize>,
    ) -> Option<Vec<RegexCaptures>> {
        let target = crate::runtime::MatchTarget::new(text);
        let parsed = self.regex_walk_pattern(pattern);
        let mut out: Vec<RegexCaptures> = Vec::new();
        let mut pos = from;
        while limit.is_none_or(|l| out.len() < l) {
            let found = match &parsed {
                Some(parsed) => self
                    .regex_match_parsed_from_target(parsed, &target, pos)
                    .map(|mut caps| {
                        caps.set_target(Some(target.clone()));
                        caps
                    }),
                None => self.regex_match_with_captures_from_target(pattern, &target, pos),
            };
            let Some(caps) = found else {
                break;
            };
            if out.is_empty()
                && let Some(p) = anchor
                && caps.from != p
            {
                return None;
            }
            let next = if caps.to > caps.from {
                caps.to
            } else {
                caps.from + 1
            };
            pos = next.max(pos + 1);
            out.push(caps);
        }
        if out.is_empty() && anchor.is_some() {
            return None;
        }
        Some(out)
    }

    /// Evaluate a subst replacement — either a static string or a closure call.
    /// Evaluate a subst replacement — either a static string or a closure call —
    /// and apply the `:samecase`/`:samemark`/`:samespace` transforms (against
    /// `matched_text`) to the result, matching the `s///` operator.
    #[allow(clippy::too_many_arguments)]
    // Cost: string replacement O(|repl| + captures). Closure replacement: one
    // closure call plus an env clone; the `$/` Match reuses the MatchTarget the
    // caller attached to `captures` (every caller attaches one, so the
    // `target_or_new` O(n) fallback does not run per match).
    pub(super) fn eval_subst_replacement_cased(
        &mut self,
        replacement_val: &Option<Value>,
        is_closure: bool,
        replacement_str: &str,
        matched_text: &str,
        captures: Option<&RegexCaptures>,
        orig_text: Option<&str>,
        transforms: SubstCaseTransforms,
        scope: Option<&mut SubstContextScope>,
    ) -> Result<String, RuntimeError> {
        let cased = |s: String| -> String { transforms.apply(&s, matched_text) };
        if !is_closure {
            // The replacement of the METHOD forms is the string the caller built:
            // `'$0'` is a literal `$0`, as in Rakudo. (`s///` expands its own
            // captures in `vm_subst_repl`.)
            return Ok(cased(replacement_str.to_string()));
        }
        // A declared sub passed as `&name` is stored as a Sub carrying its
        // compiled routine, rather than as an anonymous closure body. Invoke
        // that callable through the ordinary binder so its parameters receive
        // the current Match. The same applies to Routine values such as a
        // builtin reference; the manual environment setup below is only for
        // anonymous replacement blocks.
        let is_declared_callable = match replacement_val.as_ref().map(Value::view) {
            Some(ValueView::Routine { .. }) => true,
            Some(ValueView::Sub(data)) => data.compiled_routine.is_some(),
            Some(ValueView::WeakSub(weak)) => weak
                .upgrade()
                .is_some_and(|data| data.compiled_routine.is_some()),
            _ => false,
        };
        if is_declared_callable {
            let Some(replacement) = replacement_val.as_ref() else {
                return Ok(cased(replacement_str.to_string()));
            };
            let match_value = if let Some(captures) = captures {
                Value::make_match_object_full(
                    captures.from as i64,
                    captures.to as i64,
                    &captures.positional,
                    &captures.named,
                    captures.target_or_new(orig_text.unwrap_or_default()),
                )
                .with_match_cursor_pos(captures.narrowed_pos())
            } else {
                Value::str(matched_text.to_string())
            };
            let result = self.call_sub_value(replacement.clone(), vec![match_value])?;
            return Ok(cased(result.to_string_value()));
        }
        let sub_data = match replacement_val.as_ref().map(Value::view) {
            Some(ValueView::Sub(data)) => data.clone(),
            Some(ValueView::WeakSub(weak)) => weak
                .upgrade()
                .ok_or_else(|| RuntimeError::new("subst closure has been garbage collected"))?,
            _ => return Ok(replacement_str.to_string()),
        };
        if sub_data.compiled_code.is_some() && !sub_data.is_decl_expr_thunk {
            let result = match scope {
                Some(scope) => self.call_compiled_subst_closure(
                    &sub_data,
                    matched_text,
                    captures,
                    orig_text,
                    scope,
                ),
                None => {
                    let mut scope = SubstContextScope::default();
                    let result = self.call_compiled_subst_closure(
                        &sub_data,
                        matched_text,
                        captures,
                        orig_text,
                        &mut scope,
                    );
                    self.finish_subst_context(scope);
                    result
                }
            }?;
            return Ok(cased(result.to_string_value()));
        }
        // TODO: compile to bytecode — a replacement Sub without `compiled_code`
        // (one synthesized at runtime) still runs its AST body, compiling it
        // once per match (ADR-0133 Decision 3's correctness fallback).
        let mut saved = self.env.clone();
        // The replacement block may mutate variables it closes over
        // (`s/.../{ $n++ }/`, `{ $m = $/[0] }`). Remember its captured lexical
        // names so those writes can be propagated back to the caller after the
        // block runs; the blanket env restore below would otherwise discard
        // them. The match-context names injected just below (`$/`, `$_`, `$0`..,
        // `<name>`) are NOT captured lexicals and must not leak back.
        let captured_keys: Vec<crate::symbol::Symbol> = sub_data.env.keys().copied().collect();
        // Set up closure environment. Only supply captured names the live env
        // doesn't already hold: for a `:g` substitution this routine runs once
        // per match, and re-seeding from the (fixed) capture snapshot would reset
        // a closed-over counter (`{ $n++ }`) on every match. The live env carries
        // the previous match's writeback forward.
        for (k, v) in &sub_data.env {
            if self.env.get_sym(*k).is_none() {
                self.env.insert_sym(*k, v.clone());
            }
        }
        let (topic, context) = Self::subst_match_context(matched_text, captures, orig_text);
        self.env.insert("$_".to_string(), topic.clone());
        self.env.insert_sym(crate::symbol::wk::topic(), topic);
        for (name, value) in context {
            self.env.insert_sym(name, value);
        }
        // A pointy replacement block (`-> $m { $m.uc }`) receives the match as its
        // argument, not just via the `$_` topic. Bind its first parameter to the
        // current topic (the match, set just above) so an explicit signature works.
        if let Some(first) = sub_data.params.first() {
            let pname = first.trim_start_matches(['$', '@', '%', '&']);
            if !pname.is_empty()
                && pname != "_"
                && let Some(topic) = self.env.get("_").cloned()
            {
                self.env.insert(pname.to_string(), topic);
            }
        }
        let result = self.eval_block_value(&sub_data.body)?;
        // Propagate the block's writes to its closed-over lexicals back to the
        // caller before restoring the outer env, skipping the injected
        // match-context names (`$/`, `$_`, positional `$0`.., `<name>`).
        for k in captured_keys {
            let name = k.resolve();
            let is_match_context = name == "/"
                || name == "_"
                || name == "$_"
                || (!name.is_empty() && name.bytes().all(|b| b.is_ascii_digit()))
                || name.starts_with('<');
            if is_match_context {
                continue;
            }
            if let Some(v) = self.env.get_sym(k) {
                saved.insert_sym(k, v.clone());
                // Precise (env_dirty-independent) writeback: record the captured
                // lexical so the `.subst` call site drains it into the caller's
                // local slot via `apply_pending_rw_writeback`, like a map/grep
                // callback. Without this the write reached env but the caller's
                // slot relied on the blanket reconcile (being retired — see
                // docs/captured-outer-cell-sharing.md).
                self.pending_rw_writeback_sources.push(name);
            }
        }
        self.env = saved;
        Ok(cased(result.to_string_value()))
    }

    /// Run a compiled replacement closure for one match, the way Rakudo's
    /// `Str.subst` does: `$/` (and the `$0`.. / `$<name>` entries mutsu reads
    /// it through) holds the match while the block runs, and the block is
    /// called with the match as its argument when it takes one
    /// (`$replacement.count ?? $replacement($/) !! $replacement()`).
    ///
    /// The closure's `compiled_code` is invoked like any other closure, so no
    /// AST is compiled per match (ADR-0133, #10120). Only the match-context
    /// names are saved and restored — the closure call itself handles the
    /// block's writes to the lexicals it closes over (`{ $n++ }`).
    // Cost: O(c) plus one closure call, c = capture names of the match.
    fn call_compiled_subst_closure(
        &mut self,
        sub_data: &crate::gc::Gc<crate::value::SubData>,
        matched_text: &str,
        captures: Option<&RegexCaptures>,
        orig_text: Option<&str>,
        scope: &mut SubstContextScope,
    ) -> Result<Value, RuntimeError> {
        let (topic, context) = Self::subst_match_context(matched_text, captures, orig_text);
        let topic_sym = crate::symbol::wk::topic();
        let saved_topic = self.env.get_sym(topic_sym).cloned();
        self.publish_subst_context(scope, context);
        let takes_arg = !sub_data.empty_sig
            && (sub_data.is_bare_block
                || !sub_data.params.is_empty()
                || !sub_data.param_defs.is_empty());
        let args = if takes_arg { vec![topic] } else { Vec::new() };
        let result = self.vm_call_on_value(Value::sub_value(sub_data.clone()), args, None);
        if let Some(topic) = saved_topic {
            self.env.insert_sym(topic_sym, topic);
        }
        result
    }

    /// The subject with every match in `selected` replaced, in order. A
    /// replacement block's match context is published per match and put back
    /// once, after the last (see [`Self::publish_subst_context`]).
    // Cost: O(n) plus one replacement per match, n = chars of the subject.
    pub(super) fn subst_replace_matches(
        &mut self,
        chars: &[char],
        selected: &[RegexCaptures],
        text: &str,
        replacement: SubstReplacement<'_>,
    ) -> Result<String, RuntimeError> {
        let SubstReplacement {
            value: replacement_val,
            is_closure,
            text: replacement_str,
            transforms,
        } = replacement;
        let mut result = String::new();
        let mut last_end = 0;
        let mut scope = SubstContextScope::default();
        for captures in selected {
            result.extend(&chars[last_end..captures.from]);
            let matched_text: String = chars[captures.from..captures.to].iter().collect();
            let repl = self.eval_subst_replacement_cased(
                replacement_val,
                is_closure,
                replacement_str,
                &matched_text,
                Some(captures),
                Some(text),
                transforms,
                Some(&mut scope),
            );
            let repl = match repl {
                Ok(repl) => repl,
                Err(e) => {
                    self.finish_subst_context(scope);
                    return Err(e);
                }
            };
            result.push_str(&repl);
            last_end = captures.to;
        }
        self.finish_subst_context(scope);
        result.extend(&chars[last_end..]);
        Ok(result)
    }

    /// Publish one match's context (`$/`, `$0`.., `$<name>`) for its
    /// replacement block. The first publish of a name saves what it held;
    /// [`Self::finish_subst_context`] puts every saved name back once, after
    /// the last match, instead of after every match of a `:g` substitution.
    /// A name an earlier match published and this one does not is put back
    /// here, so each block sees exactly what a per-match restore would show.
    // Cost: O(c * s), c = names in `context`, s = names saved so far (both
    // the pattern's capture count plus one).
    fn publish_subst_context(
        &mut self,
        scope: &mut SubstContextScope,
        context: Vec<(Symbol, Value)>,
    ) {
        let match_sym = crate::symbol::wk::match_var();
        for (name, old) in &scope.saved {
            if !context.iter().any(|(n, _)| n == name) {
                match old {
                    Some(v) => self.env.insert_sym(*name, v.clone()),
                    None => self.env.remove_sym(*name),
                };
            }
        }
        for (name, value) in context {
            if name == match_sym {
                // `$/` goes through the binding the block shares with its
                // scope (`env::routine_owned`).
                let saved = self.env.publish_match_var(value);
                scope.slash.get_or_insert(saved);
                continue;
            }
            if !scope.saved.iter().any(|(n, _)| *n == name) {
                scope.saved.push((name, self.env.get_sym(name).cloned()));
            }
            self.env.insert_sym(name, value);
        }
    }

    /// Put back everything [`Self::publish_subst_context`] replaced.
    // Cost: O(s), s = names saved.
    pub(super) fn finish_subst_context(&mut self, scope: SubstContextScope) {
        if let Some(saved) = scope.slash {
            self.env.restore_match_var(saved);
        }
        for (name, old) in scope.saved {
            match old {
                Some(v) => self.env.insert_sym(name, v),
                None => self.env.remove_sym(name),
            };
        }
    }

    /// The topic a replacement block sees for one match (the `$/` Match, or
    /// the matched text when there are no captures to build one from) and the
    /// match-context env entries to publish while it runs: `$/`, the
    /// positional `$0`.. and the named `$<name>` captures.
    // Cost: O(c), c = capture names of the match.
    fn subst_match_context(
        matched_text: &str,
        captures: Option<&RegexCaptures>,
        orig_text: Option<&str>,
    ) -> (Value, Vec<(Symbol, Value)>) {
        let match_sym = crate::symbol::wk::match_var();
        let Some(captures) = captures else {
            let match_val = Value::str(matched_text.to_string());
            return (match_val.clone(), vec![(match_sym, match_val)]);
        };
        let match_obj = Value::make_match_object_full(
            captures.from as i64,
            captures.to as i64,
            &captures.positional,
            &captures.named,
            captures.target_or_new(orig_text.unwrap_or_default()),
        )
        .with_match_cursor_pos(captures.narrowed_pos());
        let mut context = vec![(match_sym, match_obj.clone())];
        for i in 0..captures.positional.len() {
            // A quantified capture group (`( ... )+`) exposes the LIST of
            // per-iteration matches as `$N`; the flat slot only holds the
            // last iteration's text (t/uri-unescape shape:
            // `.subst(:g, /['%' (<.xdigit>**2)]+/, -> $/ { $0.flatmap... })`).
            let value = if let Some(qlist) = captures
                .positional
                .get(i)
                .and_then(|slot| slot.quantified.as_ref())
            {
                let t = captures.target_or_new(orig_text.unwrap_or_default());
                Value::array(
                    qlist
                        .iter()
                        .map(|(a, b, _)| t.span_value(*a, *b))
                        .collect(),
                )
            } else if let Some(slot) = captures.positional.get(i) {
                Value::str(captures.slot_text(slot))
            } else {
                Value::NIL
            };
            context.push((positional_capture_sym(i), value));
        }
        if captures.positional.is_empty() {
            context.push((positional_capture_sym(0), Value::NIL));
        }
        // Reading `.hash` off the lazy Match forces its whole attribute map
        // (~3.5k instructions per occurrence). With no named captures there
        // is nothing to publish, so a pattern without any skips the read.
        let named_v = if captures.named.is_empty() {
            None
        } else {
            match_obj.match_named()
        };
        if let Some(ValueView::Hash(named_hash)) = named_v.as_ref().map(Value::view) {
            for (k, v) in named_hash.iter() {
                context.push((Symbol::intern(&format!("<{}>", k)), v.clone()));
            }
        }
        (match_obj, context)
    }
}

/// The env key of the positional capture `$i` (`"0"`, `"1"`, ...), interned
/// once for the first few rather than formatted and interned per match.
// Cost: O(1) for i < 10; one format and intern otherwise.
fn positional_capture_sym(i: usize) -> Symbol {
    static FIRST: std::sync::LazyLock<[Symbol; 10]> =
        std::sync::LazyLock::new(|| std::array::from_fn(|i| Symbol::intern(&i.to_string())));
    FIRST
        .get(i)
        .copied()
        .unwrap_or_else(|| Symbol::intern(&i.to_string()))
}
