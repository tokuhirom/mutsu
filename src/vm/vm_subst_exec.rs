use super::vm_subst_apply::DynamicRepl;
use super::vm_subst_repl::{SubstMatchCaps, SubstReplPlan};
use super::*;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;
use crate::value::ValueMap;

/// Everything a substitution op needs from the bytecode operands, resolved once.
pub(super) struct SubstOp {
    pub(super) pattern: String,
    pub(super) plan: SubstReplPlan,
    /// The `:nth` argument's value, resolved against the match count.
    pub(super) nth: Option<Value>,
    /// The `:x` argument's value.
    pub(super) x: Option<Value>,
    /// The char position the scan starts at (`:c` / `:pos`, #18892); 0 when
    /// neither is written.
    pub(super) start: usize,
    /// `:pos`: the first match must start exactly at `start`.
    pub(super) anchored: bool,
    pub(super) samecase: bool,
    pub(super) sigspace: bool,
    pub(super) samemark: bool,
    pub(super) samespace: bool,
    pub(super) global: bool,
    /// What the `my regex`es the pattern calls close over (`regex_held_rules`).
    held_scope: Vec<(String, Value)>,
}

/// The result of running a substitution over the topic.
pub(super) struct SubstOutcome {
    /// The substituted text — the untouched subject when nothing matched.
    pub(super) text: String,
    /// What `$/` becomes: a Match, a List of Matches, `Nil`, or an empty List.
    pub(super) slash: Value,
    /// True when at least one match was replaced.
    pub(super) matched: bool,
    /// True when this substitution's `$/` is a List (`:g`, `:x`, multi-`:nth`).
    pub(super) is_list: bool,
}

impl Interpreter {
    #[allow(clippy::too_many_arguments)]
    fn subst_op(
        &mut self,
        code: &CompiledCode,
        pattern_idx: u32,
        replacement_idx: u32,
        samecase: bool,
        sigspace: bool,
        samemark: bool,
        samespace: bool,
        global: bool,
        nth: bool,
        x: bool,
        start: u8,
        replacement_thunk: bool,
        captures: Option<&[(Symbol, u32)]>,
    ) -> Result<SubstOp, RuntimeError> {
        let mut pattern = crate::vm::vm_value_helpers::const_str(code, pattern_idx).to_string();
        let mut held = crate::runtime::regex::regex_held_rules::HeldRules::new();
        let mut held_scope = Vec::new();
        for (amp, slot) in captures.into_iter().flatten() {
            if *slot == crate::opcode::LEXSUB_BINDING
                && let Some(rule) = self.regex_lexsub_binding(code, *amp)
            {
                let name = amp.with_str(|n| Symbol::intern(n.trim_start_matches('&')));
                Self::hold_rule_binding(name, &rule, &mut held, &mut held_scope);
                held_scope.push((amp.resolve().to_string(), rule));
            }
        }
        if let Some(bound) =
            crate::runtime::regex::regex_held_rules::bind_held_rules(&pattern, &held)
        {
            pattern = bound;
        }
        // The stack holds `[Code?, Nth?, X?, Start?]`: pop in reverse.
        let start_value = (start != 0).then(|| self.stack.pop().unwrap_or(Value::NIL));
        let x = x.then(|| self.stack.pop().unwrap_or(Value::NIL));
        let nth = nth.then(|| self.stack.pop().unwrap_or(Value::NIL));
        // The replacement is an assignment-form thunk, compiled to the closure
        // the op pops, or a `qq` quote (see `vm_subst_repl`): parse that once
        // and cache the plan.
        let plan = if replacement_thunk {
            SubstReplPlan::Thunk(self.stack.pop().unwrap_or(Value::NIL))
        } else {
            self.caches
                .subst_replacement_plan(crate::vm::vm_value_helpers::const_str(
                    code,
                    replacement_idx,
                ))?
        };
        let start_pos = match &start_value {
            Some(v) => subst_start_position(v)?,
            None => 0,
        };
        Ok(SubstOp {
            pattern,
            plan,
            nth,
            x,
            start: start_pos,
            anchored: start == 2,
            samecase,
            sigspace,
            samemark,
            samespace,
            global,
            held_scope,
        })
    }

    /// Every match of `op`'s pattern in `text`, with its captures. Only the
    /// first match is searched for when the op can never use more than one
    /// (no `:g`, no `:nth`, no `:x`), so a plain `s///` still stops early.
    // Cost: O(n + r) plus per-match engine work, n = chars of the subject,
    // r = matches (one shared MatchTarget).
    fn subst_collect_matches(
        &mut self,
        op: &SubstOp,
        target: &crate::runtime::MatchTarget,
    ) -> Vec<(usize, usize, SubstMatchCaps)> {
        let first_only = op.nth.is_none() && op.x.is_none() && !op.global;
        let mut out = Vec::new();
        let first_at = crate::builtins::grapheme_index::char_position(target.text(), op.start);
        let mut pos = first_at;
        // One target for the whole scan — see the note in `native_subst_regex`:
        // rebuilding it per match is what made `s:g///` quadratic (#8247).
        // Likewise one parse, while it stays valid (`ScanParseMemo`).
        let mut memo = crate::runtime::regex::regex_scan_parse_memo::ScanParseMemo::default();
        while let Some((start, end, positional, named, spans)) = loan_env!(
            self,
            regex_find_first_from_with_all_captures_in(&op.pattern, &mut memo, target, pos)
        ) {
            // `:pos` anchors only the first match: nothing at the position is
            // no match at all.
            if op.anchored && out.is_empty() && spans.cursor_from() != first_at {
                break;
            }
            pos = spans.resume_pos();
            out.push((
                start,
                end,
                SubstMatchCaps {
                    positional,
                    named,
                    spans: Some(spans),
                },
            ));
            if first_only {
                break;
            }
        }
        out
    }

    /// The text `s///` and `tr///` work on: the topic's `.Str`, so a class's own
    /// method answers, and an undefined topic is the empty string with a warning.
    // Cost: O(n), n = length of the text; plus a `Str` call for an object.
    pub(super) fn subst_subject(&mut self, topic: &Value) -> Result<String, RuntimeError> {
        let topic = topic.deref_container();
        match topic.as_str() {
            Some(text) => Ok(text.to_string()),
            None => self.render_str_value_checked(&topic),
        }
    }

    /// `tr///` is the topic's `.trans`, a method of `Cool`: an object of another
    /// class has none.
    // Cost: O(1) for a built-in value, else a parent-chain walk.
    pub(super) fn refuse_untranslatable(&mut self, topic: &Value) -> Result<(), RuntimeError> {
        let topic = topic.deref_container();
        let class_name = match topic.view() {
            ValueView::Instance { class_name, .. } => class_name,
            // Another type object fails at the store, or warns.
            ValueView::Package(name) if name == crate::sym!("Any") => name,
            _ => return Ok(()),
        };
        if self.type_matches_value("Cool", &topic)
            || self.has_user_method(class_name.as_str(), "trans")
        {
            return Ok(());
        }
        Err(crate::runtime::did_you_mean::method_not_found(
            "trans",
            class_name.as_str(),
        ))
    }

    /// Run a substitution against the topic and report what it produced. Shared
    /// by `s///` (which then writes the topic) and `S///` (which does not).
    // Cost: O(n + r) plus per-match engine and replacement work, n = chars of
    // the subject, r = matches: one MatchTarget shared by the scan and every
    // `$/` Match, one forward pass pairs selected matches with their captures,
    // and the output is built with one forward char->byte cursor.
    fn run_subst(&mut self, op: &SubstOp) -> Result<SubstOutcome, RuntimeError> {
        let topic = self.env().get("_").cloned().unwrap_or_else(unset_topic);
        let text = self.subst_subject(&topic)?;
        self.reset_capture_env_vars();

        let target = crate::runtime::MatchTarget::new(&text);
        let all = self.subst_collect_matches(op, &target);
        // A `:my` of the pattern belongs to the scope the substitution is
        // written in, as one of a match does.
        if let Some(spans) = all.last().and_then(|(_, _, caps)| caps.spans.as_ref()) {
            self.persist_embedded_my_decls(spans, &std::collections::HashSet::new());
        }
        let take_all = op.global && op.nth.is_none() && op.x.is_none();
        let (selected, caps, single_nth): (Vec<(usize, usize)>, Vec<SubstMatchCaps>, bool) =
            if take_all {
                let (selected, caps) = all.into_iter().map(|(s, e, c)| ((s, e), c)).unzip();
                (selected, caps, false)
            } else {
                let all_ranges: Vec<(usize, usize)> =
                    all.iter().map(|(s, e, _)| (*s, *e)).collect();
                let (selected, single_nth) =
                    self.select_substitution_ranges(&all_ranges, op.nth.as_ref(), op.x.as_ref())?;
                // `select_substitution_ranges` keeps matches in scan order
                // (`:nth` is validated ascending, `:x` takes a prefix), so one
                // forward pointer over `all` pairs every selected range with
                // its captures.
                let mut j = 0usize;
                let mut caps = Vec::with_capacity(selected.len());
                for r in &selected {
                    while j < all.len() && (all[j].0, all[j].1) != *r {
                        j += 1;
                    }
                    if let Some((_, _, c)) = all.get(j) {
                        caps.push(c.clone());
                        j += 1;
                    }
                }
                (selected, caps, single_nth)
            };

        // With :g, :x, or a multi-value :nth the result (and `$/`) is a List of
        // Match objects; a bare substitution yields a single Match. A *single*
        // :nth(N) forces a single Match even when combined with :g.
        let is_list = !single_nth && (op.global || op.x.is_some() || op.nth.is_some());

        if selected.is_empty() {
            return Ok(SubstOutcome {
                text,
                slash: if is_list {
                    Value::array(Vec::new()).item()
                } else {
                    Value::NIL
                },
                matched: false,
                is_list,
            });
        }

        let out = match &op.plan {
            SubstReplPlan::Static(repl) => crate::vm::vm_subst_apply::apply_substitutions(
                &text,
                &selected,
                repl,
                op.samecase,
                op.sigspace,
                op.samemark,
                op.samespace,
            ),
            SubstReplPlan::Dynamic {
                body,
                cache_id,
                capture_parts,
            } => {
                let body = body.clone();
                let parts = capture_parts.clone();
                self.apply_substitutions_dynamic(
                    &text,
                    &target,
                    &selected,
                    DynamicRepl::Body {
                        body: &body,
                        cache_id: *cache_id,
                        capture_parts: parts.as_deref().map(|p| p.as_slice()),
                    },
                    &caps,
                    op,
                )?
            }
            SubstReplPlan::Thunk(thunk) => self.apply_substitutions_dynamic(
                &text,
                &target,
                &selected,
                DynamicRepl::Thunk(thunk),
                &caps,
                op,
            )?,
        };
        let slash = if is_list {
            let matches: Vec<Value> = selected
                .iter()
                .enumerate()
                .map(|(i, (s, e))| {
                    crate::vm::vm_subst_apply::make_subst_match(
                        &target,
                        *s,
                        *e,
                        caps.get(i).unwrap_or(&Default::default()),
                    )
                })
                .collect();
            Value::array(matches).item()
        } else {
            let (s, e) = selected[0];
            crate::vm::vm_subst_apply::make_subst_match(
                &target,
                s,
                e,
                caps.first().unwrap_or(&Default::default()),
            )
        };
        Ok(SubstOutcome {
            text: out,
            slash,
            matched: true,
            is_list,
        })
    }

    /// [`Self::run_subst_with_qq_thunks`] for the `s///` of `code`. Code in
    /// the pattern of a routine's `s///` learns which variables are the
    /// routine's, as that of a regex literal does (`capture_regex_closure`).
    // Cost: O(p) plus the run, p = the pattern's length; for a pattern with
    // code in a routine also O(l * h), l = locals and free variables of `code`,
    // h = those that hide an outer one.
    fn run_subst_of_literal(
        &mut self,
        code: &CompiledCode,
        op: &SubstOp,
        qq_thunks: Option<&[(Symbol, u32)]>,
    ) -> Result<SubstOutcome, RuntimeError> {
        let in_routine = code.lexically_in_routine || code.is_routine;
        if !(in_routine && op.pattern.contains('{')) {
            return self.run_subst_with_qq_thunks(op, qq_thunks);
        }
        let locals = code
            .locals_sym
            .iter()
            .filter(|sym| self.local_in_scope(code, **sym));
        let mut names = String::new();
        for sym in locals.chain(&code.routine_scoped_free) {
            let own = code.hides_held.contains(sym) || !code.local_slots_of(*sym).is_empty();
            Self::add_regex_own_name(&mut names, *sym, own);
        }
        let key = Self::regex_own_names_key();
        let saved = self.env().get_sym(key).cloned();
        self.env_mut().insert_sym(key, Value::str(names));
        let outcome = self.run_subst_with_qq_thunks(op, qq_thunks);
        match saved {
            Some(saved) => self.env_mut().insert_sym(key, saved),
            None => self.env_mut().remove_sym(key),
        };
        outcome
    }

    /// [`Self::run_subst`] with the pattern's `"..."` qq thunks (see
    /// `OpCode::Subst::qq_thunks`) installed for the duration of the match,
    /// the way a regex literal's scope is installed around `~~`: each thunk
    /// runs once, and the interpolation pre-pass splices its result in as a
    /// literal.
    // Cost: O(t) plus the thunks' own runs and run_subst, t = thunks.
    fn run_subst_with_qq_thunks(
        &mut self,
        op: &SubstOp,
        qq_thunks: Option<&[(Symbol, u32)]>,
    ) -> Result<SubstOutcome, RuntimeError> {
        let Some(thunks) = qq_thunks else {
            return self.run_subst(op);
        };
        let mut scope = ValueMap::default();
        for (key, slot) in thunks {
            if *slot == crate::opcode::LEXSUB_BINDING {
                continue;
            }
            if let Some(thunk) = self.locals.get(*slot as usize).filter(|v| !v.is_nil()) {
                scope.insert(key.resolve().to_string(), thunk.clone());
            }
        }
        scope.extend(op.held_scope.iter().cloned());
        let saved = self.install_env_scope(&scope);
        let outcome = self.run_subst(op);
        self.uninstall_regex_closure_scope(Some(saved));
        outcome
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_subst_op(
        &mut self,
        code: &CompiledCode,
        pattern_idx: u32,
        replacement_idx: u32,
        samecase: bool,
        sigspace: bool,
        samemark: bool,
        samespace: bool,
        global: bool,
        nth: bool,
        x: bool,
        start: u8,
        replacement_thunk: bool,
        qq_thunks: Option<&[(Symbol, u32)]>,
    ) -> Result<(), RuntimeError> {
        let op = self.subst_op(
            code,
            pattern_idx,
            replacement_idx,
            samecase,
            sigspace,
            samemark,
            samespace,
            global,
            nth,
            x,
            start,
            replacement_thunk,
            qq_thunks,
        )?;
        let outcome = crate::runtime::runtime_init::surface_regex_error(
            self.run_subst_of_literal(code, &op, qq_thunks),
        )?;
        self.drain_pending_local_updates_after_call(code);
        if outcome.matched {
            self.write_subst_topic_checked(code, Value::str(outcome.text))?;
        }
        let slash = outcome.slash.clone();
        self.env_mut().assign_match_var(slash.clone());
        self.publish_subst_capture_env(&slash);
        self.topic_state.substitution_in_smartmatch = self.in_own_smartmatch_rhs();
        // A non-list `s///` that matched nothing is `Nil`, the failed match's
        // value (Rakudo); the smartmatch form (`$x ~~ s///`) turns it into
        // `False` in `exec_smart_match_expr_op`.
        self.stack.push(if outcome.matched || outcome.is_list {
            outcome.slash
        } else {
            Value::NIL
        });
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_non_destructive_subst_op(
        &mut self,
        code: &CompiledCode,
        pattern_idx: u32,
        replacement_idx: u32,
        samecase: bool,
        sigspace: bool,
        samemark: bool,
        samespace: bool,
        global: bool,
        nth: bool,
        x: bool,
        start: u8,
        replacement_thunk: bool,
        qq_thunks: Option<&[(Symbol, u32)]>,
    ) -> Result<(), RuntimeError> {
        let op = self.subst_op(
            code,
            pattern_idx,
            replacement_idx,
            samecase,
            sigspace,
            samemark,
            samespace,
            global,
            nth,
            x,
            start,
            replacement_thunk,
            qq_thunks,
        )?;
        // A Junction topic autothreads, as the `.subst` method call does (#15627):
        // each eigenstate is substituted on its own and the results are again a
        // Junction of the same kind. `$/` is the last eigenstate's.
        let topic = self.env().get("_").cloned().unwrap_or_else(unset_topic);
        // A `given $x` topic is `$x`'s cell (#19585): autothread on its value.
        let topic = if topic.is_container_ref() {
            topic.deref_container()
        } else {
            topic
        };
        if matches!(topic.view(), ValueView::Junction { .. }) {
            let mut last_slash = Value::NIL;
            let result = self.subst_autothread(&op, qq_thunks, &topic, &mut last_slash);
            self.env_mut().insert("_".to_string(), topic.clone());
            let result = crate::runtime::runtime_init::surface_regex_error(result)?;
            self.env_mut().assign_match_var(last_slash.clone());
            self.publish_subst_capture_env(&last_slash);
            self.stack.push(result);
            return Ok(());
        }
        let outcome = crate::runtime::runtime_init::surface_regex_error(
            self.run_subst_of_literal(code, &op, qq_thunks),
        )?;
        self.drain_pending_local_updates_after_call(code);
        // S/// sets $/ to the match (without mutating $_) and yields the string.
        let slash = outcome.slash.clone();
        self.env_mut().assign_match_var(slash.clone());
        self.publish_subst_capture_env(&slash);
        self.topic_state.copy_in_smartmatch = self.in_own_smartmatch_rhs();
        self.stack.push(Value::str(outcome.text));
        Ok(())
    }

    /// `S///` over `topic`, descending into Junction eigenstates (nested
    /// junctions included) and rebuilding a Junction of the same kind. Sets `$_`
    /// to each plain eigenstate for the run; the caller restores it.
    // Cost: O(e * (n + r)), e = eigenstates, n = their text length.
    fn subst_autothread(
        &mut self,
        op: &SubstOp,
        qq_thunks: Option<&[(Symbol, u32)]>,
        topic: &Value,
        last_slash: &mut Value,
    ) -> Result<Value, RuntimeError> {
        if let ValueView::Junction { kind, values } = topic.view() {
            let mut out = Vec::with_capacity(values.len());
            for eigenstate in values.iter() {
                out.push(self.subst_autothread(op, qq_thunks, eigenstate, last_slash)?);
            }
            return Ok(Value::junction(kind, out));
        }
        self.env_mut().insert("_".to_string(), topic.clone());
        let outcome = self.run_subst_with_qq_thunks(op, qq_thunks)?;
        *last_slash = outcome.slash;
        Ok(Value::str(outcome.text))
    }

    /// Publish the captures of the post-substitution match through the same
    /// environment variables as an ordinary regex match. The `$/` Match is
    /// enough for interpolation and subscripting, but direct reads such as
    /// `~$0` use the numbered environment entry itself.
    ///
    /// After a `:g` substitution `$/` is the List of every Match, so `$0` is
    /// `$/[0]`, the first Match itself, not that Match's first capture
    /// (#19861). Nothing is published for it: the previous match's capture
    /// variables are cleared and a `$N` read finds `$/[N]` through
    /// [`Self::numbered_var_from_match_list`]. Publishing one env entry per
    /// match grew every later closure's capture walk and every match's
    /// capture reset with the match count (bench-regex-global).
    // Cost: O(c), c = the published captures; O(k) for a List `$/`, k = the
    // capture-shaped names interned so far.
    pub(crate) fn publish_subst_capture_env(&mut self, slash: &Value) {
        if !slash.is_match_instance() {
            if matches!(slash.view(), ValueView::Array(..)) {
                self.reset_capture_env_vars();
            }
            return;
        }
        let match_obj = slash.clone();

        if let Some(ValueView::Array(list, _)) = match_obj.match_list().as_ref().map(Value::view) {
            for (index, value) in list.iter().enumerate() {
                self.env_mut().insert(index.to_string(), value.clone());
            }
        }
        if let Some(ValueView::Hash(named)) = match_obj.match_named().as_ref().map(Value::view) {
            for (name, value) in named.iter() {
                self.env_mut().insert(format!("<{}>", name), value.clone());
            }
        }
    }

    /// The `Proxy` that `$_` is, bound itself or in the topic's cell: an element
    /// of a native array among them.
    // Cost: O(c), c = binding cells in front of the value.
    pub(super) fn proxy_of_topic(&self) -> Option<Value> {
        let held = self.env().get("_")?;
        if !held.is_container_ref() && !held.is_proxy_value() {
            return None;
        }
        Some(held.clone().into_deref()).filter(Value::is_proxy_value)
    }

    /// Write a destructive `s///` result back to the topic, throwing
    /// `X::Assignment::RO` when the topic is bound read-only (e.g. a
    /// `method ro($_) {...}` / `sub ($x is readonly) {...}` parameter). Only
    /// reached after a substitution actually occurred, so a non-matching
    /// `s///` against a read-only topic stays a no-op.
    fn write_subst_topic_checked(
        &mut self,
        code: &CompiledCode,
        result: Value,
    ) -> Result<(), RuntimeError> {
        if self.lexicals.is_readonly("_") {
            // rakudo raises an `X::AdHoc`: "readonly variable or a value" for a
            // bound parameter (it still has a container), "immutable value"
            // for a literal topic.
            return Err(match self.lexicals.readonly_kind("_") {
                Some(crate::ast::ReadonlyKind::Alias) => RuntimeError::readonly_variable(),
                _ => RuntimeError::immutable_value(),
            });
        }
        // ADR-0045: when the topic is an aliasing binding — a `for` loop
        // parameter bound to its source's element container — `s///` assigns
        // INTO that container. Replacing the env entry with a plain value would
        // orphan the cell, so the substitution would be invisible to the source
        // (`for @a { s:g/c/X/ }`, `t/subst-readonly-topic.t`). Writing through
        // is also what leaves the alias intact for the rest of the iteration.
        // The local slot holds the same cell, so it must not be overwritten
        // either — see the `update_local_if_exists` call below.
        let topic_cell = match self.env().get("_").map(Value::view) {
            Some(ValueView::ContainerRef(arc)) => Some(arc.clone()),
            _ => None,
        };
        // It stores through itself and stays the topic.
        let topic_proxy = self.proxy_of_topic();
        let topic_is_cell = topic_cell.is_some() || topic_proxy.is_some();
        match topic_cell {
            _ if let Some(proxy) = topic_proxy => {
                self.store_proxy_lvalue(&proxy, result.clone())?;
            }
            // A typed element refuses the text (`my Int @a = 1; for @a { s/1/x/ }`).
            Some(arc) => {
                let stored = self.coerce_container_cell_store(&arc, result.clone())?;
                crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                    "_", &arc, &stored,
                );
            }
            None => {
                self.env_mut().insert("_".to_string(), result.clone());
            }
        }
        self.env_mut().insert("$_".to_string(), result.clone());
        self.env_mut()
            .insert("__mutsu_rw_map_topic__".to_string(), result.clone());
        // Slice F (regex carrier): a bare `s///` modifies the topic `$_` by name
        // in `env`. When `my $_` makes `_` a compiled local slot, write the new
        // value through to that slot so it stays coherent without the reverse
        // `sync_locals_from_env` pull. If `$_` aliases a `given`/`for` source
        // scalar (`topic_source_var`), mirror the modified topic back to it too,
        // matching the `$x ~~ s///` smartmatch writeback path. Both `_` and the
        // source name are flagged for the carrier (env_dirty) so an enclosing
        // EVAL/carrier dropping its blanket net still reconciles the slot.
        // Skipped when the topic is an aliasing cell: the slot holds that very
        // cell, and storing the plain result over it would sever the alias for
        // the rest of the iteration (the cell write above already reached
        // every holder, the slot included).
        if !topic_is_cell {
            self.update_local_if_exists(code, "_", &result);
        }
        self.coherence.note_caller_env_write("_");
        // Inside a smartmatch RHS (`$frag ~~ s///`) the topic is temporarily the
        // smartmatch LHS, not the enclosing `given`/`for` source — mirroring
        // there would clobber the source scalar with the substitution result
        // (`given $in { $frag ~~ s/^"row="//; }` must not touch `$in`). The
        // smartmatch handler owns every writeback in that case, including
        // `$_ ~~ s///` via its own topic-source mirror.
        if !self.in_own_smartmatch_rhs()
            && let Some(source_var) = self.topic_state.topic_source_var.clone()
            && !source_var.starts_with('@')
            && !source_var.starts_with('%')
        {
            self.set_env_with_main_alias(&source_var, result.clone());
            self.update_local_if_exists(code, &source_var, &result);
            self.coherence.note_caller_env_write(&source_var);
        }
        Ok(())
    }
}

/// The char position a substitution's `:c` / `:pos` argument `value`
/// names (#18892). A negative one names no position, so nothing matches
/// (`s:c(-1)/b/X/` leaves the subject alone, as in rakudo).
// Cost: O(1).
fn subst_start_position(value: &Value) -> Result<usize, RuntimeError> {
    Ok(crate::builtins::grapheme_index::search_start(value))
}

/// What `$_` holds in a scope that never set it.
// Cost: O(1).
pub(super) fn unset_topic() -> Value {
    Value::package(crate::sym!("Any"))
}
