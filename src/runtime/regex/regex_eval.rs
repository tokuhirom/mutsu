use super::super::*;
use crate::runtime::resolution_eval::ReportedWrites;
use crate::value::ValueMap;
use crate::core_ext::RegexCapturesRegexBackrefScopeExt;

/// What one inline regex `{ … }` / `<?{ … }>` evaluation produced.
pub(super) struct InlineCodeOutcome {
    /// The body's value (`None` when the code failed to parse or threw).
    pub(super) value: Option<Value>,
    /// Writes the body made to the regex's own `:my`/`:let` lexicals.
    pub(super) writes: ValueMap,
    /// The value the body's `make` produced, if it ran one. Raku executes
    /// `make` inline, where the cursor is, and it belongs to the rule node
    /// currently being matched — the caller threads it onto that node through
    /// `RegexCaptures::ast`, where the match trail can undo it on backtracking.
    pub(super) made: Option<Value>,
    /// The block's final `$/`, visible to later interpolations on this path.
    pub(super) published_match: Option<Value>,
}

/// The in-regex key for the latest code block's published match in this
/// frame. Its presence also records that the block ran.
pub(super) const CODE_RAN_VAR: &str = "\u{0}code-ran";

/// Call `found` with the env name of each variable and term that `stmts`
/// declare in their own scope, a list declaration (`my ($a, $b) = ...`)
/// included.
// Cost: O(s), s = the statements of the scope.
// ast-walkers: allow -- the declarations of one scope; must not enter nested blocks
pub(super) fn for_each_declared_variable(stmts: &[Stmt], found: &mut dyn FnMut(String)) {
    for stmt in stmts {
        match stmt {
            Stmt::DestructureGroup(parts) | Stmt::TermDeclGroup(parts) => {
                for_each_declared_variable(parts, found);
            }
            Stmt::VarDecl { .. } => {
                if let Some(name) = crate::term_names::stmt_decl_storage_name(stmt) {
                    found(name);
                }
            }
            _ => {}
        }
    }
}

impl Interpreter {
    /// Preserve a control signal or exception until the match entry point can
    /// re-raise it after the regex engine unwinds.
    // Cost: O(d) for a non-local return, d = live routine frames; O(1) otherwise.
    pub(super) fn park_regex_code_error(&self, mut error: RuntimeError) {
        if error.is_return()
            && error.return_target().is_none()
            && self
                .env()
                .get_sym(Self::regex_routine_context_key())
                .is_some_and(Value::truthy)
        {
            let id = |key| {
                let value = self.env().get_sym(key)?;
                match value.view() {
                    ValueView::Int(id) => u64::try_from(id).ok(),
                    _ => None,
                }
            };
            let target = id(Self::regex_return_target_key())
                .filter(|routine| *routine > 0)
                .map(|routine| crate::routine_frame::ExitTarget {
                    routine,
                    invocation: id(Self::regex_return_invocation_key()).unwrap_or(0),
                });
            if let Some(target) = target.filter(|target| self.return_target_is_live(*target)) {
                error.set_return_target(Some(target));
            } else {
                error = self.dead_return_error();
            }
        }
        super::super::regex_parse::PENDING_REGEX_ERROR.with(|slot| {
            slot.borrow_mut().get_or_insert(error);
        });
    }

    /// Parse a main-slang code string embedded in a regex (`{ … }` block,
    /// `<?{ … }>` assertion, `<{ … }>` interpolation, `** {code}` quantifier,
    /// `:my` declaration) through the thread-local `REGEX_CODE_PARSE_CACHE`.
    /// These strings are re-evaluated per cursor position in the hot match
    /// loop, and the parse of a given string is deterministic under a fixed
    /// declaration registry — so a cache hit (keyed by the string, guarded by
    /// `registry_write_gen`) is a refcount bump instead of a full re-parse.
    /// Returns `None` when the code does not parse (not cached — the caller
    /// treats it as a no-op/no-match either way).
    ///
    /// The entry comes with its stable compile-cache id (see
    /// `CachedCodeParse`). A caller that evaluates the body in *this*
    /// interpreter passes the id to `eval_block_value_cached`, so the body is
    /// compiled once per code string rather than once per cursor position.
    pub(in crate::runtime) fn parse_regex_code_cached_with_id(
        &self,
        code: &str,
    ) -> Option<(Arc<Vec<crate::ast::Stmt>>, u64)> {
        self.parse_regex_code_cached_among(code, None)
    }

    /// [`Self::parse_regex_code_cached_with_id`] of code that runs behind what
    /// `caps` holds of the pattern's own declarations.
    // Cost: O(1) expected on a hit, plus the scan of
    // `regex_terms::live_terms`; a miss parses `code`.
    pub(in crate::runtime) fn parse_regex_code_cached_among(
        &self,
        code: &str,
        caps: Option<&RegexCaptures>,
    ) -> Option<(Arc<Vec<crate::ast::Stmt>>, u64)> {
        use crate::runtime::regex_parse::REGEX_CODE_PARSE_CACHE;
        let terms = super::regex_terms::live_terms(code, |key| {
            caps.is_some_and(|caps| caps.regex_vars().contains_key(key))
                || self.env.get(key).is_some()
        });
        // The same text is other code where a name of it is a term.
        let key = match terms.is_empty() {
            true => std::borrow::Cow::Borrowed(code),
            false => std::borrow::Cow::Owned(format!("{code}\0{}", terms.join("\0"))),
        };
        let cur_gen = self.types.registry_write_generation();
        if let Some(hit) = REGEX_CODE_PARSE_CACHE.with(|c| {
            c.borrow()
                .get(key.as_ref())
                .and_then(|(g, stmts, id)| (*g == cur_gen).then(|| (Arc::clone(stmts), *id)))
        }) {
            crate::vm::vm_stats::record_regex_code_parse(true);
            return Some(hit);
        }
        crate::vm::vm_stats::record_regex_code_parse(false);
        // The body is lexically inside the program, so the routines it has
        // declared are known to its parse (#11616); a miss is cached per
        // registry generation, so the name scan is paid once per code string.
        let user_subs = self.collect_eval_user_sub_names();
        let (stmts, _) = crate::parser::parse_regex_code_with_user_subs(code, &user_subs, &terms).ok()?;
        super::regex_terms::note_declared(&stmts);
        let stmts = Arc::new(stmts);
        let id = crate::value::next_instance_id();
        REGEX_CODE_PARSE_CACHE.with(|c| {
            c.borrow_mut()
                .insert(key.into_owned(), (cur_gen, Arc::clone(&stmts), id));
        });
        Some((stmts, id))
    }

    /// Evaluate a closure interpolation `<{ code }>` inside a regex.
    /// Returns the regex pattern string to match against, with the scope a
    /// `Regex` value closed over. The `case` around the atom holds for what is
    /// no regex.
    pub(super) fn eval_regex_closure_interpolation(
        &mut self,
        code: &str,
        parsed_body: Option<&std::sync::Arc<Vec<crate::ast::Stmt>>>,
        caps: &RegexCaptures,
        target: &str,
        matched_so_far: &str,
        case: super::regex_alias_var_call::InterpCallCase,
    ) -> Option<super::regex_code_interp::InterpolatedSource> {
        let mut env = self.regex_code_interp_env(code, caps, target);
        // Like a `{ … }` block, the code sees the match so far as `$/`.
        let visible_caps = caps.inline_capture_view();
        let live_target = super::regex_helpers::current_match_target()
            .unwrap_or_else(|| MatchTarget::new(matched_so_far));
        let (cursor_from, cursor_to) = visible_caps.inline_cursor_bounds(matched_so_far);
        let cursor = Value::make_match_object_full(
            cursor_from,
            cursor_to,
            &visible_caps.positional,
            &visible_caps.named,
            live_target,
        );
        env.insert("/".to_string(), cursor);
        // Compiled once per body, not per match attempt (#10121): a
        // parser-produced body is keyed by its parse site, a string body by
        // its parse-cache id.
        let val = if let Some(body) = parsed_body {
            self.run_regex_sub_eval(env, None, |interp| {
                interp.eval_block_value_cached_for_site(body)
            })
        } else {
            let (stmts, id) = self.parse_regex_code_cached_among(code, Some(caps))?;
            self.run_regex_sub_eval(env, None, |interp| {
                interp.eval_block_value_cached(&stmts, id)
            })
        };
        let val = match val {
            Ok(v) => v,
            Err(e) => {
                self.park_regex_code_error(e);
                return None;
            }
        };
        // A reference that holds its declaration's regex stands for it: a
        // lexical rule has no name that is reachable from here. The wrappers of
        // an anonymous regex are on its code object.
        // `$($rx)` is the regex, itemized.
        let item = val.clone().into_deref().into_descalarized();
        let val = match item.view() {
            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) | ValueView::Routine { .. } => item,
            _ => val,
        };
        let val = val.without_regex_roles();
        let val = self.with_object_texts(|_| super::regex_object_text::noted_object(val.clone(), true));
        let val = match val.view() {
            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) => {
                self.interpolated_regex_value(val)
            }
            ValueView::Routine {
                is_regex: true,
                captured_regex: Some(_),
                ..
            } => self.interpolated_regex_value(val),
            _ => val,
        };
        let refusal = match val.view() {
            ValueView::Hash(_) => Some(mutsu_core::regex_diagnostics::make_reserved_error(
                "The use of a hash as a regex assertion is reserved",
            )),
            _ => Self::interpolate_assertion_undefined_error(&val, "Nil"),
        };
        if let Some(refusal) = refusal {
            self.park_regex_code_error(refusal);
            return None;
        }
        // A list is an alternation of its elements, an itemized one is one
        // value.
        let is_list = match val.view() {
            ValueView::Array(_, kind) => !kind.is_itemized(),
            ValueView::Seq(_) | ValueView::Slip(_) | ValueView::LazyList(_) => true,
            _ => val.is_range(),
        };
        if is_list {
            let list = match self.call_method_with_values(val, "list", Vec::new()) {
                Ok(list) => list,
                Err(e) => {
                    self.park_regex_code_error(e);
                    return None;
                }
            };
            return self.listed_interpolation_source(list, true, case);
        }
        let source = match val.view() {
            ValueView::Regex(pat) => Some(pat.to_string()),
            ValueView::RegexWithAdverbs(a) => Some(a.pattern.to_string()),
            ValueView::Routine {
                is_regex: true,
                name,
                package,
                ..
            } => {
                let full_name = if package.as_str().is_empty() {
                    name.resolve()
                } else {
                    crate::qualified::qualified(package, name)
                        .as_str()
                        .to_string()
                };
                Some(format!("<{}>", full_name))
            }
            _ => {
                let text = val.to_string_value();
                self.admits_regex_source(&text)
                    .then(|| super::regex_code_interp::under_case(text, case))
            }
        };
        Some((source?, val.regex_closure_scope()))
    }

    /// Run one inline regex code atom — a `<?{ … }>` / `<!{ … }>` assertion or a
    /// plain `{ … }` side-effect block — **on this interpreter**.
    ///
    /// Raku semantics: the code runs inline, once, where the cursor reaches it,
    /// and its side effects are real — visible to later atoms in the same match,
    /// and surviving a match that ultimately fails. `advent2013-day18` needs all
    /// three (`%*PLAYED{$card}++` must be visible to the next card's assertion;
    /// `@dups.push` must survive the failing parses). A scratch interpreter cannot
    /// provide any of them, so this runs in `self` (ADR-0009 part B).
    ///
    /// Only the *regex-internal* bindings this sets up (`$/`, `$0`…, `$<name>`,
    /// the in-regex `:my`/`:let` lexicals) and the body's own `my` declarations are
    /// scoped: they are saved and restored around the body. Every other write is a
    /// genuine side effect and is left in place — that is the whole point.
    ///
    /// Returns the body's value (`None` if the code failed to parse or threw),
    /// the writes it made to the in-regex lexicals, and the value its `make`
    /// produced. All three are regex-scoped, so none of them may stay in
    /// `self.env`; the caller threads the lexical writes back through
    /// `RegexCaptures::regex_vars` and the `make` value through
    /// `RegexCaptures::ast`, where the match trail can undo them on
    /// backtracking.
    ///
    /// `writes_back_to_caller` selects *how* a write to an *outer* lexical is
    /// propagated — both routes reach the caller's compiled local slots, they
    /// just pay for the name set differently. A plain `{ … }` block
    /// (`'123' ~~ / (\d) { $seen = $/.Str } \d+ /` has to leave `$seen` set)
    /// takes the env-diff → `pending_local_updates` bookkeeping of
    /// [`Interpreter::eval_regex_code_block_body`], which sees a write however
    /// it was spelled. An assertion is evaluated at every cursor position, so
    /// ADR-0009 kept its path free of that per-position snapshot: it uses the
    /// compiled body's `free_var_writes` instead
    /// (`writeback_assertion_free_var_writes` below), which the compiler already
    /// computed, so an assertion that assigns nothing pays nothing.
    /// Evaluate a named atom's argument list at `pos`. When a code block ran
    /// earlier in the rule (`CODE_RAN_VAR`), Rakudo has published the cursor as
    /// `$/`, so the arguments see the match so far (`<.h($/.Str)>` after a `{ }`
    /// gets the text matched up to the call); without one `$/` stays unset
    /// (#16308).
    // Cost: O(n) when a code block ran (the so-far text), n = chars matched so
    // far in the rule; else as `eval_regex_arg_list`.
    pub(in crate::runtime) fn eval_regex_call_args(
        &mut self,
        exprs: &[String],
        caps: &RegexCaptures,
        chars: &[char],
        pos: usize,
    ) -> Option<Vec<Value>> {
        if !caps.regex_vars().contains_key(CODE_RAN_VAR) || !exprs.iter().any(|e| e.contains('/'))
        {
            return self.eval_regex_arg_list(exprs, caps);
        }
        let matched_so_far: String = chars[caps.inline_match_from().min(chars.len())..pos.min(chars.len())]
            .iter()
            .collect();
        let visible = caps.inline_capture_view();
        let live_target = super::regex_helpers::current_match_target()
            .unwrap_or_else(|| MatchTarget::new(&matched_so_far));
        let (from, to) = visible.inline_cursor_bounds(&matched_so_far);
        let cursor = Value::make_match_object_full(
            from,
            to,
            &visible.positional,
            &visible.named,
            live_target,
        );
        let mut with_cursor = caps.clone();
        with_cursor.extend_regex_vars([("/".to_string(), cursor)]);
        self.eval_regex_arg_list(exprs, &with_cursor)
    }

    pub(super) fn eval_regex_inline_code(
        &mut self,
        code: &str,
        parsed_body: Option<&std::sync::Arc<Vec<crate::ast::Stmt>>>,
        parsed_cache_id: u64,
        caps: &RegexCaptures,
        matched_so_far: &str,
        writes_back_to_caller: bool,
    ) -> InlineCodeOutcome {
        // An exception already raised in this match ends it: the engine may
        // still be unwinding through later alternatives, but raku's cursor
        // never reaches them, so their code must not run.
        if super::super::regex_parse::PENDING_REGEX_ERROR.with(|e| e.borrow().is_some()) {
            return InlineCodeOutcome {
                value: None,
                writes: ValueMap::default(),
                made: None,
                published_match: None,
            };
        }
        let (stmts, code_cache_id) = if let Some(body) = parsed_body {
            (std::sync::Arc::clone(body), parsed_cache_id)
        } else {
            let Some((stmts, code_cache_id)) = self.parse_regex_code_cached_among(code, Some(caps)) else {
                return InlineCodeOutcome {
                    value: None,
                    writes: ValueMap::default(),
                    made: None,
                    published_match: None,
                };
            };
            (stmts, code_cache_id)
        };
        let visible_caps = caps.inline_capture_view();
        // The bindings to install for the body, and to restore afterwards,
        // keyed by symbol so neither installing nor restoring re-interns.
        let mut env: Vec<(Symbol, Value)> = Vec::new();
        // In-regex `:my`/`:let` lexicals (and anything a preceding inline `{ }`
        // block wrote to them). They are lexical to the regex, so they are
        // installed here and restored with the rest of the regex bindings —
        // `:my $x = 'y'; <?{ $x eq 'y' }>` must see 'y', not an outer `$x`.
        //
        // The engine's own `CODE_RAN_VAR` marker rides the same map but is no
        // lexical: no source spelling can name it, so it is not installed.
        for (k, v) in caps.regex_vars() {
            if k == CODE_RAN_VAR {
                continue;
            }
            env.push((Symbol::intern(k), v.clone()));
        }
        // The engine-scope subject: derives `$0…` texts from the live
        // accumulator's spans (the accumulator's own `target` is only set at
        // engine exit).
        let live_target = super::regex_helpers::current_match_target()
            .unwrap_or_else(|| MatchTarget::new(matched_so_far));
        // Set positional capture variables ($0, $1, etc.). They are `Match`
        // objects, exactly as `$/[0]` is once the match finishes — raku's
        // `/ (\d) { say $0 } \d+ /` prints `｢1｣`, not the bare `1` a `Str`
        // binding produced here.
        for (i, slot) in visible_caps.positional.iter().enumerate() {
            env.push((
                super::regex_code_env_keys::positional_var_sym(i),
                Value::pos_slot_value(slot, &live_target),
            ));
        }
        // `$N` beyond what this match has captured so far is unset, not the
        // `$N` an earlier, unrelated match left in the enclosing scope.
        // Cost: O(s), s = stale captures left in the enclosing scope.
        let mut stale = visible_caps.positional.len();
        while self
            .env
            .get_sym(super::regex_code_env_keys::positional_var_sym(stale))
            .is_some()
        {
            env.push((super::regex_code_env_keys::positional_var_sym(stale), Value::NIL));
            stale += 1;
        }
        // Build `$/` as a proper Match object so `$/.Str`/`$/.lc`/`~$/` yield the
        // matched-so-far text (not just an array of positional captures). A
        // `<?{ … $/.lc … }>` assertion inside a `token` relies on this (the card
        // grammar's dup check does `%*PLAYED{$/.lc}++`). `$/[n]` still indexes the
        // positional captures on the Match object.
        let (cursor_from, cursor_to) = visible_caps.inline_cursor_bounds(matched_so_far);
        let cursor = Value::make_match_object_full(
            cursor_from,
            cursor_to,
            &visible_caps.positional,
            &visible_caps.named,
            live_target.clone(),
        );
        // What an EARLIER `{ make … }` of this same rule already produced. raku
        // runs `make` inline, so a later block reads it back through `$/.made`
        // (`/ a { make 7 } b { say $/.made } /` prints 7).
        let cursor = match caps.ast.as_ref() {
            Some(ast) => cursor
                .match_with_attrs(vec![("ast", ast.clone())])
                .unwrap_or(cursor),
            None => cursor,
        };
        // `$¢` is the current match state at this point in the pattern — the same
        // object as `$/` here (`/ .{ $c = $¢ } /` must leave `$c` with a usable
        // `.pos`, roast/S05-capture/match-object.t). The reduce-time replay always
        // installed both; running inline has to as well.
        env.push((super::regex_code_env_keys::cursor_var_sym(), cursor.clone()));
        // A routine the body calls can `make` on this very `$/` (EEL 0.3's
        // `&make` reaches it through `nqp::getlexcaller`, #16888): that writes
        // the object in place but not this frame's `made` slot.
        let block_slash = cursor.clone();
        env.push((super::regex_code_env_keys::match_var_sym(), cursor));
        // When the assertion references `.made` AND we are inside a
        // `Grammar.parse(:actions(...))`, run the relevant action method on each
        // just-matched named capture so `$<x>.made` is available *during* the
        // parse. raku runs actions incrementally at reduce time; mutsu otherwise
        // only runs them post-parse, which leaves `.made` undefined here (e.g.
        // Template::Mustache's standalone-line rule:
        // `token linetag { ^^ (\h*) <tag> <?{ $<tag>.made<type> ~~ none(...) }> ... }`).
        // The actions run env-isolated (`run_regex_sub_eval_here`) so the
        // assertion's own `$/`/`$0` env below is not clobbered by the action
        // dispatch.
        let made_named: ValueMap = if code.contains(".made") {
            if let Some(actions0) = self.regex_state.current_grammar_actions.clone() {
                self.run_named_capture_actions(&visible_caps, actions0)
            } else {
                // No actions: `.made` must still resolve (to Nil) on a Match,
                // not die with method-not-found on a plain Str capture.
                self.named_capture_match_objects(&visible_caps)
            }
        } else {
            ValueMap::default()
        };

        // Set named captures (texts derive from spans through the engine-scope
        // subject; silent marker keys stay hidden).
        for (k, slot) in &visible_caps.named {
            if k.starts_with(crate::runtime::SILENT_ACTION_MARKER_PREFIX) {
                continue;
            }
            let key = super::regex_code_env_keys::named_capture_var_sym(k);
            if let Some(m) = made_named.get(k.as_str()) {
                env.push((key, m.clone()));
                continue;
            }
            // Like `$0` above: a named capture read mid-match is the same
            // `Match` the finished `$/<name>` holds, so `.from`/`.made`/`.hash`
            // all answer rather than dying on a `Str`.
            env.push((key, Value::named_slot_value(slot, &live_target)));
        }
        // The assertion's own `my` declarations are lexical to it, so scope them
        // alongside the regex bindings. `eval_block_value` does not scope plain
        // lexicals (mutsu's env is flat), and without this an assertion's
        // `my $card = …` would clobber a same-named variable in the enclosing
        // scope — day18's assertion declares exactly that.
        let mut scoped: Vec<Symbol> = env.iter().map(|(k, _)| *k).collect();
        // The names the body declares with `my`. They are lexical to the body, so
        // besides being restored below they must be kept out of the caller-slot
        // writeback: a block-local name in `pending_local_updates` makes the VM
        // treat it as a caller lexical and refresh it *from env* at the body's
        // next call (`writeback_match_locals`), which on a re-run of the same
        // block overwrites the freshly-initialized slot with the outer binding
        // (or `Any` when there is none).
        let mut block_locals: Vec<String> = Vec::new();
        for_each_declared_variable(&stmts, &mut |name| {
            let sym = Symbol::intern(&name);
            if !scoped.contains(&sym) {
                scoped.push(sym);
            }
            if name.starts_with(crate::term_names::TERM_PREFIX) {
                let marker = crate::meta_ns::MetaNs::SigillessReadonly.key(sym);
                if !scoped.contains(&marker) {
                    scoped.push(marker);
                }
            }
            if !block_locals.contains(&name) {
                block_locals.push(name);
            }
        });
        let saved: Vec<(Symbol, Option<Value>)> = scoped
            .iter()
            .map(|k| (*k, self.env.get_sym(*k).cloned()))
            .collect();
        for (k, v) in env {
            self.env.insert_sym_noting(k, v);
        }
        let writable = self.enter_regex_variables(caps.regex_vars().keys());
        // `make` writes `env["made"]`. Running the block inline means that slot
        // is shared with every other rule being matched right now, so it is
        // cleared for the body and restored afterwards; what the body left in it
        // is returned as `made` and travels on the capture delta instead.
        let made_key = crate::sym!("made");
        let saved_made = self.env.get_sym(made_key).cloned();
        self.env.remove_sym(made_key);
        // Marks the body as embedded regex code so a bare free variable's
        // auto-package-qualified write (`$x` inside `grammar G { … }` compiles to
        // `SetGlobal("G::x")`) is redirected back onto the lexical in `env` —
        // otherwise the write strands itself in a `G::x` package slot and the
        // harvest below sees nothing. Same flag the reduce-time replay uses.
        let result = if writes_back_to_caller {
            let before = self.coherence.pending_local_updates.len();
            let body_result = self.eval_regex_code_block_body(&stmts, code_cache_id);
            // The body itself can drain the log (any call it makes runs
            // `drain_pending_local_updates_after_call`), so the list may be
            // SHORTER than it was on entry — clamp before splitting.
            let before = before.min(self.coherence.pending_local_updates.len());
            // The regex's own `:my`/`:let` lexicals are not caller lexicals — they
            // are harvested into `regex_vars` below and must not be written into
            // the caller's slots as well. Neither is the `make` slot, which is
            // engine state, not a variable the caller can declare, nor the body's
            // own `my` declarations, which are lexical to the body.
            let kept: Vec<(String, Value)> = self
                .coherence.pending_local_updates
                .split_off(before)
                .into_iter()
                .filter(|(name, _)| {
                    name != "made"
                        && !caps.regex_vars().contains_key(name)
                        && !block_locals.contains(name)
                })
                .collect();
            self.coherence.pending_local_updates.extend(kept);
            body_result.map(|_| Value::NIL)
        } else {
            let saved_in_block = self.regex_state.in_regex_code_block;
            self.regex_state.in_regex_code_block = true;
            // Cached compile: an assertion is evaluated once per cursor
            // position, and recompiling its handful of statements every time
            // was the dominant cost of a `<?{ … }>`-driven match (see
            // `news/2026-09/regex-inline-code-recompiled-per-cursor-position.md`).
            let mut free_var_writes = ReportedWrites::default();
            let r = self.eval_block_value_cached_reporting_writes(
                &stmts,
                code_cache_id,
                &mut free_var_writes,
            );
            self.regex_state.in_regex_code_block = saved_in_block;
            if !free_var_writes.names.is_empty() {
                let scoped: Vec<String> = scoped.iter().map(|k| k.resolve()).collect();
                self.writeback_assertion_free_var_writes(&free_var_writes, &scoped);
            }
            r
        };
        self.lexicals.exit_readonly_frame(writable);
        // Harvest writes to the in-regex lexicals *before* restoring them: the
        // value has to survive as a `regex_vars` delta so a later `$name`
        // interpolation or `<?{ … }>` assertion in the same match reads it, while
        // `self.env` goes back to what the enclosing scope had.
        let mut writes: ValueMap = ValueMap::default();
        for k in caps.regex_vars().keys() {
            if k == CODE_RAN_VAR {
                continue;
            }
            if let Some(now) = self.env.get(k)
                && caps.regex_vars().get(k) != Some(now)
            {
                writes.insert(k.clone(), now.clone());
            }
        }
        let made = self.env.get_sym(made_key).cloned().or_else(|| {
            block_slash
                .match_ast()
                .filter(|ast| caps.ast.as_ref() != Some(ast))
        });
        let published_match = self.env.get_sym(super::regex_code_env_keys::match_var_sym()).cloned();
        match saved_made {
            Some(v) => {
                self.env.insert_sym_noting(made_key, v);
            }
            None => {
                self.env.remove_sym(made_key);
            }
        }
        for (k, orig) in saved {
            // A write to a rule's own `:my $*x` is a write to a variable the
            // rule's sub-rules read from the env (they do not share the rule's
            // `:my` lexicals), so it stays installed until the rule frame's
            // window is uninstalled. Rakudo does not undo it on backtracking
            // either (#13222).
            let name = k.as_str();
            let dyn_key = name.strip_prefix('$').unwrap_or(name);
            if writes.contains_key(dyn_key)
                && super::regex_helpers::grammar_dynvar_scope_active(dyn_key)
            {
                continue;
            }
            self.uncover_env_entry(k, orig);
        }
        // Exceptions and non-local returns leave the match. The regex engine
        // unwinds first; its entry point then re-raises the parked signal.
        let value = match result {
            Ok(v) => Some(v),
            Err(e) => {
                self.park_regex_code_error(e);
                None
            }
        };
        InlineCodeOutcome {
            value,
            writes,
            made,
            published_match,
        }
    }


    /// Open a scope in which the variables `names`, which a pattern declares,
    /// can be written, whatever a read-only variable of the same name around
    /// the pattern says (`sub f($n) { token t { :my $n = 0; [ . { $n++ } ]+ } }`).
    /// The answer goes to `exit_readonly_frame`.
    // Cost: O(v), v = the names; O(1) while nothing is read-only.
    pub(super) fn enter_regex_variables<'a>(
        &mut self,
        names: impl Iterator<Item = &'a String>,
    ) -> usize {
        let mark = self.lexicals.enter_readonly_frame();
        if !self.lexicals.no_readonly_vars() {
            for name in names {
                self.lexicals.unmark_readonly(name);
            }
        }
        mark
    }

    /// Carry an assertion body's assignments to *outer* lexicals through to the
    /// caller's compiled local slots.
    ///
    /// A plain `{ … }` block gets this from `eval_regex_code_block_body`'s env
    /// snapshot + binding-identity diff. An assertion is evaluated at every
    /// cursor position, so ADR-0009 kept its path snapshot-free — and the write
    /// consequently only ever landed in `env`. That is enough for a later atom
    /// of the same match to read it back, and enough for a *mutated* container
    /// (the caller's slot already shares that allocation), but a scalar
    /// rebinding died with the match: `my $n = 0; "aaaa" ~~ / [ <?{ $n++; True }> . ]+ /`
    /// left `$n` at 0 where rakudo leaves 5. The compiler's `free_var_writes` is
    /// exactly the set the diff would have found, at no per-position cost — an
    /// assertion that assigns nothing reports nothing and returns immediately.
    ///
    /// `scoped` holds the names this evaluation installed and is about to
    /// restore (the regex's own `:my`/`:let` lexicals, `$/` / `$¢` / `$0`…, and
    /// the body's own `my` declarations); none of them is a caller lexical.
    /// `made` is engine state, not a variable the caller can declare.
    pub(super) fn writeback_assertion_free_var_writes(
        &mut self,
        writes: &ReportedWrites,
        scoped: &[String],
    ) {
        if writes.names.is_empty() {
            return;
        }
        // A body compiled inside `grammar G { … }` records a write to an outer
        // `$x` under the auto-package-qualified `G::x`, while
        // `in_regex_code_block` redirects the write itself back onto the bare
        // lexical in `env` — strip the package so the two names agree (the same
        // adjustment the deferred class/role body drain in `run.rs` makes).
        let pkg = self.current_package_sym();
        for written in &writes.names {
            let name = strip_regex_pkg_prefix(&pkg, written);
            if matches!(name, "made" | "_" | "$_" | "@_" | "%_") || scoped.iter().any(|s| s == name)
            {
                continue;
            }
            let Some(v) = self.env.get(name).cloned() else {
                continue;
            };
            if let Some(set) = self.coherence.carrier_writes.as_mut() {
                set.insert(name.to_string());
            }
            // The write went into the variable's container, which its owner
            // has, unless a `:=` gave the variable another one: the frame that
            // runs the match can have another variable of the name.
            if v.is_container_ref() && !writes.rebound.contains(written) {
                continue;
            }
            // Both drains (`drain_pending_local_updates_after_call`,
            // `vm_smartmatch_ops`) key on the NAME and re-read the value from
            // `env`, so a repeat of a name already logged is redundant. Skipping
            // it keeps the log bounded by the number of distinct names rather
            // than by the number of cursor positions the assertion ran at.
            if self.coherence.pending_local_updates.iter().any(|(n, _)| n == name) {
                continue;
            }
            self.coherence.pending_local_updates.push((name.to_string(), v));
        }
    }


    /// Build a Match object for each named capture in `caps` WITHOUT running
    /// any actions. Used when an embedded code block references `$<x>.made` but
    /// no `:actions` object is in play: the capture must still be a Match (so
    /// `.made` answers Nil) rather than the plain Str the fast path installs —
    /// on a Str, `.made` is a method-not-found, which now propagates as a die.
    fn named_capture_match_objects(&mut self, caps: &RegexCaptures) -> ValueMap {
        let target =
            super::regex_helpers::current_match_target().unwrap_or_else(|| MatchTarget::new(""));
        let full = Value::make_match_object_full(
            caps.from as i64,
            caps.to as i64,
            &caps.positional,
            &caps.named,
            target,
        );
        let named_v = full.match_named();
        match named_v.as_ref().map(Value::view) {
            Some(ValueView::Hash(named)) => {
                named.iter().map(|(k, v)| (k.clone(), v.clone())).collect()
            }
            _ => ValueMap::default(),
        }
    }

    /// Build a Match object for each named capture in `caps` and run its grammar
    /// action method (proto-regex `:sym<>` variant aware) so the resulting Match
    /// carries `.made`. Used by `eval_regex_code_assertion` to support
    /// `$<x>.made` inside `<?{ ... }>` assertions during parsing. Runs
    /// env-isolated (`run_regex_sub_eval_here`) to avoid mutating the caller's env. Best-effort: a
    /// capture whose action errors or is absent maps to its un-actioned Match.
    fn run_named_capture_actions(&mut self, caps: &RegexCaptures, mut actions: Value) -> ValueMap {
        let mut out = ValueMap::default();
        // Mid-match synthesis: the accumulator carries no subject yet, so the
        // subject comes from the live engine scope (empty-subject fallback is
        // unreachable in practice — this only runs from inside a match).
        let target =
            super::regex_helpers::current_match_target().unwrap_or_else(|| MatchTarget::new(""));
        let full = Value::make_match_object_full(
            caps.from as i64,
            caps.to as i64,
            &caps.positional,
            &caps.named,
            target,
        );
        let named_v = full.match_named();
        let Some(ValueView::Hash(named)) = named_v.as_ref().map(Value::view) else {
            return out;
        };
        // The actions run env-isolated, so the dispatch cannot clobber the
        // calling assertion's own `$/`/`$0` bindings.
        let actions = &mut actions;
        self.run_regex_sub_eval_here(None, |scratch| {
            for (k, child) in named.iter() {
                let ran = match child.view() {
                    ValueView::Array(items, meta) => {
                        let mut acc = Vec::with_capacity(items.len());
                        for it in items.as_ref() {
                            let dn = crate::runtime::methods_grammar_action_walk::get_action_name(it).unwrap_or_else(|| k.clone());
                            let m = scratch
                                .invoke_grammar_actions(it.clone(), actions, &dn)
                                .unwrap_or_else(|_| it.clone());
                            acc.push(m);
                        }
                        Value::array_with_kind(
                            crate::gc::Gc::new(crate::value::ArrayData::new(acc)),
                            meta,
                        )
                    }
                    _ => {
                        let dn = crate::runtime::methods_grammar_action_walk::get_action_name(child).unwrap_or_else(|| k.clone());
                        scratch
                            .invoke_grammar_actions(child.clone(), actions, &dn)
                            .unwrap_or_else(|_| child.clone())
                    }
                };
                out.insert(k.clone(), ran);
            }
        });
        out
    }


}

/// `name` without the auto-package qualification (`G::x` -> `x`) a body
/// compiled inside `grammar G { ... }` records its free-variable writes under.
pub(super) fn strip_regex_pkg_prefix<'a>(pkg: &Symbol, name: &'a str) -> &'a str {
    if *pkg == crate::symbol::wk::global_package() {
        return name;
    }
    name.strip_prefix(&format!("{pkg}::")).unwrap_or(name)
}

/// Build the positional (`$0`, `$1`, …), named-capture, and `$/` / `$¢`
/// bindings that a plain `{ … }` / `<?{ … }>` code block sees at this
/// point in the match — for an embedded `:my $var = EXPR;` declarator's
/// initializer, which must see the same in-progress match state (e.g.
/// `:my $c = ~$0;`) rather than reading an unbound `$0`. Mirrors the
/// bindings `eval_regex_inline_code` installs above, minus the `.made`
/// grammar-action dispatch — a declarator's RHS running an action would
/// be a surprising side effect for what looks like a plain variable read.
pub(super) fn regex_capture_bindings(
    caps: &RegexCaptures,
    chars: &[char],
    pos: usize,
) -> Vec<(String, Value)> {
    let visible_caps = caps.inline_capture_view();
    let from = visible_caps.match_from.min(chars.len());
    let to = pos.min(chars.len()).max(from);
    let matched_so_far: String = chars[from..to].iter().collect();
    let live_target = super::regex_helpers::current_match_target()
        .unwrap_or_else(|| MatchTarget::new(&matched_so_far));
    let mut env: Vec<(String, Value)> = Vec::new();
    for (i, slot) in visible_caps.positional.iter().enumerate() {
        env.push((i.to_string(), Value::pos_slot_value(slot, &live_target)));
    }
    for (k, slot) in &visible_caps.named {
        if k.starts_with(crate::runtime::SILENT_ACTION_MARKER_PREFIX) {
            continue;
        }
        // Like `$0` above: a named capture read mid-match is the same
        // `Match` the finished `$/<name>` holds, so `.from`/`.made`/`.hash`
        // all answer rather than dying on a `Str`.
        env.push((
            format!("<{}>", k),
            Value::named_slot_value(slot, &live_target),
        ));
    }
    let (cursor_from, cursor_to) = visible_caps.inline_cursor_bounds(&matched_so_far);
    let cursor = Value::make_match_object_full(
        cursor_from,
        cursor_to,
        &visible_caps.positional,
        &visible_caps.named,
        live_target.clone(),
    );
    env.push(("\u{00A2}".to_string(), cursor.clone()));
    env.push(("/".to_string(), cursor));
    env
}

/// Create an X::Syntax::Regex::QuantifierValue exception with the given flag attribute set to True.
pub(super) fn make_quantifier_value_error(flag: &str, message: &str) -> RuntimeError {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(message.to_string()));
    attrs.insert(flag.to_string(), Value::TRUE);
    let ex = Value::make_instance(
        crate::sym!("X::Syntax::Regex::QuantifierValue"),
        attrs,
    );
    let mut err = RuntimeError::new(message.to_string());
    err.exception = Some(Box::new(ex));
    err
}

/// Set a pending quantifier-value error in the thread-local error store.
pub(super) fn set_quantifier_value_error(flag: &str, message: &str) {
    let err = make_quantifier_value_error(flag, message);
    crate::runtime::regex_parse::PENDING_REGEX_ERROR.with(|e| {
        *e.borrow_mut() = Some(err);
    });
}
