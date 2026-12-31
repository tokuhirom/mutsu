//! Smartmatch (`~~`) and divisibility (`%%`) ops.
use super::*;

impl Interpreter {
    /// True while this routine is running a smartmatch's right side: an
    /// `s///`/`tr///` here is that smartmatch's RHS. A routine the RHS calls
    /// runs one routine deeper, where the same op is an ordinary statement.
    /// Cost: O(1).
    pub(crate) fn in_own_smartmatch_rhs(&self) -> bool {
        self.topic_state.in_smartmatch_rhs
            && self.routine_stack_len() == self.topic_state.smartmatch_rhs_frame_depth
    }

    /// Resolve the representation-sensitive native type-object match for a
    /// direct scalar-variable read. Native values are not carried through the
    /// NaN box as a distinct `Value` tag: their declared container type is the
    /// provenance that distinguishes `my int $x; $x ~~ int` from `5 ~~ int`.
    pub(crate) fn direct_native_lhs_match(
        &self,
        lhs_var: Option<&String>,
        boxed_native: bool,
        native_declared: Option<&str>,
        left: &Value,
        right: &Value,
    ) -> Option<bool> {
        let ValueView::Package(type_name) = right.view() else {
            return None;
        };
        // A native type, or a `native` declaration (upstream
        // `NativeCall::Types::size_t`); memoized per type symbol.
        if !self.smartmatch_type_probe(type_name).native {
            return None;
        }
        let (base, smiley) = crate::runtime::types::strip_type_smiley(type_name.as_str());

        // Native values are always definite, but Rakudo only permits the
        // representation-neutral `:_` smiley on a native type object.
        if smiley.is_some_and(|s| s != ":_") {
            return Some(false);
        }
        // The type object itself (`num64 ~~ num64`, `my $t = num64; $t ~~ num64`)
        // is its own native type: only a *value* needs the declared container
        // to tell `my int $x` from a boxed `5`.
        if let ValueView::Package(left_name) = left.view() {
            let (left_base, _) = crate::runtime::types::strip_type_smiley(left_name.as_str());
            if left_base == base {
                return Some(true);
            }
        }
        // A plain `my int $x` is read boxed under RakuAST (the compiler flags
        // it); a native parameter or a destructured declaration is not.
        if boxed_native {
            return Some(false);
        }
        // A loop parameter has no run-time declared type to look up; the
        // compiler handed over the one it knows.
        if let Some(declared) = native_declared {
            return Some(declared == base);
        }
        let Some(name) = lhs_var else {
            return Some(false);
        };
        let Some(declared) = self.var_type_constraint(name) else {
            return Some(false);
        };
        let (declared, _) = crate::runtime::types::strip_type_smiley(&declared);
        Some(declared == base)
    }

    // Cost: O(m + n + p + k) + the RHS, m = match-variable slots (`$/`, `$0`,
    // ...) the match writes back, n = locals the RHS's regexes, substitutions
    // and their embedded code can name (published to env for the engine), p =
    // their source length, k = elements of a container RHS value searched for
    // regexes (see `vm_smartmatch_sync`). Independent of the frame's size:
    // embedded code doing an indirect lookup (`EVAL`, `::($n)`, `MY::`) reads
    // the store-side env mirror its chunk keeps (#9293).
    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_smart_match_expr_op(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        rhs_end: u32,
        negate: bool,
        lhs: Option<&crate::opcode::SmartMatchLhs>,
        rhs_is_match_regex: bool,
        rhs_pure_regex: bool,
        rhs_is_bare_topic: bool,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        use crate::opcode::SmartMatchLhs;
        // `$str ~~ /literal/` (`vm_smartmatch_pure_regex.rs`).
        if rhs_pure_regex
            && self.try_smart_match_pure_regex_lane(
                code,
                ip,
                rhs_end,
                negate,
                lhs,
                rhs_is_match_regex,
            )?
        {
            return Ok(());
        }
        // `$x ~~ 3` (`vm_smartmatch_literal_lane.rs`).
        if self.try_smart_match_literal_lane(code, ip, rhs_end, negate, lhs) {
            return Ok(());
        }
        // `$junction ~~ Mu` asks about the junction itself.
        if let Some(left) = self.stack.last()
            && let Some(rhs) = code.ops.get(*ip + 1..rhs_end as usize)
            && super::vm_smartmatch_type_lane::is_junction_var_against_mu(code, left, lhs, rhs)
        {
            self.stack.pop();
            self.stack.push(Value::truth(!negate));
            *ip = rhs_end as usize;
            return Ok(());
        }
        // A bare type name on the right is a type test with nothing to
        // topicalize (`vm_smartmatch_type_lane.rs`).
        if !rhs_is_bare_topic
            && self.try_smart_match_type_lane(
                code,
                ip,
                rhs_end,
                lhs,
                (negate, rhs_is_match_regex),
            )?
        {
            return Ok(());
        }
        let lhs_var: Option<&String> = match lhs {
            Some(SmartMatchLhs::Var { name, .. }) => Some(name),
            _ => None,
        };
        let lhs_boxed_native = matches!(
            lhs,
            Some(SmartMatchLhs::Var {
                boxed_native: true,
                ..
            })
        );
        let lhs_native_declared: Option<&str> = match lhs {
            Some(SmartMatchLhs::Var {
                native_declared: Some(t),
                ..
            }) => Some(t.as_str()),
            _ => None,
        };
        let lhs_slot: Option<u32> = match lhs {
            Some(SmartMatchLhs::Var { slot, .. }) => *slot,
            _ => None,
        };
        // A bare `/regex/` (the compiler synthesizes `$_` as its LHS) coerces
        // its subject QUIETLY, unlike an explicit `$_ ~~ /regex/`.
        let lhs_is_implicit_topic = matches!(
            lhs,
            Some(SmartMatchLhs::Var {
                implicit_topic: true,
                ..
            })
        );
        // Smartmatching *reads* the left operand, and reading a `Proxy` means
        // FETCH: `cglobal(...) ~~ Pointer` asks about the value in the C global,
        // not about the Proxy standing in for it (`NativeLibs::Searcher` probes
        // a library exactly that way). Without this the match sees a `Proxy` and
        // answers False for every type — including the one the FETCH returns.
        let left = self.stack.pop().unwrap();
        // A Proxy's `.VAR` object is the Proxy itself, matched as an object
        // (`$p.VAR ~~ P`, #17459), not a container to read.
        let left = if left.is_proxy_var_object() {
            left
        } else {
            loan_env!(self, auto_fetch_proxy(&left))?
        };
        let rhs_start = *ip + 1;
        let rhs_end = rhs_end as usize;
        // Slice 6.3 step 2: clear the regex engine's caller-variable write log so
        // that, after the match, a non-empty `pending_local_updates` reliably means
        // *this* match's embedded `{ }` code blocks wrote a caller variable by name
        // (the engine records them there but nothing consumes the log otherwise).
        self.coherence.pending_local_updates.clear();
        // Symbol-keyed topic access throughout this op. The by-name `Env` API
        // re-interns its literal on every call, and this op reads or writes
        // `$_` up to five times per `~~` -- which callgrind put at more than
        // the matcher itself costs (#8269).
        let topic = crate::symbol::wk::topic();
        let saved_topic = self.env().get_sym(topic).cloned();
        // ADR-0045: `$_ ~~ s///` where the topic is an *aliasing* binding — a
        // `for` loop parameter bound to its source's element container — must
        // keep that binding for the duration of the RHS and write through it.
        // `left` has already been decontainerized, so installing it here would
        // orphan the cell and the substitution would never reach the source
        // element (`t/smartmatch-subst-topic.t`). The topic already holds
        // exactly `left`'s container, so there is nothing to install.
        let topic_cell = match self.env().get_sym(topic).map(Value::view) {
            Some(ValueView::ContainerRef(arc)) if matches!(lhs, Some(SmartMatchLhs::Var { name, .. }) if name == "_") => {
                Some(arc.clone())
            }
            _ => None,
        };
        // The topic is a `Proxy` (an element of a native array among them): in
        // its cell, what the RHS writes stores through it; else the text the
        // RHS leaves is stored below, and the `Proxy` stays the topic.
        let topic_proxy_in_cell = topic_cell.as_ref().is_some_and(|cell| {
            Value::container_ref(cell.clone())
                .into_deref()
                .is_proxy_value()
        });
        let topic_proxy = saved_topic
            .clone()
            .filter(|held| held.is_proxy_value() && lhs_var.is_some_and(|name| name == "_"));
        // A BARE `$_` RHS reads the ENCLOSING topic, and installing `left` here
        // would make `"ab" ~~ $_` evaluate `"ab" ~~ "ab"` -- a string-vs-string
        // match that is correctly `True`, but which never runs the regex the
        // topic actually holds, so the `Match` (and `$/`) were lost. rakudo
        // special-cases exactly this spelling; `("ab" ~~ ($_))` in parentheses
        // really does answer `True` there, which is why the flag is set from the
        // RHS's written shape rather than from what it evaluates to.
        if topic_cell.is_none() && !rhs_is_bare_topic {
            self.env_mut().insert_sym(topic, left.clone());
        }
        // While the RHS runs, `$_` is *aliased* to the LHS variable (`$x ~~ s///`
        // topicalizes `$x`). A destructive `s///`/`tr///` checks `$_`'s readonly
        // status, but the enclosing scope may have marked `_` readonly for an
        // unrelated reason — e.g. a `for ^N { $x ~~ s/// }` loop marks its *topic*
        // `_` readonly. The match's `_` must instead reflect the *aliased
        // variable*'s mutability: mutable `my $x` allows the write, a readonly
        // param still blocks it. Save and override `_`'s readonly flag for the
        // duration when the LHS is an explicit variable other than the topic.
        let topic_ro_override = match lhs {
            Some(SmartMatchLhs::Var { name: v, .. }) if v != "_" => {
                let saved = self.lexicals.readonly_kind("_");
                let bare = v.trim_start_matches(['$', '@', '%', '&']);
                let target_kind = self
                    .source_readonly_kind(v)
                    .or_else(|| self.source_readonly_kind(bare));
                self.lexicals.restore_readonly("_", target_kind);
                Some(saved)
            }
            // An accessor LHS (`$obj.meth ~~ s///`) targets the accessor's
            // container, not the surrounding topic — the enclosing scope's
            // readonly `_` (e.g. a `for ^N { }` loop topic) must not block the
            // substitution. A non-rw accessor still errors at writeback below.
            Some(SmartMatchLhs::Method { .. }) => {
                let saved = self.lexicals.readonly_kind("_");
                self.lexicals.unmark_readonly("_");
                Some(saved)
            }
            _ => None,
        };
        // Clear the env-dirty flag before overwriting env with local values for
        // regex interpolation. The reverse env->locals pull this used to perform
        // was removed in Stage 3 (the interpreter-bridge writes it covered, e.g.
        // EVAL modifying a `$GLOBAL::` variable, are now reconciled by precise
        // write-throughs at their own sites).
        let rhs_names =
            crate::vm::vm_smartmatch_sync::smartmatch_rhs_names(code, rhs_start, rhs_end);
        // `$x ~~ / $needle /`: the literal's closure carries `$needle` from its
        // slot and the match installs it, so neither publish is observable.
        let closure_covers = rhs_names.adverb.is_empty()
            && !rhs_names.sync.is_empty()
            && self.lone_regex_closure_covers(code, rhs_start, rhs_end, &rhs_names.sync);
        if !closure_covers {
            self.apply_smartmatch_sync(code, &rhs_names.sync);
            self.apply_smartmatch_adverb_sync(code, &rhs_names.adverb);
        }
        let saved_in_smartmatch_rhs = self.topic_state.in_smartmatch_rhs;
        let rhs_routine_depth = self.routine_stack_len();
        let saved_rhs_frame_depth = std::mem::replace(
            &mut self.topic_state.smartmatch_rhs_frame_depth,
            rhs_routine_depth,
        );
        self.topic_state.in_smartmatch_rhs = true;
        self.topic_state.transliterate_in_smartmatch = false;
        self.topic_state.substitution_in_smartmatch = false;
        self.topic_state.copy_in_smartmatch = false;
        let rhs_run = self.run_range(code, rhs_start, rhs_end, compiled_fns);
        self.topic_state.in_smartmatch_rhs = saved_in_smartmatch_rhs;
        self.topic_state.smartmatch_rhs_frame_depth = saved_rhs_frame_depth;
        let was_transliterate = self.topic_state.transliterate_in_smartmatch;
        let was_substitution = self.topic_state.substitution_in_smartmatch;
        self.topic_state.transliterate_in_smartmatch = false;
        self.topic_state.substitution_in_smartmatch = false;
        let was_copy = std::mem::take(&mut self.topic_state.copy_in_smartmatch);
        // Restore the topic's readonly flag (overridden above for an aliased LHS
        // variable) on every path, including the error path below.
        if let Some(saved) = topic_ro_override {
            self.lexicals.restore_readonly("_", saved);
        }
        rhs_run?;
        let right = self.stack.pop().unwrap_or(Value::NIL);
        let left = match lhs {
            Some(SmartMatchLhs::Written { name, slot }) => {
                let held = slot
                    .and_then(|slot| self.locals.get(slot as usize))
                    .or_else(|| self.env().get(name))
                    .map_or(left, Value::deref_container);
                loan_env!(self, auto_fetch_proxy(&held))?
            }
            _ => left,
        };
        // The match reads its RHS the way it reads its LHS: a `Proxy` is
        // FETCHed (`"ab" ~~ $p` with `$p := Proxy.new(FETCH => { /b/ })` asks
        // the regex FETCH answers, as in Rakudo) and a lazy thunk is forced
        // (it caches, so this is the value any later read sees too).
        let right = if right.is_proxy_value() {
            loan_env!(self, auto_fetch_proxy(&right))?
        } else if right.is_lazy_thunk_value()
            && let ValueView::LazyThunk(thunk) = right.view()
        {
            self.force_lazy_thunk(&thunk)?
        } else {
            right
        };
        // A method that hands back an array element (`@a.head`, `@a.tail`) yields
        // the element's Scalar container; ACCEPTS dispatch is on the value in it.
        let right = if matches!(right.view(), ValueView::ContainerRef(..)) {
            right.deref_container()
        } else {
            right
        };
        // Its elements are searched and compared below; other threads may
        // restructure it (ADR-0068).
        let (left, right) = match crate::value::identity::same_aggregate_node(&left, &right) {
            true => crate::value::container_read::read_operands(left, right),
            false => (left, crate::value::container_read::read_operand(right)),
        };
        // `IO::Path.ACCEPTS` stringifies its candidate. An unhandled Failure
        // must throw at that read boundary, rather than being compared as the
        // printable string "Failure()". Other smartmatches may inspect a
        // Failure as a value, so keep this check specific to IO::Path.
        if matches!(right.view(), ValueView::Instance { class_name, .. } if Self::is_io_path_lexical_class(class_name.as_str()))
            && let Some(err) = self.failure_to_runtime_error_if_unhandled(&left)
        {
            if let Some(v) = saved_topic {
                self.env_mut().insert_sym(topic, v);
            } else {
                self.env_mut().remove_sym(topic);
            }
            return Err(err);
        }
        if let Err(err) = self.refuse_mu_topic(&left, &right) {
            if let Some(v) = saved_topic {
                self.env_mut().insert_sym(topic, v);
            } else {
                self.env_mut().remove_sym(topic);
            }
            return Err(err);
        }
        // The RHS may have *computed* a regex (`$x ~~ $re`) whose pattern names
        // this frame's locals; publish those before matching against it.
        // A covered lone literal's value names are its own pattern's, which
        // `closure_covers` already accounted for.
        if !closure_covers {
            let value_names = crate::vm::vm_smartmatch_sync::smartmatch_value_sync(&left, &right);
            self.apply_smartmatch_sync(code, &value_names);
        }
        let native_lhs_match = self.direct_native_lhs_match(
            lhs_var,
            lhs_boxed_native,
            lhs_native_declared,
            &left,
            &right,
        );
        // When the LHS alias *is* the topic itself (`$_ ~~ s///`), the
        // substitution-modified topic must persist — restoring `saved_topic`
        // below would clobber it. Skip the restore in that case.
        let lhs_is_topic = lhs_var.map(String::as_str) == Some("_");
        // The LHS-variable writeback exists for a DESTRUCTIVE RHS (`$x ~~ s///`,
        // `tr///`, or a block that assigns the topic): only then has the topic
        // been modified and must flow back into the variable. A pure predicate
        // match (`$json ~~ Int`) must NOT re-write the variable — the
        // `note_caller_env_write` below would flag it for reverse sync into the
        // caller, clobbering a same-named caller lexical of a different sigil
        // (JSON::Unmarshal: the callee's `$json` Int overwrote the caller's
        // `%json` hash after `if $json ~~ Int`).
        // Decontainerized on purpose: when the topic is an aliasing cell the RHS
        // wrote THROUGH it, so the modified value is the cell's content — and
        // comparing the cell itself against the plain `left` would report every
        // pure predicate match as "modified".
        let topic_after = self
            .env()
            .get_sym(topic)
            .cloned()
            .unwrap_or(Value::NIL)
            .deref_container();
        // A bare `$_` RHS never had `left` installed as the topic (see above),
        // so the topic still holding the ENCLOSING value is not a modification:
        // treating it as one wrote that value into the LHS variable
        // (`@t.grep({ $obj !~~ $_ })` replaced `$obj` with each element).
        // A substitution that matched assigns even the same text, which a
        // read-only left side refuses; one that did not match assigns nothing.
        let topic_modified = ((was_substitution || was_transliterate) && right.truthy())
            || (!rhs_is_bare_topic
                // The same word is the same value: the topic still holds
                // the `left` this op installed (an O(1) check before the
                // structural one, which compares a Str by its text).
                && !(topic_after.same_binding(&left)
                    || crate::runtime::utils::values_identical(&topic_after, &left)));
        let written = match (lhs_var.filter(|_| topic_modified), &topic_proxy) {
            (Some(_), Some(proxy)) => self
                .store_proxy_lvalue(proxy, topic_after.clone())
                .map(|_| ()),
            (Some(var_name), None) if !topic_proxy_in_cell => self.smartmatch_lhs_writeback(
                code,
                var_name,
                lhs_slot,
                topic_cell,
                topic_after.clone(),
                lhs_is_topic,
            ),
            _ => Ok(()),
        };
        if let Err(err) = written {
            if let Some(v) = saved_topic {
                self.env_mut().insert_sym(topic, v);
            } else {
                self.env_mut().remove_sym(topic);
            }
            return Err(err);
        }
        // An accessor LHS (`$f.text ~~ s///`): Raku's substitution writes
        // through the container the rw accessor returns. mutsu's method calls
        // return plain values, so re-invoke the accessor as an lvalue with the
        // modified topic (`$f.text = <modified>`) — the same runtime path
        // `$f.text = $v` compiles to (`__mutsu_assign_method_lvalue`). Only a
        // destructive RHS that actually modified the topic writes back; a
        // failed match is a no-op, and a non-rw accessor errors here exactly
        // as a plain assignment to it would.
        if let Some(SmartMatchLhs::Method {
            obj,
            obj_slot,
            method,
        }) = lhs
            && (was_substitution || was_transliterate)
            && topic_modified
        {
            let invocant = match obj_slot {
                Some(slot) if (*slot as usize) < self.locals.len() => {
                    Some(self.locals[*slot as usize].clone())
                }
                _ => self.env().get(obj.as_str()).cloned(),
            };
            if let Some(inv) = invocant
                && let Err(e) = self.assign_method_lvalue_with_values(
                    None,
                    inv,
                    method,
                    vec![],
                    topic_after,
                    false,
                )
            {
                // Restore the topic before propagating the error.
                if let Some(v) = saved_topic.clone() {
                    self.env_mut().insert_sym(topic, v);
                } else {
                    self.env_mut().remove_sym(topic);
                }
                return Err(e);
            }
        }
        if !lhs_is_topic || topic_proxy.is_some() {
            if let Some(v) = saved_topic {
                self.env_mut().insert_sym(topic, v);
            } else {
                self.env_mut().remove_sym(topic);
            }
        }
        // When RHS was a transliterate (tr///), return the result directly.
        // In Raku, $x ~~ tr/a/b/ returns a StrDistance that stringifies to the after-string.
        let out = if was_copy && !negate {
            // `S///` / `TR///` over the left side: the copy is the value. (`!~~`
            // compares the copy with the left side like any other value.)
            right
        } else if was_transliterate {
            if negate {
                // !~~ tr/// — negate the truthiness of the result
                Value::truth(!right.truthy())
            } else {
                right
            }
        } else if was_substitution {
            // s/// returns Match on success; a failed non-list s/// is `Nil`,
            // which `~~` reports as `False` (Rakudo). For !~~, negate the
            // boolean result.
            if negate {
                Value::truth(!right.truthy())
            } else if right.is_nil() {
                Value::FALSE
            } else {
                // The list of an `s:g///` is an item in `$/` only.
                right.deitemize_element()
            }
        } else {
            // When the RHS is a callable (`$x ~~ (* =:= $y)`), Raku binds the
            // topic to the code's parameter `is raw` — so a container-identity
            // body (`Code.ACCEPTS preserves container`) sees the caller's actual
            // container, not a decontainerized copy. Record the LHS variable as
            // the argument source so the raw-`_` binding aliases `_` to it (the
            // same path an explicit `(* =:= $y)($x)` call takes). Harmless for a
            // by-value param, which ignores `arg_sources`.
            // `lhs_var` is only `Some` for a scalar LHS (`Expr::Var`); an array /
            // hash LHS compiles to `ArrayVar` / `HashVar` and yields `None`. The
            // name is already sigil-less (`$foo` -> `"foo"`), matching the alias
            // root used by the raw-`_` binding.
            if matches!(right.view(), ValueView::Sub(_))
                && let Some(v) = lhs_var
                && !v.is_empty()
            {
                self.dispatch
                    .set_pending_call_arg_sources(Some(vec![Some(v.clone())]));
            }
            // A text or a pattern reads the text of its topic, which an
            // unhandled Failure answers by throwing.
            if matches!(
                right.view(),
                ValueView::Str(_) | ValueView::Regex(_) | ValueView::RegexWithAdverbs(_)
            ) {
                Interpreter::unhandled_failure_error(&left)?;
            }
            // The subject of a bare `/regex/` is coerced quietly -- see
            // `quiet_topic_for_regex_match`. Only for a regex RHS: a value
            // smartmatch against a type object is a type test, not a string one.
            let bare_regex_rhs = lhs_is_implicit_topic
                && matches!(
                    right.view(),
                    ValueView::Regex(_) | ValueView::RegexWithAdverbs(_)
                );
            let skip_undefined_topic = bare_regex_rhs && self.implicit_topic_is_undefined(&left);
            let left = if bare_regex_rhs {
                self.quiet_topic_for_regex_match(left)
            } else {
                left
            };
            // `m//` is `.match` of the left side; `~~ / /` asks its elements.
            let left = if rhs_is_match_regex
                || matches!(
                    lhs,
                    Some(SmartMatchLhs::Var {
                        match_term: true,
                        ..
                    })
                ) {
                self.text_searched_by_match(left)?
            } else {
                left
            };
            if skip_undefined_topic {
                // No match is attempted: `$/` and the regex's code blocks are untouched.
                Value::NIL
            } else if matches!(
                right.view(),
                ValueView::Regex(_) | ValueView::RegexWithAdverbs(_)
            ) && matches!(left.view(), ValueView::Package(name) if name == crate::sym!("Mu"))
            {
                // `Mu` has no text to search, so nothing was matched.
                Value::truth(negate)
            } else if let Some(matched) = native_lhs_match {
                Value::truth(if negate { !matched } else { matched })
            } else {
                self.eval_smartmatch_with_junctions_ex(left, right, negate, rhs_is_match_regex)?
            }
        };
        self.stack.push(out);
        self.finish_smartmatch(
            code,
            rhs_pure_regex && !was_substitution && !was_transliterate,
        );
        *ip = rhs_end;
        Ok(())
    }
}
