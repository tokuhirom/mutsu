use super::super::*;
use crate::symbol::Symbol;
use crate::core_ext::RegexCapturesRegexBackrefScopeExt;

impl Interpreter {
    /// The environment a `** {code}` count runs in. Like a `{ ... }` block, the
    /// count sees the enclosing level's captures when it sits in a same-scope
    /// sub-pattern (`[ $<x>=a ** {$<n>} ]`, which is also the shape a
    /// `$<x>=a ** {$<n>}` alias is wrapped into): `$<n>` was captured by the
    /// level above, not by this one. The view carries captures only, so the
    /// regex's `:my` lexicals are laid over it from `caps` itself.
    // Cost: O(c), c = the captures visible to the code; O(1) extra without an
    // enclosing level.
    fn repeat_count_env(&self, caps: &RegexCaptures) -> Env {
        if caps.outer_backref().is_none() {
            return self.make_regex_eval_env(caps);
        }
        let mut env = self.make_regex_eval_env(&caps.inline_capture_view());
        for (k, v) in caps.regex_vars() {
            env.insert(k.clone(), v.clone());
        }
        env
    }

    /// Evaluate a `** {code}` quantifier code block and return (min, max).
    /// The code should return either a numeric value (exact count) or a Range.
    /// Returns None if the code fails to evaluate or produces an invalid/infinite value;
    /// in invalid cases a pending error is set via PENDING_REGEX_ERROR for the caller to propagate.
    pub(super) fn eval_regex_repeat_code(
        &mut self,
        code: &str,
        caps: &RegexCaptures,
    ) -> Option<(usize, Option<usize>)> {
        let (stmts, id) = self.parse_regex_code_cached_among(code, Some(caps))?;
        let env = self.repeat_count_env(caps);
        let val = match self.run_regex_sub_eval(env, None, |interp| {
            interp.eval_block_value_cached(&stmts, id)
        }) {
            Ok(v) => v,
            Err(e) => {
                self.park_regex_code_error(e);
                return None;
            }
        };

        /// Helper: check if a Value is a non-numeric type (Str/Bool/etc.) for range endpoints.
        fn is_non_numeric_value(v: &Value) -> bool {
            matches!(v.view(), ValueView::Str(_) | ValueView::Bool(_))
        }

        /// Helper: extract f64 from a Value, treating NaN/Inf specially.
        fn endpoint_to_f64(v: &Value) -> f64 {
            match v.view() {
                ValueView::Num(n) => n,
                ValueView::Int(i) => i as f64,
                ValueView::Rat(n, d) => crate::value::rat_to_f64(n, d),
                _ => v.to_f64(),
            }
        }

        // A scalar variable is an item container, but a `** { ... }` code
        // block consumes the value it returns as a quantifier specification.
        // Inspect that value here rather than treating the Scalar itself as an
        // exact numeric count.
        let val = val.descalarize();
        match val.view() {
            ValueView::Range(start, end) => {
                let min = start.max(0) as usize;
                let max = if end == i64::MAX {
                    None
                } else {
                    Some(end.max(0) as usize)
                };
                // Check for empty range (min > max)
                if let Some(max_val) = max
                    && min > max_val
                {
                    crate::runtime::regex::regex_eval::set_quantifier_value_error("empty-range", "Quantifier range is empty");
                    return None;
                }
                Some((min, max))
            }
            ValueView::RangeExcl(start, end) => {
                let min = start.max(0) as usize;
                let max = if end == i64::MAX {
                    None
                } else {
                    Some((end - 1).max(0) as usize)
                };
                if let Some(max_val) = max
                    && min > max_val
                {
                    crate::runtime::regex::regex_eval::set_quantifier_value_error("empty-range", "Quantifier range is empty");
                    return None;
                }
                Some((min, max))
            }
            ValueView::RangeExclStart(start, end) => {
                let min = (start + 1).max(0) as usize;
                let max = if end == i64::MAX {
                    None
                } else {
                    Some(end.max(0) as usize)
                };
                if let Some(max_val) = max
                    && min > max_val
                {
                    crate::runtime::regex::regex_eval::set_quantifier_value_error("empty-range", "Quantifier range is empty");
                    return None;
                }
                Some((min, max))
            }
            ValueView::RangeExclBoth(start, end) => {
                let min = (start + 1).max(0) as usize;
                let max = if end == i64::MAX {
                    None
                } else {
                    Some((end - 1).max(0) as usize)
                };
                if let Some(max_val) = max
                    && min > max_val
                {
                    crate::runtime::regex::regex_eval::set_quantifier_value_error("empty-range", "Quantifier range is empty");
                    return None;
                }
                Some((min, max))
            }
            ValueView::GenericRange {
                start,
                end,
                excl_start,
                excl_end,
            } => {
                // Check for non-numeric range endpoints (e.g., strings, NaN endpoints)
                if is_non_numeric_value(start.as_ref()) || is_non_numeric_value(end.as_ref()) {
                    crate::runtime::regex::regex_eval::set_quantifier_value_error(
                        "non-numeric-range",
                        "Quantifier range has non-numeric endpoint",
                    );
                    return None;
                }
                let start_f = endpoint_to_f64(start.as_ref());
                let end_f = endpoint_to_f64(end.as_ref());
                // NaN in either endpoint → non-numeric-range
                if start_f.is_nan() || end_f.is_nan() {
                    crate::runtime::regex::regex_eval::set_quantifier_value_error(
                        "non-numeric-range",
                        "Quantifier range has non-numeric (NaN) endpoint",
                    );
                    return None;
                }
                // Inf as start → error (infinite lower bound)
                if start_f.is_infinite() && start_f > 0.0 {
                    crate::runtime::regex::regex_eval::set_quantifier_value_error("inf", "Quantifier lower bound is Inf");
                    return None;
                }
                // Compute min and max.
                // For float ranges, Raku uses floor for the inclusive bound
                // and floor+1 for the exclusive bound.
                let min_f = if start_f.is_infinite() && start_f < 0.0 {
                    // -Inf start: effective min is 0
                    0.0
                } else if excl_start {
                    start_f.floor() + 1.0
                } else {
                    start_f.floor()
                };
                let min = if min_f < 0.0 { 0 } else { min_f as usize };

                let max = if end_f.is_infinite() && end_f > 0.0 {
                    None // +Inf end → unbounded
                } else {
                    let max_f = if excl_end {
                        end_f.ceil() - 1.0
                    } else {
                        end_f.floor()
                    };
                    let max_val = if max_f < 0.0 { 0 } else { max_f as usize };
                    Some(max_val)
                };
                // Empty range check
                if let Some(max_val) = max
                    && min > max_val
                {
                    crate::runtime::regex::regex_eval::set_quantifier_value_error("empty-range", "Quantifier range is empty");
                    return None;
                }
                Some((min, max))
            }
            ValueView::Str(s) => {
                // String values that cannot parse as a number are non-numeric
                match s.trim().parse::<f64>() {
                    Ok(n) if n.is_nan() => {
                        crate::runtime::regex::regex_eval::set_quantifier_value_error(
                            "non-numeric",
                            "Quantifier value is not numeric",
                        );
                        None
                    }
                    Ok(n) if n.is_infinite() && n > 0.0 => {
                        crate::runtime::regex::regex_eval::set_quantifier_value_error("inf", "Quantifier value is Inf");
                        None
                    }
                    Ok(n) => {
                        let n = n.max(0.0) as usize;
                        Some((n, Some(n)))
                    }
                    Err(_) => {
                        // Non-parseable string like "meow"
                        crate::runtime::regex::regex_eval::set_quantifier_value_error(
                            "non-numeric",
                            "Quantifier value is not numeric",
                        );
                        None
                    }
                }
            }
            _ => {
                let n = val.to_f64();
                // Non-numeric value (NaN)
                if n.is_nan() {
                    crate::runtime::regex::regex_eval::set_quantifier_value_error(
                        "non-numeric",
                        "Quantifier value is not numeric",
                    );
                    return None;
                }
                // Positive Inf is an error; negative Inf is treated as 0.
                if n.is_infinite() && n > 0.0 {
                    crate::runtime::regex::regex_eval::set_quantifier_value_error("inf", "Quantifier value is Inf");
                    return None;
                }
                let n = n.max(0.0) as usize;
                Some((n, Some(n)))
            }
        }
    }

    /// Evaluate one already-parsed regex `{ … }` code block body, snapshotting
    /// the env before and recording any changed variable as a pending local
    /// update for the outer VM. Assumes the block's `$/`, `$<name>`, `$0…` etc.
    /// have already been installed in `self.env` by the caller.
    /// Returns `Err` when the block threw a genuine exception (a `die`), which
    /// Rakudo propagates out of the match rather than treating as a mismatch.
    /// Env writeback still happens before the error is returned.
    /// `cache_id`: the code string's stable compile-cache id (see
    /// `parse_regex_code_cached_with_id`), so a block re-run at every cursor
    /// position reuses its compiled chunk instead of recompiling the same few
    /// statements per position.
    pub(in crate::runtime) fn eval_regex_code_block_body(
        &mut self,
        stmts: &[crate::ast::Stmt],
        cache_id: u64,
    ) -> Result<(), RuntimeError> {
        // Snapshot the env by *binding identity* — the cloned `Value` is an Arc
        // bump, and holding it also keeps the old allocation alive so a freed
        // address cannot be recycled into a false "unchanged".
        //
        // This used to snapshot `format!("{:?}", v)` for every name and compare
        // the strings, which made `Debug` formatting of the whole env the single
        // largest cost of a grammar parse (~20% of a `load-yaml` profile — a YAML
        // grammar runs a `{ … }` block per line, per backtrack). Identity is also
        // the *right* question: what has to be written back to the caller's local
        // is a name that was **rebound**. A container mutated in place keeps its
        // allocation, which the caller's local already shares, so it needs no
        // writeback — while a rebinding to an equal-looking value (which the
        // string comparison missed) now is reported.
        // Keyed with Fx over the symbol id: the default SipHash of every
        // binding, once to build and once to probe, was a third of a block
        // run's fixed cost (#12917).
        let mut snapshot: rustc_hash::FxHashMap<Symbol, Value> =
            rustc_hash::FxHashMap::with_capacity_and_hasher(self.env.len(), Default::default());
        snapshot.extend(self.env.iter().map(|(k, v)| (*k, v.clone())));
        let saved_in_block = self.regex_state.in_regex_code_block;
        self.regex_state.in_regex_code_block = true;
        let eval_result = self.eval_block_value_cached(stmts, cache_id);
        self.regex_state.in_regex_code_block = saved_in_block;
        // Record changed env variables as pending local updates for the outer VM
        for (k, v) in &self.env {
            let rebound = snapshot.get(k).is_none_or(|old| !old.same_binding(v));
            if rebound {
                let name = k.resolve();
                // Slice C' (docs/vm-single-store.md, open-question #2): an
                // embedded regex `{ ... }` / `:my`/`:let` block writes a caller
                // lexical *directly* into `env`, bypassing
                // `set_env_with_main_alias`. If a carrier is active (the regex
                // ran inside an EVAL / interpreter fallback), log the name into
                // the carrier write set too, so the carrier-return writeback
                // reconciles it precisely and the blanket `env_dirty` net can be
                // dropped for non-EVAL carriers as well. Logging a superset is
                // safe — the writeback filters by the caller's compiled slots.
                if let Some(set) = self.coherence.carrier_writes.as_mut() {
                    set.insert(name.clone());
                }
                self.coherence.pending_local_updates.push((name, v.clone()));
            }
        }
        // The match entry point handles both exceptions and non-local returns
        // after the regex engine has unwound.
        eval_result.map(|_| ())
    }

    /// Reduce-time bottom-up walk over the winning capture tree, children first.
    ///
    /// Every embedded `{ … }` block has already run inline, where the cursor
    /// reached it, so this walk no longer executes anything: what is left is the
    /// per-rule `:my $*x` bookkeeping the `:actions` walk needs — re-establishing
    /// each declaring match's own binding — plus republishing the top node's
    /// `make` value into `env["made"]`, which is where `Grammar.parse` and
    /// smartmatch read the whole match's `.made` from.
    pub(in crate::runtime) fn reduce_regex_captures_made(
        &mut self,
        caps: &mut RegexCaptures,
        target: Option<&MatchTarget>,
    ) {
        self.reduce_regex_captures_made_for_rule(caps, target, None);
    }

    /// [`Self::reduce_regex_captures_made`] with the name of the rule this node
    /// matched, which the parent knows (it is the capture key the node is stored
    /// under). A rule that declares `:my $*x` gets its recorded per-match value
    /// installed before its subtree reduces and carried to that node's action.
    /// Without that value each match would inherit the last binding left by a
    /// sibling (`t/grammar-per-match-dynvar-action.t`).
    pub(in crate::runtime) fn reduce_regex_captures_made_for_rule(
        &mut self,
        caps: &mut RegexCaptures,
        target: Option<&MatchTarget>,
        rule_name: Option<&str>,
    ) {
        // No grammar declares a `:my $*x`: the dynvar install, the child walk
        // and the restore below would all return at once (each tests the same
        // table), and only the `.made` republish is left. A `~~` hit takes this
        // path on every match, and the walk's setup (cloning the node's
        // `regex_vars` for the install) was ~150 instructions of it.
        if self.regex_state.grammar_rule_dynvar_decls.is_empty() {
            if let Some(v) = caps.ast.clone() {
                self.env.insert("made".to_string(), v);
            }
            return;
        }
        // The binding for THIS match, installed before the subtree reduces so a
        // child's *action* accumulates into this match's binding (the
        // `:my %*PLAYED = (); <card>+` shape) rather than a sibling match's.
        let recorded = caps.regex_vars().clone();
        let (declared_keys, saved_dynvars) =
            self.install_fresh_rule_dynvars(rule_name, caps.sym(), &recorded);
        self.reduce_child_axes(&mut caps.named, &mut caps.positional, target);
        // A declaring match whose value had to be re-derived must record what its
        // binding holds — its action still reads it, and a sibling that declares
        // the same name would otherwise decide the value.
        self.record_rule_dynvars(caps, &declared_keys);
        // The inline `{ make … }` committed this node's value during matching.
        // Republish it where the call sites read the whole match's `.made` from
        // (`Grammar.parse`, smartmatch); nothing else will.
        if let Some(v) = caps.ast.clone() {
            self.env.insert("made".to_string(), v);
        }
        self.restore_subrule_dynamic_params(saved_dynvars);
    }

    /// [`Self::reduce_regex_captures_made_for_rule`] for a stored capture node
    /// (ADR-0016 P2: stored nodes are `CapNode`, not accumulators).
    pub(in crate::runtime) fn reduce_cap_node_for_rule(
        &mut self,
        node: &mut CapNode,
        target: Option<&MatchTarget>,
        rule_name: Option<&str>,
    ) {
        let recorded = node.kids().regex_vars.clone();
        let (declared_keys, saved_dynvars) =
            self.install_fresh_rule_dynvars(rule_name, node.sym, &recorded);
        if let Some(kids) = node.children.as_deref_mut() {
            self.reduce_child_axes(&mut kids.named, &mut kids.positional, target);
        }
        // A declaring match whose value had to be re-derived must record what its
        // binding holds — its action still reads it.
        if !declared_keys.is_empty() {
            self.record_cap_node_dynvars(node, &declared_keys);
        }
        self.restore_subrule_dynamic_params(saved_dynvars);
    }

    /// The children-first part of the reduce walk, shared between the top-level
    /// accumulator and stored `CapNode`s (their child axes are the same types).
    fn reduce_child_axes(
        &mut self,
        named: &mut crate::runtime::NamedCaptureMap,
        positional: &mut [PosSlot],
        target: Option<&MatchTarget>,
    ) {
        // The walk's only remaining job is the per-rule `:my $*x` bookkeeping:
        // every embedded `{ … }` block ran inline during matching, and each
        // node's `ast` was committed on the capture delta there. A grammar that
        // declares no dynvar therefore has nothing to do here, and descending
        // anyway would deep-copy shared `Arc` nodes through `make_mut` (each is
        // already in a `snapshot()`) to leave them
        // byte-identical. Such grammars are the overwhelming majority.
        if self.regex_state.grammar_rule_dynvar_decls.is_empty() {
            return;
        }
        // Children first, so an outer declaration is in force while the matches
        // below it record their own. An alias (`<operand=atom>`) files ONE node
        // under two names: it is reduced once, and both slots keep sharing it --
        // a copy per slot would be two cursors, whose actions the grammar walk
        // then dispatches twice (EEL's `eel-local`, #16888).
        let mut reduced: Vec<(*const CapNode, Arc<CapNode>)> = Vec::new();
        for (key, slot) in named.iter_mut() {
            let child_rule = reduce_child_rule_name(key.as_str());
            for sc in slot.nodes.iter_mut() {
                let shared = Arc::as_ptr(sc);
                if let Some((_, done)) = reduced.iter().find(|(p, _)| *p == shared) {
                    *sc = Arc::clone(done);
                    continue;
                }
                crate::vm::vm_stats::record_regex_cap_makemut(Arc::strong_count(sc) > 1);
                let node = Arc::make_mut(sc);
                let child_rule = node
                    .action_name
                    .map_or_else(|| child_rule.clone(), |name| name.resolve());
                self.reduce_cap_node_for_rule(node, target, Some(&child_rule));
                reduced.push((shared, Arc::clone(sc)));
            }
        }
        for slot in positional.iter_mut() {
            if let Some(sc) = slot.subcap.as_mut() {
                crate::vm::vm_stats::record_regex_cap_makemut(Arc::strong_count(sc) > 1);
                self.reduce_cap_node_for_rule(Arc::make_mut(sc), target, None);
            }
            for entry in slot.quantified.iter_mut().flatten() {
                if let Some(sc) = entry.2.as_mut() {
                    crate::vm::vm_stats::record_regex_cap_makemut(Arc::strong_count(sc) > 1);
                    self.reduce_cap_node_for_rule(Arc::make_mut(sc), target, None);
                }
            }
        }
    }


    /// Re-establish `rule_name`'s own `:my $*x = …;` bindings in the env for the
    /// duration of this node's reduce step, and report the env keys involved.
    ///
    /// The value comes from `recorded` — the node's own `regex_vars`, which the
    /// **match** already filled in: the `:my $*x = …;` declarator evaluated the
    /// initializer per match (`RegexAtom::VarDecl`) and every inline `{ … }`
    /// block of that match threaded its writes through the same carrier, so the
    /// node holds exactly what the variable held when this match ended. Falling
    /// back to re-evaluating the declaration covers the shapes the carrier never
    /// reached (a rule whose declaration is hoisted as a leading declarator, for
    /// instance), and keeps a match from inheriting whatever an earlier match of
    /// the same rule left behind.
    ///
    /// Returns the keys whose value must still be read back off the env
    /// afterwards (`record_rule_dynvars`) — only the fallback ones. A key
    /// installed *from* the node is already correct there, and re-reading the env
    /// would let a child's leftover binding of the same name overwrite it.
    /// The second return value restores the parent frame immediately after the
    /// node's children have reduced.
    ///
    /// The saved parent values are restored by the reduce caller after the
    /// subtree has reduced. A child action therefore mutates its declaring
    /// parent's live binding, while a completed child rule cannot leak its own
    /// binding into the parent's action (`t/grammar-dynvar-rule-scope.t`).
    ///
    /// A proto call's node carries the candidate it dispatched to (`sym`), so
    /// it re-establishes the proto body's declarations and that candidate's,
    /// never a sibling candidate's (#20742).
    // Cost: O(d), d = the declarations, plus any re-derived initializers.
    fn install_fresh_rule_dynvars(
        &mut self,
        rule_name: Option<&str>,
        sym: Option<Symbol>,
        recorded: &crate::runtime::RegexVarMap,
    ) -> (Vec<String>, super::regex_dynparams::SavedDynParams) {
        if self.regex_state.grammar_rule_dynvar_decls.is_empty() {
            return (Vec::new(), Vec::new());
        }
        let Some(decls) = rule_name.and_then(|r| {
            self.grammar_rule_dynvar_decls_for(r, sym.as_ref().map(Symbol::as_str))
        }) else {
            return (Vec::new(), Vec::new());
        };
        let mut keys = Vec::new();
        let mut saved = Vec::new();
        for decl in &decls {
            let Some(key) = crate::runtime::methods_grammar::dynamic_decl_var_key(decl) else {
                continue;
            };
            let env_keys = crate::runtime::methods_grammar::grammar_dynvar_env_keys(&key);
            for env_key in &env_keys {
                if !saved.iter().any(|(saved_key, _)| saved_key == env_key) {
                    saved.push((env_key.clone(), self.env.get(env_key).cloned()));
                }
            }
            let main_key = env_keys[0].clone();
            if let Some(v) = recorded.get(&main_key) {
                for env_key in &env_keys {
                    self.env.insert(env_key.clone(), v.clone());
                }
                continue;
            }
            let decl = decl
                .strip_prefix(crate::runtime::methods_grammar::DEFERRED_DYNVAR_INIT)
                .unwrap_or(decl);
            if let Some((stmts, id)) = self.parse_regex_code_cached_with_id(&format!("{decl};")) {
                let _ = self.eval_pattern_declarations(&stmts, Some(id));
            }
            keys.push(main_key);
        }
        (keys, saved)
    }

    /// Copy the current value of each key [`Self::install_fresh_rule_dynvars`]
    /// had to re-derive onto this node, for the action walk (a separate, later
    /// pass) to re-install around this node's action.
    fn record_rule_dynvars(&mut self, caps: &mut RegexCaptures, keys: &[String]) {
        for key in keys {
            if let Some(v) = self.env.get(key).cloned() {
                caps.regex_vars_mut().insert(key.clone(), v);
            }
        }
    }

    /// [`Self::record_rule_dynvars`] for a stored capture node.
    fn record_cap_node_dynvars(&mut self, node: &mut CapNode, keys: &[String]) {
        for key in keys {
            if let Some(v) = self.env.get(key).cloned() {
                node.kids_mut().regex_vars.insert(key.clone(), v);
            }
        }
    }
}

/// The rule name a `named_subcaps` key stands for. A silent-action capture
/// (`<.foo>`) is stored under a marker-prefixed key; everything else is
/// stored under the capture name, which for a plain `<foo>` IS the rule.
fn reduce_child_rule_name(key: &str) -> String {
    key.strip_prefix(crate::runtime::SILENT_ACTION_MARKER_PREFIX)
        .unwrap_or(key)
        .to_string()
}
