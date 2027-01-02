//! The call-out atoms of a regex: a plain `{ … }` block, a `<?{ … }>` /
//! `<!{ … }>` assertion and a `:my $x = …;` declaration. Each runs Raku code on
//! the caller's interpreter, at the place the cursor reaches it (ADR-0009,
//! ADR-0133).
//!
//! This is the one implementation of what those atoms do (ADR-0135 D4): the
//! compiled engine's `Code` / `VarDecl` ops call it.

use super::super::*;
use crate::runtime::resolution_eval::ReportedWrites;
use super::regex_alias_var_call::InterpCallCase;
use super::regex_grammar_cursor::RuleSelf;

/// The read of the variable a declaration calls `name`.
fn variable_read(name: &str) -> Expr {
    match name.split_at_checked(1) {
        Some(("&", rest)) => Expr::CodeVar(rest.to_string()),
        Some(("@", rest)) => Expr::ArrayVar(rest.to_string()),
        Some(("%", rest)) => Expr::HashVar(rest.to_string()),
        _ => Expr::Var(name.to_string()),
    }
}

/// The key a pattern keeps the variable `read` names under.
fn variable_key(read: &Expr) -> Option<String> {
    match read {
        Expr::CodeVar(name) => Some(format!("&{name}")),
        Expr::ArrayVar(name) => Some(format!("@{name}")),
        Expr::HashVar(name) => Some(format!("%{name}")),
        Expr::Var(name) => Some(name.clone()),
        _ => None,
    }
}

impl Interpreter {
    /// Run one `CodeAssertion` atom `atom` at `pos`: the position it leaves the
    /// cursor at and the capture delta it adds (the `:my` lexicals it wrote and
    /// the `make` value it produced), or `None` when an assertion fails or a
    /// block dies.
    // Cost: O(c + m + p) plus one run of the body, c = visible captures,
    // m = matched-so-far text, p = the rule package's name length.
    pub(super) fn regex_code_atom(
        &mut self,
        atom: &RegexAtom,
        chars: &[char],
        pos: usize,
        current_caps: &RegexCaptures,
        pkg: Symbol,
        owner_pkg: Option<Symbol>,
    ) -> Option<(usize, RegexCaptures)> {
        let RegexAtom::CodeAssertion {
            code,
            negated,
            is_assertion,
            body,
            code_cache_id,
        } = atom
        else {
            debug_assert!(false, "regex_code_atom takes a CodeAssertion");
            return None;
        };
        // Taken first, so the compiled engine's publication for this op never
        // outlives it, whichever way the atom returns.
        let rule_self = self.regex_state.take_rule_self();
        // Declarative-prefix (LTM) measurement: never execute the code
        // (ADR-0009). The two kinds are treated differently, per
        // roast/S05-grammar/protoregex.t:
        if super::regex_helpers::LTM_DECLARATIVE_MODE.with(std::cell::Cell::get) {
            if *is_assertion {
                // "<?{...}> does not terminate LTM" / "<!{...}> does not
                // terminate LTM": Rakudo's NFA treats an assertion as a
                // zero-width pass and keeps measuring the atoms after it, so
                // `token ass1:sym<a> { a <?{ 1 }> .+ }` has declarative
                // prefix `a .+` and beats a bare `aa` candidate on 'aaa'.
                return Some((pos, RegexCaptures::default()));
            }
            // "However, code blocks do terminate LTM": `token
            // block:sym<a> { a {} .+ }` has declarative prefix `a` only, so
            // on 'aaa' the bare `aa` candidate wins. The block is a fate:
            // it ends this path of the measurement (`regex_ltm_fate`).
            super::regex_ltm_fate::ltm_record_fate(pos);
            return None;
        }
        // Failure-position probe: don't execute, don't stop — a code atom is
        // a zero-width no-op so the probe measures the declarative skeleton.
        if super::regex_helpers::CODE_ATOMS_INERT.with(std::cell::Cell::get) {
            return Some((pos, RegexCaptures::default()));
        }
        // `self` in the block is a grammar instance (Rakudo's cursor at the
        // rule's entry), not the cursor that becomes the rule's Match: what the
        // block writes to its attributes does not reach the Match. Only a
        // grammar needs one; a class's regex already sees its own `self`. An
        // attribute (`$!n`, `$.n`) reads it too (#10730). The start rule's
        // own blocks run on the built invocant `.parse` made (#10848); every
        // other rule's on a cursor minted without BUILD.
        let fixtures_mark = self.enter_rule_self(
            code_needs_self(code),
            rule_self.unwrap_or(RuleSelf::EnteredAt { from: pos, pos }),
            chars,
            pkg,
        );
        // The rule's code closes over the scope of the file declaring it
        // (#13915), which is not the running rule's for an inherited one.
        let rule = self.regex_state.code_atom_rule.take();
        let result = self.with_rule_lexicals(current_caps, rule, pkg, |interp| {
            interp.in_rule_package(owner_pkg, pkg, |interp| {
            interp.with_rule_def_file(pkg, rule, |interp| 'run: {
            // The text matched up to this atom — becomes `$/.Str` inside the
            // code, so `$/.lc` / `~$/` see the matched-so-far text (e.g. the
            // card grammar's `%*PLAYED{$/.lc}++` dup check).
            let matched_so_far: String = chars
                [current_caps.inline_match_from().min(chars.len())..pos]
                .iter()
                .collect();
            if *is_assertion {
                // Runs on THIS interpreter, with real side effects, right here
                // (ADR-0009 part B). It is therefore NOT recorded as a code block
                // for `execute_regex_code_blocks` to replay on the winning path —
                // that replay would run it a second time.
                let outcome = interp.in_rule_code(|vm| vm.eval_regex_inline_code(
                    code,
                    body.as_ref(),
                    *code_cache_id,
                    current_caps,
                    &matched_so_far,
                    false,
                ));
                let result = outcome.value.is_some_and(|v| interp.eval_truthy(&v));
                let pass = if *negated { !result } else { result };
                break 'run if pass {
                    let mut new_caps = code_ran_delta(outcome.writes, outcome.published_match);
                    new_caps.ast = outcome.made;
                    Some((pos, new_caps))
                } else {
                    None
                };
            }
            // raku runs EVERY plain `{ … }` block inline, left-to-right,
            // during matching: a write to an in-regex `:my` lexical is
            // visible to the atoms that follow it (YAMLish's `root-block`
            // computes its indent this way), a `make` is visible to a later
            // block in the same rule as `$/.made`, and a subrule's `make` has
            // already landed on the child node by the time the parent's next
            // block reads `$<child>.made`. So does a block that mentions a
            // `$*` dynamic variable: the rule's `:my $*x` declaration and its
            // `$*` parameters are both live in `self.env` right here, and the
            // per-match value the block writes travels onward on the capture
            // delta's `regex_vars`, which `install_fresh_rule_dynvars` reads
            // back at reduce time. A block inside a later `||` branch is not a
            // special case either: `walk_seq_alternation` only evaluates that
            // branch once raku's cursor would enter it, so reaching this point
            // means the block really is on the cursor's path.
            let outcome = interp.in_rule_code(|vm| vm.eval_regex_inline_code(
                code,
                body.as_ref(),
                *code_cache_id,
                current_caps,
                &matched_so_far,
                true,
            ));
            // The block `die`d: fail the match so the engine unwinds; the
            // parked pending error is re-raised at the match entry point.
            if super::super::regex_parse::PENDING_REGEX_ERROR.with(|e| e.borrow().is_some()) {
                break 'run None;
            }
            let mut new_caps = code_ran_delta(outcome.writes, outcome.published_match);
            // The `make` belongs to the rule node being matched: it rides
            // the capture delta so the trail undoes it if this branch is
            // abandoned, and `build_named_candidates_from_inner` commits it
            // to the subrule's own node rather than the parent's.
            new_caps.ast = outcome.made;
            Some((pos, new_caps))
            })
            })
        });
        if let Some(mark) = fixtures_mark {
            self.end_scoped_fixtures(mark);
        }
        result
    }

    /// Run one `:my $x = …;` / `:our` / `:temp` / `:let` declaration `code` at
    /// `pos`. It is zero-width and always succeeds; the capture delta carries the
    /// declared lexicals (`regex_vars`), which later code atoms and `$x`
    /// interpolations read back.
    // Cost: O(c + v) plus one run of each initializer, c = the captures bound
    // for it, v = the `:my` lexicals in scope.
    pub(super) fn regex_var_decl_atom(
        &mut self,
        code: &str,
        chars: &[char],
        pos: usize,
        current_caps: &RegexCaptures,
        pkg: Symbol,
    ) -> Option<(usize, RegexCaptures)> {
        self.with_rule_self(code, chars, pos, pkg, |interp| {
            interp.in_rule_code(|interp| interp.regex_var_decl_run(code, chars, pos, current_caps))
        })
    }

    /// The value an `@`/`%` `:my` declaration stores from its initializer
    /// `v`: a Seq is reified, then the value is shaped like the variable (an
    /// Array or a Hash), as `my @a = ...` stores it.
    // Cost: O(e), e = the elements, plus a Seq's pull.
    fn regex_decl_aggregate_value(&mut self, name: &str, v: Value) -> Value {
        let v = match v.view() {
            ValueView::Seq(body) => match self.reify_seq_body(&body) {
                Ok(items) => Value::array(items),
                Err(_) => v,
            },
            _ => v,
        };
        crate::runtime::utils::shape_value_for_sigiled_target(name, &v)
    }

    /// Run `body`, a declaration of a pattern or its initializer, with the
    /// pattern's variables installed, and answer its value: that of `variable`
    /// afterwards when one is given. What it assigns goes on to the variables
    /// of the pattern (`new_caps`) and of the code around it.
    // Cost: O(v) besides the run, v = variables of the pattern.
    fn regex_declaration_value(
        &mut self,
        body: &[Stmt],
        variable: Option<&str>,
        current_caps: &RegexCaptures,
        new_caps: &mut RegexCaptures,
    ) -> Value {
        let mut saved: Vec<(String, Option<Value>)> = Vec::new();
        for (k, v) in current_caps
            .regex_vars()
            .iter()
            .chain(new_caps.regex_vars())
        {
            saved.push((k.clone(), self.env.get(k).cloned()));
            self.env.insert(k.clone(), v.clone());
        }
        let writable = self.enter_regex_variables(saved.iter().map(|(name, _)| name));
        let mut writes = ReportedWrites::default();
        let in_code = std::mem::replace(&mut self.regex_state.in_regex_code_block, true);
        let result = self.eval_block_value_reporting_writes(body, &mut writes);
        self.regex_state.in_regex_code_block = in_code;
        self.lexicals.exit_readonly_frame(writable);
        let value = match variable {
            Some(name) => self.env.get(name).cloned().unwrap_or(Value::NIL),
            None => result.unwrap_or(Value::NIL),
        };
        let scoped: Vec<String> = saved.iter().map(|(name, _)| name.clone()).collect();
        for name in writes.names.iter().filter(|name| scoped.contains(name)) {
            if let Some(now) = self.env.get(name).cloned() {
                new_caps.regex_vars_mut().insert(name.clone(), now);
            }
        }
        self.writeback_assertion_free_var_writes(&writes, &scoped);
        // The last saved entry of a name declared twice is the newest one.
        for (k, orig) in saved.into_iter().rev() {
            match orig {
                Some(prev) => self.env.insert(k, prev),
                None => self.env.remove(&k),
            };
        }
        value
    }

    fn regex_var_decl_run(
        &mut self,
        code: &str,
        chars: &[char],
        pos: usize,
        current_caps: &RegexCaptures,
    ) -> Option<(usize, RegexCaptures)> {
        let source = format!("{};", code);
        if let Some((stmts, _)) = self.parse_regex_code_cached_among(&source, Some(current_caps)) {
            let mut new_caps = RegexCaptures::default();
            // Grammar-rule dynamic declarations are initialized by the
            // rule-entry frame. Keep the declaration zero-width here,
            // and carry the installed value into the capture delta,
            // rather than evaluating the initializer once per LTM
            // candidate/end (or a second time on the winning path).
            let declared_dynamic_keys: Vec<String> = stmts
                .iter()
                .filter_map(|stmt| match stmt {
                    Stmt::VarDecl { name, .. } if crate::env::is_dynamic_var_name(name) => Some(
                        crate::runtime::methods_grammar::grammar_dynvar_env_keys(name)
                            .into_iter()
                            .next()
                            .unwrap_or_else(|| name.clone()),
                    ),
                    _ => None,
                })
                .collect();
            if declared_dynamic_keys
                .iter()
                .any(|name| super::regex_helpers::grammar_dynvar_scope_active(name))
            {
                // A declaration nested in a group of the rule was bound
                // uninitialised at rule entry (`DEFERRED_DYNVAR_INIT`); reaching
                // the group runs its initializer and installs the value for the
                // rest of the rule and the rules it calls (#16307).
                for stmt in stmts.iter() {
                    let Stmt::VarDecl {
                        name,
                        expr,
                        has_initializer: true,
                        is_our: false,
                        ..
                    } = stmt
                    else {
                        continue;
                    };
                    if !crate::env::is_dynamic_var_name(name)
                        || !crate::runtime::methods_grammar::grammar_dynvar_is_deferred(name)
                    {
                        continue;
                    }
                    let value = self
                        .eval_block_value(&[Stmt::Expr(expr.clone())])
                        .unwrap_or(Value::NIL);
                    let value = crate::runtime::utils::shape_value_for_sigiled_target(name, &value);
                    for key in crate::runtime::methods_grammar::grammar_dynvar_env_keys(name) {
                        self.env.insert(key, value.clone());
                    }
                }
                for name in declared_dynamic_keys {
                    // An uninitialized `:my $*x;` reads as the `Any` type
                    // object but may have no env entry yet; it is still
                    // recorded, so a later code block's write to it is
                    // harvested (`eval_regex_inline_code`) and travels to the
                    // sub-rules the rule calls (#13222).
                    let value = self
                        .env
                        .get(&name)
                        .cloned()
                        .unwrap_or_else(|| Value::package(crate::sym!("Any")));
                    new_caps.regex_vars_mut().insert(name, value);
                }
                return Some((pos, new_caps));
            }
            // The initializer may reference the regex's own
            // in-progress match state — `:my $c = ~$0;` needs `$0`
            // bound to the capture matched so far, exactly like a
            // plain `{ … }` code block sees it. Install those
            // bindings around both evaluation paths below (they are
            // restored just before this function returns).
            let capture_env = crate::runtime::regex::regex_eval::regex_capture_bindings(current_caps, chars, pos);
            let mut capture_saved: Vec<(String, Option<Value>)> = Vec::new();
            for (k, v) in &capture_env {
                capture_saved.push((k.clone(), self.env.get(k).cloned()));
                self.env.insert(k.clone(), v.clone());
            }
            // Evaluate each non-dynamic declaration here, with the
            // lexicals declared before it installed around the call so
            // a later one can read — and dispatch on — an earlier one
            // (`:my @segs = $req.path-segments;`, Cro's route matcher).
            // Dynamics (`:my %*PLAYED = ()`) and any other statement
            // shape run together below over an isolated copy of the
            // env, and are harvested by an env diff.
            let mut scratch_stmts: Vec<Stmt> = Vec::new();
            // The code of what is declared by running all the clause at once:
            // its routines, and the variables of a `my (&x, $y)`.
            let mut declared: Vec<Expr> = Vec::new();
            for stmt in stmts.iter() {
                if let Stmt::DestructureGroup(parts) = stmt {
                    let variables: Vec<Expr> = parts
                        .iter()
                        .filter_map(|part| match part {
                            Stmt::VarDecl { name, .. } if !name.starts_with("@__") => {
                                Some(variable_read(name))
                            }
                            _ => None,
                        })
                        .collect();
                    if variables.iter().any(|v| matches!(v, Expr::CodeVar(_))) {
                        declared.extend(variables);
                        continue;
                    }
                }
                if let Stmt::SubDecl {
                    name,
                    name_expr: None,
                    ..
                }
                | Stmt::ProtoDecl { name, .. } = stmt
                {
                    if !declared.iter().any(|v| matches!(v, Expr::CodeVar(n) if name.with_str(|s| s == n))) {
                        declared.push(Expr::CodeVar(name.resolve()));
                    }
                    continue;
                }
                let Stmt::VarDecl {
                    name,
                    expr,
                    type_constraint,
                    is_our,
                    has_initializer,
                    ..
                } = stmt
                else {
                    scratch_stmts.push(stmt.clone());
                    continue;
                };
                // A bare `:my $x;` re-run by a later iteration of a quantified
                // group is declared once per rule invocation: it keeps the
                // value it already holds (#13255). An initializer re-runs.
                if !*is_our
                    && current_caps.regex_vars().contains_key(name)
                    && !*has_initializer
                {
                    continue;
                }
                if name.trim_start_matches(['@', '%']).starts_with('*') || name == "_" {
                    scratch_stmts.push(stmt.clone());
                    continue;
                }
                let v = if *is_our {
                    // `:our $var = ...;` is a real package-scoped
                    // declaration, not merely a regex-local lexical
                    // like `:my`/`:constant`/`:temp`/`:let`. Run the
                    // WHOLE statement (not just its RHS expr) through
                    // the normal `our` compile path
                    // (`Compiler::qualify_variable_name` /
                    // `OpCode::DeclareOurScalar`) so it writes through
                    // to the package's `our`-scoped storage exactly
                    // like a plain (non-regex) `our $var = ...;`
                    // would — see
                    // todo/tickets/regex-our-declarator-writeback-missing.md.
                    // `eval_block_value` runs on `self` (the real
                    // interpreter), so a method-calling initializer
                    // still dispatches correctly, same as the
                    // plain-expr branch below.
                    let run = std::slice::from_ref(stmt);
                    self.regex_declaration_value(run, Some(name), current_caps, &mut new_caps)
                } else if !*has_initializer && !name.starts_with(['@', '%', '&']) {
                    // An unset scalar holds what its declaration gives it
                    // (`Int` for `:my Int $x;`).
                    let outer = self.env.get(name).cloned();
                    let run = std::slice::from_ref(stmt);
                    let v =
                        self.regex_declaration_value(run, Some(name), current_caps, &mut new_caps);
                    match outer {
                        Some(outer) => self.env.insert(name.clone(), outer),
                        None => self.env.remove(name),
                    };
                    v
                } else {
                    let unset_scalar = !*has_initializer && !name.starts_with(['@', '%', '&']);
                    let run = if unset_scalar && type_constraint.is_some() {
                        // The value is the type's: read it off the variable.
                        vec![stmt.clone(), Stmt::Expr(Expr::Var(name.clone()))]
                    } else {
                        vec![Stmt::Expr(expr.clone())]
                    };
                    let v = self.regex_declaration_value(&run, None, current_caps, &mut new_caps);
                    if unset_scalar && type_constraint.is_none() && v.is_nil() {
                        Value::package(crate::sym!("Any"))
                    } else
                    // An unset `&x` is the type its values have, which an
                    // assignment replaces.
                    if !*has_initializer && name.starts_with('&') {
                        Value::package(crate::sym!("Callable"))
                    } else
                    // `:my @segs = LIST` is an Array assignment: a List that
                    // reifies as it is read (`.map(...).list`, #21063) is read
                    // whole and copied into a fresh Array whose elements the
                    // regex's code blocks may assign (`.=Int with @segs[3]`,
                    // Cro's route matcher).
                    if *has_initializer && name.starts_with(['@', '%']) {
                        self.regex_decl_aggregate_value(name, v)
                    } else {
                        v
                    }
                };
                new_caps.regex_vars_mut().insert(name.clone(), v);
            }
            // A routine is kept as the code object `&name` reads, like a
            // `:my &name`: its registration ends with the block that ran it.
            if !declared.is_empty() {
                let names: Vec<String> = declared.iter().filter_map(variable_key).collect();
                let mut run = stmts.to_vec();
                run.push(Stmt::Expr(Expr::ArrayLiteral(declared)));
                let values = self.regex_declaration_value(&run, None, current_caps, &mut new_caps);
                let values = values.as_list_items().unwrap_or_default();
                for (name, value) in names.into_iter().zip(values.iter()) {
                    new_caps
                        .regex_vars_mut()
                        .insert(name, value.clone().into_deref());
                }
            }
            if scratch_stmts.is_empty() {
                for (k, orig) in capture_saved {
                    match orig {
                        Some(prev) => self.env.insert(k, prev),
                        None => self.env.remove(&k),
                    };
                }
                return Some((pos, new_caps));
            }
            let mut env = self.env.clone();
            for (k, v) in current_caps
                .regex_vars()
                .iter()
                .chain(new_caps.regex_vars())
            {
                env.insert(k.clone(), v.clone());
            }
            // What a declaration stores by name must not reach the cell of
            // an enclosing variable called so.
            super::regex_eval::for_each_declared_variable(&scratch_stmts, &mut |name| {
                env.remove(&name);
            });
            // Run over an isolated copy of the env; what the
            // declarations wrote is read back out of it before it is
            // restored.
            let after = self.run_regex_sub_eval(env, None, |interp| {
                let _ = interp.eval_pattern_declarations(&scratch_stmts, None);
                interp.env.clone()
            });
            for (k, v) in &after {
                // The topic is not a `:my` declaration — the isolated
                // run leaves `$_` holding the declaration's value, and
                // recording it would let a later code block / assertion
                // (which installs `regex_vars` into its env) see that stale
                // value as `$_` instead of the real topic.
                if k.as_str() == "_" {
                    continue;
                }
                if !self.env.contains_key_sym(*k) || self.env.get_sym(*k) != Some(v) {
                    new_caps.regex_vars_mut().insert(k.resolve(), v.clone());
                }
            }
            // The env diff above only sees a *change*. The isolated env is
            // cloned from this one, so a declaration whose write reached
            // the shared storage compares equal and is missed — which left
            // the lexical out of `regex_vars` entirely. It then only worked
            // for blocks that run inline (they read the write from `env`);
            // a `make`-bearing block, which runs on the reduce walk long
            // after that write is gone, saw nothing. Record what the
            // declaration itself introduced, by name.
            for stmt in stmts.iter() {
                let Stmt::VarDecl { name, .. } = stmt else {
                    continue;
                };
                if name == "_" || new_caps.regex_vars().contains_key(name) {
                    continue;
                }
                if let Some(v) = after.get(name) {
                    new_caps.regex_vars_mut().insert(name.clone(), v.clone());
                }
            }
            for (k, orig) in capture_saved {
                match orig {
                    Some(prev) => self.env.insert(k, prev),
                    None => self.env.remove(&k),
                };
            }
            return Some((pos, new_caps));
        }
        Some((pos, RegexCaptures::default()))
    }

    /// Run one `<{ code }>` closure interpolation at `pos` and answer the
    /// pattern its result is matched as.
    // Cost: O(n) for the subject text handed to the code, plus one run of the
    // code and the parse of its result, n = the subject's chars.
    pub(super) fn regex_closure_interp_parsed(
        &mut self,
        code: &str,
        body: Option<&std::sync::Arc<Vec<crate::ast::Stmt>>>,
        chars: &[char],
        pos: usize,
        current_caps: &RegexCaptures,
        case: InterpCallCase,
    ) -> Option<std::sync::Arc<RegexPattern>> {
        let (parsed, scope) =
            self.assertion_value_pattern(code, body, chars, pos, current_caps, case)?;
        Some(super::regex_code_interp::scoped_interpolation(parsed, scope))
    }

    /// The pattern of the value a `<name=$var>` / `<name={ code }>` /
    /// `<name=$(code)>` / `<name=@(code)>` call (`spec`) matches at `pos`, and
    /// the scope a `Regex` value closed over.
    // Cost: one run of the code, plus the parse of its result (cached by
    // source).
    pub(super) fn aliased_value_pattern(
        &mut self,
        spec: &super::regex_helpers::NamedRegexLookupSpec,
        chars: &[char],
        pos: usize,
        current_caps: &RegexCaptures,
        ignore_case: bool,
    ) -> Option<(std::sync::Arc<RegexPattern>, Option<std::sync::Arc<crate::value::ValueMap>>)> {
        // The value depends on the live scope, which no memo key carries.
        super::regex_arg_purity::note_opaque_read();
        let code = spec
            .lookup_name
            .strip_prefix('{')
            .and_then(|code| code.strip_suffix('}'))
            .unwrap_or(&spec.lookup_name);
        let case = InterpCallCase {
            ignore_case,
            ..spec.alias_case.unwrap_or_default()
        };
        self.assertion_value_pattern(code, None, chars, pos, current_caps, case)
    }

    /// The pattern of the value of `code`, run at `pos`, in an assertion, and
    /// the scope a `Regex` value closed over.
    // Cost: O(n), n = the length of the subject, plus one run of the code and
    // the parse of its result (cached by source).
    fn assertion_value_pattern(
        &mut self,
        code: &str,
        body: Option<&std::sync::Arc<Vec<crate::ast::Stmt>>>,
        chars: &[char],
        pos: usize,
        current_caps: &RegexCaptures,
        case: InterpCallCase,
    ) -> Option<(std::sync::Arc<RegexPattern>, Option<std::sync::Arc<crate::value::ValueMap>>)> {
        let target: String = chars.iter().collect();
        let matched_so_far: String = chars[current_caps.inline_match_from().min(chars.len())..pos]
            .iter()
            .collect();
        let (source, scope) = self.eval_regex_closure_interpolation(
            code,
            body,
            current_caps,
            &target,
            &matched_so_far,
            case,
        )?;
        let parsed = self.with_object_texts(|me| me.parse_regex(&source))?;
        Some((parsed, scope))
    }

    /// [`Self::regex_closure_interp_parsed`] matched here, for the matchers
    /// that take one end of a leaf atom. Rakudo gives the interpolated pattern
    /// a match of its own: its captures are discarded.
    // Cost: that of the parse, plus the match of the pattern.
    pub(super) fn regex_closure_interp_atom(
        &mut self,
        code: &str,
        body: Option<&std::sync::Arc<Vec<crate::ast::Stmt>>>,
        chars: &[char],
        pos: usize,
        current_caps: &RegexCaptures,
        case: InterpCallCase,
    ) -> Option<(usize, RegexCaptures)> {
        let parsed =
            self.regex_closure_interp_parsed(code, body, chars, pos, current_caps, case)?;
        let pkg = self.current_package_sym();
        self.regex_match_end_from_caps_in_pkg(&parsed, chars, pos, pkg)
            .map(|(end, _)| (end, RegexCaptures::default()))
    }
}

/// Whether a regex code block reads `self`: by name, or through an attribute
/// twigil (`$!n`, `@.list`), which resolves against `self`. `$!` alone is the
/// error variable, so a twigil counts only before an identifier.
// Cost: O(n), n = the code's length.
pub(in crate::runtime) fn code_needs_self(code: &str) -> bool {
    if code.contains("self") {
        return true;
    }
    let bytes = code.as_bytes();
    bytes.windows(3).any(|w| {
        matches!(w[0], b'$' | b'@' | b'%' | b'&')
            && matches!(w[1], b'!' | b'.')
            && (w[2].is_ascii_alphabetic() || w[2] == b'_')
    })
}

thread_local! {
    /// The shared delta when no match or lexical writes were produced.
    static CODE_RAN_ONLY: std::sync::Arc<crate::value::regex_caps::RegexVarMap> =
        std::sync::Arc::new(
            [(super::regex_eval::CODE_RAN_VAR.to_string(), Value::NIL)]
                .into_iter()
                .collect(),
        );
}

/// The capture delta of a code block that ran: the in-regex lexicals it wrote
/// plus the match it published under `CODE_RAN_VAR`.
// Cost: O(w), w = the lexicals written; O(1) when none.
fn code_ran_delta(writes: crate::value::ValueMap, published_match: Option<Value>) -> RegexCaptures {
    let mut caps = RegexCaptures::default();
    if writes.is_empty() && published_match.is_none() {
        caps.set_regex_vars_shared(Some(CODE_RAN_ONLY.with(std::sync::Arc::clone)));
    } else {
        caps.extend_regex_vars(writes);
        caps.extend_regex_vars([(
            super::regex_eval::CODE_RAN_VAR.to_string(),
            published_match.unwrap_or(Value::NIL),
        )]);
    }
    caps
}
