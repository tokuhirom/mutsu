//! Token/rule methods as first-class callables, plus custom-HOW subrule
//! dispatch (the Metamodel::GrammarHOW `find_method` protocol).
//!
//! `Grammar.^find_method("tok")` returns a `Routine { is_regex: true }` stub.
//! Calling that stub with a Match cursor as the first argument must actually
//! RUN the token at the cursor position (rakudo: regex methods take a cursor
//! invocant and return a new cursor). This is what lets a custom grammar HOW's
//! `find_method` wrap token dispatch in a profiling closure that itself calls
//! `$meth($cursor)` (roast integration/advent2011-day07.t).

use std::cell::{Cell, RefCell};

use super::super::*;
use super::regex_helpers::{CODE_ATOMS_INERT, LTM_DECLARATIVE_MODE, NamedRegexLookupSpec};

pub(crate) type WrappedParseCall<'a> = (
    crate::runtime::GrammarParse,
    &'a [Value],
    Option<(usize, bool)>,
);

/// What the innermost `callsame` of a wrapped token's chain runs.
pub(crate) enum TokenWrapTerminal<'a> {
    /// The token body, at the cursor the wrapper was given.
    Body,
    /// The `.parse`/`.subparse` call that entered a wrapped start rule, once
    /// more without the wrap check (`methods_grammar_wrapped_start`).
    Parse(WrappedParseCall<'a>),
}

/// The inner regex captures of the most recent token-method call
/// (`run_token_method_at`), identified by (pkg, name, from, to) in the
/// original string. The custom-HOW subrule hook uses this to rebuild the full
/// capture structure from the Match a `find_method` wrapper returned — the
/// Match value itself does not carry `RegexCaptures`.
struct TokenMethodMatch {
    pkg: String,
    name: String,
    from: usize,
    to: usize,
    caps: RegexCaptures,
}

thread_local! {
    /// `(name, from, to)` of the most recent token-method call that matched,
    /// kept apart from `LAST_TOKEN_METHOD_MATCH` because that slot is
    /// consumed (`take`n) by the custom-HOW hooks. A method-shaped start rule
    /// (`method TOP { self.rule }`) reads this to learn which rule produced
    /// the Match it returned, so that rule's action fires.
    static LAST_TOKEN_DELEGATE: RefCell<Option<(String, usize, usize)>> =
        const { RefCell::new(None) };
    static LAST_TOKEN_METHOD_MATCH: RefCell<Option<TokenMethodMatch>> =
        const { RefCell::new(None) };
}

/// Record that the token method `name` just matched `from..to`.
pub(crate) fn record_token_delegate(name: &str, from: usize, to: usize) {
    LAST_TOKEN_DELEGATE.with(|slot| *slot.borrow_mut() = Some((name.to_string(), from, to)));
}

/// Leave the captures of the rule a `subparse` instance call just ran, for a
/// regex atom that called a user method delegating to it (#17179). A rule
/// called by its qualified name (`self.G::a`) goes by its own.
pub(crate) fn stash_delegate_caps(name: &str, pkg: &str, from: usize, to: usize, caps: RegexCaptures) {
    LAST_TOKEN_METHOD_MATCH.with(|slot| {
        *slot.borrow_mut() = Some(TokenMethodMatch {
            pkg: pkg.to_string(),
            name: crate::qualified::last_segment(Symbol::intern(name)).to_string(),
            from,
            to,
            caps,
        });
    });
}

/// The captures [`stash_delegate_caps`] left for the rule `name` over `from..to`.
pub(crate) fn take_delegate_caps(name: &str, from: usize, to: usize) -> Option<RegexCaptures> {
    LAST_TOKEN_METHOD_MATCH
        .with(|slot| slot.borrow_mut().take())
        .filter(|t| t.name == name && t.from == from && t.to == to)
        .map(|t| t.caps)
}

/// Forget the delegate recorded by an earlier token-method call.
pub(crate) fn clear_last_token_delegate() {
    LAST_TOKEN_DELEGATE.with(|slot| slot.borrow_mut().take());
}

/// The name of the last token method that matched exactly `from..to`, if any.
pub(crate) fn last_token_delegate_for(from: usize, to: usize) -> Option<String> {
    LAST_TOKEN_DELEGATE.with(|slot| match &*slot.borrow() {
        Some((name, f, t)) if *f == from && *t == to => Some(name.clone()),
        _ => None,
    })
}

impl Interpreter {
    /// Call a grammar token/rule as a method value: `$meth($cursor, |args)`.
    /// Returns `None` when this Routine does not name a token in `pkg` (the
    /// caller falls through to regular Routine dispatch), `Some(Ok(Match))`
    /// when the token matched at the cursor position, and `Some(Ok(Nil))` on
    /// no match.
    pub(crate) fn try_call_token_method_value(
        &mut self,
        pkg: Symbol,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if crate::qualified::is_global_package(pkg) {
            return None;
        }
        if self.resolve_token_defs_in_pkg(name, pkg).is_empty() {
            return None;
        }
        // Cursor: a Match instance (orig + to = current position) or a plain Str.
        let (text, pos) = match args.first() {
            Some(m) if m.is_match_instance() => {
                // A cursor that has not started matching (`!cursor_init`'s
                // `:c`, marked by `$!from == -1`) means SCAN forward from its
                // position rather than anchor at it -- rakudo's own
                // discriminator, and the only case where a token method call
                // is not anchored. See `regex_cursor`.
                if let Some((orig, start, false)) = crate::runtime::regex::regex_cursor::cursor_call_position(m) {
                    return Some(self.run_token_method_scanning(
                        pkg,
                        name,
                        &args[1..],
                        &orig,
                        start,
                    ));
                }
                let orig = m.match_orig().map(|v| v.to_string_value())?;
                let to = m.match_to().filter(|t| *t >= 0).unwrap_or(0) as usize;
                (orig, to)
            }
            Some(v) if matches!(v.view(), ValueView::Str(_)) => (v.to_string_value(), 0usize),
            _ => return None,
        };
        Some(self.run_token_method_at(pkg, name, &args[1..], &text, pos))
    }

    /// A token method called on a not-yet-started cursor: try `run_token_method_at`
    /// at each position from `start` on, returning the first cursor that
    /// matched, and a failed cursor if none did. This is the scanning half of
    /// the cursor protocol (#7883); the anchored half is `run_token_method_at`
    /// itself.
    fn run_token_method_scanning(
        &mut self,
        pkg: Symbol,
        name: &str,
        extra_args: &[Value],
        text: &str,
        start: usize,
    ) -> Result<Value, RuntimeError> {
        let len = text.chars().count();
        for pos in start..=len {
            let m = self.run_token_method_at(pkg, name, extra_args, text, pos)?;
            if m.is_match_instance() {
                return Ok(m);
            }
        }
        Ok(crate::runtime::regex::regex_cursor::cursor_failure(pkg.as_str(), text, start))
    }

    /// Run token `pkg::name` anchored at char position `pos` of `text` and
    /// build a Match value (from = pos). Publishes the inner `RegexCaptures`
    /// to the thread-local side channel for the custom-HOW subrule hook.
    fn run_token_method_at(
        &mut self,
        pkg: Symbol,
        name: &str,
        extra_args: &[Value],
        text: &str,
        pos: usize,
    ) -> Result<Value, RuntimeError> {
        // `Grammar.^find_method($name).wrap(...)` returns a Regex object for a
        // token/rule/regex. The regex engine normally evaluates token bodies
        // directly, so ordinary method-wrap dispatch would never see that
        // call. Re-enter the wrapper chain through the same `callsame` frame
        // used for wrapped subs, with a synthetic callable whose terminal
        // invokes this token at the current cursor.
        if let Some(chain) = self.token_method_wrap_chain(pkg.as_str(), name) {
            let target = MatchTarget::new(text);
            let result =
                self.call_wrapped_token_method(pkg, name, extra_args, target, pos, &chain)?;
            return Ok(failed_cursor_as_nil(result));
        }

        self.run_token_method_at_unwrapped(pkg, name, extra_args, text, pos)
    }

    pub(crate) fn token_method_wrap_chain(
        &self,
        receiver_pkg: &str,
        name: &str,
    ) -> Option<Vec<(u64, Value)>> {
        // The regex engine asks this for every named atom and `<.ws>` it
        // visits, and the walk below clones the receiver's whole MRO into
        // `String`s plus two more per owner for the registry key. With no
        // method wrap installed anywhere (the overwhelmingly common case)
        // the answer is known without any of that: bail on the empty table.
        if !self.types.has_any_wrap_chains() {
            return None;
        }
        // A wrapper is user code. The LTM prefix measurement and the
        // failure-position probe are side-effect-free passes (ADR-0009) that
        // re-walk the pattern purely to measure it; Rakudo's NFA measures a
        // wrapped token by its own body and never enters the wrapper. Running
        // the wrapper there made each match of `<word>` call it twice (#9151).
        if LTM_DECLARATIVE_MODE.with(Cell::get) || CODE_ATOMS_INERT.with(Cell::get) {
            return None;
        }
        if let Some(chain) = self
                .types.mro_readonly(receiver_pkg)
                .into_iter()
                .find_map(|owner| self.types.get_method_wrap_chain(&owner, name, 0))
        {
            return Some(chain);
        }
        self.lexical_token_wrap_chain(receiver_pkg, name)
    }

    /// The wrap chain of the lexical token `&name` a `<name>` call reaches:
    /// a mainline `my token` `.wrap`ped where it was declared, or one a
    /// module exported in its wrapped form (Regex::FuzzyToken's `&fuzzy`).
    /// `&name.wrap` files the chain under the package the token was declared
    /// in (`routine_handle_wrap`), which the receiver grammar's MRO does not
    /// reach; the call runs through those wrappers as rakudo's does.
    // Cost: one env probe of `&name`; for a name some token was wrapped under
    // also its (memoized) resolution from `pkg`.
    fn lexical_token_wrap_chain(&self, pkg: &str, name: &str) -> Option<Vec<(u64, Value)>> {
        if name.is_empty()
            || name.starts_with(['&', '.', ':', '{', '@'])
        {
            return None;
        }
        // A block's `my regex g` is called by the name it is held under, and
        // wrapped as `&g`.
        if let Some((package, rule)) = super::regex_held_rules::rule_of_held_key(name) {
            return match self.env.get(&format!("&{rule}")) {
                Some(local) => self.wrap_chain_of_regex(&local.clone().into_deref()),
                None => self.types.get_method_wrap_chain(package, rule, 0),
            };
        }
        // `<&$r>` calls the regex a scalar holds.
        if let Some(scalar) = name.strip_prefix('$') {
            return self.wrap_chain_of_regex(&self.env.get(scalar)?.clone().into_deref());
        }
        // An imported `&name` is a binding of the caller's scope, and so is a
        // `my &name` holding a regex of another name.
        if let Some(local) = self.env.get(&format!("&{name}")) {
            return self.wrap_chain_of_regex(&local.clone().into_deref());
        }
        if !self.types.registry().method_name_ever_wrapped(name) {
            return None;
        }
        // A mainline `my token` lives in a slot the match's env does not
        // carry, but the call resolves to it in GLOBAL.
        let global = crate::symbol::wk::global_package();
        let reached = self
            .resolve_token_patterns_static_in_pkg(name, Symbol::intern(pkg))
            .first()
            .map(|(_, _, owner, _)| *owner);
        if reached == Some(global)
            && let Some(chain) = self.types.get_method_wrap_chain(global.as_str(), name, 0)
        {
            return Some(chain);
        }
        // A class's `my regex`, or one a method of it declares, that a regex
        // literal of the running method calls: its `&name` answers the class
        // as its package, and the chain is filed there (#24241).
        let defs = self.resolve_token_defs(name)?;
        let owner = crate::runtime::lexical_tokens::rule_declaring_package(defs.first()?);
        if owner == global || reached.is_some_and(|r| r != global && r != owner) {
            return None;
        }
        self.types.get_method_wrap_chain(owner.as_str(), name, 0)
    }


    /// The wrappers of the regex value `regex`.
    // Cost: as `regex_value_wrap_chain`.
    fn wrap_chain_of_regex(&self, regex: &Value) -> Option<Vec<(u64, Value)>> {
        Some(self.regex_value_wrap_chain(regex)?.2)
    }

    /// The pattern of the lexical token `&name` in scope, instantiated with
    /// `args`, when the binding holds a token's captured Regex, with the
    /// lexicals that Regex closed over.
    // Cost: one env probe, plus the instantiation.
    fn lexical_token_value_pattern(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<(String, Option<std::sync::Arc<crate::value::ValueMap>>)> {
        let local = match name.strip_prefix('$') {
            Some(scalar) => self.env.get(scalar)?,
            None => self.env.get(&format!("&{name}"))?,
        }
        .clone()
        .into_deref()
        .without_regex_roles();
        let regex = match local.view() {
            ValueView::Routine {
                is_regex: true,
                captured_regex: Some(regex),
                ..
            } => (**regex).clone(),
            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) => local,
            _ => return None,
        };
        let pattern = self.instantiate_regex_value_with_args(&regex, args)?;
        Some((pattern, regex.regex_closure_scope()))
    }

    pub(super) fn token_method_has_wrap_chain(&self, receiver_pkg: &str, name: &str) -> bool {
        self.token_method_wrap_chain(receiver_pkg, name).is_some()
    }

    fn call_wrapped_token_method(
        &mut self,
        pkg: Symbol,
        name: &str,
        extra_args: &[Value],
        target: MatchTarget,
        pos: usize,
        chain: &[(u64, Value)],
    ) -> Result<Value, RuntimeError> {
        let mut call_args = vec![token_wrap_cursor_on(target, pos)];
        call_args.extend(extra_args.iter().cloned());
        self.call_wrapped_token_method_with_terminal(pkg, name, call_args, chain, TokenWrapTerminal::Body)
    }






    /// Dispatch a token's `.wrap` chain with `call_args` (a cursor, then the
    /// token's own arguments). The innermost `callsame` runs `terminal`.
    pub(crate) fn call_wrapped_token_method_with_terminal(
        &mut self,
        pkg: Symbol,
        name: &str,
        call_args: Vec<Value>,
        chain: &[(u64, Value)],
        terminal: TokenWrapTerminal<'_>,
    ) -> Result<Value, RuntimeError> {
        if chain.is_empty() {
            return Err(RuntimeError::new(
                "Cannot dispatch an empty token method wrap chain",
            ));
        }

        let mut original_env = crate::env::Env::new();
        original_env.insert(
            "__mutsu_token_method_wrapper_package".to_string(),
            Value::str(pkg.to_string()),
        );
        original_env.insert(
            "__mutsu_token_method_wrapper_name".to_string(),
            Value::str(name.to_string()),
        );
        if let TokenWrapTerminal::Parse((method, parse_args, cp_position)) = terminal {
            original_env.insert(
                "__mutsu_token_method_wrapper_parse_method".to_string(),
                Value::str(method.name().to_string()),
            );
            original_env.insert(
                "__mutsu_token_method_wrapper_parse_args".to_string(),
                match cp_position {
                    Some((position, anchored)) => {
                        let mut named = crate::value::ValueMap::default();
                        named.insert("cp-position".to_string(), Value::int(position as i64));
                        named.insert(
                            "anchored".to_string(),
                            if anchored { Value::TRUE } else { Value::FALSE },
                        );
                        Value::capture(parse_args.to_vec(), named)
                    }
                    None => Value::real_array(parse_args.to_vec()),
                },
            );
        }
        self.run_token_wrap_chain(pkg, name, call_args, chain, original_env)
    }

    /// Call the outermost wrapper of `chain` with `call_args`. The innermost
    /// `callsame` reaches a synthetic terminal whose `terminal_env` says what
    /// it runs (`call_sub_value`).
    // Cost: O(w), w = wrappers, plus their bodies.
    pub(super) fn run_token_wrap_chain(
        &mut self,
        pkg: Symbol,
        name: &str,
        call_args: Vec<Value>,
        chain: &[(u64, Value)],
        terminal_env: crate::env::Env,
    ) -> Result<Value, RuntimeError> {
        let original = Value::make_sub(
            pkg,
            Symbol::intern(name),
            crate::value::empty_params(),
            crate::value::empty_param_defs(),
            Vec::new(),
            false,
            terminal_env,
        );
        let original_id = original
            .as_sub()
            .map(|data| data.id)
            .ok_or_else(|| RuntimeError::new("Synthetic token wrapper terminal is not a Sub"))?;
        let mut remaining = Vec::with_capacity(chain.len());
        for i in (0..chain.len() - 1).rev() {
            remaining.push(chain[i].1.clone());
        }
        remaining.push(original);
        let outermost = chain
            .last()
            .map(|(_, value)| value.clone())
            .ok_or_else(|| RuntimeError::new("Cannot dispatch an empty token method wrap chain"))?;
        self.dispatch.push_wrap_dispatch_frame(super::super::WrapDispatchFrame {
            sub_id: original_id,
            remaining,
            args: call_args.clone(),
            arg_sources: None,
            dispatch_token: 0,
        });
        let result = self.call_sub_value(outermost, call_args);
        self.dispatch.pop_wrap_dispatch_frame();
        result
    }

    /// Run the token body without consulting a `.wrap()` chain. The synthetic
    /// terminal used by `run_token_method_at` calls this after `callsame` has
    /// advanced through the wrapper frame.
    pub(crate) fn run_token_method_at_unwrapped(
        &mut self,
        pkg: Symbol,
        name: &str,
        extra_args: &[Value],
        text: &str,
        pos: usize,
    ) -> Result<Value, RuntimeError> {
        self.run_token_method_on_target(pkg, name, extra_args, MatchTarget::new(text), pos)
    }

    /// [`Self::run_token_method_at_unwrapped`] against a subject the caller
    /// already holds (a wrapper's cursor), so every level of a wrapped
    /// recursion matches against one target and its Matches share it.
    pub(crate) fn run_token_method_on_target(
        &mut self,
        pkg: Symbol,
        name: &str,
        extra_args: &[Value],
        target: MatchTarget,
        pos: usize,
    ) -> Result<Value, RuntimeError> {
        let tail = target.span_str(pos, target.chars().len());
        let saved_pkg = self.current_package();
        let saved_topic = self.env.get("_").cloned();
        self.set_current_package(pkg.to_string());
        self.env.insert("_".to_string(), Value::str(tail.clone()));
        let pattern_res = self.eval_token_call_values(name, extra_args, true);
        self.set_current_package(saved_pkg);
        match saved_topic {
            Some(t) => {
                self.env.insert("_".to_string(), t);
            }
            None => {
                self.env.remove("_");
            }
        }
        let (pattern, closure_scope) = match pattern_res? {
            Some(pattern) => (pattern, None),
            // A lexical token no package registers (a `my token` whose body
            // closes over its scope's routines, exported wrapped by
            // Regex::FuzzyToken): the wrapper's `callsame` runs the `&name`
            // value the call reached, with the lexicals it closed over bound
            // for its code blocks.
            None => match self.lexical_token_value_pattern(name, extra_args) {
                Some(found) => found,
                None => return Ok(Value::NIL),
            },
        };
        let Some(parsed) = self.with_object_texts(|me| me.parse_regex(&pattern)) else {
            return Ok(Value::NIL);
        };
        let saved_scope = closure_scope.and_then(|scope| self.install_regex_closure_scope_map(&scope));
        let saved_slurpy = self.install_terminal_slurpy_window(name, extra_args);
        let result = self.match_token_method_on_target(pkg, name, &parsed, target, pos);
        if let Some(saved) = saved_slurpy {
            self.restore_subrule_dynamic_params(saved);
        }
        if let Some(saved) = saved_scope {
            self.restore_subrule_dynamic_params(saved);
        }
        result
    }

    /// Bind a slurpy array parameter whose arguments hold an opaque value
    /// (`opaque_slurpy_bindings`) for the terminal's match: the rendered
    /// pattern's code blocks read it at match time. The token is the one the
    /// render resolved: a registered `name`, else the lexical `&name` value.
    // Cost: O(1) without arguments; else one token resolution and O(a) in the
    // arguments' elements.
    fn install_terminal_slurpy_window(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<super::regex_dynparams::SavedDynParams> {
        let window = &super::regex_dynparams::ANY_DYNAMIC_TOKEN_PARAM;
        if args.is_empty() && !window.load(std::sync::atomic::Ordering::Relaxed) {
            return None;
        }
        let bindings_of = |params: &[ParamDef]| {
            let mut bindings = super::regex_dynparams::opaque_slurpy_bindings(params, args);
            bindings.extend(super::regex_rule_nameds::slurpy_hash_binding(params, args));
            bindings
        };
        let bindings = match self.resolve_token_defs(name) {
            Some(defs) => defs
                .first()
                .map(|def| bindings_of(&def.param_defs))
                .unwrap_or_default(),
            None => {
                let local = self.env.get(&format!("&{name}"))?.clone();
                let local = local.into_deref().without_regex_roles();
                let ValueView::Routine {
                    captured_regex: Some(regex),
                    ..
                } = local.view()
                else {
                    return None;
                };
                let signature = regex.regex_signature()?;
                bindings_of(&signature)
            }
        };
        if bindings.is_empty() {
            return None;
        }
        let mut saved = Vec::with_capacity(bindings.len());
        for (key, value) in bindings {
            saved.push((key.clone(), self.env.get(&key).cloned()));
            self.env.insert(key, value);
        }
        Some(saved)
    }

    /// [`Self::run_token_method_on_target`]'s match of the rendered pattern.
    fn match_token_method_on_target(
        &mut self,
        pkg: Symbol,
        name: &str,
        parsed: &RegexPattern,
        target: MatchTarget,
        pos: usize,
    ) -> Result<Value, RuntimeError> {
        // Matched against the whole subject from `pos` (ADR-0016 P1), so the
        // captures this publishes are already in absolute coordinates.
        let _target_scope = super::regex_helpers::MatchTargetScope::enter(target.clone());
        // A token/rule is a named grammar routine for backtrace purposes even
        // though its body is evaluated through the regex engine rather than
        // ordinary method dispatch. Keep that frame live while matching so a
        // hidden wrapper can identify the rule that called it (`TOP`, in
        // Grammar::PrettyErrors).
        let def_file = self.rule_def_file_cached(pkg, Symbol::intern(name));
        self.push_regex_routine(
            pkg,
            Symbol::intern(name),
            self.current_source_line(),
            self.executing_source_file_sym(),
            def_file,
        );
        let matches = self.regex_match_ends_from_caps_in_pkg(parsed, target.chars(), pos, pkg);
        // Matches come HIGHEST FIRST: the first entry is the token's best
        // (ratcheted) match, which is what a cursor method call returns.
        let Some((end, mut caps)) = matches.into_iter().next() else {
            self.routine_stack.pop();
            return Ok(Value::NIL);
        };
        self.routine_stack.pop();
        caps.set_target(Some(target.clone()));
        let m = Value::make_match_object_full(
            pos as i64,
            end as i64,
            &caps.positional,
            &caps.named,
            target,
        );
        LAST_TOKEN_DELEGATE.with(|slot| {
            *slot.borrow_mut() = Some((name.to_string(), pos, end));
        });
        LAST_TOKEN_METHOD_MATCH.with(|slot| {
            *slot.borrow_mut() = Some(TokenMethodMatch {
                pkg: pkg.to_string(),
                name: name.to_string(),
                from: pos,
                to: end,
                caps,
            });
        });
        Ok(m)
    }

    /// Run `pkg::name`'s `.wrap` chain at `pos` and read the token's end and
    /// captures back. `None`: `name` is not wrapped. `Some(None)`: wrapped and
    /// it did not match (or raised, recorded as the pending regex error).
    // Cost: O(m) for the caller package's MRO of m classes, plus the wrapped call.
    pub(super) fn run_wrapped_token_candidate(
        &mut self,
        name: &str,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
        arg_values: &[Value],
    ) -> Option<Option<(usize, RegexCaptures)>> {
        self.run_wrapped_token_call(name, chars, pos, pkg, arg_values)
            .map(|hit| hit.map(|(end, caps, _)| (end, caps)))
    }

    /// Whether the call `name` at `pos` is one of a wrapped regex of an
    /// interpolated list (`/ @(&g) /`) whose declarative prefix cannot match
    /// there: rakudo asks the list's NFA first, and calls only the regexes it
    /// lets through.
    // Cost: O(1) for any other name; else the parse of the regex (memoized by
    // source) and `ltm_prefix_len_at`.
    fn listed_regex_cannot_start(
        &mut self,
        name: &str,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
    ) -> bool {
        if !name.starts_with(super::regex_code_interp::LISTED_REGEX) {
            return false;
        }
        let Some((pattern, _)) = self.lexical_token_value_pattern(name, &[]) else {
            return false;
        };
        let Some(parsed) = self.parse_candidate_in_pkg(&pattern, pkg, pkg) else {
            return false;
        };
        self.ltm_prefix_len_at(&parsed, chars, pos, pkg) == (None, false)
    }

    /// [`Self::run_wrapped_token_candidate`], also handing back the Match the
    /// wrapper returned.
    // Cost: O(m) for the caller package's MRO of m classes, plus the wrapped call.
    fn run_wrapped_token_call(
        &mut self,
        name: &str,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
        arg_values: &[Value],
    ) -> Option<Option<(usize, RegexCaptures, Value)>> {
        let chain = self.token_method_wrap_chain(pkg.as_str(), name)?;
        if self.listed_regex_cannot_start(name, chars, pos, pkg) {
            return Some(None);
        }
        let target = wrapped_call_target(chars);
        LAST_TOKEN_METHOD_MATCH.with(|slot| slot.borrow_mut().take());
        let result = match self.call_wrapped_token_method(pkg, name, arg_values, target, pos, &chain)
        {
            Ok(result) => result,
            Err(error) => {
                crate::runtime::regex_parse::PENDING_REGEX_ERROR.with(|slot| {
                    *slot.borrow_mut() = Some(error);
                });
                return Some(None);
            }
        };
        let side = LAST_TOKEN_METHOD_MATCH.with(|slot| slot.borrow_mut().take());
        let to_abs = result
            .match_to()
            .or_else(|| {
                if let ValueView::Instance { attributes, .. } = result.view() {
                    attributes
                        .as_map()
                        .get(crate::sym!("to"))
                        .and_then(|value| value.as_int())
                } else {
                    None
                }
            })
            .filter(|&to| to >= pos as i64 && to <= chars.len() as i64)
            .map(|to| to as usize);
        let Some(to_abs) = to_abs else {
            return Some(None);
        };
        let inner_caps = match side {
            Some(token)
                if token.pkg == pkg.as_str()
                    && token.name == name
                    && token.from == pos
                    && token.to == to_abs =>
            {
                token.caps
            }
            _ => RegexCaptures {
                from: pos,
                to: to_abs,
                ..RegexCaptures::default()
            },
        };
        let mut inner_caps = inner_caps;
        // A wrapper that hands back its `callsame` Match with a role mixed in
        // (`$m but Fuzzy[...]`, Regex::FuzzyToken) returns a new object, of a
        // mixin class over the grammar: the caller files that one as
        // `$<rule>`, as rakudo does, so the role's methods read through the
        // capture.
        if let ValueView::Instance { class_name, .. } = result.view()
            && class_name.as_str().contains("+{")
        {
            inner_caps.rare_mut().returned_match = Some(result.clone());
        }
        Some(Some((to_abs, inner_caps, result)))
    }

    /// Whether `rule:sym<sym_key>` carries a `.wrap` chain (any spelling).
    // Cost: O(m) for the caller package's MRO of m classes.
    pub(super) fn proto_candidate_has_wrap_chain(
        &self,
        pkg: Symbol,
        rule: &str,
        sym_key: &str,
    ) -> bool {
        // No wrap anywhere answers every spelling (see `token_method_wrap_chain`)
        // without building the three names.
        if !self.types.has_any_wrap_chains() {
            return false;
        }
        Self::proto_candidate_spellings(rule, sym_key)
            .iter()
            .any(|name| self.token_method_has_wrap_chain(pkg.as_str(), name))
    }

    fn proto_candidate_spellings(rule: &str, sym_key: &str) -> [String; 3] {
        [
            format!("{rule}:sym<{sym_key}>"),
            format!("{rule}:sym\u{ab}{sym_key}\u{bb}"),
            format!("{rule}:{sym_key}"),
        ]
    }

    /// The wrapped form of a proto candidate (`token p:sym<a>`, `.wrap`ped
    /// through `^find_method`): its end and captures, or `None` when no wrapper
    /// is installed on that candidate.
    // Cost: O(m) for the caller package's MRO of m classes, plus the wrapped call.
    pub(super) fn run_wrapped_proto_candidate(
        &mut self,
        rule: &str,
        sym_key: &str,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
        arg_values: &[Value],
    ) -> Option<Option<(usize, RegexCaptures)>> {
        if !self.types.has_any_wrap_chains() {
            return None;
        }
        let spellings = Self::proto_candidate_spellings(rule, sym_key);
        spellings
            .iter()
            .find(|name| self.token_method_has_wrap_chain(pkg.as_str(), name))
            .and_then(|name| self.run_wrapped_token_candidate(name, chars, pos, pkg, arg_values))
    }

    /// Apply a `.wrap()` chain while a regex subrule is being matched. This is
    /// the regex-engine counterpart of `run_token_method_at`: the ordinary
    /// parser path evaluates token patterns directly instead of calling the
    /// first-class Regex value, so it needs to turn the wrapped token result
    /// back into the engine's `(end, captures)` representation here.
    pub(super) fn try_wrapped_token_subrule_dispatch(
        &mut self,
        spec: &NamedRegexLookupSpec,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
        arg_values: &[Value],
    ) -> Option<Vec<(usize, RegexCaptures)>> {
        let (to_abs, inner_caps, result) =
            match self.run_wrapped_token_call(&spec.lookup_name, chars, pos, pkg, arg_values)? {
                Some(hit) => hit,
                None => return Some(Vec::new()),
            };
        let sym = inner_caps.sym();
        let out =
            self.build_named_candidates_from_inner(vec![(to_abs, inner_caps)], pos, spec, sym);
        // The Match the wrapper returned is the one the caller files as
        // `$<rule>`, as in rakudo (#12918), whenever the filed node reads
        // exactly as it.
        let filed_under = spec
            .capture_sym
            .filter(|_| spec.capture_name.is_some())
            .or((!spec.silent).then_some(spec.lookup_sym));
        if let Some(node) = filed_under
            .and_then(|sym| out.first()?.1.named.get(&sym)?.nodes.last())
        {
            result.adopt_as_match_of(node);
        }
        Some(out)
    }

    /// Run a wrapped whitespace rule from the compact `WsRule` regex atom.
    /// `<.ws>` is lowered to that atom, so it bypasses the ordinary named
    /// subrule path even when the grammar supplied its own `ws` method.
    pub(super) fn try_wrapped_token_end(
        &mut self,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
        name: &str,
    ) -> Option<Option<usize>> {
        let chain = self.token_method_wrap_chain(pkg.as_str(), name)?;
        if self.listed_regex_cannot_start(name, chars, pos, pkg) {
            return Some(None);
        }
        let target = wrapped_call_target(chars);
        LAST_TOKEN_METHOD_MATCH.with(|slot| slot.borrow_mut().take());
        let result = match self.call_wrapped_token_method(pkg, name, &[], target, pos, &chain) {
            Ok(result) => result,
            Err(error) => {
                crate::runtime::regex_parse::PENDING_REGEX_ERROR.with(|slot| {
                    *slot.borrow_mut() = Some(error);
                });
                return Some(None);
            }
        };
        Some(
            result
                .match_to()
                .or_else(|| {
                    if let ValueView::Instance { attributes, .. } = result.view() {
                        attributes
                            .as_map()
                            .get(crate::sym!("to"))
                            .and_then(|value| value.as_int())
                    } else {
                        None
                    }
                })
                .filter(|&to| to >= pos as i64 && to <= chars.len() as i64)
                .map(|to| to as usize),
        )
    }

    /// Custom-HOW subrule dispatch: when the dispatch package was declared as
    /// a grammar under an EXPORTHOW metaclass with a user `find_method`, route
    /// the subrule `<name>` through it (Metamodel::GrammarHOW protocol): call
    /// `HOW.find_method(TypeObj, name)`; when it returns a wrapper CODE object
    /// (not the plain method), invoke the wrapper with a cursor at `pos` and
    /// convert the Match it returns back into an engine candidate.
    ///
    /// Returns `None` to fall through to the normal token path (no custom HOW,
    /// or `find_method` returned the method unwrapped), `Some(vec![])` for a
    /// dispatched non-match (or an error, published via PENDING_REGEX_ERROR),
    /// and `Some(vec![(end, caps)])` for a dispatched match.
    ///
    /// TODO: left-recursive rules bypass the LR seed-growing loop on this
    /// path; a left-recursive grammar under a profiling HOW would recurse.
    pub(super) fn try_custom_how_subrule_dispatch(
        &mut self,
        spec: &NamedRegexLookupSpec,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
        arg_values: &[Value],
    ) -> Option<Vec<(usize, RegexCaptures)>> {
        // The failure probe and the LTM measurement walk the rules for their
        // shape only: user wrapper code must not run (and count) there.
        if super::regex_helpers::CODE_ATOMS_INERT.get()
            || super::regex_helpers::LTM_DECLARATIVE_MODE.with(std::cell::Cell::get)
        {
            return None;
        }
        let how = self
            .types.registry()
            .grammar_custom_how
            .get(pkg.as_str())
            .cloned()?;
        if spec.lookup_name.is_empty()
            || crate::qualified::is_qualified(spec.lookup_sym)
            || !spec
                .lookup_name
                .chars()
                .all(|c| c.is_alphanumeric() || c == '_' || c == '-')
        {
            return None;
        }
        // User `find_method` / wrapper code runs in the grammar's package over
        // an isolated copy of the env (as `grammar_method_call` runs a grammar method).
        // Shared-cell values (module `our` vars) keep mutations visible.
        // The invocant is the in-progress cursor, an instance of the grammar
        // (`$c.^name` is the grammar, as in rakudo); a wrapper may call
        // `$meth($obj, |args)` on it.
        let cursor = self.new_grammar_cursor(chars, pos, pkg);
        let found = self.run_regex_sub_call_here(Some(pkg), |interp| {
            interp.call_method_with_values(
                how,
                "find_method",
                vec![cursor.clone(), Value::str(spec.lookup_name.clone())],
            )
        });
        let meth = match found {
            Ok(v) => v,
            Err(e) => {
                crate::runtime::regex_parse::PENDING_REGEX_ERROR
                    .with(|slot| *slot.borrow_mut() = Some(e));
                return Some(Vec::new());
            }
        };
        // Only a wrapper CODE object diverts dispatch; the plain method value
        // (a Routine stub) means "unwrapped" — use the normal engine path.
        if !matches!(meth.view(), ValueView::Sub(_)) {
            return None;
        }
        let mut call_args = vec![cursor];
        call_args.extend(arg_values.iter().cloned());
        LAST_TOKEN_METHOD_MATCH.with(|slot| slot.borrow_mut().take());
        let called = self.run_regex_sub_call_here(Some(pkg), |interp| {
            interp.call_sub_value(meth, call_args)
        });
        let result = match called {
            Ok(v) => v,
            Err(e) => {
                crate::runtime::regex_parse::PENDING_REGEX_ERROR
                    .with(|slot| *slot.borrow_mut() = Some(e));
                return Some(Vec::new());
            }
        };
        let side = LAST_TOKEN_METHOD_MATCH.with(|slot| slot.borrow_mut().take());
        // The wrapper must return a Match/cursor; read its extent. A non-Match
        // cursor-like instance (user class with a `to` attribute) also counts.
        let to_abs = result
            .match_to()
            .or_else(|| {
                if let ValueView::Instance { attributes, .. } = result.view() {
                    attributes.as_map().get(crate::sym!("to")).and_then(|t| t.as_int())
                } else {
                    None
                }
            })
            .filter(|&t| t >= pos as i64 && t <= chars.len() as i64)
            .map(|t| t as usize);
        let Some(to_abs) = to_abs else {
            return Some(Vec::new());
        };
        // Prefer the side-channel captures from the actual token run inside
        // the wrapper; a wrapper that fabricated its own Match still advances
        // the parse by its extent (with a plain-text capture).
        let inner_caps = match side {
            Some(t)
                if t.pkg.as_str() == pkg.as_str()
                    && t.name == spec.lookup_name
                    && t.from == pos
                    && t.to == to_abs =>
            {
                t.caps
            }
            _ => RegexCaptures {
                from: pos,
                to: to_abs,
                ..RegexCaptures::default()
            },
        };
        let sym = inner_caps.sym();
        Some(self.build_named_candidates_from_inner(vec![(to_abs, inner_caps)], pos, spec, sym))
    }
}

/// The registry key a `.wrap` of the token routine `target` (declared in
/// `package`) files its chain under. A token whose captured Regex closed
/// over its scope is one clone per entry of that scope -- each call of a
/// module's `sub EXPORT` declares a fresh `my token fuzzy` and wraps it --
/// so its chain is keyed by that scope: two imports of Regex::FuzzyToken
/// leave two tokens wrapped once each, as in rakudo, not one wrapped
/// twice. Any other token keeps `package`.
// Cost: O(1) (one formatted key for a closure clone).
pub(crate) fn token_wrap_package(target: &Value, package: &str) -> String {
    // A token wrapped once does `Routine::Wrapped`: it is under a role.
    let target = target.clone().without_regex_roles();
    if let ValueView::Routine {
        captured_regex: Some(regex),
        ..
    } = target.view()
        && let Some(scope) = regex.regex_closure_scope()
    {
        return format!("{package}::&{:x}", std::sync::Arc::as_ptr(&scope) as usize);
    }
    package.to_string()
}

/// What a wrapped token's `callsame` hands back to the wrapper: the
/// rule's Match, or -- when it did not match -- a failed cursor of the
/// grammar (`$!pos == -3`, `.orig`/`.from` of the attempt), as rakudo's
/// regex methods return. Grammar::Extractor reads `.orig`/`.from` off a
/// failed result to report the unparsed rest.
// Cost: O(1) (the cursor's orig is shared, not copied).
pub(crate) fn token_wrap_result_or_failure(
    pkg: &str,
    cursor: Option<&Value>,
    result: Value,
) -> Value {
    if !result.is_nil() {
        return result;
    }
    match cursor.and_then(crate::runtime::regex::regex_cursor::cursor_call_position) {
        Some((orig, pos, _)) => crate::runtime::regex::regex_cursor::cursor_failure(pkg, &orig, pos),
        None => result,
    }
}

/// A failed cursor a wrapper returned means "no match" to the engine and
/// to `.parse`, which both expect `Nil` for that.
// Cost: O(1).
pub(crate) fn failed_cursor_as_nil(result: Value) -> Value {
    if result.is_match_instance()
        && result.match_to() == Some(super::regex_cursor::CURSOR_FAIL_POS)
    {
        Value::NIL
    } else {
        result
    }
}

/// The cursor a token's wrapper receives: a Match anchored at `pos`.
pub(crate) fn token_wrap_cursor(text: &str, pos: usize) -> Value {
    token_wrap_cursor_on(MatchTarget::new(text), pos)
}

/// [`token_wrap_cursor`] on the subject the caller already holds,
/// so the token body the wrapper's `callsame` reaches runs against it too.
// Cost: O(1).
fn token_wrap_cursor_on(target: MatchTarget, pos: usize) -> Value {
    Value::make_match_object_full(pos as i64, pos as i64, &[], &Default::default(), target)
}

/// The engine run's own subject when `chars` is it, so a wrapped subrule
/// call shares the caller's target instead of copying the subject per
/// call (#11404); a subject that is not the published one is copied.
// Cost: O(1) when `chars` is the published subject; else O(n), n = chars.
fn wrapped_call_target(chars: &[char]) -> MatchTarget {
    super::regex_helpers::current_match_target()
        .filter(|target| std::ptr::eq(target.chars(), chars))
        .unwrap_or_else(|| MatchTarget::from_chars(chars))
}
