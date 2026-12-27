use super::*;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;

/// The text methods [`Interpreter::text_method_by_mro`] answers.
const TEXT_METHODS_BY_MRO: [&str; 15] = [
    "match",
    "subst",
    "wordcase",
    "comb",
    "IO",
    "contains",
    "starts-with",
    "ends-with",
    "index",
    "indices",
    "rindex",
    "substr-eq",
    "substr",
    "trans",
    "split",
];

impl Interpreter {
    /// Whether `v` is an `IO::CatHandle` instance. Used to keep the generic
    /// 0-arg `.say`/`.print`/`.put`/`.printf` "stringify the invocant" behavior
    /// from shadowing the cat's own (X::NYI) write methods.
    pub(crate) fn is_io_cathandle(v: &Value) -> bool {
        matches!(v.view(), ValueView::Instance { class_name, .. } if class_name == crate::sym!("IO::CatHandle"))
    }

    /// Dispatch methods by name - first group (string, IO, coercion, misc).
    /// Returns Some(result) if the method was handled, None to fall through.
    #[allow(clippy::too_many_lines)]
    pub(super) fn dispatch_method_by_name_1(
        &mut self,
        target: Value,
        method: &str,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        // The class methods of the built-in types (`Promise.start`,
        // `Seq.from-loop`, `Thread.start`, `Supply.from-list`,
        // `List.from-iterator`, ...) are rows of the method table, found for
        // the type object of the owner or of a subclass of it. Asked ahead of
        // the generic paths: `Promise.start` and `Thread.start` would
        // otherwise be taken by `Any`'s or `Mu`'s rows.
        if let Some(result) = self.type_object_class_method(&target, method, &args) {
            return Some(result);
        }
        // Supply.classify / Supply.categorize are instance methods (declared
        // `Supply:D:`); calling them on the Supply type object is an error in
        // Rakudo, not `Any`'s method.
        if matches!(method, "classify" | "categorize")
            && matches!(target.view(), ValueView::Package(name) if name == crate::sym!("Supply"))
        {
            return Some(Err(RuntimeError::new(format!(
                "Cannot call '{method}' as a class method on Supply (requires a defined invocant)"
            ))));
        }
        // `Any`'s iteration methods are rows, found by the receiver's MRO
        // (ADR-11276 §9.134).
        if let Some(result) = self.any_list_method_by_mro(&target, method, &args) {
            return Some(result);
        }
        // Late rows of the receiver's MRO and roles asked ahead of the arms
        // below: every name with an `MRO_EARLY` row (§9.246; `Junction.THREAD`,
        // `Cool.encode`, `Enumeration.enums`, the revision 6.e methods,
        // `Any.head`/`tail`/`fmt`, `Mu.Capture`, ...), `Mu.say`/`put` with
        // arguments for a class acting as `$*OUT`, and the collection twins of
        // `gist` and `raku`. `Mu`'s other late rows are the cascade's last
        // resort.
        if crate::builtins::method_table::walks_mro_early(crate::symbol::Symbol::intern(method))
            // A collection's `gist` twin (§9.188); every other receiver's
            // `gist` is `Mu`'s, answered by the cascades.
            || (method == "gist"
                && matches!(
                    target.view(),
                    ValueView::Array(..)
                        | ValueView::Seq(..)
                        | ValueView::HyperSeq(..)
                        | ValueView::RaceSeq(..)
                        | ValueView::Slip(..)
                        | ValueView::Hash(..)
                        | ValueView::Pair(..)
                        | ValueView::ValuePair(..)
                ))
            || (matches!(method, "say" | "put") && !args.is_empty())
            // A collection's `raku` twin (§9.194), for a collection holding a
            // value whose rendering is user code.
            || (method == "raku"
                && args.is_empty()
                && crate::runtime::container_needs_raku_dispatch(&target))
            // A string that spells a `Complex` converts as it (§9.190).
            || (matches!(target.view(), ValueView::Str(_))
                && crate::builtins::method_table::scalars::str_complex_real::NAMES
                    .contains(&method))
            // An allomorph matched against an object (§9.191).
            || (method == "ACCEPTS"
                && matches!(target.view(), ValueView::Mixin(_, m) if m.contains_key("Str")))
        {
            let owners = self.late_walk_owner_syms(&target);
            if let Some(result) = crate::builtins::method_table::invoke_mro_late_syms(
                self,
                &owners,
                crate::symbol::Symbol::intern(method),
                &args,
                &target,
            ) {
                return Some(result);
            }
        }
        match method {
            // ADR-0051 §3 (#9948): this interceptor is receiver-blind (it
            // reads any value as a number), so a receiver whose ancestry
            // declares no `polymod` (`Str`, `Complex`, ...) falls through to
            // normal resolution and `X::Method::NotFound`, as in Rakudo.
            "^name" if args.is_empty() => Some(self.dispatch_caret_name(&target)),
            _ => {
                if let Some(result) =
                    self.grammar_row(&target, crate::symbol::Symbol::intern(method), &args)
                {
                    return Some(result);
                }
                self.text_method_by_mro(target, method, &args)
            }
        }
    }

    /// A grammar's `parse`/`subparse`/`parsefile`: `Grammar`'s rows (ADR-11276
    /// §9.46, §9.222), for a type object and an instance alike, unless the
    /// grammar declares its own. The table names the methods; a receiver that
    /// is not a grammar, or a method `Grammar` has no row for, is `None`.
    // Cost: O(k) for the row lookup, k = rows named `method`, plus the
    // receiver's class check and the row's own cost.
    pub(crate) fn grammar_row(
        &mut self,
        target: &Value,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !crate::builtins::method_table::owner_declares_sym(crate::sym!("Grammar"), method_sym)
        {
            return None;
        }
        let grammar = match self.grammar_receiver_class(target) {
            Ok(Some(name)) => name,
            Ok(None) => return None,
            Err(error) => return Some(Err(error)),
        };
        if self.grammar_has_user_method_sym(&grammar, method_sym) {
            return None;
        }
        let mut full = Vec::with_capacity(args.len() + 1);
        full.push(target.clone());
        full.extend_from_slice(args);
        crate::builtins::method_table::invoke_owner_raw(self, &["Grammar"], method_sym.as_str(), &full)
    }

    /// `Str`'s, `Cool`'s and `Any`'s text methods for a call no
    /// receiver-specific answer took: the first row of the receiver's MRO, as
    /// `.^can` walks it, that binds the call (ADR-11276 §9.129). An instance
    /// with a `Str` of its own whose method is `Cool`'s or `Any`'s is read
    /// through it, as Rakudo's `self.Str.METHOD` does.
    /// A junction autothreads elsewhere; a receiver no owner of which declares
    /// the name is `X::Method::NotFound`.
    // Cost: O(m) for the MRO, m = its length, plus `invoke_mro`'s.
    fn text_method_by_mro(
        &mut self,
        target: Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !TEXT_METHODS_BY_MRO.contains(&method)
            || matches!(target.view(), ValueView::Junction { .. })
        {
            return None;
        }
        // A plain built-in value (a `Str`, an `Int`, ...) walks its catalog
        // row's pre-interned MRO, as `any_list_method_of_builtin_value` does:
        // the by-name MRO below is rebuilt as `String`s and interned per call.
        if !target.is_lazy_match_value()
            && !matches!(
                target.view(),
                ValueView::Instance { .. }
                    | ValueView::Package(_)
                    | ValueView::Mixin(..)
                    | ValueView::Enum { .. }
                    | ValueView::RakuAst(_)
                    | ValueView::Seq(_)
                    | ValueView::LazyList(_)
            )
            && let Some(owners) = crate::builtin_types::catalog::builtin_type_mro_syms(
                crate::value::type_name::value_type_name(&target),
            )
        {
            return crate::builtins::method_table::invoke_mro_syms(
                self,
                &owners,
                Symbol::intern(method),
                args,
                &target,
            );
        }
        // An enum member is a value of its base type (§9.125); `.^mro` does
        // not list the base yet, so the member's roles' base is named here.
        let mro = match target.view() {
            ValueView::Enum { value, .. } => match value {
                crate::value::EnumValue::Str(_) => vec!["Str", "Cool", "Any", "Mu"],
                _ => vec!["Int", "Cool", "Any", "Mu"],
            }
            .into_iter()
            .map(String::from)
            .collect(),
            _ => self.classhow_mro_unhidden_names(&target),
        };
        let owners: Vec<&str> = mro.iter().map(String::as_str).collect();
        let method_sym = Symbol::intern(method);
        let first = owners
            .iter()
            .find(|owner| crate::builtins::method_table::owner_declares(owner, method_sym));
        if matches!(first, Some(&"Cool" | &"Any"))
            && let ValueView::Instance { class_name, .. } = target.view()
            && self.has_user_method(class_name.as_str(), "Str")
        {
            let text = match self.call_method_with_values(target, "Str", Vec::new()) {
                Ok(text) => text,
                Err(err) => return Some(Err(err)),
            };
            return crate::builtins::method_table::invoke_mro(
                self,
                &["Str", "Cool", "Any"],
                method,
                args,
                &text,
            );
        }
        crate::builtins::method_table::invoke_mro(self, &owners, method, args, &target)
    }

    /// Dispatch "classify" / "categorize": the `Any` rows' handler and the
    /// cascade's arm. A `Supply` receiver is not served here.
    // Cost: O(e) plus one test call per element, e = elements of the invocant.
    pub(crate) fn dispatch_classify_method(
        &mut self,
        target: Value,
        method: &str,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        if matches!(target.view(), ValueView::Instance { class_name, .. } if crate::value::supply_class::is_supply_class(class_name))
        {
            return None;
        }
        let is_adverb = |arg: &Value| matches!(arg.view(), ValueView::Pair(key, _) if key == "as" || key == "into");
        if args.iter().all(is_adverb) {
            return Some(Err(RuntimeError::new(format!(
                "Must specify something to {method} with, a Callable, Hash or List"
            ))));
        }
        let mut call_args = Vec::with_capacity(args.len() + 1);
        call_args.extend(args.iter().cloned());
        // A `Blob` or a `Uni` is the list of its numbers.
        call_args.push(
            match crate::builtins::map_hash_coerce::number_string_items(&target) {
                Some(numbers) => Value::array(numbers),
                None => target,
            },
        );
        Some(self.builtin_classify(method, &call_args))
    }

    /// Dispatch "classify-list" / "categorize-list": the `Hash` rows' handler
    /// and the cascade's arm.
    // Cost: O(e) plus one test call per element, e = elements of the list.
    pub(crate) fn dispatch_classify_list_method(
        &mut self,
        target: Value,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // Immutable Bag and Mix cannot be classified into
        let type_name = match target.view() {
            ValueView::Bag(_, false) => Some("Bag"),
            ValueView::Mix(_, false) => Some("Mix"),
            _ => None,
        };
        if let Some(tname) = type_name {
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("typename".to_string(), Value::str_from(tname));
            attrs.insert("method".to_string(), Value::str_from(method));
            let exception = Value::make_instance(crate::sym!("X::Immutable"), attrs);
            let mut err = RuntimeError::new(format!(
                "Cannot call '{}' on an immutable '{}'",
                method, tname
            ));
            err.exception = Some(Box::new(exception));
            return Err(err);
        }
        let classify_name = if method == "classify-list" {
            "classify"
        } else {
            "categorize"
        };
        let mut positional = args
            .iter()
            .filter(|a| !matches!(a.view(), ValueView::Pair(..)));
        // A list held by a `$` or by an element is as endless as a bare one.
        if positional
            .nth(1)
            .is_some_and(|list| Self::is_lazy_for_coerce(list.descalarize()))
        {
            // Rakudo's own spelling of the two actions.
            let action = if classify_name == "classify" {
                "classify"
            } else {
                ".categorize"
            };
            let what = crate::value::what_type_name(&target);
            let exception = crate::runtime::utils::cannot_lazy_exception(action, &what);
            let mut err = RuntimeError::new(format!("Cannot {action} a lazy list onto a {what}"));
            err.exception = Some(Box::new(exception));
            return Err(err);
        }
        // A mutable QuantHash invocant (BagHash/MixHash/SetHash) yields a
        // result of the same mutable type; builtin_classify builds an
        // immutable Bag/Mix, so re-overlay the invocant's mutability.
        let result_mutable = set_result_mutability(&target);
        let mut call_args = Vec::with_capacity(args.len() + 1);
        call_args.extend(args.iter().cloned());
        // The one list of a call is read as a list whatever holds it.
        let mut values = (0..args.len())
            .filter(|&at| !matches!(args[at].view(), ValueView::Pair(..)))
            .skip(1);
        if let (Some(list), None) = (values.next(), values.next()) {
            call_args[list] = args[list].descalarize().clone();
        }
        call_args.push(Value::pair("into".to_string(), target.clone()));
        let filled = self.builtin_classify(classify_name, &call_args)?;
        // The hash itself takes the entries: every holder of it sees them, and
        // it is the answer.
        if let (ValueView::Hash(old), ValueView::Hash(new)) = (target.view(), filled.view())
            && !target.is_immutable_map()
        {
            if !crate::gc::Gc::ptr_eq(&old, &new) {
                Self::hash_inplace_reassign_inheriting_meta(&old, &new);
            }
            return Ok(target.clone().deitemize_for_sigil_bind());
        }
        Ok(with_set_mutability(filled, result_mutable))
    }

    /// Dispatch "match": the `Any.match` row's handler and the cascade's arm.
    /// A regex argument may be a closure over its defining scope; install it
    /// around the match the same way `~~` does.
    // Cost: O(n) in the haystack text for a plain pattern.
    pub(crate) fn dispatch_match_row(
        &mut self,
        target: Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if Self::is_buf_value(&target) {
            return Err(Self::buf_as_str_error(&target, "Str"));
        }
        let mut args = args;
        if let Some(first) = args.first_mut() {
            *first = std::mem::replace(first, Value::NIL).without_regex_roles();
        }
        let as_str = crate::runtime::match_as_str::match_wants_str(&args);
        // A `Systemic` object is matched as its name (`$*KERNEL.match(/l/)`).
        let target = match target.view() {
            ValueView::Instance { class_name, .. }
                if Self::is_systemic_class(class_name.as_str()) =>
            {
                self.call_method_with_values(target.clone(), "Str", vec![])?
            }
            // `Bool.match("o")`: a type object is the empty string, with a warning.
            ValueView::Package(name) if !self.has_user_method(name.as_str(), "Str") => {
                self.warn_type_object_string_context(name.as_str(), false)?
            }
            ValueView::Package(_) => {
                self.call_method_with_values(target.clone(), "Str", vec![])?
            }
            _ => target,
        };
        let result = self.with_regex_closure_scope(args.first().cloned(), |me| {
            me.dispatch_match_method(target, &args)
        })?;
        Ok(if as_str {
            crate::runtime::match_as_str::match_result_as_str(result)
        } else {
            result
        })
    }

    /// Helper for .comb with arguments.
    /// Handles: .comb($matcher), .comb($matcher, $limit), .comb($matcher, :match)
    pub(crate) fn dispatch_comb_with_args(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if let Some(done) = self.method_through_regex_wrappers(&target, "comb", args, 0) {
            return Some(done);
        }
        // A named regex passed as a value (`.comb(&Named)`) is a `Routine`;
        // comb with its regex source, as `.subst` and `.match` do.
        let named_regex: Vec<Value>;
        let args: &[Value] = if let Some(i) = args.iter().position(|a| {
            matches!(
                a.view(),
                ValueView::Routine { is_regex: true, .. } | ValueView::Mixin(..)
            )
        }) {
            let mut owned = args.to_vec();
            owned[i] = self.regex_routine_as_regex_value(args[i].clone());
            named_regex = owned;
            &named_regex
        } else {
            args
        };
        let text = target.string_value_cow();

        // Separate positional args from named ones. `.comb` declares only
        // `:match`; every other named is swallowed by the implicit `*%_` that
        // each Raku method carries, so it must NOT fall into `positional` (where
        // it used to be read as the matcher, turning `"abc".comb(:nonsense)` into
        // a regex search for ":nonsense"). A *positional* `Pair` -- the
        // `ValuePair` flavour, ADR-0021 -- is a real matcher argument.
        let mut positional: Vec<&Value> = Vec::new();
        let mut return_match = false;
        for arg in args {
            if let ValueView::Pair(key, val) = arg.view() {
                if key == "match" {
                    return_match = val.truthy();
                }
                continue;
            }
            positional.push(arg);
        }

        // Extract limit from second positional arg (default: unlimited)
        let limit: Option<i64> = if positional.len() >= 2 {
            match crate::builtins::comb::comb_limit(positional[0], positional[1]) {
                Ok(limit) => limit,
                Err(error) => return Some(Err(error)),
            }
        } else {
            None
        };

        // If limit is 0 or negative, return empty (`comb_pure` reads a
        // negative one beside a needle)
        let needle = positional.first().is_some_and(|m| m.as_str().is_some());
        if let Some(lim) = limit
            && lim <= 0
            && !needle
        {
            return Some(Ok(Value::seq(Vec::new())));
        }

        let matcher = positional.first().copied();

        let make_seq = Value::seq_bare_values;

        match matcher.map(Value::view) {
            // Pure Int-chunk / Str-fixed split: single shared impl in
            // `builtins::comb` (also driving the native fast path). The regex
            // engine cases below stay here because they need the interpreter.
            Some(ValueView::Int(_) | ValueView::Str(_)) => {
                let m = matcher.expect("matcher is Some in this arm");
                let seq = crate::builtins::comb::comb_pure(&target, Some(m), limit)
                    .expect("comb_pure always handles Int/Str matchers");
                Some(Ok(seq))
            }
            // Cost: O(n + k) plus the engine's per-match cost, n = chars of the invocant,
            // k = matches; with `$limit` the search stops at the k-th match. With
            // `:match` every Match shares one `MatchTarget`.
            // An `rx//` / `rx:i//` literal is a `RegexWithAdverbs` whose
            // pattern already carries its inline adverbs (`":i A"`); it combs
            // exactly like a bare `/.../`, not as its stringified form.
            Some(view @ (ValueView::Regex(_) | ValueView::RegexWithAdverbs(_))) => {
                let pat: String = match view {
                    ValueView::RegexWithAdverbs(a) => a.pattern.to_string(),
                    ValueView::Regex(p) => p.to_string(),
                    _ => String::new(),
                };
                let max = limit.map_or(usize::MAX, |lim| lim as usize);
                // Use the capturing path only when the regex contains code
                // blocks whose side effects must fire (e.g. `{ take $/.Str }`).
                // For regular regexes, use the faster non-capturing path.
                // The capture markers `<(` / `)>` also need the capturing path:
                // `.comb` returns each match's `.Str`, which they narrow.
                let has_markers = pat.contains("<(") || pat.contains(")>");
                // `:match` hands back each Match whole, captures included
                // (`$path.comb($rx, :match)` reading `$<var>`; Path::Map), so it
                // takes the capturing path and builds the Matches from it.
                if return_match {
                    let mut matches = self.regex_find_all_with_caps_limited(&pat, &text, max);
                    let result = matches
                        .iter_mut()
                        .map(|(_, _, caps)| {
                            if caps.named.values().any(|slot| !slot.nodes.is_empty()) {
                                let ct = caps.target_or_new(&text);
                                self.reduce_regex_captures_made(caps, Some(&ct));
                            }
                            Value::make_match_object_full_visible(
                                caps.from as i64,
                                caps.to as i64,
                                &caps.positional,
                                &caps.named,
                                caps.target_or_new(&text),
                            )
                            .with_match_cursor_pos(caps.narrowed_pos())
                        })
                        .collect::<Vec<_>>();
                    return Some(Ok(make_seq(result)));
                }
                // A long subject combs lazily, finding matches as the Seq is
                // pulled (#9929): `.head(2)` stops after two. Only a regex with
                // no side effects may run late, so code blocks and capture
                // markers keep the eager path.
                if text.len() >= super::comb_regex_lazy::LAZY_COMB_MIN_BYTES
                    && !has_markers
                    && !self.pattern_runs_code(&pat)
                {
                    let base = crate::value::str_iter::shared_text(&target);
                    return Some(Ok(super::comb_regex_lazy::lazy_comb_regex_seq(
                        base, pat, max,
                    )));
                }
                let spans: Vec<(usize, usize)> =
                    if self.pattern_runs_code(&pat) || has_markers {
                        let mut matches = self.regex_find_all_with_caps_limited(&pat, &text, max);
                        for (_, _, caps) in &mut matches {
                            if caps.named.values().any(|slot| !slot.nodes.is_empty()) {
                                let ct = caps.target_or_new(&text);
                                self.reduce_regex_captures_made(caps, Some(&ct));
                            }
                        }
                        matches
                            .into_iter()
                            .map(|(s, e, caps)| {
                                if has_markers && caps.to >= caps.from {
                                    (caps.from, caps.to)
                                } else {
                                    (s, e)
                                }
                            })
                            .collect()
                    } else {
                        self.regex_find_all_limited(&pat, &text, max)
                    };
                let base = crate::value::str_iter::shared_text(&target);
                Some(Ok(make_seq(char_span_strs(&base, &spans))))
            }
            // Neither a pattern nor a `Cool` size: no candidate takes it.
            Some(
                ValueView::Sub(_)
                | ValueView::WeakSub(_)
                | ValueView::Routine { .. }
                | ValueView::Whatever
                | ValueView::Package(_),
            ) => {
                let given: Vec<Value> = positional.iter().map(|&arg| arg.clone()).collect();
                Some(Err(super::methods_signature_errors::builtin_method_no_match(
                    &target, "comb", &given,
                )))
            }
            _ => {
                if let Some(m) = matcher {
                    // A `Bool` is an `Int`, so it is a size. Any other `Cool` is
                    // a needle, read through its string form.
                    let needle = match m.view() {
                        ValueView::Bool(size) => Value::int(i64::from(size)),
                        _ => Value::str(m.to_string_value()),
                    };
                    crate::builtins::comb::comb_pure(&target, Some(&needle), limit).map(Ok)
                } else {
                    // No positional matcher (only nameds, e.g. a handle's
                    // `:close`): graphemes, exactly as `Str.comb` with no args.
                    // Returning `None` here made every caller invent its own
                    // answer, and the IO::Handle one answered `().Seq` (#9255).
                    crate::builtins::comb::comb_pure(&target, None, limit).map(Ok)
                }
            }
        }
    }


    /// Dispatch trig methods on Instance values via Numeric/Bridge coercion.
    pub(super) fn dispatch_trig_instance_method(
        &mut self,
        target: Value,
        method: &str,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(
            method,
            "sin"
                | "cos"
                | "tan"
                | "asin"
                | "acos"
                | "atan"
                | "atan2"
                | "sec"
                | "cosec"
                | "cotan"
                | "asec"
                | "acosec"
                | "acotan"
                | "sinh"
                | "cosh"
                | "tanh"
                | "sech"
                | "cosech"
                | "cotanh"
                | "asinh"
                | "acosh"
                | "atanh"
                | "asech"
                | "acosech"
                | "acotanh"
        ) {
            return None;
        }

        if let ValueView::Instance { class_name, .. } = target.view() {
            // A class that declares its own `cos` (a grammar's actions class
            // with `method cos($/)`, PDF::Grammar) is not asking for the
            // numeric coercion: leave it to ordinary method dispatch.
            if self.types.has_visible_user_method(class_name.as_str(), method) {
                return None;
            }
            // `Cool` and the numeric roles declare these, `Any` does not: a
            // `Date` numifies and still has no `sin`.
            if !["Cool", "Numeric"]
                .into_iter()
                .any(|name| self.type_matches_value(name, &target))
            {
                return None;
            }
            if let Some(err) = super::type_object_refusal::core_arity_refusal(
                class_name.as_str(),
                method,
                &args,
            ) {
                return Some(Err(err));
            }
            // An `Int` subclass's `.Numeric` is the instance itself, so it
            // takes its `Int` payload instead of re-entering this dispatch.
            let coerced = if let Some(payload) =
                crate::builtins::native_base::numeric_subclass_payload(&target)
            {
                payload
            } else if let Ok(v) = self.call_method_with_values(target.clone(), "Numeric", vec![]) {
                // A `Duration` or an `Instant` is its own `.Numeric`: only its
                // `Num` gets out of this dispatch.
                if matches!(v.view(), ValueView::Instance { .. }) {
                    match self.call_method_with_values(target, "Num", vec![]) {
                        Ok(num) if !matches!(num.view(), ValueView::Instance { .. }) => num,
                        Ok(_) => return None,
                        Err(e) => return Some(Err(e)),
                    }
                } else {
                    v
                }
            } else if let Ok(v) = self.call_method_with_values(target, "Bridge", vec![]) {
                v
            } else {
                return Some(Err(RuntimeError::new(format!(
                    "Cannot coerce to numeric for {}",
                    method
                ))));
            };
            return Some(self.call_method_with_values(coerced, method, args));
        }

        // .atan2(Instance) — coerce Instance arg
        if method == "atan2"
            && args.len() == 1
            && matches!(args[0].view(), ValueView::Instance { .. })
        {
            let coerced_arg = match self
                .call_method_with_values(args[0].clone(), "Numeric", vec![])
                .or_else(|_| self.call_method_with_values(args[0].clone(), "Bridge", vec![]))
            {
                Ok(v) => v,
                Err(e) => return Some(Err(e)),
            };
            return Some(self.call_method_with_values(target, "atan2", vec![coerced_arg]));
        }

        None
    }
}

/// The substrings of the invocant `base` at the ascending,
/// non-overlapping char-index `spans` a regex search returned. Each one
/// shares `base`'s buffer (`StrBody::slice_of`, as `split` and `substr`
/// do), so a piece costs one allocation and no copy.
// Cost: O(p + r), p = chars up to the end of the last span (one forward
// walk), r = spans; a piece `slice_of` declines to share is copied.
pub(crate) fn char_span_strs(
    base: &std::sync::Arc<crate::value::StrBody>,
    spans: &[(usize, usize)],
) -> Vec<Value> {
    let text = base.as_str();
    let mut out = Vec::with_capacity(spans.len());
    // `(char index, byte offset)` of the walk's current position; `spans`
    // are ascending, so each lookup resumes where the last one stopped.
    let mut cur = (0usize, 0usize);
    // An ASCII subject's char index is its byte offset: no walk at all.
    let ascii = text.is_ascii();
    let mut byte_at = |target: usize| -> usize {
        if ascii {
            return target.min(text.len());
        }
        while cur.0 < target {
            match text[cur.1..].chars().next() {
                Some(c) => cur = (cur.0 + 1, cur.1 + c.len_utf8()),
                None => break,
            }
        }
        cur.1
    };
    for &(start, end) in spans {
        let b_start = byte_at(start);
        let b_end = byte_at(end);
        out.push(Value::str_from_body(crate::value::StrBody::slice_of(
            base, b_start, b_end,
        )));
    }
    out
}

impl Interpreter {

    /// `Mu.say(\x)` / `Mu.say(|)` (and `put`): the fallback for a class that
    /// acts as `$*OUT`/`$*ERR` by declaring its own `print` but no `say`/`put`
    /// -- the arguments are gisted (`say`) or stringified (`put`), joined,
    /// followed by `nl-out`, and handed to that `print`. `None` for a
    /// receiver with no `print` of its own.
    // Cost: O(n), n = total chars of the rendered arguments.
    pub(crate) fn mu_say_put_via_print(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if args.is_empty()
            || !matches!(target.view(), ValueView::Instance { .. })
            || !self.types.instance_has_own_print(target)
        {
            return None;
        }
        Some((|| {
            let mut text = String::new();
            for a in args {
                if method == "say" {
                    text.push_str(&self.render_gist_value(a)?);
                } else {
                    text.push_str(
                        &self
                            .try_compiled_method_or_interpret(a.clone(), "Str", vec![])?
                            .to_string_value(),
                    );
                }
            }
            let nl = self.try_compiled_method_or_interpret(target.clone(), "nl-out", vec![])?;
            text.push_str(&nl.to_string_value());
            self.try_compiled_method_or_interpret(target.clone(), "print", vec![Value::str(text)])
        })())
    }
}

impl crate::runtime::type_state::TypeState {
    /// True when the instance's class (or an ancestor) declares its own
    /// `print`, or is a built-in class with one (`IO::Socket::INET`, whose
    /// `$sock.say(...)` is `Mu.say` writing through the socket's `print`).
    // Cost: O(m + k), m = classes in the MRO, k = `print` rows.
    fn instance_has_own_print(&mut self, target: &Value) -> bool {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return false;
        };
        let cls = class_name.resolve();
        self.class_has_user_method(&cls, "print")
            || crate::builtins::method_table::owner_has_row(&cls, "print")
    }
}
