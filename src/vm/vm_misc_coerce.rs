use super::*;

impl Interpreter {
    /// What the prefix `eager` makes of a value that is no list: its class's
    /// own `eager`, or its `.list` (the pairs of a hash or a set, `(Int,)`).
    // Cost: O(1) for an array; otherwise one method call, O(e), e = elements.
    pub(super) fn eager_of_other(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if matches!(value.view(), ValueView::Array(..)) {
            return Ok(value);
        }
        if let ValueView::Instance { class_name, .. } = value.view()
            && self.has_user_method(class_name.as_str(), "eager")
        {
            return self.try_compiled_method_or_interpret(value, "eager", Vec::new());
        }
        let list = self.try_compiled_method_or_interpret(value, "list", Vec::new())?;
        match list.view() {
            ValueView::Seq(body) => {
                let (items, _) = self.take_seq_body(&std::sync::Arc::clone(&body))?;
                Ok(Value::array(items))
            }
            ValueView::LazyList(lazy) => Ok(Value::array(self.force_lazy_list_vm(&lazy)?)),
            _ => Ok(list),
        }
    }

    pub(super) fn exec_num_coerce_op(&mut self) -> Result<(), RuntimeError> {
        let val = self.stack.pop().unwrap().hllize_operand();
        // The container an `is raw` routine returns numifies as its value
        // (#20497).
        let val = if val.is_container_ref() {
            val.deref_container()
        } else {
            val
        };
        // A plain number is itself, and a `Bool` (an `nqp::` test's answer) is
        // 0 or 1: none of the questions below is about them.
        match val.view() {
            ValueView::Int(_) | ValueView::Num(_) => {
                self.stack.push(val);
                return Ok(());
            }
            ValueView::Bool(truth) => {
                self.stack.push(Value::int(i64::from(truth)));
                return Ok(());
            }
            _ => {}
        }
        // An unread Seq whose source knows its count (`+permutations(12)`).
        if let ValueView::Seq(body) = val.view()
            && let Some(count) = body.unread_known_count()
        {
            self.stack.push(count);
            return Ok(());
        }
        // ADR-0058: numifying a Seq counts its elements, so a still-deferred
        // `.map` has to run its callback first.
        self.reify_map_grep_seq(&val)?;
        self.read_hyper_seq(&val, crate::value::HyperRead::Cache)?;
        // Auto-FETCH Proxy containers
        let val = loan_env!(self, auto_fetch_proxy(&val))?;
        // Junction auto-threading for prefix:<+>
        if let ValueView::Junction { kind, values } = val.view() {
            let mut results = Vec::new();
            for v in values.iter() {
                self.stack.push(v.clone());
                self.exec_num_coerce_op()?;
                results.push(self.stack.pop().unwrap_or(Value::NIL));
            }
            self.stack.push(Value::junction(kind, results));
            return Ok(());
        }
        // A lazy (infinite-backed) array/list numerifies to its element count,
        // which it cannot report: raku yields an `X::Cannot::Lazy` Failure for
        // prefix `+` (`Cannot .elems a lazy list`).
        if crate::builtins::methods_0arg::is_lazy_count_source(&val) {
            self.stack
                .push(crate::runtime::utils::cannot_lazy_failure("elems"));
            return Ok(());
        }
        // `+@a` is `@a.elems`, which a program may have wrapped.
        if self.types.has_any_wrap_chains()
            && matches!(val.view(), ValueView::Array(..))
            && let Some(count) = self.try_builtin_value_method_wrap(&val, crate::sym!("elems"), &[])
        {
            self.stack.push(count?);
            return Ok(());
        }
        // A Range numerifies to its element count via `.Numeric` semantics: an
        // infinite range (e.g. `Inf..Inf`, `-Inf..-Inf`, `1..Inf`) yields `Inf`,
        // not its capped backing length. Route to the same coercion `.Numeric`
        // uses so `+(Inf..Inf)` is `Inf` rather than `1`.
        if val.is_range() {
            let result = self.try_compiled_method_or_interpret(val, "Numeric", vec![])?;
            self.stack.push(result);
            return Ok(());
        }
        if val.is_nil() {
            let zero = self.numify_undefined_operand(val, "Numeric", None)?;
            self.stack.push(zero);
            return Ok(());
        }
        // Type objects: `Mu` has no `Numeric` candidate at all (hard error). A
        // class with a user `Numeric` method dispatches even on the bare type
        // object (`class Foo { method Numeric { 42 } }; +Foo` is 42). Every other
        // type object numifies to its per-type numeric *zero* with an
        // uninitialized-value warning (`+Int` → 0, `+Num` → 0e0, `+Rat` → 0.0,
        // `+Complex` → 0+0i), matching rakudo.
        if let ValueView::Package(name) = val.view() {
            let n = name.resolve();
            if n == "Mu" {
                return Err(RuntimeError::typed_msg(
                    "X::Multi::NoMatch",
                    format!(
                        "Cannot resolve caller prefix:<+>({n}:U); none of these signatures matches:\n    (\\a)"
                    ),
                ));
            }
            let cn = n;
            if let Some(err) =
                crate::vm::vm_type_object_concreteness::io_path_numeric_concreteness_error(&cn)
            {
                return Err(err);
            }
            if self.has_user_method(&cn, "Numeric") {
                let caller_code = self.current_code;
                let result = self.try_compiled_method_or_interpret(val.clone(), "Numeric", vec![]);
                self.reconcile_caller_after_internal_dispatch(caller_code);
                if let Ok(result) = result {
                    self.stack.push(result);
                    return Ok(());
                }
            }
            let zero = Interpreter::type_object_numeric_zero(&cn);
            let resumed = self.numify_type_object(&cn, "Numeric", zero)?;
            self.stack.push(resumed);
            return Ok(());
        }
        // A bare `Whatever`/`HyperWhatever` (a curried `WhateverCode` is built
        // at parse time and never reaches here as itself) or a bare
        // `Sub`/`Block`/`Method`/... has no `.Numeric` candidate at all
        // (#9791).
        crate::runtime::require_numeric_candidate(&val)?;
        if let Some(failure) = super::vm_arith_ops::text_enum_failure(&val) {
            self.stack.push(failure);
            return Ok(());
        }
        if let Some(err) = self.failure_to_runtime_error_if_unhandled(&val) {
            return Err(err);
        }
        let is_range_instance = if let ValueView::Instance { class_name, .. } = val.view() {
            self.types
                .class_mro(class_name.as_str())
                .iter()
                .any(|name| *name == crate::sym!("Range"))
        } else {
            false
        };
        // An object of a container class with an `elems` of its own is what
        // that counts.
        if let ValueView::Instance { class_name, .. } = val.view()
            && !self.has_user_method(class_name.as_str(), "Numeric")
            && let Some(count) = self.container_subclass_own_count(&val, "Numeric")
        {
            self.stack.push(count?);
            return Ok(());
        }
        // Punned roles are represented as Mixins, so prefix `+` must also
        // dispatch a role-provided Numeric method before falling back to the
        // generic value coercion (which cannot see the mixin's method table).
        if matches!(val.view(), ValueView::Instance { .. })
            || self.types.mixin_role_has_method(&val, "Numeric")
            || self.mixin_inner_instance_has_user_method(&val, "Numeric")
        {
            // Slice F: a user `Numeric` method can mutate a captured-outer caller
            // lexical (`my $c; method Numeric { $c++; ... }`); this op-level
            // redispatch has no surrounding CallMethod op to drain the writeback,
            // so capture the caller frame's code and reconcile after (see
            // coerce_numeric_bridge_value).
            let caller_code = self.current_code;
            let result = self.try_compiled_method_or_interpret(val.clone(), "Numeric", vec![]);
            self.reconcile_caller_after_internal_dispatch(caller_code);
            match result {
                Ok(result) => {
                    self.stack.push(result);
                    return Ok(());
                }
                // An opaque user object (no `Cool`/`Numeric` ancestry) has no
                // generic numeric reading to fall back to: its `.Numeric`
                // failing (an absent method, a user `die`) is `+$obj`'s error.
                Err(err)
                    if matches!(val.view(), ValueView::Instance { .. })
                        && !is_range_instance
                        && !self.type_matches_value("Cool", &val)
                        && !self.type_matches_value("Numeric", &val) =>
                {
                    return Err(err);
                }
                // A `Failure` throws when it is numified.
                Err(err) if crate::value::failure_class::is_failure_value(&val) => {
                    return Err(err);
                }
                // A `Range` subclass has `Range.Numeric` (its element count),
                // which the compiled resolver above already ran: its error is
                // `+$range`'s error, not a reason to dispatch again.
                Err(err) if is_range_instance => return Err(err),
                // `Cool` has no `Numeric` of its own: `+C.new` is refused
                // where the class declares none (#26055).
                Err(err)
                    if matches!(val.view(), ValueView::Instance { .. })
                        && err.is_multi_no_match() =>
                {
                    return Err(err);
                }
                Err(_) => {}
            }
        }
        // Reify a not-yet-read Seq source so numeric coercion counts its
        // elements (e.g. `+$fh.words` / `+$fh.lines`) rather than yielding 0.
        // Non-consuming (verified against raku): `+$s` leaves `$s` re-readable.
        let val = if let ValueView::Seq(body) = val.view()
            && body.needs_touch()
        {
            let body = std::sync::Arc::clone(&body);
            self.pull_seq_body(&body)?;
            val
        } else {
            val
        };
        // Force LazyList before numeric coercion so we can count elements.
        // If the lazy list has a known element count (e.g. n! for permutations),
        // use that directly without materializing.
        let val = if let ValueView::LazyList(ll) = val.view() {
            if let Some(count) = &ll.elems_count {
                self.stack.push(count.clone());
                return Ok(());
            }
            let items = self.force_lazy_list_vm(&ll)?;
            Value::seq(items)
        } else {
            val
        };
        if let ValueView::Str(s) = val.view() {
            let trimmed = s.trim();
            if trimmed.is_empty() {
                self.stack.push(Value::int(0));
                return Ok(());
            }
            if let Some(v) = crate::runtime::str_numeric::parse_raku_str_to_numeric(trimmed) {
                self.stack.push(v);
            } else {
                // A bad numeric string yields a lazy `X::Str::Numeric` Failure
                // carrying `source`/`pos`/`reason`/`source-indicator` attributes.
                self.stack
                    .push(crate::builtins::methods_0arg::str_numeric_failure(&s));
            }
            return Ok(());
        }
        // `+(5 but R)` is `(5 but R).Numeric`, which is the value itself.
        if crate::value::mixin_identity::prefix_coercion_keeps_mixin(&val, "Numeric")
            && !self.types.mixin_composes_method(&val, "Numeric")
        {
            self.stack.push(val);
            return Ok(());
        }
        let result = crate::runtime::utils::coerce_to_numeric(val);
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_str_coerce_op(
        &mut self,
        operand_name: Option<crate::symbol::Symbol>,
    ) -> Result<(), RuntimeError> {
        let val = self.stack.pop().unwrap().hllize_operand();
        // ADR-0058: stringifying a Seq renders its elements, so a
        // still-deferred `.map` has to run its callback first.
        self.reify_map_grep_seq(&val)?;
        self.read_hyper_seq(&val, crate::value::HyperRead::Cache)?;
        // Auto-FETCH Proxy containers
        let val = loan_env!(self, auto_fetch_proxy(&val))?;
        // A `ContainerRef` is transparent to string coercion: `~$x` renders
        // what the container holds. Without this the user-`Str` dispatch below
        // never recognised the `Instance` inside and fell through to the pure
        // stringifier's `TypeName()` placeholder -- `sub f(\x) is raw { x };
        // ~f($obj)` printed `Thing()` where raku prints the object's `.Str`.
        //
        // Tag-probed, for the same reason the `Mu` and `Seq` checks around it
        // are: `~$match` reaches this opcode once per capture in grammar-action
        // code, and an unconditional `deref_container` would `view()` — and so
        // materialize — every lazy Match (pinned by
        // `tests/lazy_match_no_eager_materialization.rs`).
        let val = if val.is_container_ref() {
            val.deref_container()
        } else {
            val
        };
        // Rendering an Array/Hash walks it in several places (the stringifier
        // probe, each element's `.Str`), some running user code, so once a
        // second mutator thread exists it renders a snapshot taken under the
        // stripe, as `.Str` does (ADR-0068 §16, #13016).
        let val = crate::value::container_tree::rendered_copy(&val, false).unwrap_or(val);
        // A Range with a `Real`-object endpoint renders its elements.
        let val = self.object_endpoint_range_for_str(val)?;
        // `~("s" but R)` is the value itself, as `.Str` of a Str is.
        if crate::value::mixin_identity::prefix_coercion_keeps_mixin(&val, "Str")
            && !self.types.mixin_composes_method(&val, "Str")
        {
            self.stack.push(val);
            return Ok(());
        }
        // A user `^find_method` answers `.Stringy` (`find_method_intercept`).
        if let Some(r) = self.user_find_method_stringify(&val, "Stringy") {
            let caller_code = self.current_code;
            let r = r?;
            self.reconcile_caller_after_internal_dispatch(caller_code);
            self.stack.push(r);
            return Ok(());
        }
        // Junction auto-threading for prefix:<~> (not a `Mu`-typed operator).
        // Tag-probed so a lazy Match is not materialized.
        if val.is_junction_value()
            && let ValueView::Junction { kind, values } = val.view()
        {
            let mut results = Vec::with_capacity(values.len());
            for v in values.iter() {
                self.stack.push(v.clone());
                self.exec_str_coerce_op(None)?;
                results.push(self.stack.pop().unwrap_or(Value::NIL));
            }
            self.stack.push(Value::junction(kind, results));
            return Ok(());
        }
        // A lazy `Match` (`~$/` in grammar-action code, once per action) is
        // none of the values the arms below handle: not a Seq to reify, `Mu`,
        // a Buf, `Nil`, code, a Failure or an untouched Seq. Skip them on the
        // tag, because their `view()` probes would materialize every capture
        // (#12917). A user `prefix:<~>` candidate and the Match fast path
        // further down still apply.
        let lazy_match = val.is_lazy_match_value();
        if !lazy_match {
            self.reify_nested_for_text(&val)?;
        }
        // `prefix:<~>` takes an `Any`. A lazy Match is one, and a look at it
        // would materialize it.
        if !lazy_match {
            self.refuse_prefix_outside_any("prefix:<~>", &val)?;
        }
        if !lazy_match && Self::is_buf_value(&val) {
            let s = crate::vm::vm_coerce_concat_ops::concat_operand_stringy(val)?;
            self.stack.push(s);
            return Ok(());
        }
        // `~Nil` warns ("Use of Nil in string context") and resumes with the
        // empty string, matching Rakudo. This mirrors the `Nil.Str`/`.Stringy`
        // method path; the prefix:<~> operator reaches this coercion opcode
        // instead, so it needs its own arm here. An inline resume_safe CONTROL
        // handler can mutate a captured-outer caller lexical while running, so
        // reconcile its writeback (same pattern as the concat/interp paths).
        if val.is_nil() {
            let caller_code = self.current_code;
            let resumed = self.raise_resumable_warning(
                "Use of Nil in string context",
                Value::str(String::new()),
            )?;
            self.reconcile_caller_after_internal_dispatch(caller_code);
            self.stack.push(resumed);
            return Ok(());
        }
        // `~/a/` warns and yields the empty string, like every other Str
        // coercion of a Regex -- see `regex_str_coercion`.
        // A `Sub`/`Method` code object warns the same way (`code_str`).
        if let Some(coerced) = (!lazy_match).then(|| self.code_str(&val)).flatten() {
            let caller_code = self.current_code;
            let resumed = coerced?;
            self.reconcile_caller_after_internal_dispatch(caller_code);
            self.stack.push(resumed);
            return Ok(());
        }
        // Stringifying an unhandled Failure throws
        if let Some(err) = self.failure_to_runtime_error_if_unhandled(&val) {
            return Err(err);
        }
        if let Some(text) = crate::builtins::method_table::failure::handled_text(&val) {
            self.stack.push(text);
            return Ok(());
        }
        // A `Seq` whose source has not been pulled yet (`IO::Handle.lines`,
        // `Seq.new($iterator)`) reaches prefix `~` without going through method
        // dispatch, so the `.Str` reify guard never ran and the pure
        // stringifier answered the opaque `(...)` placeholder. Route it through
        // that same guard: `"Str"` is not a `seq_consumes` entry, so
        // this reifies without consuming, matching rakudo's
        // `multi method Str(Seq:D:) { self.cache.Str }`. Same fix as the one in
        // `coerce_stringy_operand` (infix `~`, `eq`/`lt`/…), which this opcode
        // does not share.
        // Tag-probed (`is_seq_value`) for the same reason the `Mu` check above
        // is: `~$match` lands here once per capture in grammar-action code and
        // an unconditional `view()` would materialize every lazy Match
        // (pinned by `tests/lazy_match_no_eager_materialization.rs`).
        let val = if val.is_seq_value()
            && let ValueView::Seq(body) = val.view()
            && body.needs_touch()
        {
            self.reify_or_consume_seq_target(val, "Str")?
        } else {
            val
        };
        // Check for user-defined prefix:<~> multi sub first (operator overloading).
        // This must come before .Stringy()/.Str() to avoid infinite recursion when
        // .Stringy() is defined as `{ ~self }` which delegates to prefix:<~>.
        //
        // The negative gate first: with no registry key for `prefix:<~>`
        // (and no empty-signature proto, which the resolver reports as an
        // error), the resolution below answers `None` without reading the
        // arguments, and asking it by name costs several string lookups per
        // `~$x` (#19644).
        if !self.dispatch.empty_sig_proto_names.is_empty()
            || self.fn_base_name_registered_sym("prefix:<~>", crate::symbol::wk::prefix_tilde())
        {
            let args = vec![val.clone()];
            if let Some(def) = loan_env!(self, resolve_function_with_types("prefix:<~>", &args))
                .ok()
                .flatten()
            {
                let empty_fns = crate::opcode::CompiledFns::default();
                let result = self.compile_and_call_function_def(&def, args, &empty_fns)?;
                self.stack.push(result);
                return Ok(());
            }
        }
        // With no user `prefix:<~>` candidate, a zero-denominator Rational (on
        // its own or inside a rendered aggregate) dies as its `.Str` does
        // (GH #9621).
        crate::runtime::utils::check_str_coercion_zero_denominator(&val)?;
        // `~$s` on a plain Str (no user `prefix:<~>` candidate took it above)
        // is the Str itself: share it rather than copy the payload.
        if val.is_str_value() {
            self.stack.push(val);
            return Ok(());
        }
        // Grammar-hot fast path: `~$match` on a plain `Match` instance is the
        // dominant Str coercion in grammar-action code (one `~$<key>` per
        // capture). Match is a builtin class whose `.Str` is the stored `str`
        // attribute, so read it directly instead of paying the generic
        // Stringy-then-Str method-dispatch ceremony below. Only a user augment
        // of `Match.Stringy`/`Match.Str` (or a `prefix:<~>` overload, already
        // checked above) could observe the difference — gate on those.
        // Symbol-keyed: the cursor holds its class interned, so the probes
        // look no text up (#19644).
        let match_owner = val.match_dispatch_class_sym();
        if val.is_match_instance()
            && !self.has_user_method_of(match_owner, crate::symbol::wk::stringy_method())
            && !self.has_user_method_of(match_owner, crate::symbol::wk::str_method())
        {
            let s = val
                .match_str_value()
                .unwrap_or_else(|| Value::str(String::new()));
            self.stack.push(s);
            return Ok(());
        }
        // A role-mixed type object (`~(Int but R)`) is a type object: `""`
        // with the warning naming its composed type, not its gist, and the
        // operand's name, which the mixin dispatch below has no way to know
        // (#20654).
        if let Some(name) = self.mixed_type_object_str_warn_name(&val) {
            let resumed = self.warn_type_object_string_context_named(
                &name,
                operand_name
                    .and_then(|name| self.named_operand_container(name))
                    .as_deref(),
                false,
            )?;
            self.stack.push(resumed);
            return Ok(());
        }
        // A role-mixed value (`~(@a but R)`) is not an `Instance` view, so the
        // arm below never saw it and prefix `~` silently rendered the base
        // value instead of the composition's `Str` (see
        // `mixin_user_stringifier`).
        {
            let caller_code = self.current_code;
            let mixed = self.mixin_user_stringifier(&val);
            self.reconcile_caller_after_internal_dispatch(caller_code);
            if let Some(result) = mixed {
                self.stack.push(Value::str(result?.to_string_value()));
                return Ok(());
            }
        }
        // A native `Str` beats the inherited default `Stringy`, which would
        // render an object placeholder instead of the native string value.
        if let ValueView::Instance { class_name, .. } = val.view() {
            let cn = class_name.resolve();
            // Prefix `~` on a `Str` subclass is its `.Str`: a user `Str`, or
            // else the payload -- never `.Stringy`, which is `self` (#11026).
            if let Some(payload) = crate::runtime::str_subclass_payload(&val) {
                if !self.has_user_method(&cn, "Str") {
                    self.stack.push(payload);
                    return Ok(());
                }
                let caller_code = self.current_code;
                let str_r = self.try_compiled_method_or_interpret(val.clone(), "Str", vec![])?;
                self.reconcile_caller_after_internal_dispatch(caller_code);
                self.stack.push(str_r);
                return Ok(());
            }
            // No user `Stringy` or `Str` anywhere in the class's MRO: the
            // inherited `Stringy` is `Mu`'s `self.Str`, so `~$obj` is the
            // native `Str` row, reached the way `$obj.Str` reaches it. Going
            // through `Stringy` first took the general method dispatch twice
            // (~11x the cost of `.Str` on a `Duration`, #19520).
            // (Not a `%?RESOURCES` entry: its deprecated `Str` is seen from
            // inside `Mu.Stringy`, #16095.)
            if class_name != crate::sym!("Distribution::Resource")
                && !self.has_user_method_of(class_name, crate::symbol::wk::stringy_method())
                && !self.has_user_method_of(class_name, crate::symbol::wk::str_method())
                && let Some(result) = self
                    .str_coerce_row_lane(&val)
                    .or_else(|| self.try_native_method(&val, crate::symbol::wk::str_method(), &[]))
            {
                self.stack.push(result?);
                return Ok(());
            }
            if (self.is_native_method(&cn, "Str") || self.has_user_method(&cn, "Str"))
                && !self.has_user_method(&cn, "Stringy")
            {
                // `Mu.Stringy` is `self.Str`, so a user `Str` (on a subclass
                // of `Date`, `DateTime`, ...) answers `~$obj` without a
                // detour through the native `Stringy`.
                let caller_code = self.current_code;
                let str_r = self.try_compiled_method_or_interpret(val.clone(), "Str", vec![])?;
                self.reconcile_caller_after_internal_dispatch(caller_code);
                self.stack.push(str_r);
                return Ok(());
            }
            // A user `Stringy`/`Str` method can mutate a captured outer.
            // Rakudo's prefix `~` calls `.Str` and never `.Stringy`, so a class
            // whose only catch-all is `FALLBACK` must not see `Stringy` reach it
            // (CSS::Writer's `FALLBACK($name, $val, |c)` died on `~$writer`).
            let caller_code = self.current_code;
            let stringy = self
                .probes_stringy_before_str(&cn)
                .then(|| self.try_compiled_method_or_interpret(val.clone(), "Stringy", vec![]));
            self.reconcile_caller_after_internal_dispatch(caller_code);
            // Only a missing method falls back to the default rendering; an
            // exception the user's `Stringy`/`Str` raised is the result of
            // `~$obj` (Syndicate's `~$feed` dies on a timestamp-less feed).
            match stringy {
                Some(Ok(result)) => {
                    self.stack.push(result);
                    return Ok(());
                }
                Some(Err(e)) if !e.is_method_not_found_for("Stringy") => return Err(e),
                Some(Err(_)) | None => {}
            }
            let caller_code = self.current_code;
            let str_r = self.try_compiled_method_or_interpret(val.clone(), "Str", vec![]);
            self.reconcile_caller_after_internal_dispatch(caller_code);
            match str_r {
                Ok(result) => {
                    self.stack.push(result);
                    return Ok(());
                }
                Err(e) if !e.is_method_not_found_for("Str") => return Err(e),
                Err(_) => {}
            }
        }
        // A bare type object stringifies to the empty string with Rakudo's
        // "uninitialized value of type X in string context" warning — unless its
        // class defines a user `.Stringy`/`.Str` (`class A { method Str {...} }`
        // then `~A` dispatches it, matching Rakudo). Mu is already handled above
        // as a hard error, so it never reaches here.
        if let ValueView::Package(name) = val.view() {
            let cn = name.resolve();
            if self.has_user_method(&cn, "Stringy") {
                let caller_code = self.current_code;
                let r = self.try_compiled_method_or_interpret(val.clone(), "Stringy", vec![]);
                self.reconcile_caller_after_internal_dispatch(caller_code);
                self.stack.push(r?);
                return Ok(());
            }
            if self.has_user_method(&cn, "Str") {
                let caller_code = self.current_code;
                let r = self.try_compiled_method_or_interpret(val.clone(), "Str", vec![]);
                self.reconcile_caller_after_internal_dispatch(caller_code);
                self.stack.push(r?);
                return Ok(());
            }
            let resumed = self.warn_type_object_string_context_named(
                &cn,
                operand_name
                    .and_then(|name| self.named_operand_container(name))
                    .as_deref(),
                false,
            )?;
            self.stack.push(resumed);
            return Ok(());
        }
        // Prefix `~` calls the member's `Str`, which is its name even where
        // the value has text of its own (`enum E (A => <1>)`).
        if let ValueView::Enum {
            key,
            value: crate::value::EnumValue::Generic(_),
            ..
        } = val.view()
        {
            let name = Value::str(key.resolve());
            self.stack.push(name);
            return Ok(());
        }
        // Force LazyList before stringification
        if let ValueView::LazyList(_) = val.view() {
            let result = self.try_compiled_method_or_interpret(val, "Str", vec![])?;
            self.stack.push(result);
            return Ok(());
        }
        // Resolve bound-element sentinels inside arrays before stringification
        let val = self.resolve_bound_array_elements(val);
        // A list element that is an Instance may define its own `Str`, which
        // the pure stringifier below cannot call -- resolve those first, the
        // same way the `.Str` method path does (`list_element_stringify.rs`).
        let val = self.resolve_quanthash_element_stringifiers(&val, "Str")?;
        let val = self.resolve_list_element_stringifiers(&val)?;
        self.stack
            .push(Value::str(crate::runtime::utils::coerce_to_str(&val)));
        Ok(())
    }

    /// Prefix `~` on a shaped built-in instance (a `Duration`, `Date`, ...)
    /// with no user `Str`/`Stringy`: its native `Str` row, resolved once per
    /// receiver shape and registry write generation, as a `$obj.Str` call
    /// site's lane resolves it (`vm_method_site_lane`). The general native
    /// entry re-derives the row and re-asks the override probes on every
    /// call. `None` leaves the call to [`Self::try_native_method`].
    // Cost: O(1) on a memo hit, plus the row's handler.
    fn str_coerce_row_lane(&mut self, val: &Value) -> Option<Result<Value, RuntimeError>> {
        use crate::builtins::method_table;
        let receiver = method_table::Receiver::of(val)?;
        if self.types.find_method_for(val)
            || self.types.wrap_chains_may_reach(val)
            || self.dispatch.native_base_bypass.is_some()
        {
            return None;
        }
        let method = crate::symbol::wk::str_method();
        let generation = self.types.registry_write_generation();
        let row = match self.caches.str_coerce_row {
            Some((r, g, row)) if r == receiver && g == generation => row?,
            _ => {
                let row = method_table::resolve(receiver, method, 0)
                    .filter(|_| !self.native_lever_a_user_override_sym(val, method));
                self.caches.str_coerce_row = Some((receiver, generation, row));
                row?
            }
        };
        let pure = method_table::row(row).is_pure()
            && !method_table::row(row)
                .flags
                .contains(method_table::RowFlags::EFFECTS);
        let result = if pure {
            method_table::invoke(row, val, &[])?
        } else {
            let target = val.clone();
            self.in_method_call(|vm| method_table::invoke_in(row, vm, &target, &[]))?
        };
        Some(self.settle_native_warning(result))
    }

    /// An operand read by value: a `Proxy` (a `:=`-bound `Proxy` variable, or an
    /// element of a native `CArray`) is FETCHed, as rakudo decontainerizes it
    /// (#12782). Tag-probed, so the common non-`Proxy` operand costs one check.
    // Cost: O(1) + the FETCH body's own work when the operand is a Proxy.
    pub(super) fn fetch_proxy_operand(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if value.is_proxy_value() {
            loan_env!(self, auto_fetch_proxy(&value))
        } else {
            Ok(value.hllize_operand())
        }
    }

    /// `value`, or what it FETCHes when it is a `Proxy`.
    // Cost: O(1), plus the FETCH of a Proxy.
    pub(super) fn fetch_operand_proxy(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if value.is_proxy_value() {
            return loan_env!(self, auto_fetch_proxy(&value));
        }
        Ok(value)
    }

    /// The two operands on top of the stack (left, right), a `Proxy` among
    /// them FETCHed and any other value left as it is.
    // Cost: O(1), plus the FETCH of a Proxy.
    pub(super) fn pop_fetched_operands(&mut self) -> Result<(Value, Value), RuntimeError> {
        let right = self.stack.pop().unwrap_or(Value::NIL);
        let left = self.stack.pop().unwrap_or(Value::NIL);
        let left = self.fetch_operand_proxy(left)?;
        Ok((left, self.fetch_operand_proxy(right)?))
    }

    /// A Range endpoint that is a user subclass or role mixin of a
    /// Positional or Associative (`class A is Array`, `[1, 2] but R`) numifies
    /// to its element count, as the built-in containers do (`^$a`, `0..$a`).
    /// An unhandled Failure throws.
    // Cost: O(1) for any other value; a type check for an Instance/Mixin.
    pub(super) fn numify_container_endpoint(
        &mut self,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if let Some(err) = self.failure_to_runtime_error_if_unhandled(&value) {
            return Err(err);
        }
        // A List that has not run yet counts; a `Seq` is no endpoint.
        if value.is_seq_value()
            && matches!(value.view(), ValueView::Seq(body) if matches!(
                body.view(),
                crate::value::SeqView::List | crate::value::SeqView::ItemList
            ))
        {
            return self.seq_operand_count(value);
        }
        let candidate = match value.view() {
            ValueView::Instance { .. } => !value.is_match_instance(),
            ValueView::Mixin(inner, mixins) => {
                crate::value::types::allomorph_type_name(inner, mixins).is_none()
            }
            _ => false,
        };
        if !candidate
            || !(self.type_matches_value("Positional", &value)
                || self.type_matches_value("Associative", &value))
        {
            return Ok(value);
        }
        self.stack.push(value);
        self.exec_num_coerce_op()?;
        Ok(self.stack.pop().unwrap_or(Value::NIL))
    }

    // Cost: O(s), s = string endpoint length, plus the operand's FETCH or coercion.
    pub(super) fn exec_upto_range_op(&mut self) -> Result<(), RuntimeError> {
        let bound = self.stack.pop().unwrap();
        let range = match super::vm_call_autothread::unwrap_junction_value(&bound) {
            Some((kind, bounds)) => {
                let ranges: Result<Vec<Value>, RuntimeError> = bounds
                    .iter()
                    .map(|bound| {
                        self.stack.push(bound.clone());
                        self.exec_upto_range_op()?;
                        Ok(self.stack.pop().unwrap_or(Value::NIL))
                    })
                    .collect();
                Value::junction(kind, ranges?)
            }
            None => self.build_upto_range(bound)?,
        };
        self.stack.push(range);
        Ok(())
    }

    pub(crate) fn build_upto_range(&mut self, bound: Value) -> Result<Value, RuntimeError> {
        // The bound is read by value: a `Proxy` (an element of a native
        // `CArray`) is FETCHed first, as `prefix:<+>` does.
        let bound = loan_env!(self, auto_fetch_proxy(&bound))?.into_deref();
        Self::unhandled_failure_error(&bound)?;
        crate::vm::vm_undefined_operands::refuse_lazy_operand(&bound)?;
        let bound = self.seq_operand_count(bound)?;
        let bound = self.numify_container_endpoint(bound)?;
        let bound = crate::builtins::arith::datetime_as_instant(bound);
        // `(^<3>).max` is the `IntStr`, as that of `0 ..^ <3>` is.
        // So is an object of a class derived from a number type.
        let of_subclass =
            crate::vm::vm_misc_typed_range::held_end(&bound).filter(|held| !held.is_str_value());
        let written = bound
            .as_mixed_in_number()
            .or_else(|| of_subclass.is_some().then(|| bound.clone()));
        let bound = of_subclass.unwrap_or(bound);
        let value = crate::vm::vm_misc_typed_range::scalarize_range_endpoint(bound);
        // An object doing `Real` stays the endpoint (`(^$l).raku` is
        // `0..^EC.new(...)`); iteration reads its `.Bridge` (#20783).
        if matches!(value.view(), ValueView::Bool(_) | ValueView::Enum { .. })
            && super::vm_arith_ops::text_enum_failure(&value).is_none()
            || matches!(value.view(), ValueView::Instance { class_name, .. }
                if class_name == crate::sym!("Duration") || class_name == crate::sym!("Instant"))
            || matches!(value.view(), ValueView::Instance { .. }) && self.is_real_object(&value)
        {
            return Ok(Value::generic_range(Value::int(0), value, false, true));
        }
        let numeric = match value.view() {
            ValueView::Str(text) => {
                crate::vm::vm_misc_typed_range::parse_range_string_endpoint(&text)?
            }
            _ if value.is_numeric() => value,
            _ => {
                self.stack.push(value);
                self.exec_num_coerce_op()?;
                let number = self.stack.pop().unwrap_or(Value::NIL);
                Self::unhandled_failure_error(&number)?;
                // The number of the type object `Duration`.
                if crate::builtins::arith::is_duration(&number) {
                    return Ok(Value::generic_range(Value::int(0), number, false, true));
                }
                number
            }
        };
        if let Some(err) =
            crate::vm::vm_misc_typed_range::check_range_invalid_arg(&Value::int(0), &numeric)
        {
            return Err(err);
        }
        let result = if let Some(i) = numeric.as_int() {
            match written {
                Some(written) => Value::range_with_written_ends(
                    (Value::int(0), numeric),
                    (false, true),
                    (Value::int(0), written),
                ),
                None => crate::builtins::arith::range::int_range(0, i, false, true),
            }
        } else if matches!(
            numeric.view(),
            ValueView::Num(_)
                | ValueView::Rat(_, _)
                | ValueView::FatRat(_, _)
                | ValueView::BigRat(_, _)
                | ValueView::BigInt(_)
        ) {
            match written {
                Some(written) => Value::range_with_written_ends(
                    (Value::int(0), numeric),
                    (false, true),
                    (Value::int(0), written),
                ),
                None => Value::generic_range(Value::int(0), numeric, false, true),
            }
        } else {
            Value::range_excl(0, 0)
        };
        Ok(result)
    }
}
