use crate::compiled_lazy::RoutineBodySlot;
use super::*;
use super::call_site::CallSite;
use super::type_invocation::{coercion_type_literal, impossible_coercion, named_coercion_error};
use crate::symbol::Symbol;
use crate::value::ValueView;

/// A name-based `Routine` value (a proto/multi export with no single
/// candidate to bind, e.g. `my &plan = do { use Test; &plan }` capturing
/// `Test`'s `proto sub plan`) whose own `(package, name)` offers nothing new
/// to try beyond re-searching `name` under the SAME unqualified/`GLOBAL`
/// package that just failed to resolve it. Redispatching such a value via
/// value-call dispatch resolves the identical bare name and finds the
/// identical `env["&name"]` binding again -- an unbounded cycle that
/// stack-overflows instead of raising a catchable error (see
/// `todo/tickets/routine-value-self-recursion-after-import-scope-pop.md`,
/// now `news/2026-08/`; hit once the import scope that installed the
/// original proto/multi has popped, so the registry lookups earlier in this
/// function have already all failed).
///
/// A `Routine` naming a genuinely DIFFERENT, qualified package is not
/// excluded here: `call_sub_value`'s own package-qualified branch may still
/// resolve it there, so redispatching can legitimately find something new.
fn is_dead_end_self_referential_routine(v: &Value, name: &str) -> bool {
    matches!(
        v.view(),
        ValueView::Routine { package, name: rname, .. }
            if rname.as_str() == name && crate::qualified::is_global_package(package)
    )
}

impl Interpreter {
    /// Call what a top-level `use` BELOW the running call imports under `name`
    /// (see [`Self::unit_late_import`]); `None` when it binds nothing.
    // Cost: O(c + s) in the lookup, c = the code's import chains, s = sets in
    // its fallback chains; plus the call.
    fn call_unit_late_import(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        match self.unit_late_import(name)? {
            crate::runtime::lexical_imports::LexicalImport::Code(value) => {
                Some(self.vm_call_on_value(value, args.to_vec(), None))
            }
            crate::runtime::lexical_imports::LexicalImport::Routine(def) => {
                Some(self.call_routine_def(&def, args.to_vec()))
            }
        }
    }

    pub(crate) fn call_function_fallback_with(
        &mut self,
        name: &str,
        args: &[Value],
        mut prefailed: Option<crate::runtime::fallback_prefailed::NoWinner>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        // The re-entrant (EVAL / embedded-block) twin of the VM-side increment
        // dispatch in `exec_call_func_op`: rank the native `++`/`--` candidate
        // set against the user `multi` that made this a call in the first place.
        if let Some(inc_op) =
            crate::runtime::native_increment_dispatch::IncrementOp::from_routine_name(name)
            && self.core_increment_candidate_wins(name, args) == Some(true)
        {
            return self.run_core_increment(inc_op, &args[0]);
        }
        if let Some(op) = name
            .strip_prefix("infix:<")
            .and_then(|s| s.strip_suffix('>'))
        {
            return self.call_infix_routine(Self::normalize_unicode_infix(op), args);
        }
        if let Some(op) = name
            .strip_prefix("prefix:<")
            .and_then(|s| s.strip_suffix('>'))
        {
            if let Some(def) = self.resolve_with_alias_unless_failed(name, args, &mut prefailed, site)? {
                return self.call_routine_def_at(&def, args.to_vec(), site);
            }
            if let Some(callable) = self.env.get(&format!("&{}", name)).cloned() {
                return self.call_sub_value(callable, args.to_vec());
            }
            // The routine of a reduction: `&prefix:<[+]>(1, 2, 3)`.
            if let Some(reduced) = op.strip_prefix('[').and_then(|op| op.strip_suffix(']')) {
                return self.reduce_operands(reduced, args);
            }
            if args.is_empty() {
                if self.has_multi_function(name) || self.has_proto(name) {
                    return Err(self.multi_no_match_error(name, args));
                }
                return Ok(Value::NIL);
            }
            if let Some(result) = self.core_prefix_op(op, &args[0]) {
                return result;
            }
            let arg = args[0].unwrap_varref();
            let normalized = if op == "−" { "-" } else { op };
            return match op {
                "++" => crate::builtins::arith_add(arg.clone(), Value::int(1)),
                "--" => Ok(crate::builtins::arith_sub(arg.clone(), Value::int(1))),
                "|" => self.call_method_with_values(arg.clone(), "Slip", Vec::new()),
                _ => {
                    // Hyper prefix operator, e.g. prefix:<-«> / prefix:<-<<>:
                    // apply the base prefix element-wise (recursing into nested
                    // Iterables, like `>>`).
                    let base = normalized
                        .strip_suffix('\u{00AB}')
                        .or_else(|| normalized.strip_suffix("<<"))
                        .or_else(|| normalized.strip_suffix('\u{00BB}'))
                        .or_else(|| normalized.strip_suffix(">>"))
                        .or_else(|| normalized.strip_prefix('\u{00AB}'))
                        .or_else(|| normalized.strip_prefix("<<"))
                        .or_else(|| normalized.strip_prefix('\u{00BB}'))
                        .or_else(|| normalized.strip_prefix(">>"));
                    if let Some(base) = base
                        && !base.is_empty()
                        && base != normalized
                    {
                        let base_name = format!("prefix:<{}>", base);
                        let items = crate::runtime::value_to_list(arg);
                        let mut results = Vec::with_capacity(items.len());
                        for item in &items {
                            let v = if matches!(
                                item.view(),
                                ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_)
                            ) {
                                self.call_function_fallback(name, std::slice::from_ref(item))?
                            } else {
                                self.call_function_fallback(&base_name, std::slice::from_ref(item))?
                            };
                            results.push(v);
                        }
                        return Ok(Value::array_with_kind(
                            crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                            crate::value::ArrayKind::List,
                        ));
                    }
                    // An operator of the program, none of whose candidates
                    // takes the operand.
                    if self.has_multi_function(name) || self.has_proto(name) {
                        return Err(self.multi_no_match_error(name, args));
                    }
                    Err(RuntimeError::new(format!(
                        "Unknown prefix operator: {}",
                        normalized
                    )))
                }
            };
        }
        if let Some(op) = name
            .strip_prefix("postfix:<")
            .and_then(|s| s.strip_suffix('>'))
        {
            if let Some(def) = self.resolve_with_alias_unless_failed(name, args, &mut prefailed, site)? {
                return self.call_routine_def_at(&def, args.to_vec(), site);
            }
            if let Some(callable) = self.env.get(&format!("&{}", name)).cloned() {
                return self.call_sub_value(callable, args.to_vec());
            }
            if !args.is_empty() {
                let arg = &args[0];
                match op {
                    "i" => {
                        return self
                            .core_postfix_op(op, arg)
                            .expect("postfix:<i> is a core postfix");
                    }
                    // The power that superscript digits write (`2³`).
                    "ⁿ" if args.len() == 2 => {
                        return self.call_function_fallback("infix:<**>", args);
                    }
                    _ => {
                        // Hyper postfix operator, e.g. postfix:<»i>: apply the
                        // base postfix element-wise (recursing into Iterables).
                        let base = op
                            .strip_prefix('\u{00BB}')
                            .or_else(|| op.strip_prefix(">>"))
                            .or_else(|| op.strip_prefix('\u{00AB}'))
                            .or_else(|| op.strip_prefix("<<"))
                            .or_else(|| op.strip_suffix('\u{00BB}'))
                            .or_else(|| op.strip_suffix(">>"))
                            .or_else(|| op.strip_suffix('\u{00AB}'))
                            .or_else(|| op.strip_suffix("<<"));
                        if let Some(base) = base
                            && !base.is_empty()
                            && base != op
                        {
                            let base_name = format!("postfix:<{}>", base);
                            let items = crate::runtime::value_to_list(arg);
                            let mut results = Vec::with_capacity(items.len());
                            for item in &items {
                                let v = if matches!(
                                    item.view(),
                                    ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_)
                                ) {
                                    self.call_function_fallback(name, std::slice::from_ref(item))?
                                } else {
                                    self.call_function_fallback(
                                        &base_name,
                                        std::slice::from_ref(item),
                                    )?
                                };
                                results.push(v);
                            }
                            return Ok(Value::array_with_kind(
                                crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                                crate::value::ArrayKind::List,
                            ));
                        }
                        if self.has_multi_function(name) || self.has_proto(name) {
                            return Err(self.multi_no_match_error(name, args));
                        }
                        // Unknown postfix operator is a syntax error in Raku (X::Syntax::Confused)
                        return Err(RuntimeError::syntax_confused_with_reason(format!(
                            "Bogus postfix: {}",
                            op
                        )));
                    }
                }
            } else {
                if self.has_multi_function(name) || self.has_proto(name) {
                    return Err(self.multi_no_match_error(name, args));
                }
                // Unknown postfix operator with no args is still a syntax error
                return Err(RuntimeError::syntax_confused_with_reason(format!(
                    "Bogus postfix: {}",
                    op
                )));
            }
        }
        // A plain function-call fallback must not treat a name it cannot
        // resolve as a built-in regex character class (`alpha`, `digit`, ...)
        // — that shortcut is only for a grammar start-rule / token-atom
        // caller, which threads `allow_builtin_char_class: true` through the
        // dedicated `eval_token_call_values`/`_at` call sites instead (#9719).
        // A name that has user multi candidates or a proto is a routine whose
        // dispatch just failed: that is X::Multi::NoMatch below, not a call of
        // a same-named token the token lookup reaches through an enclosing
        // package (CSS::Specification::Compiler::Grammars' `multi sub ws`
        // fell to its outer grammar CSS::Specification's `token ws`).
        if !site.invokes_type
            && !(self.has_multi_function(name) || self.has_proto(name))
            && let Some(result) = self.call_declared_regex(name, args)
        {
            return result;
        }
        // An enum declared inside a module is stored by its bare declarator
        // name, while calls in that module may use the package-qualified name
        // (`Lumberjack::Level($value)`). Resolve that spelling before looking
        // up its variants so qualified enum coercions retain their enum type.
        let enum_name = if let Some(key) = self.resolve_enum_type_key(name) {
            Some(Symbol::intern(&key))
        } else {
            let qualified_name = Symbol::intern(name);
            let short = crate::qualified::unqualified_part(qualified_name);
            let owner_known =
                crate::qualified::package_parent(qualified_name).is_some_and(|owner| {
                    let owner = owner.as_str();
                    self.types.has_class(owner) || self.types.has_role(owner) || self.is_declared_package(owner)
                });
            (owner_known && self.types.registry().enum_types.contains_key(short.as_str()))
                .then_some(short)
        };
        let variants = enum_name
            .and_then(|enum_name| self.types.registry().enum_types.get(enum_name.as_str()).cloned());
        if let Some(variants) = variants {
            if site.static_args.type_name_arg
                && let [arg] = args
                && let Some(literal) = coercion_type_literal(name, arg)
            {
                return Ok(literal);
            }
            let Some(first) = args.first().cloned() else {
                return Ok(Value::NIL);
            };
            let enum_name = enum_name.map(|name| name.as_str()).unwrap_or(name);
            if let Some(enum_value) =
                self.coerce_to_enum_variant(enum_name, &variants, first.clone())
            {
                return Ok(enum_value);
            }
            return Ok(enum_no_value_failure(enum_name, first));
        }
        // `Int:D(Str)` names a coercion type too, `Int:D("5")` coerces.
        if let (base, Some(smiley)) = crate::type_smiley::split_type_smiley(name)
            && (self.has_type(base) || crate::runtime::utils::is_known_type_constraint(base))
        {
            let named = if smiley == '_' { base } else { name };
            if site.static_args.type_name_arg
                && let [arg] = args
                && let Some(literal) = coercion_type_literal(named, arg)
            {
                return Ok(literal);
            }
            if let Some(called) = self.call_definite_type(name, args) {
                return called;
            }
        }
        // Calling a type with a written type name names a coercion type
        // (`Str(Any)`, `Child(Parent)`), even when the type declares `CALL-ME`
        // (`roast/S13-overloading/typecasting-long.t`). A type object from
        // anywhere else (`my $a; Int($a)`) is a value to coerce.
        if site.static_args.type_name_arg
            && let [arg] = args
            && (self.has_type(name)
                || crate::runtime::utils::is_known_type_constraint(name)
                || self.types.registry().subsets.contains_key(name)
                || self.types.registry().roles.contains_key(name))
            && let Some(literal) = coercion_type_literal(name, arg)
        {
            return Ok(literal);
        }
        // Invoking a *subset* type object coerces.
        if self.types.is_subset_type_name(name) {
            if let Some(refused) = named_coercion_error(name, args) {
                return Err(refused);
            }
            if let Some(done) = self.call_subset(name, args) {
                return done;
            }
        }
        // `zip` over an unbounded column (an infinite Range, a lazy list):
        // pull the rows instead of materializing it (#9159). An all-finite
        // `zip` keeps the native implementation below.
        if name == "zip"
            && let Some(result) = self.builtin_zip_unbounded(args)?
        {
            return Ok(result);
        }
        // Handle zip:with — zip with a custom combining function
        if name == "zip"
            && args
                .iter()
                .any(|a| matches!(a.view(), ValueView::Pair(k, _) if k == "with"))
        {
            return self.builtin_zip_with(args);
        }
        // A user-declared routine SHADOWS a same-named builtin: in raku a lexical
        // `sub abs` (declared here or imported from a module) wins over CORE's.
        // The native table is consulted below, so without this check the builtin
        // silently ran instead — and only for some shapes, which made it look
        // arbitrary: the VM's named-call path normally runs the user def directly
        // and only falls through to here when its strict builtin-shadow gate
        // (`def_is_otf_compilable`, which rejects a DEFAULT parameter for
        // name-cache reasons — PR #3546) says the def cannot be OTF-compiled. So
        // `sub rotate (Str $s, Int $n = 1) is export` lost every call while the
        // same sub without the default won. Resolution happens through the normal
        // registry lookup, so a name with no user routine costs one miss and
        // reaches the native table exactly as before.
        //
        // `BUILTIN_FUNCTION_NAMES` is not the whole native surface: the arity
        // tables behind `builtins::native_function` answer names it never
        // lists (`pick` among them), so the shadow test also asks whether a
        // user `only` sub is what this call resolves to at all (GH #8064 —
        // without it `sub pick(Int, Int)` lost `pick(1, "two")` to the native
        // `pick`, turning a binding failure into a silent success).
        //
        // Candidates of the program that tie, or one whose `where` died, end
        // the call: the builtin of the name is no way out (#24026).
        if !site.invokes_type
            && let Some(crate::runtime::fallback_prefailed::NoWinner::Raised(e)) =
                prefailed.take_if(|failed| failed.raised())
        {
            return Err(e);
        }
        let user_routine_answers = !site.invokes_type
            && (Self::is_builtin_function(name) || Self::is_core_code_ref_function(name))
            && prefailed.is_none()
            && self.resolve_function_with_alias(name, args, site)?.is_some();
        let user_shadows_builtin = !site.invokes_type
            && (user_routine_answers || self.user_only_sub_hides_builtin(name, args));
        if !user_shadows_builtin {
            // A core routine can be wrapped through its first-class code value
            // (`&term:<time>.wrap: { ... }`). Check the wrap chain before the
            // native-function table, whose direct result would otherwise
            // bypass the wrapper entirely. `is_wrap_dispatching` lets the
            // wrapper's `callsame`/native delegate reach that table without
            // recursing.
            if !site.invokes_type
                && let Some(sub_val) = self.wrapped_sub_for_call(name)
                && !self.dispatch.is_wrap_dispatching(crate::runtime::accessors_state::wrapped_sub_value_id(&sub_val))
            {
                return self.call_sub_value(sub_val, args.to_vec());
            }
            // ADR-0044 D1: `push`/`pop`/`shift`/`unshift`/`append`/`prepend`/
            // `splice` as native function-form routines, reached here
            // whenever the compiler's `CallMethodMut` fast path did not fire
            // (a competing user/imported `multi`, or a call through `&push`
            // / a stored routine value). Checked before `native_function`
            // because these seven have no entry there (they were, until
            // this ADR, purely a compile-time rewrite).
            if let Some(result) = self.try_call_listop_function(name, args) {
                return result;
            }
            let plain = Self::args_of_core_routine(name, args);
            let args = plain.as_deref().unwrap_or(args);
            let name_sym = crate::symbol::Symbol::intern(name);
            let read = self.function_counts(name_sym, args)?;
            let args = read.as_deref().unwrap_or(args);
            // `(Str,).map(&abs)`: the refusals and warnings of an undefined
            // argument, as for a call by name.
            if let Some(result) = self
                .type_object_string_sub_gate(name, args)
                .or_else(|| self.undefined_numeric_sub_gate(name, args))
            {
                return result;
            }
            if let Some(native_result) = crate::vm::try_native_floor_ceiling(
                name_sym,
                args,
                site.literal_native_args,
            )
            .or_else(|| crate::builtins::native_function(name_sym, args))
            {
                return native_result;
            }
            if let Some(native_result) = self.try_native_attribute_trait(name, args) {
                return native_result;
            }
        }
        if name == "substr"
            && !user_shadows_builtin
            && let Some((target, rest)) = args.split_first()
        {
            return self.call_method_with_values(target.clone(), "substr", rest.to_vec());
        }
        if name == "substr-rw"
            && let Some((target, rest)) = args.split_first()
        {
            // The VM hands the source variable's shared cell, if there is one.
            return self.make_substr_rw_proxy(target.clone(), rest);
        }
        // `subbuf-rw($b, ...)` outside an assignment: the same write-through
        // Proxy as the method form (#9216).
        if name == "subbuf-rw"
            && let Some((target, rest)) = args.split_first()
        {
            let buf = target.deref_container();
            if let ValueView::Instance { class_name, .. } = buf.view()
                && crate::runtime::utils::is_buf_like_class(class_name.as_str())
            {
                return self.make_subbuf_rw_proxy(buf, rest, "Int");
            }
            return self.call_method_with_values(buf, "subbuf-rw", rest.to_vec());
        }
        // Coerce user-defined types for builtin functions via .Numeric/.Bridge
        if Self::is_builtin_function(name)
            && args
                .iter()
                .any(|a| matches!(a.view(), ValueView::Instance { .. }))
        {
            let mut coerced_args: Vec<Value> = Vec::with_capacity(args.len());
            let mut all_ok = true;
            for arg in args {
                if let Some(payload) =
                    crate::builtins::native_base::numeric_subclass_payload(arg)
                {
                    // An `Int` subclass's `.Numeric` is the instance itself;
                    // the builtin takes its `Int` payload.
                    coerced_args.push(payload);
                } else if matches!(arg.view(), ValueView::Instance { .. }) {
                    // `Real`'s `Numeric` is the object itself (`Duration`,
                    // `Instant`, `DateTime`): its `Bridge` is the number.
                    let coerced = self
                        .call_method_with_values(arg.clone(), "Numeric", vec![])
                        .and_then(|numeric| {
                            if matches!(numeric.view(), ValueView::Instance { .. }) {
                                self.call_method_with_values(numeric, "Bridge", vec![])
                            } else {
                                Ok(numeric)
                            }
                        })
                        .or_else(|_| self.call_method_with_values(arg.clone(), "Bridge", vec![]));
                    match coerced {
                        Ok(val) => coerced_args.push(val),
                        Err(_) => {
                            all_ok = false;
                            break;
                        }
                    }
                } else {
                    coerced_args.push(arg.clone());
                }
            }
            if all_ok
                && let Some(native_result) = crate::builtins::native_function(
                    crate::symbol::Symbol::intern(name),
                    &coerced_args,
                )
            {
                return native_result;
            }
        }
        if !site.invokes_type
            && let Some(result) = self.call_named_routine(name, args, prefailed, site)
        {
            return result;
        }

        // A bare type name in call position may name a package-qualified
        // declaration: `EVAL 'my role R { has $.x }; 99 but R("ok")'` running
        // under `unit module M` registers `M::R`, and the snippet's own `R(...)`
        // still has to find it. Resolve once here, before every branch below
        // that keys the registry by `name`.
        let qualified_type = self
            .resolve_bare_type_name(name)
            // `resolve_bareword_type_name` also consults the current package
            // chain used by bareword reads.  A lexical class declared inside
            // a loaded module can be visible there even when the module's
            // routine call frame reports GLOBAL to ordinary routine lookup;
            // its coercion call must resolve the same type object as `Foo.^name`.
            .or_else(|| self.resolve_bareword_type_name(name));
        let name: &str = qualified_type.as_deref().unwrap_or(name);

        // Invoking a class or role type object coerces. `has_role`: coercing a
        // role puns it to a class.
        if !args.is_empty() && (self.types.has_class(name) || self.types.has_role(name)) {
            return self.call_user_type(name, args);
        }
        if self.types.has_role(name) {
            return Ok(Value::pair(name.to_string(), Value::array(args.to_vec())));
        }
        if name.starts_with("X::") {
            return Ok(Value::package(Symbol::intern(name)));
        }

        // Check if multi candidates exist for this name (no matching arity/types)
        if !site.invokes_type && self.has_multi_candidates(name) {
            // A proto-less user `multi` named like a core routine adds
            // candidates to CORE's proto rather than replacing it: with the
            // `Die` distribution's `multi sub die(Cool:D $ where
            // .ends-with("\n"))` in scope, `die "plain"` still reaches the
            // builtin. The native table above already served the names it
            // knows; the interpreter-level builtins (`die`, `fail`, `note`,
            // `say`, ...) live in `call_function`'s arms, which raise this
            // same NoMatch for a name they do not serve. (An ambiguity among
            // the user candidates was already raised above.) The arms answer
            // names beyond `BUILTIN_FUNCTION_NAMES` too (`await`, `sleep`):
            // Future's `multi await(Future $f) is export` left
            // `await $promise` with only its own candidate.
            if Self::is_builtin_routine_name(name) {
                // The user candidates may alias an argument's variable, so it
                // arrives as a variable reference; an arm reads the value
                // (`reduce(&infix:<+>, ...)` found no callable in one).
                let args: Vec<Value> = args
                    .iter()
                    .cloned()
                    .map(crate::runtime::types::unwrap_varref_value)
                    .collect();
                self.reify_map_grep_seq_args(&args)?;
                return self.call_function_arms(name, args, None);
            }
            return Err(self.multi_no_match_error(name, args));
        }

        if !args.is_empty()
            && super::type_invocation::is_typed_quanthash(name)
            && let Some(made) = self.coerce_by_core_new(name, args)
        {
            return made;
        }

        if matches!(name, "DateTime" | "Date") && args.len() == 1 {
            return self.coerce_to_moment(name, &args[0]);
        }

        // Fallback: if name is a known class/role with CALL-ME, invoke it on the type object.
        // When called with no args (e.g. A()), Raku treats it as a coercion type literal
        // rather than invoking CALL-ME — only A.() (dotted form) invokes CALL-ME with no args.
        if !args.is_empty()
            && ((self.types.has_class(name) && self.has_user_method(name, "CALL-ME"))
                || (self.types.has_role(name) && self.types.role_has_method(name, "CALL-ME")))
        {
            return self.call_method_with_values(
                Value::package(Symbol::intern(name)),
                "CALL-ME",
                args.to_vec(),
            );
        }

        // TypeName() with no args produces a coercion type TypeName(Any).
        // Also handles a type smiley: `Int:D()` -> `Int:D(Any)`.
        if args.is_empty() {
            let (base, smiley) = crate::runtime::types::strip_type_smiley(name);
            // A bound generic type parameter (`T()` / `T:D()` inside a role method
            // where `T` -> `Int`) forms `Int(Any)` / `Int:D(Any)`.
            if let Some(v) = self.type_name_binding(base)
                && let ValueView::Package(pkg) = v.view()
            {
                let resolved = format!("{}{}(Any)", pkg.resolve(), smiley.unwrap_or(""));
                return Ok(Value::package(Symbol::intern(&resolved)));
            }
            if self.has_type(base)
                || crate::runtime::utils::is_known_type_constraint(base)
                || self.types.registry().subsets.contains_key(base)
                || self.types.registry().roles.contains_key(base)
            {
                return Ok(Value::package(Symbol::intern(&format!("{name}(Any)"))));
            }
        }

        // The arms below look a routine up.
        if site.invokes_type {
            if let Some(refused) = native_type_call_error(name, args) {
                return Err(refused);
            }
            if let Some(done) = self.call_core_type(name, args) {
                return done;
            }
        }

        // comb($matcher, $str) or comb($matcher, $str, $limit)
        if name == "comb"
            && let [matcher, text, limit @ ..] = args
        {
            return self.comb_routine(matcher, text, limit);
        }

        // An `nqp::` op mutsu does not implement must NOT fall through to the
        // package-prefix strip below, because Raku almost always has a same-named
        // builtin with *different* semantics — `nqp::index("hello", "z")` reached
        // Raku's `index` and returned Nil where nqp yields -1. A silent wrong
        // answer is worse than an error, and nqp code branches on exactly these
        // values (`!= -1`). The ops mutsu really does implement (`nqp::atkey`,
        // `nqp::atpos`, `nqp::ordat`, `nqp::gethostname`, `nqp::bindattr`) are
        // matched earlier under their full name, so they are unaffected.
        //
        // The `nqp::` namespace is reserved and its op set is documented, so
        // rejecting an unimplemented one is safe. (The general case —
        // `Foo::Bar::index(…)` also reaching the builtin, where raku says "Could
        // not find symbol '&index' in 'GLOBAL::Foo::Bar'" — is the same shape but
        // a wider blast radius; see todo/tickets/nqp-op-aliasing-and-sha1.md.)
        if let Some(op) = name.strip_prefix("nqp::") {
            // `dispatch_nqp_op` is the single entry point (runtime/nqp_ops_builtin.rs):
            // the interpreter-coupled ops first, then the value table, then the
            // loud unsupported-op error. Reaching here at all means some caller
            // bypassed the earlier short-circuits in `call_function` and the VM's
            // call opcode; the answer must still be the same one.
            return self.dispatch_nqp_op(op, args);
        }

        // A package-qualified call that reached this fallback resolves to
        // nothing. It does NOT retry under its short name.
        //
        // It used to, whenever mutsu had anything declared under that short
        // name, and that was a silent wrong-routine dispatch: `sub zzz($n) {…};
        // NoSuchPkg::zzz(1)` answered 2 where raku says "Could not find symbol
        // '&zzz' in 'GLOBAL::NoSuchPkg'". A typo'd or stale package qualifier
        // called the caller's own same-named routine and returned a plausible
        // answer. (An earlier round had already stopped the strip from reaching
        // *builtins* — `Foo::Bar::index("hello", "l")` returning 2 — but left it
        // reaching user routines and short-name-registered types.)
        //
        // Nothing legitimate depends on it: a package mutsu DOES know has
        // already had its chance through the registry, where a module's `our
        // sub` is found and its plain `sub` is correctly `my`-scoped and
        // invisible, exactly as raku scopes them. A package qualifier is not a
        // decoration to be discarded.
        if let Some((package, short_name)) = crate::qualified::split_qualified(Symbol::intern(name))
        {
            // A lexical constant naming a package (`my constant Meta =
            // A::Meta; Meta::index()`) is a valid qualifier: retry under the
            // package it stands for.
            if let Some(real) = self.resolve_package_alias_prefix(name) {
                return self.call_function(&real, args.to_vec());
            }
            // A package declared inside an enclosing package of the running
            // code (`Q::k` in a method of `M::C` names `M::Q::k`).
            if let Some(real) = self.enclosing_qualified_routine_name(name) {
                return self.call_function(&real, args.to_vec());
            }
            // A short type name the running code imported (`Debug::debug` in
            // a method of an anonymous class a module built, whose env does
            // not bind `Debug`), read the way the bare word `Debug` is
            // (#20519).
            if let Some(real) = self.qualified_through_bareword_type(name)
                && self.has_function(&real)
            {
                return self.call_function(&real, args.to_vec());
            }
            // An `our sub` declared in a package by an `EVAL` unit: the unit's
            // routine table is rolled back, but the package stash it published
            // to is shared with the caller (`EVAL q[package P { our sub f {} }];
            // P::f()`), so the persistent our-scoped table answers.
            // Another thread's `our sub` was published to the same stash
            // (ADR-17216 slice 4b).
            if let Some(code) = self.our_code_behind_lexical(Symbol::intern(name)) {
                return self.vm_call_on_value(code, args.to_vec(), None);
            }
            let our_def = self.our_scoped_routine(Symbol::intern(name));
            if let Some(def) = our_def {
                let sub_val = self.sub_value_from_function_def((*def).clone());
                return self.vm_call_on_value(sub_val, args.to_vec(), None);
            }
            // A code object a routine or closure assigned to `&Pkg::name`
            // lives in the package stash, the `our` store (#20580).
            if let Some(code) = self.package_code_stash_entry(name) {
                return self.vm_call_on_value(code, args.to_vec(), None);
            }
            // `GLOBAL::f(1)`: an `our proto` of a block that has ended.
            if crate::qualified::is_global_package(package)
                && let Some(code) = self.package_code_variable(name, short_name.as_str())
            {
                return self.vm_call_on_value(code, args.to_vec(), None);
            }
            return Err(self.types.no_such_qualified_symbol(package.as_str(), short_name.as_str()));
        }

        // A sub declared lexically in a block, called from a closure that
        // escaped it: block exit restored the routine registry, so nothing
        // above could resolve the name, but the closure's captured env still
        // carries the Sub under a reserved key. Last resort, after every
        // registry path (see `BLOCK_LEXICAL_SUB_PREFIX`).
        if let Some(sub_val) = self
            .env
            .get_block_sub_sym(Symbol::intern(&format!(
                "{}{name}",
                crate::env::BLOCK_LEXICAL_SUB_PREFIX
            )))
            .cloned()
        {
            return self.vm_call_on_value(sub_val, args.to_vec(), None);
        }

        // A routine a `sub EXPORT` hook handed the running unit's top-level
        // `use`, called from a closure that outlived the frame holding its env
        // alias (a lazy `map` callback, #14385).
        if let Some(sub_val) = self.unit_hook_routine(name) {
            return self.vm_call_on_value(sub_val, args.to_vec(), None);
        }

        // A routine a top-level `use` BELOW this call imports: Raku binds the
        // `use` at compile time, so a name nothing else resolved still means it.
        if let Some(result) = self.call_unit_late_import(name, args) {
            return result;
        }

        // A term an `EXPORT` hook handed over that holds a type object:
        // `T(3.5)` coerces to the type and `T()` names the coercion.
        if let Some(term) = self.imported_term(name).or_else(|| self.imported_type_term(name)) {
            match term.view() {
                ValueView::Nil if args.is_empty() => {
                    return Ok(Value::package(crate::sym!("Nil(Any)")));
                }
                ValueView::Nil => return Ok(Value::NIL),
                ValueView::Package(of) if of.as_str() != name => {
                    return self.call_function(of.as_str(), args.to_vec());
                }
                _ => {}
            }
        }

        // A CORE term constant called as a routine is `X::Undeclared` naming
        // `&name`, not the undeclared-routine class -- see CORE_TERM_CONSTANTS.
        if crate::runtime::undeclared_routines::CORE_TERM_CONSTANTS.contains(&name) {
            return Err(RuntimeError::undeclared_variable(&format!("&{name}")));
        }

        if let Some(refused) = native_type_call_error(name, args) {
            return Err(refused);
        }
        if let Some(done) = self.call_core_type(name, args) {
            return done;
        }
        // A core routine that no implementation took, for the number of its
        // arguments, exists all the same (#23218).
        if let Some(arity) = crate::builtins::rakudo_protos::proto_arity(name) {
            let given = args
                .iter()
                .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
                .count();
            if !arity.takes(given) {
                return Err(RuntimeError::new(arity.mismatch_message(given)));
            }
        }

        if let Some(refused) = name
            .strip_prefix("infix:<")
            .and_then(|op| op.strip_suffix('>'))
            .and_then(crate::runtime::removed_operators::removed_infix_error)
        {
            return Err(refused);
        }

        // Rakudo declares the string shifts for `Str:D, Int:D` alone, and has
        // no body for them yet.
        if let "~<" | "~>" | "infix:<~<>" | "infix:<~>>" = name {
            let op = if name.contains("~<") { "infix:«~<»" } else { "infix:«~>»" };
            if let [text, count] = args
                && text.with_deref(|v| v.is_str_value())
                && matches!(count.deref_container().view(), ValueView::Int(_) | ValueView::BigInt(_))
            {
                return Err(RuntimeError::typed(
                    "X::NYI",
                    [
                        ("feature".to_string(), Value::str_from(op)),
                        (
                            "message".to_string(),
                            Value::str(format!("{op} not yet implemented. Sorry.")),
                        ),
                    ]
                    .into_iter()
                    .collect(),
                ));
            }
            return Err(self.multi_no_match_error(op, args));
        }

        // `sqrt($cool)` is `$cool.Numeric.sqrt`.
        if let [arg] = args
            && arg.is_instance_value()
            && crate::builtins::is_cool_numeric_function(name)
            && self.type_matches_value("Cool", arg)
        {
            let number = self.call_reader(arg, "Numeric")?;
            if !number.is_instance_value() {
                return self.call_function(name, vec![number]);
            }
        }

        let suggestions = self.types.suggest_routine_names(name);
        Err(RuntimeError::undeclared_routine_symbols(
            name,
            format!("Unknown function: {}", name),
            suggestions,
        ))
    }

    /// If the leading component of the qualified `name` is a lexical (or
    /// package) constant bound to a package type object, `name` rewritten with
    /// that package substituted (`Meta::index` -> `A::Meta::index`).
    // Cost: O(n) in the length of `name`, one env lookup.
    pub(crate) fn resolve_package_alias_prefix(&self, name: &str) -> Option<String> {
        self.package_alias_prefix(name, false)
    }

    /// [`Self::resolve_package_alias_prefix`] restricted to a head that is a
    /// `constant` term. A bareword reaches this before any other resolution,
    /// so a head that is a declared type itself (a lexical `my role Tuxic`,
    /// whose env binding is its mangled storage name) must not be rewritten:
    /// `Tuxic::Legacy` names the nested role, not an alias.
    // Cost: O(n) in the length of `name`, one env lookup.
    pub(crate) fn resolve_constant_package_alias_prefix(&self, name: &str) -> Option<String> {
        self.package_alias_prefix(name, true)
    }

    fn package_alias_prefix(&self, name: &str, constants_only: bool) -> Option<String> {
        use crate::qualified::{package_ancestors, package_parent, qualified};
        // A name with no `:` has no package part to alias.
        if !name.as_bytes().contains(&b':') {
            return None;
        }
        let name_sym = Symbol::intern(name);
        // The outermost enclosing package of `name` is its leading component.
        let head = package_ancestors(package_parent(name_sym)?).last()?;
        // A `constant` is a term (#9962), reached through `type_name_binding`.
        let binding = if constants_only {
            self.term_binding_sym(head)
        } else {
            self.type_name_binding(head.as_str())
        };
        let pkg = match binding {
            Some(value) => match value.deref_container().view() {
                ValueView::Package(pkg) => pkg,
                _ => return None,
            },
            // A module-scope short name a `use` installed for a package declared
            // under a longer name (`unit module A::B::Fac is export`), which the
            // module's own routines keep after the load restores the importer.
            //
            // On the bareword (constants-only) path only an *enum* alias is
            // taken (`Level::error` in a module that did `use A::Level`): a
            // package alias there would turn the GLOBAL `Template::Jinja2`
            // into `LLM::Chat::Template::Jinja2` inside a class declared under
            // that compound name, which the bareword resolver's own package
            // rules decide instead.
            None => {
                let target = self
                    .lookup_in_running_package(&self.types.package_type_aliases, head.as_str())?;
                let is_enum = self.types.registry().enum_types.contains_key(target.as_str());
                // A package a same-named inner type published (#13940) is
                // the head's meaning on the bareword path too.
                if !is_enum
                    && (constants_only || !self.is_declared_package(target))
                    && !self.module.is_published_outer_package(head.as_str(), target)
                {
                    return None;
                }
                Symbol::intern(target)
            }
        };
        if pkg == head || crate::qualified::is_full_name_near(name, pkg) {
            return None;
        }
        // On the bareword path a binding that is merely another type of the
        // head's own name (`G::U::Style`, which an importer's `use` bound) is
        // no alias when a type spelled exactly as the head is declared too
        // (the `Style` whose `Style::Default` the running code imported): the
        // bareword resolver's package rules decide between them (#20523).
        if constants_only
            && crate::qualified::unqualified_part(pkg) == head
            && self.has_type_direct(head.as_str())
        {
            let rest = Symbol::intern(&name[head.as_str().len() + 2..]);
            let rewritten = qualified(pkg, rest);
            // Only when the name's own package (`Style::Default`) is a type
            // under the head and not under the rewrite (`G::U::Style::Default`).
            if package_parent(name_sym).is_some_and(|p| self.has_type_direct(p.as_str()))
                && !package_parent(rewritten).is_some_and(|p| self.has_type_direct(p.as_str()))
            {
                return None;
            }
        }
        // Skip the head and its `::` separator.
        let rest = Symbol::intern(&name[head.as_str().len() + 2..]);
        let real = qualified(pkg, rest);
        if !pkg.as_str().contains('\0') && self.names_package_beside_alias(name_sym, real, head) {
            return None;
        }
        Some(real.as_str().to_string())
    }

    /// Whether `name` names a declared package under `head`, or a member of
    /// one, that its rewrite `real` through the alias `head` does not: a class
    /// `D::JSON` imported as `JSON` leaves the module `JSON::Fast` its name
    /// (#23391).
    // Cost: O(d) package probes, d = depth of `name`.
    fn names_package_beside_alias(&self, name: Symbol, real: Symbol, head: Symbol) -> bool {
        use crate::qualified::package_parent;
        let (mut written, mut rewritten) = (Some(name), Some(real));
        while let (Some(w), Some(r)) = (written, rewritten) {
            if w == head {
                return false;
            }
            if self.is_declared_package(w.as_str()) {
                return !self.is_declared_package(r.as_str());
            }
            (written, rewritten) = (package_parent(w), package_parent(r));
        }
        false
    }

    /// `pkg::short` where `pkg` is a package that resolves as a type only under
    /// a longer name (a `use` of a module's `our class Packet::Sub` under
    /// `unit package M`): `short` as that package's nested type, found as the
    /// one registered type named `<outer>::pkg::short`. Rakudo's GLOBAL merge
    /// of the loaded module exposes the whole `Packet::` stash the same way.
    /// Only reached where the lookup would otherwise fail, so the scan of the
    /// type table costs nothing on a successful resolution.
    // Cost: O(c * |name|), c = registered classes and roles, on the error path only.
    pub(crate) fn nested_type_via_package_binding(&self, pkg: &str, short: &str) -> Option<Value> {
        if !self.has_type(pkg) {
            return None;
        }
        let suffix = format!("::{pkg}::{short}");
        let reg = self.types.registry();
        let mut found = reg
            .classes
            .keys()
            .chain(reg.roles.keys())
            .filter(|k| k.ends_with(suffix.as_str()));
        let first = found.next()?;
        found
            .next()
            .is_none()
            .then(|| Value::package(Symbol::intern(first)))
    }

}

impl crate::runtime::type_state::TypeState {
    /// raku's error for a qualified call whose short name resolves to nothing:
    /// `Could not find symbol '&index' in 'GLOBAL::Foo::Bar'` (an `X::AdHoc`).
    /// A package raku knows about is named bare — `class C {}; C::foo()` says
    /// `in 'C'` — while one it has never seen is reported under `GLOBAL::`.
    /// Is `package` a package mutsu actually registered (class, role, module,
    /// or a declared stub)? An unknown one is what raku reports as
    /// `GLOBAL::Foo::Bar`, and it is the only case in which a qualified call
    /// may retry under its short name.
    pub(crate) fn is_known_package(&self, package: &str) -> bool {
        !package.is_empty()
            && (self.has_class(package)
                || self.has_role(package)
                || self.registry().package_kinds.contains_key(package)
                || self.registry().package_stubs.contains(package))
    }

    pub(crate) fn no_such_qualified_symbol(&self, package: &str, short_name: &str) -> RuntimeError {
        // An explicitly written `GLOBAL::` qualifier resolves through the
        // pseudo-package, and raku then names the symbol without its `&` sigil:
        // `GLOBAL::index(…)` is "Could not find symbol 'index' in 'GLOBAL'",
        // while `Foo::Bar::index(…)` is "'&index' in 'GLOBAL::Foo::Bar'".
        let (package, sigil) = match package.strip_prefix("GLOBAL::") {
            Some(rest) => (rest, ""),
            None if Symbol::intern(package) == crate::symbol::wk::global_package() => ("", ""),
            None => (package, "&"),
        };
        let known = self.is_known_package(package);
        let package = super::lexical_package_keys::written_package_name(package);
        let qualified = if package.is_empty() {
            "GLOBAL".to_string()
        } else if known {
            package.to_string()
        } else {
            format!("GLOBAL::{package}")
        };
        RuntimeError::new(format!(
            "Could not find symbol '{sigil}{short_name}' in '{qualified}'"
        ))
    }
}

impl Interpreter {
    /// `Version("1.2")`, `Cool(3)`: a call of a core type no routine or
    /// earlier arm answered is a coercion to it. A value that already is of the
    /// type stays itself, then the value's method of the type's name decides.
    /// `None` when `name` is no core type or there is no argument.
    // Cost: O(log t) for a name that is no core type, else one method call;
    // t = core type names.
    fn call_core_type(&mut self, name: &str, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
        if args.is_empty() || !crate::core_type_names::contains(name) {
            return None;
        }
        let refusal = match name {
            "Nil" => return Some(Ok(Value::NIL)),
            "Block" | "Code" => Some(format!("Cannot invoke a {name} type object")),
            "Routine" | "Sub" | "Operator" | "Method" | "Submethod" | "Regex" | "Junction" => Some(format!(
                "Cannot look up attributes in a {name} type object. Did you forget a '.new'?"
            )),
            _ => None,
        };
        if let Some(message) = refusal {
            return Some(Err(RuntimeError::new(message)));
        }
        if let Some(refused) = named_coercion_error(name, args) {
            return Some(Err(refused));
        }
        let coercee = match args {
            [arg] => arg.clone(),
            _ => Value::array(args.to_vec()),
        };
        if self.type_matches_value(name, &coercee) {
            return Some(Ok(coercee));
        }
        // The core subset: `Int` coerces, then its `where` decides.
        if name == "UInt" {
            return Some(
                self.call_function_at("Int", vec![coercee.clone()], &CallSite::of_type())
                    .and_then(|int| self.checked_coercion(name, name, &coercee, "Int", int)),
            );
        }
        if matches!(name, "Instant" | "Scalar") {
            return Some(match self.call_method_with_values(coercee, name, vec![]) {
                Err(err) if err.is_method_not_found_for(name) => Err(
                    crate::runtime::native_ctor::arguments::cannot_new(Symbol::intern(name)),
                ),
                done => done,
            });
        }
        if matches!(name, "Version" | "Duration") {
            let ty = Value::package(Symbol::intern(name));
            return Some(self.call_method_with_values(ty, "new", vec![coercee]));
        }
        match self.call_method_with_values(coercee.clone(), name, vec![]) {
            Err(err) if err.is_method_not_found_for(name) => {
                let source = crate::runtime::types::diagnostic_type_name(&coercee);
                Some(Err(impossible_coercion(
                    &source,
                    name,
                    "no acceptable coercion method found",
                )))
            }
            done => Some(done),
        }
    }
}

/// The error of calling a native type (`num(3)`): rakudo reads it as a
/// coercion to that type, and a native type has none.
/// `None` when `name` is no native type of the setting or there is no argument.
// Cost: O(log t), t = core type names.
fn native_type_call_error(name: &str, args: &[Value]) -> Option<RuntimeError> {
    use crate::native_types::{
        is_native_int_coerce_method, is_native_int_type, is_native_type_name,
    };
    let base = name
        .strip_suffix(":D")
        .or_else(|| name.strip_suffix(":U"))
        .or_else(|| name.strip_suffix(":_"))
        .unwrap_or(name);
    if args.is_empty()
        || !(is_native_type_name(base) || is_native_int_type(base))
        || !crate::core_type_names::contains(base)
    {
        return None;
    }
    if let Some(refused) = named_coercion_error(name, args) {
        return Some(refused);
    }
    let source = match args {
        [arg] => crate::runtime::types::diagnostic_type_name(arg),
        _ => "List".to_string(),
    };
    if let [arg] = args
        && matches!(arg.view(), ValueView::Package(_))
        && base != "array"
    {
        return Some(if base == "str" {
            RuntimeError::new(format!("Cannot unbox a type object ({source}) to a str."))
        } else {
            impossible_coercion(&source, name, "no acceptable coercion method found")
        });
    }
    let hint = match base {
        "array" => return Some(RuntimeError::new("array *must* be parameterized")),
        "str" if source == "Str" => {
            return Some(RuntimeError::new("Cannot instantiate a native type"));
        }
        "str" => {
            return Some(RuntimeError::new(format!(
                "This type cannot unbox to a native string: P6opaque, {source}"
            )));
        }
        // The method of the native type's name answers a boxed integer, which
        // is not of that type.
        _ if is_native_int_coerce_method(base) => {
            let boxed = if source == "Int" && base != "uint" {
                "BOOTInt"
            } else {
                "Int"
            };
            format!("method {base} returned an instance of {boxed}")
        }
        _ => "no acceptable coercion method found".to_string(),
    };
    Some(impossible_coercion(&source, name, &hint))
}

impl Interpreter {
    /// The routine half of [`Self::call_function_fallback_with`]: the callable
    /// bound to `name` through a `CALL-ME` role, a proto, a wrap chain, the
    /// registry or an `&name` binding. `None` when no routine has the name.
    // Cost: one registry resolution of `name` plus the call.
    fn call_named_routine(
        &mut self,
        name: &str,
        args: &[Value],
        mut prefailed: Option<crate::runtime::fallback_prefailed::NoWinner>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Option<Result<Value, RuntimeError>> {
        // Check if there's a callable with CALL-ME override (from trait_mod mixin)
        // before proto dispatch, as CALL-ME takes precedence over multi dispatch.
        if let Some(callable) = self.env.get(&format!("&{}", name)).cloned()
            && let ValueView::Mixin(_, mixins) = callable.view()
        {
            for key in mixins.keys() {
                if let Some(role_name) = key.strip_prefix("__mutsu_role__")
                    && self.types.role_has_method(role_name, "CALL-ME")
                {
                    return Some(self.call_method_with_values(
                        callable.clone(),
                        "CALL-ME",
                        args.to_vec(),
                    ));
                }
            }
        }
        if let Some(callable) = self.call_me_routine_for_name(name) {
            return Some(self.call_method_with_values(callable, "CALL-ME", args.to_vec()));
        }
        if let Some((proto_name, proto_def)) = self.resolve_proto_function_with_alias(name) {
            // A `{*}`-only proto whose candidates were never registered under
            // this spelling (`Red::Database`'s `proto database`, whose multis
            // live in the module's own scope) is no routine the call can reach:
            // a `use` BELOW the call that imports the name answers it (#15246).
            if self.is_candidate_less_proto(&proto_name)
                && let Some(result) = self.call_unit_late_import(name, args)
            {
                return Some(result);
            }
            if proto_def.compiled_fn().is_some()
                && let Some(result) = self.vm_try_run_resolved_proto_body(
                    &proto_name,
                    &proto_def,
                    args.to_vec(),
                    &crate::opcode::CompiledFns::default(),
                    site,
                )
            {
                return Some(result);
            }
            return Some(self.call_proto_function(&proto_name, &proto_def, args, site));
        }
        // Check wrap chain for named function calls
        if let Some(sub_val) = self.wrapped_sub_for_call(name)
            && !self.dispatch.is_wrap_dispatching(crate::runtime::accessors_state::wrapped_sub_value_id(&sub_val))
        {
            return Some(self.call_sub_value(sub_val, args.to_vec()));
        }
        let resolved = match self.resolve_with_alias_unless_failed(name, args, &mut prefailed, site) {
            Ok(resolved) => resolved,
            Err(err) => return Some(Err(err)),
        };
        if let Some(def) = resolved {
            // Collect remaining candidates for callsame/nextcallee/callwith.
            // Use all multi candidates (not just matching ones) because callwith()
            // can re-dispatch with different arguments.
            let all_candidates =
                self.resolve_all_multi_candidates_cached_sym(name, Symbol::intern(name));
            // Being a `multi` at all is what establishes a dispatcher, not
            // having somewhere to defer to: `nextsame`/`callsame` in the LAST
            // (or only) candidate is legal in rakudo and evaluates to Nil.
            // Push the frame whenever this name has multi candidates, even
            // when the winner filter leaves `remaining` empty — otherwise
            // `dispatch_next_candidate` falls through to "not in the dynamic
            // scope of a dispatcher". A plain sub (no multi candidates) still
            // pushes nothing, so its `nextsame` correctly dies. Mirrors the
            // same rule in `push_multi_dispatch_frame`; this call path is the
            // one a Callable *value* (`&e`, `my &c = &e; c()`) takes.
            let pushed_dispatch = !all_candidates.is_empty();
            // ADR-0112 Step 1: a TRIR `CallGen` armed an observer for this
            // name. This is the branch that picks one plain routine by name,
            // so what it picked is what the site may link to. Taken either
            // way, so a nested dispatch cannot record into the outer site.
            if let Some(armed) = self.trir.gen_links.observe.take()
                && armed == def.name
                && !pushed_dispatch
            {
                self.trir.gen_links.observed = def.compiled_fn().cloned();
            }
            let def_fp = def.body_fingerprint();
            if pushed_dispatch {
                // Compare through the memoized fingerprint (plan-seeded for
                // body-less plan-derived defs, ADR-0019 C6e-3) so the current
                // candidate is always recognized and excluded. The exclusion is
                // lazy (#8727): `MultiRemaining` skips it while walking, so the
                // filtered copy this used to build never has to exist.
                self.note_family_value_call(Symbol::intern(name), args, &def, site);
                let remaining = super::MultiRemaining::new(all_candidates, Some(def_fp));
                let rw_params =
                    super::builtins_dispatch_next::rw_scalar_positional_params(&def.param_defs);
                let dispatch_token = self.dispatch.next_dispatch_token();
                self.dispatch.multi_dispatch_stack.push((
                    name.to_string(),
                    remaining,
                    args.to_vec(),
                    rw_params,
                    dispatch_token,
                ));
            }
            self.dispatch.push_samewith_context(name, None, None);
            // The named definition uses its attached bytecode or the cached compile entry.
            let fold_is_rw = !Self::routine_is_rw_capable(&def);
            // #13183: a multi winner's `where` clauses and subset
            // predicates already ran against these exact arguments to make
            // it the winner (a value-dependent candidate is never served
            // from a type-keyed cache), so its bind may trust that verdict,
            // as `dispatch_func_call_inner` does (#8697). A lone sub's
            // resolution runs no candidate matching, so it is not armed.
            let trusted = pushed_dispatch
                && def
                    .param_defs
                    .iter()
                    .any(|pd| self.types.param_runs_constraint_predicate(pd));
            let result =
                self.call_routine_def_at(&def, args.to_vec(), &site.trusting_constraints(trusted));
            self.dispatch.pop_samewith_context();
            if pushed_dispatch {
                self.dispatch.multi_dispatch_stack.pop();
            }
            return Some(result.and_then(|v| {
                let v = if Self::routine_is_rw_capable(&def) {
                    // Preserve a writable Proxy for the caller instead of
                    // letting the VM fetch it as a plain value.
                    if matches!(v.view(), ValueView::Proxy { .. }) {
                        let (fetcher, storer, subclass, _) = v.into_proxy_parts().unwrap();
                        Value::proxy_parts(fetcher, storer, subclass, true)
                    } else {
                        v
                    }
                } else {
                    v
                };
                self.maybe_fetch_rw_proxy(v, fold_is_rw)
            }));
        }
        // Check for callable in env (e.g. &name) before proto dispatch failure.
        // This handles subs with CALL-ME mixed in via trait_mod.
        let code_sigil_key = format!("&{}", name);
        // A module's top-level `constant &Pkg::name` is a package symbol, not
        // a frame-env entry (ADR-12529 phase 1).
        // (Read through the Scalar cell of a parse-time `BEGIN`'s copy of a
        // scope's `my &name`, #20166.)
        let callable_from_code_sigil = self.env.get(&code_sigil_key).map(Value::deref_container).or_else(|| {
            crate::qualified::is_qualified_str(name)
                .then(|| self.toplevel_package_symbol(&code_sigil_key))
                .flatten()
        });
        let callable_from_plain = self.env.get(name).cloned();
        if let Some(callable) = callable_from_code_sigil
            .filter(|v| {
                (matches!(v.view(), ValueView::Sub(_) | ValueView::WeakSub(_))
                    && !self.is_live_family_dispatcher(v, name))
                    || (matches!(v.view(), ValueView::Routine { .. })
                        && !is_dead_end_self_referential_routine(v, name))
                    // A `&name` bound to a `Callable` object (`for @its -> &it
                    // { it |%p }` over instances with a `CALL-ME`, as in
                    // Test::Describe) is invoked through it.
                    || match v.view() {
                        ValueView::Instance { class_name, .. } => {
                            self.types.class_has_method(class_name.as_str(), "CALL-ME")
                        }
                        _ => false,
                    }
            })
            .or_else(|| {
                callable_from_plain.filter(|v| {
                    (matches!(v.view(), ValueView::Sub(_) | ValueView::WeakSub(_))
                        && !self.is_live_family_dispatcher(v, name))
                        || (matches!(v.view(), ValueView::Routine { .. })
                            && !is_dead_end_self_referential_routine(v, name))
                })
            })
        {
            // Running a family's dispatcher re-enters resolution of the family:
            // note it, so a nested call that finds no candidate does not come
            // back through it (`is_live_family_dispatcher`).
            let through_dispatcher = Self::is_family_dispatcher_of(&callable, name);
            if through_dispatcher {
                self.dispatch
                    .family_dispatchers_in_flight
                    .push(Symbol::intern(name));
            }
            let result = self.vm_call_on_value(callable, args.to_vec(), None);
            if through_dispatcher {
                self.dispatch.family_dispatchers_in_flight.pop();
            }
            return Some(result);
        }
        // A qualified call to a multi declared in a package nested in an
        // enclosing package of the running code (`Q::k` in a method of `M::C`
        // names `M::Q::k`) has no candidates under the name as written.
        if crate::qualified::is_qualified(Symbol::intern(name))
            && let Some(real) = self.enclosing_qualified_routine_name(name)
        {
            return Some(self.call_function(&real, args.to_vec()));
        }
        if self.has_proto(name) {
            return Some(Err(self.multi_no_match_error(name, args)));
        }
        None
    }
}

/// The `Failure` a coercion into the enum `enum_name` answers for a `value`
/// none of its variants has (`E(7)`, `my E() $e = 7`).
// Cost: O(n), n = length of the value's string form.
pub(crate) fn enum_no_value_failure(enum_name: &str, value: Value) -> Value {
    // A type object and a regex have no text.
    let text = if value.is_package_value() || Interpreter::is_regex_like_value(&value) {
        String::new()
    } else {
        value.to_string_value()
    };
    let msg = format!(
        "No value '{text}' found in enum {}",
        crate::value::type_arg_display_name(enum_name)
    );
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg));
    attrs.insert(
        "type".to_string(),
        Value::package(Symbol::intern(enum_name)),
    );
    attrs.insert("value".to_string(), value);
    let ex = Value::make_instance(crate::sym!("X::Enum::NoValue"), attrs);
    let mut failure_attrs = std::collections::HashMap::new();
    failure_attrs.insert("exception".to_string(), ex);
    crate::value::failure_class::new_failure(failure_attrs)
}
