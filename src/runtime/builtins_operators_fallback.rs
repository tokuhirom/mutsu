use super::*;
use crate::meta_ns::MetaNs;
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
            if rname.resolve() == name && crate::qualified::is_global_package(package)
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
        mut prefailed: Option<RuntimeError>,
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
            if args.is_empty() {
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
                _ => {
                    // Auto-generated reduction prefix: prefix:<[op]>
                    // e.g. prefix:<[**]>(2,3,4) is equivalent to [**] 2,3,4
                    if let Some(reduce_op) = normalized
                        .strip_prefix('[')
                        .and_then(|s| s.strip_suffix(']'))
                    {
                        let (actual_op, reversed) = if let Some(inner) = reduce_op.strip_prefix('R')
                        {
                            (inner, true)
                        } else {
                            (reduce_op, false)
                        };
                        let mut items: Vec<Value> = args.to_vec();
                        if reversed {
                            items.reverse();
                        }
                        if items.is_empty() {
                            return Ok(crate::runtime::reduction_identity(actual_op));
                        }
                        if items.len() == 1 {
                            return Ok(items.into_iter().next().unwrap());
                        }
                        // Check associativity: right-associative ops fold from right
                        let is_right = matches!(actual_op, "**" | "=" | ":=" | "=>" | "x" | "xx");
                        if is_right {
                            let mut acc = items.last().unwrap().clone();
                            for item in items[..items.len() - 1].iter().rev() {
                                acc = Self::apply_reduction_op(actual_op, item, &acc)?;
                            }
                            return Ok(acc);
                        }
                        let mut acc = items[0].clone();
                        for item in &items[1..] {
                            acc = Self::apply_reduction_op(actual_op, &acc, item)?;
                        }
                        return Ok(acc);
                    }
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
                        // Unknown postfix operator is a syntax error in Raku (X::Syntax::Confused)
                        return Err(RuntimeError::syntax_confused_with_reason(format!(
                            "Bogus postfix: {}",
                            op
                        )));
                    }
                }
            } else {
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
        if !(self.has_multi_function(name) || self.has_proto(name))
            && let Some(pattern) = self.eval_token_call_values(name, args, false)?
        {
            return Ok(Value::regex(pattern));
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
                    self.has_class(owner) || self.has_role(owner) || self.is_declared_package(owner)
                });
            (owner_known && self.registry().enum_types.contains_key(short.as_str()))
                .then_some(short)
        };
        let variants = enum_name
            .and_then(|enum_name| self.registry().enum_types.get(enum_name.as_str()).cloned());
        if let Some(variants) = variants {
            let Some(first) = args.first().cloned() else {
                return Ok(Value::NIL);
            };
            let enum_name = enum_name.map(|name| name.as_str()).unwrap_or(name);
            if let Some(enum_value) =
                self.coerce_to_enum_variant(enum_name, &variants, first.clone())
            {
                return Ok(enum_value);
            }
            // Return a Failure wrapping X::Enum::NoValue (lazy exception, like Raku)
            let value_str = first.to_string_value();
            let msg = format!("No value '{}' found in enum {}", value_str, enum_name);
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("message".to_string(), Value::str(msg));
            attrs.insert(
                "type".to_string(),
                Value::package(Symbol::intern(enum_name)),
            );
            attrs.insert("value".to_string(), first);
            let ex = Value::make_instance(Symbol::intern("X::Enum::NoValue"), attrs);
            let mut failure_attrs = std::collections::HashMap::new();
            failure_attrs.insert("exception".to_string(), ex);
            return Ok(Value::make_instance(
                Symbol::intern("Failure"),
                failure_attrs,
            ));
        }
        // Calling a type with a type object argument constructs a coercion type
        // object (e.g. Str(Any), Int(Str), Child(Parent)) -- when the argument
        // is written as a LITERAL type reference at the call site (`A(Any)`,
        // `Int(Str)`), this is that syntax unconditionally, even when the
        // type declares `CALL-ME`
        // (`roast/S13-overloading/typecasting-long.t`'s `A() is a type
        // coercion literal` / `A(Any) is a type coercion literal`).
        //
        // But `A(Any)` and `Trap(my $*OUT)` (`$*OUT`'s `is raw`-bound
        // container, not yet assigned) evaluate to the IDENTICAL runtime
        // value -- mutsu seeds every not-yet-defined scalar with
        // `Value::package(Any)`, the same value a literal `Any` bareword
        // constant-folds to -- so the value's `ValueView` alone cannot tell
        // "the literal `Any`" apart from "a variable that merely happens to
        // hold `Any` right now". The compiler-tracked source of the
        // argument CAN: `pending_call_arg_sources` names the caller-visible
        // variable a positional argument traces back to (the same signal
        // `substr-rw`'s Proxy support below reads), and is `None` for a
        // literal/computed expression with no such variable. When the sole
        // argument traces to a variable, `CALL-ME` wins over coercion (same
        // rule the `has_class` branch below applies) -- without this, a
        // class like `Trap` whose `CALL-ME(Trap:U: $one is raw) { $one =
        // self.new }` had its `CALL-ME` invocation preempted here and
        // silently answered the symbolic type object `Trap(Any)` instead.
        if args.len() == 1
            && (self.has_type(name)
                || crate::runtime::utils::is_known_type_constraint(name)
                || self.registry().subsets.contains_key(name)
                || self.registry().roles.contains_key(name))
        {
            let arg_traces_to_a_variable = self
                .pending_call_arg_sources
                .as_ref()
                .and_then(|sources| sources.first())
                .is_some_and(|source| source.is_some());
            let call_me_wins = arg_traces_to_a_variable
                && (self
                    .resolve_bare_type_name(name)
                    .is_some_and(|resolved| self.class_has_method(&resolved, "CALL-ME"))
                    || self.class_has_method(name, "CALL-ME")
                    || self.role_has_method(name, "CALL-ME"));
            let source = if call_me_wins {
                None
            } else {
                match args[0].view() {
                    ValueView::Package(sym) => Some(sym.resolve()),
                    ValueView::ParametricRole {
                        base_name,
                        type_args,
                    } => {
                        let args_str = type_args
                            .iter()
                            .map(|arg| match arg.view() {
                                ValueView::Package(n) => n.resolve(),
                                _ => arg.to_string_value(),
                            })
                            .collect::<Vec<_>>()
                            .join(",");
                        Some(format!("{}[{}]", base_name.resolve(), args_str))
                    }
                    ValueView::Nil => Some("Any".to_string()),
                    _ => None,
                }
            };
            if let Some(source) = source {
                return Ok(Value::package(Symbol::intern(&format!("{name}({source})"))));
            }
        }
        // Invoking a *subset* type object coerces, as invoking its base does,
        // then checks the subset's `where`: `subset Short of Int where * < 100;
        // Short("50")` is `50` (XML::Class deserialises a subset-typed
        // attribute through `$type($text)`). A value outside the subset is
        // X::Coerce::Impossible.
        if args.len() == 1
            && self.is_subset_type_name(name)
            && !matches!(
                args[0].view(),
                ValueView::Package(_) | ValueView::ParametricRole { .. } | ValueView::Nil
            )
        {
            let base = self.resolve_subset_base_type(name);
            if base != name {
                // The coercion protocol: `Int("50")` is `"50".Int`.
                let coerced = if self.type_matches_value(&base, &args[0]) {
                    args[0].clone()
                } else if base.contains('[') {
                    // A parameterized refinee (`subset Names of Array[Name]`)
                    // has no method of its own name to call: it coerces as
                    // `Array[Name](value)` does.
                    self.try_coerce_value_for_constraint(&format!("{base}()"), args[0].clone())?
                } else {
                    self.call_method_with_values(args[0].clone(), &base, vec![])?
                };
                if self.type_matches_value(name, &coerced) {
                    return Ok(coerced);
                }
                let source_type = crate::runtime::types::diagnostic_type_name(&args[0]);
                let display_name = crate::value::user_facing_type_name(name);
                let msg = format!(
                    "Impossible coercion from '{source_type}' into '{display_name}': \
                     the coerced value does not satisfy the subset"
                );
                return Err(RuntimeError::typed(
                    "X::Coerce::Impossible",
                    ValueMap::from_iter([
                        (
                            "target-type".to_string(),
                            Value::str(display_name.to_string()),
                        ),
                        ("from-type".to_string(), Value::str(source_type)),
                        ("message".to_string(), Value::str(msg)),
                    ]),
                ));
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
        let user_shadows_builtin = ((Self::is_builtin_function(name)
            || Self::is_core_code_ref_function(name))
            && prefailed.is_none()
            && self
                .resolve_function_with_alias(name, args, site)
                .is_ok_and(|def| def.is_some()))
            || self.user_only_sub_hides_builtin(name, args);
        if !user_shadows_builtin {
            // A core routine can be wrapped through its first-class code value
            // (`&term:<time>.wrap: { ... }`). Check the wrap chain before the
            // native-function table, whose direct result would otherwise
            // bypass the wrapper entirely. `is_wrap_dispatching` lets the
            // wrapper's `callsame`/native delegate reach that table without
            // recursing.
            if let Some(sub_val) = self.wrapped_sub_for_call(name)
                && !self.is_wrap_dispatching(Self::wrapped_sub_value_id(&sub_val))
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
            if let Some(native_result) =
                crate::builtins::native_function(crate::symbol::Symbol::intern(name), args)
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
            && let Some((_target, rest)) = args.split_first()
        {
            // The VM hands the source variable's shared cell: alias it.
            if args[0].is_container_ref() {
                return self.make_substr_rw_proxy(args[0].clone(), rest);
            }
            // No variable name available, just return the substring
            return self.call_method_with_values(args[0].clone(), "substr-rw", rest.to_vec());
        }
        // `subbuf-rw($b, ...)` outside an assignment: the same write-through
        // Proxy as the method form (#9216).
        if name == "subbuf-rw"
            && let Some((target, rest)) = args.split_first()
        {
            let buf = target.deref_container();
            if let ValueView::Instance { class_name, .. } = buf.view()
                && crate::runtime::utils::is_buf_like_class(&class_name.resolve())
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
        // Check if there's a callable with CALL-ME override (from trait_mod mixin)
        // before proto dispatch, as CALL-ME takes precedence over multi dispatch.
        if let Some(callable) = self.env.get(&format!("&{}", name)).cloned()
            && let ValueView::Mixin(_, mixins) = callable.view()
        {
            for key in mixins.keys() {
                if let Some(role_name) = key.strip_prefix("__mutsu_role__")
                    && self.role_has_method(role_name, "CALL-ME")
                {
                    return self.call_method_with_values(
                        callable.clone(),
                        "CALL-ME",
                        args.to_vec(),
                    );
                }
            }
        }
        if let Some(callable) = self.call_me_routine_for_name(name) {
            return self.call_method_with_values(callable, "CALL-ME", args.to_vec());
        }
        if let Some((proto_name, proto_def)) = self.resolve_proto_function_with_alias(name) {
            // A `{*}`-only proto whose candidates were never registered under
            // this spelling (`Red::Database`'s `proto database`, whose multis
            // live in the module's own scope) is no routine the call can reach:
            // a `use` BELOW the call that imports the name answers it (#15246).
            if self.is_candidate_less_proto(&proto_name)
                && let Some(result) = self.call_unit_late_import(name, args)
            {
                return result;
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
                return result;
            }
            return self.call_proto_function(&proto_name, &proto_def, args, site);
        }
        // Check wrap chain for named function calls
        if let Some(sub_val) = self.wrapped_sub_for_call(name)
            && !self.is_wrap_dispatching(Self::wrapped_sub_value_id(&sub_val))
        {
            return self.call_sub_value(sub_val, args.to_vec());
        }
        if let Some(def) = self.resolve_with_alias_unless_failed(name, args, &mut prefailed, site)? {
            // Collect remaining candidates for callsame/nextcallee/callwith.
            // Use all multi candidates (not just matching ones) because callwith()
            // can re-dispatch with different arguments.
            let all_candidates = self.resolve_all_multi_candidates_indexed(name);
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
                let remaining = super::MultiRemaining::from_vec(all_candidates, Some(def_fp));
                let rw_params =
                    super::builtins_dispatch_next::rw_scalar_positional_params(&def.param_defs);
                let dispatch_token = self.next_dispatch_token();
                self.dispatch.multi_dispatch_stack.push((
                    name.to_string(),
                    remaining,
                    args.to_vec(),
                    rw_params,
                    dispatch_token,
                ));
            }
            self.push_samewith_context(name, None, None);
            // ADR-0019 C6d-5: a compiled-eligible routine runs its plan-attached
            // (or memoized OTF) bytecode through the shared compiled entry
            // instead of the per-call `eval_block_value_with_pre_post` compile
            // below. The gate is the same signature assessment the OTF
            // dispatch uses (`def_module_single_sig_body_ok_ignoring_state`):
            // since C6e-3c no parameter shape or trait keeps a def on the
            // interpreter arm anymore (sigilless scalars, sub-signatures,
            // `start` bodies, and NativeCall marshalling traits all run
            // compiled — C6e-2a/2b/2c/3c). `state`
            // is fine here: `call_routine_def` runs one stable body identity
            // (the plan's, or one memoized compile), so cells are not severed
            // the way a per-call OTF recompile severs them. The compiled entry
            // enforces empty_sig, merges where-constraint capture env, binds
            // parameters (keeping this by-name call's enhanced binding error),
            // performs the caller-env writeback merge, converts `fail`,
            // propagates non-local returns targeting outer callables, and
            // finalizes the return-type spec; only the multi/samewith frames
            // (for callsame/nextsame) and the is-raw/rw Proxy tail stay here.
            if def.compiled_fn().is_some() || Self::def_module_single_sig_body_ok_ignoring_state(&def) {
                let fold_is_rw = !Self::routine_is_rw_capable(&def);
                // #13183: a multi winner's `where` clauses and subset
                // predicates already ran against these exact arguments to make
                // it the winner (a value-dependent candidate is never served
                // from a type-keyed cache), so its bind may trust that verdict,
                // as `dispatch_func_call_inner` does (#8697). A lone sub's
                // resolution runs no candidate matching, so it is not armed.
                self.pending_skip_constraint_recheck = pushed_dispatch
                    && def
                        .param_defs
                        .iter()
                        .any(|pd| self.param_runs_constraint_predicate(pd));
                let result = self.call_routine_def_at(&def, args.to_vec(), site);
                // Not consumed (no general bind ran): it must not reach an
                // unrelated later bind.
                self.pending_skip_constraint_recheck = false;
                self.pop_samewith_context();
                if pushed_dispatch {
                    self.dispatch.multi_dispatch_stack.pop();
                }
                return result.and_then(|v| {
                    let v = if Self::routine_is_rw_capable(&def) {
                        // Mark Proxy as decontainerized so the VM's auto-FETCH
                        // doesn't strip it (mirrors the interpreter arm's tail).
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
                });
            }
            if def.empty_sig && !args.is_empty() {
                self.pop_samewith_context();
                return Err(Self::reject_args_for_empty_sig(args));
            }
            let routine_is_rw = !Self::routine_is_rw_capable(&def);
            let return_spec = self.routine_return_spec_by_name(&def.name.resolve());
            let saved_env = self.env.clone();
            let saved_readonly = self.enter_readonly_frame();
            if let Some(line) = self.test_pending_callsite_line {
                self.cur_source_line = line;
            }
            self.push_caller_env();
            // When the function has where constraints and there is a &name Sub
            // in env (which carries closure env), merge the Sub's captured
            // variables so where-constraint expressions can access them.
            let fn_name = def.name.resolve();
            if def
                .param_defs
                .iter()
                .any(|pd| pd.where_constraint.is_some())
            {
                let ampname = format!("&{}", fn_name);
                if let Some(sub_val) = self.env.get(&ampname).cloned()
                    && let ValueView::Sub(sub_data) = sub_val.view()
                {
                    for (k, v) in &sub_data.env {
                        if !k.starts_with("__mutsu_")
                            && !k.starts_with("?")
                            && !k.starts_with("!")
                            && *k != crate::sym!("_")
                            && *k != crate::sym!("@_")
                            && *k != crate::sym!("%_")
                        {
                            self.env.insert_sym(*k, v.clone());
                        }
                    }
                }
            }
            let rw_bindings =
                match self.bind_function_args_values(&def.param_defs, &def.params, args) {
                    Ok(bindings) => bindings,
                    Err(e) => {
                        self.pop_caller_env();
                        self.env = saved_env;
                        self.exit_readonly_frame(saved_readonly);
                        self.pop_samewith_context();
                        return Err(self.enhance_binding_error_at_site(
                            e,
                            site,
                            def.package,
                            &def.name.resolve(),
                            &def.param_defs,
                            args,
                        ));
                    }
                };
            let sub_val = Value::make_sub_for_routine(
                def.package,
                def.name,
                def.params.clone(),
                def.param_defs.clone(),
                def.body.clone(),
                def.is_rw,
                self.env.clone(),
                def.compiled_fn().cloned(),
            );
            self.block_stack
                .push(crate::runtime::CodeFrame::Ready(sub_val));
            let pushed_assertion = self.push_test_assertion_context(def.is_test_assertion);
            let invocation_id = self.take_invocation_id();
            let frame = RoutineFrame {
                package: def.package,
                lexical_package: None,
                name: def.name,
                line: None,
                file: None,
                is_method: false,
                is_submethod: false,
                is_block: false,
                is_inlined_block: false,
                is_hidden_from_backtrace: false,
                def_file: None,
                invocation_id,
                callable_id: 0,
                code: 0,
                fixtures: 0,
                unit_scoped: false,
                fixtures_floor: 0,
                value_only_result: false,
            };
            self.record_profile_routine_frame(&frame);
            self.routine_stack.push(frame);
            // Set the frame's callable id so blocks defined inside this routine
            // capture the correct target for non-local return.
            let callable_key = MetaNs::CallableId.key_pair(def.package, def.name);
            let mut registration_id: Option<u64> = None;
            if let Some(id) = self.registration_callable_id(callable_key) {
                registration_id = Some(id as u64);
                self.env.set_callable_id(id);
            }
            // Set current_package to the function's defining package so that
            // unqualified function lookups inside the body resolve correctly
            // (e.g., imported functions from `use` inside a module).
            let saved_package = self.current_package();
            if !crate::qualified::is_global_package(def.package) {
                self.set_current_package_sym(def.package);
            }
            self.prepare_definite_return_slot(return_spec.as_deref());
            // The fresh body compiler needs these definition-site parameter
            // names for nested captures and placeholder checks. Pass them with
            // this call, including to its compile-cache key.
            let compile_seeds = super::resolution_eval::CarrierCompileSeeds {
                sigilless: def
                    .param_defs
                    .iter()
                    .filter(|pd| pd.sigilless && !pd.name.is_empty())
                    .map(|pd| pd.name.clone())
                    .collect(),
                placeholder_params: def
                    .params
                    .iter()
                    .filter(|p| p.trim_start_matches(['$', '@', '%', '&']).starts_with('^'))
                    .cloned()
                    .collect(),
            };
            // Key the body's `state` variables by the registration clone id,
            // matching the compiled named path's `state_scope_id`: the body
            // runs via `run_nested`, whose register reset would otherwise
            // clear the scope, so hand it across (consumed by
            // `with_nested_registers`).
            self.lexicals.pending_nested_state_scope = registration_id.map(Into::into);
            let result = self.eval_block_value_with_pre_post(&def.body, &compile_seeds);
            self.lexicals.pending_nested_state_scope = None;
            self.set_current_package(saved_package);
            self.routine_stack.pop();
            self.block_stack.pop();
            self.pop_test_assertion_context(pushed_assertion);
            self.pop_caller_env();
            let mut restored_env = saved_env;
            self.pop_caller_env_with_writeback(&mut restored_env);
            let excluded_names = Self::routine_writeback_excluded_names(&def);
            for (k, v) in self.env.iter() {
                let k_str = k.resolve();
                let scalar_writeback = restored_env.contains_key_sym(*k)
                    && !excluded_names.contains(&k_str)
                    && !matches!(
                        v.view(),
                        ValueView::Array(..)
                            | ValueView::Hash(..)
                            | ValueView::Sub(..)
                            | ValueView::WeakSub(..)
                            | ValueView::Routine { .. }
                    );
                if *k != crate::sym!("_")
                    && *k != crate::sym!("@_")
                    && *k != crate::sym!("%_")
                    && ((restored_env.contains_key_sym(*k)
                        && !excluded_names.contains(&k_str)
                        && matches!(v.view(), ValueView::Array(..) | ValueView::Hash(..)))
                        || scalar_writeback
                        || k.starts_with("__mutsu_var_meta::"))
                {
                    restored_env.insert_sym(*k, v.clone());
                }
                if k.starts_with("__mutsu_var_meta::") {
                    restored_env.insert_sym(*k, v.clone());
                }
            }
            self.apply_rw_bindings_to_env(&rw_bindings, &mut restored_env);
            self.merge_sigilless_alias_writes(&mut restored_env, &self.env);
            let effective_return_spec = return_spec
                .as_deref()
                .map(|spec| self.resolved_type_capture_name(spec));
            self.env = restored_env;
            self.exit_readonly_frame(saved_readonly);
            self.pop_samewith_context();
            if pushed_dispatch {
                self.dispatch.multi_dispatch_stack.pop();
            }
            // Convert fail errors to Failure values (same as closure call path)
            if let Err(e) = &result
                && e.is_fail()
            {
                return Ok(self.fail_error_to_failure_value(e));
            }
            // Non-local return targeting a different callable: propagate
            if let Err(ref e) = result
                && e.return_value.is_some()
                && e.return_target_callable_id().is_some()
            {
                let my_id = self.env.get_sym(callable_key).and_then(|v| match v.view() {
                    ValueView::Int(i) => Some(i as u64),
                    _ => None,
                });
                if my_id != e.return_target_callable_id() {
                    return result;
                }
            }
            let finalized =
                self.finalize_return_with_spec(result, effective_return_spec.as_deref());
            return finalized.and_then(|v| {
                let v = if Self::routine_is_rw_capable(&def) {
                    // Mark Proxy as decontainerized so the VM's auto-FETCH doesn't strip it
                    if matches!(v.view(), ValueView::Proxy { .. }) {
                        let (fetcher, storer, subclass, _) = v.into_proxy_parts().unwrap();
                        Value::proxy_parts(fetcher, storer, subclass, true)
                    } else {
                        v
                    }
                } else {
                    v
                };
                self.maybe_fetch_rw_proxy(v, routine_is_rw)
            });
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
                            self.class_has_method(&class_name.resolve(), "CALL-ME")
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
            return result;
        }
        // A qualified call to a multi declared in a package nested in an
        // enclosing package of the running code (`Q::k` in a method of `M::C`
        // names `M::Q::k`) has no candidates under the name as written.
        if crate::qualified::is_qualified(Symbol::intern(name))
            && let Some(real) = self.enclosing_qualified_routine_name(name)
        {
            return self.call_function(&real, args.to_vec());
        }
        if self.has_proto(name) {
            return Err(self.multi_no_match_error(name, args));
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

        // Invoking a *class* type object coerces: `Foo($x)` is `Foo.COERCE($x)`
        // when the class defines COERCE, else `Foo.new($x)`, else
        // X::Coerce::Impossible — the same protocol the role branch below
        // implements after punning. Built-in types (`Int("42")`), roles and enums
        // already went through their own paths; a user-declared class had none, so
        // `Locale::Dates($locale)` died with "Unknown function: Dates".
        //
        // `CALL-ME` wins over both: a type object carrying one is invocable
        // rather than coercive.
        // `!has_role`: coercing a role puns it to a class, so after the first
        // `R1("x")` the pun makes `has_class("R1")` true and this branch would
        // shadow the role branch below for every later call. The role branch owns
        // roles (it also handles the `does`-RHS Pair form), so defer to it.
        if self.has_class(name) && !self.has_role(name) && !args.is_empty() {
            if self.class_has_method(name, "CALL-ME") {
                return self.call_method_with_values(
                    Value::package(Symbol::intern(name)),
                    "CALL-ME",
                    args.to_vec(),
                );
            }
            // A coercion takes ONE value: `B("q", "r")` coerces the List, it does
            // not splat two arguments. raku shows this by rejecting
            // `class B { method new($x, $y) {…} }; B("q","r")` with "Impossible
            // coercion from 'List'" while accepting it for `new($x)`.
            let coercee = if args.len() == 1 {
                vec![args[0].clone()]
            } else {
                vec![Value::array(args.to_vec())]
            };
            // COERCE first, then `new` — and fall back from a COERCE that has no
            // matching candidate to `new`, which is what raku does (a class may
            // declare `multi method COERCE(Str)` and `multi method new(Int)` and
            // accept both spellings). Mirrors the role branch below.
            if self.class_has_method(name, "COERCE") {
                let coerced = self.call_method_with_values(
                    Value::package(Symbol::intern(name)),
                    "COERCE",
                    coercee.clone(),
                );
                if coerced.is_ok() || !self.class_has_method(name, "new") {
                    return coerced;
                }
            }
            if self.class_has_method(name, "new") {
                return self.call_method_with_values(
                    Value::package(Symbol::intern(name)),
                    "new",
                    coercee,
                );
            }
            // Raku's coercion protocol also accepts a method named after the
            // target type on the VALUE: `Promise($supply)` is `$supply.Promise`
            // when the target declares no COERCE/new for it. This is the branch
            // built-in targets with native-only constructors land in
            // (`class_has_method` sees user methods only), e.g.
            // Cro::MessageWithBody.body-blob's `Promise(supply { ... })`.
            if args.len() == 1 {
                match self.call_method_with_values(args[0].clone(), name, vec![]) {
                    Ok(res) => return Ok(res),
                    // Only fall through to "impossible coercion" when the value
                    // genuinely has no `.<Target>` method. An error *raised by*
                    // that method is a real failure and must propagate:
                    // swallowing it reported a nonsense "Impossible coercion
                    // from 'Any'" and hid the true cause (a Cro response body
                    // supply died with "No such method 'data'", and all the user
                    // saw was a bogus coercion error).
                    Err(err) if err.is_method_not_found_for(name) => {}
                    Err(err) => return Err(err),
                }
            }
            // Coercing to a type the value ALREADY conforms to is the identity
            // — there is nothing to convert. rakudo answers `Any(1, 2, 3)` with
            // `(1 2 3)` and `Mu("z")` with `"z"` on exactly this rule, which is
            // what an undefined variable called as a function
            // (`my $x; $x("hi")` — `$x` is the `Any` type object) relies on.
            // Checked LAST, so a real `COERCE` / `new` / `.<Target>` still
            // wins for a value that happens to satisfy the target type.
            // (`$x()` with no arguments never gets here: the whole branch is
            // gated on a non-empty argument list, so it falls through to
            // `CALL-ME` and dies, as rakudo does.)
            if self.type_matches_value(name, &coercee[0]) {
                return Ok(coercee[0].clone());
            }
            // A class that INHERITS a built-in scalar type (`class CM is Str
            // {}`) answers `CM('hello')` through the parent's inherited
            // `COERCE` -- the built-in payload coerced from the argument,
            // boxed into a real instance of `CM`. Mirrors
            // `coerce_into_builtin_inheriting_role` just above for the ROLE
            // case; see that function's doc comment and #8856.
            if let Some(coerced) = self.coerce_into_builtin_inheriting_class(name, &coercee[0]) {
                return coerced;
            }
            let source_type = crate::runtime::types::diagnostic_type_name(&args[0]);
            // `name` may be a lexical class's mangled storage name
            // (ADR-0047 P1: `Foo\u{0}<decl-id>`) resolved above via
            // `resolve_bare_type_name` -- show the user-facing bare name in
            // both the message and the `target-type` attribute.
            let display_name = crate::value::user_facing_type_name(name);
            let msg = format!(
                "Impossible coercion from '{}' into '{}': no acceptable coercion method found",
                source_type, display_name
            );
            return Err(RuntimeError::typed(
                "X::Coerce::Impossible",
                ValueMap::from_iter([
                    (
                        "target-type".to_string(),
                        Value::str(display_name.to_string()),
                    ),
                    ("from-type".to_string(), Value::str(source_type)),
                    ("message".to_string(), Value::str(msg)),
                ]),
            ));
        }

        if self.has_role(name) {
            // If the role has CALL-ME, dispatch to it on the type object
            if self.role_has_method(name, "CALL-ME") {
                return self.call_method_with_values(
                    Value::package(Symbol::intern(name)),
                    "CALL-ME",
                    args.to_vec(),
                );
            }
            // If the role has COERCE or new, pun it to a class and dispatch coercion
            if (self.role_has_method(name, "COERCE") || self.role_has_method(name, "new"))
                && args.len() == 1
            {
                self.ensure_role_punned_to_class(name)?;
                // Try COERCE first, then fall back to new
                if self.role_has_method(name, "COERCE") {
                    let coerce_result = self.call_method_with_values(
                        Value::package(Symbol::intern(name)),
                        "COERCE",
                        args.to_vec(),
                    );
                    if coerce_result.is_ok() {
                        return coerce_result;
                    }
                }
                // Fall back to new
                if self.role_has_method(name, "new") {
                    let new_result = self.call_method_with_values(
                        Value::package(Symbol::intern(name)),
                        "new",
                        args.to_vec(),
                    );
                    if new_result.is_ok() {
                        return new_result;
                    }
                }
            }
            // A role that INHERITS a built-in type (`role Markup is Str {}`)
            // describes "a Str that also does Markup", so the coercion
            // `Markup('x')` is that Str carrying the role -- which is exactly
            // how mutsu represents a non-`Instance` value with a mixed-in role
            // (`types::role_mixin_class`'s wrapper path: an `Int`/`Str` has no
            // shared attribute node to rebless, so the role rides in the
            // wrapper). `Air::Functional` returns every rendered tag through
            // such a coercion (`method HTML(--> Markup())`), and without this
            // the role had no CALL-ME/COERCE/new to reach and the call died
            // with X::Coerce::Impossible.
            //
            // The CLASS twin (`class C is Str {}; C('x')`) is handled in the
            // `has_class` branch above, via `coerce_into_builtin_inheriting_class`.
            if args.len() == 1
                && let Some(coerced) = self.coerce_into_builtin_inheriting_role(name, &args[0])
            {
                return coerced;
            }
            // Role called with args but no CALL-ME/COERCE/new: X::Coerce::Impossible.
            // (A `does`/`but` initializer `R(v)` never gets here: the compiler
            // builds it with `MakeRoleInit`.)
            if !args.is_empty() {
                let source_type = crate::runtime::types::diagnostic_type_name(&args[0]);
                let msg = format!(
                    "Impossible coercion from '{}' into '{}': no acceptable coercion method found",
                    source_type, name
                );
                return Err(RuntimeError::typed(
                    "X::Coerce::Impossible",
                    ValueMap::from_iter([
                        ("target-type".to_string(), Value::str(name.to_string())),
                        ("from-type".to_string(), Value::str(source_type)),
                        ("message".to_string(), Value::str(msg)),
                    ]),
                ));
            }
            return Ok(Value::pair(name.to_string(), Value::array(args.to_vec())));
        }
        if name.starts_with("X::") {
            return Ok(Value::package(Symbol::intern(name)));
        }

        // Check if multi candidates exist for this name (no matching arity/types)
        if self.has_multi_candidates(name) {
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
                self.reify_map_grep_seq_args(args)?;
                return self.call_function_arms(name, args.to_vec(), None);
            }
            return Err(self.multi_no_match_error(name, args));
        }

        if matches!(name, "DateTime" | "Date") && args.len() == 1 {
            return self.call_method_with_values(
                Value::package(Symbol::intern(name)),
                "new",
                args.to_vec(),
            );
        }

        // Fallback: if name is a known class/role with CALL-ME, invoke it on the type object.
        // When called with no args (e.g. A()), Raku treats it as a coercion type literal
        // rather than invoking CALL-ME — only A.() (dotted form) invokes CALL-ME with no args.
        if !args.is_empty()
            && ((self.has_class(name) && self.has_user_method(name, "CALL-ME"))
                || (self.has_role(name) && self.role_has_method(name, "CALL-ME")))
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
                || self.registry().subsets.contains_key(base)
                || self.registry().roles.contains_key(base)
            {
                return Ok(Value::package(Symbol::intern(&format!("{name}(Any)"))));
            }
        }

        // comb($matcher, $str) or comb($matcher, $str, $limit)
        if name == "comb" && args.len() >= 2 {
            let target = args[1].clone();
            let mut method_args = vec![args[0].clone()];
            for arg in &args[2..] {
                method_args.push(arg.clone());
            }
            return self.call_method_with_values(target, "comb", method_args);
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
            return Err(self.no_such_qualified_symbol(package.as_str(), short_name.as_str()));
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

        // A CORE term constant called as a routine is `X::Undeclared` naming
        // `&name`, not the undeclared-routine class -- see CORE_TERM_CONSTANTS.
        if crate::runtime::undeclared_routines::CORE_TERM_CONSTANTS.contains(&name) {
            return Err(RuntimeError::undeclared_variable(&format!("&{name}")));
        }

        let suggestions = self.suggest_routine_names(name);
        Err(RuntimeError::undeclared_routine_symbols(
            name,
            format!("Unknown function: {}", name),
            suggestions,
        ))
    }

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
                let is_enum = self.registry().enum_types.contains_key(target.as_str());
                // A package a same-named inner type published (#13940) is
                // the head's meaning on the bareword path too.
                if !is_enum
                    && (constants_only || !self.is_declared_package(target))
                    && !self.is_published_outer_package(head.as_str(), target)
                {
                    return None;
                }
                Symbol::intern(target)
            }
        };
        if pkg == head {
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
        Some(qualified(pkg, rest).as_str().to_string())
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
        let reg = self.registry();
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
