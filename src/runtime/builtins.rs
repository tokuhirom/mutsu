use crate::vm::vm_array_lazy_tail::lazy_arrays_as_lists;
use crate::value::ItemValueExt;
use super::*;
use crate::symbol::Symbol;

/// All built-in (core) function names. Single source of truth for
/// `is_builtin_function` and for "Did you mean ...?" routine suggestions.
/// See [`Interpreter::is_core_code_ref_function`].
const CORE_CODE_REF_FUNCTION_NAMES: &[&str] = &[
    "pick",
    "roll",
    "head",
    "tail",
    "first",
    "skip",
    "combinations",
    "permutations",
    "classify",
    "categorize",
    "deepmap",
    "duckmap",
    "nodemap",
    "produce",
    "reduce",
    "cache",
    "fc",
    "tclc",
    "wordcase",
    "samecase",
    "ords",
    "samemark",
    "trim-leading",
    "trim-trailing",
    "index",
    "rindex",
    "indices",
    "split",
    // rakudo's setting routines mutsu answers as builtins but had no `&name`
    // for (#20079): `CORE::` lists each, and `&bag` / `.map(&gist)` take it.
    "bag",
    "mix",
    "set",
    "pair",
    "hash",
    "item",
    "list",
    "slip",
    "kv",
    "gist",
    "zip",
    "cross",
    "chrs",
    "expmod",
    "log10",
    "log2",
    "lsb",
    "msb",
    "await",
    "srand",
    // Called by name through the builtin match below (#20164).
    "getc",
    "shell",
    "signal",
];


impl Interpreter {


    pub(super) fn coerce_to_enum_variant(
        &mut self,
        enum_name: &str,
        variants: &[(String, EnumValue)],
        value: Value,
    ) -> Option<Value> {
        let by_index = |idx: usize| -> Option<Value> {
            variants.get(idx).map(|(key, val)| {
                Value::enum_parts(
                    Symbol::intern(enum_name),
                    Symbol::intern(key),
                    val.clone(),
                    idx,
                )
            })
        };

        // `False` and `True` are found by themselves, not by a number.
        let is_bool = |v: &EnumValue| {
            matches!(v, EnumValue::Generic(inner) if matches!(inner.view(), ValueView::Bool(_)))
        };
        let by_view = match value.view() {
            ValueView::Enum {
                enum_type, index, ..
            } if enum_type.as_str() == enum_name => Some(by_index(index)),
            ValueView::Enum { key, .. } => {
                // For foreign enum types, look up by string name, not numeric value
                Some(
                    variants
                        .iter()
                        .enumerate()
                        .find(|(_, (k, _))| k == key.as_str())
                        .and_then(|(idx, _)| by_index(idx)),
                )
            }
            // Of two values that are equal the later one answers, as in
            // Rakudo's map from values to members.
            //
            // A numeric value matches by numeric equality: an exact `Int` variant,
            // or (for a rational-valued enum like `enum Mass (g => 1/1, ...)`) a
            // `Generic` variant whose value equals it numerically (`Mass(1)` -> g).
            ValueView::Int(int_value) => Some(
                variants
                    .iter()
                    .enumerate()
                    .rev()
                    .find(|(_, (_, v))| {
                        *v == EnumValue::Int(int_value)
                            || !is_bool(v)
                                && crate::runtime::to_float_value(&v.to_value())
                                    == Some(int_value as f64)
                    })
                    .and_then(|(idx, _)| by_index(idx)),
            ),
            ValueView::Num(num_value) => Some(
                variants
                    .iter()
                    .enumerate()
                    .rev()
                    .find(|(_, (_, v))| {
                        !is_bool(v)
                            && crate::runtime::to_float_value(&v.to_value()) == Some(num_value)
                    })
                    .and_then(|(idx, _)| by_index(idx)),
            ),
            // A Str is matched against each variant's *value* in string form
            // (`enum ST <A B C>; ST("1")` -> B), as Rakudo's value map does; a
            // variant's name is not a lookup key (`ST("B")` is a Failure).
            ValueView::Str(name) => Some(
                variants
                    .iter()
                    .enumerate()
                    .rev()
                    .find(|(_, (_, v))| v.to_value().to_string_value() == name.as_str())
                    .and_then(|(idx, _)| by_index(idx)),
            ),
            // A rational/complex value (e.g. `Mass(1/1000)` for `enum Mass (mg =>
            // 1/1000, ...)`) is stored as an `EnumValue::Generic`; match it by
            // value equality against each variant's value.
            ValueView::Rat(..)
            | ValueView::BigRat(..)
            | ValueView::FatRat(..)
            | ValueView::Bool(_)
            | ValueView::Complex(..) => Some(
                variants
                    .iter()
                    .enumerate()
                    .rev()
                    .find(|(_, (_, v))| v.to_value() == value)
                    .and_then(|(idx, _)| by_index(idx)),
            ),
            _ => None,
        };
        match by_view {
            Some(result) => result,
            // `Order($x)` looks values up; only `my Order() $o` asks the method.
            None if enum_name == "Order" => {
                let text = value.to_string_value();
                variants
                    .iter()
                    .position(|(_, v)| v.to_value().to_string_value() == text)
                    .and_then(by_index)
            }
            None => self
                // The method is named as the enum is written: a `my enum`'s
                // own name has its declaration site.
                .call_method_with_values(
                    value,
                    &crate::value::type_arg_display_name(enum_name),
                    vec![],
                )
                .ok()
                .and_then(|resolved| self.coerce_to_enum_variant(enum_name, variants, resolved)),
        }
    }

    pub(crate) fn eval_call_on_value(
        &mut self,
        target_val: Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // Invoking a container (the `&` variable that is an item of a list)
        // invokes what it holds.
        let target_val = if target_val.is_container_ref() {
            target_val.into_deref()
        } else {
            target_val
        };
        // Upgrade WeakSub to Sub transparently
        let upgraded = match target_val.view() {
            ValueView::WeakSub(weak) => Some(match weak.upgrade() {
                Some(strong) => Value::sub_value(strong),
                None => return Err(RuntimeError::new("Callable has been freed")),
            }),
            _ => None,
        };
        let target_val = upgraded.unwrap_or(target_val);
        if matches!(target_val.view(), ValueView::Sub(_)) {
            return self.call_sub_value(target_val, args);
        }
        if matches!(target_val.view(), ValueView::Routine { .. }) {
            return self.call_sub_value(target_val, args);
        }
        if let ValueView::Junction { kind, values } = target_val.view() {
            let mut results = Vec::with_capacity(values.len());
            for callable in values.iter() {
                results.push(self.eval_call_on_value(callable.clone(), args.clone())?);
            }
            return Ok(Value::junction(kind, results));
        }
        // Mixin wrapping a Sub/Routine: check for CALL-ME from mixed-in roles
        let mixin_parts = match target_val.view() {
            ValueView::Mixin(inner, mixins) => Some((Arc::clone(inner), mixins.clone())),
            _ => None,
        };
        if let Some((inner, mixins)) = mixin_parts {
            // Check if any mixed-in role provides CALL-ME
            for key in mixins.keys() {
                if let Some(role_name) = key.strip_prefix("__mutsu_role__")
                    && self.types.role_has_method(role_name, "CALL-ME")
                {
                    return self.call_method_with_values(target_val, "CALL-ME", args);
                }
            }
            // Otherwise, delegate to the inner callable
            match inner.as_ref().view() {
                ValueView::Sub(_) => return self.call_sub_value((*inner).clone(), args),
                ValueView::Routine { .. } => {
                    return self.call_sub_value((*inner).clone(), args);
                }
                _ => {}
            }
        }
        if matches!(target_val.view(), ValueView::Instance { .. }) {
            return self.call_method_with_values(target_val, "CALL-ME", args);
        }
        Ok(Value::NIL)
    }

    pub(crate) fn call_function(
        &mut self,
        name: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.call_function_at(name, args, &crate::runtime::call_site::CallSite::none())
    }

    /// [`Self::call_function`] for the call at `site` (ADR-21711 E1): a name
    /// that no builtin arm takes reaches the fallback with the site's facts.
    pub(crate) fn call_function_at(
        &mut self,
        name: &str,
        args: Vec<Value>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        let (args, callsite_line) = self.sanitize_call_args_owned(args);
        self.test_pending_callsite_line = callsite_line;
        // ADR-0058: a builtin reads its arguments as plain Rust values, so a
        // still-deferred `.map` Seq (`SeqSource::MapGrep`) has to be pulled
        // first or `say`/`join`/`await`/... would read its empty seed. Only
        // the builtin funnel does this -- a USER routine must keep receiving
        // an unforced Seq, which is why the pass is gated on the name being a
        // real builtin rather than applied to every call.
        if (Self::is_builtin_function(name) && !Self::leaves_seq_args_unread(name))
            || name == "Map"
        {
            self.reify_map_grep_seq_args(&args)?;
            self.reify_args_read_as_text(name, &args)?;
        }
        crate::trace::trace_log!("call", "call_function: {} ({} args)", name, args.len());
        // The `nqp::` namespace is reserved: no user routine can ever be
        // declared in it, so an `nqp::` name needs none of the builtin match
        // below nor the fallback chain after it. Dispatch it here — the same
        // short-circuit the VM's call opcode applies — so a no-paren
        // `nqp::time` term (which arrives through this entry point) costs a
        // table lookup rather than a full registry walk.
        if let Some(op) = name.strip_prefix("nqp::") {
            return self.dispatch_nqp_op(op, &args);
        }
        if self.types.has_any_wrap_chains()
            && !args
                .iter()
                .any(|arg| matches!(arg.view(), ValueView::Pair(..)))
            && !self.has_function(name)
            && let Some(result) =
                self.call_wrapped_method_of_core_sub(crate::symbol::Symbol::intern(name), args.clone())
        {
            return result;
        }
        self.call_function_arms(name, args, Some(site))
    }

    /// The builtin routine arms of [`Interpreter::call_function`]. A name
    /// with no arm here goes to `call_function_fallback_with` for the call at
    /// `fallback` when that is `Some`, and otherwise raises `X::Multi::NoMatch` -- the form
    /// `call_function_fallback` itself uses to try a core routine's own
    /// candidate after every user candidate of that name refused the call,
    /// without recursing back into itself.
    // Cost: O(1) dispatch beyond the selected builtin's own cost.
    pub(crate) fn call_function_arms(
        &mut self,
        name: &str,
        mut args: Vec<Value>,
        fallback: Option<&crate::runtime::call_site::CallSite>,
    ) -> Result<Value, RuntimeError> {
        if let Some(plain) = Self::args_of_core_routine(name, &args)
            && !self.fallback_answers_with_user_routine(name, &args, fallback)?
        {
            args = plain;
        }
        self.settle_item_list_args(&mut args)?;
        // A plain gather argument is read the way Rakudo's routine reads it:
        // streamed, consumed or cached (ADR-11678 §8).
        if Self::has_builtin_seq_read(&args) {
            if let Some(result) = self.unread_routine_as_method(name, &args) {
                return result;
            }
            args = self.builtin_gather_args(name, &args)?.into_owned();
        }
        if let Some(leaves) = Self::shaped_routine_args(name, &args) {
            args = leaves;
        }
        if let Some(bound) = self.bind_core_arguments(name, &args)? {
            args = bound;
        }
        if let Some(lists) = self.list_subclass_args(name, &args)? {
            args = lists;
        }
        // The named arguments of a `callwith` are for the next candidate.
        if !matches!(name, "callwith" | "nextwith" | "samewith")
            && let Some(refused) = Self::core_named_refusal(name, &args)
        {
            return Err(refused);
        }
        if let Some(result) = self.core_routine_as_method(name, &args) {
            return result;
        }
        Self::read_cool_routine_args(name, &mut args);
        if let Some(result) = self.forward_cool_routine_to_method(name, &args) {
            return result;
        }
        // `Int(1, :a)`, `Int($obj)`: a call of a core type (not a call the
        // runtime makes, which has no site).
        if fallback.is_some() && name.as_bytes().first().is_some_and(u8::is_ascii_uppercase) {
            if args.iter().any(|arg| matches!(arg.view(), ValueView::Pair(..)))
                && crate::core_type_names::contains(name.split('[').next().unwrap_or(name))
                && let Some(refused) = super::type_invocation::named_coercion_error(name, &args)
            {
                return Err(refused);
            }
            if !fallback.is_some_and(|site| site.static_args.type_name_arg) {
                if let Some(done) = self.coerce_by_user_method(name, &args) {
                    return done;
                }
                if let Some(done) = self.coerce_type_object(name, &args) {
                    return done;
                }
            }
        }
        match name {
            // Error / control flow
            "die" => self.builtin_die(&args),
            "fail" => self.builtin_fail(&args),
            "succeed" => self.builtin_succeed(&args),
            "__mutsu_succeed" => Err(self.succeed_of_when_block(&args)),
            "proceed" => Err(self.proceed_error()),
            "__mutsu_scalar_source_callback" => self.builtin_scalar_source_callback(args),
            "leave" => self.builtin_leave(&args),
            "return-rw" => self.builtin_return_rw(&args),
            crate::lvalue_call::ASSIGN_METHOD => self.builtin_assign_method_lvalue(&args),
            "__mutsu_caller_stash_store" => self.builtin_caller_stash_store(&args),
            "__mutsu_dynamic_entry" => Ok(self.builtin_dynamic_entry(&args)),
            "__mutsu_dynamic_bind" => self.builtin_dynamic_bind(&args),
            "__mutsu_entry_var_meta" => self.builtin_entry_var_meta(&args),
            "__mutsu_caller_entry" => self.builtin_caller_entry(&args),
            "__mutsu_no_such_lexical" => self.builtin_no_such_lexical(&args),
            "__mutsu_temp_method_save" => self.builtin_temp_method_save(&args),
            "__mutsu_push_through_accessor" => self.builtin_push_through_accessor(&args),
            crate::lvalue_call::INDEX_ASSIGN_METHOD => self.builtin_index_assign_method_lvalue(&args, false),
            crate::lvalue_call::INDEX_ASSIGN_METHOD_POS => self.builtin_index_assign_method_pos_lvalue(args),
            crate::lvalue_call::ASSIGN_NAMED_SUB => self.builtin_assign_named_sub_lvalue(&args),
            crate::lvalue_call::ASSIGN_CALLABLE => self.builtin_assign_callable_lvalue(&args),
            "__mutsu_assignment_ro" => self.builtin_assignment_ro(&args),
            "__mutsu_var_has_container" => self.builtin_var_has_container(&args),
            "__mutsu_custom_store" => self.builtin_custom_store(&args),
            "__mutsu_star_lvalue_rhs" => self.builtin_star_lvalue_rhs(&args),
            "__mutsu_sig_bind" => self.builtin_sig_bind(&args),
            "__mutsu_list_assign_rhs" => self.builtin_list_assign_rhs(&args),
            "__mutsu_bind_positional_element" => self.builtin_bind_positional_element(&args),
            "__mutsu_feed_whatever" => self.builtin_feed_whatever(&args),
            "__mutsu_supply_tapped" => self.builtin_supply_tapped(&args),
            "__mutsu_supply_tappable_tap" => Ok(crate::runtime::supply_tap_hook::builtin_supply_tappable_tap(&args)),
            "__mutsu_run_start" => self.run_cued_start_body(&args),
            "__mutsu_setup_event" => self.run_setup_event(&args),
            "__mutsu_break_start" => self.break_cued_start(&args),
            "__mutsu_run_dispatch" => Ok(crate::runtime::methods_promise_scheduler::run_cued_dispatch(&args)),
            "__mutsu_feed_append" => self.builtin_feed_append(&args),
            "__mutsu_feed_append_whatever" => self.builtin_feed_append_whatever(&args),
            "__mutsu_coercion_type" => self.builtin_coercion_type(&args),
            "__mutsu_reverse_andthen" => self.builtin_reverse_andthen(&args),
            "__mutsu_andthen_finalize" => self.builtin_andthen_finalize(&args),
            "__mutsu_metaop_shortcircuit" => self.builtin_metaop_shortcircuit(&args),
            "__mutsu_zip_xx" => self.builtin_zip_xx(&args),
            "__mutsu_cross_xx" => self.builtin_cross_xx(&args),
            "__mutsu_zip_assign" => self.builtin_zip_assign(&args),
            "__mutsu_subscript_adverb" => self.builtin_subscript_adverb(&args),
            "__mutsu_subscript_adverb_error" => crate::runtime::builtins_multidim_subscript::builtin_subscript_adverb_error(&args),
            "__mutsu_subscript_named_adverbs" => self.builtin_subscript_named_adverbs(&args),
            "__mutsu_is_shaped_hash" => Ok(Value::truth(
                args.first()
                    .is_some_and(|target| target.with_deref(crate::value::shaped_hash::shaped_hash_dims).is_some()),
            )),
            "__mutsu_multidim_subscript_adverb" => self.builtin_multidim_subscript_adverb(&args),
            "__mutsu_multidim_exists_adverb" => self.builtin_multidim_exists_adverb(&args),
            "__mutsu_multidim_delete" => self.builtin_multidim_delete(&args),
            "__mutsu_multidim_delete_assoc" => self.builtin_multidim_delete_assoc(&args),
            "__mutsu_multidim_subscript_adverb_dyn" => {
                self.builtin_multidim_subscript_adverb_dyn(&args)
            }
            "__mutsu_multidim_exists_adverb_dyn" => {
                self.builtin_multidim_exists_adverb_dyn(&args)
            }
            "__mutsu_stub_die" => self.builtin_stub_die(&args),
            "__mutsu_stub_fatal" => self.builtin_stub_fatal(&args),
            "__mutsu_undeclared_var_die" => self.builtin_undeclared_var_die(&args),
            "__mutsu_stub_warn" => self.builtin_stub_warn(&args),
            "__mutsu_incdec_nomatch" => self.builtin_incdec_operand(&args),
            "__mutsu_index_var_meta" => self.builtin_index_var_meta(&args),
            "__mutsu_anon_index_var_meta" => self.builtin_anon_index_var_meta(&args),
            "exit" => self.builtin_exit(&args),
            "RUN-MAIN" => self.builtin_run_main(&args),
            "__mutsu_default_args_to_capture" => self.builtin_default_args_to_capture(&args),
            "__mutsu_default_generate_usage" => self.builtin_default_generate_usage(&args),
            "__PROTO_DISPATCH__" => self.call_proto_dispatch(),
            "__mutsu_dispatcher_redispatch" => {
                let mut it = args.into_iter();
                let (Some(name), Some(invocant)) = (it.next(), it.next()) else {
                    return Err(RuntimeError::new("__mutsu_dispatcher_redispatch: bad arguments"));
                };
                self.redispatch_after_dispatcher_wrap(invocant, &name.to_string_value(), it.collect())
            }
            "__mutsu_mixin_next" => self.builtin_mixin_next(args),
            "__mutsu_nextcallee_continue" => self.builtin_nextcallee_continue(args),
            // Multi dispatch control flow
            "callsame" => self.builtin_callsame(),
            "nextsame" => self.builtin_nextsame(),
            "lastcall" => self.builtin_lastcall(),
            "callwith" => self.builtin_callwith(&args),
            "nextwith" => self.builtin_nextwith(&args),
            "samewith" => self.builtin_samewith(&args),
            "nextcallee" => self.builtin_nextcallee(),
            // A coercion type: `Int(Str)`, `Set(Any)`
            _ if fallback.is_some_and(|site| site.static_args.type_name_arg)
                && super::builtins_coerce::is_core_coercer(name)
                && let [arg] = args.as_slice()
                && let Some(literal) =
                    super::type_invocation::coercion_type_literal(name, arg) =>
            {
                Ok(literal)
            }
            // Type coercion
            "Int" | "Num" | "Str" | "Bool" | "Uni" | "Rat" | "FatRat" | "Complex" | "Real"
            | "Numeric" | "Buf" | "Blob" | "buf8" | "buf16" | "buf32" | "buf64" | "blob8"
            | "blob16" | "blob32" | "blob64" => self.builtin_coerce(name, &args),
            // `Buf[uint8]($blob)`: a parameterized buffer type coerces too.
            n if super::builtins_coerce::is_buf_coercer(n) => self.builtin_coerce(name, &args),
            // `IO($x)` is the coercer form of `$x.IO`.
            "IO" if args.len() == 1 => {
                let target = args[0].clone();
                match self.call_method_with_values(target, "IO", Vec::new()) {
                    Err(err) if err.is_method_not_found_for("IO") => {
                        Err(super::types::coerce_impossible_error("IO", &args[0]))
                    }
                    done => done,
                }
            }
            "Array" | "List" | "Hash" | "Seq" => self.builtin_container_coerce(name, &args),
            "Map" => self.builtin_map_coerce(&args),
            "UNBASE" => self.builtin_unbase(&args),
            "RADIX_LIST" => self.builtin_radix_list(&args),
            // Grammar helpers
            "make" => self.builtin_make(&args),
            "made" => self.builtin_made(),
            "__mutsu_make_format" => self.builtin_make_format(&args),
            "__mutsu_quotewords_atom" => self.builtin_quotewords_atom(&args),
            // A colonpair among the words (`« :b<c> »`) is no text.
            "__mutsu_quotewords_val" if matches!(args[0].view(), ValueView::Pair(..) | ValueView::ValuePair(..)) => {
                Ok(args[0].clone())
            }
            "__mutsu_quotewords_val" => {
                let text = self.stringify_value(args[0].clone())?;
                Ok(crate::runtime::builtins_collection::builtin_val(&[Value::str(text)]))
            }
            "__mutsu_words_atom" => self.builtin_words_atom(&args),
            "undefine" => Ok(Value::package(crate::symbol::wk::any())),
            "from-json" | "to-json" => self.builtin_core_json(name, &args),
            // Compiled in front of every `undefine`: the use is a deprecation.
            "__mutsu_deprecated_undefine" => {
                let file = self
                    .env
                    .get("*PROGRAM-NAME")
                    .map(|v| v.deref_container().to_string_value())
                    .unwrap_or_default();
                super::deprecation::record_deprecation(
                    "Core",
                    "undefine",
                    "6.e",
                    "another way: assign a Nil; for Arrays/Hashes, assign Empty or () instead.",
                    &file,
                    self.cur_source_line,
                );
                Ok(Value::NIL)
            }
            // `push @a, |$x`: the arguments are the routine's name, `@a` and `$x`.
            // Cost: O(1), or O(n) of the named arguments when it refuses.
            "__mutsu_push_refuse_slipped_named" => {
                let operand = args.get(2).map(Value::deref_container).unwrap_or(Value::NIL);
                let named: Vec<Value> = match operand.view() {
                    ValueView::Pair(..) | ValueView::ValuePair(..) => vec![operand.clone()],
                    ValueView::Hash(map) => map
                        .iter()
                        .map(|(key, value)| Value::pair(key.to_string(), value.clone()))
                        .collect(),
                    ValueView::Capture { named, .. } => named
                        .iter()
                        .map(|(key, value)| Value::pair(key.to_string(), value.clone()))
                        .collect(),
                    _ => Vec::new(),
                };
                if named.is_empty() {
                    return Ok(Value::NIL);
                }
                let mut call = args[..2].to_vec();
                call.extend(named);
                self.call_function("__mutsu_push_named_no_match", call)
            }
            // Cost: O(a), a = arguments (one type name each).
            "__mutsu_push_named_no_match" => {
                // The SUB forms of `push`/`unshift`/`append`/`prepend` take no named
                // arguments: rakudo's two candidates are `(\a, \b)` and
                // `(\a, **@b is raw)`, and a call with a named argument matches
                // neither (`push @a, :x(1)`).
                let routine = args.first().map(Value::to_string_value).unwrap_or_default();
                let call_args = args.get(1..).unwrap_or(&[]);
                let message = format!(
                    "Cannot resolve caller {}; none of these signatures matches:\n    (\\a, \\b)\n    (\\a, **@b is raw)",
                    crate::runtime::dispatch_proto_call::multi_call_profile(&routine, call_args)
                );
                Err(Self::multi_no_match_exception(&routine, message))
            }
            "__mutsu_undefine_rvalue" => {
                // Called when undefine receives a non-variable expression.
                // Immutable types (Bool, Int, Str, etc.) must die.
                let val = args.first().cloned().unwrap_or(Value::NIL);
                match val.view() {
                    ValueView::Bool(b) => Err(RuntimeError::assignment_ro_typename(
                        "Bool",
                        &format!("{b}"),
                    )),
                    ValueView::Int(i) => {
                        Err(RuntimeError::assignment_ro_typename("Int", &format!("{i}")))
                    }
                    ValueView::Num(n) => {
                        Err(RuntimeError::assignment_ro_typename("Num", &format!("{n}")))
                    }
                    ValueView::Str(s) => Err(RuntimeError::assignment_ro_typename(
                        "Str",
                        &format!("{}", *s),
                    )),
                    ValueView::Rat(n, d) => Err(RuntimeError::assignment_ro_typename(
                        "Rat",
                        &format!("{n}/{d}"),
                    )),
                    ValueView::Sub(sub_def) => {
                        let sub_name = sub_def.name.resolve();
                        Err(RuntimeError::assignment_ro_typename(
                            "Sub",
                            &format!("&{sub_name}"),
                        ))
                    }
                    ValueView::Routine { name, .. } => {
                        let sub_name = name.resolve();
                        Err(RuntimeError::assignment_ro_typename(
                            "Sub",
                            &format!("&{sub_name}"),
                        ))
                    }
                    ValueView::Nil | ValueView::Array(..) | ValueView::Hash(..) => Ok(Value::NIL),
                    _ => Ok(Value::NIL),
                }
            }
            "VAR" => Ok(args.first().cloned().unwrap_or(Value::NIL)),
            // A one-argument call compiles to the method call
            // (`compiler/mop_macro_call.rs`); any other reaches here.
            "WHAT" | "HOW" | "WHO" | "WHICH" | "WHERE" | "DEFINITE" | "REPR"
                if args.len() != 1 =>
            {
                Err(crate::runtime::mop_macro_refute::mop_macro_call_refuted(name, &args))
            }
            // A by-name handle of one (`CORE::<&WHAT>`, `::('&DEFINITE')`)
            // runs the routine's compiled `Sub` (ADR-20164).
            "WHAT" | "HOW" | "WHO" | "WHICH" | "WHERE" | "DEFINITE" | "REPR" => {
                let sub = self
                    .setting_sub(name)
                    .expect("a MOP macro is a setting sub")?;
                self.call_sub_value(sub, args)
            }
            "__MUTSU_SET_META__" => {
                if args.len() < 3 {
                    return Ok(Value::NIL);
                }
                let type_name = args[0].to_string_value();
                let key = args[1].to_string_value();
                let value = args[2].clone();
                self.types.type_metadata_mut(type_name)
                    .insert(key, value);
                Ok(Value::NIL)
            }
            "__MUTSU_EXPORT_TYPE__" => {
                // Record a `is export`-ed type (class/grammar) so a later
                // `use`/`import` of the enclosing module imports it by its bare
                // name. Mirrors the sub `is export` path: the export package is
                // the current package at declaration time. Suppressed exports
                // (e.g. inside an inner block) are skipped, like other exports.
                if self.module.suppress_exports {
                    return Ok(Value::NIL);
                }
                let Some(name) = args.first() else {
                    return Ok(Value::NIL);
                };
                let name = name.to_string_value();
                let tags: Vec<String> = args[1..].iter().map(|a| a.to_string_value()).collect();
                let pkg = self.current_package();
                // A type declared in the module's own `EXPORT::<tag>` stash is
                // already imported by the stash's own export list; filing a
                // variable export under the stash package would make the import
                // bind its short name to nothing (#16332).
                if Self::export_stash_tag(&pkg).is_some() {
                    return Ok(Value::NIL);
                }
                self.register_exported_var(pkg, name, tags);
                Ok(Value::NIL)
            }
            "__mutsu_set_newline" => {
                let pair = args.first().cloned().unwrap_or(Value::NIL);
                // ADR-0021: `:lf` here is data compiled via the positional
                // default (`ValuePair`), not a call-site named argument —
                // accept either flavour, matching the value's own String key.
                let (name, value) = match pair.view() {
                    ValueView::Pair(name, value) => (name.clone(), value.clone()),
                    ValueView::ValuePair(key, value) => match key.view() {
                        ValueView::Str(s) => (s.to_string(), value.clone()),
                        _ => {
                            return Err(RuntimeError::new(
                                "use newline expects a colonpair argument",
                            ));
                        }
                    },
                    _ => {
                        return Err(RuntimeError::new(
                            "use newline expects a colonpair argument",
                        ));
                    }
                };
                if !value.truthy() {
                    return Err(RuntimeError::new("use newline expects a true mode adverb"));
                }
                self.io.newline_mode = match name.as_str() {
                    "lf" => NewlineMode::Lf,
                    "cr" => NewlineMode::Cr,
                    "crlf" => NewlineMode::Crlf,
                    _ => {
                        return Err(RuntimeError::new(format!("Unknown newline mode: {}", name)));
                    }
                };
                let nl = match self.io.newline_mode {
                    NewlineMode::Lf => "\n",
                    NewlineMode::Cr => "\r",
                    NewlineMode::Crlf => "\r\n",
                };
                self.env_mut()
                    .insert("?NL".to_string(), Value::str_from(nl));
                Ok(Value::NIL)
            }
            "require" => self.builtin_require(&args),
            // `cas` with two or three arguments compiles to its atomic forms
            // (`compiler/expr_call.rs`); any other count reaches here, and
            // rakudo refutes it as a plain `X::AdHoc`.
            // Cost: O(1).
            "cas" if !(2..=3).contains(&args.len()) => Err(RuntimeError::new(format!(
                "Too {} positionals passed; expected 2 or 3 arguments but got {}",
                if args.len() < 2 { "few" } else { "many" },
                args.len()
            ))),
            // Array operations
            "shift" | "pop" => self.builtin_pop_or_shift(name, &args),
            "push" | "unshift" | "append" | "prepend" => {
                if args.is_empty() {
                    let msg = format!(
                        "X::TypeCheck::Argument: Calling {name}(Any) will never work with declared signature ($, |)"
                    );
                    let mut attrs = std::collections::HashMap::new();
                    attrs.insert("message".to_string(), Value::str(msg.clone()));
                    let ex = Value::make_instance(crate::sym!("X::TypeCheck::Argument"), attrs);
                    let mut err = RuntimeError::new(msg);
                    err.exception = Some(Box::new(ex));
                    return Err(err);
                }
                // ADR-0044 D1: route to the real native listop implementation
                // (`try_call_listop_function` via `call_function_fallback`)
                // instead of the no-op `Ok(Value::NIL)` this used to return —
                // that silently discarded every mutation reached through a
                // routine value (`&push(@b, 7)`, `my &f = &push; f(@c, 7)`).
                match self.try_call_listop_function(name, &args) {
                    Some(result) => result,
                    None => self.call_function_fallback(name, &args),
                }
            }
            // Introspection
            "callframe" => self.builtin_callframe(&args, 0),
            "caller" => self.builtin_caller(&args),
            // EVAL
            "EVALFILE" => self.builtin_evalfile(&args),
            "EVAL" => self.builtin_eval(&args),
            "repl" => self.builtin_repl(&args),
            // Debug
            "dd" => self.builtin_dd(&args),
            "__mutsu_dd" => self.builtin_dd_rendered(&args),
            // Collection constructors / queries
            "elems" => self.builtin_elems(&args),
            "end" => self.builtin_end(&args),
            // The capitalised spellings are *coercions* (`Mix(+@a) { @a.Mix }`),
            // not `.new` constructors — see `builtin_quanthash_coerce`.
            "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash" if !args.is_empty() => {
                self.builtin_quanthash_coerce(name, &args)
            }
            "set" => self.builtin_set(&args),
            "bag" => self.builtin_bag(&args),
            "mix" => self.builtin_mix(&args),
            "hash" => self.builtin_hash(&args),
            "__object_hash" => self.builtin_object_hash(&args),
            "any" | "all" | "one" | "none" => self.builtin_junction(name, args),
            "pair" => self.builtin_pair(&args),
            "keys" => self.builtin_keys(&args),
            "values" => self.builtin_values(&args),
            "kv" => self.builtin_kv(&args),
            "pairs" => self.builtin_pairs(&args),
            // sign removed (Category A dedup): native_function_1arg "sign"
            // (src/builtins/functions.rs) is authoritative via call_function_fallback.
            "val" => self.builtin_val_routine(&args),
            "min" => self.in_method_call(|vm| vm.builtin_min(&args)),
            "max" => self.in_method_call(|vm| vm.builtin_max(&args)),
            "minmax" => self.in_method_call(|vm| vm.builtin_minmax(&args)),
            "cross" => self.builtin_cross(args),
            "roundrobin" => self.builtin_roundrobin(&args),
            "rotor" => self.builtin_rotor(&args),
            "snitch" => self.builtin_snitch(&args),
            // List operations
            "join" => self.builtin_join(&args),
            "item" => Ok(crate::runtime::builtins_collection::builtin_item(&args)),
            // See `make_list_expr`: the word-quoting literal's reserved
            // spelling, so a user's own `sub list` cannot capture it.
            "list" => self.builtin_list(&args),
            "__mutsu_word_list" => Ok(Self::builtin_word_list(&args)),
            "__mutsu_bare_slurpy" => Ok(Self::builtin_bare_slurpy(&args)),
            "__mutsu_val_word_list" => Ok(Self::builtin_val_word_list(&args)),
            "cache" => self.builtin_cache(&args),
            "circumfix:<[ ]>" => Ok(Self::builtin_array_circumfix(&args)),
            "circumfix:<{ }>" => self.builtin_hash(&args),
            "circumfix:<:{ }>" => self.builtin_object_hash(&args),
            "lol" => Ok(Value::array(args.clone())),
            "flat" => self.builtin_flat(&lazy_arrays_as_lists(name, args)),
            "duckmap" => self.in_method_call(|vm| vm.builtin_duckmap(&args)),
            "deepmap" => self.in_method_call(|vm| vm.builtin_deepmap(&args)),
            "nodemap" => self.in_method_call(|vm| vm.builtin_nodemap(&args)),
            // `Slip($x)` is `$x.Slip`.
            "Slip" if args.len() == 1 && !args[0].is_package_value() => self.call_method_with_values(args[0].clone(), "Slip", vec![]),
            "slip" | "Slip" => self.builtin_slip(&args),
            // Cost: O(a), a = arguments (a multi-argument take builds a List).
            "take" | "take-rw" => {
                // rakudo's `multi sub take()` / `take-rw()` candidate (#20279).
                if args.is_empty() {
                    return Err(RuntimeError::new(format!(
                        "{name} without parameters doesn't make sense"
                    )));
                }
                // Named arguments are accepted and dropped: `take a => 1`
                // takes `Nil`.
                let taken: Vec<Value> = args
                    .iter()
                    .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
                    .cloned()
                    .collect();
                let value = if taken.len() <= 1 {
                    taken.into_iter().next().unwrap_or(Value::NIL)
                } else {
                    // take with multiple args creates a single list element
                    Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(taken)),
                        crate::value::ArrayKind::List,
                    )
                };
                self.builtin_take_value(value)
            }
            "emit" => {
                let value = args.first().cloned().unwrap_or(Value::NIL);
                // A lexical `&emit` in scope shadows the control-flow builtin,
                // same as any other declared name shadows a builtin (see
                // todo/tickets/code-lexical-does-not-shadow-a-builtin.md). The
                // compile-time `amp_binding_in_active_scope` check normally
                // routes a shadowed bare `emit(...)` straight to the binding
                // without ever reaching this fallback — except a `supply { … }`
                // on-demand body is re-compiled from its AST on every
                // invocation (`call_sub_value` -> `eval_block_value`), which
                // starts a fresh compiler with no enclosing lexical-scope
                // metadata, so that compile-time check is blind here. Fall
                // back to a runtime env lookup: `&emit` lives in `env` under
                // its `&`-prefixed key regardless of how the call compiled.
                if let Some(callable) = self.env.get("&emit").cloned()
                    && Self::env_callable_is_lexical_override(&callable, "emit")
                {
                    return self.call_sub_value(callable, vec![value]);
                }
                // `emit` is caught by the innermost *dynamically* enclosing
                // supply, not the lexically enclosing one: a sub declared
                // outside a supply block still emits into it when called from
                // inside (raku prints `1, 2` for
                // `sub e($x) { emit $x }; supply { e(1); emit 2 }`). The
                // parser's `supply` rewrite only reaches `emit` written
                // directly in the body, so route through the active emit
                // buffer here — the same buffer the `.emit` method form uses.
                self.emit_to_supply(value)
            }
            "return" => {
                let mut err = RuntimeError::new("return");
                // `0 or return 1, 2`: the listop's arguments are the returned
                // list, as for the statement form.
                err.return_value = Some(match args.len() {
                    0 => Value::NIL,
                    1 => args[0].clone(),
                    _ => Value::array(args.to_vec()),
                });
                Err(err)
            }
            "reverse" => self.builtin_reverse(&args),
            "sort" => self.in_method_call(|vm| vm.builtin_sort(&args)),
            "unique" => {
                let args = lazy_arrays_as_lists(name, args);
                self.in_method_call(|vm| vm.builtin_unique(&args))
            }
            "repeated" => {
                let args = lazy_arrays_as_lists(name, args);
                self.in_method_call(|vm| vm.builtin_repeated(&args))
            }
            "squish" => {
                let args = lazy_arrays_as_lists(name, args);
                self.in_method_call(|vm| vm.builtin_squish(&args))
            }
            "reduce" => self.in_method_call(|vm| vm.builtin_reduce(&args)),
            "produce" => self.in_method_call(|vm| vm.builtin_produce(&args)),
            // Higher-order functions
            "map" => self.builtin_map(&lazy_arrays_as_lists(name, args)),
            "grep" => self.builtin_grep(&lazy_arrays_as_lists(name, args)),
            "snip" => self.builtin_snip(&args),
            "first" => {
                let args = lazy_arrays_as_lists(name, args);
                self.in_method_call(|vm| vm.builtin_first(&args))
            }
            // `head($n, +values)` / `tail($n, +values)`.
            "head" | "tail" => {
                if args.is_empty() {
                    return Err(RuntimeError::new(format!(
                        "Too few positionals passed to '{name}'"
                    )));
                }
                let list = self.one_arg_rule_list(&args[1..])?;
                self.call_list_end_method(list, name, args[0].clone())
            }
            // The core list routine. `Test`'s `skip($reason?, $count = 1)` is an
            // ordinary imported sub from the vendored `Test.rakumod` and is
            // resolved before this arm; the two used to be disambiguated here by
            // `skip_call_is_list_skip` because one of them was a native handler
            // (#7566).
            "skip" => self.builtin_skip(&args),
            // `gist(1, 2)` is the gist of the list of its arguments.
            "gist" if !args.is_empty() => {
                let shown = match args.as_slice() {
                    [only] => only.clone(),
                    _ => Value::array(args.to_vec()),
                };
                self.call_method_with_values(shown, "gist", Vec::new())
            }
            "classify" | "categorize" => match self.classify_test_refusal(name, &args) {
                Some(refused) => Err(refused),
                None => self.in_method_call(|vm| vm.builtin_classify(name, &args)),
            },
            // String functions
            "index" => {
                if args.is_empty() {
                    return Err(RuntimeError::new("Too few positionals passed to 'index'"));
                }
                let target = args[0].clone();
                let method_args = args[1..].to_vec();
                // Junction auto-threading on first argument
                if let ValueView::Junction { kind, values } = target.view() {
                    let mut results = Vec::new();
                    for v in values.iter() {
                        results.push(self.call_method_with_values(
                            v.clone(),
                            "index",
                            method_args.clone(),
                        )?);
                    }
                    return Ok(Value::junction(kind, results));
                }
                self.call_method_with_values(target, "index", method_args)
            }
            "indices" => {
                if args.is_empty() {
                    return Err(RuntimeError::new("Too few positionals passed to 'indices'"));
                }
                let target = args[0].clone();
                let method_args = args[1..].to_vec();
                self.call_method_with_values(target, "indices", method_args)
            }
            "rotate" if args.len() == 2 => {
                let by = args[1].clone();
                self.call_method_with_values(args[0].clone(), "rotate", vec![by])
            }
            "rindex" => {
                if args.is_empty() {
                    return Err(RuntimeError::new("Too few positionals passed to 'rindex'"));
                }
                let target = args[0].clone();
                let method_args = args[1..].to_vec();
                self.call_method_with_values(target, "rindex", method_args)
            }
            // chrs / ords / unival / univals removed (Category A dedup): native
            // implementations in src/builtins/functions.rs are authoritative
            // (chrs routed through native_function_variadic; ords/unival/univals
            // via native_function_1arg) and reached via call_function_fallback.
            "sprintf" | "zprintf" => {
                // `sprintf(Str(Cool) $format, *@args)`: a Junction *format*
                // autothreads through the `Str(Cool)` coercion, yielding a
                // Junction of formatted strings (`sprintf("%s"|"[%s]", 5)` is
                // `any("5", "[5]")`). A Junction in `@args` does not autothread
                // — the slurpy is untyped, so the directive rejects it.
                self.sprintf_threaded(&args, name == "zprintf")
            }
            "printf" => {
                // Same format autothreading as `sprintf`, plus Rakudo's extra
                // `:(Str(Cool) $format, Junction:D \j)` candidate: a *single*
                // Junction argument autothreads over its eigenstates, printing
                // the format once per member (`printf("%.2f ", 1/3|1/4|3/4)`).
                // Two Junction arguments hit the slurpy candidate and die, so
                // only the exactly-one-argument shape threads.
                if let Some((kind, formats)) = sprintf_format_junction(&args) {
                    let mut results = Vec::with_capacity(formats.len());
                    for f in formats {
                        let mut threaded = args.clone();
                        threaded[0] = f;
                        results.push(self.call_function(name, threaded)?);
                    }
                    return Ok(Value::junction(kind, results));
                }
                if args.len() == 2
                    && let ValueView::Junction { kind, values } = args[1].view()
                {
                    let members: Vec<Value> = values.iter().cloned().collect();
                    let mut results = Vec::with_capacity(members.len());
                    for v in members {
                        results.push(self.call_function(name, vec![args[0].clone(), v])?);
                    }
                    return Ok(Value::junction(kind, results));
                }
                let formatted = self.builtin_sprintf(&args, false)?;
                self.write_to_named_handle("$*OUT", &formatted.to_string_value(), false)?;
                Ok(Value::TRUE)
            }
            "split" => self.handle_split_function(args),
            "parse-base" => {
                let s = args
                    .first()
                    .map(|v| v.to_string_value())
                    .unwrap_or_default();
                let radix = match args.get(1).map(Value::view) {
                    Some(ValueView::Int(n)) => n,
                    Some(ValueView::Str(s)) => s.parse::<i64>().unwrap_or(10),
                    _ => 10,
                };
                Ok(crate::builtins::parse_base::parse_base(&s, radix))
            }
            // File I/O
            "slurp" | "spurt" | "unlink" | "open" | "close" | "dir" | "copy" | "rename" | "move"
            | "chmod" | "chown" | "mkdir" | "rmdir" | "link" | "symlink" => self
                .try_native_io_function(name, &args)
                .unwrap_or(Ok(Value::NIL)),
            "chdir" => self.builtin_chdir(&args),
            "indir" => {
                crate::runtime::io_env::refuse_empty_paths(name, &args)?;
                let coerced = self.coerced_path_arguments(name, &args)?;
                self.builtin_indir(coerced.as_deref().unwrap_or(&args))
            }
            "tmpdir" => self.builtin_tmpdir(&args),
            "homedir" => self.builtin_homedir(&args),
            // I/O functions
            "warn" => self.builtin_warn(&args),
            "print" | "say" | "put" | "note" => self.builtin_print(name, &args),
            "sink" => {
                // sink evaluates args and returns Nil.
                // If the argument is a block/sub, call it first.
                let mut sunk = args.first().cloned().unwrap_or(Value::NIL);
                if matches!(sunk.view(), ValueView::Sub(_)) {
                    sunk = self.call_sub_value(sunk, Vec::new())?;
                }
                if let Some(thrown) = self.throw_failed_control(&sunk, true) {
                    thrown?;
                } else if let ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } = sunk.view()
                    && crate::value::failure_class::is_failure_class(class_name)
                    && let Some(ex) = attributes.as_map().get(crate::sym!("exception"))
                {
                    let mut err = RuntimeError::new(ex.to_string_value());
                    err.exception = Some(Box::new(ex.clone()));
                    return Err(err);
                }
                Ok(Value::NIL)
            }
            "quietly" => {
                let Some(first) = args.first().cloned() else {
                    return Ok(Value::NIL);
                };
                let is_callable = matches!(
                    first.view(),
                    ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
                );
                if is_callable {
                    self.push_warn_suppression();
                    let result = self.call_sub_value(first, Vec::new());
                    self.io.pop_warn_suppression();
                    match result {
                        Err(e) if e.is_warn() => Ok(Value::NIL),
                        other => other,
                    }
                } else {
                    Ok(first)
                }
            }
            "prompt" => self.builtin_prompt(&args),
            "get" => self.builtin_get(&args),
            "getc" => self.builtin_getc(&args),
            "lines" => self.builtin_lines(&args),
            "words" => self.builtin_words(&args),
            // System
            "getlogin" => Ok(Value::str(crate::runtime::system_introspect::get_login_name().unwrap_or_default())),
            "gethost" => self.builtin_gethost(&args),
            "chroot" => self.builtin_chroot(&args),
            "run" => self.builtin_run(&args),
            "shell" => self.builtin_shell(&args),
            "QX" | "__mutsu_qx" => self.builtin_qx(&args),
            "kill" => self.builtin_kill(&args),
            "syscall" => self.builtin_syscall(&args),
            "sleep" => self.builtin_sleep(&args),
            "sleep-timer" => self.builtin_sleep_timer(&args),
            "sleep-until" => self.builtin_sleep_until(&args),
            // Concurrency (single-threaded simulation)
            "start" => self.builtin_start(args),
            "await" => self.builtin_await(&args),
            "full-barrier" => Ok(Value::NIL),
            "atomic-fetch" => Ok(args.first().cloned().unwrap_or(Value::NIL)),
            "__mutsu_trait_mod_does_apply"
            | "__mutsu_attribute_set_default"
            | "__mutsu_routine_export"
            | "__mutsu_routine_set_returns"
            | "__mutsu_comp_lang"
            | "__mutsu_compiler_eval" => self
                .try_prelude_primitive(name, &args)
                .unwrap_or_else(|| Err(RuntimeError::new(format!("Unknown function: {name}")))),
            // The FETCH/STORE of a native positional reference (#11209).
            // Cost: O(1) amortized (one element decoded or encoded).
            "__mutsu_native_posref_fetch" | "__mutsu_native_posref_store" => self
                .try_native_pos_ref_routine(name, &args)
                .unwrap_or_else(|| Err(RuntimeError::new(format!("Unknown function: {name}")))),
            // The FETCH/STORE of a QuantHash's weight (#23213).
            // Cost: O(1) expected (one entry read or written).
            "__mutsu_quanthash_elemref_fetch" | "__mutsu_quanthash_elemref_store" => self
                .try_quanthash_elem_ref_routine(name, &args)
                .unwrap_or_else(|| Err(RuntimeError::new(format!("Unknown function: {name}")))),
            // The FETCH/STORE of a native attribute reference to a CStruct
            // field (#14744).
            // Cost: O(f) (one layout lookup, one field read or write).
            "__mutsu_native_attrref_fetch" | "__mutsu_native_attrref_store" => self
                .try_native_attr_ref_routine(name, &args)
                .unwrap_or_else(|| Err(RuntimeError::new(format!("Unknown function: {name}")))),
            // The FETCH/STORE of a native lexical reference (#11498).
            // Cost: O(1) (one cell read or write).
            "__mutsu_native_lexref_fetch" | "__mutsu_native_lexref_store" => self
                .try_native_lex_ref_routine(name, &args)
                .unwrap_or_else(|| Err(RuntimeError::new(format!("Unknown function: {name}")))),
            // Cost: O(n) expected, n = length of the file name (interned).
            "__mutsu_outer_var" => Ok(crate::runtime::parse_time_outer_vars::builtin_outer_var(&args)),
            "__mutsu_slang_shim" => self.builtin_slang_shim(&args),
            // A parse-time `statement` action's `$*R` (ADR-21813 §2.2, §2.3).
            // Cost: O(1) to record a merge; O(s) for a lookup, s = open scopes.
            "__mutsu_slang_merge_lexical" => {
                let name = args.first().map(Value::to_string_value).unwrap_or_default();
                let value = args.get(1).cloned().unwrap_or(Value::NIL);
                if !crate::rakuast::slang_statement_action::note_merge(name.clone(), crate::rakuast::Item::from(value)) {
                    return Err(RuntimeError::new(format!(
                        "merge-generated-lexical-declaration of '{name}' outside a parse"
                    )));
                }
                Ok(Value::NIL)
            }
            // Cost: O(i), i = the unit's parse-time imports.
            "__mutsu_slang_parse_lexical_value" => {
                let name = args.first().map(Value::to_string_value).unwrap_or_default();
                Ok(self.parse_time_import_value(&name).unwrap_or(Value::NIL))
            }
            "__mutsu_slang_parse_lexical" => {
                let name = args.first().map(Value::to_string_value).unwrap_or_default();
                let current_only = args.get(1).is_some_and(Value::truthy);
                Ok(Value::truth(crate::runtime::slang_host_inline::in_unit_parse_state(|| {
                    crate::parser::parse_scope_declares(&name, current_only)
                })))
            }
            "__mutsu_slang_named_language" => self.regex_state.builtin_slang_named_language(&args),
            "__mutsu_grammar_match" => self.builtin_grammar_match(&args),
            // Cost: O(log n), n = built-in operator count.
            "__mutsu_operator_properties" => Ok((crate::rakuast_model::operator_props::lookup(
                &args.first().map(|v| v.to_string_value()).unwrap_or_default(),
                &args.get(1).map(|v| v.to_string_value()).unwrap_or_default(),
            )
            .unwrap_or(crate::rakuast::Item::from(Value::NIL))).to_value()),
            // Cost: O(1) plus the MAIN call.
            "__mutsu_dispatch_main" => {
                if !self.control.is_halted() {
                    self.dispatch_main(&crate::opcode::CompiledFns::default())?;
                }
                Ok(Value::NIL)
            }
            "__mutsu_atomic_fetch_var" => self.builtin_atomic_fetch_var(&args),
            "__mutsu_atomic_store_var" => self.builtin_atomic_store_var(&args),
            "__mutsu_atomic_int_target" => self.builtin_atomic_int_target(&args),
            "__mutsu_atomic_narrow_target" => self.builtin_atomic_narrow_target(&args),
            "__mutsu_atomic_add_var" => {
                self.builtin_atomic_sum_var(&args, super::builtins_atomic::atomic_sum)
            }
            "__mutsu_cas_add_var" => self.builtin_atomic_add_var(&args),
            "__mutsu_atomic_fetch_add_var" => self.builtin_atomic_fetch_add_var(&args),
            "__mutsu_atomic_post_inc_var" => self.builtin_atomic_post_inc_var(&args),
            "__mutsu_atomic_pre_inc_var" => self.builtin_atomic_pre_inc_var(&args),
            "__mutsu_atomic_post_dec_var" => self.builtin_atomic_post_dec_var(&args),
            "__mutsu_cas_var" => self.builtin_cas_var(&args),
            "__mutsu_atomic_elem" => self.builtin_atomic_elem(&args),
            "__mutsu_cas_array_elem" => self.builtin_cas_array_elem(args),
            "__mutsu_cas_attr" => self.builtin_cas_attr(args),
            "__mutsu_cas_array_elem_code" => self.builtin_cas_array_elem_code(args),
            "__mutsu_cas_array_multidim_code" => self.builtin_cas_array_multidim_code(args),
            "__mutsu_cas_array_multidim" => self.builtin_cas_array_multidim(args),
            "__mutsu_cas_hash_elem" => self.builtin_cas_hash_elem(args),
            "__mutsu_atomic_pre_dec_var" => self.builtin_atomic_pre_dec_var(&args),
            "__mutsu_item_copies" => self.builtin_item_copies(&args),
            "__mutsu_sorted_items" => self.builtin_sorted_items(&args),
            "__mutsu_hyper_prefix" => self.builtin_hyper_prefix(&args),
            "__mutsu_check_default_type" => self.builtin_check_default_type(args),
            "signal" => self.builtin_signal(&args),
            // The subscript operators as ordinary CORE routines (see
            // `builtins_postcircumfix.rs`): callable by name, and what
            // `&postcircumfix:<[ ]>` resolves to as a term.
            "postcircumfix:<[ ]>" => self.builtin_postcircumfix_subscript(&args, true),
            "postcircumfix:<{ }>" => self.builtin_postcircumfix_subscript(&args, false),
            "postcircumfix:<[; ]>" => self.builtin_postcircumfix_multidim(&args),
            // Boolean coercion functions
            "not" => self.truth_of_only_argument(&args).map(|t| Value::truth(!t)),
            "so" => self.truth_of_only_argument(&args).map(Value::truth),
            // Fallback
            // CREATE: allocate bare instance (used as a method found via find_method)
            "CREATE" => {
                if let Some(target) = args.first() {
                    self.call_method_with_values(target.clone(), "CREATE", vec![])
                } else {
                    Ok(Value::NIL)
                }
            }
            _ if let Some(site) = fallback => {
                self.call_function_fallback_with(name, &args, None, site)
            }
            _ => Err(self.multi_no_match_error(name, &args)),
        }
    }

    pub(crate) fn is_builtin_function(name: &str) -> bool {
        crate::builtin_functions::is_builtin_function(name)
    }

    /// Whether some builtin route answers a bare call of `name` -- the
    /// `BUILTIN_FUNCTION_NAMES` list plus every name `call_function_arms`
    /// and the arity dispatchers match on (`emit`, `first`, `take`, ...),
    /// which `EVAL_KNOWN_ROUTINE_NAMES` unions. A superset: a name listed
    /// here that no builtin actually answers only costs its caller a probe.
    // Cost: O(len(name)) -- two hash probes.
    pub(crate) fn is_builtin_routine_name(name: &str) -> bool {
        Self::is_builtin_function(name) || system_eval_names::is_eval_known_routine_name(name)
    }



    pub(crate) fn is_core_code_ref_function(name: &str) -> bool {
        CORE_CODE_REF_FUNCTION_NAMES.contains(&name)
    }

    /// Builtin `skip(N, list)` function — skips N elements from the list.
    pub(crate) fn builtin_skip(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.is_empty() {
            return Err(RuntimeError::new("Too few positionals passed to 'skip'"));
        }
        let skip_spec = args[0].clone();
        let list = self.one_arg_rule_list(&args[1..])?;
        self.call_list_end_method(list, "skip", skip_spec)
    }

    /// `.head($n)`, `.tail($n)` or `.skip($n)` on a list that may not end:
    /// `head` pulls the elements it answers with, `skip` is a lazy stage.
    // Cost: O(n) pulls for `head` of a lazy list; otherwise the method's own.
    fn call_list_end_method(
        &mut self,
        list: Value,
        method: &str,
        count: Value,
    ) -> Result<Value, RuntimeError> {
        let count = vec![count];
        if let Some(stream) = self.lazy_stream(&list, method, &count)? {
            return Ok(stream);
        }
        if let ValueView::LazyList(lazy) = list.view()
            && let Some(n) = crate::builtins::method_table::seq_prefix::prefix_call(method, &count)
                .and_then(|call| call.count())
        {
            let mut items = self.force_lazy_list_vm_n(&lazy, n)?;
            items.truncate(n);
            return Ok(Value::seq(items));
        }
        self.call_method_with_values(list, method, count)
            .map(Self::routine_seq)
    }

    // Reduce/produce/zip operations are in builtins_reduce.rs
}

/// `sprintf`/`printf` declare their format as `Str(Cool) $format`, and a
/// `Junction` autothreads through that coercion. Returns the junction kind
/// and its eigenstates when the format argument is a `Junction`.
fn sprintf_format_junction(args: &[Value]) -> Option<(crate::value::JunctionKind, Vec<Value>)> {
    match args.first()?.view() {
        ValueView::Junction { kind, values } => Some((kind, values.iter().cloned().collect())),
        _ => None,
    }
}

impl Interpreter {
    /// `sprintf` over a format that may be a Junction, of Junctions at any depth.
    // Cost: O(e * f), e = eigenstates of the format, f = one formatting.
    fn sprintf_threaded(&mut self, args: &[Value], zero: bool) -> Result<Value, RuntimeError> {
        let Some((kind, formats)) = sprintf_format_junction(args) else {
            return self.builtin_sprintf(args, zero);
        };
        let mut threaded = args.to_vec();
        let mut results = Vec::with_capacity(formats.len());
        for format in formats {
            threaded[0] = format;
            results.push(self.sprintf_threaded(&threaded, zero)?);
        }
        Ok(Value::junction(kind, results))
    }

    /// The text `printf` writes for `args`: a Junction as the format, or as the
    /// only argument, prints once per eigenstate, in order.
    // Cost: O(e * f), e = eigenstates, f = one formatting.
    pub(crate) fn printf_text(&mut self, args: &[Value]) -> Result<String, RuntimeError> {
        let threads = |v: &Value| match v.view() {
            ValueView::Junction { values, .. } => Some(values.iter().cloned().collect::<Vec<_>>()),
            _ => None,
        };
        let (place, eigenstates) = match args {
            [format, ..] if threads(format).is_some() => (0, threads(format)),
            [_, only] => (1, threads(only)),
            _ => (0, None),
        };
        let Some(eigenstates) = eigenstates else {
            let formatted = self.builtin_sprintf(args, false)?;
            return Ok(formatted.to_string_value());
        };
        let mut threaded = args.to_vec();
        let mut text = String::new();
        for eigenstate in eigenstates {
            threaded[place] = eigenstate;
            text.push_str(&self.printf_text(&threaded)?);
        }
        Ok(text)
    }
}

// Cost: O(v), v = number of variants.
/// The variant of `enum_name` named `name` (a CLI argument spelling such as
/// `Rock`), unlike [`crate::runtime::Interpreter::coerce_to_enum_variant`], which looks up by value.
pub(super) fn enum_variant_by_name(
    enum_name: &str,
    variants: &[(String, EnumValue)],
    name: &str,
) -> Option<Value> {
    variants
        .iter()
        .enumerate()
        .find(|(_, (key, _))| key == name)
        .map(|(idx, (key, val))| {
            Value::enum_parts(
                Symbol::intern(enum_name),
                Symbol::intern(key),
                val.clone(),
                idx,
            )
        })
}

/// MOP pseudo-methods (`WHAT`, `HOW`, `VAR`) that Raku also exposes as
/// first-class `&`-callables (`&WHAT`, `.map(&WHAT)`). They are dispatched as
/// bare functions (see the function-call handler), but are deliberately kept
/// out of `BUILTIN_FUNCTION_NAMES` so they do not shadow the same-named
/// methods in other resolution paths; `resolve_code_var` special-cases them.
pub(crate) fn is_mop_macro_function(name: &str) -> bool {
    matches!(name, "WHAT" | "HOW" | "VAR")
}

/// Core subs that are callable as bare functions but are dispatched by a
/// route other than `BUILTIN_FUNCTION_NAMES` (the list-method-shaped
/// `pick`/`roll`/`head`/..., which the call path forwards to the method on
/// their last argument). Adding them to `BUILTIN_FUNCTION_NAMES` would
/// change how their calls dispatch (`pick(*, @list)` stops working), so
/// `resolve_code_var` consults this list only to expose `&pick`, `&roll`,
/// ... as first-class Routine values; calling one goes through the same
/// by-name function dispatch as a bare call.
pub(crate) fn core_code_ref_function_names() -> &'static [&'static str] {
    CORE_CODE_REF_FUNCTION_NAMES
}
