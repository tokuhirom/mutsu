use super::*;
use crate::core_ext::LazyListLazyPipeCtorsExt;

impl Interpreter {
    /// Dispatch a pure native method, then settle any resumable warning it
    /// raised *at the raise site*.
    ///
    /// A pure native method has no `&mut Interpreter`, so the only way it can
    /// signal `Use of uninitialized value ...` / `Use of Nil in ... context` is
    /// to return `RuntimeError::warn_signal_with_resume`. Letting that unwind is
    /// wrong twice over: the resume value rides in `return_value`, which the
    /// enclosing routine boundary applies as an explicit `return` (abandoning
    /// the rest of the body), and a `CONTROL { when CX::Warn { … .resume } }`
    /// handler further up has no raise site left to resume into. `warns-like
    /// { Int.Numeric }, …` — roast's `Test::Util` idiom — lost every statement
    /// after the call that way.
    ///
    /// [`raise_resumable_warning`](Self::raise_resumable_warning) is the shared
    /// settle path: print-and-resume when no CONTROL handler is active, run a
    /// resume-safe handler inline, and otherwise fall back to the same
    /// unwinding signal as before.
    pub(crate) fn try_native_method(
        &mut self,
        target: &Value,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let _region = crate::profile::enter(crate::profile::Region::NativeBuiltin);
        if crate::runtime::count_argument::call_must_read(method_sym, args)
            && !self.native_lever_a_user_override_sym(target, method_sym)
        {
            match self.method_counts(target, method_sym, args) {
                Ok(None) => {}
                // A decline leaves the call to the by-name path, which reads
                // the counts itself; a call site reads them ahead of both
                // (`counts_read_ahead`).
                Ok(Some(read)) => return self.try_native_method(target, method_sym, &read),
                Err(e) => return Some(Err(e)),
            }
        }
        // A name the built-in method does not bind goes to its `*%_`. Asked
        // here for the steps below, which count the arguments.
        if let Some(bound) = self.without_swallowed_nameds(target, method_sym.as_str(), args) {
            return self.try_native_method(target, method_sym, &bound);
        }
        // A role mixed into a number may declare the `Str` that its text
        // methods read (#24805), and an `is Hash` object is read as the text of
        // its elements.
        if (target.is_mixin_value()
            || crate::runtime::cool_type_object_gate::holds_elements(target))
            && let Some(answer) = self.cool_instance_text_via_str(target, method_sym.as_str(), args)
        {
            return Some(answer);
        }
        // Some interpreter rows inspect receiver state before a pure row of
        // the same owner can answer. A declined row leaves the ordinary table
        // lookup untouched; a user declaration still takes precedence.
        if let Some(id) = crate::builtins::method_table::preemptive_mu_row(method_sym, args.len()) {
            match self.user_shadows_builtin(target, method_sym, args) {
                Ok(true) => return None,
                Ok(false) => {}
                Err(e) => return Some(Err(e)),
            }
            if let Some(answer) = crate::builtins::method_table::invoke_in(id, self, target, args) {
                return Some(self.settle_native_warning(answer));
            }
        }
        // A built-in iterator's protocol rows are owner-only. Resolve them at
        // this common native entry so both method opcodes take the same path.
        // A user augment or wrapper still takes precedence; the Iterator
        // role's own defaults do not shadow a built-in iterator's rows.
        if matches!(
            target.receiver_shape(),
            Some(
                crate::value::DispatchShape::Iterator
                    | crate::value::DispatchShape::PredictiveIterator
            )
        ) && !self.native_lever_a_user_override_sym(target, method_sym)
            && let Some(owners) = crate::builtins::method_table::opaque_owners_of(target)
            && let Some(answer) = crate::builtins::method_table::invoke_owner(
                self,
                owners,
                method_sym.as_str(),
                args,
                || target.clone(),
            )
        {
            #[cfg(debug_assertions)]
            super::vm_iterator_site_lane::note_native_iterator_answer();
            return Some(self.settle_native_warning(answer));
        }
        // The receiver step (ADR-11276 §2.4, `method_table::receiver_step`):
        // a container is transparent, a hash-like receiver and a `Match`
        // answer `Any`'s `self.list.METHOD` methods on their list, an enum
        // member and a user `IO::Path` subclass delegate to the value standing
        // in for them, and a `Channel` subclass coerces its channel. The
        // container's own `.raku` is the renderer's, below.
        match crate::builtins::method_table::receiver_step::step_in(
            self,
            target,
            method_sym.as_str(),
            args.len(),
        ) {
            // The rows read no list that is still to be received: the by-name
            // entry pulls it.
            Some(crate::builtins::method_table::receiver_step::Step::Redirect(receiver, _))
                if matches!(target.view(), ValueView::Channel(_))
                    && receiver.is_lazy_list_value() =>
            {
                return None;
            }
            Some(crate::builtins::method_table::receiver_step::Step::Redirect(receiver, _)) => {
                return self.try_native_method(&receiver, method_sym, args);
            }
            Some(crate::builtins::method_table::receiver_step::Step::Answer(answer)) => {
                return Some(answer);
            }
            Some(crate::builtins::method_table::receiver_step::Step::Itself) | None => {}
        }
        // The rows below compute with the elements' values and cannot run the
        // FETCH of a `Proxy` among them (#23277).
        if target.is_array_view_value()
            && crate::runtime::proxy_store::computes_with_elements(method_sym.as_str())
            && let Some(fetched) = self.list_with_proxies_fetched(target)
        {
            return match fetched {
                Ok(list) => self.try_native_method(&list, method_sym, args),
                Err(e) => Some(Err(e)),
            };
        }
        // ADR-0058: a native method reads its ARGUMENTS' elements through pure
        // Rust (the receiver is already handled by
        // `reify_or_consume_seq_target`), so a still-deferred `.map` argument —
        // `600.polymod((1..3).map(* * 3))` — must run its callback first. A
        // method the receiver's class declares binds them itself.
        if let Err(e) = self.reify_map_grep_seq_method_args(target, method_sym, args) {
            return Some(Err(e));
        }
        // A native method takes its arguments by value, so the reference an
        // element of a native `CArray` answers (`$c[0]` is an `IntPosRef`) is
        // read before the number in it reaches pure Rust:
        // `$blob.subbuf(0, $c[0])`. Only these references: reading one has no
        // effect, so a method this call does not handle natively -- which then
        // binds the original argument and reads it again -- cannot tell. Any
        // other `Proxy` is read once by the parameter that binds it (a bound
        // `Mu $test` of `grep`), and a bind keeps the container.
        // A shared scalar cell (`ContainerRef`) is read the same way: a spread
        // capture keeps the containers of its positionals (`|\($p, 2)`, or the
        // `|c` a `method subbuf(|c) { $.ords.subbuf(|c) }` forwards), and a
        // native row refuses a container argument (#12907).
        // Cost: O(n) tag probes, n = arguments; no allocation unless one is a reference.
        if args
            .iter()
            .any(|a| a.is_proxy_value() || a.is_container_ref())
            && !method_sym.as_str().starts_with("BIND")
            && !method_sym.as_str().starts_with("bind")
            // `Range.int-bounds($from is rw, $to is rw)` writes into the
            // element containers its call site handed over (its row is
            // `RowFlags::CONTAINER_ARGS`, #20855).
            && !(method_sym.as_str() == "int-bounds" && target.is_range())
        {
            let mut fetched = Vec::with_capacity(args.len());
            for arg in args {
                if arg.is_container_ref() {
                    fetched.push(arg.deref_container());
                } else if arg.is_proxy_value() {
                    match self.auto_fetch_proxy(arg) {
                        Ok(value) => fetched.push(value),
                        Err(e) => return Some(Err(e)),
                    }
                } else {
                    fetched.push(arg.clone());
                }
            }
            return self.try_native_method(target, method_sym, &fetched);
        }
        // A receiver state only the general entry reads (a `Proxy`, an element
        // source behind a user iterator, a lazy source, an enum type object's
        // `pick`/`roll`, a typed `Hash.raku`): neither the table nor a cascade
        // answers it (`receiver_step::general_entry_owns`).
        if crate::builtins::method_table::receiver_step::general_entry_owns(
            self,
            target,
            method_sym.as_str(),
            args.len(),
        ) {
            return None;
        }
        // `Any` rows may need to inspect a user list or an Iterable element
        // before a pure row can answer. Their handlers decline ordinary
        // receivers; the name index keeps unrelated calls off the row.
        if let Some(row) = crate::builtins::method_table::preemptive_any_row(method_sym, args.len())
            && let Some(answer) =
                crate::builtins::method_table::invoke_preemptive_any_row(row, self, target, args)
        {
            return Some(self.settle_native_warning(answer));
        }
        // The built-in method table (ADR-11276, #8888). For a plain receiver
        // of a shape it covers, a row is the method's implementation, and no
        // probe between here and the family cascade can claim the call: each
        // is gated on a method name with no row, or on a receiver kind
        // `dispatch_shape` refuses -- the two `Cool` gates just below only
        // ever claim a type object. So the table goes first and the walk is
        // skipped outright. `builtins::method_table` cross-checks itself
        // against the full path in debug builds.
        //
        // The one thing the table cannot decide is whether user code has
        // `augment`ed the receiver's builtin type with a method of this name,
        // which is a property of the registry rather than of the call: that
        // stays the same memoized gate the general path applies.
        if let Some(result) = crate::builtins::method_table::try_dispatch_in(
            self,
            |vm| !vm.native_lever_a_user_override_sym(target, method_sym),
            target,
            method_sym,
            args,
        ) {
            return Some(self.settle_native_warning(result));
        }
        // A user RakuAST subclass keeps its native parent node in the instance.
        // Its opaque Instance shape cannot select the parent's owner-only rows,
        // so resolve those rows through the declared MRO after user overrides.
        if let ValueView::Instance { attributes, .. } = target.view()
            && attributes.rakuast_base().is_some()
            && !self.native_lever_a_user_override_sym(target, method_sym)
        {
            let ancestors = self.dispatch_owner_chain(target);
            let owners: Vec<&str> = ancestors
                .iter()
                .map(|owner| owner.as_str())
                .filter(|owner| owner.starts_with("RakuAST::"))
                .collect();
            if let Some(result) = crate::builtins::method_table::invoke_owner(
                self,
                &owners,
                method_sym.as_str(),
                args,
                || target.clone(),
            ) {
                return Some(self.settle_native_warning(result));
            }
        }
        // ADR-0068 §20: the cascades read a shared Array/Hash receiver with
        // nothing held, as the table's own entry (`dispatch::call`) would not:
        // a leaf read holds the node's stripe, any other read runs on a
        // snapshot.
        let method_name = method_sym.as_str();
        let _read = if crate::value::container_lock::multi_mutator_threads_live()
            && crate::value::container_read::is_leaf_structure_read(method_name)
        {
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, target)
        } else {
            None
        };
        let snapshot = crate::value::container_read::snapshot_read_receiver(method_name, target);
        let target = snapshot.as_ref().unwrap_or(target);
        if let Some(result) = self.try_native_method_raw(target, method_sym, args) {
            return Some(self.settle_native_warning(result));
        }
        // `Any`'s iteration and coercion rows are owner-only, so the table's
        // shape lookup above does not reach them; ask them the way the by-name
        // dispatcher would, without its fallback (#20296). An `augment`ed
        // built-in type keeps its user method (the table step asks this veto
        // only once a row matched).
        if self.native_lever_a_user_override_sym(target, method_sym) {
            return None;
        }
        self.any_list_method_of_builtin_value(target, method_sym, args)
    }

    /// Settle a resumable warning a pure native method returned, at its raise
    /// site (see [`Self::try_native_method`]). Every native result passes
    /// through here, so the common case -- no warning -- is one inlined test.
    #[inline(always)]
    pub(crate) fn settle_native_warning(
        &mut self,
        result: Result<Value, RuntimeError>,
    ) -> Result<Value, RuntimeError> {
        match &result {
            Err(e) if e.is_warn() && e.return_value.is_some() => {
                self.raise_native_warning(e.message.to_string(), e.return_value.clone())
            }
            _ => result,
        }
    }

    #[cold]
    fn raise_native_warning(
        &mut self,
        message: String,
        resume: Option<Value>,
    ) -> Result<Value, RuntimeError> {
        // The pure row that built the message knows only the type; the call
        // site knows the variable (#20654).
        const UNNAMED: &str = "Use of uninitialized value of type ";
        let message = match message.strip_prefix(UNNAMED) {
            // The numeric rows answer for the numeric types alone, which stay
            // unnamed (see `numeric_uninit_message`).
            Some(rest) if rest.contains(" in string context") => match self.noted_operand_name() {
                Some(name) => format!("Use of uninitialized value {name} of type {rest}"),
                None => message,
            },
            _ => message,
        };
        self.raise_resumable_warning(&message, resume.unwrap_or(Value::NIL))
    }

    fn try_native_method_raw(
        &mut self,
        target: &Value,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // `as_str`, not `resolve`: see `native_method_0arg`. An owned copy of
        // an already-`&'static str` per native method call.
        let method_name: &str = method_sym.as_str();
        // Eager list operations cannot run on a lazy/infinite source: throw
        // X::Cannot::Lazy instead of hanging while the native impl materializes
        // it (matches raku).
        if let Some(sorted) = crate::builtins::method_table::sorted_range(method_name, target, args)
        {
            return Some(Ok(sorted));
        }
        if let Some(err) = crate::builtins::method_table::lazy_refusal_error(method_name, target) {
            return Some(Err(err));
        }
        // A declaration of the program takes the call from the built-in row:
        // a user method or accessor (`.WHICH`/`.WHY` included: they are
        // ordinary, overridable methods), a role mixed in, an `augment` or
        // `.wrap` of a built-in type. The one shadow query (ADR-11276 §2.3).
        match self.user_shadows_builtin(target, method_sym, args) {
            Ok(true) => return None,
            Ok(false) => {}
            Err(e) => return Some(Err(e)),
        }
        if let Some(answer) = crate::builtins::method_table::exception::inherited_answer(
            self,
            target,
            method_name,
            args,
        ) {
            return Some(answer);
        }
        // The receiver guard the interpreter's entry runs too: an
        // interpreter-side handler, a computed exception message, a `Cool`
        // name the receiver lacks.
        if self.native_receiver_guard(target, method_name) {
            return None;
        }
        // A named argument the method does not accept must not be counted as a
        // positional: the cascade below picks its arm by `args.len()` and then
        // indexes `args[0]`/`args[1]`, so an undeclared `Pair` would be numified
        // or consumed as data (`"abc".chop(:zzz)` -> a 0 character count). Every
        // native that genuinely reads an adverb is either lifted out as an
        // interceptor above (`contains` / `starts-with` / `ends-with` /
        // `substr-eq`) or declared on the method's rows; a name no row binds is
        // dropped (`method_table::implicit_named`).
        let stripped = crate::builtins::strip_undeclared_nameds_sym(method_sym, args);
        let args: &[Value] = stripped.as_deref().unwrap_or(args);
        if args.len() == 1 {
            crate::builtins::native_method_1arg_without_table(target, method_sym, &args[0]).or_else(
                || {
                    crate::builtins::method_table::answer_shapeless(
                        Some(self),
                        target,
                        method_sym,
                        &args[..1],
                    )
                },
            )
        } else if args.is_empty() {
            // The cascade without the method table: `try_native_method` asked
            // the table for this very receiver and method before calling here,
            // and a row it would answer from but the lever-A gate above refused
            // must not answer here either.
            crate::builtins::methods_0arg::native_method_0arg_cascade(target, method_sym).or_else(
                || {
                    crate::builtins::method_table::answer_shapeless(
                        Some(self),
                        target,
                        method_sym,
                        &[],
                    )
                },
            )
        } else {
            None
        }
    }

    pub(super) fn try_native_function(
        &mut self,
        name_sym: crate::symbol::Symbol,
        args: &mut Vec<Value>,
        literal_native_args: u32,
    ) -> Option<Result<Value, RuntimeError>> {
        if let Err(e) = self.settle_item_list_args(args) {
            return Some(Err(e));
        }
        // A plain gather argument is read the way Rakudo's routine reads it:
        // streamed, consumed or cached (ADR-11678 §8). The read is written
        // back, so a caller that falls through to another dispatch path after
        // a `None` passes on the stolen or pulled argument rather than the
        // consumed Seq.
        if Self::has_builtin_seq_read(args) {
            if let Some(result) = self.unread_routine_as_method(name_sym.as_str(), args) {
                return Some(result);
            }
            match self.builtin_gather_args(name_sym.as_str(), args) {
                Ok(read) => *args = read.into_owned(),
                Err(e) => return Some(Err(e)),
            }
        }
        if args
            .iter()
            .any(|arg| arg.is_seq_value() || arg.is_iterable_instance())
            && let Some(result) = self.routine_over_unread(name_sym, args).transpose()
        {
            return Some(result);
        }
        if let Some(leaves) = Self::shaped_routine_args(name_sym.as_str(), args) {
            *args = leaves;
        }
        Self::read_cool_routine_args(name_sym.as_str(), args);
        match self.bind_core_arguments(name_sym.as_str(), args) {
            Ok(Some(bound)) => *args = bound,
            Ok(None) => {}
            Err(e) => return Some(Err(e)),
        }
        match self.list_subclass_args(name_sym.as_str(), args) {
            Ok(Some(lists)) => *args = lists,
            Ok(None) => {}
            Err(e) => return Some(Err(e)),
        }
        match self.function_counts(name_sym, args) {
            Ok(Some(read)) => *args = read,
            Ok(None) => {}
            Err(e) => return Some(Err(e)),
        }
        if let Some(result) = self.core_routine_as_method(name_sym.as_str(), args) {
            return Some(result);
        }
        let args: &[Value] = args;
        if let Some(refused) = Self::core_named_refusal(name_sym.as_str(), args) {
            return Some(Err(refused));
        }
        // Atomic var/element RMW markers (`__mutsu_atomic_*` / `__mutsu_cas_*`) for the
        // `⚛`-operators. Dispatch them here directly so they don't fall through to the
        // generic `call_function` name-match (§D state ownership). Checked before the
        // Instance-arg bail below because a cas/store value may legitimately be an
        // Instance (e.g. `cas($x, $old, $obj)`).
        {
            let name: &str = name_sym.as_str();
            if (name.starts_with("__mutsu_atomic_") || name.starts_with("__mutsu_cas_"))
                && let Some(result) = self.try_native_atomic_function(name, args)
            {
                return Some(result);
            }
            // The FETCH/STORE of a native positional reference (`IntPosRef`,
            // #11209): its first argument is the reference itself.
            if crate::runtime::native_pos_ref::is_native_pos_ref_routine(name) {
                return self.try_native_pos_ref_routine(name, args);
            }
            // The same for a native attribute reference to a CStruct field
            // (`NumAttrRef`, #14744).
            if crate::runtime::native_attr_ref::is_native_attr_ref_routine(name) {
                return self.try_native_attr_ref_routine(name, args);
            }
            // The same for a QuantHash's weight (`Proxy`, #23213).
            if let Some(result) = self.try_quanthash_elem_ref_routine(name, args) {
                return Some(result);
            }
            // The same for a native lexical reference (`IntLexRef`, #11498).
            if let Some(result) = self.try_native_lex_ref_routine(name, args) {
                return Some(result);
            }
        }
        // `zip` over an unbounded column streams its rows instead of letting
        // the pure native `zip` materialize the column (#9159).
        if name_sym == crate::sym!("zip") {
            match self.builtin_zip_unbounded(args) {
                Ok(Some(result)) => return Some(Ok(result)),
                Ok(None) => {}
                Err(e) => return Some(Err(e)),
            }
        }
        // #9012: `floor`/`ceiling` as free functions return `Int` for a boxed
        // `Num` and `num` for a genuinely native argument. mutsu has no
        // `Value`-level tag for the two (both are `ValueView::Num(f64)`), so the
        // call site's `literal_native_args` tells them apart.
        if let Some(result) =
            crate::vm::try_native_floor_ceiling(name_sym, args, literal_native_args)
        {
            return Some(result);
        }
        // The sub forms of `Cool`'s string methods are the method on their
        // subject argument in raku (`substr($s, 0, 2)` is `$s.substr(0, 2)`),
        // so an undefined subject gets the method form's answer (#9772).
        if let Some(result) = self.type_object_string_sub_gate(name_sym.as_str(), args) {
            return Some(result);
        }
        // `floor(Int)`, `sin(Str)`: an undefined number is refused or warned
        // about, never read as `0` (#23106).
        if let Some(result) = self.undefined_numeric_sub_gate(name_sym.as_str(), args) {
            return Some(result);
        }
        // ADR-0058: `crate::builtins::native_function` is pure Rust that reads
        // its arguments' elements directly, so a still-deferred `.map` Seq has
        // to be pulled first (otherwise `join`/`say`/... read its empty seed).
        // No-op for every other value and every other `SeqSource`.
        //
        // Exception: rakudo's `list` LISTOP on a single `Seq` is a pure no-op —
        // `(list $s) =:= $s`, and `builtin_list` hands the very same value back
        // without ever reading an element. Reifying it here buys nothing and
        // costs correctness: `reify` is the one thing that marks a body
        // `retained`, and a retained body is exempt from every later CONSUMING
        // touch. So a single `list s` permanently disarmed the Seq's one-shot
        // gate — `my \s = (list 1..5).grep(* > 0); list s; s>>.abs; s>>.abs`
        // stopped throwing `X::Seq::Consumed`, which raku does throw (roast
        // S03-operators/context-forcers.t, "list listop doesn't cache"). With
        // more than one argument `list` genuinely flattens and does need the
        // elements, so the exemption is exactly the one-Seq-argument shape.
        let list_is_noop =
            args.len() == 1 && args[0].is_seq_value() && name_sym.with_str(|s| s == "list");
        if !list_is_noop
            && !name_sym.with_str(Self::forwards_to_next_candidate)
            && let Err(e) = self.reify_map_grep_seq_args(args)
        {
            return Some(Err(e));
        }
        if let Some(result) = self.try_native_attribute_trait(name_sym.as_str(), args) {
            return Some(result);
        }
        if let Some(result) = self.undefined_sum_sub(name_sym, args) {
            return Some(result);
        }
        // `sum(\SELF)` is `SELF.sum`, and `Any.sum` folds over the invocant's
        // `iterator`: a lone `Iterable` instance argument is the list it
        // iterates (`sum Series.new(...)`, #21443). With several arguments
        // (`sum C.new, 1`) each is one addend, read through `Numeric`.
        if name_sym.with_str(|name| name == "sum")
            && args
                .iter()
                .any(|arg| matches!(arg.view(), ValueView::Instance { .. }))
            && let Some(result) = self.sum_with_instance_args(name_sym, args)
        {
            return Some(result);
        }
        if args
            .iter()
            .any(|arg| matches!(arg.view(), ValueView::Instance { .. }))
        {
            // Junction constructors wrap their arguments verbatim regardless of
            // type, so an Instance argument is safe to handle natively; every
            // other native function bails out on Instance args (they may need
            // method dispatch) and falls through to the interpreter.
            let name: &str = name_sym.as_str();
            // `unpack(Blob, Str)` takes a Blob (Instance) argument and is
            // handled natively; everything else bails out on Instance args.
            if !matches!(name, "any" | "all" | "one" | "none" | "unpack") {
                return None;
            }
        }
        // Map(...) is the callable form of the immutable map constructor.
        // Keep it on the VM-native path beside Map.new(...) so lazy map
        // results are materialized once and callers need not spell the
        // constructor differently.
        if name_sym.with_str(|name| name == "Map")
            && !self.types.user_declared_classes.contains(name_sym.as_str())
        {
            return Some(self.builtin_map_coerce(args));
        }
        // `flat` reads an array with an unread tail as the lazy list of its
        // elements.
        let listed;
        let args = if name_sym == crate::sym!("flat") && args.iter().any(has_lazy_tail) {
            listed = vm_array_lazy_tail::lazy_arrays_as_lists("flat", args.to_vec());
            listed.as_slice()
        } else {
            args
        };
        // `flat $list` around a gather or an endless list among the elements.
        if name_sym == crate::sym!("flat")
            && let [arg] = args
            && matches!(
                arg.view(),
                ValueView::Array(_, crate::value::ArrayKind::ItemList)
            )
            && let Some(flat) = self.flat_args_around_streams(args).transpose()
        {
            return Some(flat);
        }
        // For functions that need to iterate their arguments (e.g. flat),
        // force any LazyList arguments first so the pure builtin can process them.
        if args
            .iter()
            .any(|a| matches!(a.view(), ValueView::LazyList(_)))
        {
            let name = name_sym.resolve();
            if name == "reverse"
                && args.len() == 1
                && let ValueView::LazyList(ll) = args[0].view()
                && !ll.is_genuinely_lazy()
            {
                return Some(self.force_lazy_list_vm(&ll).map(|mut items| {
                    items.reverse();
                    Value::seq(items)
                }));
            }
            // `sum`/`min`/`max`/`minmax` read every element of a finite lazy
            // argument: a `.map`/`.grep` pipe over a gather holds its elements
            // in a coroutine, which the pure routine sees as empty (`sum(
            // gather {...}.map({...}))` was 0, `max` was `-Inf`). An unending
            // one stays lazy and gets the routine's own X::Cannot::Lazy.
            if matches!(name.as_str(), "sum" | "min" | "max" | "minmax") {
                let mut forced_args = Vec::with_capacity(args.len());
                for arg in args {
                    if let ValueView::LazyList(ll) = arg.view()
                        && !ll.is_genuinely_lazy()
                    {
                        match self.force_lazy_list_vm(&ll) {
                            Ok(items) => forced_args.push(Value::seq(items)),
                            Err(e) => return Some(Err(e)),
                        }
                    } else {
                        forced_args.push(arg.clone());
                    }
                }
                return crate::builtins::native_function(name_sym, &forced_args);
            }
            if matches!(name.as_str(), "any" | "all" | "one" | "none") {
                // Junction constructors need concrete eigenstates. In
                // particular, a finite gather/map/grep pipeline must be
                // reified while the RHS is still being evaluated: otherwise
                // an assignment such as `$j = any (gather $j».take).grep(...)`
                // stores the pipeline itself as an eigenstate, and forcing it
                // later observes the newly assigned (self-referential)
                // junction and recurses forever. Leave genuinely infinite
                // lazy sources untouched rather than attempting to exhaust
                // them here.
                let mut forced_args = Vec::with_capacity(args.len());
                for arg in args {
                    if let ValueView::LazyList(ll) = arg.view()
                        && ll.is_from_gather()
                        && !ll.is_lazy_infinite()
                    {
                        match self.force_lazy_list_vm(&ll) {
                            Ok(items) => forced_args.push(Value::seq(items)),
                            Err(e) => return Some(Err(e)),
                        }
                    } else {
                        forced_args.push(arg.clone());
                    }
                }
                return crate::builtins::native_function(name_sym, &forced_args);
            }
            if matches!(name.as_str(), "flat" | "eager") {
                // For `flat`, a single lazy argument stays lazy (`flat 42 xx *`
                // / `flat 10,11 ... *` propagate `.is-lazy`). The one exception
                // is a `gather` coroutine: `flat` must descend into its nested
                // lazy elements (`take internals($child)` in a binary-tree
                // walk), which a raw return would leave un-descended
                // (`('A', Seq(...), ...)`).
                // A plain gather streamed as a pipe over its Seq (`flat(gather
                // {...})`, the §8.2 Stream class) is flattened as it is pulled
                // instead, so
                // an infinite one works; the result is a Seq, as in Rakudo.
                if name.as_str() == "flat"
                    && let [arg] = args
                    && let ValueView::LazyList(ll) = arg.view()
                    && let Some(seq) = ll.seq_stream_source()
                {
                    return Some(Ok(Self::lazy_flat_gather(seq)));
                }
                if name.as_str() == "flat"
                    && args.len() > 1
                    && let Some(flat) = self.flat_around_streams(args).transpose()
                {
                    return Some(flat);
                }
                let is_finite_gather = |v: &Value| {
                    matches!(v.view(), ValueView::LazyList(ll)
                        if ll.coroutine.is_some() && ll.cache.lock().unwrap().is_none())
                };
                if name.as_str() == "flat"
                    && args.len() == 1
                    && let ValueView::LazyList(ll) = args[0].view()
                    && !is_finite_gather(&args[0])
                {
                    // A genuinely-lazy list may hold nested arrays
                    // (`flat [2,3,4], 10, 11 ... *`), so wrap it in a lazy
                    // flattening pipe that pulls source elements on demand and
                    // spills each through `flat_val` — flattened AND still lazy.
                    let genuinely_lazy = ll.is_genuinely_lazy();
                    let owned = crate::value::lazy_iterator_use::own_lazy_seq(args[0].clone());
                    return Some(owned.map(|owned| {
                        if genuinely_lazy {
                            Value::lazy_list(crate::gc::Gc::new(
                                crate::value::LazyList::new_index_pipe(
                                    owned,
                                    crate::value::IndexTransform::Flat,
                                ),
                            ))
                        } else {
                            owned
                        }
                    }));
                }
                // `flat 1, [\*] @infinite`: a genuinely-lazy list among several
                // arguments stays lazy. The plain arguments around it are flattened
                // now; each lazy one is wrapped in a flattening pipe, and the
                // parts are read one after another.
                if name.as_str() == "flat"
                    && args.len() > 1
                    && args.iter().any(|a| {
                        matches!(a.view(), ValueView::LazyList(ll)
                            if ll.is_genuinely_lazy() && !is_finite_gather(a))
                    })
                {
                    let mut owned = args.to_vec();
                    if let Err(error) =
                        crate::value::lazy_iterator_use::own_lazy_operands(&mut owned)
                    {
                        return Some(Err(error));
                    }
                    let args = &owned[..];
                    let mut parts: Vec<Value> = Vec::new();
                    let mut plain: Vec<Value> = Vec::new();
                    let flush = |plain: &mut Vec<Value>, parts: &mut Vec<Value>| {
                        if !plain.is_empty() {
                            parts.push(Value::array(std::mem::take(plain)));
                        }
                    };
                    for arg in args {
                        match arg.view() {
                            ValueView::LazyList(ll)
                                if ll.is_genuinely_lazy() && !is_finite_gather(arg) =>
                            {
                                flush(&mut plain, &mut parts);
                                parts.push(Value::lazy_list(crate::gc::Gc::new(
                                    crate::value::LazyList::new_index_pipe(
                                        arg.clone(),
                                        crate::value::IndexTransform::Flat,
                                    ),
                                )));
                            }
                            _ => crate::builtins::flat_val(arg, &mut plain, true),
                        }
                    }
                    flush(&mut plain, &mut parts);
                    return Some(Ok(Self::lazy_concat_pipe(parts)));
                }
                let mut forced_args = Vec::with_capacity(args.len());
                for arg in args {
                    if let ValueView::LazyList(ll) = arg.view() {
                        match self.force_lazy_list_vm(&ll) {
                            Ok(items) => {
                                forced_args.push(Value::seq(items));
                            }
                            Err(e) => return Some(Err(e)),
                        }
                    } else {
                        forced_args.push(arg.clone());
                    }
                }
                return crate::builtins::native_function(name_sym, &forced_args);
            }
        }
        crate::builtins::native_function(name_sym, args)
    }
}

/// Whether the receiver has a built-in Iterator protocol row at this
/// arity. Both method opcodes use this to enter the common native dispatch
/// before their slower general paths.
// Cost: O(o + a), o = Iterator owners (at most two), a = arguments.
pub(super) fn native_iterator_row_available(
    target: &Value,
    method: crate::symbol::Symbol,
    args: &[Value],
) -> bool {
    if !matches!(
        target.receiver_shape(),
        Some(
            crate::value::DispatchShape::Iterator | crate::value::DispatchShape::PredictiveIterator
        )
    ) {
        return false;
    }
    let Some(owners) = crate::builtins::method_table::opaque_owners_of(target) else {
        return false;
    };
    let arity = args
        .iter()
        .filter(|arg| !arg.is_string_pair_value())
        .count();
    owners.iter().any(|owner| {
        crate::builtins::method_table::owner_row(
            crate::symbol::Symbol::intern(owner),
            method,
            arity,
        )
        .is_some()
    })
}
