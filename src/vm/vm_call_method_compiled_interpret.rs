use super::*;
use crate::vm::vm_method_call_attrs::CallAttrs;

impl Interpreter {
    pub(crate) fn try_compiled_method_or_interpret(
        &mut self,
        target: Value,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.try_compiled_method_or_interpret_sym(
            target,
            crate::symbol::Symbol::intern(method),
            args,
        )
    }

    /// Symbol-keyed entry: callers that already hold the method name as an
    /// interned `Symbol` (the CallMethod opcode via `CompiledCode::const_sym`)
    /// use this to keep the per-call `Symbol::intern` off the dispatch path.
    pub(crate) fn try_compiled_method_or_interpret_sym(
        &mut self,
        target: Value,
        method_sym: crate::symbol::Symbol,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // A native array's `sort`/`reverse`/... answer is a native array.
        if !crate::builtins::method_table::native_array_result::retypes(method_sym.as_str()) {
            return self.try_compiled_method_or_interpret_sym_inner(target, method_sym, args);
        }
        let receiver = target.clone();
        let answer = self.try_compiled_method_or_interpret_sym_inner(target, method_sym, args)?;
        Ok(crate::builtins::method_table::native_array_result::retype(
            &receiver,
            method_sym.as_str(),
            answer,
        ))
    }

    fn try_compiled_method_or_interpret_sym_inner(
        &mut self,
        target: Value,
        method_sym: crate::symbol::Symbol,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // See `call_method_with_values`: a user `^find_method` answers first.
        if let Some(result) =
            self.try_user_find_method_dispatch(&target, method_sym.as_str(), &args)
        {
            return result;
        }
        self.try_compiled_method_or_interpret_inner(target, method_sym, args)
    }

    fn try_compiled_method_or_interpret_inner(
        &mut self,
        target: Value,
        method_sym: crate::symbol::Symbol,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let target = self.new_on_builtin_instance_target(target, method_sym);
        let method: &str = method_sym.as_str();
        let target = self.resource_split_target(target, method)?;
        if let Some(result) = self.dispatch_internal_failure_method(&target, method_sym, &args)? {
            return Ok(result);
        }
        // A deferred Seq (`Seq.new($iterator)`, `IO::Handle.lines`) whose
        // source has not been pulled yet (ADR-0034 §2.3). Several native
        // interceptors below (`.Seq`/`.Map` coercions, ...)
        // read the target's items directly and would yield nothing — reify
        // or consume it here first, same as every other dispatch entry.
        let target = self.reify_or_consume_seq_target(target, method)?;
        // Decode the receiver's type-object symbol once. The type-object guards
        // below (construction, built-in class methods) are all gated on a
        // `Package` receiver, and eight of them on `.new` as well. Asking
        // `target.view()` per guard re-decoded the same NaN-box tag up to ten
        // times per call, and re-compared the method name to "new" at each of
        // those eight, for receivers none of them can claim (issue #8888).
        // `ValueView::Package` is produced by `Kind::Package` alone, so this one
        // decode answers every one of those guards.
        let package_sym = match target.view() {
            ValueView::Package(sym) => Some(sym),
            _ => None,
        };
        let new_on_package = if method == "new" { package_sym } else { None };
        if package_sym.is_none()
            && let Some(result) = self.try_mixin_type_object_default_new(&target, method_sym, &args)
        {
            return result;
        }
        if package_sym.is_none()
            && let Some(result) = self.try_proxy_subclass_var_method(&target, method_sym, &args)
        {
            self.dispatch.method_dispatch_pure = false;
            return result;
        }
        if package_sym.is_none()
            && let Some(result) = self.try_attribute_meta_row(&target, method_sym, &args)
        {
            self.dispatch.method_dispatch_pure = true;
            return result;
        }
        // `Mu.clone` on a user-class instance (`vm_clone_lane`).
        if package_sym.is_none()
            && let Some(result) = self.try_clone_instance_lane(&target, method_sym, &args)
        {
            // A typed twiddle's `where` constraint is user code: impure, as
            // the cascade leaves it.
            self.dispatch.method_dispatch_pure = false;
            return result;
        }
        if let Some(name) = package_sym {
            let role_name = name.as_str();
            // A parametric role whose type parameters all have defaults puns
            // to that default parameterization, as the `CallMethodMut` entry
            // does (`vm_role_default_pun.rs`); `new` and `CALL-ME` keep their
            // own construction / coercion paths.
            if !matches!(method, "new" | "CALL-ME")
                && let Some(punned) = self.role_default_pun_redirect(&target, name, method_sym)?
            {
                // The pun class's `proto method` body runs first: a proto
                // check on the role itself finds none, a role being no class.
                if let Some(result) = self.try_proto_method_body(&punned, method, &args) {
                    return result;
                }
                return self.try_compiled_method_or_interpret_inner(punned, method_sym, args);
            }
            if !self.types.registry().classes.contains_key(role_name)
                && self.types.is_role(role_name)
                // CALL-ME already has the role callable/coercion dispatch path.
                && !matches!(method, "new" | "CALL-ME")
                && !crate::runtime::role_type_object_keeps_mu_method(method)
                && self.types.role_or_parent_has_method(&self.types.role_group_name(role_name), method)
            {
                self.ensure_role_punned_to_class(role_name)?;
                let result = self.try_compiled_method_or_interpret_inner(target, method_sym, args);
                self.withdraw_role_pun(role_name);
                return result;
            }
        }
        if let Some(class_name) = new_on_package
            && crate::runtime::types::strip_type_smiley(class_name.as_str())
                .1
                .is_some()
        {
            return Err(RuntimeError::constrained_type_instantiation(
                class_name.as_str(),
            ));
        }
        if let Some(class_name) = new_on_package
            && let Some(err) = self.types.uninstantiable_error(class_name.as_str())
        {
            return Err(err);
        }
        // Native default construction: `Foo.new(...)` for a simple user-defined
        // class is pure data assembly (named args + attribute defaults), so the
        // Interpreter builds the instance directly instead of routing through the
        // interpreter's generic constructor dispatch (lever A: shrink method-call
        // interpreter fallback).
        if let Some(class_name) = new_on_package
            && let Some(result) = loan_env!(self, try_native_default_construct(class_name, &args))
        {
            // An exception type with a user-defined `message` method needs that
            // method run once at construction and cached into the `message`
            // attribute, exactly as the interpreter's `dispatch_new` caller does
            // (`materialize_exception_message_in_result`). For built-in exceptions
            // and non-exceptions this is a no-op (no user `message` method).
            let cn = class_name.as_str();
            let result = self.materialize_exception_message_in_result(result);
            // Native construction of an attribute-only class is pure data assembly
            // (named args + defaults; writes nothing to the caller env, Slice 6.3).
            // BUT if the class has a `submethod BUILD`/`TWEAK`, the native path runs
            // that phase, whose body can mutate a captured-outer caller lexical
            // (`my $n; submethod TWEAK { $n++ }`) — so that construction is NOT
            // env-pure: leave the dispatch impure so the call site reconciles the
            // caller's slot (Slice F, `reconcile_locals_from_env_at_site`). A
            // user `message` method materialized above can likewise run user code,
            // so treat that as impure too.
            let runs_message =
                (cn == "Exception" || cn.starts_with("X::") || cn.starts_with("CX::"))
                    && self.has_user_method(cn, "message");
            self.dispatch.method_dispatch_pure =
                !self.mro_has_build_or_tweak(class_name) && !runs_message;
            return result;
        }
        // Native built-in construction: `Buf`/`Blob` (byte overlay), `utf8`/
        // `utf16` (code units), `Uni` (codepoints), `Version`/`Duration`/
        // `StrDistance`/`Stash`/empty-instance handles — pure data builds the Interpreter
        // performs directly instead of routing through `dispatch_new`.
        if let Some(class_name) = new_on_package
            // An augmented `multi method new` (MONKEY-TYPING on a builtin class,
            // e.g. DateTime) must reach dispatch_new's candidate merge — skip
            // the pure-native fork when user candidates exist.
            && !self.has_user_method(class_name.as_str(), "new")
            && let Some(result) =
                self.try_native_builtin_construct(class_name, &args)
        {
            self.dispatch.method_dispatch_pure = true;
            return result;
        }
        // Native QuantHash construction: `Set`/`SetHash`/`Bag`/`BagHash`/`Mix`/
        // `MixHash`.new(...) — pure element counting + optional parameterized
        // type-check / container-metadata tag, no env / registry / user code.
        // Built directly via the single `try_native_quanthash_construct` impl the
        // interpreter's `dispatch_new` also delegates to.
        if let Some(class_name) = new_on_package
            && !self
                .types
                .user_declared_classes
                .contains(class_name.as_str())
            && let Some(result) = self.try_native_quanthash_construct_for_package(class_name, &args)
        {
            self.dispatch.method_dispatch_pure = true;
            return result;
        }
        // Native aggregate construction: `Array`/`List`/`Positional`/`array`/
        // `Hash`/`Map`.new(...) — shaped-dim parsing + parameterized type check +
        // container-metadata tag, no env / registry / user code. Built directly via
        // the single `try_native_array_construct` / `try_native_hash_construct`
        // impls the interpreter's `dispatch_new` also delegates to.
        if let Some(class_name) = new_on_package
            && !self
                .types
                .user_declared_classes
                .contains(class_name.as_str())
            && let Some(result) = self.try_native_aggregate_construct_for_package(class_name, &args)
        {
            self.dispatch.method_dispatch_pure = true;
            return result;
        }
        // Native IO::Path family construction: `IO::Path`/`IO::Path::Unix`/`::Win32`/
        // `::Cygwin`/`::QNX`.new(...) — pure path-string assembly (positional path
        // or basename/dirname/volume/CWD/SPEC pairs), no FS / cwd / env / user code
        // (registry reads + a one-time SPEC-subclass registration, which the VM
        // owns). Built via the single `build_io_path_instance` impl the
        // interpreter's `dispatch_new` arm also delegates to.
        if let Some(class_name) = new_on_package
            && let Some(result) = self.try_native_io_path_construct(class_name, &args)
        {
            self.dispatch.method_dispatch_pure = true;
            return result;
        }
        // Native Failure construction: `Failure.new($exception?)` — pure data
        // assembly reading only VM-owned state (`$!` from env, the exception's MRO
        // from the registry), no FS / process / user code. Built via the single
        // `build_native_failure_value` impl the interpreter's
        // `dispatch_new_and_constructors` arm also delegates to.
        // A class derived from `Failure` inherits this constructor unless it
        // declares its own `new` (#20062).
        if let Some(class_name) = new_on_package
            && self.failure_new_applies(class_name)
        {
            self.dispatch.method_dispatch_pure = true;
            return self.build_native_failure_of(class_name, &args);
        }
        // Native Seq construction: `Seq.new($iterator?)` — registers the
        // iterator into the VM-owned predictive/deferred carrier tables (no
        // eager pull, no FS / process / user code). Built via the single
        // `try_native_seq_construct` impl the interpreter's `dispatch_new` arm
        // also delegates to. (A user subclass `class S is Seq` resolves to its
        // own class name and is left to the interpreter.)
        if let Some(class_name) = new_on_package
            && class_name == crate::sym!("Seq")
        {
            self.dispatch.method_dispatch_pure = true;
            return Ok(self.try_native_seq_construct(&args));
        }
        // Native IO::Socket::INET construction: `IO::Socket::INET.new(...)` —
        // the real bind/connect writes only VM-owned `io_handles` state (same
        // shape as the native `IO::Path.open`). Built via the single
        // `dispatch_socket_inet_new` impl the interpreter's `dispatch_new` arm
        // also delegates to. (A user subclass resolves to its own class name and
        // is left to the interpreter.)
        if let Some(class_name) = new_on_package
            && class_name == crate::sym!("IO::Socket::INET")
        {
            self.dispatch.method_dispatch_pure = true;
            return self.dispatch_socket_inet_new(&args);
        }
        // Native `bless`: route straight to the interpreter's single
        // `dispatch_bless` impl (attribute assembly + BUILD/TWEAK phases),
        // skipping the generic method-dispatch scan (lever A). Gated inside
        // `try_native_bless`: registered class, no user `bless` override.
        // Construction runs user code only through BUILD/TWEAK (and non-literal
        // attribute defaults, same as the native `.new` fork above), so the
        // dispatch is env-pure exactly when the plan has neither phase.
        if method == "bless"
            && let Some(result) = loan_env!(self, try_native_bless(&target, &args))
        {
            let class_sym = match target.view() {
                ValueView::Package(name) => name,
                ValueView::Instance { class_name, .. } => class_name,
                _ => unreachable!("try_native_bless only fires on Package/Instance"),
            };
            let plan = self.native_ctor_plan(class_sym);
            self.dispatch.method_dispatch_pure = !(plan.has_build || plan.has_tweak);
            return result;
        }
        // Native built-in *class* method (a pure type-object method other than
        // `.new`, e.g. `Instant.from-posix`) — built directly instead of routing
        // through the interpreter's class-method dispatch.
        if let Some(class_name) = package_sym
            && let Some(result) = crate::runtime::Interpreter::try_native_builtin_class_method(
                class_name, method, &args,
            )
        {
            self.dispatch.method_dispatch_pure = true;
            return result;
        }
        // `IO::Notification.watch-path` (#9586): starts a watcher thread and
        // returns its live Supply; reads only the VM-owned cwd.
        if let Some(class_name) = package_sym
            && let Some(result) = self.try_io_notification_class_method(class_name, method, &args)
        {
            self.dispatch.method_dispatch_pure = true;
            return result;
        }
        // A `role R is Hash` pun is a Mixin around its storage-carrying
        // instance; the Associative delegation unwraps it itself.
        if matches!(target.view(), ValueView::Mixin(..))
            && let Some(result) = self.try_hash_storage_delegate(&target, method_sym, &args)
        {
            self.dispatch.method_dispatch_pure = true;
            return result;
        }
        if let ValueView::Instance { class_name, .. } = target.view() {
            let class = class_name.as_str();
            if let Some(result) =
                self.try_compiled_instance_special(&target, class, method_sym, &args)
            {
                return result;
            }
            // A user-defined subclass of a builtin type may override an inherited
            // native method (e.g. `class IO::Blob is IO::Handle { method get {…} }`).
            // The user override must win, so do not take the native fork when the
            // class (via its MRO) provides its own method of this name.
            if self.is_native_method(class, method) && !self.has_user_method(class, method) {
                // An internal method call can enter here without passing through
                // CallMethod's native-row probe. Resolve a row for this built-in
                // instance before entering the by-name interpreter carrier.
                // A missing row or a declined argument shape continues to
                // the shared resolver tail.
                if let Some(native_result) =
                    self.try_internal_shape_row(&target, method_sym, &args, None)
                {
                    self.dispatch.method_dispatch_pure = true;
                    return native_result;
                }
                if let Some(native_result) =
                    self.try_internal_native_owner_method(&target, class, method_sym, &args)
                {
                    return native_result;
                }
            }
        }
        // CARRIER: MOP pseudo-methods (reflection; no bytecode form). See ledger §C.
        // Pseudo-methods must always go through the interpreter which handles
        // them specially — never intercept via the compiled fast path.
        // Only `.VAR` reaches here as a macro: the others compile to the
        // `MopMacro` op (ADR-22082), so a call that gets here is a method call
        // and a user class's own method takes the user-method dispatch below
        // (see the mut twin,
        // `try_compiled_method_mut_or_interpret_sym_inner`).
        let user_ordinary_pseudo = method != "VAR"
            && match target.view() {
                ValueView::Instance { class_name, .. } => {
                    self.has_user_method_sym(class_name.as_str(), method_sym)
                }
                _ => false,
            };
        if !user_ordinary_pseudo && matches!(method, "WHY" | "WHICH") {
            crate::vm::vm_stats::record_method_fallback(method);
            return loan_env!(self, call_method_with_values(target, method, args));
        }
        // Private method fast path: resolve private candidate and run compiled code
        // when caller context clearly allows direct dispatch.
        if method.starts_with('!') {
            let class_sym = match target.view() {
                ValueView::Instance { class_name, .. } => Some(class_name),
                ValueView::Package(name) => Some(name),
                _ => None,
            };
            if let Some(class_sym) = class_sym {
                let cn = class_sym.as_str();
                let resolved = loan_env!(
                    self,
                    resolve_private_method_for_vm_sym(class_sym, method_sym, &args)
                )?;
                if let Some((owner_class, method_def)) = resolved {
                    let caller_allowed =
                        self.can_fast_dispatch_private_method_vm(owner_class.as_str());
                    if caller_allowed && let Some(ref cc) = method_def.compiled_code {
                        let cc = cc.clone();
                        let target_id = match target.view() {
                            ValueView::Instance { id, .. } => Some(id),
                            _ => None,
                        };
                        let attrs_cell = match target.view() {
                            ValueView::Instance { attributes, .. } => Some(attributes.clone()),
                            _ => None,
                        };
                        // The real receiver, never its type object: a deferral candidate
                        // constrained `(A:D:)` / `(Str:D:)` must see a DEFINED invocant.
                        let invocant_for_dispatch = target.clone();
                        let pushed_dispatch = loan_env!(
                            self,
                            push_method_dispatch_frame_sym(
                                class_sym,
                                method_sym,
                                &args,
                                invocant_for_dispatch,
                                Some((owner_class, &method_def))
                            )
                        )?;
                        let invocant = Some(target);
                        let empty_fns = CompiledFns::default();
                        let fns_ref = method_def.compiled_fns.as_deref().unwrap_or(&empty_fns);
                        let method_result = self.call_compiled_method(
                            cn,
                            owner_class,
                            method_sym,
                            &method_def,
                            &cc,
                            attrs_cell
                                .as_ref()
                                .map_or(CallAttrs::Empty, CallAttrs::Cell),
                            args,
                            invocant,
                            fns_ref,
                            false,
                        );
                        if pushed_dispatch {
                            self.dispatch.pop_method_dispatch();
                        }
                        self.dispatch.pop_method_samewith_context();
                        let (result, reconciled) = method_result?;
                        if let Some(id) = target_id {
                            // Commit only a `:=`-adjusted snapshot: an unadjusted
                            // one equals the cell and the whole-map write would
                            // race with concurrent cell-CAS (lost updates).
                            if let (Some(m), Some(cell)) = (&reconciled, &attrs_cell) {
                                cell.commit_attrs(m.clone());
                            }
                            if result.is_proxy_value()
                                && !self.in_lvalue_assignment
                                && !Self::method_is_rw_capable(&method_def)
                                && matches!(result.view(), ValueView::Proxy { .. })
                            {
                                // Without a `:=` adjustment the returned map is
                                // absent — re-snapshot the live cell for the
                                // proxy fetcher.
                                let proxy_attrs = match (&reconciled, &attrs_cell) {
                                    (Some(m), _) => m.clone(),
                                    (None, Some(cell)) => cell.to_map(),
                                    (None, None) => AttrMap::new(),
                                };
                                return loan_env!(
                                    self,
                                    proxy_fetch(&result, None, cn, &proxy_attrs, id)
                                );
                            }
                        }
                        return Ok(result);
                    }
                }
            }
        }
        // A user-declared `method ^bar` remains on the type's own method
        // table. Preserve its established calling convention before trying
        // the receiver's HOW, which is where a custom metaclass's `bar`
        // method lives.
        if method.starts_with('^') && method.len() > 1 {
            let class_name = match target.view() {
                ValueView::Instance { class_name, .. } => Some(class_name),
                ValueView::Package(name) => Some(name),
                _ => None,
            };
            if let Some(class_sym) = class_name
                && self.has_user_method_of(class_sym, method_sym)
            {
                let mut user_args = Vec::with_capacity(args.len() + 1);
                user_args.push(target.clone());
                user_args.extend(args);
                return self.call_user_caret_method(class_sym, &target, method, user_args);
            }
        }
        // `Foo.^bar` is otherwise dispatched as `Foo.HOW.bar(Foo, ...)`.
        // Falling through to the ordinary compiled lookup binds `self` to
        // `Foo`, which breaks custom metaclasses such as Red's
        // `.^add-relationship` during class declaration.
        if let Some(meta_method) = method.strip_prefix('^')
            && !meta_method.is_empty()
            && meta_method != "name"
        {
            let (how, how_args) = self.prepare_compiled_caret_meta(&target, meta_method, args)?;
            if let Some(result) = loan_env!(
                self,
                try_builtin_how_meta_lane(&how, meta_method, &how_args)
            ) {
                return result;
            }
            return self.try_compiled_method_or_interpret(how, meta_method, how_args);
        }
        if method_sym == crate::sym!("^name")
            && args.is_empty()
            && self.can_answer_builtin_caret_name(&target)
        {
            return self.answer_builtin_caret_name(&target);
        }
        // Only attempt compiled path for Instance or Package targets. Reuse the
        // receiver's already-interned class Symbol and borrow its string
        // (`as_str`) instead of the old `resolve()` String allocation plus
        // re-intern round-trip.
        let class_sym_opt = match target.view() {
            ValueView::Instance { class_name, .. } => Some(class_name),
            ValueView::Package(name) => Some(name),
            _ => None,
        };
        let accessor_requires_dispatch = 'declared_methods: {
            let Some(class_sym) = class_sym_opt else {
                break 'declared_methods false;
            };
            // ADR-0019 E1b: this site is already TypeId-classifier-authoritative
            // by construction, with no code change needed. `class_sym` here is
            // the receiver's own Instance/Package Symbol, which is *always*
            // `Interpreter::dispatch_mro`'s first chain element for an
            // Instance/Package receiver (`dispatch_mro`'s Instance/Package arms
            // both start the chain at the class's own registry-MRO head) — the
            // E1a shadow sweep confirmed zero mismatches here across all of
            // `t/*.t` plus S02/S06/S12/S14 roast. Routing this hot fast-dispatch
            // path through `receiver_dispatch_class`/`dispatch_mro` anyway would
            // add a `Vec<TypeId>` allocation and a `class_mro` lookup for a
            // provably-identical answer — a pure perf regression for zero
            // behavior change — so the shadow probe (now redundant) is removed
            // and the direct `class_sym.as_str()` read is kept.
            self.refresh_method_caches_for_generation();
            let cn = class_sym.as_str();
            let cache_key = (class_sym, method_sym);
            if let Some(value) = self.winning_class_scoped_accessor(cn, method_sym, &args) {
                return value;
            }

            // ADR-0019 E10: no `!self.has_any_wrap_chains()` guard here anymore.
            // That used to disable this cache PROGRAM-WIDE the instant any method
            // anywhere was wrapped, even for completely unrelated methods. It is
            // safe to drop because `try_populate_fast_cache` (below) is only ever
            // reached after `check_method_wrap_chain` has already returned `None`
            // for this exact method, so a wrapped method is never cached here in
            // the first place; and wrapping/unwrapping now bumps
            // `Registry::method_generation` (`push_method_wrap`/`pop_method_wrap`/
            // `remove_method_wrap`), which `refresh_method_caches_for_generation`
            // (just above) already clears `fast_method_cache` on — evicting any
            // entry cached before a method it names got wrapped.
            if let Some(entry) = self.caches.fast_method_cache.get(&cache_key)
                && args.len() <= entry.positional_count
                && args.len() >= entry.required_positional_count
            {
                let needs_default_eval =
                    entry.has_defaults && args.len() < entry.positional_count && {
                        let mut pos = 0;
                        entry.method_def.param_defs.iter().any(|pd| {
                            if pd.is_invocant {
                                return false;
                            }
                            let result = pos >= args.len() && pd.default.is_some();
                            pos += 1;
                            result
                        })
                    };
                let has_attr_aliases = match target.view() {
                    ValueView::Instance { attributes, .. } => attributes
                        .as_map()
                        .keys()
                        .any(|k| k.starts_with(super::vm_method_dispatch::ATTR_ALIAS_META_PREFIX)),
                    _ => super::vm_method_call_attrs::CallAttrs::Empty
                        .type_object_aliases(self, entry.owner_class.as_str())
                        .is_some(),
                };
                // Slice 2d (method follow-up): a container variable passed into a
                // plain scalar `$` param must share the caller's container, which
                // only the slow `bind_function_args_values` path realizes. Skip
                // the cached fast path so it falls through to the full resolve
                // (which dispatches with `None` -> `call_compiled_method`).
                let shares_scalar_container =
                    self.method_shares_container_into_scalar_param(&entry.method_def, &args);
                let seq_into_array_param =
                    crate::vm::vm_call_eligibility::method_binds_seq_into_array_param(
                        &entry.method_def,
                        &args,
                    );
                if !needs_default_eval
                    && !has_attr_aliases
                    && !shares_scalar_container
                    && !seq_into_array_param
                {
                    let owner_class = entry.owner_class;
                    let method_def = entry.method_def.clone();
                    let cc = entry.compiled_code.clone();
                    let can_skip_merge = entry.can_skip_merge;
                    return self.dispatch_compiled_method(
                        class_sym,
                        owner_class,
                        method_sym,
                        &method_def,
                        &cc,
                        target,
                        args,
                        Some(can_skip_merge),
                        false,
                    );
                }
            }

            // ADR-0019 E5b step 4 cutover: this used to be an inlined duplicate
            // of `resolve_method_cached`'s exact three-tier cache (monomorphic
            // inline cache -> non-multi `HashMap` -> sound multi-resolution
            // cache -> fresh resolve), reached only from this higher-traffic
            // non-mut `CallMethod` opcode path (the Mut path already called
            // `resolve_method_cached` directly). E5b step 3 added the same
            // `shadow_check_resolver` probe here that `resolve_method_cached`
            // already carries at its own two resolve points, and swept it
            // clean (15,085 checks, 0.166% mismatches, all the single
            // already-documented divergence class) -- confirming the two
            // blocks are behaviorally identical, not just structurally
            // similar. Calling the shared function directly removes the
            // duplicate (and its now-redundant shadow probe) with zero
            // behavior change: both call sites share the same instance-level
            // caches (`last_method_resolve`/`method_resolve_cache`/
            // `multi_resolve_cache`), so this is a pure dedup, not a
            // caching-behavior change. See
            // `todo/deep/adr0019-e5-e7-entry-routing.md` §"E5b step 4".
            if let Some((owner_class, method_def)) =
                self.resolve_method_cached(cn, method, class_sym, method_sym, &args, &target)?
                // An augmented slurpy-only `multi` on a built-in ancestor
                // (`augment class Any { multi method map(|c) }`) ranks after the
                // built-in method for a user-class instance too: leave it to
                // the built-in dispatch below (#13509).
                && !(method_def.is_multi
                    && Self::candidate_is_slurpy_only(&method_def)
                    && self.user_candidates_all_outranked_by_builtin(cn, method))
            {
                self.take_dispatch_ambiguity(cn, method)?;
                // A public attribute accessor can win over the method that
                // resolution picked: a child class's accessor shadows a
                // parent's explicit method (the accessor is a method at the
                // child's MRO level), and a class accessor beats a
                // role-composed method at its own level — 6.c
                // S14-roles/attributes.t "Class prioritization". Both cases
                // require an accessor candidate, which is only possible when
                // the resolved method is role-composed or owned by an
                // ancestor, so gate the MRO walk on that cheap check. Defer to
                // the slow path, whose `run_instance_method` accessor block
                // resolves it.
                if (method_def.role_origin.is_some() || owner_class.as_str() != cn)
                    && !method_def.is_private
                    && matches!(target.view(), ValueView::Instance { .. })
                    && matches!(
                        self.resolve_user_method_or_accessor(cn, method),
                        Some(crate::runtime::UserMethodOrAccessor::Accessor)
                    )
                {
                    if args.is_empty()
                        && let Some(result) = self.try_plain_accessor_value(&target, method_sym)
                    {
                        return result;
                    }
                    break 'declared_methods true;
                }
                if let Some(result) = self.check_method_wrap_chain(
                    cn,
                    owner_class,
                    method,
                    crate::runtime::MethodDefRef::Shared(&method_def),
                    &target,
                    &args,
                ) {
                    return result;
                }
                // Resolve to a method def that has compiled bytecode. Normally
                // `compiled_code` is already populated at class registration. A
                // few sites add methods after that compile pass (e.g.
                // `.^add_method`, ledger §1) and leave `compiled_code = None`;
                // for those, compile on demand here so the method runs as
                // bytecode instead of tree-walking through the interpreter.
                let compiled_def: Option<(
                    crate::symbol::Symbol,
                    std::sync::Arc<crate::runtime::MethodDef>,
                )> = if method_def.compiled_code.is_some() {
                    Some((owner_class, method_def.clone()))
                } else if !method_def.body.is_empty()
                    && let Some((owner, def)) = self.populate_uncompiled_method(
                        cn,
                        owner_class.as_str(),
                        method,
                        &args,
                        &target,
                    )?
                {
                    // Refresh the resolve caches so future calls take the
                    // already-compiled fast path without re-resolving.
                    self.caches
                        .method_resolve_cache
                        .insert(cache_key, Some((owner, def.clone())));
                    if !def.is_multi {
                        self.caches.last_method_resolve =
                            Some((class_sym, method_sym, owner, def.clone()));
                    }
                    Some((owner, def))
                } else {
                    None
                };
                if let Some((owner_class, method_def)) = compiled_def {
                    let cc = method_def.compiled_code.clone().expect("compiled_code set");

                    // Try to populate fast_method_cache for future calls
                    if !method_def.is_multi {
                        self.try_populate_fast_cache(cache_key, cn, owner_class, &method_def, &cc);
                    }

                    let trusted = self.types.multi_method_winner_trust(&method_def);
                    return self.dispatch_compiled_method(
                        class_sym,
                        owner_class,
                        method_sym,
                        &method_def,
                        &cc,
                        target,
                        args,
                        None,
                        trusted,
                    );
                }
            }
            false
        };
        // Guard for the whole "lever A" native block below: a plain
        // Array/List/Hash/Str/... receiver has no Instance-branch user-method
        // check of its own, so an augmented native class must be checked here
        // once (see `native_lever_a_user_override`'s doc comment).
        let lever_a_blocked = accessor_requires_dispatch
            || self.native_lever_a_user_override_sym(&target, method_sym);
        if !lever_a_blocked
            && let Some(result) = self.exception_rows_by_owner(&target, method, &args)
        {
            return result;
        }
        if !lever_a_blocked
            && let Some(result) = self.try_internal_code_row(&target, method_sym, &args)
        {
            return result;
        }
        if !lever_a_blocked && let Some(result) = self.grammar_row(&target, method_sym, &args) {
            return self.settle_native_warning(result);
        }
        // Mu.Stringy forwards to Str, including a grammar's ordinary Str
        // override. The Match receiver can stay on the compiled method entry.
        if !lever_a_blocked
            && method_sym == crate::symbol::wk::stringy_method()
            && args.is_empty()
            && target.is_match_instance()
        {
            return self.try_compiled_method_or_interpret_sym(
                target,
                crate::symbol::wk::str_method(),
                args,
            );
        }
        if !lever_a_blocked
            && let Some(result) = self.try_internal_match_row(&target, method_sym, &args)
        {
            return result;
        }
        if !accessor_requires_dispatch
            && method_sym == crate::sym!("CALL-ME")
            && let Some(result) = self
                .try_call_regex_on_cursor(&target, &args)
                .or_else(|| self.try_call_method_object_value(&target, &args))
        {
            return result;
        }
        if let Some(result) = self.try_closed_shape_sort(&target, method, &args, lever_a_blocked) {
            return result;
        }
        if let Some(result) = self.try_lazy_pipe_stage(&target, method, &args, lever_a_blocked) {
            return result;
        }
        if !lever_a_blocked
            && target.receiver_shape() == Some(crate::value::DispatchShape::Buf)
            && !args.iter().any(Value::is_junction_value)
        {
            let mut detached = target.clone();
            let mut place = crate::builtins::method_table::ReceiverPlace::detached(&mut detached);
            if let Some(result) =
                crate::builtins::method_table::invoke_mut(self, &mut place, method_sym, &args)
            {
                return result;
            }
        }
        if !lever_a_blocked
            && !target.is_junction_value()
            && !args.iter().any(Value::is_junction_value)
            && let Some(result) = self.try_internal_shape_row(&target, method_sym, &args, None)
        {
            return result;
        }
        if !lever_a_blocked
            && let Some(result) = self.try_internal_grammar_token(&target, method_sym, &args)?
        {
            return Ok(result);
        }
        if !lever_a_blocked
            && let Some(result) = self.try_internal_iterator_row(&target, method_sym, &args)
        {
            return result;
        }
        if !lever_a_blocked
            && let Some(result) = self.try_internal_rakuast_constructor(&target, method_sym, &args)
        {
            return result;
        }
        if !lever_a_blocked
            && method_sym == crate::sym!("new_type")
            && let Some(result) = loan_env!(self, try_direct_how_new_type(&target, &args))
        {
            return result;
        }
        if !lever_a_blocked
            && let Some(result) = self.try_internal_default_new(&target, method_sym, &args)
        {
            return result;
        }
        if let Some(result) = self.try_internal_pipeline_method(&target, method_sym, &args) {
            return result;
        }
        // A class method of a built-in type (`Supply.on-demand`,
        // `Promise.in`, `Thread.start`, ...) is a row of the method table:
        // the by-name dispatch's own class-method lookup, asked directly
        // (#20195).
        if !lever_a_blocked
            && !args.iter().any(Value::is_junction_value)
            && let Some(result) = self.type_object_class_method(&target, method, &args)
        {
            return result;
        }
        // CARRIER: reflection and once-per-declaration compiler/MOP calls, and
        // the native receivers with no row (#20195). See ledger §C.
        crate::vm::vm_stats::record_method_fallback(method);
        self.vm_call_method_with_values(target, method, args)
    }
}
