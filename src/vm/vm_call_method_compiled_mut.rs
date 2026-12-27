use super::*;
use crate::vm::vm_method_call_attrs::CallAttrs;

impl Interpreter {
    /// Symbol-keyed entry (see `try_compiled_method_or_interpret_sym`).
    pub(super) fn try_compiled_method_mut_or_interpret_sym(
        &mut self,
        target_name: &str,
        target: Value,
        method_sym: crate::symbol::Symbol,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // A native array's `sort`/`reverse`/... answer is a native array.
        if !crate::builtins::method_table::native_array_result::retypes_call(
            method_sym.as_str(),
            args.len(),
        ) {
            return self.try_compiled_method_mut_or_interpret_sym_inner(
                target_name,
                target,
                method_sym,
                args,
            );
        }
        let receiver = target.clone();
        let answer = self.try_compiled_method_mut_or_interpret_sym_inner(
            target_name,
            target,
            method_sym,
            args,
        )?;
        Ok(crate::builtins::method_table::native_array_result::retype(
            &receiver,
            method_sym.as_str(),
            answer,
        ))
    }

    fn try_compiled_method_mut_or_interpret_sym_inner(
        &mut self,
        target_name: &str,
        target: Value,
        method_sym: crate::symbol::Symbol,
        mut args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // #8880: the caller has already established that this receiver class and
        // method name walk the whole probe prefix below without a single probe
        // claiming the call, so go straight to the dispatch tail. Consumed here
        // (rather than read) so the flag can never outlive one dispatch.
        let target = self.new_on_builtin_instance_target(target, method_sym);
        let target = self.resource_split_target(target, method_sym.as_str())?;
        if let Some(result) = self.dispatch_internal_failure_method(&target, method_sym, &args)? {
            return Ok(result);
        }
        if std::mem::take(&mut self.caches.plain_method_lane_active) {
            // A private call's lane was installed by its own dispatch arm
            // below, not by the tail; replay that arm.
            if method_sym.as_str().starts_with('!')
                && let Some(result) =
                    self.try_private_compiled_mut_dispatch(&target, method_sym, &mut args)
            {
                return result;
            }
            return self.compiled_mut_resolved_dispatch(target_name, target, method_sym, args);
        }
        if self.rule_shadows_core_method(&target, method_sym)
            && let Some(result) = self.try_internal_grammar_token(&target, method_sym, &args)?
        {
            return Ok(result);
        }
        let method: &str = method_sym.as_str();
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
            // The construction runs the classes' and roles' BUILD/TWEAK, which
            // may write a captured caller lexical: leave the dispatch impure so
            // the call site reconciles the caller's slots.
            self.dispatch.method_dispatch_pure = false;
            return result;
        }
        if package_sym.is_none()
            && let Some(result) = self.try_proxy_subclass_var_method(&target, method_sym, &args)
        {
            // A user method body: leave the dispatch impure so the call site
            // reconciles the caller's slots.
            self.dispatch.method_dispatch_pure = false;
            return result;
        }
        if package_sym.is_none()
            && let Some(result) = self.try_attribute_meta_row(&target, method_sym, &args)
        {
            // `set_rw`/`set_build` change the metaobject, never a caller lexical.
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
        // Calling a method on a role TYPE OBJECT puns the role, and punning is
        // a composition: the role's body runs. This fast path dispatched the
        // role's method straight off the role, so the body never ran at all —
        // `role R { my $x = 7; method gx { $x } }` answered `Nil` from `R.gx`,
        // and a body `my class KV` reported `Undeclared name: KV` because
        // nothing had ever declared it.
        //
        // Only the BODIES are run here, not the full
        // `ensure_role_punned_to_class`: registering the pun class would put
        // the role into `registry.classes`, which `.isa`, `.^methods` and
        // candidate-list introspection read, so a role would start reporting
        // itself as a class as soon as anything called a method on it. The
        // full pun still happens on the paths that genuinely need the class.
        //
        // Ordered cheapest-first: an ordinary class receiver fails the
        // `classes` probe outright, and `run_pun_role_bodies` is memoized so
        // every later call on the same role is one `HashSet` hit.
        if let Some(name) = package_sym {
            let pkg = name.as_str();
            // A memoized redirect answers before the role probes below.
            if let Some(pun) = self.role_default_pun_memo_hit(name, method_sym) {
                let punned = Value::package(pun);
                // The pun class's `proto method` body runs first: the proto
                // check above saw the role, which is no class itself.
                if let Some(result) = self.try_proto_method_body(&punned, method, &args) {
                    return result;
                }
                return self.try_compiled_method_mut_or_interpret_sym(
                    target_name,
                    punned,
                    method_sym,
                    args,
                );
            }
            if !self.types.registry().classes.contains_key(pkg) && self.types.is_role(pkg) {
                // A parametric role whose type parameters all have defaults
                // puns to that default parameterization, as `.new` already
                // does (`dispatch_new`): `role E[::R = Any] { method r(R $v)
                // {...} }; E.r(21)` binds `R` to `Any`, not to nothing. Only a
                // method the role provides puns it (a role's own `method new`
                // included: it must see the defaults too, #11652); a
                // meta-method such as `.^name` still answers for the role
                // itself.
                if let Some(punned) = self.role_default_pun_redirect(&target, name, method_sym)? {
                    if let Some(result) = self.try_proto_method_body(&punned, method, &args) {
                        return result;
                    }
                    return self.try_compiled_method_mut_or_interpret_sym(
                        target_name,
                        punned,
                        method_sym,
                        args,
                    );
                }
                // A callable role type object follows its own CALL-ME/coercion
                // path; registering a pun here changes later role composition.
                if !matches!(method, "new" | "CALL-ME")
                    && !crate::runtime::role_type_object_keeps_mu_method(method)
                    && self
                        .types
                        .role_or_parent_has_method(&self.types.role_group_name(pkg), method)
                {
                    self.ensure_role_punned_to_class(pkg)?;
                    let result = self.try_compiled_method_mut_or_interpret_sym(
                        target_name,
                        target,
                        method_sym,
                        args,
                    );
                    self.withdraw_role_pun(pkg);
                    return result;
                }
                // `R.new` runs the body as the composition of the pun it
                // constructs through (a plain role's persistent `R\0pun`,
                // #20789, or the transient pun, which runs it itself);
                // running it here as well ran it twice.
                if !crate::runtime::role_type_object_identity_method(method) && method != "new" {
                    self.run_pun_role_bodies(pkg)?;
                }
            }
        }
        // Native default construction (see `try_compiled_method_or_interpret`).
        // The ctor lane's nomination is read before the construction runs:
        // its BUILD/TWEAK calls clear the candidate (`vm_ctor_lane`).
        let ctor_nominated = new_on_package.is_some_and(|c| self.caches.ctor_lane_nominated(c));
        if let Some(class_name) = new_on_package
            && let Some(result) = loan_env!(self, try_native_default_construct(class_name, &args))
        {
            // Pure construction: fresh instance, no caller-env write (Slice 6.3) —
            // UNLESS the class has a `submethod BUILD`/`TWEAK` whose body can mutate
            // a captured-outer caller lexical, in which case the dispatch is impure
            // and the call site must reconcile the caller slot (Slice F twin of the
            // non-mut path; `reconcile_locals_from_env_at_site`).
            self.dispatch.method_dispatch_pure = !self.mro_has_build_or_tweak(class_name);
            if ctor_nominated && result.is_ok() {
                self.install_ctor_lane(class_name);
            }
            return result;
        }
        // Native built-in construction (mut path twin of the above).
        if let Some(class_name) = new_on_package
            // Augmented `multi method new` candidates must reach dispatch_new
            // (see the non-mut twin).
            && !self.has_user_method(class_name.as_str(), "new")
            && let Some(result) =
                self.try_native_builtin_construct(class_name, &args)
        {
            self.dispatch.method_dispatch_pure = true;
            return result;
        }
        // Native QuantHash construction (mut path twin of the above).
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
        // Native aggregate construction (mut path twin of the above).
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
        // Native IO::Path family construction (mut path twin of the above).
        if let Some(class_name) = new_on_package
            && let Some(result) = self.try_native_io_path_construct(class_name, &args)
        {
            self.dispatch.method_dispatch_pure = true;
            return result;
        }
        // Native Failure construction (mut path twin of the above).
        // A class derived from `Failure` inherits this constructor unless it
        // declares its own `new` (#20062).
        if let Some(class_name) = new_on_package
            && self.failure_new_applies(class_name)
        {
            self.dispatch.method_dispatch_pure = true;
            return self.build_native_failure_of(class_name, &args);
        }
        // Native Seq construction (mut path twin of the above).
        if let Some(class_name) = new_on_package
            && class_name == crate::sym!("Seq")
        {
            self.dispatch.method_dispatch_pure = true;
            return Ok(self.try_native_seq_construct(&args));
        }
        // Native IO::Socket::INET construction (mut path twin of the above).
        if let Some(class_name) = new_on_package
            && class_name == crate::sym!("IO::Socket::INET")
        {
            self.dispatch.method_dispatch_pure = true;
            return self.dispatch_socket_inet_new(&args);
        }
        // Native built-in class method (mut path twin of the above).
        if let Some(class_name) = package_sym
            && let Some(result) = crate::runtime::Interpreter::try_native_builtin_class_method(
                self.class_method_owner(class_name, method),
                method,
                &args,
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
        // Native `bless` (mut path twin — `self.bless(...)` has a variable
        // receiver, so it lands here): route straight to the interpreter's
        // single `dispatch_bless` impl, skipping the generic method-dispatch
        // scan (lever A). Gated inside `try_native_bless`: registered class, no
        // user `bless` override. bless builds a *new* instance and never
        // mutates the receiver, so there is no writeback; the dispatch is
        // env-pure exactly when the plan has no BUILD/TWEAK phase.
        // The bless lane's nomination is taken before `bless` runs: its
        // BUILD/TWEAK calls clear the candidate (`vm_bless_lane`).
        let bless_nominated = method == "bless"
            && match target.view() {
                ValueView::Package(name) => self.caches.take_bless_lane_nomination(&target, name),
                _ => false,
            };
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
            if bless_nominated && result.is_ok() {
                self.install_bless_lane(class_sym);
            }
            return result;
        }
        if let ValueView::Instance { class_name, .. } = target.view() {
            // Interpreter-native pure-handle IO dispatch (PLAN.md ③ native IO PR-C/PR-D),
            // mut path: `$fh.method` on a variable receiver routes here, so the
            // same state-only `IO::Handle` methods must be intercepted before the
            // generic native-method fallback below. These methods mutate only the
            // shared handle-table state (not the receiver binding), so the native
            // path returns the result directly; `None` falls through unchanged.
            // User-subclassed IO::Handle (overrides WRITE/READ/EOF): route the
            // high-level methods through the user methods before the native
            // file-handle path (which would fail — no OS handle).
            if let Some(result) = self.try_user_io_handle_method(&target, method, &args) {
                return result;
            }
            // `IO::Path.watch` and `IO::Notification::Change.IO`/`.gist` (#9586).
            // Single impls shared with the interpreter's native-class dispatch.
            if let Some(result) = self.try_io_notification_instance_method(&target, method) {
                return result;
            }
            // A user-defined subclass of a builtin type may override an inherited
            // native method (e.g. `class IO::Blob is IO::Handle { method get {…} }`).
            // The user override must win, so do not take the native fork when the
            // class (via its MRO) provides its own method of this name.
            if self.is_native_method_sym(class_name, method_sym)
                && !self.has_user_method_of(class_name, method_sym)
                && let Some(native_result) = self.try_internal_native_owner_method(
                    &target,
                    class_name.as_str(),
                    method_sym,
                    &args,
                )
            {
                return native_result;
            }
        }
        // Only `.VAR` reaches here as a macro: the others compile to the
        // `MopMacro` op (ADR-22082), so a user class's own `method WHICH` (or
        // a quoted `."WHAT"()`'s `method WHAT`) takes the
        // user-method dispatch below instead of the reflection carrier, which
        // reached it only after the whole `call_method_mut_with_values` probe
        // chain (~22k instructions per call; Red's `Red::AST.WHICH`).
        let user_ordinary_pseudo = method != "VAR"
            && match target.view() {
                ValueView::Instance { class_name, .. } => {
                    self.has_user_method_sym(class_name.as_str(), method_sym)
                }
                _ => false,
            };
        if (!user_ordinary_pseudo && matches!(method, "WHY" | "WHICH"))
            || super::vm_receiver_classify::reflects_container(method)
        {
            // CARRIER: MOP pseudo-methods, mut (reflection). See ledger §C.
            crate::vm::vm_stats::record_method_fallback(method);
            return loan_env!(
                self,
                call_method_mut_with_values(target_name, target, method, args)
            );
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
            // `.HOW` is a macro no user method can intercept: ask the
            // reflection answer directly instead of running the general
            // method-call chain for it (~38k Ir) in front of every `.^meta`.
            let how = loan_env!(self, dispatch_how(&target, &[]))?;
            let mut how_args = Vec::with_capacity(args.len() + 1);
            let type_target =
                crate::runtime::Interpreter::meta_call_type_target(&how, meta_method, &target);
            how_args.push(type_target);
            how_args.extend(args);
            if let Some(result) = loan_env!(
                self,
                try_builtin_how_meta_lane(&how, meta_method, &how_args)
            ) {
                return result;
            }
            return self.try_compiled_method_or_interpret(how, meta_method, how_args);
        }
        if method.starts_with('!')
            && let Some(result) =
                self.try_private_compiled_mut_dispatch(&target, method_sym, &mut args)
        {
            return result;
        }
        self.compiled_mut_resolved_dispatch(target_name, target, method_sym, args)
    }

    /// `$obj!name(...)`: resolve the private candidate and run its compiled
    /// body when the calling context may dispatch it directly. `None` leaves
    /// `args` untouched for the general tail when it declines.
    ///
    /// Shared by the full path and the plain-method lane's replay of a private
    /// call (see `vm_call_method_plain_lane`), which also installs the lane
    /// from here: like the user-method tail, reaching a compiled private body
    /// proves every probe ahead of it declined.
    pub(super) fn try_private_compiled_mut_dispatch(
        &mut self,
        target: &Value,
        method_sym: crate::symbol::Symbol,
        args: &mut Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let class_sym = match target.view() {
            ValueView::Instance { class_name, .. } => Some(class_name),
            ValueView::Package(name) => Some(name),
            _ => None,
        };
        if let Some(class_sym) = class_sym {
            let cn = class_sym.as_str();
            let resolved = loan_env!(
                self,
                resolve_private_method_for_vm_sym(class_sym, method_sym, args)
            );
            let resolved = match resolved {
                Ok(resolved) => resolved,
                Err(e) => return Some(Err(e)),
            };
            if let Some((owner_class, method_def)) = resolved {
                let caller_allowed = self.can_fast_dispatch_private_method_vm(owner_class.as_str());
                // A wrapped private method (`.^find_private_method(..).wrap`,
                // a trait that wraps `method !m`) runs its wrapper chain first.
                if caller_allowed
                    && let Some(result) = self.check_method_wrap_chain(
                        cn,
                        owner_class,
                        method_sym.as_str().trim_start_matches('!'),
                        crate::runtime::MethodDefRef::Shared(&method_def),
                        target,
                        args,
                    )
                {
                    return Some(result);
                }
                if caller_allowed && let Some(ref cc) = method_def.compiled_code {
                    // See the lane install in `compiled_mut_resolved_dispatch`.
                    self.note_plain_method_lane_reached(class_sym, method_sym);
                    // ADR-15737 D1: record this arm's outcome for a lane gate
                    // that asked (`vm_method_call_plan`), as the tail does.
                    self.install_method_call_plan(
                        class_sym,
                        method_sym,
                        owner_class,
                        &method_def,
                        target,
                        args,
                    );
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
                            args,
                            invocant_for_dispatch,
                            Some((owner_class, &method_def))
                        )
                    );
                    let pushed_dispatch = match pushed_dispatch {
                        Ok(pushed) => pushed,
                        Err(e) => return Some(Err(e)),
                    };
                    let invocant = Some(target.clone());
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
                        std::mem::take(args),
                        invocant,
                        fns_ref,
                        false,
                    );
                    if pushed_dispatch {
                        self.dispatch.pop_method_dispatch();
                    }
                    self.dispatch.pop_method_samewith_context();
                    let (result, reconciled) = match method_result {
                        Ok(r) => r,
                        Err(e) => return Some(Err(e)),
                    };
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
                            return Some(loan_env!(
                                self,
                                proxy_fetch(&result, None, cn, &proxy_attrs, id)
                            ));
                        }
                    }
                    return Some(Ok(result));
                }
            }
        }
        None
    }

    /// `.new` on an INSTANCE of a built-in class constructs from its type, as
    /// `Mu.new` does in rakudo: `$proc .= new(@args)` re-creates a
    /// `Proc::Async` (App::Lorea restarts its command that way), and
    /// `$lock.new`, `$promise.new`, `$path.new('b')` are new objects of the
    /// same type. The built-in constructors are keyed on the type object, so
    /// the instance receiver answered `Nil` or "No native method 'new'".
    /// User classes already delegate in `dispatch_new`, and a class with its
    /// own `new` keeps its instance receiver.
    // Cost: O(1) for any other method; O(d) for `.new`, d = MRO depth (the
    // memoized user-method probe).
    pub(super) fn new_on_builtin_instance_target(
        &mut self,
        target: Value,
        method_sym: crate::symbol::Symbol,
    ) -> Value {
        if method_sym != crate::sym!("new") {
            return target;
        }
        let class_name = match target.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Promise(_) => crate::sym!("Promise"),
            ValueView::Channel(_) => crate::sym!("Channel"),
            _ => return target,
        };
        if self
            .types
            .user_declared_classes
            .contains(class_name.as_str())
            || self.has_user_method_sym(class_name.as_str(), method_sym)
        {
            return target;
        }
        Value::package(class_name)
    }
}
