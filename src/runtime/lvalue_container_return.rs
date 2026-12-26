//! Lvalue return: an `is rw` routine hands its caller a *container*, and the
//! assignment writes through it (ADR-0059).
//!
//! This is the mechanism that lets a routine expose a storage location reached
//! through its own parameters — `sub g(\c) is rw { return-rw c<a> }`,
//! `method in(\c, *@s) is rw { return-rw c{@s[0]} }` — which the older
//! caller-side re-interpretation of the callee's tail expression structurally
//! cannot do (the caller's frame has no binding for the callee's parameters).
//!
//! The container itself is produced by compiling a `return-rw` operand in
//! container mode (`Compiler::compile_return_rw_arg`); this module is the write
//! half.

use super::*;

impl Interpreter {
    /// Write `value` through a container a routine handed back. Returns `None`
    /// when `container` is an ordinary (non-writable) value, so the caller can
    /// report `X::Assignment::RO` or fall back to the legacy name-based path.
    ///
    /// The container flavours a routine can return, all of which already exist
    /// as `Value` variants:
    /// - `Proxy` — a user-written FETCH/STORE pair; STORE performs the write.
    /// - `ContainerRef` — a shared `Gc<crate::value::ContainerCell>` cell, which is what
    ///   `array_slot_ref` / `hash_slot_ref` promote an existing element to. The
    ///   cell is aliased by identity, so the write is visible through every
    ///   other reference to that element and survives COW clones of the
    ///   enclosing container.
    /// - `HashEntryRef` — the deferred token for a hash key that does not exist
    ///   yet. Writing it walk-creates the intermediate hashes and inserts at the
    ///   terminal key, which is the autovivification a recursive
    ///   path-addressing routine (`Crane::In.in`) depends on.
    pub(crate) fn assign_lvalue_container(
        &mut self,
        container: &Value,
        value: Value,
    ) -> Option<Result<Value, RuntimeError>> {
        match container.view() {
            ValueView::Proxy { .. } => {
                Some(self.store_proxy_lvalue(container, value).map(|_| container.clone()))
            }
            ValueView::ContainerRef(cell) => {
                // An attribute cell around a bound Proxy (`$!a := Proxy.new(...)`):
                // the Proxy is the container, so assigning runs its STORE.
                let held = cell.load();
                if held.is_proxy_value() {
                    return Some(self.store_proxy_lvalue(&held, value).map(|_| held));
                }
                // A cell around the deferred token of a missing element (a bound
                // slice's `@a[0, 9]`): the element is the container, and this
                // write creates it.
                if matches!(held.view(), ValueView::HashEntryRef { .. }) {
                    return self.assign_lvalue_container(&held, value);
                }
                // A bare value in an element slot (`*@x` of `f(3)`): there is
                // nothing to assign into, so the error names the value.
                if container.is_immutable_element() {
                    return Some(Err(self.assignment_ro_error_for(held)));
                }
                // A promoted typed element carries its constraint on the cell
                // (`array_slot_ref` / `hash_slot_ref`), so `tel() = "nope"` on
                // a `my Int @typed` element is rejected here, as `@typed[0] =
                // "nope"` would be.
                let value = match self.coerce_container_cell_store(&cell, value) {
                    Ok(value) => value,
                    Err(err) => return Some(Err(err)),
                };
                // Every `ContainerRef` returned as an lvalue denotes a scalar
                // slot: a lexical, an attribute, or an element of an Array or
                // Hash. Its store therefore itemizes aggregate values just as
                // the ordinary scalar assignment path does. Without this,
                // `rw` methods could write a bare Slip into a scalar attribute,
                // while `$attr = |$value` through its accessor stored an
                // itemized Slip.
                // The cell is a Scalar, which cannot hold `Nil`: it resets to
                // the container's default (#20946).
                let value = if value.is_nil() {
                    self.cell_nil_reset_value(&cell)
                } else {
                    value
                };
                let value = Self::itemize_scalar_store_value(value);
                cell.store(value.clone());
                Some(Ok(value))
            }
            ValueView::HashEntryRef { .. } => {
                // A slot already promoted to a cell resets a `Nil` to the cell's
                // own default; an unpromoted slot gets its container's default
                // from `EntryTerminal::insert` (#20946).
                let value = match container.hash_entry_locate().and_then(|t| t.peek()) {
                    Some(slot) if value.is_nil() => match slot.view() {
                        ValueView::ContainerRef(cell) => self.cell_nil_reset_value(&cell),
                        _ => value,
                    },
                    _ => value,
                };
                container.hash_entry_write(value.clone());
                Some(Ok(value))
            }
            _ => None,
        }
    }

    /// Assign `value` to the value an arbitrary (non-routine) expression
    /// produced. A container (`ContainerRef`, `Proxy`, hash entry) is written
    /// through and a real `Array`/`Hash` is list-assigned into, exactly like an
    /// rw routine's result. An immutable `List` is a list assignment into its
    /// elements, so Rakudo reports its first non-container element
    /// (`(1, 2) = 3` and `@a[1]:kv = 3` die naming `Int (1)`); any other value
    /// dies with X::Assignment::RO naming it (`@a[1]:v = 3` names the element's
    /// value, since `:v` returns values, not containers).
    ///
    /// Cost: O(k), k = elements of a `List` target (O(1) otherwise, plus the
    /// aggregate store for an `Array`/`Hash` target).
    pub(crate) fn assign_to_expression_value(
        &mut self,
        target: Value,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if let ValueView::Array(items, kind) = target.view()
            && !kind.is_real_array()
            && kind != crate::value::ArrayKind::Shaped
        {
            let is_container = |v: &Value| {
                matches!(
                    v.view(),
                    ValueView::ContainerRef(_)
                        | ValueView::Proxy { .. }
                        | ValueView::HashEntryRef { .. }
                )
            };
            if let Some(immutable) = items.iter().find(|v| !is_container(v)) {
                return Err(RuntimeError::assignment_ro_value(immutable.clone()));
            }
            let rhs = crate::runtime::utils::coerce_to_array(value);
            let rhs_items: Vec<Value> = match rhs.view() {
                ValueView::Array(vals, _) => vals.iter().cloned().collect(),
                _ => vec![rhs.clone()],
            };
            for (i, cell) in items.iter().enumerate() {
                let item = rhs_items.get(i).cloned().unwrap_or(Value::NIL);
                if let Some(assigned) = self.assign_lvalue_container(cell, item) {
                    assigned?;
                }
            }
            return Ok(target);
        }
        self.assign_through_rw_result(target, value)
    }

    /// Whether the legacy `$obj.name($value)` setter convention must NOT be
    /// applied to `$obj.m(args) = value`, because the lvalue-return path owns
    /// this shape and has not been attempted yet.
    ///
    /// An rw-capable method is an lvalue accessor, never a setter: calling it with
    /// the assigned value as its only argument binds that value into the
    /// method's first parameter and produces nonsense (`I.in(%h, "a") = 1`
    /// called `in(1)`, whose `\c` then received `1`). So the setter convention
    /// must not pre-empt it.
    ///
    /// Scoped to a **concrete instance** for a reason of ordering, not of
    /// principle: for an instance the lvalue return runs *later* in the chain
    /// (at the "run the method and inspect its result" site), so blocking the
    /// setter convention is what lets it be reached at all. For a type object
    /// the lvalue return has already run — at the very top of
    /// `assign_method_lvalue_with_values` — and declined, so the remaining
    /// legacy chain is all that is left to try and must not be blocked.
    ///
    /// Also false for the *attribute accessor* shape
    /// (`method x() is rw { $!x }`, `method items { @!items }`): an attribute
    /// tail names its location rather than computing one, is deliberately not
    /// boxed by the container-mode tail compile (`return_rw_container_name`
    /// excludes twigils), and is already handled correctly by the attribute
    /// machinery.
    pub(crate) fn setter_convention_would_preempt_lvalue_return(
        &mut self,
        target: &Value,
        method: &str,
        method_args: &[Value],
    ) -> Result<bool, RuntimeError> {
        let target = unwrap_lvalue_invocant(target);
        if !matches!(target.view(), ValueView::Instance { .. }) {
            return Ok(false);
        }
        self.method_lvalue_returns_container(&target, method, method_args)
    }

    /// Whether `m` is an rw-capable method (`is rw` / `is raw` / `return-rw` —
    /// `method_is_rw_capable`, ADR-0067 slice 2) that *computes* the location it
    /// returns, rather than naming an attribute — the shape the lvalue return
    /// owns.
    fn method_lvalue_returns_container(
        &mut self,
        target: &Value,
        method: &str,
        method_args: &[Value],
    ) -> Result<bool, RuntimeError> {
        let Some(class_name) = lvalue_invocant_class_name(target) else {
            return Ok(false);
        };
        let Some(def) = self.resolve_method(&class_name, method, method_args, target)? else {
            return Ok(false);
        };
        // A `handles` forwarder answers what the delegate's method answers:
        // ask the delegate (`has HTTP::Headers $.headers handles <header>`,
        // whose `header` is `is rw` and returns a Proxy). Smack's response
        // headers are written as `$self.header($field, :quiet) = $value`.
        if let Some((attr_var, target_method)) = &def.delegation {
            if attr_var.starts_with('&') {
                return Ok(false);
            }
            let attr_key = attr_var.trim_start_matches('.').trim_start_matches('!');
            let delegate = match target.view() {
                ValueView::Instance { attributes, .. } => {
                    attributes.as_map().get(attr_key).cloned()
                }
                _ => None,
            };
            let Some(delegate) = delegate else {
                return Ok(false);
            };
            let delegate = unwrap_lvalue_invocant(&delegate.deref_container());
            if !matches!(delegate.view(), ValueView::Instance { .. }) {
                return Ok(false);
            }
            return self.method_lvalue_returns_container(&delegate, target_method, method_args);
        }
        Ok(Self::method_is_rw_capable(&def) && crate::runtime::methods_mut_rw_attr::rw_method_attribute_target(&def.body).is_none())
    }

    /// The method-call half of the lvalue return: `$obj.m(args) = value` where
    /// `m` is `is rw` and returns a container.
    ///
    /// Only invoked for a **type-object invocant** (`Crane::In.in(...) = $v`, a
    /// class-method lvalue), which every instance-oriented path in
    /// `assign_method_lvalue_with_values` rejects outright. An *instance*
    /// invocant reaches the same write through that function's existing
    /// "run the method and inspect its result" site, which already calls the
    /// body exactly once — routing it here as well would call it twice.
    ///
    /// Returns `Ok(None)` when the shape does not apply, leaving the caller's
    /// existing chain untouched.
    pub(crate) fn try_rw_method_container_lvalue(
        &mut self,
        target: &Value,
        method: &str,
        method_args: &[Value],
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let target = unwrap_lvalue_invocant(target);
        // A metamethod call (`$obj.^model = v`) may also have an instance
        // invocant; every other shape here is a type-object call.
        if !matches!(target.view(), ValueView::Package(_))
            && !(method.starts_with('^') && matches!(target.view(), ValueView::Instance { .. }))
        {
            return Ok(None);
        }
        // A metamethod (`Type.^model = v`) lives on the HOW, which
        // `method_lvalue_returns_container` does not search; run it and let
        // the write half decide whether it handed back a location.
        if !method.starts_with('^')
            && !self.method_lvalue_returns_container(&target, method, method_args)?
        {
            return self.type_object_non_rw_method_lvalue(&target, method, method_args, value);
        }
        let was_lvalue = self.in_lvalue_assignment;
        self.in_lvalue_assignment = true;
        // The pending argument-source names still describe the enclosing
        // `__mutsu_assign_method_lvalue` call, whose first "argument" is the
        // invocant. A sigilless (`\c`) parameter re-reads its argument from the
        // caller's env by that source name, so leaving them in place binds the
        // invocant into the method's first parameter. This call site supplies
        // values, not source names.
        let saved_sources = self.dispatch.take_pending_call_arg_sources();
        let result = if let Some(meta) = method.strip_prefix('^').filter(|m| !m.is_empty()) {
            // `Foo.^bar` is `Foo.HOW.bar(Foo, ...)`: the invocant travels as
            // the first argument, as in the rvalue metamethod dispatch.
            let user_class = match target.view() {
                ValueView::Package(name) => Some(name.resolve()),
                ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
                _ => None,
            };
            // A user-declared `method ^bar` stays on the type's own method
            // table and takes the invocant as its first argument.
            if user_class
                .as_deref()
                .is_some_and(|cn| self.has_user_method(cn, method))
            {
                let mut user_args = Vec::with_capacity(method_args.len() + 1);
                user_args.push(target.clone());
                user_args.extend(method_args.iter().cloned());
                self.call_method_with_values(target.clone(), method, user_args)
            } else {
                self.dispatch_how(&target, &[])
                    .and_then(|how| {
                    let mut how_args = Vec::with_capacity(method_args.len() + 1);
                    how_args.push(target.clone());
                    how_args.extend(method_args.iter().cloned());
                    self.call_method_with_values(how, meta, how_args)
                    })
            }
        } else {
            // The path an ordinary `Type.method(args)` call takes: a user
            // `method new` (a `Proxy` subclass's, say) runs before any native
            // constructor.
            self.try_compiled_method_or_interpret(target.clone(), method, method_args.to_vec())
        };
        self.dispatch.set_pending_call_arg_sources(saved_sources);
        self.in_lvalue_assignment = was_lvalue;
        // A method that fails when called is not necessarily a failed
        // assignment: the legacy attribute/setter conventions below may still
        // apply (they never call the body). Report the shape as inapplicable and
        // let the existing chain produce the diagnostic. That chain re-calls
        // the method with the assigned value as its only argument, so it can
        // never stand in for a call that carried arguments: such a call's
        // failure (`Crane::In.in(%h, @bad-path) = $v` dying in a `where`
        // clause) is the assignment's own exception.
        let result = match result {
            Ok(result) => result,
            Err(err) if !method_args.is_empty() => return Err(err),
            Err(_) => return Ok(None),
        };
        // The write half, shared with the sub form: store through a container or
        // into an `@`/`%` aggregate the tail named (there is no Scalar around an
        // `@`/`%` variable to hand back), and otherwise refuse with rakudo's
        // `Cannot modify an immutable <Type> (<value>)`.
        //
        // The refusal is not a fallback to the legacy setter/attribute chain.
        // That chain re-calls the method with the ASSIGNED VALUE as its only
        // argument — `Crane::In.in(%h, @path) = 9` called `in(9)`, whose `\c`
        // received `9` and whose `*@steps` was empty, so the `.elems == 0`
        // candidate handed `9` straight back and the assignment reported success
        // while writing nowhere. A method this far in is rw-capable and computes
        // its location (`method_lvalue_returns_container`), so a plain value
        // coming back IS raku's refusal, which is what
        // `Crane::Set`'s `CATCH { when X::Assignment::RO }` maps to
        // `X::Crane::OpSet::RO`.
        self.assign_through_rw_result(result, value.clone())
            .map(Some)
    }

    /// The container a `.wrap`ped public auto-accessor's chain hands back when
    /// it is asked for one: `target.method` runs its wrappers exactly as a read
    /// does, and the terminal (`DeferralEntry::Accessor { want_container }`)
    /// answers with the attribute's promoted Scalar (`rw_accessor_container`)
    /// instead of a value copy. An `is rw` wrapper returns that cell unchanged,
    /// so the caller can bind or write through it.
    ///
    /// `target` may be a type object: the wrapper may supply the instance
    /// itself (`callwith($singleton, |c)`, Staticish's singleton wrapper), and
    /// only the terminal needs one.
    ///
    /// `None` when `method` is not a wrapped auto-accessor of `target`'s class
    /// (an explicit method that shadows the accessor included), leaving the
    /// caller's ordinary path untouched.
    pub(crate) fn try_wrapped_accessor_container(
        &mut self,
        target: &Value,
        method: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        let class_name = lvalue_invocant_class_name(target)?;
        if !matches!(
            self.resolve_user_method_or_accessor_sym(
                &class_name,
                crate::symbol::Symbol::intern(method)
            ),
            Some(super::UserMethodOrAccessor::Accessor)
        ) {
            return None;
        }
        let owner = self.attribute_accessor_owner(&class_name, method)?;
        let chain = self.types.get_method_wrap_chain(owner.as_str(), method, 0)?;
        let saved_sources = self.dispatch.take_pending_call_arg_sources();
        let result = self.dispatch_wrapped_attribute_accessor(
            target.clone(),
            &class_name,
            Vec::new(),
            chain,
            super::DeferralEntry::Accessor {
                owner,
                name: method.to_string(),
                want_container: true,
            },
        );
        self.dispatch.set_pending_call_arg_sources(saved_sources);
        Some(result)
    }

    /// `$obj.acc = $v` / `Class.acc = $v` where `acc` is a `.wrap`ped public
    /// auto-accessor: raku runs the wrapper chain and assigns into whatever it
    /// returns, which for an `is rw` wrapper ending in the accessor is the
    /// attribute's Scalar. The direct attribute store the rest of
    /// `assign_method_lvalue_with_values` performs would skip the wrappers, and
    /// for a type object it has no instance to store into at all.
    pub(crate) fn try_wrapped_accessor_lvalue(
        &mut self,
        target: &Value,
        method: &str,
        method_args: &[Value],
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        if !method_args.is_empty() {
            return Ok(None);
        }
        let target = unwrap_lvalue_invocant(target);
        let target = if target.is_container_ref() {
            target.deref_container()
        } else {
            target
        };
        let Some(result) = self.try_wrapped_accessor_container(&target, method) else {
            return Ok(None);
        };
        self.assign_through_rw_result(result?, value.clone())
            .map(Some)
    }

    /// `$obj.m(args) = $v` where `m` is a declared method whose call enters a
    /// `.wrap` chain (`method m() is rw { $!x }` wrapped by a permission check,
    /// Object::Permission's `is authorised-by`): raku runs the wrapper chain
    /// and assigns into what it returns. The attribute shortcut further down
    /// `assign_method_lvalue_with_values` reads the body's `$!x` tail and
    /// stores into the attribute without running the chain, so a wrapper that
    /// refuses (throws) was never consulted and the write went through anyway.
    ///
    /// Unlike the declined-shape fallbacks, an exception raised by the chain is
    /// the assignment's own outcome and propagates. A plain value coming back
    /// is raku's `Cannot modify an immutable ...` refusal
    /// (`assign_through_rw_result`).
    pub(crate) fn try_wrapped_method_lvalue(
        &mut self,
        target: &Value,
        method: &str,
        method_args: &[Value],
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let target = unwrap_lvalue_invocant(target);
        let target = if target.is_container_ref() {
            target.deref_container()
        } else {
            target
        };
        let Some(class_name) = lvalue_invocant_class_name(&target) else {
            return Ok(None);
        };
        if !self.user_method_call_is_wrapped(&class_name, method, method_args)? {
            return Ok(None);
        }
        let was_lvalue = self.in_lvalue_assignment;
        self.in_lvalue_assignment = true;
        // As in `try_rw_method_container_lvalue`: the pending argument-source
        // names describe the enclosing `__mutsu_assign_method_lvalue` call.
        let saved_sources = self.dispatch.take_pending_call_arg_sources();
        let result = self.call_method_with_values(target, method, method_args.to_vec());
        self.dispatch.set_pending_call_arg_sources(saved_sources);
        self.in_lvalue_assignment = was_lvalue;
        self.assign_through_rw_result(result?, value.clone())
            .map(Some)
    }

    /// `Class.m($arg) = $v` where `m` is a declared method that is **not**
    /// rw-capable: raku dies (`Cannot modify an immutable Int (42)`) after
    /// calling `m` with its real arguments.
    ///
    /// mutsu used to fall through to the legacy `$obj.name($value)` setter
    /// convention here, which re-called `m` with the *assigned value* as its
    /// only argument (or, for a sigilless parameter, with the invocant) and
    /// then reported the assignment as done — so the write silently vanished
    /// and the program continued. The instance twin never reached that: it hits
    /// the "cannot assign through .m on non-instance" / "method 'm' is not rw"
    /// refusals first.
    ///
    /// The gate is the same declaration oracle the instance path uses
    /// (`method_is_rw_capable`, ADR-0067 slice 2), so only a method the class
    /// actually declares is affected. Anything the class does not declare — a
    /// builtin, an `AT-KEY`-shaped element accessor, a name resolved elsewhere
    /// — answers `Ok(None)` and the legacy chain is untouched, and so is the
    /// attribute-accessor shape (`method x() { $!x }`), which names its
    /// location rather than computing one and is handled by the attribute
    /// machinery.
    ///
    /// Argument-less (`Class.m() = $v`) is left alone too: the legacy chain
    /// requires a non-empty argument list, so there is nothing to preempt.
    fn type_object_non_rw_method_lvalue(
        &mut self,
        target: &Value,
        method: &str,
        method_args: &[Value],
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        if method_args.is_empty() || matches!(method, "AT-KEY" | "AT-POS") {
            return Ok(None);
        }
        let Some(class_name) = lvalue_invocant_class_name(target) else {
            return Ok(None);
        };
        let Some(def) = self.resolve_method(&class_name, method, method_args, target)? else {
            return Ok(None);
        };
        // rw-capable methods never reach here (the caller took the other
        // branch); an attribute accessor is excluded for the reason above.
        if crate::runtime::methods_mut_rw_attr::rw_method_attribute_target(&def.body).is_some() {
            return Ok(None);
        }
        let was_lvalue = self.in_lvalue_assignment;
        self.in_lvalue_assignment = true;
        // As in `try_rw_method_container_lvalue`: the pending argument-source
        // names still describe the enclosing `__mutsu_assign_method_lvalue`
        // call, whose first "argument" is the invocant, so a sigilless (`\x`)
        // parameter would re-read the invocant by that name. This call site
        // supplies values.
        let saved_sources = self.dispatch.take_pending_call_arg_sources();
        let result = self.call_method_with_values(target.clone(), method, method_args.to_vec());
        self.dispatch.set_pending_call_arg_sources(saved_sources);
        self.in_lvalue_assignment = was_lvalue;
        // A method that throws when called is not a failed *assignment*: leave
        // the existing chain to produce the diagnostic, exactly as the rw path
        // does.
        let Ok(result) = result else {
            return Ok(None);
        };
        // Writes through if the body happened to hand back a container anyway;
        // otherwise this is raku's `Cannot modify an immutable <Type> (<value>)`.
        self.assign_through_rw_result(result, value.clone())
            .map(Some)
    }

    /// The private-method half of the lvalue return: `self!m(args) = value`
    /// where `!m` names a declared private method. Like a public rw method it
    /// computes a location, so run it once and write through what it hands back
    /// (`assign_through_rw_result`: a container, an `@`/`%` aggregate, or
    /// Rakudo's `Cannot modify an immutable ...` refusal).
    ///
    /// Covers both a concrete instance and a type-object invocant
    /// (`Class.m` calling `self!m`, whose `self` is the type object). Before
    /// this, the instance form fell to the private-*attribute* store
    /// (`$a!A::foo = v`), which wrote an attribute named after the method, and
    /// the type-object form fell to the legacy setter chain; both reported
    /// success and wrote nowhere the method would ever read.
    ///
    /// `Ok(None)` when `method` is not `!`-prefixed or no private method of
    /// that name resolves, leaving the caller's chain untouched.
    pub(crate) fn try_private_method_container_lvalue(
        &mut self,
        target: &Value,
        method: &str,
        method_args: &[Value],
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        if !method.starts_with('!') {
            return Ok(None);
        }
        let target = unwrap_lvalue_invocant(target);
        let target = if target.is_container_ref() {
            target.deref_container()
        } else {
            target
        };
        let Some(class_name) = lvalue_invocant_class_name(&target) else {
            return Ok(None);
        };
        let Some((_, method_def)) =
            self.resolve_private_method_for_vm(&class_name, method, method_args)?
        else {
            return Ok(None);
        };
        let attr_sigil = crate::runtime::methods_mut_rw_attr::rw_method_attribute_target(&method_def.body)
            .map(|(_, sigil)| sigil);
        let was_lvalue = self.in_lvalue_assignment;
        self.in_lvalue_assignment = true;
        // As in `try_rw_method_container_lvalue`: the pending argument-source
        // names describe the enclosing `__mutsu_assign_method_lvalue` call.
        let saved_sources = self.dispatch.take_pending_call_arg_sources();
        let result = self.call_method_with_values(target, method, method_args.to_vec());
        self.dispatch.set_pending_call_arg_sources(saved_sources);
        self.in_lvalue_assignment = was_lvalue;
        let result = result?;
        // A bare `@!attr`/`%!attr` method exposes the aggregate container,
        // whose STORE must flatten/coerce the assignment value in aggregate
        // context. Its local may be represented by a ContainerRef, so deref it
        // before `assign_through_rw_result` can mistake that store for a `$`
        // scalar rebinding. This matters for an empty Slip too: CRDT's
        // `G-Counter.copy` must leave an empty BagHash empty.
        let result = if matches!(attr_sigil, Some('@' | '%')) {
            result.deref_container()
        } else {
            result
        };
        // A `Proxy` result is STOREd and the assignment answers the stored
        // value, as the public-method form does: handing the container back
        // would have the call site FETCH it (`maybe_fetch_rw_proxy`) even in
        // sink context, where raku never reads it.
        let is_proxy = result.is_proxy_value();
        self.assign_through_rw_result(result, value.clone())
            .map(|assigned| Some(if is_proxy { value.clone() } else { assigned }))
    }


}

/// The assignment call site wraps the invocant in a `VarRef` (its source
/// name rides along for the attribute writeback paths). Dispatch on the
/// value itself: a `VarRef` invocant makes the method dispatcher treat the
/// call as a writable-variable receiver and re-derive its argument list,
/// which drops the real first positional.
fn unwrap_lvalue_invocant(target: &Value) -> Value {
    match target.as_varref() {
        Some((_, inner, _)) => inner.clone(),
        None => target.clone(),
    }
}

/// The class name to resolve a method against for an lvalue assignment.
/// Covers both a concrete instance and a type object used as an invocant
/// (`Crane::In.in(...) = $v` — a class-method lvalue), which the
/// instance-only paths reject outright.
fn lvalue_invocant_class_name(target: &Value) -> Option<String> {
    match target.view() {
        ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
        ValueView::Package(name) => Some(name.resolve()),
        _ => None,
    }
}
