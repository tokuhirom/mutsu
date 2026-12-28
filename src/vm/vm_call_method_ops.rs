use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// Fast path for a 0-arg public attribute-accessor read on an Instance
    /// (`$obj.x`). Returns `Some(value)` to push when it handled the call, or
    /// `None` to fall through to full method dispatch.
    ///
    /// This is a *pure read*: it never mutates the invocant and needs no
    /// invocant write-back, so it is valid from both the non-mut (`CallMethod`)
    /// and mut (`CallMethodMut`) opcodes. `$obj.x` on a *variable* compiles to
    /// `CallMethodMut` (for potential invocant write-back), so without this
    /// shared helper every accessor read on a lexical fell back to the
    /// interpreter -- the dominant method fallback in `method-call.raku`
    /// (`x`/`y` = 20000 fallbacks). See docs/vm-decoupling.md.
    ///
    /// Restricted to scalar attribute values: an `@.x` / `%.x` accessor must
    /// register container type metadata on the returned value (so later typed
    /// push/insert is enforced), which only the interpreter accessor path does,
    /// so Array/Hash values fall through.
    pub(super) fn try_fast_accessor_read(
        &mut self,
        target: &Value,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
        has_modifier: bool,
        want_ref: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        // A quoted name (`$obj."$name"()`) addresses the same accessor as the
        // bare one.
        let method = method_sym.as_str();
        if !args.is_empty() || has_modifier {
            return None;
        }
        // A lazy Match reads on only for a declared accessor of its grammar
        // (the attribute map is then needed): asked on its class, since
        // `view()` materializes it (#12917).
        if let Some(class) = target.match_lazy_class_sym()
            && !matches!(
                self.resolve_user_method_or_accessor_sym(class.as_str(), method_sym),
                Some(crate::runtime::UserMethodOrAccessor::Accessor)
            )
        {
            return None;
        }
        let ValueView::Instance {
            attributes,
            class_name,
            ..
        } = target.view()
        else {
            return want_ref
                .then(|| self.mixin_accessor_container(target, method))
                .flatten()
                .map(Ok);
        };
        let cn = class_name.as_str();
        // Every gate below is a registry probe; when all of them pass for this
        // `(class, method)` the memoized answer skips straight to the read.
        if !self.accessor_read_is_plain(class_name, method_sym) {
            // A wrapped accessor must use the full dispatch path so its wrapper's
            // `callsame` can reach the accessor terminal. The pure read below has
            // no dispatch frame and would otherwise bypass the wrapper entirely.
            if let Some(owner) = self.attribute_accessor_owner(cn, method)
                && self
                    .types
                    .registry()
                    .method_wrap_chain(owner.as_str(), method, 0)
                    .is_some()
            {
                return None;
            }
            // CStruct fields live in native memory rather than the instance's
            // attribute map. Resolve their generated accessors before the builtin
            // method-name exclusions below, so fields such as `first` and `gist`
            // shadow inherited methods just like ordinary public attributes do.
            // An explicit method with the same name still wins the resolver race.
            //
            // The accessor is looked up under the class's *registered* name, not the
            // handle's: `nativecast` tags a handle with the short base name, so a
            // CStruct declared inside a module (`MoarVM::Guts::REPRs::MVMArrayB`) is
            // reached as `MVMArrayB` and the attribute lookup would miss. Only field
            // names that also name a builtin ever noticed — `MVMArrayB.elems`
            // answered `1` and `.any` built a Junction, which is how
            // `NativeHelpers::Blob` came away with a junction instead of a body.
            if let Some(registered) = self.cstruct_class_name(cn)
                && matches!(
                    self.resolve_user_method_or_accessor_sym(&registered, method_sym),
                    Some(crate::runtime::UserMethodOrAccessor::Accessor)
                )
            {
                // An `is rw` field asked for as a location (`$!content.top` as an
                // `is rw` routine's tail, a `:=` bind) is a native attribute
                // reference into the struct, not a copy of its value.
                if want_ref
                    && self
                        .types
                        .collect_class_attributes(&registered)
                        .iter()
                        .any(|attr| attr.is_public && attr.name == method && attr.is_rw)
                    && let Some(reference) = self.cstruct_field_ref(target, method)
                {
                    return Some(Ok(reference));
                }
                return self.cstruct_field_value(target, method).map(Ok);
            }
            if super::vm_accessor_read_plan::accessor_fast_read_excluded(method) {
                return None;
            }
            // The fast accessor read proceeds only when the public attribute
            // accessor wins the per-MRO-level race against user methods of the
            // same name: an explicit method at the same or a more-derived level
            // overrides the accessor (bail to full dispatch), while a child's
            // accessor shadows a parent's method and a class accessor beats a
            // role-composed method at its own level (6.c S14-roles/attributes.t
            // "Class prioritization"). This gate also keeps private attributes
            // private: `has $!secret` is stored under the `secret!` key and never
            // reports as a public accessor, so reading it by the bare name falls
            // through to the interpreter (which denies the access).
            if !matches!(
                self.resolve_user_method_or_accessor_sym(cn, method_sym),
                Some(crate::runtime::UserMethodOrAccessor::Accessor)
            ) {
                return None;
            }
        }
        // `:=` bind RHS / `.VAR` chain / `is rw` routine tail: return the
        // attribute slot's container identity (promoting the slot to a shared
        // `ContainerRef` cell) instead of a value copy. The consumer is shared
        // with the wrapped-accessor terminal (`rw_accessor_container`); when it
        // declines (a read-only or aggregate accessor) the plain read below
        // answers, as raku's decontainerized value does.
        if want_ref && let Some(cell_val) = self.rw_accessor_container(target, cn, method) {
            return Some(Ok(cell_val));
        }
        // Public accessor confirmed. Read its backing value, stored under the
        // public name or the `!`-suffixed private storage name. This mirrors the
        // long-standing non-mut fast path (which returned the value regardless of
        // type); extending it to the mut path means an accessor read on a
        // *variable* (`$obj.x`, compiled as CallMethodMut) no longer falls back
        // to the interpreter.
        let out = {
            let map = attributes.as_map();
            match map.get_vivify(method) {
                Some(v) => Some(v.clone()),
                None => map.get(format!("{}!", method).as_str()).cloned(),
            }
        };
        match out {
            Some(v) => {
                // A slot promoted to a `ContainerRef` cell (a prior `:=` bind /
                // `.VAR` mixin) is transparent to a plain accessor read.
                let out = v.deref_container();
                // A Proxy in the slot (AttrX::Mooish's lazy attribute) is read
                // through by a non-rw accessor: FETCHed here, through the VM's
                // closure call, as the full dispatch's accessor read does it
                // (the full dispatch reached that read only through the
                // interpreter's method cascade, ~#18267). An `is rw` accessor
                // hands the Proxy itself back, as before.
                let out = if out.is_proxy_value()
                    && !self
                        .types
                        .collect_class_attributes(cn)
                        .into_iter()
                        .any(|attr| attr.is_public && attr.name == method && attr.is_rw)
                {
                    match self.auto_fetch_proxy(&out) {
                        Ok(fetched) => fetched,
                        Err(e) => return Some(Err(e)),
                    }
                } else {
                    out
                };
                // Array/Hash reads need the declared type metadata, and a Seq
                // read needs to distinguish a plain accessor (decontainerize)
                // from `is rw` (keep its Scalar itemization). Other scalar
                // reads skip the MRO attribute collection (#10229).
                let attr = if matches!(
                    out.view(),
                    ValueView::Array(..)
                        | ValueView::Hash(_)
                        | ValueView::Seq(_)
                        | ValueView::Slip(_)
                ) {
                    self.types.find_public_class_attribute(cn, method)
                } else {
                    None
                };
                // The generated accessor decontainerizes: `self.a`/`$obj.a`
                // (unlike `$!a`, which preserves the store's own item-ness)
                // never returns an itemized Array/Hash, UNLESS the accessor is
                // `is rw` -- an `is rw` accessor hands back the writable
                // Scalar itself, item-ness included (`Type/Attribute.rakudoc`:
                // "the default accessor... will return a writable value";
                // `objects.rakudoc`: "there is a difference between self.a
                // and $.a, since the latter will itemize" for the DEFAULT,
                // read-only accessor).
                let out = if attr.as_ref().is_some_and(|a| a.is_rw) {
                    out.note_read_empty();
                    out
                } else {
                    Self::accessor_read_value('$', out)
                };
                if let Some(msg) = self.types.deprecated_accessor_message(cn, method) {
                    loan_env!(self, check_deprecation_for_method(method, &cn, &msg));
                }
                // Aggregate accessors are normally kept on the interpreter
                // path because their declared element type must travel with
                // the returned container. The fast scalar accessor path also
                // reaches them for a zero-argument read, however; attach the
                // declaration here so a typed parameter sees `@.attr` as a
                // typed container instead of inferring its type from values.
                if matches!(out.view(), ValueView::Array(..) | ValueView::Hash(_))
                    && attr.is_some_and(|attr| matches!(attr.sigil, '@' | '%'))
                    // A stored container that already carries its element type
                    // is returned as is: re-tagging a shared `Arc` whose
                    // metadata spelling differs (`Array[Str:D]` against the
                    // attribute's `Str:D`) copies it, so every read answered a
                    // fresh array and `.push`/`.append` on the result never
                    // reached the attribute (#11902).
                    && !self.types.has_container_type_metadata(&out)
                    && let Some(tc) = self.get_attr_type_constraint(cn, method)
                    && !matches!(tc.as_str(), "Mu" | "Any")
                {
                    let tc = self.attribute_reported_constraint(cn, method, &tc);
                    let (value_type, key_type) =
                        crate::runtime::types::split_object_hash_constraint(&tc);
                    let sigil = if matches!(out.view(), ValueView::Hash(_)) {
                        '%'
                    } else {
                        '@'
                    };
                    let info = crate::runtime::ContainerTypeInfo {
                        value_type: value_type.to_string(),
                        key_type: key_type.map(str::to_string),
                        declared_type: crate::native_types::native_array_declared_type(
                            sigil, value_type,
                        ),
                    };
                    return Some(Ok(self.tag_container_metadata(out, info)));
                }
                Some(Ok(out))
            }
            // A grammar cursor is minted without BUILD, so an unset declared
            // attribute reads as its uninitialised value (the type object, an
            // empty `@` / `%`), which the full dispatch builds (#9803).
            None if attributes.contains_key(crate::value::match_view::cursor_match_marker()) => {
                None
            }
            // Public accessor exists but the attribute is unset.
            None => Some(Ok(Value::NIL)),
        }
    }

    pub(super) fn exec_call_method_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        self.exec_call_method_named_op(
            code,
            MethodName::from_const(code, name_idx, quoted),
            arity,
            modifier_idx,
            arg_sources_idx,
        )
    }

    /// A method sees an object, never the `$` container it came in: the
    /// receiver of `$(Buf.new(1)).raku` / `F.new.item.raku` is the instance
    /// itself, so its own `raku`/`gist` answers (#20924). `.VAR` is the one
    /// method that asks for the container.
    // Cost: O(1).
    pub(super) fn decont_itemized_instance_receiver(
        &mut self,
        receiver_idx: usize,
        method: Symbol,
    ) {
        let inner = match self.stack[receiver_idx].view() {
            ValueView::Scalar(inner) if matches!(inner.view(), ValueView::Instance { .. }) => {
                inner.clone()
            }
            _ => return,
        };
        if !vm_receiver_classify::reflects_container(method.as_str()) {
            self.stack[receiver_idx] = inner;
        }
    }

    /// A routine receiver some other reference composed a role into (`&code
    /// does R` in a callee, ADR-11827) is called as its current composition,
    /// so the role's methods and accessors win over the built-in ones
    /// (`&a.cache` after Memoize's `memoize(&a)`).
    ///
    /// The same holds for an Array/Hash whose shared node a `does` reblessed
    /// through another holder (ADR-20967): `$s.q` after `@c does Q`.
    // Cost: O(1): a tag probe, then one atomic load for a `Sub` or one null
    // check for an aggregate node.
    pub(super) fn current_routine_receiver(&mut self, receiver_idx: usize) {
        let receiver = &self.stack[receiver_idx];
        let current = if receiver.is_sub_value() {
            Self::routine_current_view(receiver)
        } else {
            // A closure's captured `$v` hands back the variable's cell: the
            // node it holds is the receiver (#21224).
            aggregate_receiver_view(receiver)
        };
        if let Some(current) = current {
            self.stack[receiver_idx] = current;
        }
    }

    /// A `.^meta` call on an Array/Hash whose shared node a `does` reblessed
    /// through another holder asks the composed type (`$s.^name` is
    /// `Array+{Q}` after `@c does Q`, ADR-20967).
    // Cost: O(1) for a plain node; O(l) otherwise, l = composition layers.
    pub(super) fn current_aggregate_receiver(&mut self, receiver_idx: usize) {
        if let Some(current) = aggregate_receiver_view(&self.stack[receiver_idx]) {
            self.stack[receiver_idx] = current;
        }
    }

    /// The receiver of a call with a modifier, as its current composition:
    /// `@c.?tag`, `@c.+tag` and `@c.*tag` find the methods of a role `does`
    /// composed onto `@c`, as `@c.tag` does (#23086).
    // Cost: O(1) for a plain receiver; O(l) otherwise, l = composition layers.
    pub(super) fn current_modified_call_receiver(
        &mut self,
        code: &CompiledCode,
        modifier_idx: u32,
        receiver_idx: usize,
    ) {
        if crate::vm::vm_value_helpers::const_str(code, modifier_idx) == "^" {
            self.current_aggregate_receiver(receiver_idx);
        } else {
            self.current_routine_receiver(receiver_idx);
        }
    }

    /// The `CallMethod` body for a method name that is already resolved:
    /// a constant for `CallMethod` itself, the run-time spelling for
    /// `CallMethodDynamic` (which owns only the name resolution, #9454).
    /// Stack: `[.., target, args...]`.
    pub(super) fn exec_call_method_named_op(
        &mut self,
        code: &CompiledCode,
        name: MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        // A grammar rule another thread declared is a method here too.
        self.sync_world_tokens();
        let name = self.perl_as_raku_name(name, modifier_idx, arity);
        let quoted = name.quoted;
        if modifier_idx.is_none()
            && let Some(receiver_idx) = self.stack.len().checked_sub(arity as usize + 1)
        {
            self.pun_memoized_parametric_receiver(receiver_idx, name.sym);
            self.current_routine_receiver(receiver_idx);
            self.decont_itemized_instance_receiver(receiver_idx, name.sym);
            self.object_endpoint_range_receiver(receiver_idx, name.sym)?;
        } else if let Some(idx) = modifier_idx
            && let Some(receiver_idx) = self.stack.len().checked_sub(arity as usize + 1)
        {
            self.current_modified_call_receiver(code, idx, receiver_idx);
        }
        // ADR-0067's subscript-receiver producer: when the receiver on the stack
        // is already a container (`IndexInvocantRef` put it there), arm slice
        // 3b's arrival channel around this dispatch so a callee that binds its
        // invocant raw writes through the *element*. The receiver is
        // decontainerized inside the impl either way, so a callee that does not
        // bind raw sees exactly what it sees today.
        //
        // The pre-gate is spelled out here rather than left to the callee so a
        // program that declares no raw-invocant method never even resolves the
        // method name: this runs on every `CallMethod` in the program.
        // A modified call (`.?m`, `.+m`, ...) keeps the program-wide gate, since
        // the name it dispatches is the modifier's rewrite of this one.
        let raw_possible = if modifier_idx.is_some() {
            crate::runtime::raw_invocant::any_raw_invocant_method_possible()
        } else {
            crate::runtime::raw_invocant::raw_invocant_method_possible_for(name.sym)
        };
        let armed_raw_invocant = if raw_possible
            && let Some(receiver_idx) = self.stack.len().checked_sub(arity as usize + 1)
        {
            self.arm_raw_invocant_arrival_from_receiver(
                receiver_idx,
                receiver_idx + 1,
                &crate::vm::vm_call_helpers::rewrite_method_name_cow(
                    name.raw,
                    modifier_idx.map(|idx| crate::vm::vm_value_helpers::const_str(code, idx)),
                ),
            )
        } else {
            false
        };
        let result =
            self.exec_call_method_op_impl(code, name, arity, modifier_idx, quoted, arg_sources_idx);
        self.dispatch
            .disarm_raw_invocant_arrival(armed_raw_invocant);
        // The pending arg-source names/slots are scoped to THIS dispatch: a
        // callee signature bind consumes them, but a native/builtin dispatch
        // never binds and would leave them behind. A later bind with no
        // interleaving call opcode (e.g. the next chunk call of a Rust-driven
        // `.map` loop) would then re-resolve its sigilless params from the
        // leftover names against stale env keys (S32-hash/multislice-6e.t:
        // `-> \k, \v { Pair.new(k,v) }` repeated the first chunk). Clear on
        // every exit, mirroring the CallFunc/CallOnCodeVar set-then-clear pair.
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.call_arg_source_slots.clear();
        result
    }

    fn exec_call_method_op_impl(
        &mut self,
        code: &CompiledCode,
        name: MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        crate::vm::vm_stats::record_method_dispatch();
        // `$o.A::m(...)` replaying its recorded resolution.
        if let Some(result) =
            self.try_qualified_method_lane(code, name, arity, modifier_idx, quoted, arg_sources_idx)
        {
            self.stack.push(result?);
            return Ok(());
        }
        let receiver_class = match self.stack.last().map(Value::view) {
            Some(ValueView::Instance { class_name, .. }) => Some(class_name),
            _ => None,
        };
        if let Some(result) =
            self.try_early_accessor_lane(name.sym, arity, modifier_idx, quoted, arg_sources_idx)
        {
            let value = result?;
            // A plain read the accessor lane can replay for this site
            // (`vm_method_site_ic`): the lane is filled from this answer.
            if let Some(class_name) = receiver_class
                && self.caches.method_site_ic_site.is_some()
            {
                self.install_method_site_ic(
                    class_name,
                    name.sym,
                    0,
                    super::vm_method_site_ic::MethodSiteIcAction::Accessor(None),
                );
            }
            self.stack.push(value);
            return Ok(());
        }
        // `Pair.new(k, v)` on the built-in `Pair` (`vm_pair_new_lane`).
        if let Some(result) = self.try_pair_new_lane(
            name.sym,
            arity,
            modifier_idx.is_some(),
            quoted,
            arg_sources_idx,
        ) {
            return result;
        }
        // `.elems` / `.end` on an array or hash the previous expression
        // produced (`$node.children.elems`), or its `.head` / `.tail`: see
        // `try_array_count_lane`.
        if arity == 0
            && modifier_idx.is_none()
            && !quoted
            && arg_sources_idx.is_none()
            && !self.accessor_ref().get()
            && let Some(result) = self.try_array_count_lane(name.raw, name.sym)
        {
            self.dispatch.call_arg_source_slots.clear();
            self.dispatch.set_pending_call_arg_sources(None);
            self.stack.pop();
            self.stack.push(result?);
            return Ok(());
        }
        // `.push` and kin, or an element view (`.kv`, `.values`), on an
        // array or hash the previous expression produced: see
        // `vm_collection_append_lane` and `vm_collection_view_lane`.
        if let Some(result) =
            self.try_collection_call_lane(code, name, arity, modifier_idx, quoted, arg_sources_idx)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // `.parse` / `.subparse` on a grammar (`vm_grammar_parse_site`).
        if let Some(result) = self.try_grammar_parse_site(
            code,
            name.raw,
            arity,
            modifier_idx,
            quoted,
            arg_sources_idx,
        ) {
            return result;
        }
        // A recorded argument-less `.?name` miss (#17987). Only while no
        // accessor-ref marker is pending: this dispatch would consume it.
        if !self.accessor_ref().get()
            && self.try_maybe_call_miss_lane(code, name.sym, arity, modifier_idx)
        {
            return Ok(());
        }
        // A call `Nil` absorbs (`vm_nil_absorb_lane`).
        if self.try_nil_absorb_lane(name, arity, modifier_idx, quoted, arg_sources_idx)? {
            return Ok(());
        }
        // `CArray[T].new()` (ADR-22471 amendment 1, D6).
        if arity == 0
            && modifier_idx.is_none()
            && !quoted
            && name.sym == crate::sym!("new")
            && let Some(receiver) = self.stack.last()
            && matches!(receiver.view(), ValueView::Mixin(..))
            && let Some(result) = self.try_carray_new_intrinsic(&receiver.clone())
        {
            let value = result?;
            self.stack.pop();
            self.stack.push(value);
            return Ok(());
        }
        // `$c.elems` on a `CArray` (ADR-22471 amendment 2, D7).
        if let Some(result) =
            self.try_carray_elems_site(name.sym, arity, modifier_idx.is_some(), quoted)
        {
            return result;
        }
        // `.Str` on a plain Str / Int (`vm_str_coercion_lane`).
        if let Some(result) =
            self.try_str_coercion_lane(name.sym, arity, modifier_idx, quoted, None)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // A reading metamethod of a plain `Attribute` (`vm_attribute_meta_lane`).
        if let Some(result) = self.try_attribute_meta_lane(
            code,
            name.raw,
            name.sym,
            arity,
            modifier_idx.is_none() && !quoted,
            arg_sources_idx,
        ) {
            self.stack.push(result?);
            return Ok(());
        }
        // `Mu.clone` on a user-class instance (`vm_clone_lane`).
        if let Some(result) = self.try_clone_call_lane(name.sym, arity, modifier_idx, quoted) {
            self.stack.push(result?);
            return Ok(());
        }
        // `Mu.take` on a user-class instance (`vm_take_method_lane`).
        if let Some(result) =
            self.try_take_method_lane(name.raw, arity, modifier_idx, quoted, arg_sources_idx)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // `.^name` on an ordinary user class (#17552).
        if let Some(result) =
            self.try_caret_name_lane(code, name.raw, arity, modifier_idx, quoted, arg_sources_idx)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // `.^can(NAME)` on an ordinary user class (#17552).
        if let Some(result) = self.try_caret_can_lane(code, name.raw, arity, modifier_idx, quoted) {
            self.stack.push(result?);
            return Ok(());
        }
        // `.^m` on a class with a user metaclass that declares `m`.
        if let Some(result) = self.try_custom_how_caret_lane(
            code,
            name.raw,
            arity,
            modifier_idx,
            quoted,
            arg_sources_idx,
        ) {
            self.stack.push(result?);
            return Ok(());
        }
        let _region = crate::profile::enter(crate::profile::Region::MethodDispatch);
        // Consume (and unconditionally clear) the accessor-ref marker: it is
        // emitted immediately before this opcode and scoped to this one dispatch.
        let want_ref = self.accessor_ref().take();
        let decoded_sources = self.decode_arg_sources(code, arg_sources_idx);
        let method_raw = name.raw;
        let modifier = modifier_idx.map(|idx| crate::vm::vm_value_helpers::const_str(code, idx));
        // The unmodified name comes from the per-chunk constant-symbol table;
        // a `.!`/`.^` spelling is remembered per name, so no call pays a
        // `format!` or a re-intern.
        let method_sym = crate::vm::vm_call_helpers::modified_method_sym(modifier, name.sym);
        let method: &str = if modifier.is_some() {
            method_sym.as_str()
        } else {
            method_raw
        };
        let arity = arity as usize;
        if self.stack.len() < arity + 1 {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in CallMethod",
            ));
        }
        let start = self.stack.len() - arity;
        let raw_args: Vec<Value> = self.stack.drain(start..).collect();
        // ADR-0054 S3: spread only the positions the caller wrote as `|EXPR`
        // -- decided by call-site syntax, not by a value merely evaluating to
        // a Slip (`.method(@a.Slip)` stays one argument).
        let (args, arg_sources) = crate::vm::vm_call_helpers::spread_call_args_by_syntax(
            code,
            raw_args,
            arg_sources_idx,
            decoded_sources,
        );
        let mut args = crate::vm::vm_call_helpers::hllize_call_args(args);
        let bind_source = arg_sources
            .as_ref()
            .and_then(|sources| sources.get(1))
            .and_then(|source| source.as_deref())
            .filter(|source| !source.contains('\0'))
            .map(str::to_string);
        self.dispatch.set_pending_call_arg_sources(arg_sources);
        self.note_native_method_args(&name, arity);
        let target = self.stack.pop().ok_or_else(|| {
            RuntimeError::new("Interpreter stack underflow in CallMethod target".to_string())
        })?;
        let target = self
            .types
            .mixin_lazy_inner(&target, method)
            .unwrap_or(target);
        self.prepare_attribute_set_value_arg(code, &target, method_sym, &mut args);
        // Reify/consume a deferred Seq (ADR-0034 §2.3) — including an
        // `IO::Handle.lines`/`.words` source (formerly the separate
        // `LazyIoLines` special case). Introspection must not consume the
        // underlying handle: asking for its type is side-effect free.
        // `.flat` on a gather flattens it as it is pulled (ADR-11678).
        if let Some(result) = self.gather_flat_method(&target, method, &args) {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "gather-flat");
            self.stack.push(result?);
            return Ok(());
        }
        if let Some(slip) = self.lazy_slip_coercion(&target, method, args.len())? {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "lazy-slip");
            self.stack.push(slip);
            return Ok(());
        }
        let target = Self::lazy_slip_receiver(target, method);
        let target = Self::shaped_iteration_receiver(target, method);
        if let Some(n) = crate::vm::vm_seq_count_only::unread_seq_elems(&target, method, &args) {
            self.stack.push(n);
            return Ok(());
        }
        if let Some(found) = self.first_over_map_grep_seq(&target, method, &args)? {
            self.stack.push(found);
            return Ok(());
        }
        let target = match self.take_seq_prefix(&target, method, &args)? {
            Some(prefix) if Self::is_lazy_head_result(&prefix, method, &args) => {
                self.stack.push(prefix);
                return Ok(());
            }
            Some(prefix) => prefix,
            None => target,
        };
        let target = self.consume_seq_for_call(target, method, &mut args, false)?;
        // A plain gather argument of a built-in method is read the way
        // Rakudo's method reads it (ADR-11678 §8.3).
        let mut args = self.method_gather_args(&target, method, args)?;
        self.coerce_assoc_key_arg(&target, method, &mut args)?;
        if modifier_idx.is_none()
            && let Some(deeper) = crate::vm::vm_receiver_classify::classify_deferred_key_call(
                &target, method_sym, &args,
            )
        {
            self.stack.push(deeper);
            return Ok(());
        }
        // A raw `VMArray`/`VMHash` has no methods (ADR-12666).
        if crate::runtime::boot_collection::is_boot_collection_invocant(&target)
            && let Some(result) =
                crate::runtime::boot_collection::vm_collection_method(&target, method)
        {
            self.stack.push(result?);
            return Ok(());
        }
        if let Some(result) = self.iteration_buffer_view_method(&target, method, &args) {
            self.stack.push(result?);
            return Ok(());
        }
        // A `does Sequence` class with its own `iterator`: see
        // `vm_sequence_role_delegate.rs`.
        if let Some(result) = self.try_sequence_role_delegate(&target, method_sym, &args) {
            crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "native");
            self.stack.push(result?);
            return Ok(());
        }
        // A user `method ^find_method` answers every call on its type
        // (`find_method_intercept`). `.+`/`.*` keep the candidate walk.
        if matches!(modifier, None | Some("?"))
            && let Some(result) = self.try_user_find_method_dispatch(&target, method, &args)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // `Str.^find_method('uc').wrap(...)`: a wrapped method of a built-in
        // class (#11314). O(1) when nothing in the program is wrapped.
        if matches!(modifier, None | Some("?"))
            && self.types.has_any_wrap_chains()
            && let Some(result) = self.try_builtin_value_method_wrap(&target, method_sym, &args)
        {
            self.stack.push(result?);
            return Ok(());
        }
        if let Some(value) = self.try_pair_value_ref_call(
            &target,
            method_sym,
            want_ref,
            args.len(),
            modifier,
            quoted,
        ) {
            self.stack.push(value);
            return Ok(());
        }
        if want_ref && let Some(element) = self.element_reference_call(&target, method, &args) {
            self.stack.push(element);
            return Ok(());
        }
        if want_ref
            && matches!(modifier, None | Some("?"))
            && let Some(element) = self.element_container_call(&target, method_sym, &args)
        {
            self.stack.push(element?);
            return Ok(());
        }
        crate::vm::vm_render_guards::metarole_render_failure(method, &target)?;
        if super::vm_render_guards::renders_itemized_raku(method, &target)
            && let Some(rendered) = self.raku_repr_with_dispatch(&target)?
        {
            self.stack.push(Value::str(rendered));
            return Ok(());
        }
        // A frame-bound built-in (ADR-21132 D1): the row's frame path reads
        // this frame (`Lock.protect` runs a block literal of it inline).
        if let Some(result) = self.try_frame_row(
            "callmethod",
            code,
            bind_source.as_deref(),
            method_sym,
            &target,
            &args,
        ) {
            self.stack.push(result?);
            return Ok(());
        }

        // `.VAR` of a first-class element cell must preserve the fact that the
        // cell was reflected. A bare `ContainerRef` is otherwise transparent to
        // dispatch, and returning it unchanged made a later `.WHAT`/`.^name`
        // indistinguishable from an aliased value. Keep the same cell identity
        // in a distinct view value instead.
        if vm_receiver_classify::reflects_container(method)
            && args.is_empty()
            && let ValueView::ContainerRef(cell) = target.view()
        {
            self.stack.push(Value::container_view(cell.clone()));
            return Ok(());
        }
        // A reflected cell (`$x.VAR`) is a `Scalar`: its own methods (`.of`,
        // `.name`) are `Scalar`'s rows, which answer before the cell is
        // classified away below (receiver classification, ADR-21132 D5).
        if let ValueView::ContainerView(_) = target.view()
            && let Some(result) = crate::builtins::method_table::invoke_owner(
                self,
                &["Scalar"],
                method,
                &args,
                || target.clone(),
            )
        {
            self.stack.push(result?);
            return Ok(());
        }
        // A method invocant that is a first-class element container
        // (`ContainerRef`, e.g. a `.grep` rw alias / `:=`-bound slot extracted via
        // `.head`/`.first`) is transparent to method dispatch — decontainerize it
        // so the method runs on the inner value (Raku container semantics). `.VAR`
        // is the one introspection method that wants the container itself, and
        // `WHAT` / `^name` right after a `.VAR` report the container type (raku:
        // `$obj.attr.VAR.^name` is "Scalar", not the inner value's type).
        //
        // `WHAT` is deliberately NOT in that set: raku decontainerizes it, so a
        // `Scalar`-containered `Int` answers `(Int)`, and only `.VAR.^name`
        // answers `Scalar`. Claiming `Scalar` for a bare `.WHAT` was invisible
        // while `ContainerRef` receivers were rare, but ADR-0036 slice 3 and
        // ADR-0045 slice 4 hand elements out in bulk — `@a.pairs[0].value.WHAT`
        // would have started answering `Scalar` where it answers `Int` today.
        //
        // A raw ContainerRef arriving directly from an lvalue return remains
        // transparent, including for introspection methods. Only the distinct
        // `.VAR` view above reflects its Scalar container identity.
        // ADR-13823: a vivifying method's receiver that is an element location
        // (`@a[2].push`, `%h<k>.ASSIGN-KEY`) is remembered before it is
        // decontainerized, so an `Any:U` row can store the fresh container
        // through it.
        // A method that replaces its receiver's value (`subst-mutate`) keeps
        // the location the same way, to store the new value through it.
        let receiver_cell = ((crate::builtins::method_table::vivifies_undefined_receiver(method)
            || crate::builtins::method_table::writes_receiver_value(method))
            && matches!(
                target.view(),
                ValueView::ContainerRef(_) | ValueView::HashEntryRef { .. }
            ))
        .then(|| target.clone());
        // The deferred token of a missing element is vivified by
        // `hash_entry_invocant`, which stores without the element's type check;
        // the check a cell store makes belongs here (`my Int @z; @z[0].push(1)`
        // refuses the Array). A typed-container element constraint is handled by
        // the subscript producer, which stores the typed container itself.
        if let Some(cell) = &receiver_cell
            && crate::builtins::method_table::vivifies_undefined_receiver(method)
            && let Some((ty, sigil)) = cell
                .hash_entry_locate()
                .and_then(|t| t.element_constraint())
            && !ty.starts_with("Array[")
            && !ty.starts_with("Hash[")
            && {
                let current = cell.deref_container();
                match current.view() {
                    ValueView::Nil => true,
                    ValueView::Package(p) => !self.has_user_method(p.as_str(), method),
                    _ => false,
                }
            }
        {
            let fresh = if crate::builtins::method_table::vivifies_as_hash(method) {
                Value::hash(crate::value::ValueMap::default())
            } else {
                Value::real_array(Vec::new())
            };
            if !self.declared_type_accepts(&ty, &fresh)? {
                return Err(self.type_check_assignment_failure(sigil, &ty, &fresh));
            }
        }
        // Receiver classification (ADR-21132 D5): which value the call is
        // made on, a container or the value it holds.
        let target = self.classify_call_receiver(method, target, &args);
        // ADR-0040 §9.2: a renderer resolves its receiver's `Proxy` elements
        // before rendering, because Rakudo renders a container by calling
        // `.gist`/`.Str`/`.raku` on each element and a method call deconts its
        // invocant. The interpreter-entry twin of this guard lives in
        // `call_method_with_values_inner`; both are needed for the same reason
        // `delegates_to_array_storage` is duplicated — a `.gist` spelled as a
        // literal method call never reaches the interpreter entry.
        //
        // The name test comes first and is a `matches!` over a `&str`, so the
        // element scan only runs for a call that is about to walk every element
        // anyway.
        let target = Self::gist_receiver(method, target);
        let target = if Self::renders_receiver_elements(method) && Self::holds_nested_proxy(&target)
        {
            loan_env!(self, resolve_proxies_in_value(&target))?
        } else {
            target
        };
        // A Junction argument's autothreading is decided by the receiver's
        // candidates, so a Proxy receiver is FETCHed first (once, as the read
        // below would): `$p.w(1|2)` on a Proxy whose value declares
        // `multi method w(Junction $j)` binds the junction whole, as in Rakudo.
        let target = if args.iter().any(Value::is_junction_value)
            && proxy_receiver_fetches(&target, method)
        {
            self.auto_fetch_proxy(&target)?
        } else {
            target
        };
        // The dispatch protocol steps (junction autothreading, `Failure`,
        // `Nil`) run before any method is chosen (ADR-21132 D2).
        if let Some(answer) = self.dispatch_protocol_steps(
            crate::vm::vm_dispatch_protocol::ProtocolEntry::CallMethod(code),
            &crate::vm::vm_dispatch_protocol::ProtocolCall {
                target: &target,
                method,
                method_sym,
                args: &args,
                modifier,
            },
        )? {
            self.stack.push(answer);
            return Ok(());
        }
        // `.hash` / `.Hash` on a bare positional list (`(Int, 1).hash`, and the
        // `%(...)` literal, which compiles to `MakeArray(...).hash`) builds a
        // plain Hash from the flattened elements. A bare type-object key
        // stringifies to "" with the Rakudo "uninitialized value in string
        // context" warning; the native `.hash` fast path cannot warn (no
        // interpreter), so route list invocants through the interpreter-aware
        // builder here. Set/Bag/Mix/Instance/type-object invocants keep their
        // native `.hash` semantics.
        // `proto method` body dispatch (see try_proto_method_body). `.*` and
        // `.+` run the proto of each class they visit themselves.
        if !matches!(modifier, Some("*" | "+"))
            && let Some(result) = self.try_proto_method_body(&target, method, &args)
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "proto");
            let v = result?;
            // Drain captured-outer writeback recorded by the dispatched multi
            // candidate body (e.g. `multi method l(%t,*@l){ $r ~= '%'; ... }`
            // mutating a caller lexical `$r`). The proto path short-circuits
            // before the normal CallMethod tail, so without this the candidate's
            // by-name write reaches env but never refreshes the caller slot. The
            // pending lists are empty in default builds (the snapshot is gated on
            // cell_boxing_active), so this is a no-op there.
            self.apply_pending_rw_writeback(code);
            self.stack.push(v);
            return Ok(());
        }
        // A `:D:`-invocant built-in method on a type object (`X::NYI.throw`,
        // `IO::Path.e`) is X::Parameter::InvalidConcreteness, not "no such method".
        if let Some(err) = self.type_object_concreteness_error(method, &args, &target) {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethod",
                "io-path-concreteness",
            );
            return Err(err);
        }
        // Autovivify a typed array element when a mutating array method is called
        // on its (undefined) type object, e.g. `my Array of Int @x; @x[0].push(3)`
        // reads `@x[0]` as the `Array[Int]` type object — pushing builds a fresh
        // typed `Array[Int]` whose elements are type-checked (so a later
        // `@x[0].push('foo')` still dies), and the result is written back to the slot.
        if crate::builtins::method_table::appends_elements(method)
            && target.is_package_value()
            && let ValueView::Package(type_name) = target.view()
            && let Some(result) = self.autoviv_typed_array_push(type_name.as_str(), &args)?
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethod",
                "autoviv-typed-array",
            );
            self.stack.push(result);
            return Ok(());
        }
        // Fast path: 0-arg attribute accessor on Instance (e.g. $obj.x). This is
        // a pure read that touches no env, so it runs safely under a scoped
        // overlay env (the common `$.attr` read inside a scoped method body).
        if let Some(val) = self.try_fast_accessor_read(
            &target,
            method_sym,
            &args,
            modifier_idx.is_some(),
            want_ref,
        ) {
            // Pure attribute read: touches no env (see comment above), so it does
            // not dirty the caller's locals (Slice 6.3 — removes the per-accessor
            // env->locals pull that dominated method-heavy code like bench-class).
            crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "accessor");
            self.stack.push(val?);
            return Ok(());
        }
        // A `.wrap`ped accessor declines the fast path above (its wrappers must
        // run); when a container was asked for, run the chain with the
        // container request carried to its terminal accessor.
        if want_ref
            && args.is_empty()
            && let Some(result) = self.try_wrapped_accessor_container(&target, method)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // A pure native method on an immutable scalar receiver touches no env,
        // so -- like the accessor read above -- it is answered before the
        // flatten below. This is the `CallMethodMut` gate (#7554) applied to the
        // plain opcode: `(...).sqrt` inside a method body is a `CallMethod`, and
        // it was paying a whole-scope env clone per call (#7563). See
        // `try_env_pure_scalar_native_dispatch` for why nothing between here and
        // the native probe needs the flat view for such a receiver.
        if let Some(result) = self.try_env_pure_scalar_native_dispatch(
            "callmethod",
            &target,
            method,
            method_sym,
            &args,
            modifier,
            quoted,
        ) {
            self.stack.push(result?);
            // The tail this early return replaces: `mark_dirty` is false for a
            // pure dispatch (its body is empty anyway) and `hyper_race_wrap` is
            // not yet set, so the drain is all that is left of it.
            self.drain_and_reconcile_after_cached_call(code);
            return Ok(());
        }
        // Full method dispatch runs on the frame's env as it is, scoped or not:
        // a closure built from it captures up to its frame root
        // (`layered_capture`), and the callee chains its own frame over it
        // (#12882).

        // A declaration of the program that takes the call from the built-in
        // row, `.VAR`, or a carried-state owner sends it to the interpreter's
        // resolution (ADR-11276 §2.3, ADR-21132 D5).
        let mut skip_native = self.call_skips_rows(&target, method_sym, &args)?;
        // Auto-FETCH Proxy containers for reads, including `.WHAT`: type
        // introspection describes the fetched value, not the Proxy container.
        // Skip auto-FETCH for Proxy subclass attribute access and decontainerized proxies
        let target = if proxy_receiver_fetches(&target, method) {
            {
                let mut fetched = self.auto_fetch_proxy(&target)?;
                // What the Proxy FETCHed may itself hold Proxy elements (an
                // array built with `@bound[$n++] := proxy`): a renderer reads
                // them through their containers.
                if crate::runtime::Interpreter::renders_receiver_elements(method)
                    && crate::runtime::Interpreter::holds_nested_proxy(&fetched)
                {
                    // A Proxy hands its value back itemized (`$[..]`).
                    fetched = Value::scalar(self.resolve_proxies_in_value(&fetched)?);
                }
                // The shadow query above saw the Proxy, not the value it
                // holds: a user method of the fetched value's class (a
                // `Blob`-doing class's own `Str`) takes the call from the
                // built-in row exactly as it does without the Proxy.
                if !skip_native {
                    skip_native = self.user_shadows_builtin(&fetched, method_sym, &args)?;
                }
                fetched
            }
        } else {
            target
        };
        let args = if skip_native {
            args
        } else {
            self.counts_read_ahead(&target, method_sym, args)?
        };
        // An `Array` with a lazy tail reads its elements through its lazy
        // view, and answers identity questions itself (ADR-19760 §6).
        let receiver = target.clone();
        let target = self.lazy_tail_mut_receiver(target, method, &args)?;
        // A lazy receiver's pull answers first: the placeholders of
        // `gist`/`Str`/`raku`, `cache`, `values`, and the refusals of the
        // counting methods (the lazy step, ADR-13891).
        if !target.is_lazy_match_value()
            && let ValueView::LazyList(ll) = target.view()
            && let Some(answer) = self.lazy_receiver_pull(
                crate::vm::vm_array_lazy_tail::lazy_step_receiver(&receiver, &target),
                &ll,
                method,
                &args,
            )
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "lazy-pull");
            self.stack.push(answer?);
            return Ok(());
        }
        // Force gather-sourced LazyList before method dispatch for methods that need
        // element access. This must happen before the native method fast path, because
        // builtins don't have access to the interpreter for forcing.
        // Non-gather LazyLists (e.g. from infinite ranges) are NOT forced here — they
        // go through builtins which may return Failure for methods like .elems.
        // Exception: .List and .values on coroutine-equipped gathers preserve laziness.
        // A streaming method (`skip`, `rotor`, `pairs`, ...) on a receiver
        // that may not end: a lazy stage over it instead of forcing the
        // (possibly infinite) source (ADR-13891 §4).
        if let Some(stage) = self.lazy_stream(&target, method, &args)? {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "lazy-stream");
            self.stack.push(stage);
            return Ok(());
        }
        let target = if !target.is_lazy_match_value()
            && let ValueView::LazyList(ll) = target.view()
            && let Some(env_policy) =
                crate::vm::vm_helpers_lazy::lazy_lane_reification(&ll, &target, method)
        {
            let saved_env = self.env().clone();
            // `.head(n)` only needs the first `n` elements: pull them lazily so
            // an infinite gather does not hang.
            let items = match crate::vm::vm_helpers_lazy::gather_head_bound(method, &args) {
                Some(n) => self.lazy_prefix_as_pulled(&ll, n)?,
                // A strict force of an infinite list (lazy pipeline / infinite
                // sequence / closure spec) cannot terminate: raise
                // X::Cannot::Lazy with this method's name. A finite pipe (gather/
                // finite source) is forceable, so it falls through to the force.
                None if (ll.lazy_pipe.is_some() || ll.is_infinite_spec())
                    && !ll.pipe_bottoms_out_finite() =>
                {
                    return Err(
                        crate::builtins::method_table::lazy_refusal_error(method, &target)
                            .unwrap_or_else(|| {
                                crate::builtins::method_table::lazy_refusal::for_method(
                                    method, &target,
                                )
                            }),
                    );
                }
                // A list that ends, but is still `.is-lazy`, is refused too.
                None => match crate::builtins::method_table::lazy_refusal_error(method, &target) {
                    Some(err) => return Err(err),
                    None => self.force_lazy_list_vm(&ll)?,
                },
            };
            // Restoring the pre-force env undoes captured-variable corruption
            // from gather coroutine forcing. A lazy map/grep pipeline runs its
            // callback via `vm_call_on_value` in this Interpreter, so its side effects on
            // enclosing variables are legitimate and must persist.
            if env_policy == crate::builtins::method_table::lazy_pull::ReifyEnv::Restore
                && ll.lazy_pipe.is_none()
            {
                *self.env_mut() = saved_env;
            }
            let reified = ll.reified_value(items);
            // The Seq guard's nested read ran on the unforced list, before
            // its elements existed: a `.map` stage over a gather can produce
            // not-yet-run `.map` Seqs (`(gather {...}).map({ (1, 2).map(...) })`),
            // which a renderer or `.flat` would read as empty (#21996).
            if crate::builtins::method_table::seq_touch_call::reads_nested(&reified, method) {
                self.reify_nested_for_method(&reified, method)?;
            }
            reified
        } else {
            target
        };
        if target.is_package_value()
            && modifier_idx.is_none()
            && let Some(answer) = self.hash_type_object_append(&target, method, &args)
        {
            self.stack.push(answer?);
            return Ok(());
        }
        // HyperSeq/RaceSeq: the methods they declare are their rows
        // (ADR-11276 §9.137); every other method reads the sequence as its
        // `List`, below.
        if let Some(owners) = crate::builtins::method_table::hyper_seq_owners_of(&target)
            && let Some(result) =
                crate::builtins::method_table::invoke_owner(self, owners, method, &args, || {
                    target.clone()
                })
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "hyperseq-row");
            self.stack.push(result?);
            return Ok(());
        }
        // An Iterator protocol row uses the common native entry before the
        // general method path. The row check avoids moving unrelated methods.
        if modifier_idx.is_none()
            && !skip_native
            && crate::vm::vm_native_dispatch::native_iterator_row_available(
                &target, method_sym, &args,
            )
            && let Some(result) = self.try_native_method(&target, method_sym, &args)
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "iterator-row");
            self.stack.push(result?);
            return Ok(());
        }
        // Convert HyperSeq/RaceSeq to List for method dispatch
        self.run_hyper_stage_for(&target, method)?;
        let target = if target.is_lazy_match_value() {
            target
        } else {
            crate::builtins::method_table::hyper_seq_invocant(target, name.hyper_read_name(method))?
        };
        // `.+WHAT` / `.*WHAT` on a MOP macro is refused by the parser
        // (ADR-22082 D3); a quoted or dynamic name is an ordinary method.
        // For .* and .+ modifiers, skip the single-dispatch call and go
        // directly to the all-methods-in-MRO path to avoid double execution.
        match modifier {
            Some("+") => {
                crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "modifier-plus");
                let vals =
                    self.call_method_all_with_fallback(&target, method, &args, skip_native)?;
                self.stack.push(Value::array(vals));
            }
            Some("*") => {
                crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "modifier-star");
                match self.call_method_all_with_fallback(&target, method, &args, skip_native) {
                    Ok(vals) => self.stack.push(Value::array(vals)),
                    Err(e)
                        if crate::vm::vm_call_helpers::is_method_not_found_error(&e)
                            || e.is_invalid_qualifier_for(method) =>
                    {
                        self.stack.push(Value::array(vec![]))
                    }
                    Err(e) => return Err(e),
                }
            }
            _ => {
                // The class an argument-less `.?` miss is recorded for
                // (`vm_maybe_call_miss_lane`).
                let miss_class = (modifier == Some("?") && args.is_empty())
                    .then(|| crate::vm::vm_maybe_call_miss_lane::maybe_miss_class(&target))
                    .flatten();
                // Array-subclass instance delegation: when the Instance's class
                // inherits from Array, delegate non-mutating Array methods to the
                // backing __mutsu_array_storage attribute. A lazy Match has no
                // such storage, and viewing it would force its materialization
                // (`MatchNode::force_attrs`) on every method call on `$/`.
                if !target.is_lazy_match_value()
                    && let ValueView::Instance {
                        class_name,
                        attributes,
                        ..
                    } = target.view()
                {
                    let cn = class_name.as_str();
                    if !self.has_user_method(cn, method)
                        && !self.writes_via_class_print(cn, method)
                        && !Self::is_type_identity_method(method)
                        && attributes.contains_key(crate::symbol::wk::array_storage())
                        && self
                            .types
                            .mro_readonly(cn)
                            .iter()
                            .any(|n| Self::is_positional_base(n))
                    {
                        if let Some(own) =
                            self.positional_subclass_own_answer(&target, method, &args)
                        {
                            self.stack.push(own?);
                            return Ok(());
                        }
                        if let Some(number) = self.number_by_own_elems(&target, cn, method, &args) {
                            self.stack.push(number?);
                            return Ok(());
                        }
                        // A subclass that overrides `iterator` decides every
                        // method raku defines through the Iterable protocol, so
                        // those delegate to what the override yields rather
                        // than to the raw storage (the interpreter-entry twin
                        // in `methods_call_dispatch.rs` does the same).
                        let iteration_source =
                            self.positional_subclass_iteration_source(&target, method);
                        let raw_storage = iteration_source.is_none();
                        let storage = match iteration_source {
                            Some(source) => source?,
                            None => attributes
                                .as_map()
                                .get(crate::symbol::wk::array_storage())
                                .cloned()
                                .unwrap_or(Value::real_array(Vec::new())),
                        };
                        // The element producers hand out the backing array's own
                        // element containers, as for a plain `Array` (#19736).
                        if raw_storage
                            && let Some(produced) = self.try_positional_subclass_element_producer(
                                cn, &storage, method, &args,
                            )?
                        {
                            self.stack.push(produced);
                            return Ok(());
                        }
                        let storage = if raw_storage {
                            self.types
                                .positional_subclass_list_source(cn, &storage, method)
                                .unwrap_or(storage)
                        } else {
                            storage
                        };
                        // For mutating methods, delegate and return the result
                        // (the actual mutation is handled in the mut path)
                        if !skip_native
                            && let Some(native_result) =
                                self.try_native_method(&storage, method_sym, &args)
                        {
                            // Native method on the by-value backing storage is
                            // env-pure: no env_dirty mark needed.
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethod",
                                "native",
                            );
                            self.stack.push(native_result?);
                            return Ok(());
                        }
                        let result = self.try_compiled_method_or_interpret_sym(
                            storage,
                            method_sym,
                            args.clone(),
                        );
                        if let Ok(val) = result {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethod",
                                "user",
                            );
                            self.stack.push(val);
                            return Ok(());
                        }
                        // Fall through to normal dispatch if delegation failed
                    }
                }
                // Scalar-native-backed instance delegation (`class CM is Str
                // {}; CM('x')`): the scalar twin of the Array-subclass
                // delegation just above, for a class that inherits a
                // built-in Str/Int/Num/Rat/FatRat/Complex/Bool rather than a
                // container. See `types::native_backed_class`.
                if let Some(result) = self.try_native_backing_delegate(&target, method, &args) {
                    crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "native");
                    self.stack.push(result?);
                    return Ok(());
                }
                // Hash-subclass instance delegation (non-mut path): the
                // Associative twin of the Array-subclass delegation just
                // above. See `vm_hash_subclass_delegate.rs`.
                if !skip_native
                    && let Some(result) = self.try_hash_storage_delegate(&target, method_sym, &args)
                {
                    crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "native");
                    self.stack.push(result?);
                    return Ok(());
                }
                // The QuantHash twin — see `vm_baggy_subclass_delegate.rs`.
                if !skip_native
                    && let Some(result) =
                        self.try_baggy_storage_delegate(&target, method_sym, &args)
                {
                    crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "native");
                    self.stack.push(result?);
                    return Ok(());
                }
                // If we have a pending Proxy subclass attribute reference and this
                // is a mutating array method, delegate to the shared storage mutator
                // so the mutation is visible through the Proxy subclass.
                if !target.is_lazy_match_value()
                    && matches!(target.view(), ValueView::Array(..))
                    && self
                        .types
                        .pending_proxy_subclass_attr
                        .as_ref()
                        .is_some_and(|(_, _, addr)| *addr == Self::proxy_attr_array_addr(&target))
                    && crate::builtins::method_table::names_a_mut_row(
                        Symbol::intern(method),
                        args.len(),
                    )
                    && let Some((attrs_ref, attr_name, _)) =
                        self.types.pending_proxy_subclass_attr.take()
                {
                    crate::vm::vm_stats::record_dispatch_entry_intercept(
                        "callmethod",
                        "proxy-subclass-mutate",
                    );
                    let result =
                        self.proxy_subclass_array_mutate(&attrs_ref, &attr_name, method, &args)?;
                    self.stack.push(result);
                    return Ok(());
                }
                // A receiver-mutating built-in method on an invocant with no
                // simple variable name to write back through, e.g.
                // `$obj.bag.add('x')` or `@bags[0].remove('x')`, answered from
                // its row (ADR-11276 §9.23; `BagHash.add`/`remove` and the QuantHash
                // mutators so far: `$obj.q.grab`, `@sets[0].unset('x')`).
                // Container identity (§3): the row writes through the
                // receiver's SHARED backing node, so the holder observes it.
                if crate::builtins::method_table::mut_owners_of(&target).is_some()
                    || crate::builtins::method_table::mut_type_object_owners(&target).is_some()
                {
                    self.dispatch.method_dispatch_pure = false;
                    let mut detached = target.descalarize().clone();
                    let undefined_element = matches!(detached.view(), ValueView::Nil)
                        || matches!(detached.view(), ValueView::Package(p) if {
                            let p = p.resolve();
                            p == "Any" || p == "Mu" || p.starts_with("Array[") || p.starts_with("Hash[")
                        });
                    // A vivifying call on an undefined value that came from no
                    // variable and no element location (`f().push(1)`, a
                    // read-only accessor's value) has nowhere to keep the
                    // container it would create.
                    if undefined_element
                        && receiver_cell.is_none()
                        && modifier.is_none()
                        && crate::builtins::method_table::vivifies_undefined_receiver(method)
                    {
                        let type_name = match detached.view() {
                            ValueView::Package(p) => p.resolve().to_string(),
                            _ => "Any".to_string(),
                        };
                        return Err(RuntimeError::assignment_ro_type_object(&type_name));
                    }
                    let mut place = match &receiver_cell {
                        Some(cell)
                            if undefined_element
                                || crate::builtins::method_table::writes_receiver_value(method)
                                || method == "ASSIGN-POS"
                                    && detached.is_one_element_under_positional_subscript() =>
                        {
                            crate::builtins::method_table::ReceiverPlace::cell(cell, &detached)
                        }
                        _ => crate::builtins::method_table::ReceiverPlace::detached(&mut detached),
                    };
                    if let Some(result) = crate::builtins::method_table::invoke_mut(
                        self, &mut place, method_sym, &args,
                    ) {
                        crate::vm::vm_stats::record_dispatch_entry_intercept(
                            "callmethod",
                            "mut-row",
                        );
                        let mut result = result?;
                        if want_ref
                            && undefined_element
                            && let Some(cell) = &receiver_cell
                        {
                            result = self.vivified_element(cell, method, &args, result)?;
                        }
                        self.stack.push(result);
                        return Ok(());
                    }
                }
                // An object or a hash is its own only element.
                if method == "ASSIGN-POS" && modifier.is_none() {
                    let mut held = target.descalarize().clone();
                    let place = match &receiver_cell {
                        Some(cell) => {
                            crate::builtins::method_table::ReceiverPlace::cell(cell, &held)
                        }
                        None => crate::builtins::method_table::ReceiverPlace::detached(&mut held),
                    };
                    if let Some(result) = self.assign_to_one_item(&place, method, &args) {
                        self.stack.push(result?);
                        return Ok(());
                    }
                }
                // Slice 6.3: assume the dispatch dirties the caller env; only a
                // proven-pure compiled method path clears this (sets it true),
                // letting the opcode tail skip the env_dirty mark + per-call pull.
                self.dispatch.method_dispatch_pure = false;
                let optional_receiver = (modifier == Some("?")).then(|| target.clone());
                let saved_optional_target = std::mem::replace(
                    &mut self.dispatch.optional_call_target,
                    optional_receiver.as_ref().map(|r| (method_sym, r.clone())),
                );
                let call_result = if !skip_native {
                    if super::vm_element_producers::views_elements(method)
                        && args.is_empty()
                        && !target.is_lazy_match_value()
                        && matches!(target.view(), ValueView::Array(..) | ValueView::Hash(..))
                        && !self.native_lever_a_user_override_sym(&target, method_sym)
                        && let Some(produced) =
                            self.try_element_container_producer(&target, method, &args)?
                    {
                        // A view of an Array or Hash that is not a named
                        // variable (`$a.list.kv`, `$o.h.values`): the receiver
                        // is the very container, so the view hands out its
                        // element containers exactly as `@a.kv` / `%h.values`
                        // do (ADR-0045, #22596).
                        self.dispatch.method_dispatch_pure = true;
                        crate::vm::vm_stats::record_dispatch_entry_outcome(
                            "callmethod",
                            "element-container-producer",
                        );
                        Ok(produced)
                    } else if let Some(evaluated) =
                        self.try_str_eval_method(&target, method_sym, &args)
                    {
                        crate::vm::vm_stats::record_dispatch_entry_outcome(
                            "callmethod",
                            "str-eval",
                        );
                        evaluated
                    } else if let Some(native_result) =
                        self.try_native_method(&target, method_sym, &args)
                    {
                        // Native method on a by-value (read) target: env-pure.
                        self.dispatch.method_dispatch_pure = true;
                        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "native");
                        native_result
                    } else {
                        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "user");
                        self.try_compiled_method_or_interpret_sym(target, method_sym, args)
                    }
                } else {
                    crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "user");
                    self.try_compiled_method_or_interpret_sym(target, method_sym, args)
                };
                // Slice 6.3: mark env dirty only when the dispatch was not a
                // proven-pure compiled method call.
                let mark_dirty = !self.dispatch.method_dispatch_pure;
                self.dispatch.optional_call_target = saved_optional_target;
                match modifier {
                    Some("?") => match call_result {
                        Ok(val) => {
                            self.stack.push(val);
                            if mark_dirty {}
                        }
                        Err(e)
                            if optional_receiver.as_ref().is_some_and(|receiver| {
                                self.optional_call_missed_receiver(&e, method, receiver)
                            }) =>
                        {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethod",
                                "notfound",
                            );
                            if let Some(class) = miss_class {
                                self.note_maybe_call_miss(class, method, method_sym, &e);
                            }
                            self.stack.push(Value::NIL);
                            if mark_dirty {}
                        }
                        Err(e) => return Err(e),
                    },
                    _ => {
                        if let Err(e) = &call_result
                            && crate::vm::vm_call_helpers::is_method_not_found_error(e)
                        {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethod",
                                "notfound",
                            );
                        }
                        self.stack.push(call_result?);
                        if mark_dirty {}
                    }
                }
                // Slice F: reconcile the caller's local slots from env after a
                // method call that dirtied env, so any captured-outer lexical the
                // call mutated by name (a `submethod BUILD`/`TWEAK` during `.new`,
                // a `.map`/`.grep`/`.sort` block, a `.gist`/`.Str` closure run by
                // `say`/`note`, ...) is coherent without the blanket reverse
                // `sync_locals_from_env` pull. Gated on `env_dirty` — exactly when
                // the barrier would have pulled — so this is byte-identical to the
                // barrier under reverse-sync ON; a pure method call (env not
                // dirtied) pays nothing.
                //
                // Slice 1b: a nested-declared method dispatched through the
                // interpreter (`call_sub_value`) records the captured-outer scalars
                // it changed in `pending_rw_writeback_sources`; drain them straight
                // to the caller's local slots (precise, reverse-sync-independent)
                // before the env_dirty-gated blanket reconcile.
                self.drain_and_reconcile_after_cached_call(code);
            }
        }
        Ok(())
    }
}

/// Whether a method call reads its receiver through the Proxy: a live
/// (not decontainerized) Proxy, for a method that is not answered by the
/// container itself and is not an attribute of a Proxy subclass.
/// Cost: O(1) (one attribute-map probe).
pub(super) fn proxy_receiver_fetches(target: &Value, method: &str) -> bool {
    if target.is_lazy_match_value() {
        return false;
    }
    let ValueView::Proxy {
        subclass,
        decontainerized,
        ..
    } = target.view()
    else {
        return false;
    };
    if decontainerized || vm_receiver_classify::answers_without_fetch(method) {
        return false;
    }
    !subclass
        .as_ref()
        .is_some_and(|(_, attrs)| attrs.as_map().contains_key(method))
}

/// The value a method runs on when its invocant is a deferred hash-entry
/// token (`sub f($k) is rw { %h{$k} }; f('x').push: 5`, or a variable
/// `:=`-bound to such a token). The entry's current value, except that the
/// push family autovivifies a MISSING entry: Raku's `Any:U` autovivification
/// stores a fresh Array into it, so the token is written through first and
/// the stored node is returned, which the method then mutates in place (a
/// deferred token itself still reads `Any` after an independent write: it
/// is not retro-bound).
// Cost: O(1) for a one-step path, O(p) in the path length p when it writes.
pub(super) fn hash_entry_invocant(method: &str, target: &Value) -> Value {
    if crate::builtins::method_table::appends_elements(method) {
        // An earlier push through the same token already stored its Array.
        let stored = target.hash_entry_locate().and_then(|t| t.peek());
        let current = match &stored {
            Some(stored) => stored.deref_container().descalarize().clone(),
            None => target.hash_entry_read(),
        };
        let missing = current.is_nil()
            || matches!(current.view(), ValueView::Package(p) if {
                !matches!(
                    p.as_str().split('[').next().unwrap_or(""),
                    "List" | "Seq" | "Slip" | "Range" | "Hash" | "Map" | "Buf" | "Blob"
                )
            });
        if !missing && stored.is_some() {
            return current;
        }
        if missing {
            target.hash_entry_write(Value::real_array(Vec::new()));
            if let Some(stored) = target.hash_entry_locate().and_then(|t| t.peek()) {
                return stored.deref_container().descalarize().clone();
            }
        }
    }
    target.deref_container()
}

/// [`crate::runtime::Interpreter::aggregate_current_view`] of a method receiver, also through
/// the cell a closure's captured `$v` hands back: the node it holds is the
/// receiver (#21224).
// Cost: O(1) for a plain node; O(l) otherwise, l = composition layers.
fn aggregate_receiver_view(receiver: &Value) -> Option<Value> {
    crate::runtime::Interpreter::aggregate_current_view(receiver).or_else(|| {
        match receiver.view() {
            ValueView::ContainerRef(_) | ValueView::Scalar(_) => {
                crate::runtime::Interpreter::aggregate_current_view(
                    receiver.deref_container().descalarize(),
                )
            }
            _ => None,
        }
    })
}

/// A method name resolved for dispatch: its spelling and its interned symbol.
/// The static call opcodes build it from their constant (`from_const`, no
/// re-intern); the dynamic ones from the run-time name value, once per call.
#[derive(Clone, Copy)]
pub(super) struct MethodName<'a> {
    pub(super) raw: &'a str,
    pub(super) sym: crate::symbol::Symbol,
    /// Spelled as a string (`."name"()`, or any run-time name), so a MOP
    /// pseudo-method name (`WHAT`, `DEFINITE`, ...) is an ordinary method
    /// rather than a macro.
    pub(super) quoted: bool,
    /// The arguments the call site knows to be native values
    /// (`CompiledCode::native_method_args`).
    pub(super) native_args: &'a [(u32, crate::symbol::Symbol)],
}

impl Interpreter {
    /// Tell the dispatch which arguments of the pending method call are native
    /// values. A site without one says nothing.
    // Cost: O(1) without a native argument, else O(a), a = arguments.
    #[inline]
    pub(super) fn note_native_method_args(&mut self, name: &MethodName<'_>, arity: usize) {
        if !name.native_args.is_empty() {
            let names = match self.dispatch.call_arg_sources.take() {
                Some(sources) => (**sources).clone(),
                None => vec![None; arity],
            };
            let sources =
                crate::opcode::ArgSourceNames::with_natives(names, name.native_args.to_vec());
            self.dispatch.call_arg_sources = Some(std::sync::Arc::new(sources));
        }
    }

    /// Which arguments of the call site `arg_sources_idx` describes are native
    /// values, `shift` positions further on. `None` when none is, or when a
    /// `|EXPR` argument moves the positions.
    // Cost: O(1) without a native argument, else O(a), a = arguments.
    pub(super) fn native_call_args(
        &mut self,
        code: &CompiledCode,
        arg_sources_idx: Option<u32>,
        shift: u32,
    ) -> Option<std::sync::Arc<crate::opcode::ArgSourceNames>> {
        arg_sources_idx?;
        let (sources, has_slip) = self.decode_arg_sources_shared(code, arg_sources_idx)?;
        if has_slip {
            return None;
        }
        sources.natives_alone(shift).map(std::sync::Arc::new)
    }

    /// `Mu.perl` is `self.raku` (ADR-11276 §9.152): the name a `CallMethod` or
    /// `CallMethodMut` dispatches, read off the receiver below the `arity`
    /// arguments on the stack. A modified call (`.^perl`, `.+perl`) keeps its
    /// name.
    // Cost: O(1) for every name but `perl` and `raku`; see
    // `Interpreter::perl_as_raku`.
    pub(super) fn perl_as_raku_name<'a>(
        &mut self,
        name: MethodName<'a>,
        modifier_idx: Option<u32>,
        arity: u32,
    ) -> MethodName<'a> {
        if modifier_idx.is_some()
            || (name.sym != crate::symbol::wk::perl()
                && name.sym != crate::symbol::wk::raku()
                && name.raw != "Mu::perl")
        {
            return name;
        }
        let Some(receiver_idx) = self.stack.len().checked_sub(arity as usize + 1) else {
            return name;
        };
        let receiver = self.stack[receiver_idx].clone();
        let sym = self.perl_as_raku(&receiver, name.sym);
        MethodName {
            raw: sym.as_str(),
            sym,
            quoted: name.quoted,
            native_args: name.native_args,
        }
    }
}

impl<'a> MethodName<'a> {
    #[inline]
    pub(super) fn from_const(code: &'a CompiledCode, idx: u32, quoted: bool) -> Self {
        Self {
            raw: crate::vm::vm_value_helpers::const_str(code, idx),
            sym: code.const_sym(idx),
            quoted,
            native_args: code.native_method_args(idx),
        }
    }

    /// The name that says how this call, of `method` with its modifier
    /// applied (`^name`), reads a hyper or race sequence. An
    /// explicit `.list` has had its receiver listed by
    /// `OpCode::ConsumeReifiedSeq`, so an unquoted `list` that still finds the
    /// sequence is the contextualizer `@$s`, which caches it (#24310).
    // Cost: O(1).
    pub(super) fn hyper_read_name<'m>(&self, method: &'m str) -> &'m str {
        if method == "list" && !self.quoted {
            "cache"
        } else {
            method
        }
    }

    /// A method name only known at run time (`$obj."$name"()`); never a
    /// compile-time macro, so it dispatches as a quoted name.
    pub(super) fn dynamic(raw: &'a str) -> Self {
        Self {
            raw,
            sym: crate::symbol::Symbol::intern(raw),
            quoted: true,
            native_args: &[],
        }
    }
}
