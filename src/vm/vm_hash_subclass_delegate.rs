//! `is Hash`/`is Map` subclass instance delegation: an `Instance` whose class
//! inherits from the builtin `Hash` (or `Map`) keeps its key/value data in the
//! backing `__mutsu_hash_storage` attribute (set up at construction time by
//! `Interpreter::associative_base_storage`, see `runtime/accessors_state.rs`)
//! and delegates every Associative-protocol method to it. This mirrors the
//! `__mutsu_array_storage` delegation the `is Array`/`is List` subclasses
//! already have (the big block in `vm_call_method_mut_ops.rs` starting near
//! `__mutsu_array_storage`, and the read-only twin in
//! `vm_call_method_ops.rs`/`vm_call_method_compiled_interpret.rs`).
//!
//! Unlike Array (whose mutators needed hand-written Rust fast paths —
//! `native_array_storage_mut` — because a plain `real_array` has no rich
//! native coverage of its own), a plain `Hash` value already has full native
//! method coverage (AT-KEY/ASSIGN-KEY/BIND-KEY/DELETE-KEY/EXISTS-KEY/keys/
//! values/kv/pairs/push/.../raku/gist/...) through the SAME dispatch a named
//! `%h` variable uses. So this delegation just re-targets that existing
//! dispatch at the storage value through a synthetic env binding (exactly the
//! fallback branch the Array block itself uses for its own non-fast-path
//! methods), then writes the (possibly mutated) storage back into the
//! instance's attribute cell — no new slow-path mechanism, just reuse of the
//! existing native Hash dispatch under a different receiver.

use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// Hash-subclass instance delegation (mut path): when the Instance's
    /// class inherits from `Hash`/`Map` and the method isn't user-defined,
    /// delegate an Associative-protocol method call to the backing
    /// `__mutsu_hash_storage` attribute and write the result back into the
    /// instance. Returns `None` to fall through to the rest of `CallMethodMut`
    /// dispatch (a user override, an unrelated class, or a method this
    /// delegation doesn't cover).
    pub(super) fn try_hash_storage_delegate_mut(
        &mut self,
        target_name: &str,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        self.hash_storage_delegate_mut_inner(target_name, target, method, args, true)
    }

    /// A qualified call naming the Associative base (`self.Hash::BIND-KEY(...)`,
    /// `$o.Hash::AT-KEY(...)`) from a `Hash`/`Map` subclass: runs the base
    /// implementation on the backing storage even when the subclass overrides
    /// the method, since the qualifier names the parent's version on purpose.
    // Cost: O(1) dispatch plus the delegated method's own cost.
    pub(crate) fn try_hash_storage_delegate_qualified(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        self.hash_storage_delegate_mut_inner(
            "__mutsu_hash_qualified_tmp",
            target,
            method,
            args,
            false,
        )
    }

    /// Whether `class_name`'s MRO reaches `Hash`/`Map`: a registered class's own
    /// MRO, else the builtin catalog's (`Stash`, which Rakudo declares `is Hash`).
    // Cost: O(d), d = ancestors.
    fn instance_mro_has_associative_base(&self, class_name: &str) -> bool {
        if self
            .types
            .mro_readonly(class_name)
            .iter()
            .any(|n| Self::is_associative_base(n))
        {
            return true;
        }
        // A parameterized name (`TypedHash[Int]`) keeps its own handling.
        !class_name.contains('[')
            && !self.types.registry().classes.contains_key(class_name)
            && crate::builtin_types::catalog::builtin_type_mro_syms(class_name)
                .is_some_and(|mro| mro.iter().any(|n| Self::is_associative_base(n.as_str())))
    }

    fn hash_storage_delegate_mut_inner(
        &mut self,
        target_name: &str,
        target: &Value,
        method: &str,
        args: &[Value],
        honor_user_override: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        let pun_inner = Self::hash_pun_inner(target);
        let outer_target = target;
        let target = pun_inner.as_ref().unwrap_or(target);
        let ValueView::Instance {
            class_name: inst_class,
            attributes,
            id: inst_id,
        } = target.view()
        else {
            return None;
        };
        if !is_hash_storage_method(method) {
            return self.any_position_of_hash(outer_target, inst_class, &attributes, method, args);
        }
        let cn = inst_class.resolve();
        if honor_user_override
            && (self.has_user_method(&cn, method)
                || (self.types.registry().role_associative_base(&cn).is_some()
                    && self.has_user_method_including_role(&cn, method)))
        {
            return None;
        }
        if !attributes.contains_key(crate::symbol::wk::hash_storage()) {
            return None;
        }
        if !self.instance_mro_has_associative_base(&cn)
            && !self.types.registry().role_associative_base(&cn).is_some()
        {
            return None;
        }
        if self.lists_by_own_iteration(&cn, method) {
            return None;
        }
        // `Any.end` counts the list, not what an `elems` of the class says.
        if method != "end"
            && let Some(number) = self.number_by_own_elems(target, &cn, method, args)
        {
            return Some(number);
        }
        let storage = attributes
            .as_map()
            .get(crate::symbol::wk::hash_storage())
            .cloned()
            .unwrap_or_else(|| Value::hash(ValueMap::default()));
        if hash_subclass_is_its_own(&storage, method, args) {
            return Some(Ok(target.clone().deitemize_for_sigil_bind()));
        }
        if matches!(method, "deepmap" | "duckmap" | "nodemap") {
            return Some(self.map_keeping_class(target, inst_class, storage, method, args));
        }
        if matches!(method, "classify-list" | "categorize-list") {
            return Some(self.classify_into_hash_subclass(target, storage, method, args));
        }
        let read = match self.storage_key_args(&storage, method, args) {
            Ok(read) => read,
            Err(err) => return Some(Err(err)),
        };
        let args = &*read;
        // `%h = pairs` / `my %h is Bar = pairs` (the tied-variable declaration
        // and reassignment paths — `vm_var_trait_ops.rs`/`vm_var_assign_local.rs`
        // — both dispatch a `STORE(list, :INITIALIZE)` call): wholesale-replace
        // the backing storage from the flattened value list, mirroring how a
        // plain `%h = pairs` assignment repopulates a native Hash. Handled here
        // directly rather than by re-targeting the native dispatch (a plain
        // `Hash` value has no native `STORE` method of its own to delegate
        // to — see the module doc comment).
        if method == "STORE" {
            // A Seq nothing has read yet holds no elements to copy.
            if let Some(ValueView::Seq(body)) = args.first().map(Value::view)
                && let Err(err) = self.reify_seq_body(&body)
            {
                return Some(Err(err));
            }
            // `my %h{Int} is Foo`: the storage keeps its keys as objects, which
            // `Hash.STORE` makes of the pairs.
            if matches!(storage.view(), ValueView::Hash(hash) if hash.key_type.is_some()) {
                let mut typed = storage.clone();
                let stored = self.native_array_storage_mut(&mut typed, "STORE", args)?;
                return Some(stored.map(|_| outer_target.clone()));
            }
            let items = args.first().map(crate::runtime::utils::value_to_list);
            let mut map = ValueMap::default();
            if let Some(items) = items {
                let count = items.len();
                let mut iter = items.into_iter();
                while let Some(item) = iter.next() {
                    match item.view() {
                        ValueView::Pair(k, v) => {
                            map.insert(k.to_string(), v.clone());
                        }
                        ValueView::ValuePair(k, v) => {
                            map.insert(k.to_string_value(), v.clone());
                        }
                        // A flat (non-Pair) kv list: consecutive key/value pairs.
                        _ => {
                            let Some(value) = iter.next() else {
                                return Some(Err(
                                    crate::builtins::map_hash_coerce::odd_number_error(
                                        count,
                                        Some(&item),
                                    ),
                                ));
                            };
                            map.insert(item.to_string_value(), value);
                        }
                    }
                }
            }
            // `is Hash[Int]`: the storage carries the element type.
            let value_type = match storage.view() {
                ValueView::Hash(hash) => hash.value_type.clone(),
                _ => None,
            };
            if value_type.is_some() {
                for value in map.values_mut() {
                    match self.checked_computed_element(value_type.as_deref(), None, value.clone())
                    {
                        Ok(checked) => *value = checked,
                        Err(err) => return Some(Err(err)),
                    }
                }
            }
            let new_storage = Value::hash(map);
            // Replace the existing backing hash's contents in place: every
            // holder of this instance -- a method's `self`, the caller's
            // `%h` -- shares that node, so `self.STORE(...)` (or `self = ...`)
            // inside a method is seen by the caller. Rebuilding the instance
            // with a fresh storage node only reached the name written back.
            if let Some(old_storage) = attributes.as_map().get(crate::symbol::wk::hash_storage())
                && let ValueView::Hash(old_gc) = old_storage.view()
                && let ValueView::Hash(new_gc) = new_storage.view()
            {
                // Keep the node's declared type: a `Map` subclass's storage is
                // tagged `Map`, which is what makes it immutable.
                Self::hash_inplace_reassign_inheriting_meta(&old_gc, &new_gc);
                return Some(Ok(outer_target.clone()));
            }
            let updated_instance = self.write_back_hash_storage_instance(
                target_name,
                target,
                &inst_class,
                &attributes,
                inst_id,
                new_storage,
            );
            return Some(Ok(updated_instance));
        }
        // `self.BIND-KEY($k, $v)` from inside the subclass (WriteOnceHash's
        // `STORE`/`ASSIGN-KEY`): binds the key in the backing hash in place,
        // like `STORE` above, so every holder of the instance sees it. The
        // native `BIND-KEY` lives on the opcode path, which a re-targeted
        // by-value dispatch never reaches.
        if method == "BIND-KEY" && args.len() == 2 && matches!(storage.view(), ValueView::Hash(_)) {
            if storage.is_immutable_map() {
                return Some(Err(RuntimeError::typed(
                    "X::Bind",
                    [("target".to_string(), Value::str(inst_class.resolve()))]
                        .into_iter()
                        .collect(),
                )));
            }
            // Bound as the `Hash` row binds it (a cell, so `.values` hands the
            // bound value out and not a fresh Scalar), on the shared node.
            // A source that is a variable (`self.BIND-KEY($k, $lval)`) binds as
            // a writable Scalar, so `callsame` out of an overriding `AT-KEY` hands
            // out a container as rakudo does (PDF::COS::Tie::Hash); only a value
            // that names no variable stays a read-only cell.
            let from_variable = self
                .dispatch
                .pending_call_arg_sources()
                .and_then(|sources| sources.get(1))
                .is_some_and(|name| name.is_some());
            let bound_args: std::borrow::Cow<'_, [Value]> = if from_variable
                && !matches!(args[1].view(), ValueView::ContainerRef(_))
            {
                let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(args[1].clone()));
                std::borrow::Cow::Owned(vec![args[0].clone(), Value::container_ref(cell)])
            } else {
                std::borrow::Cow::Borrowed(args)
            };
            return Some(
                crate::builtins::method_table::bind_key_in(self, &storage, &bound_args, None)
                    .map(|(value, _)| value),
            );
        }
        // The renderings mutate nothing, and the read-only twin already names
        // an `is Map` subclass in them.
        if matches!(method, "raku" | "gist") && honor_user_override {
            return self.try_hash_storage_delegate(
                target,
                crate::symbol::Symbol::intern(method),
                args,
            );
        }
        // A qualified rendering (`self.Map::raku`, the user-override-bypassing
        // twin of the branch above) still names the instance's own class.
        if matches!(method, "raku" | "gist") {
            return Some(
                self.try_compiled_method_or_interpret(storage.clone(), method, args.to_vec())
                    .map(|text| {
                        Value::str(crate::value::raku_repr::rename_map_subclass_repr(
                            &cn,
                            &storage,
                            text.to_string_value(),
                        ))
                    }),
            );
        }
        // `.values` hands out the backing hash's own element containers, as it
        // does for a plain `Hash` (a bound element stays a bound value rather
        // than a fresh Scalar).
        if method == "values"
            && args.is_empty()
            && !self
                .native_lever_a_user_override_sym(&storage, crate::symbol::Symbol::intern(method))
        {
            match self.try_element_container_producer(&storage, method, args) {
                Ok(Some(produced)) => return Some(Ok(produced)),
                Ok(None) => {}
                Err(err) => return Some(Err(err)),
            }
        }
        // A `Map` subclass names itself where it refuses a store.
        if method == "ASSIGN-KEY"
            && storage.is_immutable_map()
            && let [key, value] = args
        {
            return Some(self.store_into_map_entries(
                &crate::value::types::what_type_name(target),
                &storage,
                key,
                value.clone(),
            ));
        }
        // Seed a synthetic binding so the native xxKEY fast paths (which
        // write back into `self.env` by NAME — see `vm_call_method_mut_ops.rs`)
        // have somewhere to write the mutated hash.
        self.env_mut()
            .insert("__mutsu_hash_tmp".to_string(), storage.clone());
        let dispatched = self.call_method_mut_with_values(
            "__mutsu_hash_tmp",
            storage.clone(),
            method,
            args.to_vec(),
        );
        let dispatched = match dispatched {
            Ok(v) => Ok(v),
            // Try non-mut dispatch for read-only methods the mut fast paths
            // above don't special-case.
            Err(_) => self.try_compiled_method_or_interpret(storage.clone(), method, args.to_vec()),
        };
        let result = match dispatched {
            Ok(v) => v,
            Err(e) => {
                self.env_mut().remove("__mutsu_hash_tmp");
                return Some(Err(e));
            }
        };
        let updated_storage = self
            .env()
            .get("__mutsu_hash_tmp")
            .cloned()
            .unwrap_or_else(|| storage.clone());
        self.env_mut().remove("__mutsu_hash_tmp");
        let updated_instance = self.write_back_hash_storage_instance(
            target_name,
            target,
            &inst_class,
            &attributes,
            inst_id,
            updated_storage,
        );
        // Raku's base `Hash.push`/`.append` return the invocant itself,
        // matching the Array analog's `push`/`append`/`prepend`/`unshift`.
        Some(Ok(match method {
            "push" | "append" => updated_instance,
            _ => result,
        }))
    }

    /// Non-mut (read-only) twin of [`Self::try_hash_storage_delegate_mut`],
    /// used by the `CallMethod` opcode path (`vm_call_method_ops.rs`) and the
    /// compiled-dispatch entry (`vm_call_method_compiled_interpret.rs`) —
    /// callers that have no named receiver to write a mutation back through.
    /// Only ever dispatches read-only methods: it borrows the storage
    /// immutably via [`Self::try_native_method`], exactly like the Array
    /// analog's non-mut delegation.
    pub(crate) fn try_hash_storage_delegate(
        &mut self,
        target: &Value,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // A lazy Match has no hash storage, and viewing it would force its
        // materialization.
        if target.is_lazy_match_value() {
            return None;
        }
        let method = method_sym.as_str();
        let pun_inner = Self::hash_pun_inner(target);
        let target = pun_inner.as_ref().unwrap_or(target);
        let ValueView::Instance {
            class_name: inst_class,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        if !is_hash_storage_method(method) {
            return self.any_position_of_hash(target, inst_class, &attributes, method, args);
        }
        let cn = inst_class.resolve();
        if self.has_user_method(&cn, method)
            || (self.types.registry().role_associative_base(&cn).is_some()
                && self.has_user_method_including_role(&cn, method))
        {
            return None;
        }
        if !attributes.contains_key(crate::symbol::wk::hash_storage()) {
            return None;
        }
        if !self.instance_mro_has_associative_base(&cn)
            && !self.types.registry().role_associative_base(&cn).is_some()
        {
            return None;
        }
        if self.lists_by_own_iteration(&cn, method) {
            return None;
        }
        // `Any.end` counts the list, not what an `elems` of the class says.
        if method != "end"
            && let Some(number) = self.number_by_own_elems(target, &cn, method, args)
        {
            return Some(number);
        }
        // `STORE` (bulk-replace) is a mutating method with no plain-`Value`
        // native counterpart to read from — route it through the mut
        // delegate's special-cased handling instead, via a synthetic
        // (unread) target name: this call site (the non-mut `CallMethod`
        // path / `try_compiled_method_or_interpret`) has no named receiver
        // of its own, but the mut delegate only needs *some* name to seed
        // its writeback bookkeeping — its actual RESULT (the updated
        // instance) is what callers here care about (e.g. the tied-variable
        // `STORE` dispatch in `vm_var_trait_ops.rs`/`vm_var_assign_local.rs`,
        // which binds the returned instance to the variable itself).
        if method == "STORE" {
            return self.try_hash_storage_delegate_mut(
                "__mutsu_hash_store_tmp",
                target,
                method,
                args,
            );
        }
        let storage = attributes
            .as_map()
            .get(crate::symbol::wk::hash_storage())
            .cloned()
            .unwrap_or_else(|| Value::hash(ValueMap::default()));
        if hash_subclass_is_its_own(&storage, method, args) {
            return Some(Ok(target.clone().deitemize_for_sigil_bind()));
        }
        if matches!(method, "deepmap" | "duckmap" | "nodemap") {
            return Some(self.map_keeping_class(target, inst_class, storage, method, args));
        }
        if matches!(method, "classify-list" | "categorize-list") {
            return Some(self.classify_into_hash_subclass(target, storage, method, args));
        }
        let read = match self.storage_key_args(&storage, method, args) {
            Ok(read) => read,
            Err(err) => return Some(Err(err)),
        };
        let args = &*read;
        let result = match self.try_native_method(&storage, method_sym, args) {
            None if method == "sum" => {
                Some(self.try_compiled_method_or_interpret(storage.clone(), method, vec![]))
            }
            result => result,
        };
        // An `is Map` subclass names itself in its `.raku`/`.gist`.
        if matches!(method, "raku" | "gist")
            && let Some(Ok(text)) = &result
        {
            return Some(Ok(Value::str(
                crate::value::raku_repr::rename_map_subclass_repr(
                    &cn,
                    &storage,
                    text.to_string_value(),
                ),
            )));
        }
        result
    }

    /// Rebuild an `is Hash`/`is Map`-backed instance with its
    /// `__mutsu_hash_storage` attribute replaced by `storage` and write it
    /// back into `target_name`, `$`-held as `held` was. Mirrors
    /// `write_back_array_storage_instance` in `vm_call_method_mut_ops.rs`.
    fn write_back_hash_storage_instance(
        &mut self,
        target_name: &str,
        held: &Value,
        inst_class: &crate::symbol::Symbol,
        attributes: &crate::gc::Gc<crate::value::InstanceAttrs>,
        inst_id: u64,
        storage: Value,
    ) -> Value {
        // Update the backing storage in the instance's shared attribute cell:
        // every holder of the instance -- a method's `self`, the caller's
        // variable -- sees it, and the attributes the running method wrote
        // since this call began are kept. Rebuilding the instance from the
        // attribute snapshot taken before the call dropped those writes (a
        // `%!attr<k> = v` after a `self.elems`, #12907).
        attributes.insert("__mutsu_hash_storage".to_string(), storage);
        let updated_instance =
            Value::instance_parts(*inst_class, crate::gc::Gc::clone(attributes), inst_id);
        // Through the shared cell, not over it: see `Env::insert_through`.
        let stored = updated_instance.clone().with_itemization_of(held);
        if !self.store_invocant_by_name(target_name, &stored) {
            self.env_mut()
                .insert_through(target_name.to_string(), stored);
        }
        updated_instance
    }
}

impl Interpreter {
    /// Whether `target` is an `is Hash` object whose class serves no position:
    /// index 0 is then the variable that holds it.
    // Cost: O(1) amortized (memoized class probes).
    pub(super) fn is_hash_object_without_positions(&mut self, target: &Value) -> bool {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return false;
        };
        attributes.contains_key(crate::symbol::wk::hash_storage())
            && !["AT-POS", "ASSIGN-POS"]
                .into_iter()
                .any(|method| self.has_user_method_including_role(class_name.as_str(), method))
    }

    /// `Any.AT-POS` and `Any.EXISTS-POS` of an `is Hash` instance: a hash is no
    /// `Positional`, so index 0 is the object itself. `None` for any other
    /// method, and for a class with its own.
    // Cost: O(1) amortized (memoized class probes).
    fn any_position_of_hash(
        &mut self,
        target: &Value,
        class: Symbol,
        attributes: &crate::value::InstanceAttrs,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        use crate::builtins::method_table::collections::any_subscript;
        if !matches!(method, "AT-POS" | "EXISTS-POS")
            || args.len() != 1
            || !attributes.contains_key(crate::symbol::wk::hash_storage())
            || self.has_user_method_including_role(class.as_str(), method)
        {
            return None;
        }
        if method == "AT-POS" {
            any_subscript::at_pos(target, args)
        } else {
            any_subscript::exists_pos(target, args)
        }
    }
}

/// Methods delegated to `__mutsu_hash_storage`. Broader than the Array
/// allowlist needs to be defensive about (Hash's native coverage is
/// already comprehensive), but still curated rather than "everything" so
/// a method the class genuinely wants handled by ordinary Instance
/// dispatch (`.new`, `.WHAT`, `does`, `isa`, an inherited/overridden user
/// method — already excluded via `has_user_method` at the call site) is
/// never intercepted here.
fn is_hash_storage_method(method: &str) -> bool {
    matches!(
        method,
        "AT-KEY"
            | "ASSIGN-KEY"
            | "BIND-KEY"
            | "DELETE-KEY"
            | "EXISTS-KEY"
            | "push"
            | "append"
            | "default"
            | "name"
            | "elems"
            | "join"
            | "fmt"
            | "keys"
            | "values"
            | "kv"
            | "pairs"
            | "antipairs"
            | "invert"
            | "clear"
            | "list"
            | "List"
            | "array"
            | "Array"
            | "Seq"
            | "seq"
            | "Slip"
            | "slip"
            | "hash"
            | "Hash"
            | "Map"
            | "iterator"
            | "Bool"
            | "Numeric"
            | "Int"
            | "Str"
            | "gist"
            | "raku"
            | "Stringy"
            | "STORE"
            | "dynamic"
            | "min"
            | "max"
            | "minmax"
            | "sum"
            | "reduce"
            | "produce"
            | "sort"
            | "unique"
            | "squish"
            | "flat"
            | "map"
            | "grep"
            | "first"
            | "classify"
            | "categorize"
            | "classify-list"
            | "categorize-list"
            | "pick"
            | "roll"
            | "head"
            | "tail"
            | "end"
            | "reverse"
            | "eager"
            | "cache"
            | "batch"
            | "rotor"
            | "combinations"
            | "permutations"
            | "deepmap"
            | "nodemap"
            | "duckmap"
            | "pairup"
            | "toggle"
            | "tree"
            | "lazy"
            | "lazy-if"
            | "hyper"
            | "race"
            | "all"
            | "any"
            | "none"
            | "one"
            | "Capture"
            | "Set"
            | "SetHash"
            | "Bag"
            | "BagHash"
            | "Mix"
            | "MixHash"
    )
}

impl Interpreter {
    /// Whether `method` reads the elements of an `is Hash` object of `class`
    /// through an `iterator` or a `list` the class declares, not the storage.
    // Cost: O(1), two memoized method probes for the methods named here.
    fn lists_by_own_iteration(&mut self, class: &str, method: &str) -> bool {
        match method {
            "head" | "tail" | "map" | "grep" | "batch" | "rotor" | "toggle" | "pairup" => {
                self.has_user_method(class, "iterator")
            }
            "reverse" | "eager" | "cache" | "combinations" | "permutations" | "end" => {
                self.has_user_method(class, "list")
            }
            _ => false,
        }
    }

    /// `deepmap`, `duckmap` or `nodemap` of an object `target` of `class`, a
    /// subclass of a container, which holds its elements in `storage`: the
    /// mapped container is an object of that class too.
    // Cost: as the method on `storage`, plus O(n), n = elements, for the new
    // object.
    pub(crate) fn map_keeping_class(
        &mut self,
        target: &Value,
        class: crate::symbol::Symbol,
        storage: Value,
        method: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let mapped = self.try_compiled_method_or_interpret(storage, method, args.to_vec())?;
        // A lazy receiver answers a `Failure`.
        if !mapped.is_hash_view_value() && !matches!(mapped.view(), ValueView::Array(..)) {
            return Ok(mapped);
        }
        let made = self.dispatch_new(
            Value::package(class),
            vec![mapped.clone().deitemize_element()],
        );
        // A list stays the list it is where the class cannot be made of it.
        match made {
            Err(_) if target.list_subclass_storage().is_some() => Ok(mapped),
            made => made,
        }
    }

    /// `classify-list` and `categorize-list` of an `is Hash` object `target`,
    /// which holds its entries in `storage`: they fill the object and answer it.
    // Cost: as `dispatch_classify_list_method`, plus O(n), n = entries, to put
    // them into the shared storage.
    fn classify_into_hash_subclass(
        &mut self,
        target: &Value,
        storage: Value,
        method: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.dispatch_classify_list_method(storage, method, args.to_vec())?;
        Ok(target.clone().deitemize_for_sigil_bind())
    }
}

/// The coercions an `is Hash` / `is Map` instance answers with itself:
/// `.hash`, and the one to the built-in type it derives from.
// Cost: O(1).
fn hash_subclass_is_its_own(storage: &Value, method: &str, args: &[Value]) -> bool {
    args.is_empty()
        && match method {
            "hash" => true,
            "Hash" => !storage.is_immutable_map(),
            "Map" => storage.is_immutable_map(),
            _ => false,
        }
}
