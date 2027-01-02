use super::vm_one_item_subscript::OneItemStore;
use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;
use crate::value::ValueMap;
use crate::value::types::is_stash_class_name;
use crate::vm::vm_storage_backed_instance::slice_keys;
use crate::vm::vm_var_deferred_token::element_wants_container;
use std::collections::HashMap;
use std::sync::Arc;

type BindSourceCell = (Option<String>, crate::gc::Gc<crate::value::ContainerCell>);

/// A flat slice-assign key (`@a[1,(lazy 3,4,5)] = ...`), pre-resolved so the
/// mutable-container recursion below never needs `&mut self` (a nested key's
/// `LazyList` must be forced up front, before `env_root_descended_mut` takes
/// out a `&mut Value` borrow on `self.env`).
enum SliceKeyTree {
    Leaf(Value),
    /// A nested sublist target (`(3,4,5)` or `(lazy 3,4,5)`). The `bool` marks
    /// whether the ORIGINAL value was genuinely lazy: Raku stops distributing
    /// into a lazy nested sublist as soon as a leaf index runs past the
    /// container's current length (mirrors the read-side `is_lazy_index`
    /// stop-at-boundary rule), whereas a plain nested list autovivifies/fills
    /// with `Any` like a top-level slice would.
    Nested(Vec<SliceKeyTree>, bool),
}

impl SliceKeyTree {
    /// How many elements the tree names.
    // Cost: O(n), n = nodes.
    fn leaf_count(&self) -> usize {
        match self {
            SliceKeyTree::Leaf(_) => 1,
            SliceKeyTree::Nested(children, _) => children.iter().map(Self::leaf_count).sum(),
        }
    }
}

impl Interpreter {
    /// The keys that `key` names, lists in it included.
    // Cost: O(n), n = values in `key` at every depth, plus reading what is
    // lazy; times the depth for an array in an array.
    fn build_slice_key_tree(&mut self, key: &Value) -> Result<SliceKeyTree, RuntimeError> {
        self.build_slice_key_tree_in(key, &mut Vec::new())
    }

    /// [`Self::build_slice_key_tree`] in the arrays `around`: one of them met
    /// again is a key, not a list of keys.
    // Cost: as `build_slice_key_tree`.
    fn build_slice_key_tree_in(
        &mut self,
        key: &Value,
        around: &mut Vec<usize>,
    ) -> Result<SliceKeyTree, RuntimeError> {
        match key.view() {
            ValueView::LazyList(ll) => {
                let items = self.force_lazy_list_vm(&ll)?;
                let children = items
                    .iter()
                    .map(|item| self.build_slice_key_tree_in(item, around))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(SliceKeyTree::Nested(children, true))
            }
            ValueView::Array(items, _) => {
                let id = crate::gc::Gc::as_ptr(&items) as usize;
                if around.contains(&id) {
                    return Ok(SliceKeyTree::Leaf(key.clone()));
                }
                around.push(id);
                let children = items
                    .iter()
                    .map(|item| self.build_slice_key_tree_in(item, around))
                    .collect::<Result<Vec<_>, _>>();
                around.pop();
                Ok(SliceKeyTree::Nested(children?, false))
            }
            ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
                let children = items
                    .iter()
                    .map(|item| self.build_slice_key_tree_in(item, around))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(SliceKeyTree::Nested(children, false))
            }
            ValueView::Slip(items) => {
                let children = items
                    .iter()
                    .map(|item| self.build_slice_key_tree_in(item, around))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(SliceKeyTree::Nested(children, false))
            }
            _ => Ok(SliceKeyTree::Leaf(key.clone())),
        }
    }

    /// Whether `value` is an Associative container that is not Positional.
    // Cost: O(1).
    pub(crate) fn holds_keyed_container(value: &Value) -> bool {
        is_keyed_container(value)
    }

    /// The error rakudo raises for a SINGLE-level subscript store into a `$`
    /// that already holds a defined value the subscript's protocol does not
    /// apply to, or `None` when the store is legitimate.
    ///
    /// ```text
    /// my $s = (1,2,3).Seq; $s<k> = 5   X::AdHoc  "Type Seq does not support associative indexing."
    /// my $s = 42;          $s<k> = 5   X::AdHoc  "Type Int does not support associative indexing."
    /// my $s = 42;          $s[0] = 5   X::Assignment::RO  "Cannot modify an immutable Int (42)"
    /// ```
    ///
    /// mutsu replaced the value with a fresh `Hash` (`$s` became `{k => 5}`)
    /// or, for an `Array`, answered "Index out of bounds". An UNDEFINED `$`
    /// still autovivifies -- `my $s; $s<k> = 5` is `{k => 5}` in rakudo too --
    /// and so does a type object, so this asks about a defined value only.
    ///
    /// This is section E of #7556, and it is deliberately NOT
    /// [`crate::vm::vm_var_assign_index_named::subscript_descent_refusal_at`]: that one answers "may a
    /// chained store DESCEND through this slot", where an `Array` of any kind
    /// is a legitimate target. Here the subscript is the LAST one, so the
    /// question is whether the value does `Positional`/`Associative` at all --
    /// and an `Array` does not do `Associative`.
    ///
    /// The refusal sets are explicit rather than "everything that is not a
    /// container": a `$` can hold an `Instance` doing `Associative`, a `Buf`, a
    /// `Proxy`, a `Mixin` or a user container subclass, and every one of those
    /// has its own store path that must keep working.
    pub(crate) fn scalar_subscript_protocol_error(
        &mut self,
        target: &Value,
        is_positional: bool,
    ) -> Option<RuntimeError> {
        // Scalar numeric/string values do neither protocol, nor does an object
        // whose class has no subscript method.
        let object =
            !is_bare_scalar(target) && self.object_without_subscripts(target, is_positional);
        let view = target.view();
        let bare_scalar = object || is_bare_scalar(target);
        if is_positional {
            // A `List`/`Array`/`Range`/`Seq` DOES do Positional, so a positional
            // store into one is a store, refused (or not) by the element rules
            // that already run below.
            if !bare_scalar {
                return None;
            }
            if object {
                return Some(self.assignment_ro_error_for(target.clone()));
            }
            return Some(RuntimeError::assignment_ro_typename(
                crate::runtime::utils::value_type_name(target),
                &crate::runtime::utils::gist_value(target),
            ));
        }
        // Associative: the Positional shapes do not do it either.
        //
        // A `Buf`/`Blob` also does not do Associative, but it reaches this
        // store as an `Instance` carrying `__mutsu_array_storage` rather than
        // one of the `ValueView` shapes below, so it is refused by the
        // instance arm far above instead (#7556).
        let positional_only = matches!(
            view,
            ValueView::Array(..)
                | ValueView::Seq(_)
                | ValueView::HyperSeq(_)
                | ValueView::RaceSeq(_)
                | ValueView::Slip(_)
                | ValueView::LazyList(_)
                | ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
                | ValueView::Version { .. }
        );
        if !bare_scalar && !positional_only {
            return None;
        }
        Some(if object {
            Self::no_associative_indexing(target)
        } else {
            RuntimeError::new(format!(
                "Type {} does not support associative indexing.",
                crate::runtime::utils::got_type_name(target)
            ))
        })
    }

    /// Store the elements of a slice before the one its container refuses: a
    /// slice assignment assigns them one by one, so they stay. Stack:
    /// `[values, keys]` → `[]`.
    // Cost: O(k), k = keys.
    fn store_slice_prefix(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_positional: bool,
        target_slot: Option<u32>,
        element_share: bool,
    ) -> Result<(), RuntimeError> {
        self.exec_index_assign_expr_named_op(
            code,
            name_idx,
            is_positional,
            target_slot,
            element_share,
        )?;
        self.stack.pop();
        Ok(())
    }

    pub(crate) fn exec_index_assign_expr_named_op_inner(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_positional: bool,
        target_slot: Option<u32>,
        element_share: bool,
        held_key: Option<u32>,
    ) -> Result<(), RuntimeError> {
        // `[value, index]`: a slice takes its values from what a Proxy FETCHes.
        self.fetch_proxy_on_stack(1)?;
        let original_var_name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        let original_var_sym = code.const_sym(name_idx);
        // Resolve sigilless alias: if `h` is a sigilless alias for `%a`,
        // operate on `%a` directly so in-place mutations are visible.
        //
        // #8087: the derived key comes from `MetaNs`, which memoizes
        // `(namespace, name) -> key` per thread, instead of a `format!` whose
        // ~40-byte result is then hashed to intern it. This probe runs on
        // EVERY element store, and it was one of the 22 interns and 8 heap
        // allocations #8069 measured per `@a[$i] = $v`.
        let sigilless_alias_target = self
            .env()
            .get_sym(MetaNs::SigillessAlias.key(original_var_sym))
            .and_then(|v| {
                if let ValueView::Str(target) = v.view() {
                    Some(target.to_string())
                } else {
                    None
                }
            });
        // An alias target this frame cannot see names a variable of an
        // enclosing CALLER frame (`sub g(@x) { f(@x) }` with `sub f(\v)`): the
        // store would autovivify a fresh array under that name here and lose it
        // on return. The parameter itself shares the caller's array, so store
        // into it (#16988).
        let sigilless_alias_target = sigilless_alias_target.filter(|target| {
            // A bound attribute already holds its container on the invocant.
            // Its bind source belonged to the binding frame; a lexical with
            // the same name in this frame can be a different array or hash.
            !crate::value::is_attr_twigil_sym(original_var_sym)
                // The tag of a bound element (`my $x := %h<k>`) is no variable:
                // it keeps what the bind saw, and `$x` holds the container.
                && !target.starts_with("__mutsu_bind_index_ref_")
                && !self.bound_elsewhere_since(original_var_sym, target)
                && (self.env().get(target).is_some()
                    || self.find_local_slot(code, target).is_some()
                    || self.module_scope_lexical(target).is_some())
        });
        let var_name = sigilless_alias_target
            .as_deref()
            .unwrap_or(&original_var_name)
            .to_string();
        // The target's symbol, for the `place_*_sym` accessors below: the
        // chunk's constant-pool symbol, or one intern for an alias target.
        let var_sym = if sigilless_alias_target.is_some() {
            Symbol::intern(&var_name)
        } else {
            original_var_sym
        };
        // A term that names no variable is a call without arguments
        // (`f[0] = 7`): the store is into what it returns.
        if let Some(routine) = crate::term_names::term_spelling(&var_name)
            && self.find_local_slot(code, &var_name).is_none()
            && self.env().get_sym(var_sym).is_none()
            && self.has_function(routine)
        {
            let returned = loan_env!(self, call_function(routine, Vec::new()))?;
            let index = self.stack.pop().unwrap_or(Value::NIL);
            let at = self.stack.len().saturating_sub(1);
            self.stack.splice(at..at, [returned, index]);
            return self.exec_index_assign_generic_op(code, is_positional);
        }
        // The name of a type (`Int<a> = 5`) has no container to vivify: the
        // type object takes the store itself or refuses it.
        if let Some(type_object) = self.type_object_of_term(&var_name, var_sym)
            && self.find_local_slot(code, &var_name).is_none()
        {
            let ValueView::Package(type_name) = type_object.view() else {
                return Ok(());
            };
            if !self.subscript_store_is_its_own(type_name.as_str(), is_positional) {
                return Err(RuntimeError::assignment_ro_type_object(type_name.as_str()));
            }
            let index = self.stack.pop().unwrap_or(Value::NIL);
            let store = if is_positional {
                "ASSIGN-POS"
            } else {
                "ASSIGN-KEY"
            };
            if self.has_user_method(type_name.as_str(), store) {
                let value = self.stack.pop().unwrap_or(Value::NIL);
                let args = vec![index, value.clone()];
                self.try_compiled_method_or_interpret(type_object, store, args)?;
                self.stack.push(value);
                return Ok(());
            }
            let at = self.stack.len().saturating_sub(1);
            self.stack.splice(at..at, [type_object, index]);
            return self.exec_index_assign_generic_op(code, is_positional);
        }
        // An element assignment of a QuantHash evaluates to what it stored, not
        // to the assigned value (`$sh<k> = 2` is `Bool::True`, `$bh<k> = "3"`
        // is 3); set in the store arms and applied at the final result push.
        let mut quanthash_answer: Option<Value> = None;
        // A hash slice assignment's rvalue is the list of values it actually
        // stored (the RHS zipped against the keys, so truncated AND padded), not
        // the raw RHS. Set by the hash-slice arm, which exits through the shared
        // tail rather than returning early like its positional twin.
        let mut slice_assigned_rvalue: Option<Value> = None;
        // §1.4 shadow-slot: the compiler-baked slot is valid only for the
        // target's own name (`original_var_name`). If a sigilless alias redirects
        // to a DIFFERENT variable, the baked slot no longer applies — fall back to
        // by-name resolution for the alias target. `eff_slot` is what the target-
        // var writeback resolvers below should use (via `resolve_local_slot` /
        // `write_local_slot_or_name`); the separate `source_name`/`src` `:=`-cell
        // sites keep their own by-name resolution (a distinct variable).
        //
        // GATED on `shadow_slots_active()`: with the gate OFF (default / CI) we pass
        // `None`, so every resolver falls back to the original `find_local_slot`
        // by-name search — byte-identical to before. The baked slot is NOT a pure
        // drop-in for `find_local_slot`: `resolve_local_slot` treats an out-of-range
        // baked slot as "not local here" (returns `None` instead of searching by
        // name), which diverges on chained slice-lvalue assignment
        // (`(@b[*-3,…] = @a) = …`, `roast/S02-types/array.t` #62). Only the shadow
        // build needs the baked slot (to disambiguate duplicate `code.locals` names).
        let place = self.store_place(
            code,
            target_slot,
            sigilless_alias_target.is_some(),
            &var_name,
        );
        // The shadow-build slot gate applies only to a Named place. A Slot
        // place already addresses its declaring slot directly through every
        // place helper; it has no by-name slot search to disambiguate.
        let named = matches!(place, StorePlace::Named);
        let shadow_active = named && crate::compiler::shadow_slots_active();
        let eff_slot = if shadow_active && sigilless_alias_target.is_none() {
            target_slot
        } else {
            None
        };
        // The baked slot is for `original_var_name` (the pre-alias target name), so
        // the sigilless-alias write-back below uses it directly — also gated OFF.
        let orig_slot = if shadow_active { target_slot } else { None };
        // The slot this store holds when the running code declares the target
        // (ADR-13757): its constraint comes from that slot's record, never
        // from a by-name walk. An aliased or undeclared target asks by name.
        let decl = self.store_decl(code, target_slot, sigilless_alias_target.is_some());
        // A `Slot` store reads and writes the slot itself (ADR-14632), so only
        // a `Named` store (an aliased, undeclared or cross-thread target) has an
        // env mirror to refresh. A scalar-held container in that Named shape
        // can have a stale declaration-time seed in the env.
        if named {
            self.seed_env_from_scalar_slot(code, eff_slot, &var_name);
        }
        self.check_store_place(place, &var_name);
        // Pre-compute fill value for native typed arrays (e.g. int->0, num->0e0, str->"")
        // Must be done before mutable borrows to avoid borrow conflicts.
        let native_fill = {
            // An attribute (`has uint32 @!to; @!to[5] = 0`) has no
            // declaration in this frame: its own element-type metadata
            // names the native type whose zero fills the gap.
            let declared = self.decl_type_constraint(decl, &var_name);
            let tc = self.declared_element_type(&var_name, declared).or_else(|| {
                self.place_env_get_sym(place, var_sym)
                    .and_then(|container| self.types.container_type_metadata(container))
                    .map(|meta| meta.value_type)
                    .filter(|t| crate::runtime::native_types::is_native_array_element_type(t))
            });
            Self::native_fill_for_constraint(tc.as_deref())
        };
        // Capture the old Arc pointer before any mutation so the post-mutation
        // sync code can distinguish stale COW copies from unrelated containers.
        let old_container_arc_ptr: Option<usize> =
            if let Some(container) = self.place_env_get_sym(place, var_sym) {
                match container.view() {
                    ValueView::Array(arc, _) => Some(crate::gc::Gc::as_ptr(&arc) as usize),
                    ValueView::Hash(arc) => Some(crate::gc::Gc::as_ptr(&arc) as usize),
                    _ => None,
                }
            } else {
                None
            };
        let declared_type = self
            .place_env_get_sym(place, var_sym)
            .cloned()
            .and_then(|v| self.types.container_type_metadata(&v))
            .and_then(|info| info.declared_type);
        let _target_is_mixhash = declared_type.as_deref().is_some_and(|t| t == "MixHash");
        let _target_is_baghash = declared_type.as_deref().is_some_and(|t| t == "BagHash");
        let _target_is_sethash = declared_type.as_deref().is_some_and(|t| t == "SetHash");
        let mut idx = self.stack.pop().unwrap_or(Value::NIL);
        // A `[ ]` subscript addresses the element its `Int` names, and an object
        // with its own `ASSIGN-POS`/`BIND-POS` is handed that `Int`
        // (`@o[2.9] = v` calls `ASSIGN-POS(2, v)`, #15996).
        if is_positional {
            self.refuse_no_int_index(&idx)?;
            idx = self.aggregate_index_to_int(idx)?;
            let as_written = crate::vm::vm_positional_index_key::is_int_as_written(&idx)
                && self
                    .place_env_get_sym(place, var_sym)
                    .cloned()
                    .is_some_and(|object| {
                        ["ASSIGN-POS", "BIND-POS", "AT-POS"]
                            .iter()
                            .any(|accessor| self.declares_element_accessor(&object, accessor))
                    });
            if !as_written {
                idx = crate::vm::vm_positional_index_key::positional_index_as_int(idx);
            }
        }
        idx = self.itemized_seq_subscript(idx)?;
        self.pull_seqs_of_subscript(&idx)?;
        if is_positional {
            idx = Self::itemized_seqs_as_counts(idx);
        }
        // ADR-0058: the INDEX may itself be a not-yet-run `.map`/`.grep` Seq
        // (`@n[@n.map(*+0)] = <a b>.sort`, `roast/S32-list/seq.t` #12/#14).
        // Every reader below walks it purely, so an unpulled body would
        // present ADR-0034's empty seed and the whole store would silently
        // address no slots. rakudo evaluates the index sequence first, which
        // is exactly this pull. (The RHS gets the same treatment further
        // down, for a slice target only -- see the comment there.)
        self.reify_map_grep_seq(&idx)?;
        // An ITEMIZED aggregate used as a HASH subscript is ONE key, not a
        // slice: `my $s = $(1, 2); %c{$s} = "x"` is `{"1 2" => "x"}` in raku,
        // while the non-itemized `%c{(1, 2)}` really does slice. Itemization is
        // exactly what tells the two apart.
        //
        // Normalized to a `Scalar` wrapper, which is the ONE shape the slice
        // machinery below does not treat as a list — it matches
        // `ValueView::Array` regardless of `ArrayKind`, in a dozen places — and
        // the same canonical form the read / `:exists` / `:delete` paths use,
        // so all four agree on the key (and on its `.WHICH` for an object
        // hash). Positional subscripts keep their own rule below: `@a[$(1, 2)]`
        // is a single NUMERIC index in raku, the itemized list's element count.
        if !is_positional
            && matches!(
                idx.view(),
                ValueView::Array(
                    _,
                    crate::value::ArrayKind::ItemList
                        | crate::value::ArrayKind::ItemArray
                        | crate::value::ArrayKind::ItemShaped
                )
            )
        {
            idx = Value::scalar(idx.clone());
        }
        // ADR-0058: a SLICE assignment (`@n[0,1] = (1,2).map({...})`) is a
        // LIST assignment -- it distributes the Seq's elements across the
        // targeted slots, so it is eager (`roast/S32-list/seq.t` #18, "Array
        // slice assigned from Seq is eager"). A SINGLE-element assignment is
        // not: it itemizes the Seq into that element's Scalar container and
        // leaves it unforced (measured against raku: `my %h; %h<f> =
        // (1..3).map({die}); say "alive"` prints "alive").
        let idx_is_slice = matches!(
            idx.view(),
            ValueView::Array(..)
                | ValueView::Seq(_)
                | ValueView::HyperSeq(_)
                | ValueView::RaceSeq(_)
                | ValueView::Slip(_)
                | ValueView::Whatever
        ) || idx.is_range();
        if idx_is_slice {
            self.own_stack_top_seq_for_store('@')?;
        }
        if idx_is_slice && let Some(top) = self.stack.last().cloned() {
            self.reify_map_grep_seq(&top)?;
        }
        // A user-defined Associative/Positional object in a scalar
        // (`my $q = URI::Query.new(...); $q<baz> = v` / `$q[0] = v`) dispatches
        // the raku subscript protocol (ASSIGN-KEY/ASSIGN-POS) — without this
        // the plain-Hash fallback below would REPLACE the instance with a
        // fresh Hash. Only fires when the class actually declares the method,
        // so `class MyHash is Hash {}` keeps the container-subclass path.
        // A variable captured by a closure holds its shared `ContainerRef`
        // cell; the protocol dispatch is on the object inside it.
        //
        // An object with roles mixed in (`C.new but R`, or an instance of a
        // `.^mixin` type such as upstream NativeCall's `CArray[Str]`) is a
        // `Mixin`, not an `Instance`: when one of its roles supplies the
        // ASSIGN-POS/ASSIGN-KEY, dispatch it the same way, instead of
        // replacing the object with a fresh Array/Hash below.
        let assign_method = if is_positional {
            "ASSIGN-POS"
        } else {
            "ASSIGN-KEY"
        };
        if let Some(target) = target_slot
            .and_then(|slot| self.locals.get(slot as usize).cloned())
            .or_else(|| self.place_env_get_sym(place, var_sym).cloned())
            .map(|t| t.deref_container())
            // A composed aggregate's roles serve the store (#21224).
            .map(|t| Self::aggregate_current_view(&t).unwrap_or(t))
            && let ValueView::Mixin(_, mixins) = target.view()
            && self.types.mixin_composes_method(&target, assign_method)
            // A role that only `handles` the method forwards it to an
            // attribute; the mixin delegation path owns that write.
            && self.types.delegated_mixin_attr_key(mixins, assign_method).is_none()
            && !self.stack.last().is_some_and(Self::is_bind_index_value)
        {
            let val = self.stack.pop().unwrap_or(Value::NIL);
            // A key-list slice store (`%h<a b c> = 1, 2, 3`) is one `ASSIGN-KEY` call
            // per key, each taking the next value (Nil past the end), as rakudo's
            // slice assignment is. Hash::LRU's `is LRU` hashes override `ASSIGN-KEY`.
            if !is_positional
                && let ValueView::Array(items, _) = idx.view()
                && items.len() > 1
            {
                let keys: Vec<Value> = items.iter().cloned().collect();
                let values = self.slice_source_values(&val, keys.len())?;
                for (offset, key) in keys.into_iter().enumerate() {
                    let value = values.get(offset).cloned().unwrap_or(Value::NIL);
                    self.try_compiled_method_or_interpret(
                        target.clone(),
                        assign_method,
                        vec![key, Self::itemize_value(value)],
                    )?;
                }
                self.apply_pending_rw_writeback(code);
                self.stack.push(val);
                return Ok(());
            }
            let idx_arg = match idx.view() {
                ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
                _ => idx.clone(),
            };
            let val_arg = match val.view() {
                ValueView::Pair(k, v) => Value::value_pair(Value::str(k.clone()), v.clone()),
                _ => val.clone(),
            };
            let result = self.try_compiled_method_or_interpret(
                target,
                assign_method,
                vec![idx_arg, val_arg],
            )?;
            self.apply_pending_rw_writeback(code);
            self.stack.push(result);
            return Ok(());
        }
        // A `:=` element bind on a native container with a role mixed in
        // (`my @a is R`) goes to the role's BIND-POS/BIND-KEY, as it does for
        // a class instance below; replacing the object with a plain Array
        // would drop the role.
        let bind_method = if is_positional {
            "BIND-POS"
        } else {
            "BIND-KEY"
        };
        if let Some(target) = target_slot
            .and_then(|slot| self.locals.get(slot as usize).cloned())
            .or_else(|| self.place_env_get_sym(place, var_sym).cloned())
            .map(|t| t.deref_container())
            // A composed aggregate's roles serve the store (#21224).
            .map(|t| Self::aggregate_current_view(&t).unwrap_or(t))
            && let ValueView::Mixin(..) = target.view()
            && self.types.mixin_composes_method(&target, bind_method)
            && self.stack.last().is_some_and(Self::is_bind_index_value)
        {
            let raw_val = self.stack.pop().unwrap_or(Value::NIL);
            let (val, _bind_source) = Self::unwrap_bind_index_value(raw_val);
            let idx_arg = match idx.view() {
                ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
                _ => idx.clone(),
            };
            let val_arg = match val.view() {
                ValueView::Pair(k, v) => Value::value_pair(Value::str(k.clone()), v.clone()),
                _ => val.clone(),
            };
            let result =
                self.try_compiled_method_or_interpret(target, bind_method, vec![idx_arg, val_arg])?;
            self.apply_pending_rw_writeback(code);
            self.stack.push(result);
            return Ok(());
        }
        // `my $c = Col.new but Meths; $c<k> = v` where the role supplies a
        // user AT-KEY/AT-POS: as for an instance below, the accessor owns the
        // element container (it may be a Proxy), so the store goes through the
        // method-lvalue machinery unless the role also supplies ASSIGN-KEY /
        // ASSIGN-POS, which then owns the assignment.
        if let Some(target) = target_slot
            .and_then(|slot| self.locals.get(slot as usize).cloned())
            .or_else(|| self.place_env_get_sym(place, var_sym).cloned())
            .map(|t| t.deref_container())
            // A composed aggregate's roles serve the store (#21224).
            .map(|t| Self::aggregate_current_view(&t).unwrap_or(t))
            && let ValueView::Mixin(_, mixins) = target.view()
            && !matches!(
                self.stack.last().map(Value::view),
                Some(ValueView::Pair(n, _)) if n == "__mutsu_bind_index_value"
            )
        {
            let (at_method, assign_method) = if is_positional {
                ("AT-POS", "ASSIGN-POS")
            } else {
                ("AT-KEY", "ASSIGN-KEY")
            };
            // A role that only `handles` the accessor forwards it to an
            // attribute; the mixin delegation path owns that write.
            if self.types.mixin_composes_method(&target, at_method)
                && self
                    .types
                    .delegated_mixin_attr_key(mixins, at_method)
                    .is_none()
                && !self.types.mixin_composes_method(&target, assign_method)
            {
                let idx_arg = match idx.view() {
                    ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
                    _ => idx.clone(),
                };
                let raw_val = self.stack.pop().unwrap_or(Value::NIL);
                let (val, _) = Self::unwrap_bind_index_value(raw_val);
                // A role accessor that binds its invocant raw
                // (`method AT-POS(\SELF: $i) is raw { SELF.substr-rw(...) }`)
                // works on the variable's own container, so what it hands
                // back writes through to the variable (ADR-0067 slice 3).
                let target = if self.method_returns_raw_invocant(
                    &target,
                    at_method,
                    std::slice::from_ref(&idx_arg),
                ) {
                    self.capture_lvalue_invocant_cell(code, &var_name, target.clone(), None)
                        .unwrap_or(target)
                } else {
                    target
                };
                let assigned = self.assign_method_lvalue_with_values(
                    Some(&var_name),
                    target,
                    at_method,
                    vec![idx_arg],
                    val,
                    false,
                )?;
                self.stack.push(assigned);
                return Ok(());
            }
        }
        if let Some(target) = target_slot
            .and_then(|slot| self.locals.get(slot as usize).cloned())
            .or_else(|| self.place_env_get_sym(place, var_sym).cloned())
            .map(|t| t.deref_container())
            && let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = target.view()
        {
            let cls_sym = class_name;
            let cls = class_name.resolve();
            // A subclass of a builtin container (`is Hash`, `is Array`,
            // `is BagHash`, ...) inherits that container's native
            // ASSIGN-KEY/ASSIGN-POS, which stores into the backing directly
            // and never calls AT-KEY/AT-POS (#13207): only `Any`'s default
            // ASSIGN-* assigns through the accessor.
            let has_native_assign = [
                crate::runtime::instance_backing::InstanceBacking::Array,
                crate::runtime::instance_backing::InstanceBacking::Hash,
                crate::runtime::instance_backing::InstanceBacking::Baggy,
            ]
            .iter()
            .any(|b| b.is_in(&attributes));
            // `*-1` reaches the object's own method as the position it stands for.
            let resolved_index = (is_positional
                && !has_native_assign
                && crate::vm::vm_var_assign_ops::index_has_code(&idx)
                && !self.instance_is_one_item(&target))
            .then(|| self.resolve_whatever_index_for_target(idx.clone(), Some(&target)));
            let idx = resolved_index.as_ref().unwrap_or(&idx);
            // A user-defined `is rw` AT-POS/AT-KEY owns the element container
            // it returns.  In particular it may be a Proxy: evaluating the
            // accessor as a normal rvalue FETCHes the Proxy before this store
            // path can discover it, silently dropping its STORE callback.
            // Route the indexed spelling through the established method-lvalue
            // machinery, which invokes the accessor in lvalue context and
            // writes through its returned container exactly once.
            let at_method = if is_positional { "AT-POS" } else { "AT-KEY" };
            // A slice subscript (`$obj<a b c> = 1, 2, 3`) assigns each element
            // through its own accessor call (#20945).
            let slice_keys: Option<Vec<Value>> = match idx.view() {
                ValueView::Array(items, kind)
                    if items.len() != 1 && !matches!(kind, crate::value::ArrayKind::ItemList) =>
                {
                    Some(items.to_vec())
                }
                _ => None,
            };
            let idx_arg = match (&slice_keys, idx.view()) {
                (Some(keys), _) => keys.first().cloned().unwrap_or(Value::NIL),
                (None, ValueView::Array(items, _)) if items.len() == 1 => items[0].clone(),
                _ => idx.clone(),
            };
            // A user ASSIGN-KEY/ASSIGN-POS (declared or role-composed) owns
            // the assignment instead: Rakudo's `postcircumfix:<{ }>` calls
            // `ASSIGN-KEY`, and only the default one assigns through
            // `AT-KEY` (#13088, PDF's `PDF::COS::Tie::Hash`).
            let assign_method_sym = if is_positional {
                crate::sym!("ASSIGN-POS")
            } else {
                crate::sym!("ASSIGN-KEY")
            };
            // The ASSIGN-* probe comes first: it is a table lookup, while the
            // AT-* resolution ranks every multi candidate against the index.
            if !has_native_assign
                && !self.has_user_method_including_role_of(cls_sym, assign_method_sym)
                && !self.stack.last().is_some_and(Self::is_bind_index_value)
                && self
                    .resolve_method_with_owner(&cls, at_method, std::slice::from_ref(&idx_arg))?
                    // A `handles <AT-KEY>` forwarder owns the element container
                    // its delegate hands back, so it is lvalue-capable too.
                    .is_some_and(|(_, def)| {
                        Self::method_is_rw_capable(&def) || def.delegation.is_some()
                    })
            {
                let raw_val = self.stack.pop().unwrap_or(Value::NIL);
                let (val, _) = Self::unwrap_bind_index_value(raw_val);
                if let Some(keys) = slice_keys {
                    // The right side is distributed across the elements as a
                    // list assignment; an element past its end gets `Nil`.
                    let mut values = crate::runtime::value_to_list(&val).into_iter();
                    let mut assigned = Vec::with_capacity(keys.len());
                    for key in keys {
                        let value = values.next().unwrap_or(Value::NIL);
                        assigned.push(self.assign_method_lvalue_with_values(
                            Some(&var_name),
                            target.clone(),
                            at_method,
                            vec![key],
                            value,
                            false,
                        )?);
                    }
                    self.stack.push(Value::array(assigned));
                    return Ok(());
                }
                let assigned = self.assign_method_lvalue_with_values(
                    Some(&var_name),
                    target,
                    at_method,
                    vec![idx_arg],
                    val,
                    false,
                )?;
                self.stack.push(assigned);
                return Ok(());
            }
            // An accessor that is not rw answers a value: the assignment is
            // that value's (#23408).
            if !has_native_assign
                && self.has_user_method_including_role_of(
                    cls_sym,
                    if is_positional {
                        crate::sym!("AT-POS")
                    } else {
                        crate::sym!("AT-KEY")
                    },
                )
                && !self.has_user_method_including_role_of(cls_sym, assign_method_sym)
                && !self.stack.last().is_some_and(Self::is_bind_index_value)
                && self.types.instance_is_plain_user_object(&cls)
            {
                let val = self.stack.last().cloned().unwrap_or(Value::NIL);
                if let Some(result) =
                    self.try_user_assign_form_postcircumfix(&target, idx, &val, is_positional)
                {
                    let result = result?;
                    self.stack.pop();
                    self.stack.push(result);
                    return Ok(());
                }
                self.stack.pop();
                let slice = slice_keys.is_some();
                let keys = slice_keys.unwrap_or_else(|| vec![idx_arg]);
                let assigned =
                    self.assign_through_value_accessor(&target, at_method, &keys, val, slice)?;
                self.apply_pending_rw_writeback(code);
                self.stack.push(assigned);
                return Ok(());
            }
            // A `:=` element bind (`%h<c> := $x`) arrives with the RHS wrapped in
            // a bind-marker marker; route it to the class's
            // BIND-KEY/BIND-POS when declared, so the class controls the bind
            // instead of the marker being stored verbatim via ASSIGN.
            let is_bind = self.stack.last().is_some_and(Self::is_bind_index_value);
            // A user-declared 3-argument `multi sub postcircumfix:<[
            // ]>(SELF, index, value)` / `postcircumfix:<{ }>` candidate
            // intercepts a subscript ASSIGNMENT (`@obj[i] = v`) — a genuine
            // Raku multi-dispatch overload distinct from the 2-arg read-side
            // form (`vm_var_index_ops.rs`), confirmed against real `raku`
            // (assigning through a 2-arg-only candidate is a compile-time
            // SORRY there; only a matching 3-arg candidate is ever called for
            // assignment). Must be checked before the built-in
            // BIND-POS/BIND-KEY/ASSIGN-POS/ASSIGN-KEY dispatch below, mirroring
            // how the read-side postcircumfix probe precedes AT-POS/AT-KEY. Not
            // consulted for a `:=` bind, which is a separate operator.
            // See todo/deep/user-postcircumfix-index-not-dispatched-for-instances.md.
            if !is_bind
                && let Some(val_peek) = self.stack.last().cloned()
                && let Some(result) =
                    self.try_user_assign_form_postcircumfix(&target, idx, &val_peek, is_positional)
            {
                let result = result?;
                self.stack.pop();
                self.stack.push(result);
                return Ok(());
            }
            let bind_method = if is_positional {
                "BIND-POS"
            } else {
                "BIND-KEY"
            };
            let assign_method = if is_positional {
                "ASSIGN-POS"
            } else {
                "ASSIGN-KEY"
            };
            // A role-composed protocol method is visible to ordinary method
            // dispatch even when it is not recorded as a direct class method.
            // Probe the resolved candidate here so a role's default
            // `BIND-POS` (Array::Agnostic's deliberate throwing default is one
            // example) is not mistaken for an absent protocol and bypassed by
            // the generic lvalue fallback.
            let bind_method_available = is_bind
                && self
                    .resolve_method_with_owner_invocant(
                        &cls,
                        bind_method,
                        &[idx_arg.clone(), Value::NIL],
                        &target,
                    )?
                    .is_some();
            let method = if bind_method_available {
                Some(bind_method)
            } else if self.has_user_method_of(cls_sym, assign_method_sym) {
                // `$obj<k> := $v` on an object that stores through `ASSIGN-KEY`
                // but has no `BIND-KEY` cannot bind: rakudo dies `X::Bind`
                // (LibXML::Dict, `dies-ok { $dict<e> := $e }`).
                if is_bind {
                    return Err(refused_object_bind(&cls, is_positional));
                }
                Some(assign_method)
            } else {
                None
            };
            // `*-1` on an `is Array` instance reaches the method as a number.
            // A slice stores into the inherited elements without calling
            // `ASSIGN-POS`, as rakudo's Array slice does.
            let resolved = if is_positional && method.is_some() {
                self.storage_store_index(idx.clone(), &target)
            } else {
                idx.clone()
            };
            let idx = &resolved;
            if is_positional
                && method == Some(assign_method)
                && slice_keys.is_some()
                && let ValueView::Instance { attributes, .. } = target.view()
                && attributes.contains_key(crate::symbol::wk::array_storage())
            {
                let raw_val = self.stack.pop().unwrap_or(Value::NIL);
                let (val, _) = Self::unwrap_bind_index_value(raw_val);
                let assigned = self.assign_storage_elements(&attributes, idx, val)?;
                self.stack.push(assigned);
                return Ok(());
            }
            if let Some(method) = method {
                let raw_val = self.stack.pop().unwrap_or(Value::NIL);
                // Unwrap the bind marker so neither BIND-KEY nor the ASSIGN
                // fallback stores the internal wrapper pair as the value.
                let (val, bind_source) = Self::unwrap_bind_index_value(raw_val);
                if method == assign_method
                    && let Some(result) =
                        self.assign_slice_through_protocol(&target, idx, &val, is_positional)
                {
                    let result = result?;
                    self.apply_pending_rw_writeback(code);
                    self.stack.push(result);
                    return Ok(());
                }
                // Unwrap a single-element subscript list (`<baz>` parses as a
                // one-element list) to the bare key/index.
                let idx_arg = match idx.view() {
                    ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
                    ValueView::Seq(items)
                    | ValueView::HyperSeq(items)
                    | ValueView::RaceSeq(items)
                        if items.len() == 1 =>
                    {
                        items[0].clone()
                    }
                    ValueView::Slip(items) if items.len() == 1 => items[0].clone(),
                    _ => idx.clone(),
                };
                // A Pair VALUE must arrive as a positional argument, not be
                // eaten as a named arg (`$q[0] = 'qux' => 4` passes the Pair
                // to `ASSIGN-POS($i, Pair $p)`).
                let val_arg = match val.view() {
                    ValueView::Pair(k, v) => Value::value_pair(Value::str(k.clone()), v.clone()),
                    _ => val.clone(),
                };
                // `%obj<k> := $var` binds the VARIABLE: a user `BIND-KEY($k,
                // $v is rw)` / `BIND-POS` receives its container, so a later
                // `$var = ...` shows through the object (Hash::MultiValue).
                let val_arg = match bind_source.as_deref() {
                    Some(name)
                        if method != assign_method
                            && !name.starts_with(['@', '%', '&'])
                            && !crate::qualified::is_qualified_str(name) =>
                    {
                        let bare = name.trim_start_matches('$');
                        let cell =
                            self.capture_rw_arg_cell(code, bare, val.deref_container(), None);
                        if cell.is_container_ref() {
                            cell
                        } else if !code.locals.iter().any(|n| n == bare)
                            && let Some(cell) = self.capture_outer_scalar_cell(bare)
                        {
                            // A captured outer lexical (the bind runs in a
                            // closure or sub) has no slot here: its container
                            // is the env entry, promoted to a shared cell, so
                            // a later write in the declaring frame shows
                            // through the object (#21072).
                            cell
                        } else {
                            val_arg
                        }
                    }
                    _ => val_arg,
                };
                // The assignment's value is what the protocol method returns,
                // as in rakudo: `my ($node, $v) = $list[0] = 9` gets
                // Functional::LinkedList's `ASSIGN-POS` pair.
                // A typed `CArray` element store (ADR-22471 amendment 1, D5).
                if is_positional
                    && method == assign_method
                    && bind_source.is_none()
                    && let Some(result) =
                        self.try_carray_store_intrinsic(&target, &idx_arg, &val_arg)
                {
                    let result = result?;
                    self.stack.push(result);
                    return Ok(());
                }
                let args = vec![idx_arg, val_arg];
                let method_sym = if method == assign_method {
                    assign_method_sym
                } else {
                    Symbol::intern(method)
                };
                let result = match self.try_class_straight_line_method(&target, method_sym, &args) {
                    Some(result) => result?,
                    None => self.try_compiled_method_or_interpret(target, method, args)?,
                };
                // Drain the writes the callee made into the CALLER's lexicals —
                // an `is rw` parameter, a `$CALLER::x` write, or (the case that
                // exposed the gap) a resumed `CATCH` handler that ran inline at
                // a `.throw` inside the ASSIGN-KEY body and set a flag in the
                // installing frame. Every VM *call* opcode drains here; this
                // subscript-assign site dispatches a method without one, so it
                // owes the same drain.
                self.apply_pending_rw_writeback(code);
                self.stack.push(result);
                return Ok(());
            }
            // The class declares no subscript-assign method and is not a
            // container subclass, so the fallback below would REPLACE the
            // instance with a fresh Array/Hash — `$b[0].a = 11` (which the
            // compiler lowers to a mutate-then-`$b[0] = elem` write-back)
            // silently turned `$b` into an Array, and every later method call
            // on it died with "No such method ... for invocant of type
            // 'Array'". The element was already mutated in place through the
            // instance, so the write-back has nothing left to do; drop it
            // rather than clobber the variable. (Rakudo rejects a *direct*
            // `$obj[0] = v` here with "Cannot modify an immutable ..."; that is
            // a separate gap — this path cannot tell the two apart.)
            // A Match answers its captures as values.
            if cls == "Match"
                && slice_keys.is_none()
                && !self.stack.last().is_some_and(Self::is_bind_index_value)
            {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                let assigned =
                    self.assign_through_value_accessor(&target, at_method, &[idx_arg], val, false)?;
                self.stack.push(assigned);
                return Ok(());
            }
            let unsubscripted = self.object_without_subscripts(&target, is_positional);
            if self.stack.last().is_some_and(Self::is_bind_index_value)
                && (unsubscripted || self.types.instance_is_plain_user_object(&cls))
            {
                return Err(refused_object_bind(&cls, is_positional));
            }
            // An object without any subscript method is a scalar to the
            // subscript: see `scalar_subscript_protocol_error` below.
            if !unsubscripted && self.types.instance_is_plain_user_object(&cls) {
                let raw_val = self.stack.pop().unwrap_or(Value::NIL);
                let (val, _) = Self::unwrap_bind_index_value(raw_val);
                self.stack.push(val);
                return Ok(());
            }
        }
        // A subscript that names exactly ONE element assigns to a scalar slot, so
        // the assignment's rvalue is itemized just like a scalar-variable
        // assignment (`@z = (@a[0] = 1, 2)` => `@z.elems == 1`, and likewise for
        // `@a[0,]`, `%h<x>`, `%h{'x'}`). A multi-element slice (a list of indices,
        // or a Range) distributes to several elements and keeps the flat list as
        // its value. Computed from the RAW index before normalization: a range
        // (incl. the string `GenericRange` that a hash subscript enumerates into
        // several keys) is always a slice; a 1-element index list acts as a single
        // element; an itemized subscript (`@a[$(7,8,9)]`) is a single index.
        let idx_is_single_element = match idx.view() {
            ValueView::Array(items, kind) => {
                matches!(kind, crate::value::ArrayKind::ItemList) || items.len() == 1
            }
            ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
                items.len() == 1
            }
            ValueView::Slip(items) => items.len() == 1,
            ValueView::Scalar(inner) => {
                !inner.is_range() && !matches!(inner.view(), ValueView::Array(..))
            }
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. }
            | ValueView::Whatever => false,
            _ => true,
        };
        // Whether the subscript is a single SCALAR index rather than a list of
        // one. Both name one slot, so `idx_is_single_element` cannot tell them
        // apart -- and it must not, because the itemized-key logic below
        // depends on a one-element list answering "single". But raku does tell
        // them apart for the assignment's VALUE: a slice yields the list it
        // stored however short, so `(@a[0,] = 5)` is `(5,)` where
        // `(@a[0] = 5)` is a bare `5`. The raw index carries the difference --
        // `@a[0,]` arrives as a one-element non-itemized Array, `@a[0]` as a
        // bare `Int` -- and only the rvalue shape consults it.
        let idx_is_scalar_subscript = match idx.view() {
            ValueView::Array(_, kind) => kind.is_itemized(),
            ValueView::Seq(_)
            | ValueView::HyperSeq(_)
            | ValueView::RaceSeq(_)
            | ValueView::Slip(_)
            | ValueView::Whatever => false,
            _ => true,
        };
        // An *itemized* list/Range subscript is a SINGLE subscript, not a slice
        // — itemization makes it one item. A bare `@a[7,8,9] = …` stays a
        // slice. It reaches here as `ArrayKind::ItemList` or a `Scalar`-wrapped
        // list/Range.
        //
        // What "one subscript" MEANS differs by sigil, so this only numifies a
        // POSITIONAL one: `@a[$(7,8,9)]` is index 3, the `.Int` of the itemized
        // list (its element count). A HASH subscript keeps the value itself as
        // the key — `my $s = $(1, 2); %c{$s} = "x"` is `{"1 2" => "x"}` in raku
        // (and, on an object hash, the `List` really is the key). Numifying it
        // there made the key the element COUNT, so `%c{$(1, 2)}` and
        // `%c{$(3, 4)}` were the same key `"2"`.
        let idx = match idx.view() {
            ValueView::Array(items, crate::value::ArrayKind::ItemList) if is_positional => {
                Value::int(items.len() as i64)
            }
            ValueView::Scalar(inner) if is_positional && inner.is_range() => {
                Self::itemized_range_index(inner)?
            }
            ValueView::Scalar(inner)
                if is_positional && matches!(inner.view(), ValueView::Array(..)) =>
            {
                Value::int(crate::runtime::utils::value_to_list(inner).len() as i64)
            }
            _ => idx,
        };
        // `my $n; $n[0, 1] = 5, 6`, `$n[0..1] = 5, 6` and `$n[*] = 5`: the
        // variable takes a new Array, and an undefined value counts as one
        // element. So does a variable that shares its container with another
        // one (`my $q := $n; $q<a b> = 5, 6`) take its new Hash through it.
        let names_places = match idx.view() {
            ValueView::Array(_, kind) => is_positional || !kind.is_itemized(),
            ValueView::Whatever | ValueView::LazyList(_) => is_positional,
            _ => is_positional && idx.is_range(),
        };
        if names_places
            && !(is_positional && self.stack.last().is_some_and(Self::is_bind_index_value))
            && !var_name.starts_with(['@', '%', '&'])
            && self
                .place_env_get_sym(place, var_sym)
                .is_some_and(|held| is_positional || held.is_container_ref())
            && let held = self
                .place_env_get_sym(place, var_sym)
                .map_or(Value::NIL, Value::deref_container)
            && (held.descalarize().is_any_type_object()
                || is_positional && self.takes_plain_array(held.descalarize()))
            && let Some(places) = match idx.view() {
                // `$n[0..*] = 5, 6`: a lazy index names only elements that
                // exist, and the undefined value has none. `$n[0..*-1]` names
                // none either.
                ValueView::Array(places, _) if places.is_empty() => {
                    self.stack.pop();
                    self.stack.push(Value::array(Vec::new()));
                    return Ok(());
                }
                _ if idx.is_lazy_list_value()
                    || idx.is_range() && crate::builtins::is_infinite_range(&idx) =>
                {
                    self.stack.pop();
                    self.stack.push(Value::array(Vec::new()));
                    return Ok(());
                }
                ValueView::Whatever => Some(Value::array(vec![Value::int(0)])),
                ValueView::Array(..) => Some(idx.clone()),
                _ => finite_int_range_as_list(&idx),
            }
        {
            let fresh = Self::fresh_autoviv_container(is_positional);
            let shared = match self.place_env_get_sym(place, var_sym).map(Value::view) {
                Some(ValueView::ContainerRef(cell)) => Some(cell.clone()),
                _ => None,
            };
            if let Some(cell) = shared {
                let fresh = self.element_store_through_cell(&cell, fresh)?;
                Value::store_through_cell(&cell, &fresh);
                self.stack.push(Value::NIL);
            } else {
                self.store_index_zero_into_var(code, name_idx, target_slot, 0, fresh)?;
            }
            self.stack.pop();
            self.stack.push(places);
            return self.exec_index_assign_expr_named_op(
                code,
                name_idx,
                is_positional,
                target_slot,
                false,
            );
        }
        let index_target = self.place_env_get_sym(place, var_sym).cloned();
        if is_positional && let Some(target) = &index_target {
            let target = target.deref_container();
            if let Some(shape) = crate::runtime::utils::shaped_array_shape(&target)
                && shape.len() > 1
            {
                // The value lies under the index, which was taken.
                let bind = self.stack.last().is_some_and(Self::is_bind_index_value);
                let refusal = if bind {
                    super::vm_shaped_bounds::slot_refusal(&target, true, 1)
                } else if idx_is_single_element && idx_is_scalar_subscript {
                    super::vm_shaped_bounds::dimension_refusal("assign to", &shape, false, 1)
                } else if matches!(idx.view(), ValueView::Array(keys, _) if keys.is_empty()) {
                    None
                } else {
                    // The rows that a slice lists are values.
                    Some(RuntimeError::immutable_value())
                };
                if let Some(refusal) = refusal {
                    return Err(refusal);
                }
            }
            self.shaped_subscript(&target, std::slice::from_ref(&idx))?;
        }
        // `$x[*-1]` of a value that is one item is judged where it is stored
        // (`one_item_store_target`).
        let into_one_item = is_positional
            && !var_name.starts_with(['@', '%'])
            && index_target.as_ref().is_some_and(|target| {
                let target = target.deref_container();
                let target = target.descalarize();
                target.is_one_element_under_positional_subscript()
                    || self.instance_is_one_item(target)
            });
        let idx = if into_one_item {
            idx
        } else {
            self.resolve_store_index(idx, index_target.as_ref(), is_positional)
        };
        // Normalize Seq/Slip/Range index to Array for uniform handling in assignment.
        // For hash variables, expand Range indices into individual keys so that
        // `%h{^5} = (0 xx 5)` performs a hash slice assignment (5 separate keys)
        // instead of treating the stringified range as a single key.
        // Native typed arrays (e.g. `array[num]`) need numeric Range slice
        // indices expanded to an explicit index list so the slice-assign path
        // distributes each value to a single element (rather than checking the
        // whole RHS list against the scalar element type).
        let vtc_native = self
            .decl_type_constraint(decl, &var_name)
            .as_deref()
            .is_some_and(crate::runtime::native_types::is_native_array_element_type);
        // Read through a container cell: passing `@b` to a *scalar* parameter
        // boxes the caller's binding into a `ContainerRef` for writeback, and
        // from then on `self.env().get("@b")` is the cell rather than the array.
        // Everything user-visible derefs transparently (`@b.of` still answers
        // `num`), so the array kept looking native from Raku while this raw
        // `ValueView::Array` test stopped matching — and a `@b[^3] = …` Range
        // subscript silently stringified into the single key "0 1 2".
        let index_target_deref = index_target.as_ref().map(Value::deref_container);
        let into_array_storage = is_positional
            && index_target_deref.as_ref().is_some_and(|target| {
                crate::vm::vm_storage_backed_instance::storage_backed_step_target(target, true)
                    .is_some()
            });
        let ct_native = index_target_deref
            .clone()
            .and_then(|v| self.types.container_type_metadata(&v))
            .is_some_and(|info| {
                crate::runtime::native_types::is_native_array_element_type(&info.value_type)
            });
        let array_var_is_native = !var_name.starts_with('%')
            && matches!(
                index_target_deref.as_ref().map(Value::view),
                Some(ValueView::Array(..))
            )
            && (vtc_native || ct_native);
        let expand_range = var_name.starts_with('%') || array_var_is_native;
        // A finite Range subscript on a PLAIN positional array is a slice too,
        // exactly like a comma list — so expand it here and let the one slice
        // arm below both store the values and report what it stored. Left
        // unexpanded, the Range fell through to the shared tail, where
        // `idx_is_single_element` is false for a Range and the fallback simply
        // returns the raw RHS: `(@d[0..0] = 5)` answered the bare `5` where
        // rakudo answers `(5,)`, and a short RHS (`@d[0..2] = 5,`) answered
        // `(5,)` instead of the padded `(5, Any, Any)`. The multi-element case
        // only looked right by accident, the raw RHS list happening to equal
        // the stored one. (#7651; #7589 fixed the `@d[0,]` comma spelling,
        // whose root cause was a different one.)
        //
        // Guarded on a finite end: an infinite or `Whatever`-ended Range
        // (`@a[0..*]`, `@a[^Inf]`) must not be enumerated. That is the same
        // `b != i64::MAX` precedent the Buf slice arm below uses.
        let expand_positional_range = into_array_storage
            || !var_name.starts_with('%')
                && matches!(
                    index_target_deref.as_ref().map(Value::view),
                    Some(ValueView::Array(..))
                );
        let finite_positional_range = |b: i64| expand_positional_range && b != i64::MAX && b >= 0;
        let idx = match idx.view() {
            ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
                Value::array_with_kind(
                    crate::value::Value::array_arc(items.to_vec()),
                    crate::value::ArrayKind::List,
                )
            }
            ValueView::Slip(items) => Value::array_with_kind(
                crate::value::Value::array_arc(items.to_vec()),
                crate::value::ArrayKind::List,
            ),
            ValueView::Range(a, b)
                if (expand_range && b != i64::MAX) || finite_positional_range(b) =>
            {
                let items: Vec<Value> = (a..=b).map(Value::int).collect();
                Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(items)),
                    crate::value::ArrayKind::List,
                )
            }
            ValueView::RangeExcl(a, b)
                if (expand_range && b != i64::MAX) || finite_positional_range(b) =>
            {
                let items: Vec<Value> = (a..b).map(Value::int).collect();
                Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(items)),
                    crate::value::ArrayKind::List,
                )
            }
            ValueView::RangeExclStart(a, b)
                if (expand_range && b != i64::MAX) || finite_positional_range(b) =>
            {
                let items: Vec<Value> = ((a + 1)..=b).map(Value::int).collect();
                Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(items)),
                    crate::value::ArrayKind::List,
                )
            }
            ValueView::RangeExclBoth(a, b)
                if (expand_range && b != i64::MAX) || finite_positional_range(b) =>
            {
                let items: Vec<Value> = ((a + 1)..b).map(Value::int).collect();
                Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(items)),
                    crate::value::ArrayKind::List,
                )
            }
            // Non-integer (e.g. string) ranges: `%h{'x'..'z'} = ...` is a hash
            // slice over the enumerated keys `x`, `y`, `z`, not a single
            // stringified `"x y z"` key. Expand via the range's own list.
            ValueView::GenericRange { .. }
                if expand_range && !crate::runtime::utils::subscript_range_end_unbounded(&idx) =>
            {
                let items = crate::runtime::utils::value_to_list(&idx);
                Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(items)),
                    crate::value::ArrayKind::List,
                )
            }
            _ => idx,
        };
        let raw_val = self.stack.pop().unwrap_or(Value::NIL);
        let (mut val, mut bind_mode, mut bind_sources) =
            match crate::vm::vm_var_assign_ops::split_bind_index_marker(raw_val) {
                Ok((value, sources)) => (value, true, sources),
                Err(raw_val) => (raw_val, false, Vec::new()),
            };
        if bind_mode && !element_share {
            let slice = idx.is_range()
                || matches!(
                    idx.view(),
                    ValueView::Array(..)
                        | ValueView::Seq(_)
                        | ValueView::HyperSeq(_)
                        | ValueView::RaceSeq(_)
                        | ValueView::Slip(_)
                        | ValueView::LazyList(_)
                        | ValueView::Junction { .. }
                        | ValueView::Whatever
                );
            if !slice && bind_sources.len() > 1 {
                // `@a[1] := ($v, $w)`: one element takes the whole list, so
                // no single variable is its source.
                bind_sources.clear();
            }
        }
        if bind_mode
            && let Some(target) = target_slot
                .and_then(|slot| self.locals.get(slot as usize))
                .or_else(|| self.place_env_get_sym(place, var_sym))
        {
            let refusal =
                crate::vm::vm_element_reference::element_bind_refusal(target, is_positional);
            if element_share && (refusal.is_some() || target.with_deref(holds_fixed_elements)) {
                // `@t[0] = @a` over a List stores into the container it holds.
                bind_mode = false;
                bind_sources.clear();
                val = val.into_deref();
            } else if let Some(refusal) = refusal {
                return Err(refusal);
            }
        }
        // `$a[i] := v` on a `$` holding a type object: `Any.BIND-POS` wants a
        // defined invocant, so rakudo dies instead of vivifying an Array
        // (#20576). (The associative `$d<k> := v` does vivify.)
        if bind_mode
            && !element_share
            && is_positional
            && !var_name.starts_with(['@', '%'])
            && !matches!(
                idx.view(),
                ValueView::Array(..)
                    | ValueView::Seq(..)
                    | ValueView::HyperSeq(..)
                    | ValueView::RaceSeq(..)
                    | ValueView::Slip(..)
            )
            && let Some(target) = target_slot
                .and_then(|slot| self.locals.get(slot as usize))
                .cloned()
                .or_else(|| self.place_get_sym(place, &var_name, var_sym))
                .map(|v| v.deref_container().descalarize().clone())
            && matches!(target.view(), ValueView::Package(_))
        {
            let source_name = bind_sources.first().and_then(Option::as_deref);
            let result =
                self.bind_pos_on_type_object(code, &target, idx.clone(), &val, source_name)?;
            self.stack.push(result);
            return Ok(());
        }
        // A `$` holding a DEFINED value the subscript's protocol does not apply
        // to refuses the store instead of being replaced by a fresh container.
        // Restricted to a `$`/sigilless name: an `@`/`%` name's sigil already
        // fixes the container kind, and `%h<k> = v` on a real Hash is the whole
        // point. A `:=` bind is excluded -- rakudo answers a different error
        // there ("Cannot bind to Seq"), which is a separate row.
        // The VM local slot is authoritative for a lexical scalar between env
        // synchronization points, so consult it first exactly as the Range
        // guard in `exec_index_assign_expr_named_op` does; and look THROUGH the
        // `Scalar`/`ContainerRef` wrapper, or the predicate would see the
        // container rather than the value it holds.
        // An `@` name is a container of the other protocol for a key. A `%` name
        // that holds a SetHash, BagHash or MixHash is a variable with one
        // element for a positional index: `%s[0] = 5` assigns `%s`.
        if !bind_mode
            && (is_positional || !var_name.starts_with('%'))
            && !(is_positional && var_name.starts_with('@'))
            && let Some(target) = target_slot
                .and_then(|slot| self.locals.get(slot as usize))
                .cloned()
                .or_else(|| self.place_get_sym(place, &var_name, var_sym))
                .map(|v| v.deref_container().descalarize().clone())
            && (!var_name.starts_with('%')
                || crate::runtime::quanthash_elem_ref::is_mutable_quanthash(&target)
                || (is_positional && self.is_hash_object_without_positions(&target)))
            && crate::runtime::types::value_is_defined(&target)
            && let Some(err) = if is_positional
                && (is_keyed_container(&target)
                    || matches!(
                        target.view(),
                        ValueView::Version { .. } | ValueView::Pair(..) | ValueView::ValuePair(..)
                    )
                    || self.is_hash_object_without_positions(&target))
            {
                // A Hash, a QuantHash, a Pair or a Version is not Positional:
                // index 0 is the variable that holds it.
                Some(RuntimeError::assignment_ro_value(target.clone()))
            } else {
                self.scalar_subscript_protocol_error(&target, is_positional)
            }
        {
            // rakudo's `Any.ASSIGN-POS` stores through `AT-POS`, and a defined
            // scalar's `AT-POS(0)` is its own container: `$x[0] = v` assigns
            // the variable, as `$x = v` does (type check included), and any
            // other index is out of range `0..0` (#18952).
            if is_positional && !matches!(idx.view(), ValueView::Str(_) | ValueView::Package(_)) {
                let val = match self.one_item_store_target(&target, &idx)? {
                    OneItemStore::Item => val,
                    OneItemStore::Slice(0) => {
                        self.stack
                            .push(crate::vm::vm_one_item_subscript::empty_slice_value());
                        return Ok(());
                    }
                    // `$x[0,] = v`: the slice is the variable alone.
                    OneItemStore::Slice(1) => {
                        let first = crate::runtime::utils::value_to_list(&val.into_deref());
                        first.into_iter().next().unwrap_or(Value::NIL)
                    }
                    OneItemStore::Slice(_) | OneItemStore::Pairs => {
                        return Err(RuntimeError::new("Cannot assign to an immutable value"));
                    }
                };
                return self.store_index_zero_into_var(code, name_idx, target_slot, 0, val);
            }
            return Err(err);
        }
        // An element ASSIGNMENT stores a COPY of the value; only the `:=` bind
        // handled just above aliases. The RHS can still BE a first-class element
        // cell whenever it came from a read that does not decontainerize (a
        // method return, most visibly `.value` on a Pair carrying an element
        // container, ADR-0036), and storing that cell would make every later
        // write to the source rewrite this element. Pinned by
        // `t/pairs-element-container.t`.
        let val = if bind_mode {
            val
        } else {
            val.into_copied_element()
        };
        // Assigning Nil to a container element resets it to its default:
        // ADR-0049 slice 4 -- routed through the same `assign_store_nil_default`
        // helper slice 3 uses for whole-container (list-)assignment, so an
        // element-assign and a list-assign to the same container agree on
        // priority: the container's OWN embedded state (an explicit
        // `is default(...)` value, then declared element-type metadata, which
        // also covers a native element's zero fill) first -- this is what
        // makes a bound alias (`my @a is default(42) = 1,2,3; my @b := @a;
        // @b[1] = Nil`) see `@a`'s default even though `@b` has no name-keyed
        // entry of its own -- and only when the container carries neither does
        // it fall back to the target NAME's own declared default/constraint
        // (raku: `@a[0] = Nil; @a[0]` is Any for a plain untyped element). An
        // `is default(Nil)` container genuinely stores Nil. A `:=` bind
        // replaces the container, so Nil stays Nil there.
        //
        // An element `:=`-bound to a variable that carries its own `of`
        // constraint or `is default` is that variable's container (#11810): the
        // cell, not the aggregate, decides the `Nil` reset and the type check.
        let bound_cell = if bind_mode {
            None
        } else {
            index_target_deref.as_ref().and_then(|container| {
                self.element_cell_with_metadata(container, &idx, is_positional)
            })
        };
        if let Some(cell) = &bound_cell
            && cell.is_readonly()
            && index_target_deref
                .as_ref()
                .is_some_and(crate::runtime::utils::is_shaped_array)
        {
            return Err(RuntimeError::assignment_ro_value(cell.load()));
        }
        // A row stored into a jagged array (`@a[1] = (1, 2)`, #19282) becomes a
        // row of its row shape, as rakudo's STORE of the row makes it.
        let val = match index_target_deref.as_ref() {
            Some(container) if is_positional && !bind_mode => {
                self.jagged_row_store_value(container, &idx, val)?
            }
            _ => val,
        };
        let val = if let Some(cell) = &bound_cell {
            self.element_store_through_cell(cell, val)?
        } else if !bind_mode
            && let Some(quanthash) = index_target_deref
                .as_ref()
                .filter(|held| crate::runtime::quanthash_elem_ref::is_mutable_quanthash(held))
        {
            // A slice store settles the weight of each key below.
            if super::vm_subscript_invocant_ref::selects_a_slice(&idx) {
                val
            } else {
                self.settle_weight(quanthash, val)?
            }
        } else if crate::value::native_store_refuses(&val) && !bind_mode {
            let container = self
                .place_get_sym(place, &var_name, var_sym)
                // `my $v; $v[2] = Nil`: the store creates the container.
                .filter(holds_a_container)
                .unwrap_or_else(|| {
                    if is_positional {
                        Value::real_array(Vec::new())
                    } else {
                        Value::hash(ValueMap::default())
                    }
                });
            let default = self
                .assign_store_nil_default(decl, &var_name, &container)
                .map_err(|native| {
                    // A native element refuses a `Nil` (#21189) and a type
                    // object (#21395).
                    let i = match idx.view() {
                        ValueView::Int(i) => i,
                        _ => crate::value::numeric_coerce::to_int(&idx),
                    };
                    native
                        .with_got(val.clone())
                        .into_error(crate::value::NativeNilStoreOp::Element(i))
                })?;
            if val.is_nil() {
                self.list_element_nil(&container, &idx)?.unwrap_or(default)
            } else {
                val
            }
        } else {
            val
        };
        // A bind without a named source container holds the value itself.
        // BIND-POS/BIND-KEY make that element read-only for every value kind,
        // including Blocks, objects and computed aggregates. A source that
        // already supplies its own cell keeps that cell through bound_element.
        let readonly_code_source_without_cell = bind_sources
            .first()
            .and_then(Option::as_deref)
            .is_some_and(|name| {
                name.starts_with('&')
                    && self.lexicals.is_readonly(name)
                    && !matches!(
                        self.env().get(name).map(Value::view),
                        Some(ValueView::ContainerRef(_))
                    )
            });
        // An `@`/`%` source (`%h<a> := @s`) binds the aggregate object itself,
        // not the variable's container: the element reads and iterates as that
        // Array/Hash, and a later `%h<a> = 4` dies instead of reassigning `@s`
        // (#18566).
        // An `=` share (`@aoa[0] = @row`, compiled as a bind with
        // `element_share`) keeps the shared cell instead.
        let aggregate_source = bind_mode
            && !element_share
            && matches!(bind_sources.as_slice(),
                [Some(name)] if name.starts_with(['@', '%']) && !name.contains('\0'));
        // Each slot of a slice takes an element of the source, container
        // included: `%h<a b> := @a` leaves `@a` itself alone.
        let element_cells =
            (bind_mode && !element_share && idx_is_slice && bind_sources.len() <= 1)
                .then(|| Self::array_element_cells(&val.clone().into_deref().into_descalarized()))
                .flatten();
        let val = match element_cells {
            Some(cells) => {
                bind_sources.clear();
                Value::array(cells)
            }
            None => val,
        };
        let mut val = if bind_mode
            && !idx_is_slice
            && !matches!(idx.view(), ValueView::LazyList(_))
            && (bind_sources.iter().all(|s| s.is_none())
                || readonly_code_source_without_cell
                || aggregate_source)
            && !matches!(val.view(), ValueView::HashEntryRef { .. })
        {
            Value::bound_element(if aggregate_source {
                val.into_deref()
            } else {
                val
            })
        } else {
            val
        };
        // `$vec[1] = x` / `$vec[1]--` on an `is Array` subclass instance held in
        // a scalar: write into the backing `__mutsu_array_storage` element in
        // place, instead of the associative path treating the instance as a hash
        // store (which would spuriously create an attribute keyed by the index).
        if is_positional
            && !bind_mode
            // A closure-captured `@`-variable is held behind a shared cell;
            // the instance inside it is the target all the same (#10356).
            && let Some(inst) = self.place_env_get_sym(place, var_sym).map(Value::deref_container)
            && let ValueView::Instance { attributes, .. } = inst.view()
            && attributes.contains_key(crate::symbol::wk::array_storage())
        {
            let assigned = self.assign_storage_elements(&attributes, &idx, val)?;
            self.stack.push(assigned);
            return Ok(());
        }
        // `$vec[1] := $x` on an `is Array` subclass instance held in a scalar:
        // the element becomes the source variable's container (a shared cell),
        // installed in the backing storage in place, as a plain Array's `:=`
        // does. Without this the bind fell to the associative path, which
        // spuriously created an attribute keyed by the index (#12907).
        if is_positional
            && bind_mode
            && let Some(inst) = self
                .place_env_get_sym(place, var_sym)
                .map(Value::deref_container)
            && matches!(&inst.view(), ValueView::Instance { attributes, .. }
                if attributes.contains_key(crate::symbol::wk::array_storage()))
        {
            let key = crate::runtime::utils::to_int(&idx);
            if key >= 0 {
                let (bound, promoted) = match bind_sources.first() {
                    Some(Some(source_name)) if !source_name.contains('\0') => {
                        match self.bind_source_container(source_name) {
                            Some(cell) => (Value::container_ref(cell), None),
                            _ => {
                                let cell = self.promote_bind_source_cell(source_name, val.clone());
                                (Value::container_ref(cell), Some(source_name.clone()))
                            }
                        }
                    }
                    _ => (val.clone(), None),
                };
                if crate::vm::vm_storage_backed_instance::store_into_storage_backed_instance(
                    &inst,
                    &key.to_string(),
                    true,
                    bound.clone(),
                    true,
                )? {
                    if let Some(src) = promoted {
                        self.set_env_with_main_alias(&src, bound.clone());
                        self.update_local_if_exists(code, &src, &bound);
                    }
                    self.stack.push(val);
                    return Ok(());
                }
            }
        }
        // `$h1{"a"} = 1` / `$h1{"a"} := $x` on an `is Hash`/`is Map` subclass
        // instance held in a scalar: delegate through ASSIGN-KEY/BIND-KEY on
        // the backing `__mutsu_hash_storage`, instead of falling through to
        // the plain-Hash coercion further below (which would REPLACE the
        // instance with a fresh Hash, losing its class identity — the
        // Associative twin of the positional block above).
        if !is_positional
            && let Some(inst) = self.place_env_get_sym(place, var_sym).map(|held| {
                // A `:=`-bound local's slot holds the instance in a container
                // cell; storing past the cell kept the class (#21626).
                match held.view() {
                    ValueView::ContainerRef(_)
                        if matches!(held.deref_container().view(), ValueView::Instance { .. }) =>
                    {
                        held.deref_container()
                    }
                    _ => held.clone(),
                }
            })
            && (matches!(inst.view(), ValueView::Instance { .. })
                || Self::hash_pun_inner(&inst).is_some())
        {
            let key_val = match idx.view() {
                ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
                _ => idx.clone(),
            };
            // A package stash publishes an `our` scalar as the variable's own
            // cell: `$stash<$v> = 1` stores through it (#16920).
            if !bind_mode
                && let Some(mut cell) =
                    crate::vm::vm_index_var_ref::stash_element_cell(&inst, &key_val)
            {
                Value::assign_element_slot(&mut cell, val.clone());
                self.stack.push(val.clone());
                return Ok(());
            }
            // `$stash<k> := v` / `$stash<k> = v` on a stash held in a variable
            // (`my $WHO = Pkg.WHO`) installs the symbol in the package, exactly
            // as `Pkg.WHO.BIND-KEY(k, v)` does: the stash is the package's live
            // symbol table, not a copy.
            if let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = inst.view()
                && is_stash_class_name(class_name.as_str())
                // A package's stash only: a free-standing `Stash.new` is a
                // Hash-backed instance with no package behind it.
                && attributes
                    .as_map()
                    .get("name")
                    .is_some_and(|name| !name.to_string_value().is_empty())
                && Self::is_stash_entry_key(&key_val.to_string_value())
            {
                let source = match bind_sources.first() {
                    Some(Some(name)) if bind_mode && !name.contains('\0') => Some(name.as_str()),
                    _ => None,
                };
                let bound = self.bind_stash_key(
                    Some(code),
                    &inst,
                    &key_val.to_string_value(),
                    val.clone(),
                    source,
                )?;
                self.stack.push(bound);
                return Ok(());
            }
            // `$h<a b> = 1, 2`: one store per key.
            if !bind_mode && let Some(keys) = slice_keys(&idx) {
                let mut values = self.slice_source_values(&val, keys.len())?.into_iter();
                let mut assigned = Vec::with_capacity(keys.len());
                for key in keys {
                    // A key without a value gets the element default, as `Nil` does.
                    let args = [key, values.next().unwrap_or(Value::NIL)];
                    let stored = match self.try_hash_storage_delegate_mut(
                        &var_name,
                        &inst,
                        "ASSIGN-KEY",
                        &args,
                    ) {
                        Some(stored) => Some(stored),
                        None => self.try_baggy_storage_delegate_mut(
                            &var_name,
                            &inst,
                            "ASSIGN-KEY",
                            &args,
                        ),
                    };
                    let Some(stored) = stored else {
                        break;
                    };
                    assigned.push(stored?);
                }
                if !assigned.is_empty() {
                    self.stack.push(Value::array(assigned));
                    return Ok(());
                }
            }
            let method = if bind_mode { "BIND-KEY" } else { "ASSIGN-KEY" };
            // A `:=` binds the element to the source variable's container,
            // as it does on a plain Hash: share a cell with the source so a
            // later write to either side reaches the other.
            let (bound, promoted) = match bind_sources.first() {
                Some(Some(source_name)) if bind_mode && !source_name.contains('\0') => {
                    match self.bind_source_container(source_name) {
                        Some(cell) => (Value::container_ref(cell), None),
                        _ => {
                            let cell = self.promote_bind_source_cell(source_name, val.clone());
                            (Value::container_ref(cell), Some(source_name.clone()))
                        }
                    }
                }
                _ => (val.clone(), None),
            };
            let delegate_args = [key_val, bound.clone()];
            if let Some(result) =
                self.try_hash_storage_delegate_mut(&var_name, &inst, method, &delegate_args)
            {
                if let Some(src) = promoted {
                    self.set_env_with_main_alias(&src, bound.clone());
                    self.update_local_if_exists(code, &src, &bound);
                }
                self.stack.push(result?);
                return Ok(());
            }
            // The QuantHash twin — `%b<a> = 5` on an `is BagHash` subclass
            // instance writes the weight into the backing `__baggy_data__`.
            if let Some(result) =
                self.try_baggy_storage_delegate_mut(&var_name, &inst, method, &delegate_args)
            {
                self.stack.push(result?);
                return Ok(());
            }
        }
        // Map containers are immutable - prevent assignment and binding to keys.
        let is_shadowing_user_class = matches!(
            self.place_env_get_sym(place, var_sym).map(Value::view),
            Some(ValueView::Instance { class_name, .. })
                if self.is_container_subclass(class_name.as_str())
        );
        // The `my %m is Map` of the running routine's own unit is not in the
        // env.
        if declared_type.is_none()
            && let Some(map) = self.bound_positional_store_holder(code, &var_name, var_sym)
            && map.is_immutable_map()
        {
            if bind_mode {
                return Err(RuntimeError::typed(
                    "X::Bind",
                    [("target".to_string(), Value::str_from("Map"))]
                        .into_iter()
                        .collect(),
                ));
            }
            let stored = self.store_into_map_entries("Map", &map, &idx, val)?;
            self.stack.push(stored);
            return Ok(());
        }
        if declared_type.as_deref().is_some_and(|t| t == "Map") && !is_shadowing_user_class {
            if bind_mode {
                // rakudo's `Map.BIND-KEY` names the type, not the variable
                // ("Cannot bind to Map").
                return Err(RuntimeError::typed(
                    "X::Bind",
                    [("target".to_string(), Value::str_from("Map"))]
                        .into_iter()
                        .collect(),
                ));
            } else {
                let map = self
                    .place_env_get_sym(place, var_sym)
                    .map(Value::deref_container);
                let Some(map) = map else {
                    return Err(RuntimeError::assignment_ro_typename("Map", "Map"));
                };
                let stored = self.store_into_map_entries("Map", &map, &idx, val)?;
                self.stack.push(stored);
                return Ok(());
            }
        }
        // A Pair value (either flavour) answers `<key>` element access
        // (`(a => 1)<a>` reads its own `.value`, any other key reads Nil).
        // Raku's Associative subscript protocol on a Pair has no writable
        // element SLOT — `AT-KEY` hands back `.value` itself — so the store is
        // that value's own business: an `Array`/`Hash` takes it (the arm just
        // below), and everything else dies. Binding into one is rejected
        // outright, regardless of whether the binding itself is `constant`.
        // `my $p = a => 1; $p<a> = 9` dies with "Cannot modify an immutable
        // Int (1)" in raku for a completely ordinary (non-constant) `my $p`.
        // `my $p = (c => [1,2]); $p<c> = [3,4]` STOREs into the Array the Pair
        // holds, leaving the Pair itself (and every other alias of that Array)
        // in place.
        // The variable may hold its value in a container (a `\h` bound to it, a
        // captured variable).
        let held_pair = self
            .place_env_get_sym(place, var_sym)
            .filter(|t| {
                t.with_deref(|held| {
                    matches!(
                        held.descalarize().view(),
                        ValueView::Pair(..) | ValueView::ValuePair(..)
                    )
                })
            })
            .map(|t| t.deref_container().into_descalarized());
        if !bind_mode
            && let Some(aggregate) = held_pair.as_ref().and_then(|t| {
                Self::pair_subscript_aggregate(t, Some(idx.to_string_value().as_str()))
            })
        {
            store_into_pair_aggregate(&aggregate, val.clone());
            self.stack.push(val);
            return Ok(());
        }
        if let Some(target_val) = &held_pair
            && let Some((pair_key, pair_value)) = match target_val.view() {
                ValueView::Pair(k, v) => Some((k.clone(), v.clone())),
                ValueView::ValuePair(k, v) => Some((k.to_string_value(), v.clone())),
                _ => None,
            }
        {
            if bind_mode && is_positional {
                return Err(RuntimeError::bind_lhs());
            }
            if bind_mode {
                return Err(RuntimeError::typed(
                    "X::Bind",
                    [(
                        "message".to_string(),
                        Value::str("Cannot bind to Pair".to_string()),
                    )]
                    .into_iter()
                    .collect(),
                ));
            }
            // A slice stops at its first key.
            let first_key = match idx.view() {
                ValueView::Array(keys, kind) if !kind.is_itemized() => {
                    keys.first().map(Value::to_string_value)
                }
                _ => None,
            };
            let key = first_key.unwrap_or_else(|| idx.to_string_value());
            let elem_value = if pair_key == key {
                pair_value.deref_container()
            } else {
                Value::NIL
            };
            let message = if matches!(elem_value.view(), ValueView::Nil) {
                "Cannot modify an immutable Nil value".to_string()
            } else {
                format!(
                    "Cannot modify an immutable {} ({})",
                    crate::runtime::utils::value_type_name(&elem_value),
                    elem_value.to_string_value()
                )
            };
            let mut attrs = ValueMap::default();
            attrs.insert("message".to_string(), Value::str(message));
            attrs.insert("value".to_string(), elem_value);
            return Err(RuntimeError::typed("X::Assignment::RO", attrs));
        }
        // Mix/Set/Bag: prevent auto-vivification of undefined typed variables.
        // When `my Mix $m; $m<key> = val`, the variable is undefined (Nil or
        // type object) but has an immutable type constraint.
        {
            let current_val = self.place_env_get_sym(place, var_sym).cloned();
            let is_undefined = current_val.is_none()
                || matches!(current_val.as_ref().map(Value::view), Some(ValueView::Nil))
                || matches!(
                    current_val.as_ref().map(Value::view),
                    Some(ValueView::Package(_))
                );
            if is_undefined {
                let constraint_owned = self.decl_type_constraint(decl, &var_name);
                let type_name_check = declared_type.as_deref().or(constraint_owned.as_deref());
                if type_name_check.is_some_and(|t| matches!(t, "Mix" | "Set" | "Bag")) {
                    let type_name = type_name_check.unwrap_or("Mix");
                    return Err(RuntimeError::new(format!(
                        "Cannot auto-vivify an immutable {}",
                        type_name
                    )));
                }
            }
        }
        // Immutable List/Range containers - prevent assignment and binding.
        // Read through a capture cell: `my @l := (1, 2, 3)` captured by an
        // escaping closure is a shared `ContainerRef` (#9488).
        if let Some(target_val) = self
            .place_env_get_sym(place, var_sym)
            .map(Value::deref_container)
            && holds_fixed_elements(&target_val)
        {
            if bind_mode {
                // rakudo's List/Range have no BIND-POS slot, so the bind
                // dies with a target-less X::Bind ("Cannot use bind
                // operator with this left-hand side").
                return Err(RuntimeError::typed("X::Bind", ValueMap::default()));
            }
            // A List is immutable as a *container* — its element slots cannot
            // be replaced — but an element that IS a container is writable
            // through that container, which is exactly what makes `my $a = 1;
            // my $l = ($a, $b); $l[0] = 9` write `$a` in Raku. Two spellings
            // reach here: an itemized `Scalar` element (`List.new: 1, 2, my $
            // = 3`) and a shared `ContainerRef` cell (a List literal's
            // variable element, or a `return-rw $a, $b` result).
            let list_container_hit = if let ValueView::Array(items, kind) = target_val.view()
                && (kind == crate::value::ArrayKind::List
                    || kind == crate::value::ArrayKind::ItemList)
                && let Some(i) = crate::vm::vm_var_multidim_helpers::index_to_usize(&idx)
                && matches!(
                    items.get(i).map(Value::view),
                    Some(
                        ValueView::Scalar(_)
                            | ValueView::ContainerRef(_)
                            | ValueView::HashEntryRef { .. }
                    )
                ) {
                Some((items.clone(), i, kind))
            } else {
                None
            };
            if let Some((items, i, kind)) = list_container_hit {
                // The deferred token of a missing element (`my \x = @a[1, 2];
                // x[0] = 5`), bare or in a cell: the write creates it.
                let token = items.get(i).and_then(|slot| match slot.view() {
                    ValueView::HashEntryRef { .. } => Some(slot.clone()),
                    ValueView::ContainerRef(cell) => Some(cell.load())
                        .filter(|held| matches!(held.view(), ValueView::HashEntryRef { .. })),
                    _ => None,
                });
                if let Some(token) = token {
                    let cell = self.store_into_missing_element(&token, val)?;
                    self.stack.push(cell.load());
                    return Ok(());
                }
                // A Scalar holds a list as an item.
                let val = val.itemize_for_element_store();
                // Write through the element's container in place.
                // SAFETY: aliased in-place mutation of a shared list backing;
                // see `gc_contents_mut`. No borrow into the items is live
                // across the write. (The old code cast the `ArrayData` pointer
                // straight to `*mut Vec<Value>`, assuming `items` sits at
                // offset 0; this types it properly as `&mut ArrayData`.)
                let data = unsafe { crate::value::gc_contents_mut(&items) };
                if let Some(ValueView::ContainerRef(cell)) = data.get(i).map(Value::view) {
                    // A shared cell keeps its identity: every other alias of
                    // the same variable observes the write.
                    cell.store(val.clone());
                } else {
                    // A fresh `Scalar` is neither `Nil` nor a type object,
                    // so the store primitive neither decays nor refuses it.
                    let _ = data.store_elem(i, Value::scalar(val.clone()), kind, |t| {
                        self.nominal_element_type_object(t)
                    });
                }
                self.stack.push(val);
                return Ok(());
            }
            if let Some(stored) = self.store_list_slice(&target_val, &idx, &val)? {
                self.stack.push(stored);
                return Ok(());
            }
            return Err(self.refuse_list_store(&target_val, &idx).storing(val));
        }
        // Buf/Blob element and slice assignment (`$b[i] = v` / `$b[i,j] = v,w`):
        // mutate the element storage in place through the instance's
        // shared attribute cell. Buf identity lives in that cell (not the
        // variable slot it happens to be stored in), so no `env_root_descended_mut`
        // rebind is needed — a `with_buf_elems_mut` write is visible to every alias.
        // `:=`-binding to a Buf index is not handled here (falls through to the
        // generic path below, unchanged from before this fix).
        // An `is rw` scalar parameter holding a Buf/Blob is bound through a
        // `ContainerRef` cell, not the raw Instance — the parent frame's
        // `Buf.new(...)` value stays where it is, and the cell just lets the
        // callee write through it. Deref one level before classifying the
        // target so this lane still recognizes it as a Buf; the Buf's
        // element storage node is itself Gc-shared (see `with_buf_elems_mut`
        // / `put_bytes` in `value_buf.rs`), so mutating through the deref'd
        // Instance's (cheaply cloned) attributes is visible to every alias —
        // no cell rebind is needed. Without this, the classification below
        // missed the Buf and fell into the array-autoviv lane, replacing the
        // caller's Buf with a fresh Array (`sub f($d is rw) { $d[0] = 3 }`).
        let rw_buf_instance = match self.place_env_get_sym(place, var_sym).map(Value::view) {
            Some(ValueView::ContainerRef(cell)) => {
                let inner = cell.lock().unwrap();
                matches!(inner.view(), ValueView::Instance { .. }).then(|| inner.clone())
            }
            _ => None,
        };
        if bind_mode
            && rw_buf_instance
                .as_ref()
                .or_else(|| self.place_env_get_sym(place, var_sym))
                .is_some_and(crate::runtime::buf_elements::is_buffer_with_elements)
        {
            return Err(RuntimeError::bind_lhs());
        }
        if !bind_mode
            && let Some(ValueView::Instance {
                attributes,
                class_name,
                ..
            }) = rw_buf_instance
                .as_ref()
                .map(Value::view)
                .or_else(|| self.place_env_get_sym(place, var_sym).map(Value::view))
        {
            let cn = class_name.resolve();
            // Storage-backed instances only. An **unmanaged** `CArray` — a
            // `nativecast`ed handle — shares the class-name shape but keeps its
            // elements in C memory, so it must fall through to the address path
            // below; writing through this one would silently drop the assignment.
            if crate::runtime::utils::is_native_elems_class(&cn)
                && crate::value::value_buf::has_buf_elems(&attributes)
            {
                let class = class_name.as_str();
                let attributes = attributes.clone();
                let stored =
                    self.store_buffer_elements(class, &attributes, &idx, val, is_positional)?;
                self.stack.push(stored);
                return Ok(());
            }
        }
        // A `CArray[T]` *native handle* (`nativecast(CArray[T], $ptr)`):
        // element assignment writes into native memory — the mirror of the
        // read arm in vm_var_index_ops.rs. Without this the generic fallback
        // below would replace the handle with a plain Raku Array, silently
        // dropping the address (DBDish::mysql pokes result-length buffers
        // through such casts).
        if !bind_mode {
            let carray_target = match self.place_env_get_sym(place, var_sym).map(Value::view) {
                Some(ValueView::Instance {
                    attributes,
                    class_name,
                    ..
                }) if attributes.contains_key("address") => {
                    let cn = class_name.resolve();
                    cn.strip_prefix("CArray[")
                        .and_then(|s| s.strip_suffix(']'))
                        .map(|e| {
                            (
                                e.to_string(),
                                attributes
                                    .as_map()
                                    .get("address")
                                    .map(|v| crate::runtime::to_int(v) as usize)
                                    .unwrap_or(0),
                            )
                        })
                }
                _ => None,
            };
            if let Some((elem, base)) = carray_target
                && let Some(pos) = crate::vm::vm_var_multidim_helpers::index_to_usize(&idx)
                && self
                    .native_carray_element_assign(&elem, base, pos, &val)
                    .is_some()
            {
                self.stack.push(val);
                return Ok(());
            }
        }
        let encoded_idx = crate::vm::vm_var_index_tracking::encode_element_index(&idx);
        // The same refusal for an entry `%h.BIND-KEY($k, 42)` bound to a bare
        // value: that entry is a read-only cell rather than a name-keyed marker.
        if !bind_mode
            && !is_positional
            && let Some(held) = self.hash_element_readonly_bound(place, &var_name, &idx)
        {
            return Err(Self::refuse_element_store(held).storing(val));
        }
        // And for an element `@a.BIND-POS($i, 42)` bound (#10924).
        if !bind_mode
            && is_positional
            && let Some(held) = self.array_element_readonly_bound(place, &var_name, &idx)
        {
            return Err(Self::refuse_element_store(held).storing(val));
        }
        // Native typed arrays store unboxed scalars and cannot bind containers to
        // their elements: `my num @a; @a[0] := $x` is illegal.
        if bind_mode
            && var_name.starts_with('@')
            && let Some(constraint) = self.decl_type_constraint(decl, &var_name)
            && crate::runtime::native_types::is_native_array_element_type(&constraint)
        {
            return Err(RuntimeError::typed_msg(
                "X::Bind",
                format!(
                    "Cannot bind to a native {} array",
                    crate::runtime::native_types::native_family_name(&constraint)
                ),
            ));
        }
        self.place_pull_slot(place, code, eff_slot, &var_name);
        // Junction autothreading: when writing back with a junction index,
        // expand the junction and assign each element separately.
        if let ValueView::Junction {
            values: junc_keys, ..
        } = idx.view()
        {
            let junc_vals = if let ValueView::Junction { values: jv, .. } = val.view() {
                jv.clone()
            } else {
                // Same value for all junction elements
                Arc::new(vec![val.clone(); junc_keys.len()])
            };
            for (i, key) in junc_keys.iter().enumerate() {
                let v = junc_vals.get(i).cloned().unwrap_or(Value::NIL);
                let k = key.to_string_value();
                if var_name.starts_with('%') {
                    // Descend through any `:=`-bound `ContainerRef` cell so the
                    // junction write reaches the shared container (otherwise it
                    // would detach the bind by overwriting the cell with a fresh
                    // hash — see `my %h := %g; %h{'x'|'y'} = v`).
                    if !matches!(
                        self.place_root_mut(place, &var_name)
                            .as_deref_mut()
                            .map(|c| c.view()),
                        Some(ValueView::Hash(_))
                    ) {
                        self.place_env_insert(place, &var_name, Value::hash(ValueMap::default()));
                    }
                    if let Some(container) = self.place_root_mut(place, &var_name).as_deref_mut() {
                        let _ = container.with_hash_mut(|hash| {
                            let h = crate::value::gc_data_mut(hash);
                            h.insert(k, v);
                        });
                    }
                } else if let Some(idx_usize) =
                    crate::vm::vm_var_multidim_helpers::index_to_usize(key)
                {
                    // For array variables with junction index, use numeric indices
                    // (descend through any `:=`-bound cell, same as the hash arm).
                    // The clone shares the node, so the write lands in place
                    // (container identity, §3) while `self` stays free for
                    // the element type's nominal default.
                    let container = self.place_root_mut(place, &var_name).as_deref().cloned();
                    container
                        .and_then(|container| {
                            container.with_array_inplace(|arr, kind| -> Result<(), RuntimeError> {
                                let fill = arr.gap_fill(native_fill.clone());
                                Self::autoviv_grow(arr, idx_usize + 1, fill)?;
                                // A `Nil` decays to the element default
                                // (ADR-0049); a native element refuses it.
                                arr.store_elem(idx_usize, v, kind, |t| {
                                    self.nominal_element_type_object(t)
                                })
                                .map_err(|native| {
                                    native.into_error(crate::value::NativeNilStoreOp::Element(
                                        idx_usize as i64,
                                    ))
                                })
                            })
                        })
                        .transpose()?;
                }
            }
            self.stack.push(val);
            return Ok(());
        }
        match idx.view() {
            // Top-level lazy index list: `@a[lazy 1,2,(4,5)] = ...`. Mirrors the
            // `Array` slice arm below but for a bare `LazyList` subscript
            // (not wrapped in an outer Array) — the whole list is genuinely lazy,
            // so distribution into ITS direct leaves stops at the container's
            // current length (`assign_slice_key_tree`), while any plain nested
            // sublist inside it (like `(4,5)` above) still extends normally.
            ValueView::LazyList(_) if is_positional && var_name.starts_with('@') => {
                let needed = crate::runtime::utils::MAX_LAZY_RANGE_PREFIX as usize;
                let vals = if bind_mode {
                    self.assignment_rhs_values(&val)?
                } else {
                    self.slice_source_values(&val, needed)?
                };
                let top_tree = self.build_slice_key_tree(&idx)?;
                if let Some(container) = self.place_root_mut(place, &var_name).as_deref_mut()
                    && matches!(container.view(), ValueView::Array(..))
                {
                    let boundary_len = if let ValueView::Array(items, ..) = container.view() {
                        items.len()
                    } else {
                        0
                    };
                    // Bind (`:=`) writes every index with no boundary truncation
                    // and returns write-time values, so grow to the largest index
                    // across ALL leaves; assignment (`=`) uses the lazy-origin
                    // boundary rule.
                    let max_index = if bind_mode {
                        slice_key_tree_max_index_all(&top_tree)
                    } else {
                        slice_key_tree_max_index(&top_tree)
                    };
                    if let Some(max_idx) = max_index {
                        container
                            .with_array_mut(|items, _| -> Result<(), RuntimeError> {
                                let arr = crate::value::gc_data_mut(items);
                                let fill = arr.gap_fill(native_fill.clone());
                                Self::autoviv_grow(arr, max_idx + 1, fill)?;
                                Ok(())
                            })
                            .transpose()?;
                    }
                    let mut vals_iter = vals.into_iter();
                    let mut marks: Vec<String> = Vec::new();
                    let result = if bind_mode {
                        bind_slice_key_tree(container, &top_tree, &mut vals_iter, &mut marks)?
                    } else {
                        assign_slice_key_tree(
                            container,
                            &top_tree,
                            boundary_len,
                            false,
                            &mut vals_iter,
                            &mut marks,
                        )?;
                        read_slice_key_tree(container, &top_tree, boundary_len)
                    };
                    for encoded in marks {
                        self.mark_initialized_index(place, &var_name, encoded);
                    }
                    // Early return (like the `Array` slice arm), so repeat
                    // the locals resync the shared tail would otherwise do.
                    self.place_sync_slot(place, code, eff_slot, &var_name);
                    self.stack.push(result);
                    return Ok(());
                }
                // Not an array container after all (e.g. a hash) — fall through
                // to the shared generic tail below.
            }
            // An ITEMIZED aggregate is ONE hash key, not a slice:
            // `my $s = $(1, 2); %c{$s} = "x"` is `{"1 2" => "x"}` in raku,
            // while the non-itemized `%c{(1, 2)}` really does slice. Without
            // the guard this arm took every list-shaped index, so `%c{$s}`
            // assigned to each element in turn and the last one won
            // (`{"2" => "x"}`), and a key-constrained hash reported the LAST
            // ELEMENT's type ("expected List:D but got Int (2)"). Falling
            // through leaves the whole value as the key, which is what both
            // the `.Str` key of a plain hash and the `.WHICH` key of an object
            // hash need. Positional subscripts are unaffected: `@a[$(1, 2)]`
            // is a single numeric index in raku too. (An itemized hash index
            // is in fact already normalized to a `Scalar` at the top of this
            // opcode; the guard states the rule where the slice decision is
            // made, so an `ItemList` that reaches here unnormalized by some
            // other route is still handled.)
            ValueView::Array(keys, kind) if is_positional || !kind.is_itemized() => {
                // Read every key before the first store: `@a[@a] = …` and
                // `@a[@a.sort] = …` hold the elements this assignment changes.
                let keys: Vec<Value> = keys.iter().cloned().map(Value::into_deref).collect();
                // A nested sublist key (`@a[1,(lazy 3,4,5)] = ...`) must be
                // resolved to a `SliceKeyTree` BEFORE `env_root_descended_mut`
                // takes out a `&mut Value` borrow on `self.env` below — forcing
                // a nested `LazyList` needs `&mut self`, which would otherwise
                // conflict with that borrow. Detecting it is also cheap (a pure
                // read of `keys`, no `&mut self` needed) and is computed first
                // so the RHS pull below can be bounded by it.
                let has_nested_key = keys.iter().any(|k| {
                    matches!(
                        k.view(),
                        ValueView::Array(..)
                            | ValueView::Seq(..)
                            | ValueView::HyperSeq(..)
                            | ValueView::RaceSeq(..)
                            | ValueView::Slip(..)
                            | ValueView::LazyList(..)
                    )
                });
                // A slice assignment never reads past `keys.len()` RHS values
                // (`slice_rhs_value` indexes `0..keys.len()`; a nested key's
                // own leaves are additional, so that shape keeps the full
                // cap). Bounding a live/lazy RHS (an infinite Range, or a
                // `gather`/`loop`-as-expression coroutine) to that instead of
                // the blanket 100_000-element cap is what keeps
                // `@bytes[^4] = (loop { 0 })` from re-running a shaped/typed
                // target's per-element `where`-clause type check up to
                // 100_000 times over values that will never be stored (#8633).
                // `.max(1)` covers the depth>1 / single-key multidim-cell arm
                // below, which type-checks `val`'s own (non-keyed) expansion
                // rather than one value per key.
                let needed = if has_nested_key {
                    crate::runtime::utils::MAX_LAZY_RANGE_PREFIX as usize
                } else {
                    keys.len().max(1)
                };
                let vals = self.assignment_rhs_values_bounded(&val, needed)?;
                // Assignment reads each RHS element before writing any LHS
                // slot. A Slip can carry live slice cells for `is rw` call
                // arguments, so snapshot their values before an overlapping
                // slice assignment changes the source cells.
                let vals = if bind_mode {
                    vals
                } else {
                    vals.into_iter().map(Value::into_copied_element).collect()
                };
                // A Nil assigned to a slice slot resets it to the container's
                // default, exactly like the single-element store above
                // (`@a[0,1] = Nil, 5` stores `Any`, not `Nil`).
                let vals = if !bind_mode
                    && vals.iter().any(Value::is_nil)
                    && !index_target_deref
                        .as_ref()
                        .is_some_and(crate::runtime::quanthash_elem_ref::is_mutable_quanthash)
                {
                    let container = self
                        .place_get_sym(place, &var_name, var_sym)
                        .filter(holds_a_container)
                        .unwrap_or_else(|| {
                            if is_positional {
                                Value::real_array(Vec::new())
                            } else {
                                Value::hash(ValueMap::default())
                            }
                        });
                    vals.into_iter()
                        .map(|v| {
                            if v.is_nil() {
                                // A native element takes its zero here, as a
                                // rakudo slice store does.
                                self.assign_store_nil_default(decl, &var_name, &container)
                                    .unwrap_or_else(|native| native.zero())
                            } else {
                                v
                            }
                        })
                        .collect()
                } else {
                    vals
                };
                // The value the slots past the end of the RHS get -- see
                // `slice_pad_value`. Computed once here, before the `&mut
                // self.env` borrows below.
                // `:=` leaves `Nil` in an array, and the default in a hash.
                let pad = if bind_mode && !element_share && is_positional {
                    Value::NIL
                } else {
                    self.slice_pad_value(decl, place, &var_name, var_sym)
                };
                // Per-element type check for slice assignment to a typed array,
                // e.g. `my Array @x; @x[0,2] = 2, 3` must reject each Int element.
                let slice_element_type = match (is_positional, var_name.starts_with('@')) {
                    (_, true) => self.element_store_constraint(decl, &var_name),
                    // The array a `$` variable holds carries its own.
                    (true, false) if !bind_mode => {
                        let held = self
                            .place_get_sym(place, &var_name, var_sym)
                            .map(Value::into_deref);
                        self.bound_container_element_constraint(
                            held.as_ref().map(Value::descalarize),
                        )
                    }
                    _ => None,
                };
                let vals = if let Some(constraint) = slice_element_type {
                    let vals = if bind_mode {
                        vals
                    } else {
                        self.slice_values_as_native(&constraint, vals)?
                    };
                    for (i, v) in vals.iter().enumerate().take(needed) {
                        if !v.is_nil() && !self.declared_type_accepts(&constraint, v)? {
                            let refusal = if var_name.starts_with('@') {
                                self.type_check_element_failure(&var_name, &constraint, v)
                            } else {
                                let held = self.place_get_sym(place, &var_name, var_sym);
                                self.element_refusal(
                                    held.as_ref(),
                                    None,
                                    &constraint,
                                    v,
                                    false,
                                    None,
                                )
                            };
                            if !bind_mode && !has_nested_key && i > 0 {
                                self.stack.push(Value::array(vals[..i].to_vec()));
                                self.stack.push(Value::array(keys[..i].to_vec()));
                                self.store_slice_prefix(
                                    code,
                                    name_idx,
                                    is_positional,
                                    target_slot,
                                    element_share,
                                )?;
                            }
                            return Err(refusal);
                        }
                    }
                    if bind_mode {
                        vals
                    } else {
                        // Each value lands in an element's Scalar.
                        self.coerced_elements(&constraint, vals)?
                            .into_iter()
                            .map(Self::itemize_value_for_element_store)
                            .collect()
                    }
                } else if bind_mode {
                    vals
                } else {
                    vals.into_iter()
                        .map(Self::itemize_value_for_element_store)
                        .collect()
                };
                let key_trees = if has_nested_key {
                    let trees = keys
                        .iter()
                        .map(|k| self.build_slice_key_tree(k))
                        .collect::<Result<Vec<_>, _>>()?;
                    Some(SliceKeyTree::Nested(trees, false))
                } else {
                    None
                };
                // Descend through a whole-container `:=` bound cell (`my @x :=
                // @a`) so an array slice assignment mutates the shared inner
                // Array (every alias observes it) instead of falling through to
                // the hash-slice path below.
                if let Some(container) = self.place_root_mut(place, &var_name).as_deref_mut()
                    && matches!(container.view(), ValueView::Array(..))
                {
                    let is_shaped = crate::runtime::utils::is_shaped_array(container);
                    let mut initialized_marks: Vec<String> = Vec::new();
                    let mut nested_result: Option<Value> = None;
                    // The values a flat slice assignment actually stored, in slot
                    // order -- the RHS zipped against the slots, so it is both
                    // truncated (a long RHS drops its tail) and padded (a short
                    // one contributes the element's undefined value). That list,
                    // not the raw RHS, is the assignment's rvalue in raku.
                    let mut assigned_values: Vec<Value> = Vec::new();
                    let empty_slice = keys.is_empty();
                    if is_shaped
                        && (key_trees.is_none()
                            || crate::vm::vm_var_multidim_helpers::array_depth(container) > 1)
                    {
                        let depth = crate::vm::vm_var_multidim_helpers::array_depth(container);
                        if depth <= 1 {
                            // A list of indices into a 1D shaped array, one
                            // index long or more: slice assignment, padded
                            // like the flat one below (#24422).
                            for (i, key) in keys.iter().enumerate() {
                                let v = crate::vm::vm_var_assign_coerce::slice_rhs_value(
                                    &vals, i, &pad,
                                );
                                assigned_values.push(v.clone());
                                if bind_mode {
                                    crate::vm::vm_var_multidim_helpers::bind_array_multidim(
                                        container,
                                        std::slice::from_ref(key),
                                        Value::bound_element(v),
                                    )?;
                                } else {
                                    crate::vm::vm_var_multidim_helpers::assign_array_multidim(
                                        container,
                                        std::slice::from_ref(key),
                                        v,
                                    )?;
                                }
                                initialized_marks.push(
                                    crate::vm::vm_var_index_tracking::encode_element_index(key),
                                );
                            }
                        } else {
                            // Multidimensional indexing: @arr[0;0] = 'x'
                            let v = if val.is_nil() {
                                pad.clone()
                            } else {
                                val.clone()
                            };
                            crate::vm::vm_var_multidim_helpers::assign_array_multidim(
                                container, &keys, v,
                            )?;
                            initialized_marks.push(encoded_idx.clone());
                        }
                    } else if keys.is_empty() {
                        // Empty slice assignment (e.g. @n[*] on empty array): no-op
                    } else if let Some(top_tree) = &key_trees {
                        // Flat slice assignment with a nested sublist key:
                        // @a[1,(lazy 3,4,5)] = ... — auto-extend for non-lazy-
                        // origin leaves only; a lazy-origin nested sublist is
                        // bounded by the container's current length instead
                        // (`assign_slice_key_tree`).
                        let boundary_len = if let ValueView::Array(items, ..) = container.view() {
                            items.len()
                        } else {
                            0
                        };
                        // A shaped array does not grow: the store refuses an
                        // index past its end.
                        if !is_shaped && let Some(max_idx) = slice_key_tree_max_index(top_tree) {
                            container
                                .with_array_mut(|items, _| -> Result<(), RuntimeError> {
                                    // Container identity (§3): resize in place.
                                    let arr = crate::value::gc_data_mut(items);
                                    let old_len = arr.len();
                                    let fill = arr.gap_fill(native_fill.clone());
                                    Self::autoviv_grow(arr, max_idx + 1, fill)?;
                                    if arr.len() > old_len
                                        && arr.initialized.is_none()
                                        && !crate::runtime::native_types::is_native_array_element_type(
                                            arr.value_type.as_deref().unwrap_or_default(),
                                        )
                                    {
                                        arr.initialized = Some((0..old_len).collect());
                                    }
                                    Ok(())
                                })
                                .transpose()?;
                        }
                        let mut vals = vals;
                        let slots = top_tree.leaf_count();
                        if vals.len() < slots {
                            vals.resize(slots, pad.clone());
                        }
                        let mut vals_iter = vals.into_iter();
                        assign_slice_key_tree(
                            container,
                            top_tree,
                            boundary_len,
                            bind_mode,
                            &mut vals_iter,
                            &mut initialized_marks,
                        )?;
                        nested_result =
                            Some(read_slice_key_tree(container, top_tree, boundary_len));
                    } else {
                        // Flat slice assignment: @a[2,3,4,6] = <foo bar foo bar>
                        // Auto-extend the array to accommodate all indices
                        let max_idx = keys
                            .iter()
                            .filter_map(crate::vm::vm_var_multidim_helpers::index_to_usize)
                            .max()
                            .unwrap_or(0);
                        container
                            .with_array_mut(|items, _| -> Result<(), RuntimeError> {
                                // Container identity (§3): resize in place.
                                let arr = crate::value::gc_data_mut(items);
                                let old_len = arr.len();
                                let fill = arr.gap_fill(native_fill.clone());
                                Self::autoviv_grow(arr, max_idx + 1, fill)?;
                                if arr.len() > old_len
                                    && arr.initialized.is_none()
                                    && !crate::runtime::native_types::is_native_array_element_type(
                                        arr.value_type.as_deref().unwrap_or_default(),
                                    )
                                {
                                    arr.initialized = Some((0..old_len).collect());
                                }
                                Ok(())
                            })
                            .transpose()?;
                        // Assign each value to the corresponding index. A slot
                        // past the end of the RHS gets the container's
                        // undefined value, not `Nil` -- raku's
                        // `my @a; @a[0,1,2] = "z",` is `["z", Any, Any]`, and a
                        // typed target pads with its element type
                        // (`my Int @a` with `Int`, `my int @a` with `0`).
                        for (i, key) in keys.iter().enumerate() {
                            let v =
                                crate::vm::vm_var_assign_coerce::slice_rhs_value(&vals, i, &pad);
                            assigned_values.push(v.clone());
                            if bind_mode {
                                crate::vm::vm_var_multidim_helpers::bind_array_multidim(
                                    container,
                                    std::slice::from_ref(key),
                                    Value::bound_element(v),
                                )?;
                            } else {
                                crate::vm::vm_var_multidim_helpers::assign_array_multidim(
                                    container,
                                    std::slice::from_ref(key),
                                    v,
                                )?;
                            }
                            initialized_marks
                                .push(crate::vm::vm_var_index_tracking::encode_element_index(key));
                        }
                    }
                    for encoded in initialized_marks {
                        self.mark_initialized_index(place, &var_name, encoded);
                    }
                    // A slice keeps the list it stored as its value, however
                    // short: `(@a[0,] = 5)` is `(5,)`, not `5`. Only a genuinely
                    // scalar subscript itemizes. A nested-key assignment
                    // (`@a[1,(lazy 3,4,5)] = ...`) instead returns the nested
                    // shape built while assigning.
                    let result = if let Some(nested) = nested_result {
                        nested
                    } else if idx_is_single_element && idx_is_scalar_subscript {
                        Self::itemize_value(val)
                    } else if empty_slice {
                        Value::array(Vec::new())
                    } else if !assigned_values.is_empty() {
                        Value::array(assigned_values)
                    } else {
                        val
                    };
                    // This arm returns early (unlike the single-index write path,
                    // which falls through to the shared tail below), so it must
                    // repeat the locals resync here too — otherwise a slice
                    // assignment mutates only the `env` copy while a variable
                    // that also has a `locals` slot (the common case) keeps
                    // reading its stale pre-assignment value.
                    self.place_sync_slot(place, code, eff_slot, &var_name);
                    self.stack.push(result);
                    return Ok(());
                }
                // A mutable QuantHash (SetHash/BagHash/MixHash) slice assignment
                // applies membership/count/weight semantics per key
                // (`$sh<a b> = False, True` removes `a`, adds `b`), NOT a plain
                // hash-slice store — which would replace the container with a
                // fresh Hash of the raw rvalues and drop every untouched member.
                // Mirror the single-key store arms, distributing `vals` across
                // `keys`, then early-return the per-key result list (Set → Bool,
                // Bag/Mix → the assigned value).
                {
                    // A typed QuantHash scalar still holding its type object
                    // (`my MixHash $m; $m{@keys} = ...`) autovivifies to the
                    // empty container first, so the slice store below records
                    // each key's element object as the single-key store does.
                    if let Some(ValueView::Package(sym)) =
                        self.place_env_get_sym(place, var_sym).map(Value::view)
                        && matches!(sym.as_str(), "MixHash" | "BagHash" | "SetHash")
                    {
                        let empty =
                            crate::vm::vm_quanthash_autoviv::empty_mutable_quanthash(sym.as_str());
                        self.place_env_insert(place, &var_name, empty);
                    }
                    // Worked on past the container that may hold it: the clone
                    // shares the elements, which are changed in place.
                    let mut quanthash = self
                        .place_env_get_sym(place, var_sym)
                        .map_or(Value::NIL, |t| t.deref_container().into_descalarized());
                    let (is_set, is_bag, is_mix, is_mut) = match quanthash.view() {
                        ValueView::Set(_, m) => (true, false, false, m),
                        ValueView::Bag(_, m) => (false, true, false, m),
                        ValueView::Mix(_, m) => (false, false, true, m),
                        _ => (false, false, false, false),
                    };
                    if is_set || is_bag || is_mix {
                        let what = if is_set {
                            "Set"
                        } else if is_bag {
                            "Bag"
                        } else {
                            "Mix"
                        };
                        if !is_mut {
                            return Err(RuntimeError::assignment_ro(Some(what)));
                        }
                        // Raku pads a short rvalue with Nil (`$sh<a b c> = True`
                        // sets only `a`), it does NOT cycle the value list. A
                        // Set slot's expression value is its Bool membership; a
                        // Bag/Mix slot's is its assigned count/weight (Nil → 0,
                        // with a "Use of Nil in numeric context" warning in raku).
                        let mut results: Vec<Value> = Vec::with_capacity(keys.len());
                        for (i, key_val) in keys.iter().enumerate() {
                            let v = vals.get(i).cloned().unwrap_or(Value::NIL);
                            let v = match &index_target_deref {
                                Some(quanthash) => self.settle_weight(quanthash, v)?,
                                None => v,
                            };
                            // QuantHash stores are `.WHICH`-keyed.
                            let (str_key, key_val) = runtime::utils::quanthash_elem_entry(key_val);
                            let key_val = &key_val;
                            if is_bag {
                                let count = Self::bag_assignment_count(&v)?;
                                quanthash.with_bag_mut(|bag, _| {
                                    let b = crate::value::gc_data_mut(bag);
                                    if !num_traits::Signed::is_positive(&count) {
                                        b.remove(&str_key);
                                        forget_quanthash_object_key(&mut b.original_keys, &str_key);
                                    } else {
                                        b.insert(str_key.clone(), count.clone());
                                        record_quanthash_object_key(
                                            &mut b.original_keys,
                                            &str_key,
                                            key_val,
                                        );
                                    }
                                });
                                results.push(Value::bigint(count));
                            } else if is_mix {
                                let weight = Self::mix_assignment_weight(&v)?;
                                quanthash.with_mix_mut(|mix, _| {
                                    let m = crate::value::gc_data_mut(mix);
                                    if weight == 0.0 {
                                        m.remove(&str_key);
                                        forget_quanthash_object_key(&mut m.original_keys, &str_key);
                                    } else {
                                        m.insert(str_key.clone(), weight.clone());
                                        record_quanthash_object_key(
                                            &mut m.original_keys,
                                            &str_key,
                                            key_val,
                                        );
                                    }
                                });
                                results.push(crate::value::mix_weight_to_value(weight));
                            } else {
                                let present = v.truthy();
                                quanthash.with_set_mut(|set, _| {
                                    let s = crate::value::gc_data_mut(set);
                                    if present {
                                        s.insert(str_key.clone());
                                        record_quanthash_object_key(
                                            &mut s.original_keys,
                                            &str_key,
                                            key_val,
                                        );
                                    } else {
                                        s.remove(&str_key);
                                        forget_quanthash_object_key(&mut s.original_keys, &str_key);
                                    }
                                });
                                results.push(Value::truth(present));
                            }
                        }
                        self.place_sync_slot(place, code, eff_slot, &var_name);
                        self.stack.push(Value::array(results));
                        return Ok(());
                    }
                }
                // Check value type constraint for hash slice assignment. For a
                // `$`-sigil variable the lane constraint names the whole
                // container (`my MixHash $m; $m{@keys} = ...`), so only a
                // parameterised one says what its elements must be -- the same
                // reduction the single-element store path applies.
                let slice_constraint =
                    self.subscripted_element_constraint(decl, &var_name, &index_target_deref);
                let slice_constraint = slice_constraint.filter(|c| !self.is_container_subclass(c));
                // An object hash held by a `$` declares nothing for the
                // variable: the hash carries its key type.
                let key_constraint = self.decl_hash_key_constraint(decl, &var_name).or_else(|| {
                    match index_target_deref.as_ref().map(Value::view) {
                        Some(ValueView::Hash(h)) => h.key_type.clone(),
                        _ => None,
                    }
                });
                let keys = match &key_constraint {
                    Some(constraint) if constraint.ends_with(')') => keys
                        .into_iter()
                        .map(|key| loan_env!(self, coerce_key_for_constraint(constraint, key)))
                        .collect::<Result<Vec<_>, _>>()?,
                    _ => keys,
                };
                // A slice invokes the key parameter before storing each value.
                // Validate in that order so a later bad key does not hide an
                // earlier value failure, or vice versa.
                for (i, key) in keys.iter().enumerate() {
                    if let Some(constraint) = &key_constraint
                        && !self.declared_type_accepts(constraint, key)?
                    {
                        return Err(
                            self.typecheck_binding_parameter_failure("key", constraint, key)
                        );
                    }
                    if let Some(constraint) = &slice_constraint
                        && let Some(value) = vals.get(i)
                        && !value.is_nil()
                        && !self.declared_type_accepts(constraint, value)?
                    {
                        let refusal = self.element_refusal(
                            index_target_deref.as_ref(),
                            Some(&var_name),
                            constraint,
                            value,
                            bind_mode,
                            None,
                        );
                        if !bind_mode && i > 0 {
                            self.stack.push(Value::array(vals[..i].to_vec()));
                            self.stack.push(Value::array(keys[..i].to_vec()));
                            self.store_slice_prefix(
                                code,
                                name_idx,
                                is_positional,
                                target_slot,
                                element_share,
                            )?;
                        }
                        return Err(refusal);
                    }
                }
                let vals = match &slice_constraint {
                    Some(constraint) if !bind_mode => self.coerced_elements(constraint, vals)?,
                    _ => vals,
                };
                // A `%h` an escaping closure captured is held in a shared
                // `ContainerCell`: the slice lands in the hash INSIDE the cell.
                // Treating the cell as "not a Hash" replaced the whole
                // container with a fresh one holding only the sliced keys,
                // detached from every other closure sharing the cell (#9488).
                let held_cell = self
                    .place_env_get_sym(place, var_sym)
                    .and_then(|held| descend_container_cells(held, &mut None));
                // An undefined value in the cell gives way to a new hash there.
                if let Some(cell) = &held_cell
                    && !crate::runtime::types::value_is_defined(&cell.load())
                {
                    let fresh =
                        self.element_store_through_cell(cell, Self::fresh_hash_for(&var_name))?;
                    Value::store_through_cell(cell, &fresh);
                }
                let celled_hash = held_cell
                    .filter(|cell| matches!(cell.load().descalarize().view(), ValueView::Hash(_)));
                if celled_hash.is_none()
                    && !matches!(
                        self.place_env_get_sym(place, var_sym).map(Value::view),
                        Some(ValueView::Hash(_))
                    )
                {
                    self.place_env_insert(place, &var_name, Self::fresh_hash_for(&var_name));
                }
                let mut celled_inner = celled_hash
                    .as_ref()
                    .map(|cell| cell.load().into_descalarized());
                let slice_is_object_hash = key_constraint.is_some();
                // Phase 2 Stage 2 (hash slice bind): pre-read each bind source
                // before the mutable container borrow, reusing an existing
                // `ContainerRef` cell binding or creating a fresh cell to
                // install back into the source var (the #2914 array pattern).
                let mut slice_bind_cells: Vec<Option<BindSourceCell>> = Vec::new();
                if bind_mode {
                    for (i, _) in keys.iter().enumerate() {
                        let v = vals.get(i).cloned().unwrap_or(Value::NIL);
                        let entry = if let ValueView::ContainerRef(cell) = v.view() {
                            // Element source: already promoted to a shared cell.
                            Some((None, cell.clone()))
                        } else if matches!(v.view(), ValueView::HashEntryRef { .. }) {
                            // A missing hash-key source is a deferred location,
                            // not a value snapshot. Keep the token in a shared
                            // cell so a write through the destination can
                            // materialize the source key.
                            Some((
                                None,
                                crate::gc::Gc::new(crate::value::ContainerCell::new(v)),
                            ))
                        } else if let Some(Some(source_name)) = bind_sources.get(i)
                            && !source_name.contains('\0')
                        {
                            match self.bind_source_container(source_name) {
                                Some(cell) => Some((None, cell)),
                                _ => Some((
                                    Some(source_name.clone()),
                                    self.promote_bind_source_cell(source_name, v),
                                )),
                            }
                        } else if i < vals.len() && !matches!(v.view(), ValueView::Proxy { .. }) {
                            // A bare value: the entry refuses an assignment.
                            Some((
                                None,
                                crate::gc::Gc::new(crate::value::ContainerCell::new_readonly(
                                    v.into_descalarized(),
                                )),
                            ))
                        } else {
                            None
                        };
                        slice_bind_cells.push(entry);
                    }
                }
                let mut pending_source_cells: Vec<(
                    String,
                    crate::gc::Gc<crate::value::ContainerCell>,
                )> = Vec::new();
                let mut assigned_values: Vec<Value> = Vec::new();
                let target = match celled_inner.as_mut() {
                    Some(inner) => Some(inner),
                    None => self.place_env_get_mut_sym(place, var_sym),
                };
                if let Some(entry) = target {
                    let _ = entry.with_hash_mut(|hash| {
                        let h = crate::value::gc_data_mut(hash);
                        for (i, key) in keys.iter().enumerate() {
                            let k = if slice_is_object_hash {
                                runtime::utils::value_which_key(key)
                            } else {
                                key.to_string_value()
                            };
                            let v = if bind_mode {
                                vals.get(i).cloned().unwrap_or_else(|| pad.clone())
                            } else {
                                // A slice assignment ZIPS: a slot past the end
                                // of the RHS gets the container's undefined
                                // value, not a re-used RHS element. The
                                // unconditional `vals[i % vals.len()]` this
                                // replaced was HYPER semantics applied to every
                                // slice, so `%h<a b> = 1` filled both keys and
                                // `%j{1,2,3} = "z","y"` repeated `"z"`; the
                                // hyper spelling keeps the cycle.
                                crate::vm::vm_var_assign_coerce::slice_rhs_value(&vals, i, &pad)
                            };
                            assigned_values.push(v.clone());
                            if bind_mode
                                && let Some(Some((source_install, cell))) = slice_bind_cells.get(i)
                            {
                                h.insert(k, Value::container_ref(cell.clone()));
                                if let Some(source_name) = source_install {
                                    pending_source_cells.push((source_name.clone(), cell.clone()));
                                }
                            } else if bind_mode {
                                h.insert(k, v);
                            } else {
                                // Through the container of an entry that a name
                                // is bound to.
                                Value::hash_insert_through(h, k, v);
                            }
                        }
                        // Store original keys for object hashes (embedded in
                        // HashData, COW-stable) after slice insert.
                        if slice_is_object_hash {
                            let orig = h.original_keys.get_or_insert_with(ValueMap::default);
                            for key in keys.iter() {
                                let wk = runtime::utils::value_which_key(key);
                                orig.insert(wk, key.clone());
                            }
                        }
                    });
                }
                // An itemized hash was changed in place, and stays itemized.
                if let (Some(cell), Some(inner)) = (celled_hash, celled_inner)
                    && !matches!(cell.load().view(), ValueView::Scalar(_))
                {
                    cell.store(inner);
                }
                for (source_name, cell) in pending_source_cells {
                    // Bind the source variable to the same cell installed at
                    // the slice entry, so both sides alias one container.
                    let cell_val = Value::container_ref(cell);
                    self.set_env_with_main_alias(&source_name, cell_val.clone());
                    self.update_local_if_exists(code, &source_name, &cell_val);
                }
                if !assigned_values.is_empty() || (keys.is_empty() && !bind_mode) {
                    slice_assigned_rvalue = Some(Value::array(assigned_values));
                }
            }
            _ => {
                // For object hashes, use .WHICH as the internal key.
                let key_constraint = if var_name.starts_with('%') {
                    self.decl_hash_key_constraint(decl, &var_name)
                } else {
                    None
                };
                // A `$` alias of an object hash (`my $t := $obj.attr-hash`)
                // carries no declared constraint of its own; the key type is
                // embedded in the hash it holds. So does a `%` name bound to
                // one (`my %h := :{}`, no `{Mu}` on the declaration).
                let key_constraint =
                    key_constraint.or_else(|| match index_target_deref.as_ref().map(Value::view) {
                        Some(ValueView::Hash(h)) => h.key_type.clone(),
                        _ => None,
                    });
                let is_object_hash = key_constraint.is_some();
                // A parameterized *mutable* QuantHash (`SetHash[Int()]`, ...)
                // coerces its keys the same way an object hash does. An immutable
                // Set/Bag/Mix throws `X::Assignment::RO` regardless of the key
                // (handled by the store path), so it is excluded here to keep RO
                // taking precedence over a bad-key coercion.
                let quanthash_key_constraint: Option<String> = if key_constraint.is_none()
                    && let Some(it) = index_target_deref.as_ref()
                    && matches!(
                        it.view(),
                        ValueView::Set(_, true) | ValueView::Bag(_, true) | ValueView::Mix(_, true)
                    ) {
                    self.types
                        .container_type_metadata(it)
                        .and_then(|m| m.key_type)
                } else {
                    None
                };
                // A coercion key type (`my %h{Int(Str)}`) coerces the key to the
                // target type before it is stored / `.WHICH`-keyed. A failed
                // coercion (e.g. a non-numeric string into Int) throws, matching
                // raku (`X::Str::Numeric`).
                let idx = if let Some(kc) = key_constraint.as_ref() {
                    loan_env!(self, prepare_object_hash_key(kc, idx))?
                } else if let Some(kc) = quanthash_key_constraint.as_ref() {
                    loan_env!(self, coerce_key_for_constraint(kc, idx))?
                } else {
                    idx
                };
                // An object hash is always `.WHICH`-keyed: every path that
                // attaches a `key_type` (`tag_container_metadata`) enforces the
                // keying invariant, so a "plain-built" object hash with
                // stringified keys can no longer reach this element assignment.
                // QuantHash (Set/Bag/Mix) element stores are `.WHICH`-keyed too —
                // including the typed-autoviv case (`my SetHash $sh; $sh<k> = v`),
                // where the target is still the bare type object.
                let target_quanthash = matches!(
                    index_target_deref.as_ref().map(Value::view),
                    Some(ValueView::Mix(..) | ValueView::Bag(..) | ValueView::Set(..))
                ) || matches!(
                    index_target_deref.as_ref().map(Value::view),
                    Some(ValueView::Package(sym))
                        if matches!(
                            sym.as_str(),
                            "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash"
                        )
                ) || !matches!(
                    // `my Bag %h` declares the values of a plain hash.
                    index_target_deref.as_ref().map(Value::view),
                    Some(ValueView::Hash(..))
                ) && self
                    .decl_type_constraint(decl, &var_name)
                    .as_deref()
                    .is_some_and(|c| {
                        matches!(c, "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash")
                    });
                let use_which = is_object_hash || target_quanthash;
                let key = if use_which {
                    self.which_key(&idx)
                } else if !is_object_hash && Self::key_runs_str(&idx) {
                    // A bare type object keyed into a plain (Str-keyed) hash
                    // coerces to the empty string with Rakudo's "uninitialized
                    // value of type X in string context" warning (a user
                    // `.Str`/`.Stringy` dispatches instead).
                    let word = self.plain_hash_key(&idx)?;
                    if let Some(slot) = held_key {
                        self.locals[slot as usize] = Value::str(word.clone());
                    }
                    word
                } else {
                    idx.to_string_value()
                };
                // For a `$`-sigil variable a CONTAINER type describes the whole
                // container, not its elements — but a PARAMETERISED one says
                // exactly what its elements must be, and Rakudo checks each
                // element against that parameter (`my array[uint8] $a; $a[0] =
                // "x"` is X::TypeCheck, `$a[0] = 7` is not). Comparing the
                // stored value against the whole `array[uint8]` spelling
                // rejected every legal store.
                let array_elem_constraint =
                    self.subscripted_element_constraint(decl, &var_name, &index_target_deref);
                // A `%h is BagHash`/`MixHash`/`SetHash` (or `Bag`/`Mix`/`Set`)
                // variable IS that QuantHash: the constraint names the *whole*
                // container, not the element type, and `%h<k> = weight` sets a
                // weight (validated/handled by the QuantHash weight-assign path
                // below), so it must not be element-type-checked against the
                // container type.
                let target_is_quanthash = matches!(
                    index_target_deref.as_ref().map(Value::view),
                    Some(ValueView::Mix(..) | ValueView::Bag(..) | ValueView::Set(..))
                );
                // A parameterized QuantHash (`BagHash[Int]`, `MixHash[Str]`, ...)
                // constrains its *keys*: `%bh<foo> = 42` on a `BagHash[Int]` must
                // throw because the key "foo" is not an Int. The bracketed key type
                // is carried in the container metadata's `value_type` (e.g.
                // "BagHash[Int]") for Bag/Mix/Set, falling back to `declared_type`.
                if target_is_quanthash
                    && let Some(meta) = index_target_deref
                        .as_ref()
                        .and_then(|c| self.types.container_type_metadata(c))
                    && let Some(declared) = meta
                        .declared_type
                        .as_deref()
                        .filter(|d| d.contains('['))
                        .or(Some(meta.value_type.as_str()))
                    && let Some(open) = declared.find('[')
                    && declared.ends_with(']')
                {
                    let key_type = &declared[open + 1..declared.len() - 1];
                    // A numeric-looking string key (`%bh<7>`) is an allomorph
                    // (IntStr in Raku) that satisfies a numeric key type, so only a
                    // string that does NOT coerce to the numeric type (`%bh<foo>`)
                    // is rejected.
                    let allomorph_ok = matches!(idx.view(), ValueView::Str(s)
                        if crate::runtime::str_numeric::parse_raku_str_to_numeric(&s).is_some())
                        && matches!(
                            key_type,
                            "Int" | "UInt" | "Num" | "Rat" | "Real" | "Numeric" | "Cool"
                        );
                    if !matches!(key_type, "" | "Any" | "Mu" | "Str")
                        && !allomorph_ok
                        && !self.declared_type_accepts(key_type, &idx)?
                    {
                        return Err(self.type_check_binding_failure(key_type, &idx));
                    }
                }
                // (`scalar_container_element_constraint` above has already
                // reduced a `$`-sigil container constraint to the element type
                // it implies, or dropped it when it implies none. For `@`/`%`
                // variables the constraint IS the element/value type and is
                // enforced as written — `my Array @x; @x[0] = 1` is a type
                // error.)
                // A row of a jagged array was made and checked above.
                let stores_jagged_row = !bind_mode
                    && index_target_deref.as_ref().is_some_and(|array| {
                        array
                            .with_deref(crate::value::shaped_array::jagged_array_shape)
                            .is_some()
                    });
                let array_elem_constraint = array_elem_constraint
                    .filter(|_| !target_is_quanthash && !val.is_nil() && !stores_jagged_row);
                if let Some(constraint) = &array_elem_constraint
                    && !self.declared_type_accepts(constraint, &val)?
                {
                    let err = self.element_refusal(
                        index_target_deref.as_ref(),
                        Some(&var_name),
                        constraint,
                        &val,
                        bind_mode,
                        Some(&idx),
                    );
                    // A single-element store can resume (#14153); a slice
                    // fails part way and keeps unwinding.
                    return Err(
                        if matches!(idx.view(), ValueView::Int(_) | ValueView::Str(_)) {
                            err.with_element_store_resume(idx.clone(), constraint)
                        } else {
                            err
                        },
                    );
                }
                if let Some(constraint) = &array_elem_constraint {
                    if !bind_mode {
                        val = self.coerced_element(constraint, val)?;
                    } else if let Some(coerced) = self.coerced_bound_element(constraint, &val)? {
                        val = Value::bound_element(coerced);
                        bind_sources.clear();
                    }
                }
                // Native integer arrays store the wrapped value (`-1` -> `255` in a
                // uint8 array); the assignment expression still yields the original.
                // ADR-0040 slice 1: itemize after native-wrapping (a no-op for a
                // native scalar; itemize_value_for_element_store only touches
                // Array/Hash/Seq/Mixin).
                let native_store_val =
                    Self::itemize_value_for_element_store(match &array_elem_constraint {
                        Some(constraint) if !bind_mode => {
                            Self::wrap_native_int_by_constraint(constraint, val.clone())?
                        }
                        _ => self.wrap_native_int_for_var(decl, &var_name, val.clone())?,
                    });
                // Resolve GenericRange with WhateverCode endpoints (e.g. @a[*-4 .. *-1] = ...)
                let resolved_idx;
                let idx_for_slice = if let ValueView::GenericRange { .. } = idx.view() {
                    let array_len = if let Some(ValueView::Array(items, ..)) =
                        self.place_env_get_sym(place, var_sym).map(Value::view)
                    {
                        items.len()
                    } else {
                        0
                    };
                    resolved_idx = self.resolve_generic_range_for_assign(&idx, array_len);
                    resolved_idx.as_ref().unwrap_or(&idx)
                } else {
                    &idx
                };
                let range_slice = if let Some(indices) =
                    crate::vm::vm_var_assign_typed::slice_indices_from_index(idx_for_slice)
                {
                    let values = if bind_mode {
                        self.assignment_rhs_values(&val)?
                    } else {
                        self.slice_source_values(&val, indices.len())?
                    };
                    Some((indices, values))
                } else {
                    None
                };
                // Per-element type check for slice assignment to a typed array,
                // e.g. `my Array @x; @x[0,2] = 2, 3` must reject each Int element.
                let range_slice = match range_slice {
                    Some((indices, rhs_values))
                        if var_name.starts_with(['@', '%'])
                            && let Some(constraint) =
                                self.element_store_constraint(decl, &var_name) =>
                    {
                        let rhs_values = self.slice_values_as_native(&constraint, rhs_values)?;
                        for v in &rhs_values {
                            if !v.is_nil() && !self.declared_type_accepts(&constraint, v)? {
                                return Err(self.type_check_element_failure(
                                    &var_name,
                                    &constraint,
                                    v,
                                ));
                            }
                        }
                        Some((indices, self.coerced_elements(&constraint, rhs_values)?))
                    }
                    other => other,
                };
                // Each value lands in an element's Scalar.
                let range_slice = match range_slice {
                    Some((indices, values)) if !bind_mode => Some((
                        indices,
                        values
                            .into_iter()
                            .map(Self::itemize_value_for_element_store)
                            .collect(),
                    )),
                    other => other,
                };
                // An attribute (`%!x`) is not materialized into env — its reads are
                // cell-direct — so resolve it from `self`'s cell here. Without this
                // an `is <Role>` container attribute (`has %.x is TypeConverter`)
                // never reaches the delegation branch below and the element
                // assignment silently replaced the role object with a plain Hash.
                let current_target = self
                    .read_self_attr_cell(&var_name)
                    .or_else(|| self.place_env_get_sym(place, var_sym).cloned())
                    .map(|v| match v.view() {
                        ValueView::ContainerRef(_) => v.deref_container(),
                        _ => v,
                    });
                if let Some(current) = current_target
                    && let Some(rebuilt) =
                        self.assign_role_mixin_element(&current, &idx, &val, &range_slice)?
                {
                    // The rebuilt Mixin only matters for a plain lexical: when the
                    // object is held in an attribute the cell write inside the
                    // helper already reached every alias, and inserting an env entry
                    // under an attribute name would shadow the cell.
                    if Self::attr_twigil_base(&var_name).is_none() {
                        self.place_env_insert(place, &var_name, rebuilt);
                    }
                    self.stack.push(val);
                    return Ok(());
                }
                let mut range_initialized_marks: Vec<String> = Vec::new();
                let mut pending_varref_update: Option<(String, Option<usize>, Value)> = None;
                // Phase 2 Stage 2: a single-level element bind (`@a[i] := ...`,
                // `%h<k> := ...`) stores a shared `ContainerRef` cell. The cell
                // is written back to the source var after the write completes.
                let mut pending_source_cell: Option<(
                    String,
                    crate::gc::Gc<crate::value::ContainerCell>,
                )> = None;
                // Pre-read the bind source before the mutable container borrow.
                // An element source (`:= @b[j]`) arrives already promoted to a
                // shared cell by IndexAutovivifyLazyTerminal; a source variable
                // that is already cell-bound (e.g. `@arr[0] := $x; %h<k> := $x`)
                // must REUSE its existing cell so all aliases stay shared; a
                // plain scalar source gets a fresh cell installed back into the
                // source var after the write. `None` source-install means the
                // cell is already in place.
                let bind_cell: Option<BindSourceCell> = if bind_mode {
                    if let ValueView::ContainerRef(cell) = val.view() {
                        Some((None, cell.clone()))
                    } else if matches!(val.view(), ValueView::HashEntryRef { .. }) {
                        // Preserve a deferred missing-key source as a live
                        // location. `assign_element_slot` writes through the
                        // token when the destination alias is assigned.
                        Some((
                            None,
                            crate::gc::Gc::new(crate::value::ContainerCell::new(val.clone())),
                        ))
                    } else if let Some(Some(source_name)) = bind_sources.first()
                        && !source_name.contains('\0')
                    {
                        match self.bind_source_container(source_name) {
                            Some(cell) => Some((None, cell)),
                            _ => Some((
                                Some(source_name.clone()),
                                self.promote_bind_source_cell(source_name, val.clone()),
                            )),
                        }
                    } else if matches!(
                        val.view(),
                        ValueView::Array(..)
                            | ValueView::Hash(_)
                            | ValueView::Seq(_)
                            | ValueView::HyperSeq(_)
                            | ValueView::RaceSeq(_)
                            | ValueView::Range(..)
                            | ValueView::RangeExcl(..)
                            | ValueView::RangeExclStart(..)
                            | ValueView::RangeExclBoth(..)
                            | ValueView::GenericRange { .. }
                    ) {
                        // A computed aggregate has no source name for the
                        // compiler's VarRef path, but `:=` still binds the
                        // destination to the aggregate itself. Give it a
                        // fresh cell so a hash element does not apply the
                        // ordinary element-store itemization (`$[...]` /
                        // `${...}`) to the bound value.
                        Some((
                            None,
                            crate::gc::Gc::new(crate::value::ContainerCell::new(val.clone())),
                        ))
                    } else {
                        None
                    }
                } else {
                    None
                };
                // Type check for parameterized SetHash[T]/BagHash[T]/MixHash[T]
                // element binding. Only applies when the declared type is explicitly
                // parameterized (e.g. SetHash[Str]), not when the constraint is just
                // `is SetHash`. The subscript key is the element, so it must satisfy
                // the parameterized element (keyof) type.
                // Read through a capture cell (#9488): an escaping closure's
                // `$s` holds the parameterized QuantHash inside a shared
                // `ContainerRef`.
                let set_val_clone = self
                    .place_env_get_sym(place, var_sym)
                    .map(Value::deref_container)
                    .filter(|v| {
                        matches!(
                            v.view(),
                            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
                        )
                    });
                let idx = match &set_val_clone {
                    Some(quanthash) => self.quanthash_changed_subscript(quanthash, idx)?,
                    None => idx,
                };
                // When the container is an Instance of a Hash subclass (e.g.
                // `class MyHash is Hash {}`), convert it to a plain Hash
                // before element assignment so hash operations work correctly.
                // But if it inherits from an immutable type (Set, Bag, Mix),
                // throw X::Assignment::RO instead.
                if let Some(ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                }) = self.place_env_get_sym(place, var_sym).map(Value::view)
                    && self.is_container_subclass(class_name.as_str())
                {
                    let cn = class_name.resolve();
                    if self.class_inherits_from_immutable_setty(&cn) {
                        let display = format!("{}()", cn);
                        return Err(RuntimeError::assignment_ro_typename(&cn, &display));
                    }
                    let hash_map: ValueMap = HashMap::from(&*attributes.as_map());
                    let hash_val = Value::hash(hash_map);
                    self.place_env_insert(place, &var_name, hash_val);
                }
                // Autovivify Nil-valued typed containers (MixHash, BagHash, SetHash)
                // before the main container dispatch so they are handled correctly.
                {
                    let constraint = self.decl_type_constraint(decl, &var_name);
                    let effective_type = declared_type.as_deref().or(constraint.as_deref());
                    if let Some(type_name) = effective_type
                        && matches!(type_name, "MixHash" | "BagHash" | "SetHash")
                        && matches!(
                            self.place_env_get_sym(place, var_sym).map(Value::view),
                            Some(ValueView::Nil) | Some(ValueView::Package(_)) | None
                        )
                    {
                        let new_container =
                            crate::vm::vm_quanthash_autoviv::autoviv_quanthash_with_key(
                                type_name, &key, &idx, &val,
                            )?;
                        self.place_env_insert(place, &var_name, new_container);
                        // A SetHash element assignment evaluates to the key's Bool
                        // existence (`$sh<k> = 2` is `Bool::True`), not the RHS.
                        let result = if type_name == "SetHash" {
                            Value::truth(val.truthy())
                        } else {
                            val.clone()
                        };
                        self.stack.push(result);
                        // Update local slot
                        if let Some(new_val) = self.place_env_get_sym(place, var_sym).cloned() {
                            self.place_write_slot(place, code, eff_slot, &var_name, new_val);
                        }
                        return Ok(());
                    }
                }
                // The container an undefined scalar was vivified into, when the
                // root found above is not the env entry itself (#14637).
                let mut vivified_root: Option<Value> = None;
                let mut root_cell_addr: Option<usize> = None;
                if let Some(container) = self
                    .place_root_mut_tracked(place, &var_name, &mut root_cell_addr)
                    .as_deref_mut()
                {
                    // ADR-0068 §2/§4 step 2: this is the element store the
                    // name-keyed cross-thread lane hands the write to when the
                    // container is boxed into a shared `ContainerRef` cell, on
                    // the false premise that the cell's `Mutex` protects what
                    // the cell's `Value` points at. It does not: the descent
                    // above took that lock only long enough to derive a raw
                    // pointer into the cell's slot and then released it, so two
                    // threads reaching one celled container both hold a `&mut`
                    // into the SAME slot and both mutate the container behind
                    // it through `gc_contents_mut`.
                    //
                    // The exclusion is therefore keyed on the CELL, not on the
                    // container node: measured, threads sharing one cell reach
                    // 13 different node addresses (`Gc::make_mut` copies when
                    // the node is aliased), so a node-keyed lock excludes
                    // nothing. The node address is the fallback for an uncelled
                    // root, which two threads can still share.
                    //
                    // A no-op (one relaxed load) until a VM mutator thread is
                    // spawned; the guarded region calls no user Raku code.
                    let _struct_guard =
                        crate::value::container_lock::ContainerStructGuard::acquire_for(
                            root_cell_addr,
                            container,
                        );
                    let handled_as_hash = container
                        .with_hash_mut(|hash| {
                            let is_self_hash_ref = matches!(
                                val.view(),
                                ValueView::Hash(source_hash) if crate::gc::Gc::ptr_eq(hash, &source_hash)
                            );
                            // Container identity (§3): a key write on a SHARED
                            // hash mutates through the backing node so every
                            // by-value holder of the same container (`(0, %h)`,
                            // `$arr[i] = %h`, a `:=` bound alias) observes it.
                            // COW here would detach the container from its
                            // aliases; Raku `=` copy semantics are enforced at
                            // copy time instead (`detach_shared_container`).
                            // In-place mutation goes through the audited
                            // `gc_contents_mut` choke point below, guarded by
                            // `strong_count > 1` (see its safety contract).
                            let use_inplace = crate::gc::Gc::strong_count_of(hash) > 1;
                            // Mutate the whole `HashData` (map + embedded
                            // object-hash original keys) so the original-key map
                            // travels with the hash through copy-on-write.
                            let hd: &mut crate::value::HashData = if use_inplace {
                                // SAFETY: aliased in-place mutation of a shared
                                // hash; see `gc_contents_mut`.
                                unsafe { crate::value::gc_contents_mut(hash) }
                            } else {
                                crate::gc::Gc::make_mut(hash)
                            };
                            if bind_mode && let Some((source_install, cell)) = &bind_cell {
                                // Phase 2 Stage 2: a `:=`-bound entry holds a
                                // shared `ContainerRef` cell (no more
                                // BOUND_HASH_REF_SENTINEL back-references).
                                // Reads decont at `resolve_hash_entry`; writes
                                // go through `hash_insert_through`.
                                hd.map
                                    .insert(key.clone(), Value::container_ref(cell.clone()));
                                if let Some(source_name) = source_install {
                                    pending_source_cell = Some((source_name.clone(), cell.clone()));
                                }
                            } else if is_self_hash_ref {
                                // `%h<k> = %h` stores the hash *itself*, so the
                                // structure is genuinely circular (rakudo does the
                                // same). Insert the value directly rather than
                                // through `itemize_value`/`hash_insert_through`,
                                // which would copy the node and break the cycle.
                                hd.map.insert(key.clone(), val.clone());
                            } else if !bind_mode
                                && hd.map.get(&key).is_some_and(Value::is_element_share_word)
                            {
                                // Slice 2b: replace the `=`-shared cell rather than
                                // write through it, so the source stays unaffected
                                // (`Value::is_element_share_word`).
                                // ADR-0040 slice 1: itemize the stored value.
                                hd.map.insert(
                                    key.clone(),
                                    Self::itemize_value_for_element_store(val.clone()),
                                );
                            } else {
                                // ADR-0040 slice 1: itemize the stored value.
                                Value::hash_insert_through(
                                    &mut hd.map,
                                    key.clone(),
                                    Self::itemize_value_for_element_store(val.clone()),
                                );
                            }
                            // For object hashes, store the original key object in
                            // the embedded `original_keys` map (COW-stable). Skip
                            // for a plain-keyed object hash (see `use_which`) so it
                            // is not flipped into `.WHICH` keying mid-stream.
                            if use_which {
                                hd.original_keys
                                    .get_or_insert_with(ValueMap::default)
                                    .insert(key.clone(), object_hash_key_value(&idx));
                            }
                        })
                        .is_some();
                    if handled_as_hash {
                        // Handled by the Hash arm above.
                    } else if matches!(container.view(), ValueView::Array(..)) {
                        if crate::runtime::utils::is_shaped_array(container) {
                            crate::vm::vm_var_multidim_helpers::store_shaped_index(
                                container,
                                &idx,
                                &val,
                                bind_mode,
                                bind_cell.as_ref().map(|(_, cell)| cell),
                            )?;
                            if bind_mode && let Some((source_install, cell)) = &bind_cell {
                                pending_source_cell = source_install
                                    .as_ref()
                                    .map(|name| (name.clone(), cell.clone()));
                            }
                        } else if let Some((slice_indices, vals)) = &range_slice {
                            container
                                .with_array_mut(|items, _| -> Result<(), RuntimeError> {
                                    let arr = crate::value::gc_data_mut(items);
                                    let old_len = arr.len();
                                    if let Some(max_idx) = slice_indices.last().copied()
                                        && max_idx >= arr.len()
                                    {
                                        let fill = arr
                                            .gap_fill(Value::package(crate::symbol::wk::any()));
                                        Self::autoviv_grow(arr, max_idx + 1, fill)?;
                                    }
                                    // Preserve the existing prefix when a
                                    // bulk-constructed array grows for a
                                    // sparse slice assignment. The subsequent
                                    // per-index writes record only the selected
                                    // positions; without this prefix, the first
                                    // mark would make skipped tail slots look
                                    // explicitly present as well.
                                    if arr.len() > old_len
                                        && arr.initialized.is_none()
                                        && !crate::runtime::native_types::is_native_array_element_type(
                                            arr.value_type.as_deref().unwrap_or_default(),
                                        )
                                    {
                                        arr.initialized = Some((0..old_len).collect());
                                    }
                                    Ok(())
                                })
                                .transpose()?;
                            for (offset, i) in slice_indices.iter().enumerate() {
                                let key = Value::int(*i as i64);
                                let v = vals.get(offset).cloned().unwrap_or(Value::NIL);
                                crate::vm::vm_var_multidim_helpers::assign_array_multidim(
                                    container,
                                    std::slice::from_ref(&key),
                                    v,
                                )?;
                                range_initialized_marks.push(
                                    crate::vm::vm_var_index_tracking::encode_element_index(&key),
                                );
                            }
                        } else if matches!(idx.view(), ValueView::Num(f) if !f.is_finite()) {
                            // `@a[Inf] = ...` / `@a[NaN] = ...`: a non-finite
                            // positional index cannot be converted to an Int.
                            // raku throws X::Numeric::CannotConvert here.
                            return Err(RuntimeError::new(format!(
                                "X::Numeric::CannotConvert: Cannot convert {} to Int",
                                idx.to_string_value()
                            )));
                        } else if let Some(i) =
                            crate::vm::vm_var_multidim_helpers::index_to_usize(&idx)
                        {
                            container
                                    .with_array_mut(|items, _| -> Result<(), RuntimeError> {
                                    let is_self_array_ref = matches!(
                                        val.view(),
                                        ValueView::Array(source_items, ..) if crate::gc::Gc::ptr_eq(items, &source_items)
                                    );
                                    // Container identity (§3): an element write
                                    // on a SHARED array mutates through the
                                    // backing node so every by-value holder of
                                    // the same container observes it (COW would
                                    // detach; copies detach at copy time via
                                    // `detach_shared_container`).
                                    let use_inplace = crate::gc::Gc::strong_count(items) > 1;
                                    let arr: &mut crate::value::ArrayData = if use_inplace {
                                        // SAFETY: aliased in-place mutation of a
                                        // shared array; see `gc_contents_mut`.
                                        unsafe { crate::value::gc_contents_mut(items) }
                                    } else {
                                        crate::gc::Gc::make_mut(items)
                                    };
                                    let old_len = arr.len();
                                    let fill = arr.gap_fill(native_fill.clone());
                                    Self::autoviv_grow(arr, i + 1, fill)?;
                                    // `initialized == None` means every slot in
                                    // a bulk-constructed boxed array exists.
                                    // Once this write grows it, preserve that
                                    // existing prefix before the later
                                    // `mark_initialized_index` records the new
                                    // element; otherwise the skipped tail and
                                    // the explicit prefix become indistinguishable.
                                    if arr.len() > old_len
                                        && arr.initialized.is_none()
                                        && !crate::runtime::native_types::is_native_array_element_type(
                                            arr.value_type.as_deref().unwrap_or_default(),
                                        )
                                    {
                                        arr.initialized = Some((0..old_len).collect());
                                    }
                                    if bind_mode && let Some((source_install, cell)) = &bind_cell {
                                        // Phase 2 Stage 2: a `:=`-bound element
                                        // holds a shared `ContainerRef` cell (no
                                        // more BOUND_ARRAY_REF_SENTINEL
                                        // back-references). Reads decont at
                                        // `resolve_array_entry`; writes go
                                        // through the cell arm below.
                                        arr.bind_elem_cell(i, cell.clone());
                                        if let Some(source_name) = source_install {
                                            pending_source_cell =
                                                Some((source_name.clone(), cell.clone()));
                                        }
                                    } else if let Some((source_name, source_index)) =
                                        crate::vm::vm_var_assign_ops::varref_target(&arr[i])
                                    {
                                        pending_varref_update =
                                            Some((source_name.clone(), source_index, val.clone()));
                                        // A var-ref element is never `Nil`.
                                        arr.store_element(
                                            i,
                                            crate::vm::vm_var_assign_ops::make_varref_value(
                                                source_name,
                                                val.clone(),
                                                source_index,
                                            ),
                                        );
                                    } else if let ValueView::ContainerRef(cell) = arr[i].view() {
                                        if !bind_mode && arr[i].is_element_share_word() {
                                            // Slice 2b: a `=`-shared element
                                            // reassigned with a non-share value
                                            // REPLACES the slot (raku value
                                            // semantics) — drop the shared cell so
                                            // the source stays unaffected.
                                            // `native_store_val` already took
                                            // the `Nil` decay above.
                                            arr.store_element(i, native_store_val.clone());
                                        } else {
                                            // Phase 2: the element is a `:=`-bound
                                            // shared cell — write through it so the
                                            // alias observes the new value.
                                            Value::store_through_cell(&cell, &native_store_val);
                                        }
                                    } else {
                                        // The value already took the `Nil`
                                        // decay above (with the declaration's
                                        // default, which the node may not
                                        // carry yet).
                                        let stored = if is_self_array_ref {
                                            // `@a[i] = @a` stores the array
                                            // *itself*, so the structure is
                                            // genuinely circular (rakudo does the
                                            // same) and the cycle-aware renderers
                                            // print a back-reference.
                                            val.clone()
                                        } else {
                                            // A native integer array stores the
                                            // wrapped value (e.g. -1 -> 255 in a
                                            // uint8 array), while the assignment
                                            // expression still yields the original.
                                            native_store_val.clone()
                                        };
                                        arr.store_element(i, stored);
                                    }
                                    Ok(())
                                })
                                    .transpose()?;
                        } else if let ValueView::Int(i) = idx.view()
                            && i < 0
                        {
                            // Negative index from WhateverCode resolution
                            // (e.g. @arr[*-1] = 42 on empty array)
                            return Err(crate::vm::vm_var_assign_typed::make_out_of_range_error(i));
                        } else {
                            return Err(RuntimeError::new("Index out of bounds"));
                        }
                        self.mark_initialized_index(place, &var_name, encoded_idx.clone());
                    } else if let ValueView::Package(sym) = container.view()
                        && matches!(sym.as_str(), "MixHash" | "BagHash" | "SetHash")
                    {
                        // Autovivify typed containers: MixHash, BagHash, SetHash
                        // (the store key is the `.WHICH` string; record the key
                        // object so `.keys` reports it).
                        *container = crate::vm::vm_quanthash_autoviv::autoviv_quanthash_with_key(
                            sym.as_str(),
                            &key,
                            &idx,
                            &val,
                        )?;
                        quanthash_answer = Self::quanthash_assignment_answer(container, &val)?;
                    } else if let Some(res) = {
                        let container_snapshot = container.clone();
                        container.with_set_mut(|set, is_mutable| {
                            if !*is_mutable {
                                return Err(RuntimeError::assignment_ro_value(
                                    container_snapshot.clone(),
                                ));
                            }
                            let s = crate::value::gc_data_mut(set);
                            let present = val.truthy();
                            if present {
                                s.insert(key.clone());
                                record_quanthash_object_key(&mut s.original_keys, &key, &idx);
                            } else {
                                s.remove(&key);
                                forget_quanthash_object_key(&mut s.original_keys, &key);
                            }
                            quanthash_answer = Some(Value::truth(present));
                            Ok(())
                        })
                    } {
                        res?;
                    } else if let Some(res) = {
                        let container_snapshot = container.clone();
                        container.with_bag_mut(|bag, is_mutable| {
                            if !*is_mutable {
                                return Err(RuntimeError::assignment_ro_value(
                                    container_snapshot.clone(),
                                ));
                            }
                            let b = crate::value::gc_data_mut(bag);
                            let count = Self::bag_assignment_count(&val)?;
                            quanthash_answer = Some(Value::from_bigint(count.clone()));
                            if !num_traits::Signed::is_positive(&count) {
                                b.remove(&key);
                                forget_quanthash_object_key(&mut b.original_keys, &key);
                            } else {
                                b.insert(key.clone(), count);
                                record_quanthash_object_key(&mut b.original_keys, &key, &idx);
                            }
                            Ok(())
                        })
                    } {
                        res?;
                    } else if let Some(res) = {
                        let container_snapshot = container.clone();
                        container.with_mix_mut(|mix, is_mutable| {
                            if !*is_mutable {
                                return Err(RuntimeError::assignment_ro_value(
                                    container_snapshot.clone(),
                                ));
                            }
                            let m = crate::value::gc_data_mut(mix);
                            let weight = Self::mix_assignment_weight(&val)?;
                            quanthash_answer =
                                Some(crate::value::mix_weight_to_value(weight.clone()));
                            if weight == 0.0 {
                                m.remove(&key);
                                forget_quanthash_object_key(&mut m.original_keys, &key);
                            } else {
                                m.insert(key.clone(), weight);
                                record_quanthash_object_key(&mut m.original_keys, &key, &idx);
                            }
                            Ok(())
                        })
                    } {
                        res?;
                    } else {
                        // Autovivify Nil/uninitialized container: pick
                        // Array if subscript was positional, else Hash.
                        if (var_name.starts_with('@')
                            || (is_positional && !var_name.starts_with('%')))
                            && let Some(i) =
                                crate::vm::vm_var_multidim_helpers::index_to_usize(&idx)
                        {
                            let mut arr = vec![Value::package(crate::symbol::wk::any()); i + 1];
                            // ADR-0040 slice 1: itemize the stored value.
                            arr[i] = Self::itemize_value_for_element_store(val.clone());
                            let fresh = Value::real_array_initialized_at(arr, i);
                            // A `$` variable holds the container in its Scalar.
                            *container = if var_name.starts_with(['@', '%']) {
                                fresh
                            } else {
                                fresh.item()
                            };
                            vivified_root = Some(container.clone());
                        } else {
                            if is_positional {
                                refuse_key_before_start(&key)?;
                            }
                            let mut hash = ValueMap::default();
                            // A `:=` installs the bound cell, as the store into
                            // an existing Hash does (#20500).
                            let element = match (bind_mode, &bind_cell) {
                                (true, Some((source_install, cell))) => {
                                    if let Some(source_name) = source_install {
                                        pending_source_cell =
                                            Some((source_name.clone(), cell.clone()));
                                    }
                                    Value::container_ref(cell.clone())
                                }
                                _ => Self::itemize_value_for_element_store(val.clone()),
                            };
                            hash.insert(key.clone(), element);
                            let mut hash_val = Value::hash(hash);
                            if use_which {
                                let mut orig = ValueMap::default();
                                orig.insert(key.clone(), object_hash_key_value(&idx));
                                hash_val = runtime::utils::set_hash_original_keys(hash_val, orig);
                            }
                            *container = if var_name.starts_with(['@', '%']) {
                                hash_val
                            } else {
                                hash_val.item()
                            };
                            vivified_root = Some(container.clone());
                        }
                    }
                } else {
                    // Autovivify the missing variable
                    if (var_name.starts_with('@') || (is_positional && !var_name.starts_with('%')))
                        && let Some(i) = crate::vm::vm_var_multidim_helpers::index_to_usize(&idx)
                    {
                        let mut arr = vec![Value::package(crate::symbol::wk::any()); i + 1];
                        // ADR-0040 slice 1: itemize the stored value.
                        arr[i] = Self::itemize_value_for_element_store(val.clone());
                        self.place_env_insert(
                            place,
                            &var_name,
                            Value::real_array_initialized_at(arr, i),
                        );
                    } else {
                        if is_positional {
                            refuse_key_before_start(&key)?;
                        }
                        let mut hash = ValueMap::default();
                        hash.insert(
                            key.clone(),
                            Self::itemize_value_for_element_store(val.clone()),
                        );
                        let mut hash_val = Value::hash(hash);
                        if use_which {
                            let mut orig = ValueMap::default();
                            orig.insert(key.clone(), object_hash_key_value(&idx));
                            hash_val = runtime::utils::set_hash_original_keys(hash_val, orig);
                        }
                        self.place_env_insert(place, &var_name, hash_val);
                    }
                }
                // The root was a file-scope lexical's slot (`unit_lexical_slot_mut`)
                // or another store the running frame's env does not hold: replacing
                // an undefined scalar there leaves the env entry (what the frame
                // reads) undefined. Rebind it to the vivified container.
                if let Some(root) = vivified_root
                    && self.place_env_get_sym(place, var_sym).is_none_or(|v| {
                        let v = v.deref_container().descalarize().clone();
                        matches!(v.view(), ValueView::Nil | ValueView::Package(_))
                    })
                {
                    self.place_set(place, &var_name, root.clone());
                    self.place_env_insert(place, &var_name, root);
                }
                if let Some((source_name, source_index, source_value)) = pending_varref_update {
                    self.assign_varref_target(&source_name, source_index, source_value)?;
                }
                if let Some((source_name, cell)) = pending_source_cell {
                    // Bind the source variable to the same cell installed at the
                    // element, so both sides alias one container.
                    let cell_val = Value::container_ref(cell);
                    self.set_env_with_main_alias(&source_name, cell_val.clone());
                    self.update_local_if_exists(code, &source_name, &cell_val);
                }
                for encoded in range_initialized_marks {
                    self.mark_initialized_index(place, &var_name, encoded);
                }
                // `%*ENV` is never mirrored into the process environment
                // (#11241). Sync $*HOME when %*ENV<HOME> changes.
                if var_name == "%*ENV" && key == "HOME" {
                    let home_str = val.to_string_value();
                    let home_val = self.make_io_path_instance(&home_str);
                    self.env_mut()
                        .insert("$*HOME".to_string(), home_val.clone());
                    self.env_mut().insert("*HOME".to_string(), home_val);
                }
            }
        }
        if let Some(updated) = self.place_get_sym(place, &var_name, var_sym) {
            self.place_write_slot(place, code, eff_slot, &var_name, updated.clone());
            // Write the whole topic back to its source variable only when the
            // source is a scalar (e.g. `for $x { $_[1] = ... }`). For array/hash
            // sources (`for @a { $_[1] = ... }`), the for-loop's own per-element
            // writeback (write_back_for_topic_item) syncs the mutated element
            // back at the correct index; replacing the whole container with the
            // single topic value here would corrupt the source.
            if var_name == "_"
                && let Some(ref source_var) = self.topic_state.topic_source_var
                && !source_var.starts_with('@')
                && !source_var.starts_with('%')
            {
                // For @/% sources, element writeback to a per-index slot is
                // handled by write_back_for_topic_item at the end of the loop
                // body. Overwriting the whole container with $_ here would
                // clobber the aggregate (e.g. `$_[1] = 9 for @a`).
                let source_name = source_var.clone();
                self.set_env_with_main_alias(&source_name, updated.clone());
                self.update_local_if_exists(code, &source_name, &updated);
            }
            // Re-attach the `is default(...)` element default after mutation
            // when a rebuild dropped it (embedded in ArrayData, so plain
            // Arc::make_mut mutations carry it on their own).
            if let Some(def) = self.var_default(&var_name).cloned()
                && self.container_default(&updated).is_none()
            {
                let tagged = self.tag_container_default(updated.clone(), def);
                self.place_set(place, &var_name, tagged.clone());
                self.place_write_slot(place, code, eff_slot, &var_name, tagged);
            }
        }
        // When operating through a sigilless alias (e.g., `h` → `%a`),
        // sync the modified container back to the alias variable so reads
        // of the sigilless variable see the updated value.
        if let Some(ref alias_target) = sigilless_alias_target
            && let Some(updated_container) = self.env().get(alias_target).cloned()
        {
            self.env_mut()
                .insert(original_var_name.clone(), updated_container.clone());
            self.write_local_slot_or_name(code, orig_slot, &original_var_name, updated_container);
        }
        // After element assignment, Arc::make_mut may have created a new Arc
        // (COW). Sync HashEntryRef locals whose root `hash` Arc pointed to the
        // OLD container so they reference the new one. Only update refs that
        // pointed to the same container (identified by old_container_arc_ptr),
        // not refs to unrelated nested containers.
        if let Some(old_ptr) = old_container_arc_ptr {
            let current = self
                .place_get_sym(place, &var_name, var_sym)
                .or_else(|| self.env().get(&original_var_name).cloned());
            if let Some(ref container) = current {
                let new_arc_ptr = match container.view() {
                    ValueView::Array(arc, _) => Some(crate::gc::Gc::as_ptr(&arc) as usize),
                    ValueView::Hash(arc) => Some(crate::gc::Gc::as_ptr(&arc) as usize),
                    _ => None,
                };
                if let Some(new_ptr) = new_arc_ptr {
                    // Only sync if the Arc pointer actually changed (COW happened)
                    if new_ptr != old_ptr {
                        for local in self.locals.iter_mut() {
                            // Only update refs that pointed to the OLD container.
                            local.with_hash_entry_ref_mut(|root, _| match root {
                                crate::value::EntryRoot::Hash(hash)
                                    if crate::gc::Gc::as_ptr(hash) as usize == old_ptr =>
                                {
                                    if let ValueView::Hash(new_arc) = container.view() {
                                        *hash = new_arc.clone();
                                    }
                                }
                                // The array twin: an out-of-range `:=` bind
                                // (`my $r := @a[5]`) anchors its deferred token
                                // on the array node itself, so a COW detach has
                                // to re-anchor it the same way.
                                crate::value::EntryRoot::Array(arr)
                                    if crate::gc::Gc::as_ptr(arr) as usize == old_ptr =>
                                {
                                    if let ValueView::Array(new_arc, _) = container.view() {
                                        *arr = new_arc.clone();
                                    }
                                }
                                _ => {}
                            });
                        }
                    }
                }
            }
        }
        // Positional array elements only: hash single-key / hash-slice assignment
        // exits through other push sites (not reached here), and this restriction
        // keeps a string-range hash subscript from being mis-itemized.
        let result = if let Some(stored) = quanthash_answer {
            stored
        } else if let Some(assigned) = slice_assigned_rvalue {
            assigned
        } else if idx_is_single_element && !var_name.starts_with('%') {
            Self::itemize_value(val)
        } else {
            val
        };
        self.stack.push(result);
        Ok(())
    }

    /// Store `PROCESS::<$name> = value` as the process-level dynamic variable, so
    /// a later `$*name` (stored in the env as `*name`) resolves to it. This is
    /// how `Rakudo::Internals.REGISTER-DYNAMIC` installs defaults (e.g.
    /// DBIish's `$*DBI-DEFS`). Returns the (coerced) stored value for the
    /// expression result. Shared by the literal-key (`PROCESS::<$x>`) and
    /// runtime-key (`PROCESS::{$k}`) assignment paths.
    /// The container `PROCESS::<$x> := SOURCE` aliases: the source's own cell
    /// when it already arrives as one (an attribute, `AttrContainerRef`, or a
    /// variable already shared), else the plain scalar variable `SOURCE`
    /// promoted to a shared cell -- the same promotion an element bind
    /// (`%h<k> := $x`) makes. `None` when the source is a value, not a
    /// container (`PROCESS::<$x> := 42`), which binds read-only.
    // Cost: O(1) (one env probe, plus a local-slot lookup when a source
    // variable is promoted).
    fn process_bind_alias(
        &mut self,
        val: &Value,
        sources: &[Option<String>],
        code: Option<&CompiledCode>,
    ) -> Option<Value> {
        if matches!(val.view(), ValueView::ContainerRef(_)) {
            return Some(val.clone());
        }
        let name = sources.first()?.as_deref()?;
        if name.contains('\0')
            || name.starts_with(['@', '%', '&'])
            || self.name_is_readonly_binding(name)
        {
            return None;
        }
        if let Some(existing) = self.bind_source_container(name) {
            return Some(Value::container_ref(existing));
        }
        let bound = Value::container_ref(self.promote_bind_source_cell(name, val.clone()));
        self.set_env_with_main_alias(name, bound.clone());
        if let Some(code) = code {
            self.update_local_if_exists(code, name, &bound);
        }
        Some(bound)
    }

    pub(super) fn store_process_dynamic(
        &mut self,
        raw_key: &str,
        val: Value,
        code: Option<&CompiledCode>,
    ) -> Result<Value, RuntimeError> {
        // A routine symbol has its own assignment rules (`process_routines`).
        if let Some(name) = raw_key.strip_prefix('&') {
            return self.store_process_routine(name, val);
        }
        // Map the sigiled stash key to the env dynamic-var key:
        //   $name → *name, @name → @*name, %name → %*name, name → *name
        let env_key = match raw_key.chars().next() {
            Some('$') => format!("*{}", &raw_key[1..]),
            Some('@') => format!("@*{}", &raw_key[1..]),
            Some('%') => format!("%*{}", &raw_key[1..]),
            _ => format!("*{raw_key}"),
        };
        // `PROCESS::<$REPO> := $repo` arrives as a bind marker; unwrap it
        // so the bound value (not the marker Pair) becomes the dynamic.
        let (val, bind_sources, is_bind) =
            match crate::vm::vm_var_assign_ops::split_bind_index_marker(val) {
                Ok((bound, sources)) => (bound, sources, true),
                Err(plain) => (plain, Vec::new(), false),
            };
        if !is_bind && env_key.starts_with('*') {
            // An assignment (re)creates the container a bind removed.
            self.lexicals.unmark_readonly(&env_key);
        }
        let alias = if is_bind && env_key.starts_with('*') {
            self.process_bind_alias(&val, &bind_sources, code)
        } else {
            None
        };
        let val = if let Some(alias) = alias {
            // `PROCESS::<$LN> := $!ln` / `:= $x`: the dynamic IS the source's
            // container, so a later write to either side is seen through the
            // other (IO::CatHandle::AutoLines's `$*LN`).
            self.lexicals.unmark_readonly(&env_key);
            alias
        } else if is_bind && env_key.starts_with('*') {
            // `:=` binds the value itself: the stash entry is not a container,
            // so `$*X.VAR` is the value's own type and `my @a = $*X` flattens.
            // The readonly mark is what reflection reads as "no container".
            // A `Proxy` is a container of its own (it mediates the stores), so
            // it stays assignable.
            if !val.with_deref(|v| matches!(v.view(), ValueView::Proxy { .. })) {
                self.lexicals
                    .mark_readonly_with(&env_key, crate::ast::ReadonlyKind::ImmutableValue);
            }
            val
        } else if env_key.starts_with('@') {
            runtime::coerce_to_array(val)
        } else if env_key.starts_with('%') {
            self.coerce_hash_var_value(None, &env_key, val, None)?
        } else {
            let stored = Self::itemize_scalar_store(&env_key, val);
            // `PROCESS::<$x> = Nil` decays to the `Any` type object, matching
            // an ordinary untyped scalar assignment (`reset_nil_untyped_scalar`,
            // the same helper `SetLocal` uses) — see
            // todo/tickets/process-dynamic-write-nil-not-decayed-to-any.md.
            self.reset_nil_untyped_scalar(&env_key, stored)
        };
        // The process stash is the durable home (ADR-11318): it outlives every
        // frame (a nested block/module/sub overlay is dropped on exit, #8682)
        // and every thread of the lineage reads it, including one that was
        // already running (#11318). Publishing also declares the name dynamic,
        // so a later `$*name = ...` from any frame passes
        // `CheckDynamicVarDeclared`. The env mirror serves the native readers
        // that consult it directly; a `my $*name` in scope keeps its value.
        if self.publish_process_dynamic(&env_key, val.clone()) {
            self.env_mut().insert(env_key, val.clone());
        }
        Ok(val)
    }

    /// Runtime-key variant of `IndexAssignPseudoStashNamed`: the subscript key is
    /// computed at runtime (e.g. `PROCESS::{$k} = value`, which is how a `//=` /
    /// `||=` compound assignment desugars its index into a temp variable). Stack:
    /// `[..., value, key]`.
    pub(super) fn exec_index_assign_pseudo_stash_keyed_op(
        &mut self,
        code: &CompiledCode,
        stash_name_idx: u32,
    ) -> Result<(), RuntimeError> {
        let stash_name = crate::vm::vm_value_helpers::const_str(code, stash_name_idx);
        // The compiler emits this op for PROCESS::, OUR:: and a named
        // package's stash (see compile_index_assign).
        let key = self.stack.pop().unwrap_or(Value::NIL);
        let val = self.stack.pop().unwrap_or(Value::NIL);
        let raw_key = key.to_string_value();
        if !matches!(stash_name, "PROCESS::" | "OUR::") {
            return self.index_assign_named_package_stash(code, stash_name_idx, key, val);
        }
        if stash_name == "OUR::" && crate::qualified::is_literal_stash_key(&raw_key) {
            let (val, _) = Self::unwrap_bind_index_value(val);
            self.bind_package_stash_entry(self.our_stash_package().as_str(), &raw_key, &val);
            self.stack.push(val);
            return Ok(());
        }
        if stash_name == "OUR::" {
            // The stash key carries its own sigil (`'&' ~ $tag`); the internal
            // pseudo-var spelling drops a leading `$` and keeps every other
            // sigil ahead of the qualifier, exactly as the literal-key branch
            // of `compile_index_assign` reconstructs it.
            let name = match raw_key.as_bytes().first() {
                Some(b'$') => format!("OUR::{}", &raw_key[1..]),
                Some(b'&' | b'@' | b'%') => {
                    format!("{}OUR::{}", &raw_key[..1], &raw_key[1..])
                }
                _ => format!("OUR::{raw_key}"),
            };
            if name.starts_with("&OUR::") {
                // A re-export of an existing named routine (`OUR::{'&' ~ $n}
                // := &known`) still wants its registry aliases.
                self.register_our_code_alias(&name, &val);
            }
            self.publish_our_pseudo_stash_symbol(&name, &val);
            // An unsigiled key (`OUR::{"a"} = 1`) is the stash entry `a`
            // itself, which shares its store key with the scalar `$a`: mark it
            // a term, as a `Pkg::{"a"} = 1` store does (#20846).
            if !raw_key.is_empty() && !raw_key.starts_with(['$', '@', '%', '&']) {
                let package = self.our_stash_package();
                let qualified = Self::qualify_stash_name(package.as_str(), &raw_key);
                self.lexicals
                    .our_table_mark_term(Symbol::intern(&qualified), true);
            }
            // Keep the literal pseudo-var key too, so a read back through the
            // same `OUR::` spelling in this scope resolves as it does for the
            // literal-key form.
            self.env_mut().insert(name, val.clone());
            self.stack.push(val);
            return Ok(());
        }
        let stored = self.store_process_dynamic(&raw_key, val, None)?;
        self.stack.push(stored);
        Ok(())
    }

    pub(super) fn exec_index_assign_pseudo_stash_named_op(
        &mut self,
        code: &CompiledCode,
        stash_name_idx: u32,
        key_name_idx: u32,
    ) -> Result<(), RuntimeError> {
        let stash_name = crate::vm::vm_value_helpers::const_str(code, stash_name_idx);
        // `PROCESS::<$name> = value` sets the process-level dynamic variable, so
        // a later `$*name` (stored in the env as `*name`) resolves to it. This is
        // how `Rakudo::Internals.REGISTER-DYNAMIC` installs defaults (e.g.
        // DBIish's `$*DBI-DEFS`).
        if stash_name == "PROCESS::" {
            let raw_key = crate::vm::vm_value_helpers::const_str(code, key_name_idx).to_string();
            let val = self.stack.pop().unwrap_or(Value::NIL);
            let stored = self.store_process_dynamic(&raw_key, val, Some(code))?;
            // An assignment is an expression: leave the assigned value on the
            // stack so `Rakudo::Internals.REGISTER-DYNAMIC`'s block (whose body is
            // `PROCESS::<$x> = ...`) returns it.
            self.stack.push(stored);
            return Ok(());
        }
        // `CALLER::<$_> := v` binds the calling frame's own `$_` (or `$/`,
        // `$!`), which the caller sees once the call returns (#17453).
        if stash_name == "CALLER::" {
            let key = &crate::vm::vm_value_helpers::const_str(code, key_name_idx)[1..];
            let val = self.stack.pop().unwrap_or(Value::NIL);
            let (plain, is_bind) = match crate::vm::vm_var_assign_ops::split_bind_index_marker(val)
            {
                Ok((bound, _)) => (bound, true),
                Err(plain) => (plain, false),
            };
            // `$_` is not dynamic: only a bind reaches the caller's (#18988).
            if !is_bind && (!self.is_var_dynamic(key) || self.caller_topic_is_not_dynamic(key)) {
                return Err(crate::runtime::utils::caller_not_dynamic_error(key));
            }
            self.bind_caller_implicit_lexical(key, plain.clone());
            self.stack.push(plain);
            return Ok(());
        }
        // `DYNAMIC::<$*x> := v` (6.e): a frame's `my $*x` is bound first;
        // the dynamic chain then ends in `GLOBAL` and `PROCESS`, so a `$*x`
        // no frame binds is bound where the chain finds it.
        if stash_name == "DYNAMIC::" {
            let raw_key = crate::vm::vm_value_helpers::const_str(code, key_name_idx).to_string();
            let val = self.stack.pop().unwrap_or(Value::NIL);
            let stored = self.bind_dynamic_symbol(code, &raw_key, val)?;
            self.stack.push(stored);
            return Ok(());
        }
        if stash_name == "CALLER::LEXICAL::" {
            let raw_key = crate::vm::vm_value_helpers::const_str(code, key_name_idx);
            let name = raw_key.strip_prefix('$').unwrap_or(raw_key).to_string();
            let val = self.stack.pop().unwrap_or(Value::NIL);
            loan_env!(self, set_caller_lexical_var(&name, 1, val.clone()))?;
            self.stack.push(val);
            return Ok(());
        }
        if stash_name != "MY::" {
            return Err(RuntimeError::new(format!(
                "Unsupported pseudo-stash assignment target {stash_name}"
            )));
        }

        let raw_key = crate::vm::vm_value_helpers::const_str(code, key_name_idx);
        let resolved_name = if let Some(name) = raw_key.strip_prefix('$') {
            name.to_string()
        } else {
            raw_key.to_string()
        };

        let val = self.stack.pop().unwrap_or(Value::NIL);
        if let Some(slot) = self.find_local_slot(code, &resolved_name) {
            self.stack.push(val);
            self.exec_assign_expr_local_op(code, slot as u32)
        } else {
            let mut val = if resolved_name.starts_with('@') {
                runtime::coerce_to_array(val)
            } else if resolved_name.starts_with('%') {
                self.coerce_hash_var_value(None, &resolved_name, val, None)?
            } else {
                Self::itemize_scalar_store(&resolved_name, val)
            };

            self.check_readonly_for_modify(&resolved_name)?;
            if let Some(default) = self.var_default(&resolved_name)
                && val.is_nil()
            {
                val = default.clone();
            }
            if resolved_name.starts_with('@') || resolved_name.starts_with('%') {
                val = self.coerce_typed_container_assignment(None, &resolved_name, val, false)?;
            }
            if let Some(constraint) = loan_env!(self, var_type_constraint(&resolved_name))
                && !resolved_name.starts_with('@')
                && !resolved_name.starts_with('%')
            {
                if val.is_nil() {
                    if constraint != "Mu" {
                        let nominal =
                            loan_env!(self, nominal_type_object_name_for_constraint(&constraint));
                        val = Value::package(Symbol::intern(&nominal));
                    }
                } else if !self.declared_type_accepts(&constraint, &val)? {
                    return Err(self.type_check_assignment_failure(
                        &resolved_name,
                        &constraint,
                        &val,
                    ));
                }
                if !matches!(val.view(), ValueView::Nil | ValueView::Package(_)) {
                    val = self.coerced_item(&constraint, val)?;
                }
            }

            self.set_env_with_main_alias(&resolved_name, val.clone());
            self.stack.push(val);
            Ok(())
        }
    }

    /// A `Named` nested store can invalidate a local copy while mutating the
    /// env root. Restore that copy after a refused store; a `Slot` store never
    /// invalidates its own slot and must not read a by-name env mirror here.
    // Cost: O(1) expected for the local lookup and env read.
    fn restore_named_nested_store_local(&mut self, code: &CompiledCode, name_idx: u32) {
        let var_name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        if let Some(slot) = self.find_local_slot(code, &var_name)
            && matches!(self.locals[slot].view(), ValueView::Nil)
            && let Some(updated) = self.env().get(&var_name).cloned()
        {
            self.locals[slot] = updated;
        }
    }

    /// What the variable `name_idx` of an element store holds now.
    // Cost: O(1) expected.
    pub(super) fn store_root(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
    ) -> Value {
        target_slot
            .and_then(|slot| self.locals.get(slot as usize))
            .or_else(|| self.env().get_sym(code.const_sym(name_idx)))
            .cloned()
            .unwrap_or(Value::NIL)
    }

    pub(super) fn exec_index_assign_expr_nested_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        outer_positional: bool,
        inner_positional: bool,
        target_slot: Option<u32>,
    ) -> Result<(), RuntimeError> {
        if self.lazy_store_path(
            |vm| vm.store_root(code, name_idx, target_slot),
            &[inner_positional, outer_positional],
        )? {
            self.finish_store_of_nothing(3);
            return Ok(());
        }
        if self.stack.iter().rev().take(2).any(Value::is_sub_value) {
            self.resolve_from_end_store_keys(
                code,
                name_idx,
                target_slot,
                (inner_positional, outer_positional),
            );
        }
        // #8069: the chained store's own fast lane, consulted before the body
        // for the same reason the two single-subscript lanes are consulted
        // before the shared preamble -- every question the body re-derives by
        // string key was settled when the two containers were declared. It
        // touches nothing unless it commits, so a decline leaves the body
        // running exactly as it did before.
        if let Some(result) = self.try_fast_nested_element_assign(
            code,
            name_idx,
            outer_positional,
            inner_positional,
            target_slot,
        ) {
            return result;
        }
        let result = self.exec_index_assign_expr_nested_op_body(
            code,
            name_idx,
            outer_positional,
            inner_positional,
            target_slot,
        );
        if result.is_err()
            && matches!(
                self.store_place(
                    code,
                    target_slot,
                    false,
                    crate::vm::vm_value_helpers::const_str(code, name_idx)
                ),
                StorePlace::Named
            )
        {
            self.restore_named_nested_store_local(code, name_idx);
        }
        result
    }

    /// Whether the element of the variable that `key` names is missing and
    /// reads as the number, string or Bool of its `is default`.
    // Cost: O(k), k = length of the key.
    fn element_reads_scalar_default(
        &mut self,
        place: StorePlace,
        var_sym: Symbol,
        key: &Value,
        is_positional: bool,
    ) -> bool {
        let Some(root) = self.place_env_get_sym(place, var_sym) else {
            return false;
        };
        let _structure = crate::vm::vm_var_deferred_token::chain_read_guard(root);
        let root = root.deref_container();
        let root = root.descalarize();
        let default = match root.view() {
            ValueView::Hash(map) if !is_positional && map.key_type.is_none() => {
                let Some(default) = map.default.as_deref() else {
                    return false;
                };
                let ValueView::Str(key) = key.view() else {
                    return false;
                };
                if map.get(key.as_str()).is_some() {
                    return false;
                }
                default.clone()
            }
            ValueView::Array(items, _) if is_positional => {
                let Some(default) = items.default.as_deref() else {
                    return false;
                };
                let Some(at) = key.as_int().and_then(|at| usize::try_from(at).ok()) else {
                    return false;
                };
                if at < items.len() && !items.hole_at(at) {
                    return false;
                }
                default.clone()
            }
            _ => return false,
        };
        default.is_numeric() || matches!(default.view(), ValueView::Str(_) | ValueView::Bool(_))
    }

    /// Refuses a chained store through a key the variable's Map does not have
    /// (`%map<b><c> = 1`): the step reads `Nil`, and nothing vivifies in a Map.
    /// Also one through a key of a plain value (`my $x = 5; $x<b><c> = 1`),
    /// which has no elements, or of a list, which has none by key.
    // Cost: O(k), k = length of the key.
    fn refuse_keyless_step(
        &mut self,
        place: StorePlace,
        var_sym: Symbol,
        key: &Value,
    ) -> Result<(), RuntimeError> {
        let Some(root) = self.place_env_get_sym(place, var_sym).cloned() else {
            return Ok(());
        };
        let held;
        let root = if root.is_container_ref() {
            held = root.deref_container();
            held.descalarize()
        } else {
            root.descalarize()
        };
        if root.is_numeric()
            || root.is_range()
            || matches!(
                root.view(),
                ValueView::Str(_)
                    | ValueView::Bool(_)
                    | ValueView::Array(..)
                    | ValueView::Slip(_)
                    | ValueView::Seq(_)
            )
            || self.object_without_subscripts(root, false)
        {
            return Err(Self::no_associative_indexing(root));
        }
        if !root.is_immutable_map() || !matches!(key.view(), ValueView::Str(_) | ValueView::Int(_))
        {
            return Ok(());
        }
        match root.view() {
            ValueView::Hash(map) if !map.contains_key(&key.to_string_value()) => {
                Err(RuntimeError::assignment_ro_nil())
            }
            _ => Ok(()),
        }
    }

    /// `EXPR[index] = value` for an `EXPR` that answers a hash, whose one
    /// element is the answer itself: the container it came in, or the hash as a
    /// whole. Any other index is out of range.
    // Cost: as `one_item_store_target`, plus one store.
    fn store_into_one_item_answer(
        &mut self,
        answer: &Value,
        index: &Value,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let held = answer.deref_container().descalarize().clone();
        match self.one_item_store_target(&held, index)? {
            OneItemStore::Item => {}
            OneItemStore::Slice(0) => {
                return Ok(crate::vm::vm_one_item_subscript::empty_slice_value());
            }
            OneItemStore::Slice(_) | OneItemStore::Pairs => {
                return Err(RuntimeError::new("Cannot assign to an immutable value"));
            }
        }
        if let Some(stored) = self.assign_lvalue_container(answer, value.clone()) {
            return stored;
        }
        match self.store_into_aggregate_lvalue(answer, value)? {
            Some(stored) => Ok(stored),
            None => Err(RuntimeError::assignment_ro_value(held)),
        }
    }

    /// Refuses a store to `root[index]{key}` when that element is a hash whose
    /// value under the key is in no container, as in a `*%h`
    /// (`@q[0] = %h; @q[0]<a>++`). A new key gets a container.
    // Cost: O(k), k = length of the keys.
    fn refuse_bare_hash_value(
        root: &Value,
        index: &Value,
        positional: bool,
        key: &Value,
    ) -> Result<(), RuntimeError> {
        if !crate::value::readonly_cells_possible() {
            return Ok(());
        }
        match Self::existing_element_container(root, index, positional)
            .and_then(|held| Self::readonly_bound_hash_entry(&held, key))
        {
            Some(value) => Err(Self::refuse_element_store(value)),
            None => Ok(()),
        }
    }

    fn exec_index_assign_expr_nested_op_body(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        outer_positional: bool,
        inner_positional: bool,
        target_slot: Option<u32>,
    ) -> Result<(), RuntimeError> {
        // A target variable still holding a deferred vivification token has no
        // container at either level yet; walk-create the whole chain instead of
        // resolving the token to `Any` and dropping the write.
        if let Some(result) = self.try_deferred_token_index_assign(
            code,
            name_idx,
            target_slot,
            &[inner_positional, outer_positional],
        ) {
            return result;
        }
        let var_name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        let var_sym = code.const_sym(name_idx);
        let decl = self.store_decl(code, target_slot, false);
        let place = self.store_place(code, target_slot, false, &var_name);
        self.check_store_place(place, &var_name);
        let native_fill = {
            let declared = self.decl_type_constraint(decl, &var_name);
            let tc = self.declared_element_type(&var_name, declared);
            Self::native_fill_for_constraint(tc.as_deref())
        };
        let row_fill = Self::native_fill_for_constraint(None);
        let inner_idx = self.stack.pop().unwrap_or(Value::NIL);
        let outer_idx = self.stack.pop().unwrap_or(Value::NIL);
        self.refuse_every_key_store(&outer_idx, outer_positional)?;
        let inner_idx = self.itemized_as_single_subscript(inner_idx, inner_positional)?;
        let outer_idx = self.itemized_as_single_subscript(outer_idx, outer_positional)?;
        if inner_positional {
            self.refuse_outside_shape_of(code, name_idx, target_slot, &inner_idx)?;
        }
        // The keys below are carried as strings; a positional subscript that is
        // a Bool or a non-integer number names the element its `Int` does
        // (`@range[$which][not $upper] = $mid`, Geo::Basic's geohash).
        let inner_idx = if inner_positional {
            crate::vm::vm_positional_index_key::positional_index_as_int(inner_idx)
        } else {
            inner_idx
        };
        let outer_idx = if outer_positional {
            crate::vm::vm_positional_index_key::positional_index_as_int(outer_idx)
        } else {
            outer_idx
        };
        let inner_idx = match self.place_env_get_sym(place, var_sym).cloned() {
            Some(root) if !inner_positional => self.coerced_hash_index(&root, inner_idx)?,
            _ => inner_idx,
        };
        // `my %h is default(7); %h<c>[0] = 1`: a value that is no list is its
        // own element 0, so the store is one to the missing element.
        if outer_positional
            && outer_idx.as_int() == Some(0)
            && self.element_reads_scalar_default(place, var_sym, &inner_idx, inner_positional)
        {
            self.stack.push(inner_idx);
            return self.exec_index_assign_expr_named_op_inner(
                code,
                name_idx,
                inner_positional,
                target_slot,
                false,
                None,
            );
        }
        // A finite integer Range as the outer positional subscript
        // (`@a[1][1..2] = <A B>`) is a slice over its elements, same as `(1,2)`.
        let outer_idx = if outer_positional {
            super::vm_positional_index_key::flat_store_indices(
                outer_idx,
                self.place_env_get_sym(place, var_sym),
                std::iter::once(&inner_idx),
            )
        } else {
            outer_idx
        };
        if let Some(root) = self.place_env_get_sym(place, var_sym) {
            // Another thread may resize the row that is measured here.
            let _structure = crate::value::container_lock::ContainerRowGuard::acquire(
                || crate::vm::vm_var_deferred_token::chain_read_guard(root),
                |level| {
                    (level == 0).then(|| {
                        root.with_deref(|held| {
                            crate::vm::vm_var_deferred_token::row_guard_keys(
                                held,
                                &inner_idx.to_string_value(),
                                inner_positional,
                            )
                        })
                    })?
                },
            );
            super::vm_shaped_bounds::refuse_store_past_list(
                root,
                &[&inner_idx, &outer_idx],
                &[inner_positional, outer_positional],
            )?;
        }
        let raw_val = self.stack.pop().unwrap_or(Value::NIL);
        let is_bind_value = Self::is_bind_index_value(&raw_val);
        let (val, _) = Self::unwrap_bind_index_value(raw_val.clone());
        // ADR-0040's store boundary, Proxy half: a chained subscript still
        // lands in an element `Scalar`, so an assigned `Proxy` FETCHes. A `:=`
        // bind installs the Proxy itself and is exempt.
        let val = if is_bind_value {
            val
        } else {
            // What a container holds is stored, not the container
            // (`%h<a><b> = @a.head`).
            self.fetch_proxy_for_store(val.into_copied_element())?
        };

        if let Some(root) = self.place_env_get_sym(place, var_sym).cloned()
            && let Some(result) = self.store_below_seq(
                code,
                root,
                &[&inner_idx, &outer_idx],
                &[inner_positional, outer_positional],
                &raw_val,
            )
        {
            return result;
        }
        if let Some(root) = self.place_get_sym(place, &var_name, var_sym)
            && let Some(result) = self.store_past_one_items(
                code,
                (name_idx, target_slot),
                root,
                (
                    &[inner_idx.clone(), outer_idx.clone()],
                    &[inner_positional, outer_positional],
                ),
                None,
                &raw_val,
            )
        {
            return result;
        }
        if !inner_positional {
            match self.refuse_keyless_step(place, var_sym, &inner_idx) {
                // rakudo binds in the Failure that the key reads, which nothing
                // keeps.
                Err(_) if is_bind_value => {
                    self.stack.push(val);
                    return Ok(());
                }
                refused => refused?,
            }
        }
        if !inner_positional
            && !outer_positional
            && let Some(root) = self.place_env_get_sym(place, var_sym)
        {
            refuse_key_of_weight(root, &inner_idx)?;
        }
        if !is_bind_value
            && !outer_positional
            && let Some(root) = self.place_env_get_sym(place, var_sym)
        {
            Self::refuse_bare_hash_value(root, &inner_idx, inner_positional, &outer_idx)?;
        }
        if !inner_positional && let Some(root) = self.place_env_get_sym(place, var_sym).cloned() {
            self.check_chained_hash_step(&root, &inner_idx, &outer_idx, outer_positional)?;
        }
        if let Some(root) = self.place_get_sym(place, &var_name, var_sym)
            && let Some(result) = self.store_past_slice_steps(
                code,
                (name_idx, target_slot),
                &root,
                (
                    &[inner_idx.clone(), outer_idx.clone()],
                    &[inner_positional, outer_positional],
                ),
                &raw_val,
            )
        {
            return result;
        }
        let bare_root = self
            .place_env_get_sym(place, var_sym)
            .filter(|root| element_wants_container(root, &inner_idx, inner_positional))
            .cloned();
        if let Some(root) = bare_root {
            self.settle_deferred_element(&root, &inner_idx, inner_positional)?;
            if !is_bind_value {
                self.vivify_element_cell(&root, &inner_idx, inner_positional, outer_positional)?;
            }
        }

        // A slice indexed again (`$n[0..1][0] = v`, `@a[1, 3][1] = v`,
        // `%h<a b>[1] = v`; here `inner_idx` is the subscript next to the
        // variable): the second, positional subscript picks an element OF THE
        // SLICE, so the store is the single-level `$n[keys[i]] = v` /
        // `%h{keys[i]} = v` -- the slice hands out the target's own elements
        // (#19890).
        let slice_keys = if outer_positional && !is_bind_value {
            match inner_idx.view() {
                ValueView::Array(..) => Some(inner_idx.clone()),
                _ if inner_positional => finite_int_range_as_list(&inner_idx),
                _ => None,
            }
        } else {
            None
        };
        if let Some(keys) = slice_keys
            && let ValueView::Array(keys, ..) = keys.view()
            && let ValueView::Int(i) = outer_idx.view()
        {
            if let Some(key) = usize::try_from(i)
                .ok()
                .and_then(|i| keys.items().get(i))
                .cloned()
            {
                self.stack.push(val);
                self.stack.push(key);
                return self.exec_index_assign_expr_named_op(
                    code,
                    name_idx,
                    inner_positional,
                    target_slot,
                    false,
                );
            }
            // An index past the slice's end names no element of the target:
            // the slice is an immutable List of the selected values, and its
            // missing element is no container (rakudo: X::Assignment::RO,
            // "Cannot modify an immutable List ((1 2))", #19993).
            let root = self.place_env_get_sym(place, var_sym).cloned();
            let selected: Vec<Value> = keys
                .items()
                .iter()
                .map(|key| {
                    root.as_ref()
                        .and_then(|root| {
                            let _structure =
                                crate::vm::vm_var_deferred_token::chain_read_guard(root);
                            Self::existing_element_container(root, key, inner_positional)
                        })
                        .map(|elem| elem.deref_container())
                        .unwrap_or(Value::NIL)
                })
                .collect();
            return Err(RuntimeError::assignment_ro_value(Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(selected)),
                crate::value::ArrayKind::List,
            )));
        }
        // Junction / slice outer subscript (`%h<x>{any('p','q')} = v`,
        // `%h<x>{@k} = (...)`): autothread per outer key. The rest of this op
        // handles a single scalar outer key, so re-dispatch for each expanded
        // key (previously the junction/array was stringified into one garbage
        // entry, so a later read of any real key returned Any).
        if matches!(
            outer_idx.view(),
            ValueView::Junction { .. } | ValueView::Array(..)
        ) {
            let outer_keys: Vec<Value> = match outer_idx.view() {
                ValueView::Junction { values, .. } => values.as_ref().clone(),
                ValueView::Array(a, ..) => a
                    .items()
                    .iter()
                    .map(|key| match crate::runtime::utils::holds_code(key) {
                        true => key.deref_clone(),
                        false => key.clone(),
                    })
                    .collect(),
                _ => unreachable!(),
            };
            // A scalar RHS goes to every junction key; a slice/junction RHS
            // pairs element-wise.
            let vals: Vec<Value> = match (outer_idx.view(), val.view()) {
                (ValueView::Junction { .. }, ValueView::Junction { values: jv, .. }) => {
                    jv.as_ref().clone()
                }
                (ValueView::Junction { .. }, _) => vec![val.clone(); outer_keys.len()],
                _ if is_bind_value => {
                    self.assignment_rhs_values_bounded(&val, outer_keys.len().max(1))?
                }
                _ => self.slice_source_values(&val, outer_keys.len().max(1))?,
            };
            let slice = matches!(outer_idx.view(), ValueView::Array(..));
            let mut stored = Vec::with_capacity(if slice { outer_keys.len() } else { 0 });
            for (i, ok) in outer_keys.into_iter().enumerate() {
                let v = vals.get(i).cloned().unwrap_or(Value::NIL);
                // Re-dispatch with a single scalar outer key. Stack order
                // (bottom→top): value, outer_idx, inner_idx.
                self.stack.push(v);
                self.stack.push(ok);
                self.stack.push(inner_idx.clone());
                self.exec_index_assign_expr_nested_op(
                    code,
                    name_idx,
                    outer_positional,
                    inner_positional,
                    target_slot,
                )?;
                let result = self.stack.pop();
                if slice {
                    stored.extend(result);
                }
            }
            // A slice store answers the elements it filled, not its source,
            // which may be endless.
            self.stack
                .push(if slice { Value::array(stored) } else { val });
            return Ok(());
        }

        // ADR-0040 slice 4: a value assigned through a chained subscript lands
        // in an element slot, so it itemizes exactly like a single-level
        // `%h<a> = [1,2]` does (raku: `%h<a><b> = [1,2]` then `%h<a><b>.raku`
        // is `$[1, 2]`, and ONE item in list context). Slice 1 hooked the
        // single-level op's entry; this is the same hook for the two-level one.
        // A `:=` bind is excluded — a bound element keeps the source's bare
        // value — and so is a slice/junction inner subscript, whose RHS the
        // sites below split per element (itemizing it whole would change the
        // arity).
        // Kept un-itemized for the one destination that is NOT an element slot:
        // a `Pair`'s value takes a whole-container STORE (`@a = LIST`), where
        // itemizing would nest the assigned list one level deeper.
        let val_unitemized = val.clone();
        let val = if matches!(
            inner_idx.view(),
            ValueView::Junction { .. } | ValueView::Array(..)
        ) {
            val
        } else {
            val.itemize_for_element_store()
        };

        // A user-defined Associative/Positional object as the chained-subscript
        // base (`$q<foo>[0] = v` where `$q` is a URI::Query instance): read the
        // inner collection via AT-KEY/AT-POS; a Proxy element routes the write
        // through its STORE (URI's read-only lists throw X::Assignment::RO
        // from there).
        if let Some(target) = self.index_assign_root_object(&var_name) {
            let at = self.object_subscript_accessor(&target, inner_positional);
            if let Some(at) = at {
                let accessor_answers_values = self.accessor_answers_values(&target, at);
                // ADR-0067 slice 4: the accessor is called exactly ONCE here and
                // BOTH its container and its value are kept. The old code
                // discarded the container on this line, which is why an `is rw`
                // accessor's location was never written through.
                let returned =
                    self.try_compiled_method_or_interpret(target, at, vec![inner_idx.clone()])?;
                // An `is rw` accessor hands its `Proxy` back as a container
                // (#7748), so FETCH to reach the collection the OUTER subscript
                // addresses. `deref_container` alone answers the `Proxy` itself,
                // and every reader below (the instance probe, the element scan)
                // would then miss.
                let inner = if returned.is_proxy_value() {
                    loan_env!(self, auto_fetch_proxy(&returned))?
                } else {
                    returned.deref_container()
                };
                // The inner collection is itself a user-defined instance: route
                // the outermost write through its ASSIGN-POS/ASSIGN-KEY
                // (`$obj<support><source> = v` with both levels custom
                // Associative — META6's AutoAssoc). The instance's attribute
                // cell is shared, so the mutation is visible through the base.
                // An instance with a role mixed in (`$obj but Role`, Red's JSON
                // items) is one too: the role serves the subscripts.
                let inner_object = match inner.view() {
                    ValueView::Instance { class_name, .. } => Some((class_name.resolve(), false)),
                    ValueView::Mixin(wrapped, _) => match wrapped.view() {
                        ValueView::Instance { class_name, .. } => {
                            Some((class_name.resolve(), true))
                        }
                        _ => None,
                    },
                    _ => None,
                };
                if let Some((icn, mixed)) = inner_object {
                    let assign = if outer_positional {
                        "ASSIGN-POS"
                    } else {
                        "ASSIGN-KEY"
                    };
                    if self.has_user_method(&icn, assign)
                        || (mixed && self.types.mixin_composes_method(&inner, assign))
                    {
                        self.try_compiled_method_or_interpret(
                            inner,
                            assign,
                            vec![outer_idx, val.clone()],
                        )?;
                        self.stack.push(val);
                        return Ok(());
                    }
                    // No `ASSIGN-POS`/`ASSIGN-KEY`, but the inner instance may
                    // still hand back a writable LOCATION from its own rw
                    // accessor — an `is rw` `AT-POS` returning a `Proxy`, the
                    // shape `$obj[i] = v` already writes through at one level.
                    // Fusing the two levels (`$obj[i][j] = v`) used to drop the
                    // write: nothing here descended past the inner collection.
                    if let Some(at_outer) = self.object_subscript_accessor(&inner, outer_positional)
                    {
                        let location = self.try_compiled_method_or_interpret(
                            inner.clone(),
                            at_outer,
                            vec![outer_idx.clone()],
                        )?;
                        if let Some(assigned) = self.assign_lvalue_container(&location, val.clone())
                        {
                            assigned?;
                            self.stack.push(val);
                            return Ok(());
                        }
                        if !mixed && self.types.instance_is_plain_user_object(&icn) {
                            self.assign_to_accessor_value(location, val.clone())?;
                            self.stack.push(val);
                            return Ok(());
                        }
                    }
                }
                // A `.map(...).List` the accessor returned may be unread yet.
                self.reify_unread_lists(&inner)?;
                let idx_u = crate::runtime::to_int(&outer_idx) as usize;
                let elem = match inner.view() {
                    ValueView::Array(items, _) => items.get(idx_u).cloned(),
                    ValueView::Seq(items)
                    | ValueView::HyperSeq(items)
                    | ValueView::RaceSeq(items) => items.get(idx_u).cloned(),
                    ValueView::Slip(items) => items.get(idx_u).cloned(),
                    _ => None,
                };
                if let Some(elem) = &elem
                    && let ValueView::Proxy { storer, .. } = elem.view()
                {
                    if storer.is_nil() {
                        return Err(RuntimeError::assignment_ro(None));
                    }
                    self.call_sub_value(storer.clone(), vec![elem.proxy_object(), val.clone()])?;
                    self.stack.push(val);
                    return Ok(());
                }
                // A List's elements are writable only through a container of
                // their own.
                let is_list = match inner.descalarize().view() {
                    ValueView::Array(_, kind) => matches!(
                        kind,
                        crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList
                    ),
                    ValueView::Seq(body) => matches!(
                        body.view(),
                        crate::value::SeqView::List | crate::value::SeqView::ItemList
                    ),
                    _ => false,
                };
                if is_list
                    && outer_positional
                    && elem.as_ref().is_some_and(|elem| {
                        !matches!(
                            elem.view(),
                            ValueView::Scalar(_) | ValueView::ContainerRef(_)
                        )
                    })
                {
                    let held = elem.map_or(Value::NIL, |elem| elem.deref_container());
                    return Err(
                        RuntimeError::assignment_ro_value(inner.descalarize().clone())
                            .refusing(held),
                    );
                }
                // The step reached a value that has no keys, or a value that is
                // no element container and holds no elements of its own.
                if !is_bind_value {
                    if !outer_positional
                        && let Some(refusal) = self.element_key_store_refusal(&inner)
                    {
                        return Err(refusal);
                    }
                    // (An accessor that ends in `nextsame` answers the inherited
                    // element's own location, which the store below fills.)
                    if accessor_answers_values
                        && !returned.is_container_ref()
                        && !matches!(returned.view(), ValueView::HashEntryRef { .. })
                        && (matches!(inner.view(), ValueView::Nil | ValueView::Package(_))
                            || outer_positional
                                && matches!(outer_idx.view(), ValueView::Int(0))
                                && inner.is_one_element_scalar())
                    {
                        return Err(self.assignment_ro_error_for(inner));
                    }
                }
                // ADR-0067 slice 4: an `is rw` accessor handed back the element's
                // LOCATION. Descend into it and store there, instead of falling
                // through to the generic Hash/Array walk — whose root is this
                // object, not a container, so the write was dropped.
                if let Some(mut container) =
                    crate::vm::vm_lvalue_object_subscript::lvalue_object_step_container(
                        &returned,
                        outer_positional,
                    )
                {
                    // A `*-1`-style subscript resolves against the container it
                    // indexes, which is only known now the step produced it.
                    let outer_idx =
                        if outer_positional && matches!(outer_idx.view(), ValueView::Sub(_)) {
                            self.resolve_whatever_index_for_target(outer_idx, Some(&container))
                        } else {
                            outer_idx
                        };
                    assign_into_nested_container_keyed(
                        &mut container,
                        &outer_idx.to_string_value(),
                        Some(&outer_idx),
                        val.clone(),
                    )?;
                    self.stack.push(val);
                    return Ok(());
                }
            }
        }
        // A `*-1`-style INNER subscript (`@a[*-1]<k> = v`) resolves against the
        // container that level indexes -- here the root variable itself, since
        // the inner level is the first subscript applied to it. Without this the
        // unresolved `WhateverCode` was stringified straight into a key, so the
        // write landed in a garbage slot and a later read of the real one
        // returned Any. (The outer subscript already had this resolution, just
        // below; only the inner one was missing.)
        let inner_idx = if inner_positional && matches!(inner_idx.view(), ValueView::Sub(_)) {
            let root = self.place_env_get_sym(place, var_sym).cloned();
            refuse_before_start(self.resolve_whatever_index_for_target(inner_idx, root.as_ref()))?
        } else {
            inner_idx
        };
        // An object hash (`my %h{Any}`) files its entries under the key's
        // `.WHICH`, never the key's string form, so the chained store
        // `%h{$obj}[3] = v` must find the same entry `%h{$obj}` does.
        let inner_object_key = (!inner_positional
            && self
                .place_env_get_sym(place, var_sym)
                .is_some_and(|root| self.is_object_hash(&root.deref_container())))
        .then(|| inner_idx.clone());
        let inner_key = match &inner_object_key {
            Some(obj) => crate::runtime::utils::value_which_key(obj),
            None if !inner_positional && Self::key_runs_str(&inner_idx) => {
                self.plain_hash_key(&inner_idx)?
            }
            None => inner_idx.to_string_value(),
        };
        // A WhateverCode array index (`%h<k>[*-0] = v` / `@a[0][*-1] = v`) must be
        // resolved against the inner container's current length before it becomes
        // a key — a freshly-vivified inner array is length 0, so `*-0` is 0.
        // (`to_string_value` on the unresolved WhateverCode yields a non-numeric
        // key, so the assignment was silently dropped.) `outer_idx` is the trailing
        // `[...]` subscript; `inner_key` is the container it indexes into.
        let outer_idx = if outer_positional && matches!(outer_idx.view(), ValueView::Sub(_)) {
            // (A variable a closure captured is read through its cell.)
            let root = self.place_env_get_sym(place, var_sym).map(|root| {
                let root = root.deref_container();
                crate::vm::vm_storage_backed_instance::storage_backed_step_target(
                    &root,
                    inner_positional,
                )
                .unwrap_or(root)
            });
            let structure = self.chained_path_guard(
                place,
                &var_name,
                std::slice::from_ref(&inner_key),
                std::slice::from_ref(&inner_positional),
            );
            let inner_container: Option<Value> = match root.as_ref().map(Value::view) {
                Some(ValueView::Hash(map)) => map.get(&inner_key).cloned(),
                Some(ValueView::Array(arr, ..)) => inner_key
                    .parse::<usize>()
                    .ok()
                    .and_then(|i| arr.items().get(i).cloned()),
                _ => None,
            };
            drop(structure);
            let index = self.resolve_whatever_index_for_target(outer_idx, inner_container.as_ref());
            // A row without containers refuses any index (a `Range` or a `Seq`
            // is not counted above, so `*-1` is before its start).
            if matches!(index.view(), ValueView::Int(i) if i < 0)
                && !is_bind_value
                && let Some(row) = inner_container.as_ref().and_then(row_without_containers)
            {
                return Err(RuntimeError::assignment_ro_value(row));
            }
            refuse_before_start(index)?
        } else {
            outer_idx
        };
        let outer_key = if !outer_positional && Self::key_runs_str(&outer_idx) {
            self.plain_hash_key(&outer_idx)?
        } else {
            outer_idx.to_string_value()
        };

        // ADR-0040 §9, seen from the DESTINATION side -- the chained twin of
        // the single-subscript probe in `vm_var_assign_element.rs`. An element
        // can legitimately BE a `Proxy` container (`@a[0][0] := Proxy.new(...)`),
        // and such an element mediates its own store: `@a[0][0] = 7` must fire
        // that `Proxy`'s `STORE`, not overwrite the container with a plain
        // value. Checked here, above every descent arm below, because each of
        // them ends in a plain `Value::assign_element_slot` /
        // `Value::hash_insert_through` that would replace it -- the same "one
        // hook above the dispatch" shape the single-subscript op uses. A `:=`
        // bind is installing a container, not storing, so it is excluded.
        if !is_bind_value
            && let Some(proxy) = self.chained_element_store_proxy(
                place,
                &var_name,
                std::slice::from_ref(&inner_key),
                std::slice::from_ref(&inner_positional),
                &outer_idx,
                outer_positional,
            )
        {
            loan_env!(self, store_proxy_lvalue(&proxy, val.clone()))?;
            // The STORE may have written a caller lexical by name (the same
            // drain the single-subscript `Proxy`-store site runs).
            self.apply_pending_rw_writeback(code);
            self.stack.push(Self::stored_proxy_answer(&proxy, val));
            return Ok(());
        }

        // ADR-0049 at the CHAINED store: a `Nil` rvalue can never be left in
        // an element slot -- it decays to the default of the container it
        // lands in, which here is the ROW the inner subscript reaches
        // (`@d[0]`), not the root variable. `nested_store_nil_default` carries
        // why that distinction matters and which ladder decides it; the row is
        // peeked read-only with the same one-step walk the `*-1` resolution
        // above uses, and is absent exactly when the arms below are about to
        // walk-create it. Placed under the `Proxy` arm on purpose: a `Proxy`
        // element is not a `Scalar`, so its `STORE` takes the raw `Nil`. A
        // `:=` bind replaces the element container rather than storing into
        // it, so `Nil` stays `Nil` there too.
        let row_structure = self.chained_path_guard(
            place,
            &var_name,
            std::slice::from_ref(&inner_key),
            std::slice::from_ref(&inner_positional),
        );
        let row = self.place_env_get_sym(place, var_sym).and_then(|root| {
            crate::vm::vm_var_assign_bind_path::subscript_peek_step(
                root,
                &inner_key,
                inner_positional,
            )
        });
        let bound_leaf_cell = (!is_bind_value)
            .then(|| {
                row.as_ref().and_then(|row| {
                    self.element_cell_with_metadata(row, &outer_idx, outer_positional)
                })
            })
            .flatten();
        drop(row_structure);
        let instance_row = self.place_env_get_sym(place, var_sym).and_then(|root| {
            crate::vm::vm_storage_backed_instance::peek_row(
                root,
                std::slice::from_ref(&inner_key),
                &[inner_positional],
            )
        });
        if self.store_into_row_storage(
            code,
            instance_row,
            &outer_idx,
            outer_positional,
            &raw_val,
        )? {
            return Ok(());
        }
        // A Capture's element takes the store itself (`@a[0][0] = 7` over a
        // `\($x)`).
        if let Some(stored) = row.as_ref().and_then(|row| {
            self.store_into_captured_element(row, outer_idx.clone(), outer_positional, &raw_val)
        }) {
            self.stack.push(stored?);
            return Ok(());
        }
        // `%h<a>[0] = v` over a defined scalar element: index 0 is the
        // element's own container, so this is the single-level `%h<a> = v`,
        // with that store's type check (#23396); any other index is out of
        // range. A QuantHash's weights are such scalars too.
        let root = self.place_env_get_sym(place, var_sym);
        let root_shape = root.map_or(ElementHolder::Containers, ElementHolder::of);
        let scalar = match (&row, root_shape) {
            (None, ElementHolder::Weights) if !inner_positional => Some(Value::int(0)),
            _ => row.as_ref().map(Value::deref_container),
        };
        if let Some(scalar) = scalar
            && let Some(at) = scalar_slot_position(&scalar, outer_positional, &outer_key)
        {
            if is_bind_value {
                return Err(RuntimeError::bind_lhs());
            }
            at?;
            let bare = row.as_ref().is_some_and(|row| {
                row.is_immutable_element()
                    || matches!(root_shape, ElementHolder::BareValues) && !row.is_container_ref()
            });
            if bare {
                return Err(RuntimeError::assignment_ro_value(scalar));
            }
            self.stack.push(val_unitemized);
            self.stack.push(inner_idx);
            return self.exec_index_assign_expr_named_op(
                code,
                name_idx,
                inner_positional,
                target_slot,
                false,
            );
        }
        if !is_bind_value
            && let Some(row) = &row
            && self.try_chained_sequence_store(
                row,
                &outer_idx,
                &val_unitemized,
                outer_positional,
            )?
        {
            self.stack.push(val);
            return Ok(());
        }
        let val = if let Some(cell) = &bound_leaf_cell {
            self.element_store_through_cell(cell, val)?
        } else if val.is_nil() && !is_bind_value {
            let missing = match &row {
                Some(row) => self.list_element_nil(row, &outer_idx)?,
                None => None,
            };
            missing.unwrap_or_else(|| self.nested_store_nil_default(row, outer_positional))
        } else {
            val
        };

        // The ROOT is itself a `Pair` (`my $p = (c => [1,2]); $p<c>[0] = 9`).
        // The inner subscript addresses the Pair's value, and the outer one
        // then indexes THAT — neither arm below recognizes a Pair as a root, so
        // the whole store used to be dropped while reporting success.
        // A captured or aliased `$p` holds it in a cell.
        if let Some(root) = self.place_env_get_sym(place, var_sym).cloned() {
            let root = root.into_deref();
            let inner_key_for_pair = (!inner_positional).then_some(inner_key.as_str());
            if let Some(mut aggregate) = Self::pair_subscript_aggregate(&root, inner_key_for_pair) {
                assign_into_nested_container(&mut aggregate, &outer_key, val.clone())?;
                self.stack.push(val);
                return Ok(());
            }
            // So is a Capture: `$c[0][1] = v` stores into the captured Array.
            if !is_bind_value
                && let Some(aggregate) =
                    super::vm_capture_element_store::capture_subscript_aggregate(
                        root.deref_container().descalarize(),
                        &inner_idx,
                        inner_positional,
                        outer_positional,
                    )
            {
                let mut aggregate = aggregate?;
                self.check_aggregate_element_types(&aggregate, std::slice::from_ref(&val))?;
                assign_into_nested_container(&mut aggregate, &outer_key, val.clone())?;
                self.stack.push(val);
                return Ok(());
            }
            if let Some(err) =
                Self::pair_subscript_store_refusal(&root, inner_positional, inner_key_for_pair)
            {
                return Err(err);
            }
            // The INNER step lands on a `Pair` and the OUTER subscript addresses
            // its value (`%h<x><y> = v`, `@a[0]<c> = v`). That is a STORE into
            // the container the Pair holds, so it takes the un-itemized rvalue
            // and bypasses the element-store arms below — which recognize no
            // Pair and would clobber it with a fresh container.
            if !outer_positional
                && let Some(step) = {
                    let _structure = self.chained_path_guard(
                        place,
                        &var_name,
                        std::slice::from_ref(&inner_key),
                        std::slice::from_ref(&inner_positional),
                    );
                    crate::vm::vm_var_assign_bind_path::subscript_peek_step(
                        &root,
                        &inner_key,
                        inner_positional,
                    )
                }
                && let Some(aggregate) = Self::pair_subscript_aggregate(&step, Some(&outer_key))
            {
                store_into_pair_aggregate(&aggregate, val_unitemized);
                self.stack.push(val);
                return Ok(());
            }
        }

        // `my Int @a; @a[0][1] = 5` must die: descending a second subscript through an
        // element that does not exist autovivifies an Array/Hash *into* that
        // element, and a typed container refuses it. mutsu silently accepted it
        // and left `[[(Int) 5]]` where raku throws "Type check failed for an
        // element of @a[0]; expected Int but got Array ([])".
        //
        // This reads the constraint off the
        // CONTAINER (`ArrayData::value_type`) rather than off the variable's
        // declaration, so it fires for any root that reaches this op -- a `my`
        // array, a `:=`-bound alias, or the shared array an attribute accessor
        // hands back.
        if let Some(err) = self.lvalue_root_temp_not_a_container(&var_name) {
            return Err(err);
        }
        if let Some(err) =
            self.typed_element_autoviv_error(place, &var_name, &inner_key, outer_positional)
        {
            return Err(err);
        }
        let val = if is_bind_value {
            val
        } else {
            let inner = {
                let _structure = self.chained_path_guard(
                    place,
                    &var_name,
                    std::slice::from_ref(&inner_key),
                    std::slice::from_ref(&inner_positional),
                );
                self.place_env_get(place, &var_name).and_then(|root| {
                    crate::vm::vm_var_assign_bind_path::subscript_peek_step(
                        root,
                        &inner_key,
                        inner_positional,
                    )
                })
            };
            match inner {
                Some(inner) => self.typed_leaf_value(&inner, val)?,
                None => val,
            }
        };

        // Autovivify the root. A declared-but-undefined scalar (`my $x;` holds
        // the `Any` type object) needs this just as much as a wholly absent
        // variable does: raku vivifies a *chained* subscript write through an
        // undefined scalar (`my $x; $x<a><b> = 1` is `${:a(${:b(1)})}`), and
        // without this the write went into a throwaway temporary and `$x` was
        // left reading `Any`. The deeper (3+ level) op already retried its walk
        // against a non-container root, which is why only the two-level chain
        // dropped the write. A *defined* value is left alone — raku dies with
        // "does not support associative indexing" there, which is a separate
        // gap, not something to paper over by clobbering the value.
        let root_needs_viv = match self.place_env_get_sym(place, var_sym) {
            None => true,
            // Undefined == `Nil` or a type object, matching `.defined`.
            Some(v) => {
                let v = v.deref_container().descalarize().clone();
                matches!(v.view(), ValueView::Nil | ValueView::Package(_))
            }
        };
        if root_needs_viv {
            // Array if the inner subscript was positional (`[...]`), otherwise
            // Hash. For sigiled vars (`@x`, `%h`) the sigil already constrains
            // the kind, so this mainly matters for scalar `$x` autoviv.
            let init = if var_name.starts_with('@') {
                Value::real_array(Vec::new())
            } else if var_name.starts_with('%') {
                Value::hash(ValueMap::default())
            } else if inner_positional {
                Value::real_array(Vec::new())
            } else {
                Value::hash(ValueMap::default())
            };
            // A container autovivified into a `$` scalar is held by a Scalar
            // container, so it itemizes (`$x.raku` is `${...}` / `$[...]`,
            // not `{...}` / `[...]`) — the same rule `itemize_for_element_store`
            // applies to a nested autovivified element.
            let init = if var_name.starts_with(['@', '%']) {
                init
            } else {
                init.itemize_for_element_store()
            };
            // The walk below goes through the root `env_root_descended_mut_tracked`
            // resolves, which is not always the env entry (a file-scope lexical's
            // unit slot, a capture cell): vivify an undefined one there too, as
            // the same node, so the store lands where the variable is read
            // (#14647).
            if let Some(root) = self.place_root_mut(place, &var_name).as_deref_mut()
                && matches!(
                    root.deref_container().descalarize().view(),
                    ValueView::Nil | ValueView::Package(_)
                )
            {
                *root = init.clone();
            }
            self.place_env_insert(place, &var_name, init);
        }

        // An object in the element (`@a[0]<k> = v`, `%h<o>[1] = v`) serves the
        // outer subscript itself; the walk below would replace it with a fresh
        // container.
        let element = if is_bind_value {
            None
        } else {
            let _structure = self.chained_path_guard(
                place,
                &var_name,
                std::slice::from_ref(&inner_key),
                std::slice::from_ref(&inner_positional),
            );
            self.place_env_get_sym(place, var_sym).and_then(|root| {
                crate::vm::vm_var_assign_bind_path::subscript_peek_step(
                    root,
                    &inner_key,
                    inner_positional,
                )
            })
        };
        if !outer_positional
            && let Some(refused) = element
                .as_ref()
                .and_then(|element| self.element_key_store_refusal(element))
        {
            return Err(refused);
        }
        if let Some(object) = element.filter(|element| {
            matches!(
                element.deref_container().descalarize().view(),
                ValueView::Instance { .. }
                    | ValueView::Mixin(..)
                    | ValueView::Enum { .. }
                    | ValueView::Sub(_)
            )
        }) {
            if let Some(stored) =
                self.assign_through_object_location(&object, &outer_idx, &val, outer_positional)
            {
                stored?;
                self.stack.push(val);
                return Ok(());
            }
            let object = object.deref_container().descalarize().clone();
            if self.object_without_subscripts(&object, outer_positional) {
                if !outer_positional {
                    return Err(Self::no_associative_indexing(&object));
                }
                // Index 0 is the element's own container, as for a scalar.
                if let ValueView::Int(i) = outer_idx.view() {
                    if i != 0 {
                        return Err(RuntimeError::out_of_range("Index", Value::int(i), "0..0"));
                    }
                    self.stack.push(val);
                    self.stack.push(inner_idx);
                    return self.exec_index_assign_expr_named_op_inner(
                        code,
                        name_idx,
                        inner_positional,
                        target_slot,
                        false,
                        None,
                    );
                }
            }
        }

        // Handle Array-as-outer-container (e.g. `@array[42][23] = 17`,
        // `@array[42]<key> = 17`). `inner_key` is the first/closer subscript
        // value (here "42"). `outer_key` is the outermost subscript value
        // (here "23" or "key"). We autovivify the missing entry at
        // `inner_i` based on `outer_positional`.
        // Drop the locals copy first so the Arc refcount is 1 (avoids
        // unnecessary cloning in Arc::make_mut).
        self.place_release_slot_copy(place, code, &var_name, |v| {
            matches!(v.view(), ValueView::Array(..))
        });
        // ADR-0068 §4 step 3: a CHAINED subscript store (`%h<k>[$i] = v`,
        // `@a[$i]<k> = v`) mutates the inner container through
        // `gc_contents_mut` exactly as the single-subscript store below does,
        // but it was on none of the three guarded funnels — measured with the
        // §1.2 breakpoint oracle, `%h<k>[$i] = 1` from 20 threads hit zero of
        // them and SIGSEGV'd on 24 of 24 runs where rakudo answers 1000. Take
        // the same cell-keyed exclusion the named single-subscript store takes;
        // `env_root_descended_mut_tracked` reports the outermost cell the
        // descent stepped through, which is what makes the key shared between
        // threads (a node-keyed lock excludes nothing — `Gc::make_mut` copies
        // an aliased node, see ADR-0068 §7).
        if !is_bind_value
            && let Some(mut slot) = {
                let _structure = self.chained_path_guard(
                    place,
                    &var_name,
                    std::slice::from_ref(&inner_key),
                    std::slice::from_ref(&inner_positional),
                );
                self.place_env_get_sym(place, var_sym).and_then(|root| {
                    crate::vm::vm_var_assign_bind_path::subscript_peek_step(
                        root,
                        &inner_key,
                        inner_positional,
                    )
                })
            }
        {
            self.prepare_bound_cell_for_chained_store(&mut slot, outer_positional)?;
        }
        let mut nested_cell_addr: Option<usize> = None;
        // What a QuantHash element stored, when it took the store.
        let mut quanthash_answer: Option<Value> = None;
        if let Some(handled) = self
            .place_root_mut_tracked(place, &var_name, &mut nested_cell_addr)
            .as_deref_mut()
            .and_then(|container| {
                // An `is Array` subclass root is mutated through its backing
                // storage, shared with the instance (#12907).
                let mut storage = crate::vm::vm_storage_backed_instance::storage_backed_step_target(
                    container,
                    inner_positional,
                );
                let container = storage.as_mut().unwrap_or(container);
                // The row's stripe as well: `try_fast_nested_element_assign`
                // writes a row under that one alone.
                let _struct_guard = crate::value::container_lock::ContainerRowGuard::acquire(
                    || {
                        crate::value::container_lock::ContainerStructGuard::acquire_for(
                            nested_cell_addr,
                            container,
                        )
                    },
                    |level| {
                        (level == 0).then(|| {
                            crate::vm::vm_var_deferred_token::row_guard_keys(
                                container,
                                &inner_key,
                                inner_positional,
                            )
                        })?
                    },
                );
                container.with_array_mut(|outer_arr, _| -> Result<bool, RuntimeError> {
                    refuse_key_before_start(&inner_key)?;
                    let Ok(inner_i) = inner_key.parse::<usize>() else {
                        return Ok(false);
                    };
                    // Container identity (§3): write through a shared node.
                    let arr = crate::value::gc_data_mut(outer_arr);
                    Self::autoviv_resize_tracking(
                        arr,
                        inner_i,
                        Self::missing_slot_fill(arr, &native_fill),
                    )?;
                    // A Buf/Blob-shaped Instance in the slot (`@a[0]` holding a
                    // `Buf[uint64]`) carries its element storage in a shared
                    // attribute cell, not as a raw Array/Hash payload, so the
                    // `needs_viv` probe below would not recognize it as an
                    // existing container and clobber it with a fresh Array —
                    // silently destroying the buffer (`@a[0][1] = v` turned
                    // `@a[0]` from `Buf[uint64]` into a plain `Array`). Write
                    // through its element storage directly instead, mirroring
                    // the single-level `$buf[i] = v` arm above.
                    if write_buf_element_if_buf_instance(&arr[inner_i], &outer_key, val.clone())? {
                        return Ok(true);
                    }
                    // An `is Hash` / `is Array` subclass instance in the slot
                    // (`@a[0]<k> = v` with `@a[0]` a `PDF::COS::Dict`) takes
                    // the store into its backing storage; `needs_viv` below
                    // would replace it with a fresh container.
                    if crate::vm::vm_storage_backed_instance::store_into_storage_backed_instance(
                        &arr[inner_i],
                        &outer_key,
                        outer_positional,
                        val.clone(),
                        false,
                    )? {
                        return Ok(true);
                    }
                    // A QuantHash element takes the store as its own element
                    // store, as in the hash-outer arm (#23278).
                    if !outer_positional
                        && let Some(done) =
                            crate::vm::vm_nested_quanthash_store::store_into_nested_quanthash(
                                &arr[inner_i],
                                &outer_idx,
                                &val,
                            )
                    {
                        quanthash_answer = Some(done?);
                        return Ok(true);
                    }
                    if !outer_positional && arr[inner_i].is_immutable_map() {
                        crate::vm::vm_map_entry_store::store_into_untyped_map_entry(
                            &arr[inner_i],
                            &outer_idx,
                            &val,
                        )?;
                        return Ok(true);
                    }
                    // A slot that already holds a DEFINED non-container value
                    // is not autovivifiable: rakudo refuses the store instead
                    // of clobbering the value.
                    if let Some(err) = subscript_descent_refusal_at(
                        &arr[inner_i],
                        outer_positional,
                        Some(&outer_key),
                    ) {
                        return Err(err);
                    }
                    // `@a[0]<c> = v` where `@a[0]` is the Pair `c => [...]`:
                    // the subscript addresses the Pair's value, which takes the
                    // store. Checked before `needs_viv` below, which does not
                    // recognize a Pair as an existing container and would
                    // clobber it with a fresh one.
                    if let Some(aggregate) =
                        Self::pair_subscript_aggregate(&arr[inner_i], Some(&outer_key))
                    {
                        store_into_pair_aggregate(&aggregate, val.clone());
                        return Ok(true);
                    }
                    // Autovivify the slot if it's not already a container. A
                    // `:=`-bound element is a shared `ContainerRef` cell holding a
                    // container — descend through it (below) instead of clobbering it.
                    let needs_viv = !matches!(
                        arr[inner_i].view(),
                        ValueView::Array(..) | ValueView::Hash(..) | ValueView::ContainerRef(_)
                    );
                    if needs_viv {
                        // ADR-0040 slice 1: the freshly-autovivified intermediate
                        // container itself becomes a real stored element of
                        // `arr`, so it itemizes just like any other Array/Hash
                        // element store (`@a[5][0] = 1` autovivifies `@a[5]`,
                        // and `@a[5].raku` is `$[1]` in raku, not `[1]`).
                        // A brand-new autovivified row: every slot is an
                        // unassigned gap until a write below marks its index,
                        // so `@a[0][1] = 5` leaves `@a[0][0]:exists` False.
                        // A fresh container is never `Nil`: no decay applies.
                        arr.store_element(
                            inner_i,
                            (if outer_positional {
                                Value::real_array_unassigned(Vec::new())
                            } else {
                                Value::hash(ValueMap::default())
                            })
                            .itemize_for_element_store(),
                        );
                    }
                    // A bound element holds a shared cell: write through it so the
                    // mutation reaches the aliased container (`@h[i] := @inner;
                    // @h[i][j] = v` updates `@inner[j]`).
                    if matches!(
                        arr[inner_i].view(),
                        ValueView::ContainerRef(_) | ValueView::Slip(_)
                    ) {
                        // The clone shares the cell, which is all the store
                        // writes through.
                        assign_into_nested_container_keyed(
                            &mut arr[inner_i].clone(),
                            &outer_key,
                            Some(&outer_idx),
                            val.clone(),
                        )?;
                    } else if let Some(r) = {
                        // #7556 C2's bare-valued-List row: a `List`/`ItemList`
                        // (`@a[0]` reached via `@a = (1,2), 3`) is not a
                        // container of its own, so a store into one of its
                        // BARE elements is refused naming the List itself
                        // (rakudo: "Cannot modify an immutable List ((1 2))",
                        // unconditionally on the List's own gist -- not the
                        // element, and not affected by an out-of-range index).
                        // An element a producer already promoted to a shared
                        // cell (`take-rw @spot[1]` landing in a one-element
                        // List) is untouched by this and keeps writing
                        // through, which is why the refusal cannot be decided
                        // on the outer ArrayKind alone at the DESCENT point
                        // (`subscript_descent_refusal_at` above deliberately
                        // treats every ArrayKind as descendable) -- only here,
                        // once the specific reached element's own shape is
                        // known.
                        // Descend through a clone of the element: it shares
                        // the inner node, which `gc_data_mut` writes in place.
                        arr[inner_i].clone().with_array_mut(
                            |inner_arr, kind| -> Result<(), RuntimeError> {
                                refuse_key_before_start(&outer_key)?;
                                if let Ok(j) = outer_key.parse::<usize>() {
                                    if matches!(
                                        *kind,
                                        crate::value::ArrayKind::List
                                            | crate::value::ArrayKind::ItemList
                                    ) && !inner_arr.items().get(j).is_some_and(|v| {
                                        matches!(v.view(), ValueView::ContainerRef(_))
                                    }) {
                                        return Err(immutable_list_refusal(inner_arr, *kind, j));
                                    }
                                    // Container identity (§3): write through a
                                    // shared inner node (a `ContainerRef` cell
                                    // alias, a by-value holder).
                                    let inner = crate::value::gc_data_mut(inner_arr);
                                    Self::autoviv_resize_tracking(
                                        inner,
                                        j,
                                        Self::missing_slot_fill(inner, &row_fill),
                                    )?;
                                    inner
                                        .assign_elem(j, val.clone(), *kind, row_nominal_fallback)
                                        .map_err(|native| {
                                            native.into_error(
                                                crate::value::NativeNilStoreOp::Element(j as i64),
                                            )
                                        })?;
                                }
                                Ok(())
                            },
                        )
                    } {
                        r?;
                    } else {
                        let _ = arr[inner_i].clone().with_hash_mut(|inner_hash| {
                            insert_hash_element_keyed(
                                inner_hash,
                                &outer_key,
                                Some(&outer_idx),
                                val.clone(),
                            );
                        });
                    }
                    Ok(true)
                })
            })
            && handled?
        {
            if let Some(updated) = self.place_get_sym(place, &var_name, var_sym) {
                self.update_local_if_exists(code, &var_name, &updated);
            }
            self.stack.push(quanthash_answer.unwrap_or(val));
            return Ok(());
        }

        // Hash-based nested assignment (Hash-in-Hash or Hash-containing-Array)
        // Drop the locals copy first so the Arc refcount is 1.
        // This avoids unnecessary cloning in Arc::make_mut which would
        // change the pointer and break .WHICH identity stability.
        self.place_release_slot_copy(place, code, &var_name, |_| true);
        if !is_bind_value
            && let Some(mut slot) = {
                let _structure = self.chained_path_guard(
                    place,
                    &var_name,
                    std::slice::from_ref(&inner_key),
                    std::slice::from_ref(&inner_positional),
                );
                self.place_env_get_sym(place, var_sym).and_then(|root| {
                    crate::vm::vm_var_assign_bind_path::subscript_peek_step(
                        root,
                        &inner_key,
                        inner_positional,
                    )
                })
            }
        {
            self.prepare_bound_cell_for_chained_store(&mut slot, outer_positional)?;
        }
        // Same ADR-0068 §4 step 3 exclusion as the array-outer arm above.
        let mut nested_cell_addr: Option<usize> = None;
        // What a QuantHash element stored, when it took the store.
        let mut quanthash_answer: Option<Value> = None;
        self.place_root_mut_tracked(place, &var_name, &mut nested_cell_addr)
            .as_deref_mut()
            .and_then(|container| {
                // An `is Hash` subclass root is mutated through its backing
                // storage, shared with the instance (#12907).
                let mut storage = crate::vm::vm_storage_backed_instance::storage_backed_step_target(
                    container,
                    inner_positional,
                );
                let container = storage.as_mut().unwrap_or(container);
                // The row's stripe as well: `try_fast_nested_element_assign`
                // writes a row under that one alone.
                let _struct_guard = crate::value::container_lock::ContainerRowGuard::acquire(
                    || {
                        crate::value::container_lock::ContainerStructGuard::acquire_for(
                            nested_cell_addr,
                            container,
                        )
                    },
                    |level| {
                        (level == 0).then(|| {
                            crate::vm::vm_var_deferred_token::row_guard_keys(
                                container,
                                &inner_key,
                                inner_positional,
                            )
                        })?
                    },
                );
                container.with_hash_mut(|outer_hash| -> Result<(), RuntimeError> {
                    // Container identity (§3): write in place via the raw
                    // pointer both when exclusively owned (`Arc::make_mut`
                    // would relocate a Weak-guarded metadata-bearing hash and
                    // break `.WHICH` pointer identity — see
                    // docs/hashdata-migration-plan.md "Latent UB found &
                    // fixed") and when shared (COW would detach the container
                    // from its by-value holders). The cast MUST target
                    // `HashData` (not its inner map).
                    // SAFETY: audited aliased in-place container write; no
                    // other borrow into this node is live across the write.
                    let oh: &mut crate::value::HashData =
                        unsafe { crate::value::gc_contents_mut(outer_hash) };
                    // Vivify the missing entry as Array if the OUTER (second) subscript
                    // is positional (e.g. `%h<key>[42] = ...`), otherwise as Hash.
                    // ADR-0040 slice 1: itemized at the store, same as the
                    // array-outer-container arm above.
                    if let Some(obj) = &inner_object_key {
                        oh.original_keys
                            .get_or_insert_with(ValueMap::default)
                            .insert(inner_key.clone(), obj.clone());
                    }
                    let inner_val = oh.entry(inner_key).or_insert_with(|| {
                        // See the array-outer arm: a brand-new autovivified
                        // row tracks its gaps from birth.
                        (if outer_positional {
                            Value::real_array_unassigned(Vec::new())
                        } else {
                            Value::hash(ValueMap::default())
                        })
                        .itemize_for_element_store()
                    });
                    // An EXISTING entry holding a defined non-container value
                    // is refused, not descended into: `%h<a>[0] = 9` over
                    // `a => 1` dies in rakudo, and mutsu used to drop the
                    // write silently (`assign_into_nested_container` no-ops on
                    // a non-container target).
                    // An `is Hash` / `is Array` subclass instance takes the
                    // store into its backing storage, as in the array-outer arm.
                    if crate::vm::vm_storage_backed_instance::store_into_storage_backed_instance(
                        &inner_val.deref_container(),
                        &outer_key,
                        outer_positional,
                        val.clone(),
                        false,
                    )? {
                        return Ok(());
                    }
                    // A QuantHash entry takes the store as its own element
                    // store (#21240).
                    if !outer_positional
                        && let Some(done) =
                            crate::vm::vm_nested_quanthash_store::store_into_nested_quanthash(
                                inner_val, &outer_idx, &val,
                            )
                    {
                        quanthash_answer = Some(done?);
                        return Ok(());
                    }
                    if let Some(err) =
                        subscript_descent_refusal_at(inner_val, outer_positional, Some(&outer_key))
                    {
                        return Err(err);
                    }
                    assign_into_nested_container_keyed(
                        inner_val,
                        &outer_key,
                        Some(&outer_idx),
                        val.clone(),
                    )?;
                    Ok(())
                })
            })
            .transpose()?;
        if let Some(updated) = self.place_get_sym(place, &var_name, var_sym) {
            self.update_local_if_exists(code, &var_name, &updated);
        }
        self.stack.push(quanthash_answer.unwrap_or(val));
        Ok(())
    }

    /// Assign `val` into `target[outer_key]`, descending through any chain of
    /// `:=`-bound container cells (`ContainerRef`). Used by the 2-level nested
    /// assign so that a write to a container-valued bound element
    /// (`%h<key><inner> = ...` where `%h<key>` is a cell) mutates the shared,
    /// held container in place instead of being silently dropped.
    /// A freshly autovivified intermediate container, ready to be stored INTO
    /// an element slot of its parent.
    ///
    /// ADR-0040: an element of a real `Array`/`Hash` is a `Scalar` container,
    /// and that holds for a container mutsu vivified on the way down a chained
    /// subscript just as much as for one the program assigned — raku renders
    /// `my %h; %h<a><b>[2] = "z"; %h<a><b>.raku` as `$[Any, Any, "z"]`, and
    /// counts it as ONE item in list context. Itemizing an `Array` only flips
    /// its `ArrayKind` tag (a `Hash`, a bool on the repr), so the shared
    /// backing `Gc` — and therefore the `&mut` the caller takes into the slot
    /// to keep descending — is untouched.
    /// Whether a chained subscript store may autovivify *through* the value a
    /// slot already holds, and the error rakudo raises when it may not.
    ///
    /// Autovivification only applies to an *undefined* slot. Rakudo refuses a
    /// store that would descend through a slot already holding a defined value
    /// with no writable container behind it:
    ///
    /// ```text
    /// my @a = 1,2,3; @a[1][0] = 9   X::Assignment::RO  "Cannot modify an immutable Int (2)"
    /// my @a = 1,2,3; @a[1]<k> = 9   X::AdHoc           "Type Int does not support associative indexing."
    /// my @a = (1,2),3; @a[0][0] = 9 X::Assignment::RO  "Cannot modify an immutable List ((1 2))"
    /// ```
    ///
    /// mutsu treated "not an `Array`/`Hash`/`ContainerRef`" as "vivify me", so
    /// a defined `Int` fell into the vivify bucket and was silently clobbered
    /// (or, through a hash root, the write was dropped on the floor). The root
    /// probe in `exec_index_assign_expr_nested_op` already draws this line
    /// correctly — `root_needs_viv` deliberately excludes a *defined* value —
    /// and this is the same distinction one level down.
    ///
    /// `None` means the slot is a legitimate descent target (a mutable
    /// container, a `:=`-bound cell, an object that owns its own element
    /// storage) or is genuinely undefined and so autovivifies.
    ///
    /// Two shapes are deliberately left alone, because rakudo's refusal for
    /// them is decided by the ELEMENT the next subscript reaches and not by
    /// the slot, which is more than a predicate over the slot can see:
    ///
    /// * a reifiable sequence (`Seq`, `LazyList`, `Slip`) — rakudo reifies it
    ///   and refuses the element ("Cannot modify an immutable Int (3)");
    /// * a `List`-kind array. `my @a = (1,2),3; @a[0][0] = 9` does die in
    ///   rakudo, but purely because that `List` holds bare values: a `List`
    ///   whose elements ARE containers is written through, which is what
    ///   `take-rw` builds (`@n[0] = eager gather { take-rw @spot[1] };
    ///   @n[0][0] = 999` updates `@spot[1]`, pinned by
    ///   `t/take-rw-shared-cell.t`). Refusing on the array's KIND regresses
    ///   that; the refusal belongs at the inner element store, which is
    ///   separate work.
    ///
    /// The `Pair` rule, shared by the chained-store walk above and by the
    /// COMPUTED-target store (`f(){key} = v`, `OpCode::IndexAssignGeneric`).
    ///
    /// A `Pair` DOES `Associative`, so an ASSOCIATIVE subscript descends into it
    /// and rakudo refuses at the VALUE it reaches — `my %h = :x(:y(1));
    /// %h<x><y> = 2` is "Cannot modify an immutable Int (1)" — while a key the
    /// one-entry `Pair` does not hold reads back undefined, giving rakudo's
    /// "Cannot modify an immutable Nil value". Refusing on the Pair's TYPE
    /// instead produced `X::AdHoc` "Type Pair does not support associative
    /// indexing", which is what rakudo raises for a genuinely non-Associative
    /// target (an `Int`, a `Seq`) and which Crane's
    /// `CATCH { when X::Assignment::RO }` cannot map to `X::Crane::OpSet::RO`.
    ///
    /// A POSITIONAL subscript is a different question — a `Pair` is not
    /// Positional — and rakudo names the Pair itself there
    /// (`my @a = (a => 1), 3; @a[0][0] = 9` is "Cannot modify an immutable
    /// Pair (a => 1)"), so this answers `None` and leaves that to the caller.
    ///
    /// The value the subscript reaches is not ALWAYS immutable, so this answers
    /// `None` for the one shape that is not — see
    /// [`Interpreter::pair_subscript_aggregate`], whose `Some` is exactly this
    /// function's `None`.
    pub(crate) fn pair_subscript_store_refusal(
        slot: &Value,
        outer_positional: bool,
        next_key: Option<&str>,
    ) -> Option<RuntimeError> {
        if outer_positional {
            return None;
        }
        let (pair_key, pair_value) = match slot.view() {
            ValueView::Pair(key, value) => (key.to_string(), value.clone()),
            ValueView::ValuePair(key, value) => (key.to_string_value(), value.clone()),
            _ => return None,
        };
        // The addressed value is a real container: the write is its own
        // business, not the Pair's, and rakudo takes it.
        if Self::pair_subscript_aggregate(slot, next_key).is_some() {
            return None;
        }
        let addressed = match next_key {
            Some(k) if k == pair_key => pair_value,
            Some(_) => Value::NIL,
            // No key threaded through: name the Pair, which is at least the
            // right class and the right ballpark value.
            None => slot.clone(),
        };
        Some(if addressed.is_nil() {
            RuntimeError::assignment_ro_value(addressed)
        } else {
            RuntimeError::assignment_ro_typename(
                crate::runtime::utils::value_type_name(&addressed),
                &crate::runtime::utils::gist_value(&addressed),
            )
        })
    }

    /// The writable half of [`Interpreter::pair_subscript_store_refusal`].
    ///
    /// `Pair.AT-KEY` hands back `.value` ITSELF — a `Pair` gives its value no
    /// `Scalar` of its own — so the subscript is not a location and the write
    /// through it is the reached value's own business. An `Array`/`Hash` IS a
    /// container and takes it, exactly as `@a = LIST` / `%h = LIST` does:
    ///
    /// ```text
    /// my $p = (c => [1, 2]);  $p<c> = [3, 4];   # rakudo: :c([3, 4])
    /// my $p = (c => [1, 2]);  $p<c> = 5;        # rakudo: :c([5])   (Array.STORE)
    /// my $p = (c => [1, 2]);  $p<c>[0] = 9;     # rakudo: :c([9, 2])
    /// my $p = (c => 1);       $p<c> = 9;        # Cannot modify an immutable Int (1)
    /// ```
    ///
    /// Every other value — including an immutable `List`, a `Map` and a `Seq` —
    /// is refused by the function above. Returns the addressed aggregate, which
    /// shares the `Pair`'s node, so mutating it writes through the `Pair` and
    /// through every other alias of that container.
    pub(crate) fn pair_subscript_aggregate(slot: &Value, next_key: Option<&str>) -> Option<Value> {
        let next_key = next_key?;
        let (pair_key, pair_value) = match slot.view() {
            ValueView::Pair(key, value) => (key.to_string(), value.clone()),
            ValueView::ValuePair(key, value) => (key.to_string_value(), value.clone()),
            _ => return None,
        };
        if next_key != pair_key {
            return None;
        }
        let addressed = pair_value.deref_container();
        match addressed.view() {
            ValueView::Array(_, kind) if kind.is_real_array() || kind.is_shaped() => {
                Some(addressed)
            }
            ValueView::Hash(_) => Some(addressed),
            _ => None,
        }
    }

    /// `$x[i] = val` where `$x` holds a defined value that is not Positional:
    /// index 0 is the variable's own container, which takes `val` through the
    /// ordinary scalar assignment (type check and container identity kept);
    /// any other index is out of range `0..0` (#18952, #18960).
    // Cost: O(1) besides the assignment, O(n) into a bound hash, n = its new pairs.
    pub(super) fn store_index_zero_into_var(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
        index: i64,
        val: Value,
    ) -> Result<(), RuntimeError> {
        if index != 0 {
            return Err(RuntimeError::out_of_range(
                "Index",
                Value::int(index),
                "0..0",
            ));
        }
        let name_sym = code.const_sym(name_idx);
        // A name bound to a hash (`\h`, `$h is raw`, `my $h := %h`) has no
        // container of its own: the hash takes the assignment.
        let bound = match target_slot {
            Some(slot) => self.locals.get(slot as usize),
            None => self.env().get_sym(name_sym),
        };
        if let Some(hash) = bound
            .map(Value::deref_container)
            .filter(Self::is_sigilless_assignable_aggregate)
        {
            let val = val.into_deref();
            let stored = self.store_into_aggregate_lvalue(&hash, val.clone())?;
            self.stack.push(stored.unwrap_or(val));
            return Ok(());
        }
        let bound_to_value = self
            .lexicals
            .readonly_kind_sym(name_sym)
            .is_some_and(|kind| {
                matches!(
                    kind,
                    crate::ast::ReadonlyKind::Immutable | crate::ast::ReadonlyKind::ImmutableDeep
                )
            });
        if (bound_to_value || crate::term_names::term_spelling(name_sym.as_str()).is_some())
            && (target_slot.is_some_and(|slot| code.lean_readonly_term_slot(slot as usize))
                || self.name_is_readonly_binding_for(name_sym.as_str(), Some(name_sym)))
        {
            let held = target_slot
                .and_then(|slot| self.locals.get(slot as usize).cloned())
                .or_else(|| self.env().get_sym(name_sym).cloned())
                .unwrap_or(Value::NIL);
            return Err(self.assignment_ro_error_for(held.into_deref()));
        }
        self.stack.push(val.into_deref());
        match target_slot {
            Some(slot) => {
                self.exec_assign_expr_local_op_inner(code, slot)?;
                // The frame's environment may still hold the object an earlier
                // `$x<k> = v` wrote to, and what follows an element store takes
                // the variable's object from there.
                if self.env().get_sym_in_frame(name_sym).is_some_and(|held| {
                    matches!(
                        held.view(),
                        ValueView::Instance { .. } | ValueView::Mixin(..)
                    )
                }) && let Some(stored) = self.locals.get(slot as usize).cloned()
                {
                    self.env_mut().insert_sym(name_sym, stored);
                }
                Ok(())
            }
            None => self.exec_assign_expr_op(code, name_idx, false),
        }
    }

    /// What fills the slots a store past the end of `arr` skips: the array's
    /// default, element type object or native zero, else `declared`, what the
    /// type of the store's own variable implies (`Any` for a nested row, which
    /// that type does not describe).
    // Cost: O(|ty|), ty = the element type's name.
    fn missing_slot_fill(arr: &crate::value::ArrayData, declared: &Value) -> Value {
        match arr.value_type.as_deref() {
            Some(ty) if crate::runtime::native_types::is_native_array_element_type(ty) => {
                arr.hole_value()
            }
            None if arr.stored_default().is_none() => declared.clone(),
            _ => arr.array_hole_value(),
        }
    }

    /// The declared element type of an `Array`/`Hash`, `None` when it accepts
    /// anything.
    // Cost: O(1) plus a copy of the type's name.
    fn container_element_type(container: &Value) -> Option<String> {
        container
            .with_deref(|v| match v.view() {
                ValueView::Array(arr, _) => arr.value_type.clone(),
                ValueView::Hash(map) => map.value_type.clone(),
                _ => None,
            })
            .filter(|ty| !matches!(ty.as_str(), "Any" | "Mu"))
    }

    /// The refusal of a deeper chained store that would make a plain container
    /// in a missing element whose declared type takes none
    /// (`my Int %h; %h<a><b><c> = 1`).
    // Cost: O(1) for an untyped container; else one type check.
    fn untyped_descent_refusal(
        &mut self,
        place: StorePlace,
        container: &Value,
        var_name: &str,
        key: &str,
        positional: bool,
        next_positional: bool,
    ) -> Option<RuntimeError> {
        let ty = Self::container_element_type(container)?;
        let existing = {
            let _structure = self.chained_root_guard(place, var_name);
            crate::vm::vm_var_assign_bind_path::subscript_peek_step(container, key, positional)
        };
        if existing.is_some_and(|v| !crate::value::is_container_hole(&v))
            || Self::fresh_typed_element(&ty, next_positional).is_some()
        {
            return None;
        }
        let probe = if next_positional {
            Value::real_array(Vec::new())
        } else {
            Value::hash(ValueMap::default())
        };
        if loan_env!(self, declared_type_matches(&ty, &probe)) {
            return None;
        }
        let slot = if positional {
            format!("{var_name}[{key}]")
        } else {
            format!("{var_name}{{'{key}'}}")
        };
        Some(self.type_check_element_failure(&slot, &ty, &probe))
    }

    /// The value a chained store puts in an element of `container`, checked
    /// against the container's element type (`@a[0][1] = 'x'` where `@a[0]` is
    /// an `Array[Int]`).
    // Cost: O(1) for an untyped container; else one type check.
    fn typed_leaf_value(&mut self, container: &Value, val: Value) -> Result<Value, RuntimeError> {
        let Some(ty) = Self::container_element_type(container) else {
            return Ok(val);
        };
        if val.is_nil() {
            return Ok(val);
        }
        let val = self.coerced_element(&ty, val)?;
        if self.declared_type_accepts(&ty, &val)? {
            Ok(val)
        } else {
            Err(self.element_refusal(Some(container), None, &ty, &val, false, None))
        }
    }

    /// The container a chained store vivifies in a missing element whose type
    /// is `ty`: an `Array[Int]` element is made as one. `None` when `ty` is no
    /// parameterized `Array`/`Hash` of the kind the next subscript needs, and
    /// no mutable quant hash (`my BagHash %b; %b<a><x>++`).
    // Cost: O(|ty|).
    pub(crate) fn fresh_typed_element(ty: &str, positional: bool) -> Option<Value> {
        if !positional && matches!(ty, "SetHash" | "BagHash" | "MixHash") {
            return Some(crate::vm::vm_quanthash_autoviv::empty_mutable_quanthash(ty));
        }
        let wanted = if positional { "Array[" } else { "Hash[" };
        if !ty.starts_with(wanted) || ty.contains(',') {
            return None;
        }
        let fresh = Self::fresh_autoviv_container(positional);
        Self::tag_element_value_type_in_place(fresh.descalarize(), ty);
        Some(fresh)
    }

    /// [`Self::fresh_typed_element`], or a plain container for an element
    /// without such a type.
    // Cost: O(|ty|).
    pub(super) fn fresh_element_container(ty: Option<&str>, positional: bool) -> Value {
        ty.and_then(|ty| Self::fresh_typed_element(ty, positional))
            .unwrap_or_else(|| Self::fresh_autoviv_container(positional))
    }

    /// The Hash a slice store puts into the undefined variable `name`: what a
    /// `$` variable holds is one item (`$r<a b> = 1, 2; $r.raku` is `${...}`).
    // Cost: O(1).
    fn fresh_hash_for(name: &str) -> Value {
        let fresh = Value::hash(ValueMap::default());
        if name.starts_with('%') {
            fresh
        } else {
            fresh.itemize_for_element_store()
        }
    }

    pub(crate) fn fresh_autoviv_container(positional: bool) -> Value {
        // A brand-new autovivified row tracks its gaps from birth
        // (`real_array_unassigned`, an empty `initialized` set), so a slot the
        // walk never writes reads back as `:exists == False`. A plain
        // `real_array` would mean "bulk-constructed, no gaps" and report every
        // untouched slot as existing.
        let fresh = if positional {
            Value::real_array_unassigned(Vec::new())
        } else {
            Value::hash(ValueMap::default())
        };
        fresh.itemize_for_element_store()
    }

    pub(crate) fn autoviv_resize_tracking(
        arr: &mut crate::value::ArrayData,
        idx: usize,
        fill: Value,
    ) -> Result<(), RuntimeError> {
        let old_len = arr.len();
        let fill = arr.gap_fill(fill);
        Self::autoviv_grow(arr, idx + 1, fill)?;
        if arr.len() > old_len && arr.initialized.is_none() {
            arr.initialized = Some((0..old_len).collect());
        }
        if let Some(tracked) = arr.initialized.as_mut() {
            tracked.insert(idx);
        }
        Ok(())
    }

    /// Read a root variable for index-assignment, descending through any
    /// `:=`-bound container cell so a `ContainerRef` root resolves to its held
    /// Hash/Array. Without this, a write to `$x[i]`/`$x<k>` where `$x` is itself
    /// a bound cell would fall through every handler's Hash/Array
    /// match and be silently dropped (Phase 3).
    ///
    /// ADR-0039 slice 1: `var_name` may name a compunit's own file-scope
    /// `@`/`%` (or a mainline named sub's captured free variable), which
    /// lives in `unit_lexicals` rather than `env` — `env[var_name]` can hold
    /// a completely unrelated same-named binding then (the loading scope's
    /// own `my @items`, restored there once the module's mainline finished
    /// running). This is the write-side chokepoint every element-assign /
    /// `push`/`pop`/... / hash key-set/`:delete` call site goes through, so
    /// the unit-lexical store is consulted FIRST here, mirroring
    /// `get_env_with_main_alias`'s read-side precedence.
    ///
    /// The returned place is the variable's own slot, or an edit of the value
    /// of the `:=`-bound cell the variable holds (see
    /// [`crate::vm::vm_var_assign_index_named::place_mut_from_root`] and `value::cell_edit`).
    pub(crate) fn env_root_descended_mut(
        &mut self,
        var_name: &str,
    ) -> Option<crate::value::PlaceMut<'_>> {
        self.env_root_descended_mut_tracked(var_name, &mut None)
    }

    /// [`env_root_descended_mut`](Self::env_root_descended_mut), additionally
    /// reporting the outermost `ContainerRef` cell the descent stepped through.
    /// See [`descend_container_cells`]
    /// for why a caller that is about to mutate the container wants it.
    pub(crate) fn env_root_descended_mut_tracked(
        &mut self,
        var_name: &str,
        cell_addr: &mut Option<usize>,
    ) -> Option<crate::value::PlaceMut<'_>> {
        // A qualified variable of a package not merged here is mutated in its
        // own store, never in the module's container (#13942).
        if let Some(key) = self.unmerged_our_var_key(var_name) {
            let root = self.env_mut().get_mut_sym(key)? as *mut Value;
            // SAFETY: `root` points into an env entry, which nothing else
            // borrows while the returned reference is held (see
            // `place_mut_from_root`).
            // SAFETY: as above, `root` is valid and unaliased while the place lives.
            return Some(unsafe { place_mut_from_root(root, cell_addr) });
        }
        if let Some(root) = self.unit_lexical_slot_mut(var_name, None) {
            let root = root as *mut Value;
            // SAFETY: `root` points into a store nothing else borrows while the
            // place lives.
            return Some(unsafe { place_mut_from_root(root, cell_addr) });
        }
        // An `our @a`/`our %h` of the running routine's own package lives under
        // the package-qualified mirror, not under the bare env key (which
        // belongs to the loading scope). Mirrors the read-side precedence in
        // `get_env_with_main_alias`, so every element-assign / `push` / `pop` /
        // key-set / `:delete` that funnels through here mutates the package's
        // own container. See `vm_our_package_vars`.
        if let Some(root) = self.our_package_container_mut(var_name) {
            let root = root as *mut Value;
            // SAFETY: `root` points into a store nothing else borrows while the
            // place lives.
            return Some(unsafe { place_mut_from_root(root, cell_addr) });
        }
        // The sigil-less twin of the redirect above: an `our $a = [...]` is a
        // scalar-held container whose mutating methods reach here under the
        // bare name `a`, which `our_package_container_mut` skips (it gates on
        // an `@`/`%` sigil). Same position and same reason as the read side's
        // `our_package_scalar_for` (`get_env_with_main_alias`), so the write
        // chokepoint now mirrors the read chokepoint exactly.
        if let Some(root) = self.our_package_scalar_mut(var_name) {
            let root = root as *mut Value;
            // SAFETY: `root` points into a store nothing else borrows while the
            // place lives.
            return Some(unsafe { place_mut_from_root(root, cell_addr) });
        }
        // `@E::a` through `constant E = A::B` mutates `@A::B::a` (#11315).
        if !self.env().contains_key(var_name)
            && let Some(real) = self.package_alias_var_name(var_name)
            && let Some(root) = self.package_alias_root_mut(&real)
        {
            let root = root as *mut Value;
            // SAFETY: as for the redirects above — `root` points into a value
            // owned by env or `our_vars`, which nothing else borrows while the
            // returned reference is held (see `place_mut_from_root`).
            // SAFETY: as above, `root` is valid and unaliased while the place lives.
            return Some(unsafe { place_mut_from_root(root, cell_addr) });
        }
        // A package-block `my @a`/`my %h` read by one of the block's routines
        // resolves to the package store when the frame's env does not hold the
        // name (`GetArrayVar`/`GetHashVar` consult it last), so its in-place
        // mutations land there too (#10343).
        // The store is shared by every thread (ADR-17216 slice 4a), so the
        // mutation goes through the lexical's cell, which this frame holds
        // under a pin key for as long as the returned reference lives.
        // So do those of a scalar that holds an Array or a Hash, for which the
        // env may show a caller's variable of the name.
        if let Some(cell) = self.hidden_package_scalar_cell(var_name).or_else(|| {
            (!self.env().contains_key(var_name))
                .then(|| self.package_scope_lexical_cell(var_name))
                .flatten()
        }) {
            let pin = crate::meta_ns::MetaNs::PackageLexicalPin.key_for_str(var_name);
            self.env_mut().insert_sym(pin, cell);
            let root = self.env_mut().get_mut_sym(pin)? as *mut Value;
            // SAFETY: `root` points into this frame's env entry, which holds
            // the cell and which nothing else borrows while the returned
            // reference is held (see `place_mut_from_root`).
            // SAFETY: as above, `root` is valid and unaliased while the place lives.
            return Some(unsafe { place_mut_from_root(root, cell_addr) });
        }
        let root = self.env_mut().get_mut(var_name)? as *mut Value;
        // SAFETY: `root` points into an env entry nothing else borrows while
        // the place lives.
        Some(unsafe { place_mut_from_root(root, cell_addr) })
    }

    /// The stored root of the package variable an alias resolved to: its live
    /// env binding, else its `our_vars` home.
    // Cost: O(d), d = env tiers probed, plus one hash probe.
    fn package_alias_root_mut(&mut self, real: &str) -> Option<&mut Value> {
        if self.env().contains_key(real) {
            return self.env_mut().get_mut(real);
        }
        self.get_our_var_mut(real)
    }

    /// Whether the env binds `sym` to a cell that holds another Array or Hash
    /// than the variable `target`: a closure keeps the name that the variable
    /// was bound to when it was captured (`my @b := @a`), and a later
    /// `@b := @c` reseats the cell only.
    // Cost: O(d), d = env tiers probed, plus the cells chained.
    fn bound_elsewhere_since(&self, sym: Symbol, target: &str) -> bool {
        let Some(held) = self
            .env()
            .get_sym(sym)
            .filter(|held| held.is_container_ref())
        else {
            return false;
        };
        let Some(source) = self.env().get(target) else {
            return false;
        };
        let (held, source) = (held.deref_container(), source.deref_container());
        match (held.view(), source.view()) {
            (ValueView::Array(held, _), ValueView::Array(source, _)) => {
                !crate::gc::Gc::ptr_eq(&held, &source)
            }
            (ValueView::Hash(held), ValueView::Hash(source)) => {
                !crate::gc::Gc::ptr_eq(&held, &source)
            }
            _ => false,
        }
    }

    /// Deep nested index assignment (3+ levels): `@a[i][j][k]... = val`
    /// Stack order: [value, idx_outermost, ..., idx_innermost] (innermost on top).
    /// positional_flags_idx is a constant index holding an array of booleans
    /// (innermost to outermost) indicating whether each subscript is positional.
    /// A subscript chain rooted at an accessor-style method call runs against a
    /// compiler temp holding the accessor's return value
    /// (`bind_method_rooted_chain_root`). When that value is not a container
    /// the chain walk has nothing to store into and would silently drop the
    /// write -- the exact class of failure the routing exists to remove -- so
    /// fail loudly instead.
    ///
    /// Keyed on the temp's name prefix, so ordinary variable-rooted chains
    /// (whose "root is not a container" behaviour is a separate, older gap)
    /// are untouched.
    fn lvalue_root_temp_not_a_container(&mut self, var_name: &str) -> Option<RuntimeError> {
        if !var_name.starts_with(crate::runtime::utils::LVALUE_ROOT_TEMP_PREFIX) {
            return None;
        }
        let held = self.env().get(var_name)?;
        let mut root = held.deref_container();
        // A container with nothing in it gets an Array or a Hash from the walk.
        if held.is_container_ref() && !crate::runtime::types::value_is_defined(&root) {
            return None;
        }
        // An `is rw` accessor hands its container back as a `Proxy` (Red's
        // `has Json $.data is rw is column`): the chain stores through what
        // that FETCHes to, so judge the fetched value.
        if root.is_proxy_value()
            && let Ok(fetched) = self.auto_fetch_proxy(&root)
        {
            root = fetched.deref_container();
            // The temp is compiler-made and read again by the chain walk: leave
            // it holding the fetched object, which is what the walk descends
            // through.
            self.env_mut().insert(var_name.to_string(), root.clone());
        }
        // The chain steps through an element of a Seq (`store_below_seq`).
        if matches!(
            root.view(),
            ValueView::Array(..) | ValueView::Hash(..) | ValueView::Seq(_) | ValueView::LazyList(_)
        ) {
            return None;
        }
        // ADR-0067 slice 5: an object that serves subscripts through its own
        // `AT-KEY`/`AT-POS` IS a location the walk can step through (slice 4
        // taught both walkers how), so it is not something to refuse. Either
        // accessor qualifies -- the walk picks the one matching each step.
        if self.object_subscript_accessor(&root, true).is_some() {
            return None;
        }
        // Nor is `self` in a class that `is Hash` / `is Array`: the walk
        // steps through its storage.
        if crate::vm::vm_storage_backed_instance::is_storage_backed_instance(&root) {
            return None;
        }
        let got = crate::value::types::what_type_name(&root);
        drop(root);
        Some(RuntimeError::new(format!(
            "Cannot subscript-assign through {}: it returned {}, not an Array or Hash container",
            crate::runtime::utils::format_var_name_for_error(var_name),
            got
        )))
    }

    /// The `X::TypeCheck::Assignment` a nested subscript store must raise when
    /// descending through a *missing* element of a **typed** container would
    /// autovivify an Array/Hash there (`my Int @a; @a[0][1] = 5`,
    /// `my Int %h; %h<a><b> = 5`).
    ///
    /// The constraint is read from the container's own `value_type`, not from
    /// the variable's declaration, so the check is root-agnostic: it fires for
    /// a `my` container, a `:=`-bound alias, and the shared container an
    /// attribute accessor hands back -- which reaches this op through a
    /// compiler temp and so has no declaration to consult at all. Returns
    /// `None` -- the overwhelmingly common case -- when the root is not typed,
    /// when the element already holds a container (nothing is autovivified),
    /// or when the constraint accepts the intermediate.
    fn typed_element_autoviv_error(
        &mut self,
        place: StorePlace,
        var_name: &str,
        inner_key: &str,
        outer_positional: bool,
    ) -> Option<RuntimeError> {
        let structure = self.chained_root_guard(place, var_name);
        // By the read precedence: the env shows a module's routine the
        // caller's variable of the name.
        let sym = Symbol::intern(var_name);
        let root = self.place_get_sym(place, var_name, sym)?.into_deref();
        let (ty, existing, slot_name) = match root.view() {
            ValueView::Array(arr, _) => {
                let inner_i = inner_key.parse::<usize>().ok()?;
                (
                    arr.value_type.clone()?,
                    arr.items().get(inner_i).cloned(),
                    format!("{var_name}[{inner_i}]"),
                )
            }
            ValueView::Hash(map) => (
                map.value_type.clone()?,
                map.get(inner_key).cloned(),
                if map.key_type.is_some() {
                    format!("element of {var_name}")
                } else {
                    format!("{var_name}{{'{inner_key}'}}")
                },
            ),
            _ => return None,
        };
        if ty == "Any" {
            return None;
        }
        // An element that is already a container is descended into, not
        // autovivified, so no intermediate is stored and nothing is checked.
        if let Some(existing) = &existing
            && matches!(
                existing.view(),
                ValueView::Array(..) | ValueView::Hash(..) | ValueView::ContainerRef(_)
            )
        {
            return None;
        }
        // Nor does an element that holds a value: the subscript is of that
        // value (`%h<a>[0]` of an `Int` is the element itself).
        if existing
            .as_ref()
            .is_some_and(|v| !crate::value::is_container_hole(v) && !v.is_package_value())
        {
            return None;
        }
        drop(root);
        drop(structure);
        // `my Hash[Hash[Int]] $s; $s<a><b> = 1` makes the element's own type.
        let made = match self.fresh_level_of_type(&ty, outer_positional, &slot_name) {
            Ok(made) => made,
            Err(refused) => return Some(refused),
        };
        if let Some(made) = made {
            let mut root = self.place_get_sym(place, var_name, sym)?.into_deref();
            let stored = root
                .with_array_mut(|arc, _| {
                    let i = inner_key.parse::<usize>().unwrap_or_default();
                    let arr = crate::value::gc_data_mut(arc);
                    let hole = Value::package(Symbol::intern(&ty));
                    Self::autoviv_resize_tracking(arr, i, hole)?;
                    arr.store_element(i, made.clone());
                    Ok(())
                })
                .or_else(|| {
                    root.with_hash_mut(|arc| {
                        crate::value::gc_data_mut(arc).insert(inner_key.to_string(), made.clone());
                        Ok(())
                    })
                });
            return stored.and_then(Result::err);
        }
        None
    }

    /// The ADR-0068 structure guard over the root of a chained subscript store,
    /// for its read-only probes (`subscript_peek_step` and kin). They walk the
    /// root and its inner level, and another thread's chained store resizes
    /// that inner level in place under the ROOT's stripe (`acquire_for` on the
    /// descended root), so the probe has to hold that stripe too; keyed on the
    /// inner node it would exclude nothing (#11538). A leaf: no probe runs user
    /// code. `None` until a second mutator thread exists.
    // Cost: O(1).
    fn chained_root_guard(
        &self,
        place: StorePlace,
        var_name: &str,
    ) -> Option<crate::value::container_lock::ContainerStructGuard> {
        if !crate::value::container_lock::multi_mutator_threads_live() {
            return None;
        }
        crate::vm::vm_var_deferred_token::chain_read_guard(self.place_env_get(place, var_name)?)
    }

    /// [`Self::chained_root_guard`], and the stripes of the rows that the
    /// subscripts `keys` reach below the root: what a look into the last of
    /// them, or a change of it, must hold. A method on a row
    /// (`%h<k>.shift`) holds the row's stripe alone (#25996).
    // Cost: O(1) until a second mutator thread exists; then O(k^2), k = `keys`.
    fn chained_path_guard(
        &self,
        place: StorePlace,
        var_name: &str,
        keys: &[String],
        positional: &[bool],
    ) -> Option<crate::value::container_lock::ContainerRowGuard> {
        use crate::vm::vm_var_deferred_token::{chain_read_guard, row_guard_keys};
        if !crate::value::container_lock::multi_mutator_threads_live() {
            return None;
        }
        let root = self.place_env_get(place, var_name)?;
        crate::value::container_lock::ContainerRowGuard::acquire(
            || chain_read_guard(root),
            |level| {
                let key = keys.get(level)?;
                let mut container = root.clone().into_deref();
                for (key, positional) in keys.iter().zip(positional).take(level) {
                    container = crate::vm::vm_var_assign_bind_path::subscript_peek_step(
                        &container,
                        key,
                        *positional,
                    )?
                    .into_deref();
                }
                row_guard_keys(&container, key, *positional.get(level)?)
            },
        )
    }

    /// The `Proxy` a chained subscript store would land ON, if any -- for a
    /// chain of any depth, so both chained-store ops share one probe.
    ///
    /// Walks the root variable down `path_keys` (every subscript BUT the last,
    /// paired positionally with `path_positional`) and then probes the leaf
    /// subscript's slot with the single-subscript path's own probe
    /// (`existing_element_container`, which unwraps alias cells so both `:=`
    /// bind spellings -- `@a[0][0] := Proxy.new(...)` and `@a[0][0] := $p` --
    /// find the same mediating container). Returns the `Proxy` only when it
    /// can actually take a store; a storer-less `Proxy` falls through to the
    /// ordinary arms, exactly as the single-subscript twin leaves it to them.
    ///
    /// The two callers pass the slices they already hold, so neither
    /// allocates: the two-level op a one-element path, the 3+-level op
    /// `indices[..depth - 1]`.
    fn chained_element_store_proxy(
        &self,
        place: StorePlace,
        var_name: &str,
        path_keys: &[String],
        path_positional: &[bool],
        leaf_idx: &Value,
        leaf_positional: bool,
    ) -> Option<Value> {
        let _structure = self.chained_path_guard(place, var_name, path_keys, path_positional);
        let mut current = self.place_env_get(place, var_name)?.clone();
        for (key, is_positional) in path_keys.iter().zip(path_positional) {
            current = crate::vm::vm_var_assign_bind_path::subscript_peek_step(
                &current,
                key,
                *is_positional,
            )?;
        }
        let existing = Self::existing_element_container(&current, leaf_idx, leaf_positional)?;
        matches!(existing.view(), ValueView::Proxy { storer, .. } if !storer.is_nil())
            .then_some(existing)
    }

    pub(super) fn exec_index_assign_deep_nested_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        depth: u32,
        positional_flags_idx: u32,
        target_slot: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let result = self.exec_index_assign_deep_nested_op_body(
            code,
            name_idx,
            depth,
            positional_flags_idx,
            target_slot,
        );
        if result.is_err()
            && matches!(
                self.store_place(
                    code,
                    target_slot,
                    false,
                    crate::vm::vm_value_helpers::const_str(code, name_idx)
                ),
                StorePlace::Named
            )
        {
            self.restore_named_nested_store_local(code, name_idx);
        }
        result
    }

    fn exec_index_assign_deep_nested_op_body(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        depth: u32,
        positional_flags_idx: u32,
        target_slot: Option<u32>,
    ) -> Result<(), RuntimeError> {
        // As in the two-level op: a deferred token target has no container at
        // any level, so walk-create the whole chain from the token's path.
        let flags_for_token: Vec<bool> = match code.constants[positional_flags_idx as usize].view()
        {
            ValueView::Array(arr, _) => arr.items().iter().map(|v| v.truthy()).collect(),
            _ => Vec::new(),
        };
        if self.lazy_store_path(
            |vm| vm.store_root(code, name_idx, target_slot),
            &flags_for_token,
        )? {
            self.finish_store_of_nothing(flags_for_token.len() + 1);
            return Ok(());
        }
        if !flags_for_token.is_empty()
            && let Some(result) =
                self.try_deferred_token_index_assign(code, name_idx, target_slot, &flags_for_token)
        {
            return result;
        }
        let var_name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        let var_sym = code.const_sym(name_idx);
        if let Some(err) = self.lvalue_root_temp_not_a_container(&var_name) {
            return Err(err);
        }
        let decl = self.store_decl(code, target_slot, false);
        let place = self.store_place(code, target_slot, false, &var_name);
        self.check_store_place(place, &var_name);
        let native_fill = {
            let declared = self.decl_type_constraint(decl, &var_name);
            let tc = self.declared_element_type(&var_name, declared);
            Self::native_fill_for_constraint(tc.as_deref())
        };
        let row_fill = Self::native_fill_for_constraint(None);
        let depth = depth as usize;

        // Pop indices from stack: innermost first (top of stack)
        let mut indices_val: Vec<Value> = Vec::with_capacity(depth);
        for level in 0..depth {
            let index = self.stack.pop().unwrap_or(Value::NIL);
            let positional = flags_for_token.get(level).copied().unwrap_or(true);
            indices_val.push(self.itemized_as_single_subscript(index, positional)?);
        }
        if let Some(leaf) = indices_val.last() {
            let positional = flags_for_token.get(depth - 1).copied().unwrap_or(true);
            self.refuse_every_key_store(leaf, positional)?;
        }
        if indices_val.iter().any(Self::index_runs_str) {
            let root = self
                .place_env_get_sym(place, var_sym)
                .cloned()
                .unwrap_or(Value::NIL);
            self.chain_as_stored_keys(&root, &mut indices_val, &flags_for_token)?;
        }
        if let [false, next_positional, ..] = flags_for_token[..]
            && let Some(root) = self.place_env_get_sym(place, var_sym).cloned()
        {
            self.check_chained_hash_step(&root, &indices_val[0], &indices_val[1], next_positional)?;
        }
        // indices_val[0] = innermost, indices_val[depth-1] = outermost
        // `@a[0][0][1..2] = 8, 9` is the slice `[1, 2]`, as at two levels.
        if flags_for_token.get(depth - 1) == Some(&true) {
            let outermost = std::mem::replace(&mut indices_val[depth - 1], Value::NIL);
            indices_val[depth - 1] = super::vm_positional_index_key::flat_store_indices(
                outermost,
                self.place_env_get_sym(place, var_sym),
                indices_val[..depth - 1].iter(),
            );
        }

        let raw_val_for_junction = self.stack.pop().unwrap_or(Value::NIL);
        // ADR-0040's store boundary, Proxy half — see the two-level op. The
        // bind marker (bind-marker) is a `Pair`, never a
        // `Proxy`, so the probe inside skips it.
        let raw_val_for_junction = self.fetch_proxy_for_store(raw_val_for_junction)?;

        if let Some(root) = self.place_env_get_sym(place, var_sym).cloned() {
            let indices: Vec<&Value> = indices_val.iter().collect();
            {
                // Another thread may resize a row that is measured here.
                let keys: Vec<String> =
                    if crate::value::container_lock::multi_mutator_threads_live() {
                        indices_val
                            .iter()
                            .take(depth - 1)
                            .map(Value::to_string_value)
                            .collect()
                    } else {
                        Vec::new()
                    };
                let _structure = self.chained_path_guard(place, &var_name, &keys, &flags_for_token);
                super::vm_shaped_bounds::refuse_store_past_list(&root, &indices, &flags_for_token)?;
            }
            if let Some(list) =
                super::vm_shaped_bounds::list_stepped_by_key(&root, &indices, &flags_for_token)
            {
                // rakudo binds in the Failure that the key reads.
                if Self::is_bind_index_value(&raw_val_for_junction) {
                    let (value, _) = Self::unwrap_bind_index_value(raw_val_for_junction);
                    self.stack.push(value);
                    return Ok(());
                }
                return Err(Self::no_associative_indexing(&list));
            }
            if let Some(result) = self.store_below_seq(
                code,
                root,
                &indices,
                &flags_for_token,
                &raw_val_for_junction,
            ) {
                return result;
            }
        }
        if let Some(root) = self.place_get_sym(place, &var_name, var_sym)
            && let Some(result) = self.store_past_one_items(
                code,
                (name_idx, target_slot),
                root,
                (&indices_val, &flags_for_token),
                Some(positional_flags_idx),
                &raw_val_for_junction,
            )
        {
            return result;
        }
        if !Self::is_bind_index_value(&raw_val_for_junction)
            && flags_for_token.first() == Some(&false)
        {
            self.refuse_keyless_step(place, var_sym, &indices_val[0])?;
        }
        if let Some(root) = self.place_get_sym(place, &var_name, var_sym)
            && let Some(result) = self.store_past_slice_steps(
                code,
                (name_idx, target_slot),
                &root,
                (&indices_val, &flags_for_token),
                &raw_val_for_junction,
            )
        {
            return result;
        }

        // Junction / slice OUTERMOST subscript (`%h<a><b>{any('p','q')} = v`):
        // autothread per outer key. The rest of this op handles a single scalar
        // outermost key, so re-dispatch for each expanded key (previously the
        // junction/array was stringified into one garbage entry).
        let outermost = &indices_val[depth - 1];
        if !Self::is_bind_index_value(&raw_val_for_junction)
            && matches!(
                outermost.view(),
                ValueView::Junction { .. } | ValueView::Array(..)
            )
        {
            let outer_keys: Vec<Value> = match outermost.view() {
                ValueView::Junction { values, .. } => values.as_ref().clone(),
                ValueView::Array(a, ..) => a.items().to_vec(),
                _ => unreachable!(),
            };
            let vals: Vec<Value> = match (outermost.view(), raw_val_for_junction.view()) {
                (ValueView::Junction { .. }, ValueView::Junction { values: jv, .. }) => {
                    jv.as_ref().clone()
                }
                (ValueView::Junction { .. }, _) => {
                    vec![raw_val_for_junction.clone(); outer_keys.len()]
                }
                _ => self.slice_source_values(&raw_val_for_junction, outer_keys.len().max(1))?,
            };
            for (i, ok) in outer_keys.into_iter().enumerate() {
                let v = vals.get(i).cloned().unwrap_or(Value::NIL);
                // Re-push for recursion. Stack (bottom→top): value, outermost,
                // ..., innermost. Replace the outermost with the scalar key.
                self.stack.push(v);
                self.stack.push(ok);
                for j in (0..depth - 1).rev() {
                    self.stack.push(indices_val[j].clone());
                }
                self.exec_index_assign_deep_nested_op(
                    code,
                    name_idx,
                    depth as u32,
                    positional_flags_idx,
                    target_slot,
                )?;
                self.stack.pop();
            }
            self.stack.push(raw_val_for_junction);
            return Ok(());
        }

        // Extract positional flags from constant
        let flags_val = code.constants[positional_flags_idx as usize].clone();
        let positional_flags: Vec<bool> = if let ValueView::Array(arr, _) = flags_val.view() {
            arr.iter()
                .map(|v| matches!(v.view(), ValueView::Bool(true)))
                .collect()
        } else {
            vec![true; depth]
        };

        // A `*-1`-style subscript resolves against the container the level it
        // sits at indexes -- which, for every level but the first, is only known
        // by walking down to it. Do that walk here, read-only and by value:
        // resolving a `WhateverCode` evaluates its body, and that must not run
        // while the raw-pointer walk below holds a `*mut Value` into the
        // environment. A level that does not exist yet resolves against length
        // 0, which is what its autovivified empty container would give anyway.
        // Without this the unresolved `WhateverCode` was stringified straight
        // into a key at every level, so `@a[*-1]<h><y> = v` wrote into a garbage
        // slot and the assignment was silently lost.
        if indices_val
            .iter()
            .any(|v| matches!(v.view(), ValueView::Sub(_)))
        {
            let mut cur = self.place_env_get_sym(place, var_sym).cloned();
            for level in 0..depth {
                if positional_flags[level] && matches!(indices_val[level].view(), ValueView::Sub(_))
                {
                    indices_val[level] = self.resolve_whatever_index_for_target(
                        indices_val[level].clone(),
                        cur.as_ref(),
                    );
                }
                let key = indices_val[level].to_string_value();
                let _structure = self.chained_root_guard(place, &var_name);
                cur = cur.as_ref().and_then(|c| {
                    crate::vm::vm_var_assign_bind_path::subscript_peek_step(
                        c,
                        &key,
                        positional_flags[level],
                    )
                });
            }
        }

        // A `:=` with a slice in the chain (#18535): bind each key of a
        // last-level slice into a container that takes it, else `X::Bind`.
        if Self::is_bind_index_value(&raw_val_for_junction) {
            let root = self.place_env_get_sym(place, var_sym).cloned();
            match self.classify_chained_slice_bind(
                root,
                &indices_val,
                &positional_flags,
                &raw_val_for_junction,
            )? {
                super::vm_chained_slice_bind::ChainedSliceBind::NotASlice => {}
                super::vm_chained_slice_bind::ChainedSliceBind::Refused => {
                    return Err(RuntimeError::bind_lhs());
                }
                super::vm_chained_slice_bind::ChainedSliceBind::PerKey(pairs) => {
                    for (key, bind) in pairs {
                        // Stack (bottom→top): value, outermost, ..., innermost.
                        self.stack.push(bind);
                        self.stack.push(key);
                        for j in (0..depth - 1).rev() {
                            self.stack.push(indices_val[j].clone());
                        }
                        self.exec_index_assign_deep_nested_op(
                            code,
                            name_idx,
                            depth as u32,
                            positional_flags_idx,
                            target_slot,
                        )?;
                        self.stack.pop();
                    }
                    let (value, _) = Self::unwrap_bind_index_value(raw_val_for_junction);
                    self.stack.push(value);
                    return Ok(());
                }
            }
        }

        // The walk below keys every level by text, so a positional level's
        // enum value (`@a[B][9] := v`) or Bool must become the `Int` it names
        // first: `"B"` addressed no element and the store fell through to the
        // next level's key, binding `@a[9]` instead of `@a[1][9]`.
        let mut indices: Vec<String> = indices_val
            .iter()
            .zip(
                positional_flags
                    .iter()
                    .copied()
                    .chain(std::iter::repeat(true)),
            )
            .map(|(v, positional)| {
                if positional {
                    crate::vm::vm_positional_index_key::positional_index_as_int(v.clone())
                        .to_string_value()
                } else {
                    v.to_string_value()
                }
            })
            .collect();
        let path_root = self.place_env_get_sym(place, var_sym).cloned();
        let key_objects =
            self.object_hash_path_keys(path_root, &indices_val, &positional_flags, &mut indices)?;
        for (level, index) in indices_val.iter().enumerate() {
            if !positional_flags[level] && key_objects[level].is_none() && Self::key_runs_str(index)
            {
                indices[level] = self.plain_hash_key(index)?;
            }
        }
        let instance_row = self.place_env_get_sym(place, var_sym).and_then(|root| {
            crate::vm::vm_storage_backed_instance::peek_row(
                root,
                &indices[..depth - 1],
                &positional_flags,
            )
        });
        if self.store_into_row_storage(
            code,
            instance_row,
            &indices_val[depth - 1],
            positional_flags[depth - 1],
            &raw_val_for_junction,
        )? {
            return Ok(());
        }
        let val = raw_val_for_junction;
        // LHS binding (`$struct[..]<..>[..] := $scalar`): unwrap the bind
        // payload and promote the deep leaf element to a first-class
        // `ContainerRef` cell shared with the source variable (Phase 2 Stage 2,
        // the symmetric form of RHS element binding). Only a plain scalar source
        // is handled here; an element source is handled below. A cell survives COW of any enclosing
        // container, so a later write to either side reaches the other — which
        // the old `BOUND_ARRAY_REF_SENTINEL` by-name back-reference lost at depth.
        // Whether this is a `:=` at all is the MARKER's presence, not
        // `bind_source`/`bind_cell`'s: a bind whose RHS is a literal
        // (`@a[0][0][0] := Proxy.new(...)`) carries no source variable, so
        // those two stay `None` while the statement is still a bind. The
        // junction re-dispatch above already keys on the marker for the same
        // reason; the hooks below need the same answer.
        let is_bind_value = Self::is_bind_index_value(&val);
        let (val, bind_source) = Self::unwrap_bind_index_value(val);
        let bind_source =
            bind_source.filter(|s| !s.contains("\x00idx\x00") && !s.starts_with(['@', '%']));
        let mut bind_cell: Option<crate::gc::Gc<crate::value::ContainerCell>> =
            bind_source.as_ref().map(|name| {
                if let Some(cell) = self.bind_source_container(name) {
                    return cell;
                }
                self.promote_bind_source_cell(name, val.clone())
            });
        // An element source (`:= @a[0]`) came with its container; a missing
        // element (`:= %g<k>`) with a reference to its place, which a cell of
        // its own holds until a store creates it.
        if is_bind_value && bind_cell.is_none() {
            bind_cell = match val.view() {
                ValueView::ContainerRef(cell) => Some(cell.clone()),
                ValueView::HashEntryRef { .. } => Some(crate::gc::Gc::new(
                    crate::value::ContainerCell::new(val.clone()),
                )),
                _ => None,
            };
        }
        // ADR-0040 slice 4: the leaf of a 3+-level chain is an element store
        // like any other (see the two-level op's hook above). A `:=` bind keeps
        // its bare source value, and a slice/junction innermost subscript is
        // split per element by the store sites below.
        // See the two-level op: a `Pair`'s value takes a whole-container STORE,
        // not an element store, so that one destination wants the raw rvalue.
        let val_unitemized = val.clone();
        // A `:=` without a source cell binds the object itself: an `@`/`%`
        // source's aggregate reads and iterates as that Array/Hash, not as an
        // itemized `$[...]` (#18566). The leaf store makes it read-only.
        let val = if bind_cell.is_some()
            || is_bind_value
            || matches!(
                indices_val[0].view(),
                ValueView::Junction { .. } | ValueView::Array(..)
            ) {
            val
        } else {
            val.itemize_for_element_store()
        };
        if is_bind_value && positional_flags.iter().all(|positional| *positional) {
            let target = self.subscripted_variable(code, &var_name, target_slot);
            self.read_rows_of_dims(&target, &indices_val)?;
        }
        // `@a[0, 1][0] := 9`: the slice is no container to bind into.
        if is_bind_value
            && indices_val[..depth - 1].iter().any(|index| {
                !matches!(index.view(), ValueView::Sub(_))
                    && super::vm_multidim_lazy_rows::names_several(index)
            })
        {
            let message = "Cannot use bind operator with this left-hand side";
            let mut attrs = ValueMap::default();
            attrs.insert("message".to_string(), Value::str(message.to_string()));
            return Err(RuntimeError::typed("X::Bind", attrs));
        }
        if is_bind_value
            && self.bind_shaped_multidim_leaf(
                code,
                &var_name,
                target_slot,
                &indices_val,
                &val_unitemized,
                bind_cell.as_ref(),
            )?
        {
            // The source shares the cell seated at the leaf (#18541), as
            // the unshaped path below rebinds it.
            if let (Some(src), Some(cell)) = (&bind_source, &bind_cell) {
                let cell_val = Value::container_ref(cell.clone());
                self.set_env_with_main_alias(src, cell_val.clone());
                self.update_local_if_exists(code, src, &cell_val);
            }
            return Ok(());
        }

        if is_bind_value
            && let Some(result) = self.bind_positional_path_receiver(
                code,
                &var_name,
                &indices_val,
                &positional_flags,
                &bind_cell.as_ref().map_or_else(
                    || val_unitemized.clone(),
                    |cell| Value::container_ref(cell.clone()),
                ),
                bind_source.as_deref(),
            )
        {
            self.stack.push(result?);
            return Ok(());
        }

        // ADR-0040 §9 seen from the DESTINATION side, 3+-level twin of the
        // two-level op's probe (#8965). The addressed leaf slot can itself BE
        // a `Proxy` container (`@a[0][0][0] := Proxy.new(...)`), and such an
        // element mediates its own store: `@a[0][0][0] = 7` must fire that
        // `Proxy`'s `STORE`, not overwrite it. Checked here, above the
        // raw-pointer walk below, because that walk ends in a plain
        // element-slot write which would replace it -- the same "one hook
        // above the dispatch" shape both other ops use. Above the `Nil` decay
        // too: a `Proxy` is not a `Scalar`, so its `STORE` takes the raw
        // rvalue. A `:=` bind is installing a container, not storing, so it is
        // excluded.
        if !is_bind_value
            && let Some(proxy) = self.chained_element_store_proxy(
                place,
                &var_name,
                &indices[..depth - 1],
                &positional_flags[..depth - 1],
                &indices_val[depth - 1],
                positional_flags[depth - 1],
            )
        {
            loan_env!(self, store_proxy_lvalue(&proxy, val.clone()))?;
            // The STORE may have written a caller lexical by name (the same
            // drain the other two store sites run).
            self.apply_pending_rw_writeback(code);
            self.stack.push(Self::stored_proxy_answer(&proxy, val));
            return Ok(());
        }

        // ADR-0049 at the chained store, 3+-level twin of the two-level op's
        // hook. The owning row is the container the chain reaches after every
        // subscript but the LAST, so walk to it read-only (the same by-value
        // step the `*-1` resolution above takes) and decay against that. A
        // level that does not exist yet stops the walk, and `None` then means
        // the row is about to be walk-created untyped.
        let row_structure = self.chained_path_guard(
            place,
            &var_name,
            &indices[..depth - 1],
            &positional_flags[..depth - 1],
        );
        let mut row = self.place_env_get_sym(place, var_sym).cloned();
        for level in 0..depth - 1 {
            let Some(current) = row.as_ref() else { break };
            row = crate::vm::vm_var_assign_bind_path::subscript_peek_step(
                current,
                &indices[level],
                positional_flags[level],
            );
        }
        let bound_leaf_cell = (!is_bind_value)
            .then(|| {
                row.as_ref().and_then(|row| {
                    self.element_cell_with_metadata(
                        row,
                        &indices_val[depth - 1],
                        positional_flags[depth - 1],
                    )
                })
            })
            .flatten();
        drop(row_structure);
        if !is_bind_value
            && let Some(row) = &row
            && self.try_chained_sequence_store(
                row,
                &indices_val[depth - 1],
                &val_unitemized,
                positional_flags[depth - 1],
            )?
        {
            self.stack.push(val);
            return Ok(());
        }
        let val = if let Some(cell) = &bound_leaf_cell {
            self.element_store_through_cell(cell, val)?
        } else if val.is_nil() && !is_bind_value {
            let missing = match &row {
                Some(row) => self.list_element_nil(row, &indices_val[depth - 1])?,
                None => None,
            };
            missing
                .unwrap_or_else(|| self.nested_store_nil_default(row, positional_flags[depth - 1]))
        } else {
            val
        };

        // Invalidate local cache for the variable
        self.place_release_slot_copy(place, code, &var_name, |v| {
            matches!(v.view(), ValueView::Array(..) | ValueView::Hash(..))
        });

        // Ensure the root variable exists
        if !self.place_env_bound(place, &var_name) {
            let init = if var_name.starts_with('@') {
                Value::real_array(Vec::new())
            } else if var_name.starts_with('%') {
                Value::hash(ValueMap::default())
            } else if positional_flags[0] {
                Value::real_array(Vec::new())
            } else {
                Value::hash(ValueMap::default())
            };
            self.place_env_insert(place, &var_name, init);
        }

        // Walk down the chain of indices, autovivifying containers as needed.
        // We need a mutable reference to the current container at each level.
        // Use raw pointer traversal to avoid borrow checker issues with nested mutation.
        let root: *mut Value = self.place_env_get_mut_sym(place, var_sym).unwrap() as *mut Value;

        let mut current: *mut Value = root;
        // Containers produced by an object step below. `Box` keeps each address
        // stable as the vector grows, and holding the `Value` keeps the `Gc`
        // node `current` points into alive for the rest of the walk.
        let mut object_step_containers: Vec<Box<Value>> = Vec::new();
        // Cell values this walk edits once a second mutator exists, published
        // when the walk returns (see `descend_place_held`). Declared after
        // `object_step_containers`, so it is dropped first.
        let mut held_places: Vec<std::pin::Pin<Box<crate::value::cell_edit::CellEdit>>> =
            Vec::new();

        // Binding through a newly vivified intermediate receives a value;
        // binding through an existing slot can preserve its source Scalar.
        let mut binding_creates_path = false;
        // Every step below that reads or writes an element holds the root's
        // stripe, and a step that leaves it goes on from an owned handle
        // (`own_step`): another thread may move the slot (#25077).

        // Walk through indices[0..depth-1], autovivifying intermediate containers
        // What a QuantHash at the last level stored, when it took the store.
        let mut quanthash_answer: Option<Value> = None;
        for level in 0..depth {
            let key = &indices[level];
            let is_positional = positional_flags[level];

            // Descend through any `:=`-bound container cell at this level so the
            // traversal/assignment reaches the shared, held container.
            // SAFETY: `current` points into `root`'s chain, a held edit or
            // `object_step_containers`, all alive until `held_places` drops.
            current = unsafe { descend_place_held(current, &mut held_places) };

            // ADR-0067 slice 4: this level is a user-defined object, so the step
            // through it is its own `AT-KEY`/`AT-POS` — called in lvalue mode,
            // and descended into. Without this the walk fell into the
            // "autovivify the root itself" arm below and REPLACED the object
            // with a fresh Hash (`$q<foo><bar>[0] = 99` reported
            // "No such method 'd' for invocant of type 'Hash'").
            // The `Instance` probe is spelled here, ahead of the clone, so an
            // ordinary `%h<a><b><c> = v` walk pays only a discriminant test per
            // level.
            if level < depth - 1
                && matches!(
                    unsafe { (*current).view() },
                    ValueView::Instance { .. } | ValueView::Mixin(..)
                )
            {
                let cur_val = unsafe { (*current).clone() };
                if let Some(accessor) = self.object_subscript_accessor(&cur_val, is_positional) {
                    let next_positional = positional_flags[level + 1];
                    let stepped = self.lvalue_object_subscript_container(
                        cur_val.clone(),
                        accessor,
                        &indices_val[level],
                        next_positional,
                    )?;
                    // The accessor ran user code, which may have reallocated
                    // whatever `current` pointed into, so the walk must not go
                    // back to that pointer. Continue from an OWNED value either
                    // way: the container the step produced, or -- when it
                    // produced none -- the object itself, so the generic arms
                    // below overwrite this local binding rather than the real
                    // element (which is what used to replace the object with a
                    // fresh Hash).
                    let produced = stepped.is_some();
                    object_step_containers.push(Box::new(stepped.unwrap_or(cur_val)));
                    current = &mut **object_step_containers.last_mut().unwrap() as *mut Value;
                    if produced {
                        continue;
                    }
                }
            }

            // An `is Hash` / `is Array` subclass instance at an intermediate
            // level is descended into through its backing storage, which the
            // walk then mutates in place; without this the level fell into the
            // "autovivify the root itself" arm and replaced the instance
            // (`$obj<a><b> = 1` on an `is Hash` object, #12907).
            if level < depth - 1
                && let Some(storage) =
                    crate::vm::vm_storage_backed_instance::storage_backed_step_target(
                        unsafe { &*current },
                        is_positional,
                    )
            {
                object_step_containers.push(Box::new(storage));
                current = &mut **object_step_containers.last_mut().unwrap() as *mut Value;
            }

            // A Slip's elements are stepped onto and stored to as a List's.
            let slip_list = crate::vm::vm_slip_element_store::slip_as_list(unsafe { &*current });
            if let Some(list) = &slip_list {
                object_step_containers.push(Box::new(list.clone()));
                current = &mut **object_step_containers.last_mut().unwrap() as *mut Value;
            }

            if level < depth - 1 {
                // Intermediate level: autovivify and descend
                let next_positional = positional_flags[level + 1];
                let container = unsafe { (*current).clone() };
                if let Some(err) = self.untyped_descent_refusal(
                    place,
                    &container,
                    &var_name,
                    key,
                    is_positional,
                    next_positional,
                ) {
                    return Err(err);
                }
                unsafe {
                    let before = current;
                    let mut hold = |owned: Value| -> *mut Value {
                        object_step_containers.push(Box::new(owned));
                        match object_step_containers.last_mut() {
                            Some(owned) => &mut **owned,
                            None => before,
                        }
                    };
                    let cur = &mut *current;
                    if let Some(next) =
                        cur.with_array_mut(|arr_arc, _| -> Result<*mut Value, RuntimeError> {
                            let _structure = self.chained_path_guard(place, &var_name, &indices[..depth - 1], &positional_flags[..depth - 1]);
                            refuse_key_before_start(key)?;
                            if let Ok(i) = key.parse::<usize>() {
                                let arr = crate::value::gc_data_mut(arr_arc);
                                Self::autoviv_resize_tracking(arr, i, Self::missing_slot_fill(arr, if level == 0 { &native_fill } else { &row_fill }))?;
                                // A defined non-container value in the slot is
                                // refused rather than clobbered, the same rule
                                // the two-level chain applies.
                                let next_key = indices.get(level + 1).map(String::as_str);
                                // The last subscript stores into a BagHash the
                                // slot holds (#23278).
                                let quanthash_takes_store = !next_positional
                                    && !is_bind_value
                                    && level + 1 == depth - 1
                                    && crate::runtime::quanthash_elem_ref::is_mutable_quanthash(
                                        &arr[i].deref_container(),
                                    );
                                // A Capture is asked for the argument at the
                                // next level.
                                let holds_capture =
                                    matches!(arr[i].view(), ValueView::Capture { .. });
                                if !quanthash_takes_store
                                    && !holds_capture
                                    && let Some(err) = subscript_descent_refusal_at(
                                        &arr[i],
                                        next_positional,
                                        next_key,
                                    )
                                {
                                    return Err(err);
                                }
                                // A `Pair` whose value is the container the next
                                // subscript addresses (`@a[1]<s><e> = v` with
                                // `@a[1] = s => {...}`) is stepped through at
                                // the next level, not replaced here.
                                let pair_holds_next = !next_positional
                                    && Self::pair_subscript_aggregate(&arr[i], next_key).is_some();
                                // Autovivify if needed. A `ContainerRef` is a
                                // `:=`-bound cell that holds (and is descended to)
                                // a container on the next iteration; treating it
                                // as "needs vivify" would clobber the binding.
                                // A container-subclass instance (`is Hash` /
                                // `is Array`) is descended into, not replaced
                                // with a fresh container.
                                let needs_viv = !matches!(
                                    arr[i].view(),
                                    ValueView::Array(..)
                                        | ValueView::Hash(..)
                                        | ValueView::ContainerRef(..)
                                ) && !crate::vm::vm_storage_backed_instance::is_storage_backed_instance(&arr[i])
                                    && !pair_holds_next
                                    && !holds_capture
                                    && !quanthash_takes_store;
                                if needs_viv {
                                    binding_creates_path = true;
                                    // A fresh container is never `Nil`.
                                    let element_type = arr.value_type.clone();
arr.store_element(
                                        i,
                                        Self::fresh_element_container(element_type.as_deref(), next_positional),
                                    );
                                }
                                // The descent's next level is this slot itself
                                // (a write through it may replace the slot).
                                arr.elem_slot_raw(i)
                                    .map(|slot| {
                                        own_step(
                                            slot,
                                            next_positional,
                                            &mut binding_creates_path,
                                            &mut hold,
                                        )
                                    })
                                    .ok_or_else(|| {
                                        RuntimeError::new("index past the autovivified end")
                                    })
                            } else {
                                Ok(current)
                            }
                        })
                    {
                        current = next?;
                    } else if let Some(next) = cur.with_hash_mut(|hash_arc| {
                        let _structure = self.chained_path_guard(place, &var_name, &indices[..depth - 1], &positional_flags[..depth - 1]);
                        let hash = crate::value::gc_data_mut(hash_arc);
                        if !hash.contains_key(key.as_str()) {
                            binding_creates_path = true;
                            super::vm_object_hash_path::record_key_object(
                                hash,
                                key,
                                key_objects[level].as_ref(),
                            );
                            let element_type = hash.value_type.clone();
hash.insert(
                                key.clone(),
                                Self::fresh_element_container(element_type.as_deref(), next_positional),
                            );
                        }
                        own_step(
                            hash.get_mut(key.as_str()).unwrap(),
                            next_positional,
                            &mut binding_creates_path,
                            &mut hold,
                        )
                    }) {
                        current = next;
                    } else {
                        // Neither a Positional nor an Associative step target.
                        // Only a genuinely UNDEFINED value autovivifies here; a
                        // defined one is refused, exactly as the two-level chain
                        // refuses it. Overwriting it instead silently replaced
                        // the value with a fresh container and reported success —
                        // `my %h = :x(:y(1)); %h<x><y> = 2` rebuilt the Pair
                        // chain as nested Hashes (and left `%h` itself holding
                        // the discarded root), where rakudo dies with
                        // "Cannot modify an immutable Int (1)".
                        // `positional_flags[level]` — not `next_positional` —
                        // is the subscript actually applied to `cur`, which is
                        // what decides whether a `Pair` here is being indexed
                        // associatively (a descent into its value) or
                        // positionally (a refusal naming the Pair).
                        // A Capture's subscript descends into what was captured.
                        if let Some(aggregate) =
                            super::vm_capture_element_store::capture_subscript_aggregate(
                                cur.descalarize(),
                                &Value::str(key.to_string()),
                                positional_flags[level],
                                positional_flags.get(level + 1).copied().unwrap_or(true),
                            )
                        {
                            object_step_containers.push(Box::new(aggregate?));
                            current =
                                &mut **object_step_containers.last_mut().unwrap() as *mut Value;
                            continue;
                        }
                        if let Some(err) = subscript_descent_refusal_at(
                            cur,
                            positional_flags[level],
                            Some(key),
                        ) {
                            return Err(err);
                        }
                        // A `Pair` whose value is a real container: the
                        // subscript addresses that container, so descend INTO
                        // it rather than clobbering the Pair with a fresh one.
                        // It shares the Pair's node, so the deeper levels below
                        // write through to the original.
                        if let Some(aggregate) = Self::pair_subscript_aggregate(cur, Some(key)) {
                            object_step_containers.push(Box::new(aggregate));
                            current =
                                &mut **object_step_containers.last_mut().unwrap() as *mut Value;
                            continue;
                        }
                        // Autovivify the root itself if needed
                        binding_creates_path = true;
                        let fresh = if is_positional {
                            Value::real_array(Vec::new())
                        } else {
                            Value::hash(ValueMap::default())
                        };
                        // A container vivified into a `$` variable is held by
                        // its Scalar (`$x.raku` is `${...}`), as in the
                        // two-level op.
                        *cur = if level == 0 && !var_name.starts_with(['@', '%']) {
                            fresh.itemize_for_element_store()
                        } else {
                            fresh
                        };
                        // Retry this level
                        if let Some(next) =
                            cur.with_array_mut(|arr_arc, _| -> Result<*mut Value, RuntimeError> {
                                refuse_key_before_start(key)?;
                                if let Ok(i) = key.parse::<usize>() {
                                    let arr = crate::value::gc_data_mut(arr_arc);
                                    Self::autoviv_resize_tracking(
                                        arr,
                                        i,
                                        Value::package(crate::symbol::wk::any()),
                                    )?;
                                    // A fresh container is never `Nil`.
                                    let element_type = arr.value_type.clone();
arr.store_element(
                                        i,
                                        Self::fresh_element_container(element_type.as_deref(), next_positional),
                                    );
                                    // The descent's next level is this slot.
                                    arr.elem_slot_raw(i)
                                        .map(|slot| slot as *mut Value)
                                        .ok_or_else(|| {
                                            RuntimeError::new("index past the autovivified end")
                                        })
                                } else {
                                    Ok(current)
                                }
                            })
                        {
                            current = next?;
                        } else if let Some(next) = cur.with_hash_mut(|hash_arc| {
                            let hash = crate::value::gc_data_mut(hash_arc);
                            let element_type = hash.value_type.clone();
hash.insert(
                                key.clone(),
                                Self::fresh_element_container(element_type.as_deref(), next_positional),
                            );
                            hash.get_mut(key.as_str()).unwrap() as *mut Value
                        }) {
                            current = next;
                        }
                    }
                }
            } else {
                let holder = unsafe { (*current).clone() };
                if is_bind_value
                    && let Some(err) =
                        super::vm_capture_element_store::capture_bind_error(&holder, is_positional)
                {
                    return Err(err);
                }
                if !is_bind_value
                    && let Some(stored) = self.store_into_captured_element(
                        &holder,
                        indices_val[level].clone(),
                        is_positional,
                        &val_unitemized,
                    )
                {
                    stored?;
                    continue;
                }
                // Final level through an object that serves the subscript
                // protocol itself (`.data<a><b>[1] = v` where the walk reached a
                // role-mixed JSON item): its `ASSIGN-POS`/`ASSIGN-KEY`, else the
                // location its rw `AT-POS`/`AT-KEY` hands back, takes the store.
                if !is_bind_value {
                    let cur_val = unsafe { (*current).clone() };
                    if let Some(result) = self.assign_through_object_location(
                        &cur_val,
                        &indices_val[level],
                        &val,
                        is_positional,
                    ) {
                        result?;
                        continue;
                    }
                    if !is_positional
                        && let Some(refused) = self.element_key_store_refusal(&cur_val)
                    {
                        return Err(refused);
                    }
                }
                let val = if is_bind_value {
                    let container = unsafe { (*current).clone() };
                    match self.check_bound_element(&container, &val)? {
                        Some(coerced) => {
                            // The converted value is no alias of the source.
                            bind_cell = None;
                            coerced
                        }
                        None => val.clone(),
                    }
                } else {
                    // The check may run a `where` block, which may move the slot
                    // `current` points at: the store goes on from an owned
                    // handle on the same container.
                    let container = unsafe { (*current).clone() };
                    match Self::container_element_type(&container) {
                        Some(_) => {
                            let checked = self.typed_leaf_value(&container, val.clone())?;
                            object_step_containers.push(Box::new(container));
                            if let Some(owned) = object_step_containers.last_mut() {
                                current = &mut **owned as *mut Value;
                            }
                            checked
                        }
                        None => val.clone(),
                    }
                };
                // Final level: assign the value. When binding, install the
                // shared cell *directly* (replacing any prior leaf), rather than
                // writing through it — a fresh `:=` rebinds the element to the
                // source's cell.
                let leaf_val = bind_cell
                    .as_ref()
                    .map(|c| Value::container_ref_bound_itemized(c.clone()))
                    .unwrap_or_else(|| {
                        if is_bind_value {
                            // An indexed RHS already owns its promoted leaf
                            // cell. Existing paths bind that cell, including
                            // cyclic structures whose leaf is later replaced.
                            if !binding_creates_path {
                                Value::bound_element(val.clone())
                            } else {
                                Value::bound_element(val.deref_container())
                            }
                        } else {
                            val.clone()
                        }
                    });
                unsafe {
                    let cur = &mut *current;
                    // #7556 C2's bare-valued-List row (3+ level chain twin of
                    // the 2-level fix above): `cur` here is always an already-
                    // reached intermediate value, never the untouched root
                    // variable, so refusing a plain (non-`:=`) store into one
                    // of a `List`/`ItemList`'s bare elements is safe here too.
                    if let Some(r) =
                        cur.with_array_mut(|arr_arc, kind| -> Result<(), RuntimeError> {
                            let _structure = self.chained_path_guard(
                                place,
                                &var_name,
                                &indices[..depth - 1],
                                &positional_flags[..depth - 1],
                            );
                            refuse_key_before_start(key)?;
                            if let Ok(i) = key.parse::<usize>() {
                                if bind_cell.is_none()
                                    && matches!(
                                        *kind,
                                        crate::value::ArrayKind::List
                                            | crate::value::ArrayKind::ItemList
                                    )
                                    && !arr_arc.items().get(i).is_some_and(|v| {
                                        matches!(v.view(), ValueView::ContainerRef(_))
                                    })
                                {
                                    return Err(immutable_list_refusal(arr_arc, *kind, i));
                                }
                                let arr = crate::value::gc_data_mut(arr_arc);
                                Self::autoviv_resize_tracking(
                                    arr,
                                    i,
                                    Self::missing_slot_fill(
                                        arr,
                                        if level == 0 { &native_fill } else { &row_fill },
                                    ),
                                )?;
                                if is_bind_value {
                                    // A bind is not a store: a bound `Nil`
                                    // stays, so this is a raw slot write.
                                    arr.replace_elem_raw(i, leaf_val.clone());
                                } else {
                                    arr.assign_elem(
                                        i,
                                        leaf_val.clone(),
                                        *kind,
                                        row_nominal_fallback,
                                    )
                                    .map_err(|native| {
                                        native.into_error(crate::value::NativeNilStoreOp::Element(
                                            i as i64,
                                        ))
                                    })?;
                                }
                            }
                            Ok(())
                        })
                    {
                        r.map_err(|err| match &slip_list {
                            Some(list) => {
                                crate::vm::vm_slip_element_store::name_slip_refusal(err, list)
                            }
                            None => err,
                        })?;
                    } else if cur
                        .with_hash_mut(|hash_arc| {
                            let _structure = self.chained_path_guard(
                                place,
                                &var_name,
                                &indices[..depth - 1],
                                &positional_flags[..depth - 1],
                            );
                            let hash = crate::value::gc_data_mut(hash_arc);
                            super::vm_object_hash_path::record_key_object(
                                hash,
                                key,
                                key_objects[level].as_ref(),
                            );
                            if is_bind_value {
                                hash.insert(key.clone(), leaf_val.clone());
                            } else {
                                Value::hash_insert_through(hash, key.clone(), leaf_val.clone());
                            }
                        })
                        .is_none()
                    {
                        // The leaf is a `Pair` whose value is a real container
                        // (`my %h = :x({:y(:z([1,2]))}); %h<x><y><z> = [3,4]`):
                        // STORE into it. Autovivifying instead rebuilt the Pair
                        // chain as nested Hashes and reported success.
                        if let Some(aggregate) = Self::pair_subscript_aggregate(cur, Some(key))
                            && bind_cell.is_none()
                        {
                            store_into_pair_aggregate(&aggregate, val_unitemized.clone());
                            continue;
                        }
                        // An `is Hash` / `is Array` subclass instance
                        // (`@a[0]<k> := $x` with `@a[0]` a `PDF::COS::Dict`)
                        // stores into its backing storage, in place through the
                        // shared attribute cell; autovivifying replaced the
                        // object with a fresh container.
                        if crate::vm::vm_storage_backed_instance::store_into_storage_backed_instance(
                            cur,
                            key,
                            is_positional,
                            leaf_val.clone(),
                            is_bind_value,
                        )? {
                            continue;
                        }
                        // A QuantHash takes the store as its own element
                        // store, whatever held it (#23278).
                        if !is_positional
                            && !is_bind_value
                            && let Some(done) =
                                crate::vm::vm_nested_quanthash_store::store_into_nested_quanthash(
                                    cur,
                                    &indices_val[level],
                                    &val_unitemized,
                                )
                        {
                            quanthash_answer = Some(done?);
                            continue;
                        }
                        // Autovivify at final level
                        if is_positional {
                            let mut arr = Vec::new();
                            refuse_key_before_start(key)?;
                            if let Ok(i) = key.parse::<usize>() {
                                Self::autoviv_resize(&mut arr, i + 1, row_fill.clone())?;
                                arr[i] = leaf_val.clone();
                            }
                            *cur = Value::real_array(arr);
                        } else {
                            let mut h = ValueMap::default();
                            h.insert(key.clone(), leaf_val.clone());
                            *cur = Value::hash(h);
                        }
                    }
                }
            }
        }

        // Write the shared cell back to the source variable so both sides alias
        // the same container (the symmetric counterpart of the leaf store above).
        if let (Some(src), Some(cell)) = (bind_source, bind_cell) {
            let cell_val = Value::container_ref(cell);
            self.set_env_with_main_alias(&src, cell_val.clone());
            self.update_local_if_exists(code, &src, &cell_val);
        }

        // Write the updated root container back into the local slot. The descent
        // above mutated `env`'s root in place (possibly COW-detaching its outer
        // `Arc` via `make_mut`), then the slot was invalidated to `Nil` (above)
        // on the assumption reverse-sync would re-pull it. Without reverse-sync a
        // later read through the locals store would see that stale `Nil` (or an
        // outer `Arc` that no longer reaches the freshly bound cell). Refreshing
        // the local from `env` here makes both stores share the same outer `Arc`
        // spine, so deep `:=` binds and writes stay coherent without a pull.
        self.place_sync_slot(place, code, None, &var_name);

        self.stack.push(quanthash_answer.unwrap_or(val));
        Ok(())
    }

    /// `target[keys] = vals` as one element store per key, each with the
    /// element's type check and default. Pushes the list of what was stored:
    /// `foo()[0, 1] = 10, 20, 30` answers `(10, 20)`, not the values assigned.
    // Cost: k stores of one element, k = `keys`.
    fn store_each_key(
        &mut self,
        code: &CompiledCode,
        target: &Value,
        keys: Vec<Value>,
        vals: Vec<Value>,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        let mut vals = vals.into_iter();
        let mut assigned = Vec::with_capacity(keys.len());
        for key in keys {
            // A list among the keys of a hash is one key: `f(){'a', <b c>}`.
            let key = match is_positional {
                true => key,
                false => Self::itemize_value(key),
            };
            let val = match vals.next() {
                Some(val) if !val.is_nil() => val,
                // A slice resets a native element, which refuses a lone `Nil`.
                _ if matches!(target.view(), ValueView::Array(..)) => {
                    self.element_store_default(target)
                }
                _ => Value::NIL,
            };
            self.stack.push(target.clone());
            self.stack.push(key);
            self.stack.push(val);
            self.exec_index_assign_generic_op(code, is_positional)?;
            assigned.push(self.stack.pop().unwrap_or(Value::NIL));
        }
        self.stack.push(Value::array(assigned));
        Ok(())
    }

    /// Generic index assignment on a stack-computed target.
    /// Stack order: target (bottom), index, value (top).
    /// If the target hash has `__callframe_depth`, routes through set_caller_var.
    // Cost: O(n + t), n = key/constraint text and grown array slots, t = validation/coercion cost.
    pub(super) fn exec_index_assign_generic_op(
        &mut self,
        code: &CompiledCode,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        if let Some(list) = self.slip_target_as_list(2) {
            return self
                .exec_index_assign_generic_op(code, is_positional)
                .map_err(|err| crate::vm::vm_slip_element_store::name_slip_refusal(err, &list));
        }
        if let Some(result) = self.try_computed_capture_store(is_positional) {
            return result;
        }
        let raw_val = self.stack.pop().unwrap_or(Value::NIL);
        // ADR-0040's store boundary, Proxy half — see the named op.
        let raw_val = self.fetch_proxy_for_store(raw_val)?;
        if self.lazy_index_on_top(
            |vm| vm.stack[vm.stack.len() - 2].clone(),
            !is_positional || Self::is_bind_index_value(&raw_val),
        )? {
            self.finish_store_of_nothing(2);
            return Ok(());
        }
        if is_positional {
            self.positional_store_index_on_top(None)?;
        } else {
            self.range_keys_on_top();
        }
        self.seq_subscript_on_top()?;
        let idx = self.stack.pop().unwrap_or(Value::NIL);
        let idx = self.itemized_seq_subscript(idx)?;
        let target = self.stack.pop().unwrap_or(Value::NIL);
        // A Proxy used as the computed subscript target is a writable view of
        // the value returned by FETCH. Raku applies the index to that fetched
        // aggregate directly (`Proxy.new(FETCH => -> $ { %h })<key> = value`),
        // rather than treating the Proxy as an opaque non-container and
        // dropping the store in the generic catch-all below.
        let target = if target.is_proxy_value() {
            let proxy = target;
            self.vivify_proxy(&proxy, is_positional)?
        } else {
            target
        };
        if is_positional
            && !Self::is_bind_index_value(&raw_val)
            && let Some(cell) = self.lazy_list_element_cell(&target, &idx)?
            && let Some(stored) = self.assign_lvalue_container(&cell, raw_val.clone())
        {
            self.stack.push(stored?);
            return Ok(());
        }
        // `f($r)<a> = 2` for a `sub f($x) { $x }`: the read-only container of the
        // parameter, which no store puts a Hash into.
        if let ValueView::ContainerRef(cell) = target.view()
            && let Some(kind) = cell.readonly_kind()
            && let ValueView::Package(class) = cell.load().view()
            && !self.has_user_method(
                class.as_str(),
                if is_positional { "AT-POS" } else { "AT-KEY" },
            )
        {
            return Err(super::vm_check_read_only::readonly_binding_error(
                kind, &target,
            ));
        }
        // `f()<a> = 1` where `f` answered `Nil`: an element of `Nil` is `Nil`.
        if target.is_nil() && !Self::is_bind_index_value(&raw_val) {
            return Err(RuntimeError::assignment_ro_nil());
        }
        let target = match self.subclass_storage_for_store(&target, is_positional, &raw_val) {
            // A `Map` subclass names itself where it refuses the store.
            Some(storage) if !is_positional && storage.is_immutable_map() => {
                let type_name = crate::value::types::what_type_name(&target);
                if Self::is_bind_index_value(&raw_val) {
                    return Err(crate::runtime::refuse_map_assignment_of(
                        &type_name, &storage, &idx,
                    ));
                }
                let stored = self.store_into_map_entries(&type_name, &storage, &idx, raw_val)?;
                self.stack.push(stored);
                return Ok(());
            }
            Some(storage) => storage,
            None => target,
        };
        // `f()<a> = Nil` gives the element its default.
        let raw_val = if raw_val.is_nil() {
            let aggregate = target.deref_container();
            // A native element has none.
            if is_positional
                && let ValueView::Array(items, _) = aggregate.descalarize().view()
                && let Some(of) = items.value_type.as_deref()
                && let Some(refusal) = self.native_element_refusal(
                    of,
                    &raw_val,
                    crate::vm::vm_var_multidim_helpers::index_to_usize(&idx),
                )
            {
                return Err(refusal);
            }
            match aggregate.descalarize().view() {
                ValueView::Hash(_) | ValueView::Array(..) => {
                    self.element_store_default(aggregate.descalarize())
                }
                _ => raw_val,
            }
        } else {
            raw_val
        };
        let idx = if is_positional && matches!(target.descalarize().view(), ValueView::Array(..)) {
            super::vm_positional_index_key::positional_indices_as_int(idx)
        } else {
            idx
        };
        let idx = self.computed_store_index(idx, &target, is_positional)?;
        if !is_positional
            && let Some(result) = self.try_stash_bound_entry_store(&target, &idx, &raw_val)?
        {
            self.stack.push(result);
            return Ok(());
        }
        if Self::is_bind_index_value(&raw_val)
            && let Some(refusal) =
                Self::element_bind_refusal(&target.deref_container(), is_positional)
        {
            return Err(refusal);
        }
        if is_positional
            && !Self::is_bind_index_value(&raw_val)
            && !matches!(idx.view(), ValueView::Str(_) | ValueView::Package(_))
            && is_keyed_container(target.deref_container().descalarize())
        {
            let stored = self.store_into_one_item_answer(&target, &idx, raw_val)?;
            self.stack.push(stored);
            return Ok(());
        }
        // A Range (including one held in an itemized Scalar) is Positional but
        // immutable.  Reject a computed-target element write before the generic
        // path treats it as a scalar to auto-vivify.
        if target.descalarize().is_range() {
            return Err(self.refuse_list_store(target.descalarize(), &idx));
        }
        if is_positional
            && Self::is_bind_index_value(&raw_val)
            && (crate::runtime::buf_elements::is_buffer_with_elements(target.descalarize())
                || is_keyed_container(target.deref_container().descalarize()))
        {
            return Err(RuntimeError::bind_lhs());
        }
        // `@a.squish[1] = 7`: a Seq that is pulled one element at a time is
        // pulled up to the element that is written.
        if is_positional
            && !Self::is_bind_index_value(&raw_val)
            && Self::is_gather_seq(&target)
            && let Some(position) = crate::vm::vm_var_multidim_helpers::index_to_usize(&idx)
        {
            let at = Value::int(position as i64);
            self.pull_pos_method_gather_prefix(&target, "AT-POS", &[at])?;
            let element = target
                .as_list_items()
                .and_then(|items| items.get(position).cloned())
                .unwrap_or(Value::NIL);
            let stored = self
                .assign_lvalue_container(&element, Self::itemize_value(raw_val))
                .unwrap_or_else(|| Err(RuntimeError::assignment_ro_value(element)))?;
            self.stack.push(stored);
            return Ok(());
        }
        if is_positional
            && !Self::is_bind_index_value(&raw_val)
            && let Some(stored) = self.store_list_slice(&target, &idx, &raw_val)?
        {
            self.stack.push(stored);
            return Ok(());
        }
        // A `List` is immutable as a CONTAINER: its element slots cannot be
        // replaced, so `(5, 6)[0] = 10` is "Cannot modify an immutable List
        // ((5 6))" in rakudo. An element that IS a container stays writable
        // through that container (`my $a = 1; ($a, 6)[0] = 9` sets `$a`), which
        // is why the refusal is keyed on the ELEMENT, not on the list.
        //
        // The named store (`my @t := (5, 6); @t[0] = 10`) has applied this rule
        // for a while; the anonymous spelling reached the generic auto-vivify
        // path below instead and silently succeeded. `[5, 6][0] = 10` is
        // unaffected -- a bracket array is `ArrayKind::Array`, a real mutable
        // container.
        if is_positional
            && let ValueView::Array(items, kind) = target.descalarize().view()
            && matches!(
                kind,
                crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList
            )
            && let Some(i) = crate::vm::vm_var_multidim_helpers::index_to_usize(&idx)
            && !matches!(
                items.get(i).map(Value::view),
                Some(ValueView::Scalar(_) | ValueView::ContainerRef(_))
            )
        {
            let refused = self.refuse_list_store(target.descalarize(), &idx);
            return Err(refused.storing(raw_val));
        }
        // An element of a List that is a container checks what it is given:
        // `my Int @a = 1, 2; @a.batch(2)[0][0] = "x"`.
        if is_positional
            && !Self::is_bind_index_value(&raw_val)
            && let ValueView::Array(
                items,
                crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList,
            ) = target.descalarize().view()
            && let Some(slot) =
                crate::vm::vm_var_multidim_helpers::index_to_usize(&idx).and_then(|i| items.get(i))
            && slot.is_container_ref()
            && let Some(stored) =
                self.assign_lvalue_container(slot, Self::itemize_value(raw_val.clone()))
        {
            self.stack.push(stored?);
            return Ok(());
        }
        // An immutable `Map` reached through an expression (`@rows[0].raw<k> =
        // v`) refuses the store, as a Map held in a variable does.
        if !is_positional && target.deref_container().is_immutable_map() {
            if Self::is_bind_index_value(&raw_val) {
                return Err(crate::runtime::refuse_map_assignment(
                    target.deref_container().descalarize(),
                    &idx,
                ));
            }
            let stored = self.store_into_map_entries("Map", &target, &idx, raw_val)?;
            self.stack.push(stored);
            return Ok(());
        }
        let idx = if is_positional {
            self.storage_store_index(idx, &target)
        } else {
            idx
        };
        let key = idx.to_string_value();
        // A `Pair` target reached through an EXPRESSION (`Crane::At.at($root,
        // @path){$step} = $value`, the shape every non-in-place `Crane.replace`
        // / `Crane.remove` is built on) follows the same rule as one the
        // chained-store walk steps onto: rakudo refuses at the value the
        // subscript reaches. The generic path used to treat it as a scalar to
        // autovivify, so the store silently succeeded and left the caller's
        // variable reading `Any`.
        if let Some(err) = Self::pair_subscript_store_refusal(
            target.deref_container().descalarize(),
            is_positional,
            Some(&key),
        ) {
            return Err(err);
        }
        // A single scalar index names one element, so the assignment's rvalue is
        // itemized (like a scalar-variable / named single-index assignment);
        // `@z = (foo()[$b] = l, l)` => `@z.elems == 1`. A multi-element slice
        // (list of indices / Range) keeps the flat list.
        let idx_is_single_element = match idx.view() {
            ValueView::Array(items, kind) => {
                matches!(kind, crate::value::ArrayKind::ItemList) || items.len() == 1
            }
            ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
                items.len() == 1
            }
            ValueView::Slip(items) => items.len() == 1,
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => false,
            _ => true,
        };

        let (val, bind_source, was_bind) =
            match crate::vm::vm_var_assign_ops::split_bind_index_marker(raw_val) {
                // More than one name is a list bound to the one element.
                Ok((value, sources)) => match <[Option<String>; 1]>::try_from(sources) {
                    Ok([source]) => (value, source, true),
                    Err(_) => (value, None, true),
                },
                Err(raw_val) => (raw_val, None, false),
            };

        // A package's stash reached through an expression
        // (`$WHO<DEFAULT>.WHO<&foo> := ...`, CompUnit::Util's `set-in-WHO`)
        // installs the symbol in the package, as the named store of a stash held
        // in a variable does (#15371).
        if !is_positional
            && let stash = target.deref_container().descalarize().clone()
            && let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = stash.view()
            && is_stash_class_name(class_name.as_str())
            && attributes
                .as_map()
                .get("name")
                .is_some_and(|name| !name.to_string_value().is_empty())
            && Self::is_stash_entry_key(&key)
        {
            let source = match bind_source.as_deref() {
                Some(name) if was_bind && !name.contains('\0') => Some(name),
                _ => None,
            };
            let bound = self.bind_stash_key(Some(code), &stash, &key, val, source)?;
            self.stack.push(bound);
            return Ok(());
        }

        // An element bound to a bare value refuses the store, as in the named op.
        if !was_bind {
            let held = if is_positional {
                Self::readonly_bound_array_element(&target, &idx)
            } else {
                Self::readonly_bound_hash_entry(&target, &idx)
            };
            if held.is_some() {
                return Err(RuntimeError::immutable_value());
            }
        }

        // An element that IS a `Proxy` (`@bound[1] := item(...)`) mediates its
        // own store, as in the named op (ADR-0040 §9): `get()[1] = 5` fires the
        // element's `STORE` rather than replacing the binding with a plain value.
        if !was_bind
            && let Some(existing) = Self::existing_element_container(&target, &idx, is_positional)
            && matches!(existing.view(), ValueView::Proxy { storer, .. } if !storer.is_nil())
        {
            loan_env!(self, store_proxy_lvalue(&existing, val.clone()))?;
            self.apply_pending_rw_writeback(code);
            self.stack.push(Self::stored_proxy_answer(&existing, val));
            return Ok(());
        }

        // The expression landed on a `Pair` whose value is a real container
        // (`id($p)<c> = [3,4]`): the subscript addresses that container and
        // rakudo STOREs into it. The refusal above already let this shape
        // through; without this arm the generic path below would autovivify a
        // throwaway container and report success.
        if !was_bind
            && let Some(aggregate) = Self::pair_subscript_aggregate(
                target.deref_container().descalarize(),
                (!is_positional).then_some(key.as_str()),
            )
        {
            self.store_into_aggregate_lvalue(&aggregate, val.clone())?;
            self.stack.push(val);
            return Ok(());
        }

        // An object that implements the subscript protocol itself, reached
        // through an expression (`get()[2] = 7`, `$box.c[1] = 5`): rakudo
        // calls its ASSIGN-POS / ASSIGN-KEY, as the named-variable op does,
        // instead of the generic path replacing the object with a fresh
        // aggregate that nothing holds (#11203: upstream NativeCall's
        // `CArray[T]` is such an object).
        // A user `postcircumfix` assignment form comes first, as in the
        // named-variable op (`A.new[4] = 1`, #21814).
        if !was_bind
            && matches!(target.descalarize().view(), ValueView::Instance { .. })
            && let Some(result) =
                self.try_user_assign_form_postcircumfix(&target, &idx, &val, is_positional)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // A slice of it is one call per key.
        let object = target.deref_container().descalarize().clone();
        if !was_bind
            && let ValueView::Array(keys, kind) = idx.view()
            && !kind.is_itemized()
            && self.is_subscripted_object(&object, is_positional)
        {
            let mut flat = Vec::with_capacity(keys.len());
            flatten_slice_keys(keys.items(), is_positional, &mut flat);
            let vals = self.slice_source_values(&val, flat.len().max(1))?;
            return self.store_each_key(code, &object, flat, vals, is_positional);
        }
        if !was_bind
            && let Some(result) =
                self.assign_through_object_location(&target, &idx, &val, is_positional)
        {
            result?;
            self.stack.push(val);
            return Ok(());
        }
        // A buffer, or a value that is no aggregate (`f()[0] = 7`).
        if !was_bind
            && let Some(result) = self.store_into_plain_value(&target, &idx, &val, is_positional)
        {
            self.stack.push(result?);
            return Ok(());
        }

        // A slice of an `is Array` instance (`$b.items[0, 1] = 9, 8`).
        if is_positional
            && !was_bind
            && slice_keys(&idx).is_some()
            && let ValueView::Instance { attributes, .. } =
                target.deref_container().descalarize().view()
            && attributes.contains_key(crate::symbol::wk::array_storage())
        {
            let assigned = self.assign_storage_elements(&attributes, &idx, val)?;
            self.stack.push(assigned);
            return Ok(());
        }

        // A `CArray[T]` *native handle* produced by an expression -- a sub
        // call, a method call, an attribute accessor -- rather than bound to
        // a variable (`get()[2] = 7`, `$b.c[1] = 5`). `target` here is
        // already the evaluated handle value, so this is the computed-target
        // mirror of the by-name arm further down this file: element
        // assignment writes into native memory instead of a throwaway Raku
        // container the generic auto-vivify path below would otherwise
        // silently replace the handle with (#8031).
        if is_positional
            && let ValueView::Instance {
                attributes,
                class_name,
                ..
            } = target.descalarize().view()
            && attributes.contains_key("address")
            && let Some(elem) = class_name
                .resolve()
                .strip_prefix("CArray[")
                .and_then(|s| s.strip_suffix(']'))
            && let Some(pos) = crate::vm::vm_var_multidim_helpers::index_to_usize(&idx)
        {
            let base = attributes
                .as_map()
                .get("address")
                .map(|v| crate::runtime::to_int(v) as usize)
                .unwrap_or(0);
            if self
                .native_carray_element_assign(elem, base, pos, &val)
                .is_some()
            {
                self.stack.push(val);
                return Ok(());
            }
        }

        // A positional subscript of a mutable collection producer keeps the
        // producer's element cells alive; assign through the cell (see
        // `try_seq_element_cell_assign`, shared with the named-receiver op).
        let mut stored = self.try_seq_element_cell_assign(&target, &idx, &val, is_positional);
        if stored.is_none() && matches!(target.view(), ValueView::LazyList(_)) {
            stored = self.try_lazylist_element_cell_assign(&target, &idx, &val, is_positional)?;
        }
        if let Some(res) = stored {
            res?;
            let result = if idx_is_single_element {
                Self::itemize_value(val)
            } else {
                val
            };
            self.stack.push(result);
            return Ok(());
        }

        // Phase 2 Stage 2: a `:=` bind to a stack-computed element target
        // (`f()<k> := $s`, `($ref)[i] := $s`) stores a shared `ContainerRef`
        // cell at the element and writes the same cell back to the source
        // variable, so a later write to either side reaches the other. This is
        // the computed-target analogue of the named-handler cell bind (slice
        // 3/4); the old `HashEntryRef`/array element back-reference by-reference into the env
        // was stale (the alias never propagated). Pre-read before any container
        // borrow. An element source (`:= @b[j]`, encoded with `\0`) is left to a
        // later slice unless it already arrived promoted to a cell.
        let bind_cell: Option<BindSourceCell> = if let ValueView::ContainerRef(cell) = val.view() {
            Some((None, cell.clone()))
        } else if matches!(val.view(), ValueView::HashEntryRef { .. }) {
            Some((
                None,
                crate::gc::Gc::new(crate::value::ContainerCell::new(val.clone())),
            ))
        } else if let Some(source_name) = &bind_source
            && !source_name.contains('\0')
        {
            match self.bind_source_container(source_name) {
                Some(cell) => Some((None, cell)),
                _ => Some((
                    Some(source_name.clone()),
                    self.promote_bind_source_cell(source_name, val.clone()),
                )),
            }
        } else {
            None
        };

        // Junction / slice key on a stack-computed target
        // (`%h<x>{any('p','q')} = v`, `%h<x>{@k} = (...)`). The named-handler op
        // autothreads these; the generic op (computed target) previously
        // stringified the multi-key index and wrote a single garbage entry, so a
        // later read of any real key returned Any. Only plain assignment is
        // handled here (a multi-key `:=` bind is a separate, exotic path).
        if bind_cell.is_none()
            && matches!(
                idx.view(),
                ValueView::Junction { .. } | ValueView::Array(..)
            )
            && (is_positional
                || !matches!(idx.view(), ValueView::Array(_, kind) if kind.is_itemized()))
        {
            let resolved = match target.view() {
                ValueView::HashEntryRef { .. } => target.hash_entry_read(),
                ValueView::Scalar(inner) => inner.clone(),
                _ => target.clone(),
            };
            if matches!(resolved.view(), ValueView::Hash(_) | ValueView::Array(..))
                || crate::runtime::quanthash_elem_ref::is_mutable_quanthash(&resolved)
            {
                let (keys, vals): (Vec<Value>, Vec<Value>) = match idx.view() {
                    ValueView::Junction { values, .. } => {
                        // A scalar RHS is assigned to every junction key; a
                        // junction RHS pairs element-wise.
                        let vals = match val.view() {
                            ValueView::Junction { values: jv, .. } => jv.as_ref().clone(),
                            _ => vec![val.clone(); values.len()],
                        };
                        (values.as_ref().clone(), vals)
                    }
                    ValueView::Array(keys, ..) => {
                        let mut flat = Vec::with_capacity(keys.len());
                        flatten_slice_keys(keys.items(), is_positional, &mut flat);
                        let vals = self.slice_source_values(&val, flat.len().max(1))?;
                        (flat, vals)
                    }
                    _ => unreachable!(),
                };
                return self.store_each_key(code, &resolved, keys, vals, is_positional);
            }
        }

        match target.view() {
            ValueView::Hash(arc) => {
                // Check for callframe .my hash with depth marker
                if let Some(ValueView::Int(depth)) = arc.get("__callframe_depth").map(Value::view) {
                    let depth = depth as usize;
                    // Strip sigil from key to get bare variable name
                    let bare_name =
                        if key.starts_with('$') || key.starts_with('@') || key.starts_with('%') {
                            &key[1..]
                        } else {
                            &key
                        };
                    loan_env!(self, set_callframe_var(bare_name, depth, val.clone()))?;
                    self.stack.push(val);
                    return Ok(());
                }
                let idx = if let Some(constraint) = arc.key_type.clone() {
                    loan_env!(self, prepare_object_hash_key(&constraint, idx.clone()))?
                } else {
                    idx.clone()
                };
                let val = if bind_cell.is_none() {
                    self.checked_computed_element(arc.value_type.as_deref(), Some(&target), val)?
                } else {
                    val
                };
                // Interior mutation: write into the hash via raw pointer
                // so the change is visible to all holders of the same Arc.
                // In bind mode, store the shared cell at the key; otherwise the
                // plain value.
                let stored = match &bind_cell {
                    Some((_, cell)) => Value::container_ref(cell.clone()),
                    None => val.clone(),
                };
                // An object hash (`%.u{Str:D}`) is `.WHICH`-keyed and records the
                // key object in `original_keys`. A raw stringified key here landed
                // beside the `.WHICH`-keyed entry the named store writes, so a
                // write through an alias and one through the accessor diverged.
                let which = arc.key_type.is_some().then(|| self.which_key(&idx));
                // Other threads stay out while the map is changed; the value it
                // held is let go of afterwards (#26033).
                let structure =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, &target);
                // SAFETY: aliased in-place mutation of a shared hash so the change
                // is visible to all holders of the same Arc; see `gc_contents_mut`.
                let hd = unsafe { crate::value::gc_contents_mut(&arc) };
                let displaced = if let Some(which) = which {
                    hd.original_keys
                        .get_or_insert_with(ValueMap::default)
                        .insert(which.clone(), object_hash_key_value(&idx));
                    Value::hash_replace_through_str(&mut hd.map, &which, stored)
                } else {
                    Value::hash_replace_through_str(&mut hd.map, &key, stored)
                };
                drop(structure);
                drop(displaced);
                // For a fresh-cell bind, write the cell back to the source var
                // so both sides alias the same container.
                if let Some((Some(src), cell)) = &bind_cell {
                    let cell_val = Value::container_ref(cell.clone());
                    self.set_env_with_main_alias(src, cell_val.clone());
                    self.update_local_if_exists(code, src, &cell_val);
                }
                self.stack.push(val);
            }
            ValueView::Array(arc, kind) => {
                // Interior mutation: write into the array via raw pointer
                // so the change is visible to all holders of the same Arc.
                let mut val = val;
                refuse_key_before_start(&key)?;
                if let Ok(i) = key.parse::<usize>() {
                    if bind_cell.is_none() && bind_source.is_none() {
                        val = self.checked_computed_element(
                            arc.value_type.as_deref(),
                            Some(&target),
                            val,
                        )?;
                    }
                    // Other threads stay out while the array is changed.
                    let structure = crate::value::container_lock::ContainerStructGuard::acquire_for(
                        None, &target,
                    );
                    // SAFETY: aliased in-place mutation of a shared array so the
                    // change is visible to all holders of the same Arc; see
                    // `gc_contents_mut`.
                    let data = unsafe { crate::value::gc_contents_mut(&arc) };
                    let fill = data.gap_fill(Value::package(crate::symbol::wk::any()));
                    Self::autoviv_grow(data, i + 1, fill)?;
                    // What the store replaces is let go after the lock.
                    let displaced = data.items().get(i).cloned();
                    match &bind_cell {
                        // Bind mode installs the shared cell at the element;
                        // the same cell is written back to the source var
                        // below so both sides alias.
                        Some((_, cell)) => data.bind_elem_cell(i, cell.clone()),
                        // An element source (`:= @b[j]`) not promoted to a
                        // cell installs the payload directly (rare; left to a
                        // later slice). A bind is not a store: a bound `Nil`
                        // stays, so this is a raw slot write.
                        None if bind_source.is_some() => {
                            data.replace_elem_raw(i, val.clone());
                        }
                        None => {
                            // Write THROUGH an existing `:=`-bound cell so an
                            // assignment reached via a stack target (e.g.
                            // `get()<subkey>[1] = …`) updates the shared cell
                            // instead of clobbering it (nested.t 11-12); any
                            // other element takes a store, with the `Nil` decay.
                            let stored = match arc.value_type.as_deref() {
                                Some(ty) => Self::wrap_native_int_by_constraint(ty, val.clone())?,
                                None => val.clone(),
                            };
                            data.assign_elem(i, stored, kind, |t| {
                                self.nominal_element_type_object(t)
                            })
                            .map_err(|native| {
                                native.into_error(crate::value::NativeNilStoreOp::Element(i as i64))
                            })?;
                        }
                    }
                    drop(structure);
                    drop(displaced);
                    // For a fresh-cell bind, write the cell back to the source var.
                    if let Some((Some(src), cell)) = &bind_cell {
                        let cell_val = Value::container_ref(cell.clone());
                        self.set_env_with_main_alias(src, cell_val.clone());
                        self.update_local_if_exists(code, src, &cell_val);
                    }
                }
                let result = if idx_is_single_element {
                    Self::itemize_value(val)
                } else {
                    val
                };
                self.stack.push(result);
            }
            ValueView::HashEntryRef { .. } => {
                // Resolve the HashEntryRef and assign into the resolved
                // container, vivifying a missing entry into the container the
                // subscript asks for: an `is rw` routine handing back an
                // absent element (`sub f() is rw { %h<k> }; f()[0] = 1`)
                // creates `%h<k>` as an Array, as in rakudo.
                let resolved = crate::vm::vm_lvalue_object_subscript::lvalue_object_step_container(
                    &target,
                    is_positional,
                )
                .unwrap_or_else(|| target.hash_entry_read());
                self.stack.push(resolved);
                self.stack.push(idx);
                self.stack.push(val);
                return self.exec_index_assign_generic_op(code, is_positional);
            }
            // ADR-0067 slice 4: a stack-computed target that is a `ContainerRef`
            // LOCATION — what an `is rw` routine hands back, reached by the
            // explicit accessor spelling `$q.AT-KEY("foo")[0] = 99`. Descend to
            // the container the cell holds (vivifying one when the cell is still
            // an empty hole), exactly as the `HashEntryRef` arm above resolves a
            // deferred entry, instead of dropping the write in the catch-all.
            ValueView::ContainerRef(_) => {
                let resolved = crate::vm::vm_lvalue_object_subscript::lvalue_object_step_container(
                    &target,
                    is_positional,
                )
                .unwrap_or_else(|| target.deref_container());
                self.stack.push(resolved);
                self.stack.push(idx);
                self.stack.push(val);
                return self.exec_index_assign_generic_op(code, is_positional);
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if is_stash_class_name(class_name.as_str()) => {
                let package = attributes
                    .as_map()
                    .get("name")
                    .map(|v| v.to_string_value())
                    .unwrap_or_default();
                if !package.is_empty() {
                    if key.starts_with(['$', '@', '%', '&']) {
                        let pkg = Symbol::intern(package.trim_end_matches("::"));
                        let fq = if crate::qualified::is_global_package(pkg) {
                            key.clone()
                        } else {
                            crate::qualified::qualified(pkg, Symbol::intern(&key))
                                .as_str()
                                .to_string()
                        };
                        self.env_mut().insert(fq, val.clone());
                    } else {
                        // An unsigiled key (`Pkg::{$k} = v`) is the stash entry
                        // `k` itself, as `bind_stash_key` installs it: kept in
                        // the `our` store too so another frame (a sub, a
                        // method) reads it. It is not also a `$k` scalar
                        // (`Foo.WHO.keys` is `(k)`, #15965).
                        let pkg = Self::normalize_stash_package(&package);
                        let qualified = Self::qualify_stash_name(&pkg, &key);
                        self.lexicals
                            .our_table_mark_term(Symbol::intern(&qualified), true);
                        self.env_mut().insert(qualified.clone(), val.clone());
                        self.set_our_var(qualified, val.clone());
                    }
                }
                self.stack.push(val);
            }
            // An `is Hash`/`is Map` subclass instance reached via a
            // STACK-COMPUTED target (`$obj.method.attr<key> = val` — a method
            // call chain, not a named variable, so `IndexAssignExprNamed`'s
            // dedicated `__mutsu_hash_storage` block above never sees this
            // site). Mutate the backing storage IN PLACE through the shared
            // attribute cell (mirrors the `ValueView::Hash` arm's
            // `gc_contents_mut` aliasing above, one level deeper): `target`
            // here shares the SAME `Gc<InstanceAttrs>` identity as whatever
            // attribute this value came from (a plain object-typed accessor
            // does not copy), so this needs no name to write back through —
            // unlike the named-variable path, which writes into `self.env`.
            // Without this arm the write silently vanished into the
            // catch-all below (`Template::Mustache`'s `Logger.routines` is a
            // real-world instance of exactly this shape:
            // `$m.logger.routines<Warn> = &die`).
            ValueView::Instance { attributes, .. }
                if attributes.contains_key(crate::symbol::wk::hash_storage()) =>
            {
                let stored = match &bind_cell {
                    Some((_, cell)) => Value::container_ref(cell.clone()),
                    None => val.clone(),
                };
                attributes.with_attr_mut("__mutsu_hash_storage", |storage| {
                    storage.with_hash_mut(|gc| {
                        Value::hash_insert_through(
                            &mut crate::value::gc_data_mut(gc).map,
                            key.clone(),
                            stored,
                        );
                    });
                });
                if let Some((Some(src), cell)) = &bind_cell {
                    let cell_val = Value::container_ref(cell.clone());
                    self.set_env_with_main_alias(src, cell_val.clone());
                    self.update_local_if_exists(code, src, &cell_val);
                }
                self.stack.push(val);
            }
            // The Positional twin of the Associative arm just above: an
            // `is Array`/`is List` subclass instance reached via a
            // STACK-COMPUTED target (`$obj.method.attr[i] = val`). Found
            // (pre-existing, not introduced by the Hash delegation work
            // above) while triaging the Associative regression; fixed the
            // same way for the same reason — same in-place-through-the-
            // shared-cell rationale.
            ValueView::Instance { attributes, .. }
                if attributes.contains_key(crate::symbol::wk::array_storage()) =>
            {
                refuse_key_before_start(&key)?;
                if let Ok(i) = key.parse::<usize>() {
                    let mut refused = None;
                    attributes.with_attr_mut("__mutsu_array_storage", |storage| {
                        Self::with_array_storage_mut(storage, |items| {
                            if i >= items.items().len() {
                                items.resize(i + 1, Value::package(crate::symbol::wk::any()));
                            }
                            match &bind_cell {
                                Some((_, cell)) => items.bind_elem_cell(i, cell.clone()),
                                None => {
                                    refused = items
                                        .assign_elem(
                                            i,
                                            val.clone(),
                                            crate::value::ArrayKind::Array,
                                            |t| self.nominal_element_type_object(t),
                                        )
                                        .err();
                                }
                            }
                        });
                    });
                    if let Some(native) = refused {
                        return Err(
                            native.into_error(crate::value::NativeNilStoreOp::Element(i as i64))
                        );
                    }
                    if let Some((Some(src), cell)) = &bind_cell {
                        let cell_val = Value::container_ref(cell.clone());
                        self.set_env_with_main_alias(src, cell_val.clone());
                        self.update_local_if_exists(code, src, &cell_val);
                    }
                }
                let result = if idx_is_single_element {
                    Self::itemize_value(val)
                } else {
                    val
                };
                self.stack.push(result);
            }
            // A `Set`/`Bag`/`Mix` reached through an expression
            // (`$attr.get_value($o){$k}++`, `f(){$k} = True`): the store goes
            // through its `ASSIGN-KEY`, which mutates the shared node in place
            // and refuses an immutable one with `X::Assignment::RO`.
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) if !was_bind => {
                let key_value = match idx.view() {
                    ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
                    _ => idx.clone(),
                };
                let stored = self.try_compiled_method_or_interpret(
                    target.clone(),
                    "ASSIGN-KEY",
                    vec![key_value, val],
                )?;
                self.stack.push(stored);
            }
            _ => {
                // A `:=` bind of a positional/associative element requires a
                // bindable container (Array/Hash) as the target. Binding into a
                // type object (`(List)[0] := 1`, `(Int)[0] := 1`) or any other
                // non-container value has no slot to bind and must throw X::Bind
                // (Raku's own message here is the BIND-POS type-object error, but
                // roast asserts X::Bind — S32-exceptions/misc.t). Without this the
                // bind silently succeeded.
                if was_bind {
                    return Err(RuntimeError::typed(
                        "X::Bind",
                        [("target".to_string(), Value::str(target.to_string_value()))]
                            .into_iter()
                            .collect(),
                    ));
                }
                self.stack.push(val);
            }
        }
        Ok(())
    }
}

/// Record the original object key when a non-string value is used as a
/// QuantHash (Set/Bag/Mix) subscript (`$sh{1001} = 42`). Set/Bag/Mix store
/// their keys stringified; the `original_keys` side table lets `.keys`/
/// `.raku` recover the object (`1001`, an Int) rather than the string.
fn record_quanthash_object_key(original_keys: &mut Option<ValueMap>, key: &str, idx: &Value) {
    if matches!(idx.view(), ValueView::Str(_)) {
        return;
    }
    original_keys
        .get_or_insert_with(ValueMap::default)
        .insert(key.to_string(), idx.clone());
}

/// The key value an OBJECT HASH records for `.keys` / `.kv` / `.pairs` /
/// `.raku` to hand back.
///
/// The subscript paths deliberately normalize an itemized index to a
/// `Scalar` wrapper -- that is the one shape the slice machinery does not
/// read as a list, and it is what makes read / assign / `:exists` /
/// `:delete` agree on one key. The wrapper is the right TRANSPORT, but raku
/// decontainerizes the key before storing it, so `%h{$(1, 2)} = 5` then
/// reports its key as `(1, 2)`, not `$(1, 2)`.
///
/// Unwrapping only the RECORDED value is safe for the round-trip: the
/// `.WHICH` string the entry is filed under is still computed from the
/// index as given, so a later `%h{$t}` finds the same entry.
pub(crate) fn object_hash_key_value(idx: &Value) -> Value {
    // `deref_container` first: the index arrives as the variable's own
    // `ContainerRef` cell when the key was written as `%h{$t}`, and
    // `deitemize_element` looks through a `Scalar`/itemized-kind wrapper,
    // not through a container.
    // Applied twice: the index can arrive as a `Scalar` wrapper around the
    // variable's own `ContainerRef` cell (`%h{$t}`), and `deref_container`
    // looks through the cell while `deitemize_element` looks through the
    // `Scalar`/itemized-kind wrapper -- neither looks through the other.
    let once = idx.clone().deref_container().deitemize_element();
    once.deref_container().deitemize_element()
}

/// Record `key` as the key object of the entry the object hash `hash` files
/// under `which`, for a store that writes the entry itself in place.
// Cost: O(n) expected, n = length of `which`.
pub(crate) fn note_object_key(
    hash: &crate::gc::Gc<crate::value::HashData>,
    which: &str,
    key: &Value,
) {
    // SAFETY: aliased in-place mutation of a shared hash, so that every holder
    // sees the entry; no borrow of its map is live here.
    let data = unsafe { crate::value::gc_contents_mut(hash) };
    data.original_keys
        .get_or_insert_with(ValueMap::default)
        .insert(which.to_string(), object_hash_key_value(key));
}

/// Drop an original-object key when its QuantHash element is removed.
fn forget_quanthash_object_key(original_keys: &mut Option<ValueMap>, key: &str) {
    if let Some(ok) = original_keys.as_mut() {
        ok.remove(key);
    }
}

/// The `X::Assignment::RO` a chained subscript store raises when it reaches
/// one of a `List`/`ItemList`'s bare elements (#7556 C2), built from the
/// container the store is refusing.
///
/// It takes the backing node and kind rather than a `Value` so that the two
/// call sites can build it from *inside* their `with_array_mut` closure.
/// Both used to compute `value_type_name` and `gist_value` on the line
/// ABOVE the closure -- not because the message was wanted there, but to
/// dodge the mutable borrow the closure takes out. That made **every**
/// chained store pay for an error that fires essentially never:
/// `gist_value` renders each element of the addressed container and joins
/// them, so `@grid[$i][$j] = $v` over eight-element rows cost one
/// `gist_value`, eight `to_string_value` calls and the joined `String` per
/// store -- measured at 20,000 `gist_value` calls for 20,000 stores in
/// `benchmarks/bench-index-store.raku`
/// ([#8069](https://github.com/tokuhirom/mutsu/issues/8069)).
///
/// Reconstructing the `Value` here is exact rather than approximate: an
/// `Array` value *is* the `(Gc<ArrayData>, ArrayKind)` pair, `value_type_name`
/// reads only the kind, and `gist_value` reads only the node -- so the
/// message is byte-identical to the eager one, and is now built only on the
/// branch that returns it.
pub(crate) fn immutable_list_refusal(
    items: &crate::gc::Gc<crate::value::ArrayData>,
    kind: crate::value::ArrayKind,
    index: usize,
) -> RuntimeError {
    let held = items
        .items()
        .get(index)
        .map_or(Value::NIL, Value::deref_container);
    let refused = Value::array_with_kind(items.clone(), kind);
    RuntimeError::assignment_ro_typename(
        crate::runtime::utils::value_type_name(&refused),
        &crate::runtime::utils::gist_value(&refused),
    )
    .refusing(held)
}

/// Largest leaf index in a NON-lazy-origin key tree, used to autoviv-resize
/// the container before assigning. A lazy-origin nested list must NOT grow
/// the array — it is bounded by the container's *current* length instead
/// (`assign_slice_key_tree` below), matching the read-side rule.
fn slice_key_tree_max_index(key: &SliceKeyTree) -> Option<usize> {
    match key {
        SliceKeyTree::Leaf(v) => crate::vm::vm_var_multidim_helpers::index_to_usize(v),
        SliceKeyTree::Nested(children, lazy_origin) => children
            .iter()
            .filter_map(|c| {
                // A leaf living DIRECTLY under a lazy-origin nested list is
                // bounded rather than extended (see doc comment above). A
                // nested sub-tree still recurses on its own rules even when
                // its parent is lazy-origin (`@a[lazy 1,2,(4,5)]`'s `(4,5)`
                // is a plain sublist and DOES extend the array).
                if *lazy_origin && matches!(c, SliceKeyTree::Leaf(_)) {
                    None
                } else {
                    slice_key_tree_max_index(c)
                }
            })
            .max(),
    }
}

/// Recursively distribute `vals` across a (possibly nested) nested slice
/// key tree, writing each leaf through `assign_array_multidim`. Pure
/// side-effecting write pass — see `read_slice_key_tree` for building the
/// returned rvalue, which must be a SEPARATE post-write read: a duplicate
/// index appearing twice in the same key tree (`@a[lazy 1,2,(4,5),4,5]`)
/// overwrites an earlier write, and Raku's assignment result reflects the
/// FINAL value at each position, not the value seen at write time.
///
/// `boundary_len` is the container's length *before* this slice-assign
/// began (captured once by the caller, ahead of any autoviv-resize) — a
/// FIXED snapshot, not re-read per node. Raku's lazy-origin stop-at-
/// boundary check is against that original length even after a sibling
/// plain nested sublist has already grown the array earlier in the same
/// operation (`@a[lazy 1,2,(4,5),4,5]`'s trailing `4,5` must still stop
/// at the pre-assignment length 5, not the length-6 the `(4,5)` sibling
/// just grew it to).
fn assign_slice_key_tree(
    container: &mut Value,
    key: &SliceKeyTree,
    boundary_len: usize,
    bind_mode: bool,
    vals: &mut std::vec::IntoIter<Value>,
    marks: &mut Vec<String>,
) -> Result<(), RuntimeError> {
    match key {
        SliceKeyTree::Leaf(k) => {
            let v = vals.next().unwrap_or(Value::NIL);
            if bind_mode {
                crate::vm::vm_var_multidim_helpers::bind_array_multidim(
                    container,
                    std::slice::from_ref(k),
                    Value::bound_element(v),
                )?;
            } else {
                crate::vm::vm_var_multidim_helpers::assign_array_multidim(
                    container,
                    std::slice::from_ref(k),
                    v,
                )?;
            }
            marks.push(crate::vm::vm_var_index_tracking::encode_element_index(k));
            Ok(())
        }
        SliceKeyTree::Nested(children, lazy_origin) => {
            for child in children {
                if *lazy_origin
                    && let SliceKeyTree::Leaf(k) = child
                    && let Some(i) = crate::vm::vm_var_multidim_helpers::index_to_usize(k)
                    && i >= boundary_len
                {
                    break;
                }
                assign_slice_key_tree(container, child, boundary_len, bind_mode, vals, marks)?;
            }
            Ok(())
        }
    }
}

/// Build the nested rvalue of a slice assignment by reading the container
/// back AFTER all writes (`assign_slice_key_tree`) — see its doc comment
/// for why this must be a separate post-write pass.
fn read_slice_key_tree(container: &Value, key: &SliceKeyTree, boundary_len: usize) -> Value {
    match key {
        SliceKeyTree::Leaf(k) => crate::vm::vm_var_multidim_helpers::index_to_usize(k)
            .and_then(|i| match container.view() {
                ValueView::Array(items, ..) => items.get(i).cloned(),
                _ => None,
            })
            .unwrap_or(Value::NIL),
        SliceKeyTree::Nested(children, lazy_origin) => {
            let mut out = Vec::with_capacity(children.len());
            for child in children {
                if *lazy_origin
                    && let SliceKeyTree::Leaf(k) = child
                    && let Some(i) = crate::vm::vm_var_multidim_helpers::index_to_usize(k)
                    && i >= boundary_len
                {
                    break;
                }
                out.push(read_slice_key_tree(container, child, boundary_len));
            }
            Value::array(out)
        }
    }
}

/// Max index across ALL leaves of the key tree (unlike
/// `slice_key_tree_max_index`, a lazy-origin direct leaf is NOT skipped).
/// Used by the bind (`:=`) path, which writes every index (no boundary
/// truncation) and so must grow the array to cover the largest one.
fn slice_key_tree_max_index_all(key: &SliceKeyTree) -> Option<usize> {
    match key {
        SliceKeyTree::Leaf(v) => crate::vm::vm_var_multidim_helpers::index_to_usize(v),
        SliceKeyTree::Nested(children, _) => children
            .iter()
            .filter_map(slice_key_tree_max_index_all)
            .max(),
    }
}

/// Bind (`:=`) variant of `assign_slice_key_tree`: consume `vals` across the
/// (possibly nested) key tree in index-list order, write each leaf, and
/// build the returned rvalue directly from the *write-time* values rather
/// than a post-write re-read. Two differences from assignment:
///   - a lazy-origin nested list is NOT truncated at the container boundary;
///     every index in the tree is written (extending the array as needed);
///   - the returned value at each position is the value bound there, so a
///     later duplicate index (`@a[lazy 1,2,(4,5),4,5]`) overwrites the
///     earlier write in the container while the return tree still shows each
///     position's own write-time value (roast S09-subscript/slice.t #54-55).
fn bind_slice_key_tree(
    container: &mut Value,
    key: &SliceKeyTree,
    vals: &mut std::vec::IntoIter<Value>,
    marks: &mut Vec<String>,
) -> Result<Value, RuntimeError> {
    match key {
        SliceKeyTree::Leaf(k) => {
            let v = vals.next().unwrap_or(Value::NIL);
            crate::vm::vm_var_multidim_helpers::bind_array_multidim(
                container,
                std::slice::from_ref(k),
                Value::bound_element(v.clone()),
            )?;
            marks.push(crate::vm::vm_var_index_tracking::encode_element_index(k));
            Ok(v)
        }
        SliceKeyTree::Nested(children, _lazy_origin) => {
            let mut out = Vec::with_capacity(children.len());
            for child in children {
                out.push(bind_slice_key_tree(container, child, vals, marks)?);
            }
            Ok(Value::array(out))
        }
    }
}

/// Whether `value`, the end point of a range, is a number other than `Inf` and
/// `NaN`, or a numeric string (`<1>`).
// Cost: O(1), or O(l) for a string of length l.
fn is_finite_number(value: &Value) -> bool {
    match value.view() {
        ValueView::Num(n) => n.is_finite(),
        ValueView::Rat(_, d) | ValueView::FatRat(_, d) => d != 0,
        ValueView::Str(text) => {
            crate::runtime::str_numeric::parse_raku_str_to_numeric(&text).is_some()
        }
        ValueView::Whatever => false,
        _ => value.is_numeric(),
    }
}

/// The positions a `[ ]` subscript that is a finite range of numbers names, as
/// a List. `None` for any other subscript.
// Cost: O(n), n = range length.
pub(super) fn finite_int_range_as_list(idx: &Value) -> Option<Value> {
    let items: Vec<Value> = match idx.view() {
        ValueView::Range(a, b) if b != i64::MAX => (a..=b).map(Value::int).collect(),
        ValueView::RangeExcl(a, b) if b != i64::MAX => (a..b).map(Value::int).collect(),
        ValueView::RangeExclStart(a, b) if b != i64::MAX => ((a + 1)..=b).map(Value::int).collect(),
        ValueView::RangeExclBoth(a, b) if b != i64::MAX => ((a + 1)..b).map(Value::int).collect(),
        // `<1>..2`, `1.5..3`: each element names the position its `Int` does.
        ValueView::GenericRange { start, end, .. }
            if is_finite_number(start) && is_finite_number(end)
                || crate::vm::vm_positional_index_key::is_date(start)
                    && crate::vm::vm_positional_index_key::is_date(end) =>
        {
            crate::runtime::utils::value_to_list(idx)
                .into_iter()
                .map(crate::vm::vm_positional_index_key::positional_index_as_int)
                .collect()
        }
        _ => return None,
    };
    Some(Value::array_with_kind(
        crate::gc::Gc::new(crate::value::ArrayData::new(items)),
        crate::value::ArrayKind::List,
    ))
}

/// If `target` is a Buf/Blob-shaped Instance, write `val` at `pos` through
/// its shared element-storage attribute cell and return `true`. `false`
/// (no write attempted) for anything else, or for a non-numeric `pos`.
/// Used by both nested-index-assign arms (array-outer and the
/// `:=`-cell-descending helper below) so a Buf sitting behind a second
/// subscript (`@a[0][1] = v`, `%h<k>[1] = v`, or a bound cell to either)
/// is written into rather than silently no-op'd or clobbered by the
/// generic Array/Hash fallback, which doesn't recognize an Instance as an
/// existing container.
fn write_buf_element_if_buf_instance(
    target: &Value,
    pos: &str,
    val: Value,
) -> Result<bool, RuntimeError> {
    let ValueView::Instance {
        attributes,
        class_name,
        ..
    } = target.view()
    else {
        return Ok(false);
    };
    if !crate::runtime::utils::is_native_elems_class(class_name.as_str())
        || !crate::value::value_buf::has_buf_elems(&attributes)
    {
        return Ok(false);
    }
    // A Blob is immutable however it is reached (`$m<k>[0] = 9` on a Map
    // of Blobs), as the direct `$blob[0] = 9` store refuses it.
    if crate::runtime::utils::is_blob_like_class(class_name.as_str()) {
        return Err(crate::runtime::buf_elements::blob_store_refusal(
            &attributes,
            pos.parse().ok(),
        ));
    }
    let Ok(pos) = pos.parse::<usize>() else {
        return Ok(true);
    };
    if let Some(refusal) =
        crate::runtime::native_pos_ref::buf_element_refusal(class_name.as_str(), &val)
    {
        return Err(refusal);
    }
    crate::vm::vm_plain_value_element_store::store_buf_elem(&attributes, pos, &val)?;
    Ok(true)
}

/// Replace `aggregate`'s contents with `val`, the way rakudo's `.STORE`
/// does for the `Array`/`Hash` an associative subscript on a `Pair` reaches
/// (see [`Interpreter::pair_subscript_aggregate`]). The node is mutated in
/// place so the holding `Pair` — which cannot be replaced — sees it.
///
/// The `self`-free twin of
/// [`Interpreter::store_into_aggregate_lvalue`](crate::runtime::Interpreter::store_into_aggregate_lvalue):
/// several of the callers are inside a container borrow and cannot reach
/// `&mut self`. It coerces with the same free functions the `&mut self`
/// form ends up in for everything but a user object.
pub(crate) fn store_into_pair_aggregate(aggregate: &Value, val: Value) -> bool {
    let coerced = match aggregate.view() {
        ValueView::Array(..) => crate::runtime::utils::coerce_to_array(val),
        ValueView::Hash(_) => crate::runtime::utils::coerce_to_hash(val),
        _ => return false,
    };
    aggregate.replace_container_contents(&coerced)
}

/// What the elements of a chained store's root variable are.
#[derive(Clone, Copy)]
enum ElementHolder {
    /// An `Array`'s or `Hash`'s: containers of their own.
    Containers,
    /// A `List`'s or `Map`'s: the values themselves, unless one was bound.
    BareValues,
    /// A `Bag`'s, `Mix`'s or `Set`'s weights.
    Weights,
}

impl ElementHolder {
    // Cost: O(1).
    fn of(root: &Value) -> Self {
        use crate::value::ArrayKind;
        root.with_deref(|root| match root.view() {
            ValueView::Array(_, ArrayKind::List | ArrayKind::ItemList) => Self::BareValues,
            ValueView::Hash(_) if root.is_immutable_map() => Self::BareValues,
            ValueView::Bag(..) | ValueView::Mix(..) | ValueView::Set(..) => Self::Weights,
            _ => Self::Containers,
        })
    }
}

/// What a positional store at `key` into `slot`, an element holding a
/// defined bare scalar, does: rakudo's `Any.ASSIGN-POS` stores through
/// `AT-POS`, and a defined scalar's `AT-POS(0)` is its own container. So
/// index 0 replaces the element (`Some(Ok(()))`) and any other integer
/// index is out of range `0..0`. `None` when `slot` is not such a scalar
/// or the store is not an integer-positional one (#18952).
// Cost: O(k), k = length of `key`.
pub(crate) fn scalar_slot_position(
    slot: &Value,
    positional: bool,
    key: &str,
) -> Option<Result<(), RuntimeError>> {
    if !positional
        || !(is_bare_scalar(slot)
            || matches!(slot.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
        || !crate::runtime::types::value_is_defined(slot)
    {
        return None;
    }
    match key.parse::<i64>().ok()? {
        0 => Some(Ok(())),
        i => Some(Err(RuntimeError::out_of_range(
            "Index",
            Value::int(i),
            "0..0",
        ))),
    }
}

/// Whether `value` is an Associative container that is not Positional.
// Cost: O(1).
fn is_keyed_container(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Hash(_) | ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
    )
}

/// Whether `value` is a scalar numeric or string value, which does neither
/// subscript protocol.
// Cost: O(1).
pub(crate) fn is_bare_scalar(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
            | ValueView::Complex(..)
    )
}

/// Refuses a store to `root<index><key>` where `root` is a set, a bag or a mix:
/// its weight is a plain value, which takes no key.
// Cost: O(1) expected.
fn refuse_key_of_weight(root: &Value, index: &Value) -> Result<(), RuntimeError> {
    let held = root.deref_container();
    let held = held.descalarize();
    if !matches!(
        held.view(),
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
    ) {
        return Ok(());
    }
    let weight = crate::runtime::quanthash_elem_ref::weight_of(held, index);
    Err(RuntimeError::new(format!(
        "Type {} does not support associative indexing.",
        crate::runtime::utils::value_type_name(&weight)
    )))
}

/// [`crate::vm::vm_var_assign_index_named::subscript_descent_refusal_at`] with the key the next
/// subscript addresses known, so a `Pair` slot can name the value the store
/// would have had to modify (see the `Pair` arm below).
pub(crate) fn subscript_descent_refusal_at(
    slot: &Value,
    outer_positional: bool,
    next_key: Option<&str>,
) -> Option<RuntimeError> {
    // A slot bound to a bare value (`@a.BIND-POS(0, 3)`) is not a container to
    // vivify in: its value decides, and an undefined one refuses.
    if let ValueView::ContainerRef(cell) = slot.view()
        && cell.is_readonly()
    {
        let held = cell.load();
        return match held.view() {
            ValueView::Package(name) => {
                Some(RuntimeError::assignment_ro_type_object(name.as_str()))
            }
            _ => subscript_descent_refusal_at(&held, outer_positional, next_key),
        };
    }
    // An itemized value (a `Range` stored as an element): the value decides.
    if let ValueView::Scalar(held) = slot.view() {
        return subscript_descent_refusal_at(held, outer_positional, next_key);
    }
    if let Some(err) =
        crate::runtime::Interpreter::pair_subscript_store_refusal(slot, outer_positional, next_key)
    {
        return Some(err);
    }
    // A `Pair` holding a real container IS descendable through that
    // container; the type-based arm below does not know the shape and would
    // answer "Type Pair does not support associative indexing".
    if !outer_positional
        && crate::runtime::Interpreter::pair_subscript_aggregate(slot, next_key).is_some()
    {
        return None;
    }
    let view = slot.view();
    let descendable = matches!(
        view,
        // A Positional/Associative container, or a `:=`-bound cell holding
        // one: the store writes through it. Every `ArrayKind` counts —
        // see the `List` paragraph in the doc comment.
        ValueView::Array(..) | ValueView::Hash(..)
            | ValueView::ContainerRef(..)
            | ValueView::ContainerView(..)
            | ValueView::Scalar(..)
            | ValueView::Proxy { .. }
            // An object owns its element storage (a `Buf`, or a user class
            // with its own `AT-POS`/`AT-KEY`); the arms above hand the
            // store to it rather than clobbering it.
            | ValueView::Instance { .. }
            | ValueView::BufStorage(..)
            | ValueView::CustomTypeInstance(..)
            | ValueView::Mixin(..)
            // Reifiable sequences: see the TODO above.
            | ValueView::Seq(..)
            | ValueView::HyperSeq(..)
            | ValueView::RaceSeq(..)
            | ValueView::Slip(..)
            | ValueView::LazyList(..)
            | ValueView::LazyThunk(..)
            | ValueView::HashEntryRef { .. }
            // Undefined: an absent slot, `Nil`, or a type object. This is
            // the only shape that really autovivifies.
            | ValueView::Nil
            | ValueView::Package(..)
    );
    if descendable {
        return None;
    }
    let type_name = crate::runtime::utils::got_type_name(slot);
    Some(if outer_positional {
        // Rakudo renders the offending value with `.gist`, which is what
        // makes a `List` read `(1 2)` and a `Set` read `Set(1 2)` rather
        // than as their space-joined string coercion.
        RuntimeError::assignment_ro_typename(&type_name, &crate::runtime::utils::gist_value(slot))
    } else {
        // `X::AdHoc`, the class rakudo's `Any.AT-KEY` raises.
        RuntimeError::new(format!(
            "Type {} does not support associative indexing.",
            type_name
        ))
    })
}

/// Grow `arr` so index `idx` exists, and record that `idx` was written, so
/// `:exists` on a sibling slot the write never touched still answers
/// `False`.
///
/// `ArrayData::initialized` is `None` for a bulk-constructed array ("no
/// gaps") and `Some(set)` for one that tracks them (ADR-0049 §1.6). Growing
/// an untracked array turns the freshly-appended tail into gaps, so the
/// pre-existing prefix has to be marked explicitly at that moment or it
/// would be swallowed by the same set. A write that does NOT grow the array
/// leaves an untracked array untracked: seeding a set there would declare
/// every other slot a hole.
///
/// The `;`-separated multidim path got this treatment in
/// `news/2026-08/multidim-exists-adverb-canonical-hole-predicate.md`; the
/// chained-bracket form (`@a[i][j] = v`) is compiled to an entirely
/// different opcode and never ran any of those sites, so `@a[0][1] = 5`
/// left `@a[0][0]:exists` answering `True`.
/// The nominal type object a `Nil` stored into a typed nested row decays
/// to, for a store made while the descent holds the interpreter borrowed.
/// The statement's `Nil` decay already ran with the declaration's default,
/// so only a typed row reached with a `Nil` left over asks for this.
// TODO: resolve through `Interpreter::nominal_element_type_object` (type
// captures, `constant` aliases, coercion types) once the descent no longer
// holds `self` borrowed; the bare constraint name is right for a plain
// nominal type only.
// Cost: O(n), n = constraint length.
fn row_nominal_fallback(constraint: &str) -> Value {
    Value::package(crate::symbol::Symbol::intern(
        crate::type_smiley::strip_type_smiley(constraint),
    ))
}

pub(crate) fn assign_into_nested_container(
    target: &mut Value,
    outer_key: &str,
    val: Value,
) -> Result<(), RuntimeError> {
    assign_into_nested_container_keyed(target, outer_key, None, val)
}

/// [`assign_into_nested_container`] for a subscript key that is an
/// object: when the container written to is an object hash (it carries a
/// `key_type`), the entry is stored under the key's `.WHICH` and the key
/// object is recorded in `original_keys`, as the single-level store does.
/// `key_object` is `None` for a key that is only a string.
// Cost: O(1) plus the key's `.WHICH`.
pub(crate) fn assign_into_nested_container_keyed(
    target: &mut Value,
    outer_key: &str,
    key_object: Option<&Value>,
    val: Value,
) -> Result<(), RuntimeError> {
    if let ValueView::ContainerRef(cell) = target.view() {
        let cell = cell.clone();
        let mut guard = cell.lock().unwrap();
        assign_into_nested_container_keyed(&mut guard, outer_key, key_object, val)?;
    } else if target.is_immutable_map() {
        // A Map reached through a chained subscript (`$m<a><b> = v`, where
        // `$m<a>` is a Map) is as immutable as one addressed directly.
        crate::vm::vm_map_entry_store::store_into_untyped_map_entry(
            target,
            &Value::str(outer_key.to_string()),
            &val,
        )?;
    } else if let Some(aggregate) =
        crate::runtime::Interpreter::pair_subscript_aggregate(target, Some(outer_key))
    {
        // `%h<x><y> = v` where `%h<x>` is the Pair `y => [...]`. The
        // subscript addresses the Pair's value, which is a real container,
        // so this is a STORE into it — not an element store, and not the
        // clobber-with-a-fresh-Hash the fallthrough below would do.
        store_into_pair_aggregate(&aggregate, val);
    } else if let Some(stored) =
        crate::vm::vm_slip_element_store::store_into_slip(target, outer_key, &val)
    {
        stored?;
    } else if write_buf_element_if_buf_instance(target, outer_key, val.clone())? {
        // A Buf/Blob's element storage lives in a shared attribute cell,
        // not a raw Array/Hash payload -- write through it directly
        // (mirrors the array-outer nested-assign arm) instead of falling
        // through to `with_array_mut`/`with_hash_mut`, which return
        // `None` for an Instance and silently no-op the write.
    } else if let Some(r) = target.with_array_mut(|arr, kind| -> Result<(), RuntimeError> {
        refuse_key_before_start(outer_key)?;
        if let Ok(i) = outer_key.parse::<usize>() {
            // A List's slot is writable only through a container it holds.
            if kind.is_immutable_list()
                && !arr.items().get(i).is_some_and(|v| {
                    matches!(v.view(), ValueView::ContainerRef(_) | ValueView::Scalar(_))
                })
            {
                return Err(immutable_list_refusal(arr, *kind, i));
            }
            // Autovivified gaps fill with the `Any` type object (matching
            // a direct `@a[i] = v`), not `Nil`. A nested hash/array element
            // container is untyped here, so `Any` is the correct hole.
            let fill = Value::package(crate::symbol::wk::any());
            // Container identity (§3): write through a shared node.
            let a = crate::value::gc_data_mut(arr);
            crate::runtime::Interpreter::autoviv_resize_tracking(a, i, fill)?;
            a.assign_elem(i, val.clone(), *kind, row_nominal_fallback)
                .map_err(|native| {
                    native.into_error(crate::value::NativeNilStoreOp::Element(i as i64))
                })?;
        }
        Ok(())
    }) {
        r?;
    } else {
        let _ = target.with_hash_mut(|h| {
            insert_hash_element_keyed(h, outer_key, key_object, val.clone());
        });
    }
    Ok(())
}

/// Refuse a computed `[ ]` subscript that names a place before the first element
/// (`my $i = -1; %h<a>[$i] = 9`), which no array has. `key` is the subscript's text.
// Cost: O(1) for a key from 0 up, else O(k), k = length of `key`.
fn refuse_key_before_start(key: &str) -> Result<(), RuntimeError> {
    match key.strip_prefix('-').map(|_| key.parse::<f64>()) {
        Some(Ok(at)) if at <= -1.0 => Err(RuntimeError::out_of_range(
            "Index",
            Value::int(at as i64),
            "0..^Inf",
        )),
        _ => Ok(()),
    }
}

/// Store `val` under `key` in `hash`. When `key_object` is given and the
/// hash is an object hash (it carries a `key_type`), the entry is stored
/// under the key object's `.WHICH` and the object is remembered in
/// `original_keys`, as the single-level store does; otherwise under the
/// string `key`. The one place a chained subscript store writes a hash
/// element.
// Cost: O(1) plus the key's `.WHICH`.
fn insert_hash_element_keyed(
    hash: &mut crate::gc::Gc<crate::value::HashData>,
    key: &str,
    key_object: Option<&Value>,
    val: Value,
) {
    let which = key_object
        .filter(|_| hash.key_type.is_some())
        .map(|obj| (crate::runtime::utils::value_which_key(obj), obj));
    // Container identity (§3): write through a shared node.
    let data = crate::value::gc_data_mut(hash);
    match which {
        Some((which_key, obj)) => {
            Value::hash_insert_through(&mut data.map, which_key.clone(), val);
            data.original_keys
                .get_or_insert_with(ValueMap::default)
                .insert(which_key, obj.clone());
        }
        None => Value::hash_insert_through(&mut data.map, key.to_string(), val),
    }
}

/// Follow `root` through any chain of `:=`-bound container cells
/// (`ContainerRef`), returning the innermost cell: the one whose value a
/// store through `root` mutates. `None` when `root` holds no cell.
///
/// `first_cell` receives the address of the OUTERMOST cell stepped
/// through. That address is the identity two threads reaching one
/// container have in common (ADR-0068 §2): each thread's env holds its own
/// clone of the `Value`, and the container node behind it is copied by
/// `Gc::make_mut` the moment it is aliased, but the cell is one
/// `Gc<ContainerCell>` shared by every alias. So it is what the store-side
/// exclusion is keyed on.
///
/// Only `root` (the caller's own slot) is read directly; every later hop
/// is read under its cell's mutex (#18667). The cell found is not
/// escaped: [`crate::value::PlaceMut`] edits it (see `value::cell_edit`).
///
/// Cycle-safety (Phase 4): a self-referential bind can make a cell
/// transitively hold a `ContainerRef` back to itself. A normal cell holds a
/// Hash/Array (the loop stops immediately); only a cell-holding-cell chain
/// can loop. The descent is bounded so a cyclic bind terminates.
// Cost: O(c), c = cells on the chain, at most 256.
pub(crate) fn descend_container_cells(
    root: &Value,
    first_cell: &mut Option<usize>,
) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
    const MAX_DESCENT: usize = 256;
    let next_cell = |value: &Value| match value.view() {
        ValueView::ContainerRef(cell) => Some(cell.clone()),
        // A scalar assignment from an array/hash variable preserves
        // the itemized Scalar wrapper around the shared cell. Index
        // assignment must still descend through that wrapper so
        // `$scalar[0] = value` writes the aliased aggregate rather
        // than detaching a new one-element value.
        ValueView::Scalar(inner) if inner.is_container_ref() => match inner.view() {
            ValueView::ContainerRef(cell) => Some(cell.clone()),
            _ => None,
        },
        _ => None,
    };
    let mut cell = next_cell(root)?;
    for _ in 0..MAX_DESCENT {
        if first_cell.is_none() {
            *first_cell = Some(crate::gc::Gc::as_ptr(&cell) as usize);
        }
        let inner = next_cell(
            &cell
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner),
        );
        match inner {
            Some(inner) => cell = inner,
            None => return Some(cell),
        }
    }
    Some(cell)
}

/// The place a store through the variable slot `root` mutates: the slot
/// itself, or the value of the cell its `:=` chain ends at (see
/// [`descend_container_cells`] and `value::cell_edit`).
///
/// # Safety
///
/// `root` must be valid for `'a`, and no other reference into it may be
/// used while the returned place is.
// Cost: O(c), c = cells on the chain.
pub(crate) unsafe fn place_mut_from_root<'a>(
    root: *mut Value,
    first_cell: &mut Option<usize>,
) -> crate::value::PlaceMut<'a> {
    // SAFETY: `root` is valid (this function's contract); the shared
    // borrow ends before the place takes it.
    let cell = descend_container_cells(unsafe { &*root }, first_cell);
    // SAFETY: `root` is valid for `'a` and unaliased (this function's
    // contract), and it holds the chain that keeps `cell` alive.
    unsafe { crate::value::PlaceMut::new(root, cell) }
}

/// The place a deep chained store goes on from after the step onto `slot`,
/// called while the step holds the root's stripe. Once a second mutator
/// thread exists that is a handle of the walk's own on the container in the
/// slot, which `hold` keeps: another thread's store may move the slot as soon as
/// the stripe is free, and a handle names the same container. An element
/// without a value gets its container here, for the same reason. Any other
/// value is the slot itself: the next step refuses it or replaces it.
// Cost: O(1).
fn own_step(
    slot: &mut Value,
    next_positional: bool,
    creates_path: &mut bool,
    hold: impl FnOnce(Value) -> *mut Value,
) -> *mut Value {
    if !crate::value::container_lock::multi_mutator_threads_live() {
        return slot;
    }
    if slot.is_nil() || slot.is_any_type_object() {
        *creates_path = true;
        *slot = if next_positional {
            Value::real_array(Vec::new())
        } else {
            Value::hash(ValueMap::default())
        };
    }
    if !matches!(
        slot.view(),
        ValueView::Array(..)
            | ValueView::Hash(..)
            | ValueView::ContainerRef(..)
            | ValueView::Instance { .. }
    ) {
        return slot;
    }
    hold(slot.clone())
}

/// One level of a raw-pointer walk (`exec_index_assign_deep_nested_op_body`):
/// the value a store through `current` mutates. When that is a cell's value
/// edited on another thread's behalf ([`crate::value::PlaceMut::Held`]),
/// the edit is kept in `held`, which publishes it when the walk drops it,
/// and the pointer returned points into it. Each edit is pinned: the
/// pointer must stay valid while `held` grows.
///
/// # Safety
///
/// `current` must be valid and unaliased for as long as `held` lives, and
/// `held` must be dropped before whatever owns `current` is.
// Cost: O(c), c = cells on the chain.
pub(crate) unsafe fn descend_place_held(
    current: *mut Value,
    held: &mut Vec<std::pin::Pin<Box<crate::value::cell_edit::CellEdit>>>,
) -> *mut Value {
    // SAFETY: per this function's contract.
    match unsafe { place_mut_from_root(current, &mut None) }.into_edit() {
        Err(value) => std::ptr::from_mut(value),
        Ok(edit) => {
            held.push(Box::pin(edit));
            match held.last_mut() {
                Some(edit) => std::ptr::from_mut::<Value>(&mut **edit),
                None => current,
            }
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// Is `class_name` an ordinary object the user declared, rather than a
    /// built-in whose instances really do index like a container?
    ///
    /// The container-element fallback below is right for the built-ins — an
    /// immutable `utf8`/`Blob`/`Map` must still reach it so the assignment
    /// throws, and a `class MyHash is Hash {}` keeps its backing store. It is
    /// never right for a plain user object, where it would replace the object
    /// with a freshly built Array/Hash. Asking the class registry avoids
    /// enumerating built-in names, which is what a first attempt got wrong:
    /// `"hi".encode` is a `utf8`, a name no container list mentions.
    pub(crate) fn instance_is_plain_user_object(&mut self, class_name: &str) -> bool {
        if !self.user_declared_classes.contains(class_name) {
            return false;
        }
        const CONTAINER_BASES: &[&str] = &[
            "Hash", "Array", "List", "Map", "Seq", "Buf", "Blob", "Capture", "Baggy", "Setty",
            "Mixy", "Set", "Bag", "Mix", "SetHash", "BagHash", "MixHash",
        ];
        !self
            .class_mro(class_name)
            .iter()
            .any(|parent| CONTAINER_BASES.contains(&parent.as_str()))
    }
}

/// The refusal of `$object{k} := v` / `$object[i] := v` for an object of the
/// class `class` without a `BIND-KEY` / `BIND-POS`.
// Cost: O(|class|).
fn refused_object_bind(class: &str, is_positional: bool) -> RuntimeError {
    if is_positional {
        RuntimeError::bind_lhs()
    } else {
        RuntimeError::bind(class)
    }
}

/// Whether the variable's value `held` is a container already, which a store of
/// an element into an undefined scalar has yet to create.
// Cost: O(1).
fn holds_a_container(held: &Value) -> bool {
    held.with_deref(|held| !matches!(held.view(), ValueView::Nil | ValueView::Package(_)))
}

/// The keys that the subscript list `keys` names. The lists in it name
/// elements of their own in `f()[0, (1, 2)]`, one key each in `f(){'a', <b c>}`.
// Cost: O(k), k = keys.
fn flatten_slice_keys(keys: &[Value], nested: bool, flat: &mut Vec<Value>) {
    let mut pending: Vec<Value> = keys.iter().rev().cloned().collect();
    while let Some(key) = pending.pop() {
        let key = key.into_deref();
        match key.view() {
            ValueView::Array(items, kind) if nested && !kind.is_itemized() => {
                pending.extend(items.iter().rev().cloned());
            }
            _ => flat.push(key.clone()),
        }
    }
}

/// `index`, what a `*-3` subscript of a store came to, unless it names an
/// element before the first one (`@a[*-3][0] = 1` with two rows).
// Cost: O(1).
fn refuse_before_start(index: Value) -> Result<Value, RuntimeError> {
    match index.view() {
        ValueView::Int(i) if i < 0 => {
            Err(crate::vm::vm_var_assign_typed::make_out_of_range_error(i))
        }
        _ => Ok(index),
    }
}

/// `row`, what a subscript of a store led to, when it is a list whose elements
/// have no containers: a `Range`, a `List` or a `Seq`.
// Cost: O(1).
fn row_without_containers(row: &Value) -> Option<Value> {
    let row = row.deref_container().descalarize().clone();
    let refuses = row.is_range()
        || match row.view() {
            ValueView::Array(_, kind) => kind.is_immutable_list(),
            ValueView::Seq(_) => true,
            _ => false,
        };
    refuses.then_some(row)
}

/// Whether `target` is a List or a Range: its elements cannot be replaced, only
/// stored into where they are containers.
// Cost: O(1).
fn holds_fixed_elements(target: &Value) -> bool {
    matches!(
        target.view(),
        ValueView::Array(
            _,
            crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList
        )
    ) || target.is_range()
}
