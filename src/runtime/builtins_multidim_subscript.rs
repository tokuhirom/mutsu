//! Push/append-through-accessor and subscript-adverb (`:exists`/`:delete`/`:kv`...) ops.
use super::builtins_postcircumfix::container_descriptor_source;
use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;
use crate::value::ArrayData;
use crate::value::types::is_stash_class_name;

/// What a positional slice adverb reports for a slot the index does not reach.
#[derive(Clone, Copy)]
pub(crate) enum PositionalMissing<'a> {
    /// The container's element default: `Any` for a plain `@`-array, the
    /// declared element type or `is default` value for a typed one, `Nil` for a
    /// Range/Seq coerced to an array view.
    Default(&'a Value),
    /// A value that does not do `Positional`, read as the one-element list
    /// holding itself. raku's `Any.AT-POS` reports every other index as an
    /// X::OutOfRange over `0..0` carrying that index, so the missing value
    /// differs per index and cannot be a single default.
    ScalarOutOfRange,
}

impl PositionalMissing<'_> {
    fn value_for(&self, index: i64) -> Value {
        match self {
            // No default fills a place before the first one.
            Self::Default(_) if index < 0 => {
                RuntimeError::out_of_range_failure("Index", Value::int(index), "0..^Inf")
            }
            Self::Default(v) => (*v).clone(),
            Self::ScalarOutOfRange => {
                RuntimeError::out_of_range_failure("Index", Value::int(index), "0..0")
            }
        }
    }
}

impl Interpreter {
    /// Handle push/unshift/append/prepend through an instance accessor.
    /// Called as __mutsu_push_through_accessor(instance, attr_name, method, vals...).
    /// Mutates the array/hash attribute in-place and propagates the change to all
    /// env bindings that share the same Arc (e.g. after clone).
    pub(super) fn builtin_push_through_accessor(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() < 3 {
            return Err(RuntimeError::new(
                "__mutsu_push_through_accessor expects instance, attr_name, method, and values",
            ));
        }
        // A target that is itself a method call's result (`@k.tail` of
        // `push @k.tail.types, $x`) can arrive in its element container.
        let target = args[0].deref_container();
        let attr_name = args[1].to_string_value();
        let method = args[2].to_string_value();
        let push_args: Vec<Value> = args[3..].to_vec();

        // Handle Mixin targets (e.g. `&b does R` followed by `push &b.s, val`).
        if let ValueView::Mixin(inner, mixins) = target.view() {
            let attr_key = MetaNs::Attr.owned_key_for_str(&attr_name);
            if let Some(current) = mixins
                .role_attribute_by_name(&attr_name)
                .or_else(|| mixins.get(&attr_key).cloned())
            {
                let old_array_arc = match current.view() {
                    ValueView::Array(arc, ..) => Some(arc.clone()),
                    _ => None,
                };
                let temp_id: u64 = crate::gc::Gc::as_ptr(mixins) as u64;
                let temp_var = format!("__mutsu_push_mixin_tmp_{}", temp_id);
                self.env.insert(temp_var.clone(), current.clone());
                let result =
                    self.call_method_mut_with_values(&temp_var, current, &method, push_args)?;
                let new_value = self.env.get(&temp_var).cloned().unwrap_or(result.clone());
                self.env.remove(&temp_var);
                let mut updated_mixins = (**mixins).clone();
                updated_mixins.insert(attr_key, new_value.clone());
                let new_mixin =
                    Value::mixin_parts(inner.clone(), crate::gc::Gc::new(updated_mixins));
                self.propagate_mixin_update_by_arc(mixins, &new_mixin);
                if let Some(old_arc) = &old_array_arc {
                    self.propagate_shared_array_in_instances(old_arc, &new_value);
                }
                return Ok(result);
            }
            let accessor_val = self.call_method_with_values(target, &attr_name, vec![])?;
            return self.call_method_with_values(accessor_val, &method, push_args);
        }

        let ValueView::Instance {
            attributes,
            id: target_id,
            ..
        } = target.view()
        else {
            // Fallback: just call the method on the accessor result
            let accessor_val = self.call_method_with_values(target, &attr_name, vec![])?;
            return self.call_method_with_values(accessor_val, &method, push_args);
        };

        let attr_key = attr_name.clone();
        // A method that is not an attribute's accessor (`$/.made`, a computed
        // method) names no slot to write back: push into what it returns, as
        // `push($obj.meth, ...)` means (#20445).
        let Some(current) = attributes.as_map().get(&attr_key).cloned() else {
            let accessor_val = self.call_method_with_values(target, &attr_name, vec![])?;
            return self.call_method_with_values(accessor_val, &method, push_args);
        };
        let old_array_arc = match current.view() {
            ValueView::Array(arc, ..) => Some(arc.clone()),
            _ => None,
        };
        let old_hash_arc = match current.view() {
            ValueView::Hash(arc) => Some(arc.clone()),
            _ => None,
        };

        // Call the mutating method via a temp variable
        let temp_var = format!("__mutsu_push_accessor_tmp_{}", target_id);
        self.env.insert(temp_var.clone(), current.clone());
        let result = self.call_method_mut_with_values(&temp_var, current, &method, push_args)?;
        let new_value = self.env.get(&temp_var).cloned().unwrap_or(result.clone());
        self.env.remove(&temp_var);

        // Update the instance attribute in the live shared cell
        let mut updated = attributes.to_map();
        updated.insert(attr_key, new_value.clone());
        attributes.commit_attrs(updated);

        // Also propagate the array/hash change to all instances sharing
        // the same Arc (handles clone semantics).
        if let Some(old_arc) = &old_array_arc {
            self.propagate_shared_array_in_instances(old_arc, &new_value);
        }
        if let Some(old_arc) = &old_hash_arc {
            self.propagate_shared_hash_in_instances(old_arc, &new_value);
        }

        Ok(result)
    }


    /// A user-declared `multi sub postcircumfix:<{ }>`/`<[ ]>` taking the
    /// `:exists` / `:delete` adverb as a named argument (`(PCM:D $c, \key,
    /// *%adv)`) answers the subscript itself, as it does for the value
    /// adverbs. `None` when `target` is no object, or no candidate accepts
    /// `(target, index, :adverb(truthy))`. The candidates a block-scoped `use`
    /// imported come first when the caller wrapped the op in a
    /// `LexImportBuiltinOp` prefix (ADR-8751 stage 2).
    // Cost: O(1) when the target is not an object; otherwise one candidate resolution.
    pub(crate) fn user_postcircumfix_for_exists_delete(
        &mut self,
        target: &Value,
        index: &Value,
        adverb: &str,
        truthy: bool,
        is_positional: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        // The built-in candidate itself is running.
        if std::mem::take(&mut self.dispatch.skip_postcircumfix_overload) {
            return Ok(None);
        }
        let target = target.deref_container();
        // Rakudo's core `postcircumfix:<[ ]>` has typed `:exists`/`:delete`
        // candidates (`Int:D $pos`, `Iterable:D`, `Whatever`, ...) that beat a
        // user candidate with an untyped index, so a positional subscript
        // stays with the core routine; the `{ }` core candidates take an
        // untyped key and tie with the user one.
        // An `is Array` subclass instance is an Array value that carries its
        // class, so a positional subscript considers those too.
        if !matches!(
            target.view(),
            ValueView::Instance { .. } | ValueView::Mixin(..)
        ) && !(is_positional && matches!(target.view(), ValueView::Array(..)))
        {
            return Ok(None);
        }
        let op_name = crate::lexical_builtin_op::postcircumfix_of_subscript(is_positional);
        let call_args = vec![
            target,
            index.clone(),
            Value::pair(adverb.to_string(), Value::truth(truthy)),
        ];
        // A positional user candidate does beat the core `:exists`/`:delete`
        // candidates when its invocant is typed with a USER class the target
        // is an instance of (Array::Rounded's `Array::Rounded:D \SELF,
        // Any:D \index, |c`): the core candidates take an untyped invocant.
        if is_positional {
            // Candidates a `use` brought in are lexical to the unit; an
            // instance of a user class (not a plain Array) goes to them.
            if matches!(call_args[0].view(), ValueView::Instance { .. })
                && let Some(result) =
                    self.try_lexical_operator_candidates(op_name, call_args.clone())
            {
                return result;
            }
            return match self.resolve_function_with_types(op_name, &call_args)? {
                Some(def)
                    if def.param_defs.first().is_some_and(|p| {
                        p.type_constraint.as_deref().is_some_and(|t| {
                            let t = t.trim_end_matches([':', 'D', 'U', '?']);
                            !t.is_empty() && self.types.has_class(t) && !Self::is_builtin_type(t)
                        })
                    }) =>
                {
                    self.call_user_subscript(&def, call_args).map(Some)
                }
                _ => Ok(None),
            };
        }
        if let Some(result) = self.try_lexical_operator_candidates(op_name, call_args.clone()) {
            return result;
        }
        match self.resolve_function_with_types(op_name, &call_args)? {
            Some(def) => self.call_user_subscript(&def, call_args).map(Some),
            None => Ok(None),
        }
    }

    // Cost: O(1) when the target is not an object; otherwise one candidate resolution.
    fn user_postcircumfix_for_adverb(
        &mut self,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        // The built-in candidate itself is running.
        if std::mem::take(&mut self.dispatch.skip_postcircumfix_overload) {
            return Ok(None);
        }
        let target = args[0].deref_container();
        if !matches!(
            target.view(),
            ValueView::Instance { .. } | ValueView::Mixin(..)
        ) {
            return Ok(None);
        }
        let mode = args[2].to_string_value();
        let (name, truthy) = match mode.as_str() {
            "k" | "v" | "kv" | "p" => (mode.as_str(), true),
            "not-k" | "k0" => ("k", false),
            "not-v" | "v0" => ("v", false),
            "not-kv" | "kv0" => ("kv", false),
            "not-p" | "p0" => ("p", false),
            _ => return Ok(None),
        };
        let positional = args.iter().skip(4).find_map(|a| match a.view() {
            ValueView::Str(s) if s.as_ref() == crate::ast::SUBSCRIPT_POSITIONAL_MARKER => {
                Some(true)
            }
            ValueView::Str(s) if s.as_ref() == crate::ast::SUBSCRIPT_ASSOCIATIVE_MARKER => {
                Some(false)
            }
            _ => None,
        });
        let op_name = match positional {
            Some(true) => "postcircumfix:<[ ]>",
            Some(false) => "postcircumfix:<{ }>",
            None => return Ok(None),
        };
        let mut call_args = vec![
            target,
            args[1].clone(),
            Value::pair(name.to_string(), Value::truth(truthy)),
        ];
        // `:delete` beside it is an argument too.
        call_args.extend(
            args.iter()
                .skip(4)
                .filter(|a| matches!(a.view(), ValueView::Pair(key, _) if key == "delete"))
                .cloned(),
        );
        // The candidates a `use` of the enclosing blocks (or the unit) imported
        // come first, as for the plain subscript (ADR-8751 stage 2).
        if let Some(chain_idx) = lexical_chain_of_subscript(args)
            && let Some(result) = self.try_lexical_import_operator_at(chain_idx, op_name, call_args.clone())
            && let Some(value) = result?
        {
            return Ok(Some(value));
        }
        match self.resolve_function_with_types(op_name, &call_args)? {
            Some(def) => self.call_user_subscript(&def, call_args).map(Some),
            None => Ok(None),
        }
    }

    /// A blessed object (or a native container with a role mixed in, as
    /// `my @a is R`) whose own `AT-POS` backs its positional subscript, so a
    /// slice adverb must read through `elems`/`AT-POS`/`EXISTS-POS` rather
    /// than any native storage.
    // Cost: O(1) registry lookups.
    fn is_user_positional_object(&mut self, t: &Value) -> bool {
        match t.view() {
            ValueView::Instance { class_name, .. } => {
                let class_name = class_name.resolve();
                self.has_user_method_including_role(&class_name, "AT-POS")
                    || (self.type_matches_value("Positional", t)
                        && self.has_user_method_including_role(&class_name, "keys"))
            }
            ValueView::Mixin(..) => self.types.mixin_composes_method(t, "AT-POS"),
            _ => false,
        }
    }


    pub(crate) fn builtin_subscript_adverb(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() < 3 {
            return Err(RuntimeError::new(
                "__mutsu_subscript_adverb expects target, index, and mode",
            ));
        }
        if !self.dispatch.skip_postcircumfix_overload
            && let Some(answer) = super::subscript_adverb_plain::plain_hash_adverb(args)
        {
            return Ok(answer);
        }
        // A role mixed into a list or a hash does not hide its elements.
        if let Some(elements) = self.types.mixed_in_elements(&args[0]) {
            let mut args = args.to_vec();
            args[0] = elements;
            return self.builtin_subscript_adverb(&args);
        }
        // A Slip has the elements of a List.
        if let ValueView::Slip(items) = args[0].deref_container().descalarize().view() {
            let mut args = args.to_vec();
            args[0] = Value::array(items.to_vec());
            return self.builtin_subscript_adverb(&args);
        }
        // An element may arrive in its container (`$h<a><b>:p` with an `is Hash`
        // `$h`), as a sigilless variable of an outer scope does.
        if args.get(3).is_none_or(|name| name.is_nil())
            && matches!(
                args[0].view(),
                ValueView::Scalar(_) | ValueView::ContainerRef(_)
            )
        {
            let held = args[0].deref_container().descalarize().clone();
            if !held.is_container_ref() && !held.is_proxy_value() {
                let mut args = args.to_vec();
                args[0] = held;
                return self.builtin_subscript_adverb(&args);
            }
        }
        // The elements of an `is Array` / `is Hash` instance are its storage's,
        // which names no variable.
        if let Some(answer) = self.storage_adverbs(args) {
            return answer;
        }
        let index = args[1].clone();
        // A user-declared `multi sub postcircumfix:<{ }>`/`<[ ]>` taking the
        // slice adverb as a named argument (`%m{ /x/ }:k` against
        // `(Map::Match:D $m, \keys, *%_)`) sees the adverb itself, exactly as
        // it does for any non-built-in adverb name.
        if let Some(result) = self.user_postcircumfix_for_adverb(args)? {
            return Ok(result);
        }
        if let Some(answer) = self.object_positional_adverb(args) {
            return answer;
        }
        // A shaped hash (#19283) takes `%h<a>:kv` as a whole or partial key list.
        {
            let mode = args[2].to_string_value();
            if matches!(mode.as_str(), "k" | "v" | "kv" | "p") {
                let parts = crate::runtime::methods_shaped_hash::shaped_hash_parts(&index);
                if let Some(answer) = self.shaped_hash_adverb_read(&args[0], &parts, &mode)? {
                    return Ok(answer);
                }
            }
        }
        // Which bracket the subscript was written with, as recorded by the
        // parser. `None` for a call shape that predates the marker.
        let subscript_is_positional = args.iter().skip(4).find_map(|a| match a.view() {
            ValueView::Str(s) if s.as_ref() == crate::ast::SUBSCRIPT_POSITIONAL_MARKER => {
                Some(true)
            }
            ValueView::Str(s) if s.as_ref() == crate::ast::SUBSCRIPT_ASSOCIATIVE_MARKER => {
                Some(false)
            }
            _ => None,
        });
        if let Some(positional) = subscript_is_positional
            && let Some(answer) = self.junction_subscript_adverb(args, positional)?
        {
            return Ok(answer);
        }
        if let Some(positional) = subscript_is_positional
            && let Some(part) =
                crate::vm::vm_capture_element_store::capture_part(&args[0], positional)
        {
            let mut args = args.to_vec();
            args[0] = part;
            return self.builtin_subscript_adverb(&args);
        }
        let index =
            self.itemized_as_single_subscript(index, subscript_is_positional == Some(true))?;
        if subscript_is_positional == Some(true) {
            self.refuse_no_int_index(&index)?;
            let spelled = match args.get(3).map(Value::view) {
                Some(ValueView::Str(name)) => Some(name.to_string()),
                _ => None,
            };
            self.refuse_undefined_index(&index, Some(&args[0]), spelled.as_deref())?;
        }
        // An index outside a shaped array is an error here too, except that a
        // lone one asks whether the element exists for the adverbs that leave a
        // missing one out.
        let asks_existence = matches!(index.view(), ValueView::Int(_))
            && matches!(
                args[2].to_string_value().as_str(),
                "k" | "v" | "kv" | "p" | "not-k"
            );
        if subscript_is_positional == Some(true) && !asks_existence {
            self.shaped_subscript(&args[0], std::slice::from_ref(&index))?;
        }
        let fatal = args.iter().skip(4).any(|a| {
            matches!(a.view(), ValueView::Str(s) if s.as_ref() == crate::ast::SUBSCRIPT_FATAL_MARKER)
        });
        if fatal {
            self.throw_slice_failure(&args[0], &index)?;
        }
        // A positional slice adverb can target any Positional, not just a stored
        // `@`-array: `("a".."z")[3,5]:k` indexes a Range, `(1,2,3)[*]:v` a List.
        // Coerce those to a plain array view up-front so the Array arm below owns
        // the value/key/exists logic (a Hash target keeps its own path).
        let mut target_is_coerced_list = false;
        // The one-element-list coercion of a non-`Positional` value, which
        // reports a missing index as an X::OutOfRange over `0..0` rather than as
        // a container default.
        let mut target_is_coerced_scalar = false;
        // A missing element of a buffer reads as 0.
        let mut target_is_coerced_buf = false;
        let mut is_hash_behind_instance = false;
        let target = {
            let t = args[0].clone();
            if !matches!(t.view(), ValueView::Array(..) | ValueView::Hash(_))
                && (t.is_range()
                    || matches!(
                        t.view(),
                        ValueView::Seq(_)
                            | ValueView::HyperSeq(_)
                            | ValueView::RaceSeq(_)
                            | ValueView::LazyList(_)
                    ))
            {
                target_is_coerced_list = true;
                let items = if let ValueView::LazyList(ll) = t.view() {
                    // `value_to_list` only returns the already cached prefix of a
                    // LazyList. A subscript adverb is itself a positional read,
                    // so force the prefix needed by its index before taking the
                    // array snapshot. Without this, `$lazy[0]:v` sees an empty
                    // list when the source has not been consumed yet.
                    self.force_lazy_list_for_index(&ll, &index)?
                } else {
                    crate::runtime::utils::value_to_list(&t)
                };
                Value::real_array(items)
            } else if let Some(items) = Self::buf_as_byte_items(&t)
                && subscript_is_positional == Some(true)
            {
                target_is_coerced_list = true;
                target_is_coerced_buf = true;
                Value::real_array(items)
            } else if let ValueView::Uni(codes) = t.view()
                && subscript_is_positional == Some(true)
            {
                target_is_coerced_list = true;
                // A slice reads every place it names, unlike a lone index.
                if index.is_range()
                    || matches!(index.view(), ValueView::Array(_, kind) if !kind.is_itemized())
                {
                    self.require_uni_slice(codes, &index)?;
                }
                Value::real_array(
                    codes.text().chars().map(|c| Value::int(c as i64)).collect(),
                )
            } else if subscript_is_positional == Some(true) && t.package_symbol().is_some() {
                // A type object has no elements: `$t[0]:p` is `()`. A missing
                // one reads as `Any`, as an empty Array's does.
                Value::real_array(Vec::new())
            } else if subscript_is_positional == Some(true)
                && (t.is_one_element_under_positional_subscript() || self.instance_is_one_item(&t))
            {
                // Everything that is not Positional is a one-element list
                // holding itself under `[...]` — raku's `Any.AT-POS`. So
                // `$i[0]:kv` is `(0, 5)` and `$i[0]:p` is `0 => 5`. Coercing to
                // that one-element array here lets the Array arm below own the
                // key/value logic, exactly as for a Range or Seq target. The
                // *associative* mirror (`5<a>:v`) is handled by the
                // `assoc_on_non_associative` path below.
                //
                // The element is decontainerized on the way in, as raku's
                // `Any.AT-POS` is: `(my $c = {a => 1})[0]` reads back as
                // `{:a(1)}`, not the itemized `${:a(1)}` the `$` variable holds.
                target_is_coerced_list = true;
                target_is_coerced_scalar = true;
                // A slice reads every place it names, unlike a lone index.
                let mode = args[2].to_string_value();
                let reads = !mode.contains("exists") && !mode.contains("delete");
                if reads && index.is_range() {
                    crate::vm::vm_var_index_ops::one_element_range_is_empty(&index)?;
                }
                if reads
                    && let ValueView::Array(places, kind) = index.view()
                    && !kind.is_itemized()
                    && let Some(at) = places.iter().find_map(|place| match place.view() {
                        ValueView::Int(at) if at != 0 => Some(at),
                        _ => None,
                    })
                {
                    return Err(RuntimeError::out_of_range("Index", Value::int(at), "0..0"));
                }
                // `*` names as many places as a hash has elements.
                let places = match index.view() {
                    ValueView::Whatever => self.keyed_elems(&t),
                    _ => None,
                };
                match places {
                    Some(0) => Value::real_array(Vec::new()),
                    Some(2..) if !mode.contains("exists") && !mode.contains("delete") => {
                        return Err(RuntimeError::out_of_range("Index", Value::int(1), "0..0"));
                    }
                    _ => Value::real_array(vec![t.with_hash_itemized(false)]),
                }
            } else if let Some(view) = match_subscript_view(&t, subscript_is_positional)
                && !args[2].to_string_value().contains("delete")
            {
                // A Match reads `$/<x>:k` / `$/[0]:v` from its captures: the
                // named-capture map or the positional captures. (`:delete`
                // stays on the Match, which refuses it.)
                target_is_coerced_list = subscript_is_positional == Some(true);
                view
            } else if subscript_is_positional == Some(true) && self.is_user_positional_object(&t) {
                // Rich Positional instances (including roles whose methods are
                // kept in the role registry) need the same value/key/exists
                // machinery as a plain list for slice adverbs. Snapshot their
                // ordered AT-POS values; the adverb implementation below can
                // then preserve nested slice shape and missing-value rules.
                target_is_coerced_list = true;
                let len = self
                    .try_compiled_method_or_interpret(t.clone(), "elems", vec![])
                    .map(|value| crate::runtime::to_int(&value).max(0))
                    .unwrap_or(0);
                let mut items = Vec::with_capacity(len as usize);
                let mut initialized = rustc_hash::FxHashSet::default();
                for i in 0..len {
                    let value = self
                        .try_compiled_method_or_interpret(t.clone(), "AT-POS", vec![Value::int(i)])
                        // The snapshot holds values: an element container (or
                        // the vivification token a hash-backed AT-POS answers
                        // for a missing key) reads as what it holds, so the
                        // hole predicate sees the gap marker.
                        .map(|v| v.deref_container())
                        .unwrap_or(Value::NIL);
                    let exists = self
                        .try_compiled_method_or_interpret(
                            t.clone(),
                            "EXISTS-POS",
                            vec![Value::int(i)],
                        )
                        .map(|value| value.truthy())
                        .unwrap_or(
                            !matches!(value.view(), ValueView::Package(name) if name == crate::sym!("Any")),
                        );
                    if exists {
                        initialized.insert(i as usize);
                    }
                    items.push(value);
                }
                let mut data = crate::value::ArrayData::new(items);
                data.initialized = Some(initialized);
                Value::array_with_kind(crate::gc::Gc::new(data), crate::value::ArrayKind::List)
            } else if subscript_is_positional != Some(true)
                && let Some(storage) = self.inherited_hash_storage(&t)
            {
                // `class H is Hash`: the hash behind the instance is a real
                // one, shared with it, so a `:delete` reaches the instance.
                is_hash_behind_instance = true;
                storage
            } else {
                t
            }
        };
        // A blessed Associative object (`my %h is Foo`, Foo `does Associative`)
        // has no native Hash storage, so the `:v`/`:k`/`:kv`/`:p` slice adverbs
        // dispatch through its subscript protocol (`assoc_instance_adverb_view`)
        // and the ordinary Hash path reports from that view; a companion
        // `:delete` is routed back through DELETE-KEY on the instance (the view
        // is a copy). `:exists` is handled on the instance elsewhere and never
        // reaches here.
        let assoc_instance: Option<Value> = if matches!(target.view(), ValueView::Instance { class_name, .. }
            if self.has_user_method(class_name.as_str(), "AT-KEY")
                // Its class has an `EXISTS-KEY` or a `DELETE-KEY`.
                || target.instance_has_hash_storage())
            // `my %m is Foo`: the role is mixed into a Hash, giving a Mixin.
            || (matches!(target.view(), ValueView::Mixin(..))
                && self.types.mixin_composes_method(&target, "AT-KEY"))
        {
            Some(target.clone())
        } else {
            None
        };
        // The instance's OWN key order, kept for the `*`/zen expansion below.
        // The snapshot is a plain `ValueMap`, whose iteration order has nothing
        // to do with the order `keys` returned, so expanding the slice from the
        // snapshot handed an ordered Associative (`Hash::Ordered`) its values
        // shuffled — `%h{}:v` and `%h{*}:v` disagreed with `%h.values` and with
        // the equivalent explicit key slice.
        let mut assoc_keys: Option<Vec<Value>> = None;
        let target = if let Some(inst) = assoc_instance.as_ref() {
            let (view, ordered) = self.assoc_instance_adverb_view(
                inst,
                &index,
                super::subscript_adverb_object::answers_missing(args),
                super::subscript_adverb_object::answers_values(args),
            )?;
            assoc_keys = ordered;
            view
        } else {
            target
        };
        // A QuantHash target (Set/Bag/Mix and their mutable *Hash twins): the
        // slice adverbs behave as on the equivalent `key => weight` hash, with
        // unreached keys absent (Text::CSV's separator detection is exactly
        // `$hdr.comb.Bag{$sep-set.list}:kv`). Project through `.hash` — which
        // decodes the internal WHICH-encoded keys — and let the Hash arm below
        // own the key/value logic.
        // The projection is a copy, so a `:delete` companion deletes from the
        // original QuantHash instead (`quanthash_source`, below).
        //
        // ADR-0036 slice 2: whether the final `target` below is the genuine
        // backing Hash (so `:p`/`:kv` can hand out a live element container)
        // or a throwaway snapshot — an `assoc_instance` AT-KEY projection or
        // the QuantHash `.hash` projection just above. Both replace `target`
        // with a fresh Hash that shares nothing with the source container, so
        // promoting a slot in it would be invisible to the source.
        let mut target_is_real_hash = assoc_instance.is_none();
        let mut quanthash_source: Option<Value> = None;
        let mut stash_source: Option<Value> = None;
        let target = match target.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if is_stash_class_name(class_name.as_str()) => {
                // Package stashes are associative maps of symbol names to
                // values. Materialize the symbols for the ordinary Hash
                // adverb path so `EXPORT::TAG::{...}:p` can return the same
                // key/value pairs as a real hash.
                target_is_real_hash = false;
                stash_source = Some(target.clone());
                match attributes.as_map().get(crate::sym!("symbols")).map(Value::view) {
                    Some(ValueView::Hash(symbols)) => Value::hash((**symbols).clone()),
                    _ => Value::hash(ValueMap::default()),
                }
            }
            _ if target.with_deref(|v| {
                matches!(
                    v.view(),
                    ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
                )
            }) =>
            {
                target_is_real_hash = false;
                let source = target.deref_container();
                quanthash_source = Some(source.clone());
                self.call_method_with_values(source, "hash", vec![])?
            }
            _ => target,
        };
        let mode = args[2].to_string_value();
        let var_name = args
            .get(3)
            .map(Value::to_string_value)
            .filter(|s| !s.is_empty());
        let mut delete_after = false;
        let mut adverb_cond: Option<bool> = None;
        let mut skip_next = false;
        for (i, extra) in args.iter().skip(4).enumerate() {
            if skip_next {
                skip_next = false;
                continue;
            }
            match extra.view() {
                ValueView::Pair(key, value) if key == "delete" => {
                    delete_after = value.truthy();
                }
                ValueView::ValuePair(key, value) if key.to_string_value() == "delete" => {
                    delete_after = value.truthy();
                }
                ValueView::Str(s) if s.as_ref() == "__adverb_cond__" => {
                    // The next argument is the dynamic condition expression value.
                    if let Some(cond_val) = args.get(4 + i + 1) {
                        adverb_cond = Some(cond_val.truthy());
                    }
                    skip_next = true;
                }
                _ => {}
            }
        }

        let (kind, keep_missing) = match mode.as_str() {
            "kv" => ("kv", false),
            "not-kv" | "kv0" => ("kv", true),
            "p" => ("p", false),
            "not-p" | "p0" => ("p", true),
            "k" => ("k", false),
            "not-k" | "k0" => ("k", true),
            "v" => ("v", false),
            "not-v" | "v0" => ("v", true),
            _ => return Ok(Value::NIL),
        };
        // When a dynamic condition was provided (e.g. `:k($ok)`),
        // override keep_missing based on the condition's truthiness.
        // If the condition is false, it's like `:!k` (keep_missing = true).
        // If the condition is true, it's like `:k` (keep_missing = false).
        let keep_missing = if let Some(cond) = adverb_cond {
            !cond
        } else {
            keep_missing
        };

        // A lazy subscript (`@a[lazy 11..12]`, materialized to a Seq/LazyList)
        // auto-truncates at the array end: out-of-range indices are dropped rather
        // than reported as missing. An eager Range keeps missing elements.
        let mut truncate_oob = false;
        let index = if subscript_is_positional == Some(false) {
            index
        } else if args[0].is_package_value() {
            crate::vm::vm_slice_index_tree::index_of_undefined(index)
        } else {
            self.resolved_slice_index(index, &target)?
        };
        // A list-valued subscript (`@a[@b]`, `@a[(1,)]`, `@a[1..2]`, a Seq, ...)
        // is ALWAYS a slice and yields a list result, even for a single index —
        // `@a[@b]:!v` is `($T,)`, not the scalar `$T`. Only a bare scalar
        // subscript (`@a[11]:!v`) returns a scalar.
        let mut force_list = true;
        let mut indices = match index.view() {
            ValueView::Array(items, ..) => items.to_vec(),
            // A Range subscript on a hash is a multi-key slice (`%h{"b".."c"}:kv`),
            // so expand it to its element keys.
            _ if index.is_range() => crate::runtime::utils::value_to_list(&index),
            ValueView::Seq(items) => {
                truncate_oob = true;
                items.to_vec()
            }
            ValueView::LazyList(ll) => {
                truncate_oob = true;
                self.force_lazy_list_vm(&ll)?
            }
            _ => {
                force_list = false;
                vec![index.clone()]
            }
        };
        // Resolve WhateverCode indices (e.g. `@a[*-1]:k`) by applying them to the
        // target's length, exactly as the plain-value subscript path does. Between
        // braces a code object is a key (#24405).
        if subscript_is_positional != Some(false)
            && indices
                .iter()
                .any(crate::runtime::utils::holds_code)
        {
            let target_len = match target.view() {
                ValueView::Array(items, ..) => items.len() as i64,
                _ => 0,
            };
            for idx in indices.iter_mut() {
                if crate::runtime::utils::holds_code(idx) {
                    *idx = self.call_index_code(&idx.deref_clone(), target_len)?;
                }
            }
        }
        if matches!(indices.first().map(Value::view), Some(ValueView::Whatever))
            || matches!(indices.first().map(Value::view), Some(ValueView::Num(f)) if f.is_infinite() && f > 0.0)
        {
            // A whatever (or `Inf`) subscript is a slice of every element, so
            // it yields a list even when there is only one (`%h{*}:k` of a
            // one-key hash is `("baz",)`, #22064).
            force_list = true;
            indices = match assoc_keys.take() {
                // An Associative instance names its elements in the order its
                // own `keys` method returns, not in the snapshot's.
                Some(ordered) => ordered,
                None => match target.view() {
                    ValueView::Array(items, ..) => (0..items.len())
                        .map(|i| Value::int(i as i64))
                        .collect::<Vec<_>>(),
                    ValueView::Hash(map) => map
                        .keys()
                        .map(|k| map.typed_key(k))
                        .collect::<Vec<_>>(),
                    ValueView::Pair(key, _) => vec![Value::str(key.to_string())],
                    ValueView::ValuePair(key, _) => vec![key.clone()],
                    _ => Vec::new(),
                },
            };
        }
        // Lazy-subscript truncation: keep only in-range indices of the array.
        if truncate_oob && let ValueView::Array(items, ..) = target.view() {
            let len = items.len() as i64;
            indices.retain(|idx| match idx.view() {
                ValueView::Int(i) => i >= 0 && i < len,
                ValueView::Num(f) => f >= 0.0 && (f as i64) < len,
                _ => idx
                    .to_string_value()
                    .parse::<i64>()
                    .is_ok_and(|i| i >= 0 && i < len),
            });
        }
        let is_multi = indices.len() != 1 || force_list;

        // An ASSOCIATIVE subscript (`<a>` / `{"a"}`) of a value that does not do
        // `Associative`. raku's model is uniform: `Any.EXISTS-KEY` is always
        // `False`, so every key is "missing" — a `keep_missing = False` adverb
        // finds nothing and yields `()`, while a `keep_missing` one must produce
        // a value and so calls `Any.AT-KEY`, which fails. An Array target counts:
        // it does `Positional`, not `Associative`, so `@a<a>:!k` is the key `"a"`
        // and not the `-1` a numified positional lookup would report.
        let assoc_on_non_associative = subscript_is_positional == Some(false)
            && assoc_instance.is_none()
            && !matches!(
                target.view(),
                ValueView::Hash(_) | ValueView::Pair(..) | ValueView::ValuePair(..)
            );

        // Positional targets (real arrays, plus Ranges/Seqs/Lists coerced above)
        // own a recursive path so a *nested* sub-list index preserves its nesting
        // in the result — `@a[(3, (30, (5,)))]:k` yields `(3, ((5,),))`, not a
        // flattened list. A Hash target keeps the original flat path below.
        if let ValueView::Array(items, ..) = target.view()
            && !assoc_on_non_associative
        {
            // An index addresses the element its `Int` names. A single
            // subscript is reported as it was written (`@a[1.5]:kv` is
            // `(1.5, 2)`), one of a slice as that `Int`.
            let written = match args[1].view() {
                // Already an `Int` in `index`.
                ValueView::Str(_) => Some(args[1].clone()),
                _ if args[1].is_quanthash() => Some(args[1].clone()),
                _ => indices.first().cloned(),
            };
            // Each index of a slice that is an `Int` as written stays its key.
            for idx in indices.iter_mut() {
                if !(is_multi && crate::vm::vm_positional_index_key::is_int_as_written(idx)) {
                    *idx = crate::vm::vm_positional_index_key::positional_index_as_int(idx.clone());
                }
            }
            // The whole `ArrayData` is snapshotted, not just its elements: the
            // hole predicate needs the embedded `initialized` set (which indices
            // were explicitly assigned) *and* the element type (which type object
            // is this array's gap marker). Both travel with the array value, so a
            // `Package` slot stays distinguishable from a real type object even
            // after the array crosses scopes/closures. The snapshot is taken
            // before the `:delete` companion below mutates the live binding.
            let data_snap: ArrayData = {
                let _structure =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, &target);
                ArrayData::clone(&**items)
            };
            // The missing-element default comes from the array's *element type*.
            // Read it from the container value itself (embedded metadata /
            // `is default`) FIRST so it survives rebinding — e.g.
            // `for $@s, Str -> @a { @a[11]:!v }` where the loop variable has no
            // type constraint but the bound array still carries `.of=Str`. Fall
            // back to the declared variable's default/type, then Any.
            let container_default = self.container_default(&target).or_else(|| {
                var_name
                    .as_ref()
                    .and_then(|name| self.var_default(name).cloned())
            });
            let type_constraint_default = data_snap
                .value_type
                .as_deref()
                .and_then(crate::native_values::native_element_default)
                .or_else(|| target_is_coerced_buf.then(|| Value::int(0)));
            let type_constraint_default = type_constraint_default.or_else(|| self
                .types.container_type_metadata(&target)
                .map(|info| info.value_type)
                .filter(|t| !t.is_empty())
                .or_else(|| {
                    var_name
                        .as_ref()
                        .and_then(|name| self.var_type_constraint(name))
                })
                .map(|t| Value::package(Symbol::intern(&t))));
            // A `List` has no container element type, so a missing element reads
            // back as `Nil` — both for one coerced to an array view here
            // (`("a".."z")[30]:!v`) and for a plain one (`(1,2)[5]:!v`). Only a
            // real `@`-array reports the `Any` hole; `$[1,2]` counts as one, and
            // `$(1,2)` does not.
            let target_is_real_array = !target_is_coerced_list
                && matches!(target.view(), ValueView::Array(_, kind) if kind.is_real_array());
            let missing_default = container_default
                .or(type_constraint_default)
                .unwrap_or_else(|| {
                    if target_is_real_array {
                        Value::package(crate::symbol::wk::any())
                    } else {
                        Value::NIL
                    }
                });
            // A *scalar* read as a one-element list fails per index instead:
            // `5[1]:!v` is an X::OutOfRange over `0..0` carrying the index.
            let missing_value = if target_is_coerced_scalar {
                PositionalMissing::ScalarOutOfRange
            } else {
                PositionalMissing::Default(&missing_default)
            };

            // The places a `:delete` empties. One that names no element removes
            // nothing, which no list refuses.
            let mut leaves: Vec<i64> = Vec::new();
            if delete_after {
                Self::collect_slice_leaf_indices(&indices, &mut leaves);
            }
            let delete_after = delete_after
                && (keep_missing
                    || leaves
                        .iter()
                        .any(|i| usize::try_from(*i).is_ok_and(|i| i < data_snap.len())));
            if delete_after {
                self.refuse_positional_delete(&args[0], None)?;
            }
            if delete_after
                && let Some(refusal) = crate::vm::native_delete_refusal(&target, !is_multi)
                    .or_else(|| crate::vm::vm_shaped_bounds::slot_refusal(&target, false, 1))
            {
                return Err(refusal);
            }

            // `:delete` companion (`:delete:kv` etc): remove every *leaf* index of
            // the (possibly nested) index tree from the live binding, then format
            // the pre-delete snapshot. The value/key/exists reported are the
            // pre-deletion state (captured in `data_snap`).
            // An attribute (`@!a`) is no variable of the env.
            let named = var_name
                .as_ref()
                .filter(|name| !name.starts_with("@!") && !name.starts_with("@."));
            if delete_after && let Some(var_name) = named {
                let hole_type = self
                    .var_type_constraint(var_name)
                    .unwrap_or_else(|| "Any".to_string());
                // Descend a shared `ContainerRef` cell, exactly as the
                // associative `:delete` companion below does: `@a` boxed into a
                // cell (a `:=` rebind, an rw capture, or having been passed to
                // a Raku-level routine) does not match `with_array_mut`, so
                // `@a[0, 1]:delete:p` reported the right pairs but deleted
                // nothing.
                let was_array = self
                    .env_root_descended_mut(var_name)
                    .and_then(|mut entry| {
                        entry.with_array_mut(|live, _| {
                            let hole_value =
                                Value::package(crate::symbol::Symbol::intern(&hole_type));
                            let arr = crate::value::gc_data_mut(live);
                            for i in &leaves {
                                if *i >= 0 && (*i as usize) < arr.len() {
                                    arr.replace_elem_raw(*i as usize, hole_value.clone());
                                }
                            }
                        })
                    })
                    .is_some();
                if was_array {
                    // The slots are holes only once the delete bookkeeping
                    // records them, exactly as for a plain `:delete`: an
                    // un-recorded type object is an element that exists.
                    let idx = Value::array(leaves.iter().map(|i| Value::int(*i)).collect());
                    self.finish_array_slot_delete(crate::vm::StorePlace::Named, var_name, &idx);
                    // Sync the env mutation back to the local slot (dual store) so
                    // a later read of the array observes the deletion.
                    self.writeback_multidim_var_to_local(var_name);
                }
            }

            // A subscript on anything but an `@` variable (`$a[1]:delete:p`,
            // `%h<x>[1]`, a sigilless `a[1]`) names no variable: delete from
            // the array itself, which its container shares.
            if delete_after && named.is_none() {
                let source = if target_is_real_array { &target } else { &args[0] };
                crate::vm::delete_unnamed_array_slots(source, &leaves)?;
            }

            if !is_multi {
                let (key, mut value, exists) =
                    resolve_positional_scalar(&data_snap, missing_value, &indices[0]);
                if !keep_missing && !exists {
                    return Ok(Value::array(Vec::new()));
                }
                // ADR-0036 slice 2: a mutable real array (not a List/Range/Seq
                // coerced to one) hands `:p`/`:kv` the element's live Scalar
                // container instead of a snapshot, so `.value = X` / the kv
                // list's `[1] = X` write through to the array and a later
                // `@a[i] = Y` is visible through the pair/list. Skip this for a
                // `:delete` companion: the live element has already been
                // overwritten with a hole above, so the container-aware read
                // would hand out the *post-delete* hole instead of the
                // pre-delete snapshot value the adverb must report.
                if exists
                    && !delete_after
                    && target_is_real_array
                    && matches!(kind, "p" | "kv")
                    && let ValueView::Int(i) = key.view()
                    && i >= 0
                    && let Some(cell) = target.array_slot_ref(i as usize, true)
                {
                    value = cell;
                }
                let key = written.unwrap_or(key);
                return Ok(match kind {
                    "kv" => Value::array(vec![key, value]),
                    "p" => Value::value_pair(key, value),
                    "k" => key,
                    "v" => value.deitemize_for_sigil_bind(),
                    _ => Value::NIL,
                });
            }
            let out = Self::format_positional_slice_level(
                &data_snap,
                missing_value,
                &indices,
                kind,
                keep_missing,
                (target_is_real_array && !delete_after).then_some(&target),
                delete_after.then_some(&mut Default::default()),
            );
            return Ok(Value::array(out));
        }

        let mut rows: Vec<(Value, Value, bool)> = Vec::with_capacity(indices.len());
        // `%h<1>:k` reports the word as `val` reads it, `%h{"1"}:k` the string.
        let written_as_words = args.iter().skip(5).any(|a| {
            matches!(a.view(), ValueView::Str(s) if s.as_ref() == crate::ast::SUBSCRIPT_WORDS_MARKER)
        });
        let reported_key = |idx: &Value| {
            if written_as_words { subscript_key_value(idx) } else { idx.clone() }
        };
        // The keys a hash files the rows under, for a `:delete`.
        let mut storage_keys: Vec<String> = Vec::new();
        if assoc_on_non_associative {
            let missing = any_at_key_value(&target);
            for idx in &indices {
                rows.push((reported_key(idx), missing.clone(), false));
            }
            return Ok(format_adverb_rows(rows, kind, keep_missing, is_multi));
        }
        match target.view() {
            // A `Pair` does `Associative`: its own key reads back its value and
            // every other key is missing (with the plain `Nil` of an absent
            // entry, not the `Any.AT-KEY` failure a non-Associative gets).
            ValueView::Pair(..) | ValueView::ValuePair(..) => {
                let (pair_key, pair_value) = match target.view() {
                    ValueView::Pair(k, v) => (k.to_string(), v.clone()),
                    ValueView::ValuePair(k, v) => (k.to_string_value(), (*v).clone()),
                    _ => unreachable!("guarded by the arm pattern"),
                };
                for idx in &indices {
                    let exists = idx.to_string_value() == pair_key;
                    let value = if exists {
                        pair_value.clone()
                    } else {
                        Value::NIL
                    };
                    rows.push((reported_key(idx), value, exists));
                }
            }
            ValueView::Hash(map) => {
                // The missing-key default comes from the Hash's *value type* — read
                // it from the container value itself (via container metadata /
                // `is default`) so it survives rebinding (e.g. `for %i -> %h {...}`
                // where the loop variable has no type constraint). Fall back to the
                // declared variable's type constraint, then Any.
                let missing_default = self
                    .container_default(&target)
                    .or_else(|| {
                        self.types.container_type_metadata(&target)
                            .map(|info| Value::package(Symbol::intern(&info.value_type)))
                    })
                    .or_else(|| {
                        var_name
                            .as_ref()
                            .and_then(|name| self.var_type_constraint(name))
                            .map(|t| Value::package(Symbol::intern(&t)))
                    })
                    .unwrap_or_else(|| Value::package(crate::symbol::wk::any()));
                let missing_default = match quanthash_source.as_ref().map(Value::view) {
                    Some(ValueView::Set(..)) => Value::FALSE,
                    Some(_) => Value::int(0),
                    None if target.is_immutable_map() => Value::NIL,
                    None => missing_default,
                };
                // Object hashes (`my %h{Int}`) store `.WHICH`-encoded keys, so
                // the subscript value must be encoded the same way to find the
                // entry; the *displayed* key is the original typed subscript.
                let is_object_hash = map.key_type.is_some();
                let key_name = if is_multi {
                    None
                } else {
                    self.subscript_key_variable()
                };
                let mut deleted = rustc_hash::FxHashSet::default();
                for idx in &indices {
                    let word = if is_object_hash {
                        // The key as written is the one reported.
                        let key = self.coerced_hash_index(&target, idx.clone())?;
                        self.require_hash_key_type(&map, &key)?;
                        key
                    } else {
                        self.hash_key_through_user_str(&target, idx.clone())?
                    };
                    // A type object is the key "", with a warning for each
                    // lookup: one that finds an entry reads it again.
                    let word = if !is_object_hash && Self::key_runs_str(&word.deref_container()) {
                        // `:!k` answers the keys as written and looks nothing up.
                        let text = if kind == "k" && keep_missing && !delete_after {
                            String::new()
                        } else {
                            self.plain_hash_key_of(&word, key_name.as_deref())?
                        };
                        if kind != "k" && map.contains_key(&text) {
                            self.plain_hash_key_of(&word, key_name.as_deref())?;
                        }
                        Value::str(text)
                    } else {
                        word
                    };
                    let key_str = hash_storage_key(is_object_hash, &word);
                    storage_keys.push(key_str.clone());
                    let key = if is_object_hash {
                        idx.clone()
                    } else {
                        reported_key(idx)
                    };
                    // A key deleted as it was read is gone the second time.
                    let gone = delete_after && !deleted.insert(key_str.clone());
                    let exists = !gone && map.contains_key(&key_str);
                    let mut value = map
                        .get(&key_str)
                        .filter(|_| !gone)
                        .cloned()
                        .unwrap_or_else(|| missing_default.clone());
                    // ADR-0036 slice 2: a genuine backing Hash (not a QuantHash
                    // `.hash` projection or an AT-KEY snapshot) hands `:p`/`:kv`
                    // the entry's live container instead of a cloned value, so
                    // `.value = X` / the kv list's `[1] = X` write through.
                    if exists
                        && !delete_after
                        && target_is_real_hash
                        && (matches!(kind, "p" | "kv") || (kind == "v" && is_multi))
                        && let Some(cell) = target.hash_slot_ref(&key_str, true)
                    {
                        value = cell;
                    }
                    // A delete reports the value that was removed. Its
                    // result must not retain a write path to a bound entry.
                    if delete_after {
                        value = value.into_deref();
                    } else if quanthash_source.is_some() {
                        value = value.deref_container().descalarize().clone();
                    }
                    rows.push((key, value, exists));
                }
            }
            _ => return Ok(Value::NIL),
        }

        // A subscript that names no key it holds removes nothing, which no
        // immutable value refuses.
        let delete_after = delete_after && (keep_missing || rows.iter().any(|row| row.2));
        if delete_after {
            crate::runtime::refuse_map_removal(target.descalarize())?;
        }
        // Hash `:delete` companion (arrays handled in the positional path above).
        // A blessed Associative instance deletes through its DELETE-KEY protocol
        // (its storage is not the snapshot Hash built above).
        if delete_after && let Some(inst) = assoc_instance.as_ref() {
            // An object with its own `DELETE-KEY` answers the value it removed.
            let own = self.declares_element_accessor(inst, "DELETE-KEY");
            for (idx, row) in indices.iter().zip(rows.iter_mut()) {
                if !row.2 && !keep_missing {
                    continue;
                }
                // The elements of an `is Hash` instance are its storage's.
                if !own
                    && let Some(mut storage) =
                        crate::vm::vm_storage_backed_instance::backing_container(inst)
                {
                    if storage.is_immutable_map() {
                        return Err(crate::vm::vm_storage_backed_instance::map_keeps_values(inst));
                    }
                    Self::delete_from_storage(&mut storage, idx.clone())?;
                    continue;
                }
                let removed =
                    self.call_method_with_values(inst.clone(), "DELETE-KEY", vec![idx.clone()])?;
                if own {
                    row.1 = removed;
                }
            }
        } else if delete_after && let Some(stash) = stash_source {
            for idx in &indices {
                if let Some(removed) = self.delete_from_stash(&stash, idx) {
                    removed?;
                }
            }
        } else if delete_after && let Some(source) = quanthash_source {
            // `$qh{...}:delete:k` and friends: the rows above were read from the
            // `.hash` projection, so remove the keys from the QuantHash itself,
            // through its shared backing node -- the same removal (and the same
            // refusal for an immutable Set/Bag/Mix) the plain `:delete` does.
            let ro_type = match source.view() {
                ValueView::Mix(_, false) => Some("Mix"),
                ValueView::Set(_, false) => Some("Set"),
                ValueView::Bag(_, false) => Some("Bag"),
                _ => None,
            };
            if let Some(typename) = ro_type {
                let repr = crate::runtime::utils::gist_value(&source);
                return Err(RuntimeError::assignment_ro_typename(typename, &repr));
            }
            let mut container = source;
            Self::delete_from_container(&mut container, Value::array(indices.clone()), "Any")?;
        } else if delete_after
            && !is_hash_behind_instance
            && let Some(var_name) = var_name.as_ref()
            // Read/write THROUGH a shared `ContainerRef` cell: `%h` is boxed
            // into one by a `:=` rebind, an rw / `\(...)` capture, or simply by
            // being passed to a Raku-level routine. A raw `env.get_mut` then
            // hands `with_hash_mut` the CELL, which does not match
            // `ValueView::Hash`, so the whole `:delete` half of an adverb pair
            // (`%h<a c>:delete:p`, `:delete:k`, ...) was silently dropped while
            // the `:p`/`:k` half still answered correctly.
            && let Some(mut entry) = self.env_root_descended_mut(var_name)
        {
            entry.with_hash_mut(|map| {
                let h = crate::value::gc_data_mut(map);
                for key in &storage_keys {
                    h.remove(key);
                }
            });
        } else if delete_after
            && (var_name.is_none() || is_hash_behind_instance)
            && target_is_real_hash
        {
            // A subscript on a non-`%` expression (`$h<a b>:delete:kv` over a
            // scalar holding a Hash, `($x // {})<a>:delete:k`) names no
            // variable, but the Hash value is the shared container itself, so
            // remove the keys from it directly.
            let mut container = target.clone();
            container.with_hash_mut(|map| {
                let h = crate::value::gc_data_mut(map);
                for key in &storage_keys {
                    h.remove(key);
                }
            });
        }

        Ok(format_adverb_rows(rows, kind, keep_missing, is_multi))
    }




    /// One level of a positional slice adverb (`:k`/`:v`/`:p`/`:kv`) applied to
    /// `data`. A *nested* index element (a sub-list/Range) recurses and becomes
    /// ONE nested list element in the output, preserving the index tree's shape;
    /// a scalar index contributes its formatted key/value entries in place.
    ///
    /// `live_target` is `Some(&target)` when `data` is a snapshot of a genuine
    /// *mutable* real array (ADR-0036 slice 2): a `p`/`kv` row for an existing
    /// index then hands out the element's live `array_slot_ref` container
    /// instead of the snapshot value, so the pair/list aliases the source
    /// array. `None` for an immutable source (List/Range/Seq) or a caller that
    /// only wants plain values (e.g. the `:delete` snapshot format above).
    ///
    /// `deleted` is the set of indices already reported when each index is
    /// deleted as it is read: naming one again finds nothing there.
    pub(crate) fn format_positional_slice_level(
        data: &ArrayData,
        missing_value: PositionalMissing<'_>,
        indices: &[Value],
        kind: &str,
        keep_missing: bool,
        live_target: Option<&Value>,
        mut deleted: Option<&mut rustc_hash::FxHashSet<i64>>,
    ) -> Vec<Value> {
        let mut out = Vec::new();
        for idx in indices {
            if let Some(sub) = Self::nested_index_elements(idx) {
                let sub_out = Self::format_positional_slice_level(
                    data,
                    missing_value,
                    &sub,
                    kind,
                    keep_missing,
                    live_target,
                    deleted.as_deref_mut(),
                );
                // A part that finds nothing leaves nothing in the slice.
                if !sub_out.is_empty() {
                    out.push(Value::array(sub_out));
                }
                continue;
            }
            let (key, mut value, mut exists) =
                resolve_positional_scalar(data, missing_value, idx);
            if exists
                && let Some(deleted) = deleted.as_deref_mut()
                && let ValueView::Int(i) = key.view()
                && !deleted.insert(i)
            {
                value = missing_value.value_for(i);
                exists = false;
            }
            if !keep_missing && !exists {
                continue;
            }
            if exists
                && matches!(kind, "p" | "kv" | "v")
                && let Some(t) = live_target
                && let ValueView::Int(i) = key.view()
                && i >= 0
                && let Some(cell) = t.array_slot_ref(i as usize, true)
            {
                value = cell;
            }
            let key = if crate::vm::vm_positional_index_key::is_int_as_written(idx) {
                idx.clone()
            } else {
                key
            };
            match kind {
                "kv" => {
                    out.push(key);
                    out.push(value);
                }
                "p" => out.push(Value::value_pair(key, value)),
                "k" => out.push(key),
                "v" => out.push(value),
                _ => {}
            }
        }
        out
    }

    /// If `idx` is a nested sub-slice (a non-itemized list / Seq / Range used as
    /// an index element), return its direct elements for recursion; else `None`
    /// (it is a scalar leaf index).
    pub(crate) fn nested_index_elements(idx: &Value) -> Option<Vec<Value>> {
        match idx.view() {
            ValueView::Array(items, kind) if !kind.is_itemized() => Some(items.to_vec()),
            ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
                Some(items.to_vec())
            }
            _ if idx.is_range() => Some(crate::runtime::utils::value_to_list(idx)),
            _ => None,
        }
    }


    /// Collect every *leaf* integer index of a (possibly nested) slice index tree,
    /// for `:delete` to remove each addressed slot.
    pub(crate) fn collect_slice_leaf_indices(indices: &[Value], out: &mut Vec<i64>) {
        for idx in indices {
            if let Some(sub) = Self::nested_index_elements(idx) {
                Self::collect_slice_leaf_indices(&sub, out);
                continue;
            }
            out.push(leaf_position(idx));
        }
    }
}

/// The import-set chain the compiler noted in the arguments `args` of a
/// subscript with adverbs.
// Cost: O(a), a = arguments.
pub(super) fn lexical_chain_of_subscript(args: &[Value]) -> Option<u32> {
    args.iter().skip(4).find_map(|a| match a.view() {
        ValueView::Str(s) => s
            .strip_prefix(crate::ast::SUBSCRIPT_LEXICAL_CHAIN_MARKER)?
            .parse::<u32>()
            .ok(),
        _ => None,
    })
}

/// Throw X::Adverb for conflicting/unknown subscript adverbs.
pub(super) fn builtin_subscript_adverb_error(args: &[Value]) -> Result<Value, RuntimeError> {
    if args.len() < 3 {
        return Err(RuntimeError::new(
            "__mutsu_subscript_adverb_error: missing arguments",
        ));
    }
    let mut what = args[0].to_string_value();
    let spelled = args[1].to_string_value();
    let source = args
        .get(2)
        .and_then(container_descriptor_source)
        .unwrap_or(spelled);
    // A value that no variable holds is named by its type.
    let source = match args.get(2) {
        Some(target) if source.is_empty() => {
            crate::value::type_name::value_type_name(target).to_string()
        }
        _ => source,
    };
    let mut nogo: Vec<String> = Vec::new();
    let mut unexpected: Vec<String> = Vec::new();
    for arg in args.iter().skip(3) {
        let s = arg.to_string_value();
        if let Some(name) = s.strip_prefix("__nogo__") {
            nogo.push(name.to_string());
        } else if let Some(name) = s.strip_prefix("__unexpected__") {
            unexpected.push(name.to_string());
        }
    }
    // A conflicting (nogo) combination is reported by the slice candidate as
    // plain "slice"; the bracket-specific "{} slice"/"[] slice" descriptor is
    // only used for a pure unknown-adverb error on a zen slice.
    if !nogo.is_empty() && (what == "{} slice" || what == "[] slice") {
        what = "slice".to_string();
    }
    // Both the conflicting-adverb (`nogo`) and unknown-adverb (`unexpected`)
    // cases must surface as a typed X::Adverb so `throws-like X::Adverb` and
    // attribute matching (.what/.source/.nogo/.unexpected) work.
    // The refusal is a `Failure`: it throws when it is used or sunk, not when
    // it is stored.
    Ok(crate::runtime::native_io::fs_errors::open_error_failure(
        RuntimeError::x_adverb(&what, &source, &nogo, &unexpected),
    ))
}

impl Interpreter {
    /// The variable the key of the running subscript adverb was read from, as
    /// a warning about the key names it (`$k` in `%h{$k}:p`).
    // Cost: as `named_operand_container`.
    fn subscript_key_variable(&self) -> Option<String> {
        let sources = self.dispatch.call_arg_sources.as_ref()?;
        let name = sources.get(1)?.as_deref()?;
        if name.starts_with(['$', '@', '%', '&']) {
            return None;
        }
        self.named_operand_container(Symbol::intern(&format!("${name}")))
    }
}

/// The captures a subscript adverb on the Match `target` reads: its
/// positional captures under `[...]`, its named-capture map otherwise.
/// `None` when `target` is no Match.
// Cost: O(c), c = captures, to copy them out.
fn match_subscript_view(target: &Value, positional: Option<bool>) -> Option<Value> {
    target.match_named()?;
    if positional == Some(true) {
        Some(target.match_positional_list(true))
    } else {
        target.match_named_map()
    }
}

/// Format the resolved `(key, value, exists)` rows of an associative slice
/// adverb. A row that is missing is dropped unless the adverb was negated
/// (`keep_missing`); a single-key subscript yields the bare entry, a slice a
/// list of them.
fn format_adverb_rows(
    rows: Vec<(Value, Value, bool)>,
    kind: &str,
    keep_missing: bool,
    is_multi: bool,
) -> Value {
    if !is_multi {
        let Some((key, value, exists)) = rows.into_iter().next() else {
            return Value::NIL;
        };
        if !keep_missing && !exists {
            return Value::array(Vec::new());
        }
        return match kind {
            "kv" => Value::array(vec![key, value]),
            "p" => Value::value_pair(key.descalarize().clone().deitemize_for_sigil_bind(), value),
            "k" => key,
            "v" => value.deitemize_for_sigil_bind(),
            _ => Value::NIL,
        };
    }

    let mut out = Vec::new();
    for (key, value, exists) in rows {
        if !keep_missing && !exists {
            continue;
        }
        match kind {
            "kv" => {
                push_slice_key(&mut out, key);
                out.push(value);
            }
            "p" => out.push(Value::value_pair(key, value)),
            "k" => push_slice_key(&mut out, key),
            "v" => out.push(value),
            _ => {}
        }
    }
    Value::array(out)
}

/// The key a hash files the subscript `idx` under: an object hash (`my %h{Int}`)
/// goes by the key's `.WHICH`, any other by its string.
// Cost: O(k), k = size of the key.
fn hash_storage_key(is_object_hash: bool, idx: &Value) -> String {
    if is_object_hash {
        crate::runtime::utils::value_which_key(idx)
    } else {
        idx.to_string_value()
    }
}

/// The key a subscript written as words reports: a word goes through `val()`,
/// so `%h<1>:k` is the `IntStr` `1` rather than the string `"1"`.
// Cost: O(k), k = length of the word.
fn subscript_key_value(idx: &Value) -> Value {
    match idx.view() {
        ValueView::Str(s) => {
            super::builtins_collection::builtin_val(&[Value::str(s.to_string())])
        }
        _ => idx.clone(),
    }
}

/// What `Any.AT-KEY` answers for a value that does not do `Associative`: a
/// Failure carrying "Type X does not support associative indexing.". A type
/// object is the exception — an undefined invocant answers `Any`, so
/// `Int<a>:!v` is `Any` where `5<a>:!v` is the Failure.
pub(crate) fn any_at_key_value(target: &Value) -> Value {
    match target.view() {
        ValueView::Package(_) => Value::package(crate::symbol::wk::any()),
        _ => {
            RuntimeError::assoc_indexing_failure(&crate::runtime::utils::got_type_name(target))
        }
    }
}

/// The position a leaf index of a slice names; -1 for one that is no number.
// Cost: O(1), or O(n) for a string of n characters.
fn leaf_position(idx: &Value) -> i64 {
    match idx.view() {
        ValueView::Int(i) => i,
        ValueView::Num(f) => f as i64,
        ValueView::Bool(b) => i64::from(b),
        ValueView::Enum { value, .. } => value.as_index_i64().unwrap_or(-1),
        ValueView::Mixin(inner, _) => inner.as_int().unwrap_or(-1),
        _ => idx.to_string_value().parse::<i64>().unwrap_or(-1),
    }
}

/// Adds `key` to the answer of a slice's `:k` or `:kv`. A list that is one of
/// the keys adds its elements.
// Cost: O(e), e = elements of `key`.
pub(crate) fn push_slice_key(out: &mut Vec<Value>, key: Value) {
    match key.view() {
        ValueView::Array(elements, kind) if !kind.is_itemized() => {
            out.extend(elements.iter().cloned());
        }
        _ => out.push(key),
    }
}

/// Resolve one scalar index against `data`, returning `(key, value, exists)`.
/// Out-of-range or unfilled slots report the container's `missing_value` with
/// `exists = false`. `exists` is `ArrayData::hole_at` negated -- the same
/// predicate `:exists` uses, so `@a[0]:v` and `@a[0]:exists` cannot disagree
/// about whether a slot holds a gap marker or a real value.
fn resolve_positional_scalar(
    data: &ArrayData,
    missing_value: PositionalMissing<'_>,
    idx: &Value,
) -> (Value, Value, bool) {
    let i = leaf_position(idx);
    let key = Value::int(i);
    if i < 0 || i as usize >= data.len() {
        return (key, missing_value.value_for(i), false);
    }
    let ui = i as usize;
    (key, data[ui].clone(), !data.hole_at(ui))
}
