//! VM-native construction for the aggregate built-in constructors `Array`/`List`/
//! `Positional`/`array` and `Hash`/`Map`.
//!
//! These are `&mut self` (shaped-dimension parsing, parameterized type checks, and
//! container-metadata tagging), so unlike the pure-data static constructors they
//! cannot live in `try_native_builtin_construct`. Following the QuantHash pattern
//! (`methods_quanthash_ctor.rs`), the construction logic is extracted here once and
//! called from *both* the interpreter's `dispatch_new` arms and the VM fast path
//! (`try_native_aggregate_construct_for_package`) — a true single implementation,
//! byte-identical between the two.

use std::collections::HashMap;

use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::ValueMap;
use crate::value::{RuntimeError, Value, ValueView};

impl Interpreter {
    /// Construct an `Array`/`List`/`Positional`/`array` from `.new` arguments.
    ///
    /// Handles the native `array` type-parameter requirement, shaped arrays
    /// (`:shape(...)` + `:data`/positional population, with the X::Assignment shape
    /// errors), Slip/Range/Seq flattening, parameterized type checks
    /// (`Array[Int].new` → `X::TypeCheck::Assignment`) and container-metadata
    /// tagging for typed arrays. The caller has already resolved any parametric
    /// type name into `base_class_name` + `type_args`.
    // Cost: O(k), k = elements supplied (flattened and copied into the new container).
    pub(crate) fn try_native_array_construct(
        &mut self,
        class_name: Symbol,
        base_class_name: &str,
        type_args: &Option<Vec<String>>,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // native `array` requires a type parameter (e.g. array[int].new)
        if base_class_name == "array" && type_args.is_none() {
            return Err(RuntimeError::new(
                "Must use a native array with a type parameter (e.g. array[int].new)",
            ));
        }
        if let Some(shape) = self.types.jagged_dims_from_new_args(args)? {
            let data = args.iter().find_map(|arg| match arg.view() {
                ValueView::Pair(name, value) if name == "data" => Some(value.clone()),
                _ => None,
            });
            let data = data.or_else(|| {
                let positional: Vec<Value> = args
                    .iter()
                    .filter(|arg| !arg.is_string_pair_value())
                    .cloned()
                    .collect();
                (!positional.is_empty()).then(|| Value::array(positional))
            });
            return self.construct_jagged_array(&shape, data, type_args);
        }
        if let Some(dims) = self.types.shaped_dims_from_new_args(args)? {
            // Check for :data argument to populate the shaped array
            let data = args.iter().find_map(|arg| match arg.view() {
                ValueView::Pair(name, value) if name == "data" => Some(value.clone()),
                _ => None,
            });
            let has_data_arg = data.is_some();
            // `my @t[4] = $proxy` stores the elements of what the
            // Proxy fetches.
            let data = match data {
                Some(data) => {
                    let data = self.auto_fetch_proxy(&data)?.into_deref();
                    let data = match data.view() {
                        ValueView::Mixin(inner, _) if inner.is_array_view_value() => {
                            inner.as_ref().clone()
                        }
                        _ => data,
                    };
                    // An object of an `is Array` class, or one with its own
                    // `iterator`, stands for its elements, out of a `$` too.
                    let data = data.with_instance_itemized(false);
                    Some(match self.array_assign_decomposed_instance(&data)? {
                        Some(elements) => elements,
                        None => data,
                    })
                }
                None => None,
            };
            // If no :data, collect positional (non-Pair) args as data
            let data = if data.is_none() {
                let positional: Vec<Value> = args
                    .iter()
                    .filter(|arg| !arg.is_string_pair_value())
                    .cloned()
                    .collect();
                if positional.is_empty() {
                    None
                } else {
                    Some(Value::array(positional))
                }
            } else {
                data
            };
            // `array[int].new(:shape(5))` allocates five real `0`s, not five
            // holes, so seed the unset cells from the element type rather than
            // leaving the untyped `Any` marker behind.
            let seed = Self::native_fill_for_constraint(
                type_args.as_ref().and_then(|ta| ta.first()).map(|s| &**s),
            );
            let mut shaped = crate::runtime::methods_signature_shaped::make_shaped_array_seeded(&dims, &seed)?;
            if let Some(ref data_val) = data
                && let Some(source_shape) = crate::runtime::utils::shaped_array_shape(data_val)
                && source_shape != dims
            {
                return Err(RuntimeError::array_shape_mismatch(&source_shape, &dims));
            }
            if let Some(data_val) = data {
                // `my @a[2;2] = $rows`: a scalar container holding the List is
                // the List (PDF::Grammar's `xref-section`).
                let data_val = data_val.deref_container();
                let data_val = match data_val.view() {
                    ValueView::Scalar(inner) => inner.clone(),
                    _ => data_val,
                };
                let data_val = self.own_seq_for_store(data_val, '@')?;
                // A row may be a List that has not read its elements yet
                // (`.map({ ... }).List`).
                self.reify_unread_lists(&data_val)?;
                // Populate the shaped array with data
                let data_items = match data_val.view() {
                    ValueView::Array(items, ..) => items.to_vec(),
ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => items.to_vec(),
                    ValueView::Slip(items) => items.to_vec(),
                    ValueView::Range(..)
                    | ValueView::RangeExcl(..)
                    | ValueView::RangeExclStart(..)
                    | ValueView::RangeExclBoth(..)
                    | ValueView::GenericRange { .. } => crate::runtime::value_to_list(&data_val),
                    // `my @a[2] = %h` takes the pairs, as `my @a = %h` does.
                    ValueView::Hash(_) if has_data_arg => {
                        crate::runtime::value_to_list(&data_val.clone().deitemize_element())
                    }
                    _ => vec![data_val.clone()],
                };
                // The elements of a one-dimensional array: a lone argument of
                // `.new` is the list of them (`Array.new(:shape(2), [1, 2])`),
                // any other value is one element.
                let data_items = if dims.len() == 1 {
                    let lone = !has_data_arg && data_items.len() == 1;
                    let mut flat = Vec::new();
                    for item in data_items {
                        match item.view() {
                            ValueView::Slip(inner) => flat.extend(inner.iter().cloned()),
                            ValueView::Array(..)
                            | ValueView::Seq(_)
                            | ValueView::HyperSeq(_)
                            | ValueView::RaceSeq(_)
                            | ValueView::Range(..)
                            | ValueView::RangeExcl(..)
                            | ValueView::RangeExclStart(..)
                            | ValueView::RangeExclBoth(..)
                            | ValueView::GenericRange { .. }
                                if lone =>
                            {
                                flat.extend(crate::runtime::value_to_list(&item));
                            }
                            _ => flat.push(crate::builtins::method_table::stored_element(item)),
                        }
                    }
                    flat
                } else {
                    // A row given as a Range or Seq (`my @r[1;3] = [1..3,]`) is
                    // that row's list of values, as any iterable row is.
                    data_items
                        .into_iter()
                        // An element that a reference was taken to (`$l[*]`,
                        // `my $x := @a[0]`) is a cell.
                        .map(Value::into_deref)
                        .map(|item| match item.view() {
                            ValueView::Scalar(inner)
                                if inner.is_range()
                                    || inner.holds_seq_body() =>
                            {
                                inner.clone()
                            }
                            _ => item,
                        })
                        .map(|item| match item.view() {
                            ValueView::Seq(_)
                            | ValueView::HyperSeq(_)
                            | ValueView::RaceSeq(_)
                            | ValueView::Range(..)
                            | ValueView::RangeExcl(..)
                            | ValueView::RangeExclStart(..)
                            | ValueView::RangeExclBoth(..)
                            | ValueView::GenericRange { .. } => {
                                Value::real_array(crate::runtime::value_to_list(&item))
                            }
                            _ => item,
                        })
                        .collect()
                };
                if let ValueView::Array(items, is_arr) = shaped.view() {
                    let dim_size = dims[0];
                    // For multi-dim arrays, check if data has flat items
                    // (X::Assignment::ToShaped) or too many items for the
                    // first dimension.
                    if dims.len() > 1
                        && data_items
                            .iter()
                            .any(|v| !matches!(v.view(), ValueView::Array(..) | ValueView::Nil))
                    {
                        return Err(RuntimeError::assignment_to_shaped(&dims));
                    }
                    if data_items.len() > dim_size {
                        return Err(RuntimeError::new(format!(
                            "Index {} for dimension 1 out of range (must be 0..{})",
                            data_items.len() - 1,
                            dim_size - 1
                        )));
                    }
                    let mut new_items = items.as_ref().clone();
                    for (i, val) in data_items.into_iter().enumerate() {
                        // For multi-dim: check sub-array size
                        if dims.len() > 1
                            && let ValueView::Array(sub_items, ..) = val.view()
                            && sub_items.len() > dims[1]
                        {
                            return Err(RuntimeError::new(format!(
                                "Index {} for dimension 2 out of range (must be 0..{})",
                                sub_items.len() - 1,
                                dims[1] - 1
                            )));
                        }
                        // A shaped-array row is a mutable sub-Array: normalize a
                        // List/Seq row (e.g. `<a b>`) to `ArrayKind::Array` so it
                        // renders as `[...]` and behaves like the `[a, b]` form.
                        use crate::value::ArrayKind;
                        let val = if dims.len() > 1 && matches!(
                            val.view(),
                            ValueView::Array(_, ArrayKind::List | ArrayKind::ItemList)
                        ) {
                            let (items, _) = val.into_array().unwrap();
                            Value::array_with_kind(items, ArrayKind::Array)
                        } else {
                            val
                        };
                        // A row of a multi-dimensional array is itself shaped
                        // (`@a[1].shape` is the row shape, `@a[1]` its view,
                        // #19282): build it as the declaration builds rows.
                        let mut val = if dims.len() > 1 && matches!(val.view(), ValueView::Array(..)) {
                            let rest: Vec<Value> =
                                dims[1..].iter().map(|&d| Value::int(d as i64)).collect();
                            let shape = if rest.len() == 1 {
                                rest[0].clone()
                            } else {
                                Value::array(rest)
                            };
                            self.try_native_array_construct(
                                class_name,
                                base_class_name,
                                type_args,
                                &[
                                    Value::pair("shape".to_string(), shape),
                                    Value::pair("data".to_string(), val),
                                ],
                            )?
                        } else if base_class_name == "array"
                            && let Some(ty) = type_args.as_ref().and_then(|ta| ta.first())
                        {
                            let mut item = self.native_array_items(ty, vec![val])?;
                            let val = item.pop().unwrap_or(Value::NIL);
                            Self::wrap_native_int_by_constraint(ty, val)?
                        } else {
                            val
                        };
                        if dims.len() > 1 {
                            crate::value::shaped_array::mark_row_view(&mut val);
                        }
                        if i < new_items.len() {
                            new_items.replace_elem_raw(i, val);
                            // A written cell is assigned, even when it holds
                            // the `Any` marker (`my Int @a[2] = 1, Any`):
                            // only the cells the data does not reach stay
                            // holes (#20966).
                            new_items.mark_initialized(i);
                        }
                    }
                    let mut result = Value::array_with_kind(crate::gc::Gc::new(new_items), is_arr);
                    crate::runtime::utils::mark_shaped_array(&result, Some(&dims));
                    // Register type metadata for typed shaped arrays (e.g. array[str].new(:shape(5), ...))
                    if let Some(ta) = type_args
                        && let Some(constraint) = ta.first()
                    {
                        let info = crate::runtime::ContainerTypeInfo {
                            value_type: constraint.clone(),
                            key_type: None,
                            declared_type: Some(if base_class_name == "array" {
                                format!("array[{constraint}]")
                            } else {
                                class_name.resolve()
                            }),
                        };
                        result = self.tag_container_metadata(result, info);
                    }
                    return Ok(result);
                }
            }
            // Register type metadata for typed shaped arrays (e.g. array[str].new(:shape(5)))
            if let Some(ta) = type_args
                && let Some(constraint) = ta.first()
            {
                let info = crate::runtime::ContainerTypeInfo {
                    value_type: constraint.clone(),
                    key_type: None,
                    declared_type: Some(if base_class_name == "array" {
                        format!("array[{constraint}]")
                    } else {
                        class_name.resolve()
                    }),
                };
                shaped = self.tag_container_metadata(shaped, info);
            }
            return Ok(shaped);
        }
        // A named argument is no element: `new` takes the positionals.
        let elements: Vec<Value>;
        let args = if args.iter().any(Value::is_string_pair_value) {
            elements = args
                .iter()
                .filter(|arg| !arg.is_string_pair_value())
                .cloned()
                .collect();
            &elements[..]
        } else {
            args
        };
        if base_class_name == "array"
            && let [range] = args
            && let Some(ty) = type_args.as_ref().and_then(|ta| ta.first())
        {
            Self::check_native_array_range(ty, range)?;
        }
        let mut items = Vec::new();
        for arg in args {
            match arg.view() {
                ValueView::Slip(vals) => items.extend(vals.iter().cloned()),
                // Ranges and sequences passed to `.new` flatten into
                // their elements (e.g. `array[num].new(1e0..10e0)`); not for
                // `List.new`, a `**@` slurpy that keeps each argument whole.
                ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
                | ValueView::Seq(_)
                | ValueView::HyperSeq(_)
                | ValueView::RaceSeq(_)
                | ValueView::LazyList(_)
                    if base_class_name != "List"
                        // One of several arguments of `Array.new` stays whole.
                        && (args.len() == 1 || !matches!(base_class_name, "Array" | "array"))
                        && !arg.is_item_seq() =>
                {
                    // `Array.new(s)` iterates its one Seq, which consumes it.
                    let arg = if args.len() == 1 {
                        self.own_seq_for_store(arg.clone(), '@')?
                    } else {
                        arg.clone()
                    };
                    items.extend(crate::runtime::utils::value_to_list(&arg));
                }
                // `Array.new(|c)` slurps with `+@`, so the single-argument rule
                // applies: `Array.new((1,2))`, `Array.new([1,2])` and
                // `Array.new(@a)` are all two elements, while
                // `Array.new(@a, 3)` keeps `@a` whole (the `**@`-style behaviour
                // the arm above documents) and `List.new((1,2))` — a `**@`
                // slurpy — stays one element. An itemized `$(...)`/`$[...]` is a
                // single value and is never unwrapped by the rule.
                ValueView::Array(_, kind)
                    if matches!(base_class_name, "Array" | "array")
                        && args.len() == 1
                        && !kind.is_itemized() =>
                {
                    items.extend(crate::runtime::utils::value_to_list(arg));
                }
                // One hash or set is the list of its Pairs.
                ValueView::Hash(_)
                | ValueView::Set(..)
                | ValueView::Bag(..)
                | ValueView::Mix(..)
                    if base_class_name == "Array"
                        && args.len() == 1
                        && !arg.hash_is_itemized() =>
                {
                    items.extend(crate::runtime::utils::value_to_list(arg));
                }
                // A native array's one-argument `new` takes any Iterable,
                // itemized or not, and stores its elements -- a `$[...]`, a
                // `$(...)` or a Blob/Buf (`array[uint8].new($buf)`), as
                // rakudo's `array.new(\values)` does.
                ValueView::Array(..)
                    if base_class_name == "array" && args.len() == 1 =>
                {
                    items.extend(crate::runtime::utils::value_to_list(
                        &crate::value::flat::deitemize_flat_operand(arg),
                    ));
                }
                ValueView::Instance { .. }
                    if base_class_name == "array"
                        && args.len() == 1
                        && let Some(bytes) = Self::buf_as_byte_items(arg) =>
                {
                    items.extend(bytes);
                }
                _ => items.push(arg.clone()),
            }
        }
        // Type check for typed arrays (e.g. Array[Int].new(...))
        // Skip for native types (int8, num32, etc.) which coerce rather than check
        if let Some(ta) = type_args
            && let Some(constraint) = ta.first()
            && constraint.starts_with(char::is_uppercase)
        {
            // `Nil` stands for the element type.
            if base_class_name == "Array" && !constraint.ends_with(":D") {
                for item in items.iter_mut().filter(|item| item.is_nil()) {
                    *item = Value::package(Symbol::intern(constraint));
                }
            }
            self.check_typed_array_items(constraint, &items)?;
            items = self.coerced_elements(constraint, items)?;
        }
        // A native element is stored in its width (`array[int8].new(300)`).
        if base_class_name == "array"
            && let Some(ty) = type_args.as_ref().and_then(|ta| ta.first())
        {
            items = self
                .native_array_items(ty, items)?
                .into_iter()
                .map(|item| Self::wrap_native_int_by_constraint(ty, item))
                .collect::<Result<_, _>>()?;
        }
        let mut result = if matches!(base_class_name, "Array" | "array") {
            // Build a real (mutable) Array, not an immutable List.
            let stored = items
                .into_iter()
                .map(crate::builtins::method_table::stored_element);
            Value::real_array(stored.collect())
        } else {
            Value::array(items)
        };
        // Register type metadata for typed arrays (e.g. Array[Int].new)
        if let Some(ta) = type_args
            && let Some(constraint) = ta.first()
        {
            let info = crate::runtime::ContainerTypeInfo {
                value_type: constraint.clone(),
                key_type: None,
                declared_type: Some(if base_class_name == "array" {
                    format!("array[{constraint}]")
                } else {
                    class_name.resolve()
                }),
            };
            result = self.tag_container_metadata(result, info);
        }
        // ADR-0049 slice 2: decay a `Nil` argument to the constructed array's
        // own default (untyped -> `Any`, typed -> the tagged element type
        // above) -- `Array.new(Nil)[0].WHAT` is `(Any)`, not `Nil`.
        result = self.decay_nil_container_elements(result);
        Ok(result)
    }


    /// Construct a `Hash`/`Map` from `.new` arguments.
    ///
    /// Flattens the args into key/value pairs (named args become data — unlike the
    /// QuantHash constructors, Hash/Map do NOT strip them, matching rakudo issue
    /// #3211 / roast hash.t), applies the parameterized value-type check
    /// (`Hash[Int].new` → `X::TypeCheck::Assignment`), and tags container metadata
    /// for typed hashes and for `Map` (always records the `Map` declared type).
    pub(crate) fn try_native_hash_construct(
        &mut self,
        class_name: Symbol,
        type_args: &Option<Vec<String>>,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if class_name == crate::sym!("Map")
            && let [code] = args
            && crate::builtins::map_hash_coerce::is_code_or_regex(code)
        {
            return Err(crate::builtins::map_hash_coerce::code_only_error("Map"));
        }
        // `Hash.new`/`Map.new` take `*@args` and let named arguments fall into
        // the implicit `%_`, but rakudo also honours the all-named call as data
        // — the rule, derived by probing raku, is: **named arguments are data
        // only when there is no positional argument at all**.
        //
        //   Map.new(:42a, :7c)        -> (:a(42), :c(7))   all named  -> data
        //   Map.new("b", 3, :42a)     -> (:b(3))           positional -> named dropped
        //   Map.new(@empty, :42a)     -> ()                @empty IS a positional
        //   Map.new((:42a), :7c)      -> (:a(42))          parens make it positional
        //
        // That reconciles the two data points this code has to satisfy at once:
        // roast hash.t (rakudo issue #3211) asserts `Hash.new(:42a, :666b)` eqv
        // `Hash.new((:42a, :666b))` — the all-named case, still data — while
        // `Type/Map.rakudoc`'s own "WRONG" example, `Map.new('a', 1, :b(2))`,
        // must yield just `a`. Named-ness is the call-site property of
        // ADR-0021, read off the `Pair` flavour bit.
        //
        // `Hash[T].new(a => 1)` is empty: a parameterized hash takes no named data.
        let named_are_data =
            type_args.is_none() && !args.iter().any(|a| !a.is_string_pair_value());
        // The slurpy of `Map.new` puts its items into containers of their own
        // when it was given a container or had a list to flatten; the Map keeps
        // those (#25961). `Map.new("k", 5)` holds the 5 itself.
        let is_map = class_name == crate::sym!("Map");
        let mut in_containers = false;
        let mut flat = Vec::new();
        for arg in args {
            if !named_are_data && arg.is_string_pair_value() {
                continue;
            }
            if is_map && !in_containers {
                in_containers = is_contained_or_flattened(arg);
            }
            // An object that is a hash of its own and the only argument is
            // copied entry by entry, in a variable too. `*@args` takes anything
            // else that a container holds as one item.
            let held;
            let arg = if arg.is_container_ref() || arg.is_hash_entry_ref_value() {
                held = arg.deref_container();
                let copied = args.len() == 1
                    && matches!(held.view(), ValueView::Instance { class_name, .. }
                        if self.has_user_method(class_name.as_str(), "AT-KEY"));
                if !copied {
                    flat.push(arg.clone());
                    continue;
                }
                &held
            } else {
                arg
            };
            // A blessed Associative object (`class Foo does Associative`, e.g. a
            // Hash::Agnostic tied hash) is NOT enumerable by `value_to_list`, which
            // would keep it as one scalar item and turn it into a bogus
            // `{"Foo()" => Any}` entry. Enumerate its `.pairs` so
            // `Hash.new($assoc)` copies its key/value contents, like raku. Detect
            // it by the Associative protocol (an `AT-KEY` method) rather than
            // `does Associative`, since a transitively-composed role `does` does
            // not always propagate to the type check. A plain Hash/Map already
            // flattens correctly and is left untouched.
            let assoc_instance = matches!(arg.view(), ValueView::Instance { class_name, .. }
                if self.has_user_method(class_name.as_str(), "AT-KEY"));
            if assoc_instance {
                let pairs = self.call_method_with_values(arg.clone(), "pairs", vec![])?;
                let pair_items = match pairs.view() {
                    // An Associative implementation is allowed to return a
                    // lazy Seq from `.pairs` (Hash::Agnostic does so through
                    // `keys.map`). Hash.new is an eager materialization point,
                    // so pull the Seq before reading its value view; otherwise
                    // `value_to_list` sees only the empty deferred seed.
                    ValueView::Seq(body) => self.reify_seq_body(&body)?.clone(),
                    _ => Self::value_to_list(&pairs),
                };
                flat.extend(pair_items);
            } else if matches!(arg.view(), ValueView::Instance { class_name, .. }
                if crate::runtime::utils::is_native_elems_class(class_name.as_str()))
            {
                // A Buf/Blob is Positional but not Iterable: `*@args` keeps it
                // whole (`Map.new("t", Blob.new(1, 2))` is `t => Blob:0x<01 02>`).
                flat.push(arg.clone());
            } else if matches!(
                arg.view(),
                ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
            ) {
                // Nor is a QuantHash Iterable: `Map.new(set("a"))` lacks a value.
                flat.push(arg.clone());
            } else if let ValueView::Array(items, crate::value::ArrayKind::Array) = arg.view() {
                // The elements of an Array are in containers.
                flat.extend(items.iter().cloned());
            } else {
                // `*@args` flattens nested non-itemized Lists too, so
                // `Hash.new(((0,1),(1,2)))` is `{0 => 1, 1 => 2}`.
                extend_flatten_plain_lists(&mut flat, Self::value_to_list(arg));
            }
        }
        let mut map = ValueMap::default();
        // Track the original (typed) key objects for a non-`Str`-keyed object
        // hash (`Hash[Int,Int].new(1 => 2)`) so `.keys`/`.pairs`/`.raku` report
        // the real key (`Int(1)`, not `"1"`). Populated below only when the key
        // type is a non-`Str` type.
        let mut original_keys: ValueMap = ValueMap::default();
        let hash_args = type_args.as_ref().map(|args| {
            crate::ast::hash_type_arguments::HashTypeArguments::of(args.iter().map(String::as_str))
        });
        let str_keyed = hash_args
            .and_then(|args| args.key)
            .is_none_or(|key| key == "Str");
        // The type each key is bound to: not that of a shaped hash's list.
        let key_type = hash_args
            .and_then(|args| args.key)
            .filter(|key| !key.starts_with('('))
            .map(str::to_string);
        let total = flat.len();
        let mut iter = flat.into_iter();
        while let Some(item) = iter.next() {
            // An itemized Pair (`my $p = a => 1; Hash.new(($p,))`) or a Pair held
            // in an element cell is still a Pair to rakudo's `Map.STORE`; read it
            // the way every other hash initializer does.
            let item = crate::builtins::map_hash_coerce::unwrap_contained_pair(&item);
            let (key, value) = match item.view() {
                ValueView::Pair(k, v) => (Value::str(k.clone()), v.clone()),
                ValueView::ValuePair(k, v) => ((*k).clone(), v.clone()),
                _ => {
                    // A key with no value left dies, as in rakudo's `Map.STORE`.
                    let Some(value) = iter.next() else {
                        return Err(crate::builtins::map_hash_coerce::odd_number_error(
                            total,
                            Some(&item),
                        ));
                    };
                    // The entry copies what a `Proxy` reads.
                    let value = self.fetched_copy(value)?.into_copied_element();
                    let value = if in_containers && value.is_nil() {
                        // A container holds no `Nil`.
                        Value::package(crate::sym!("Any")).into_container_ref()
                    } else if in_containers {
                        value.itemize_for_element_store().into_container_ref()
                    } else {
                        value
                    };
                    (item.clone(), value)
                }
            };
            let Some(key_type) = &key_type else {
                if str_keyed
                    && Self::key_runs_str(&key)
                    && let Some(word) = self.coerced_hash_key(&key)?
                {
                    map.insert(word, value);
                    continue;
                }
                let str_key = key.to_string_value();
                original_keys.insert(str_key.clone(), key);
                map.insert(str_key, value);
                continue;
            };
            let key = self.prepare_object_hash_key(key_type, key.deref_container())?;
            // Two keys of one text (`1` and `"1"`) are two entries.
            let place = if str_keyed {
                key.to_string_value()
            } else {
                crate::runtime::utils::value_which_key(&key)
            };
            original_keys.insert(place.clone(), key);
            map.insert(place, value);
        }
        // A Hash has element containers of its own; a Map keeps those its Pairs
        // hold.
        if !is_map {
            for value in map.values_mut() {
                *value = crate::builtins::map_hash_coerce::pair_value_for_new_hash(value);
            }
        }
        // Type check for typed hashes (e.g. Hash[Int].new("a","b") should die)
        if let Some(ta) = type_args
            && let Some(constraint) = ta.first()
            && !constraint.is_empty()
            && constraint.starts_with(char::is_uppercase)
        {
            // A `Nil` is what the hash's own containers reset to, the type
            // object of the value type (#23288).
            let nil_value = self.nominal_element_type_object(constraint);
            for value in map.values_mut() {
                if value.deref_container().is_nil() {
                    *value = nil_value.clone();
                }
                if !self.declared_type_accepts(constraint, value)? {
                    return Err(self.typecheck_assignment_failure(constraint, value, None));
                }
                if self.types.coercion_of(constraint).is_some() {
                    *value = self.coerced_element(constraint, value.clone())?;
                }
            }
        }
        // Register type metadata for typed hashes (e.g. Hash[Int].new)
        // or Map.new (always register Map declared_type)
        // A `Map`'s values are not element containers, so `Map.new` must not
        // itemize them the way `Hash.new` does: raku's
        // `Map.new((a => (1,2)))<a>.raku` is `(1, 2)`, against `{...}`'s
        // `$(1, 2)`. Same rule `.Map` coercion already follows.
        let result = if is_map {
            Value::hash_bare_values(map)
        } else {
            Value::hash(map)
        };
        if type_args.is_some() || is_map {
            let (value_type, key_type) = match hash_args {
                Some(args) => (args.value.to_string(), args.key.map(str::to_string)),
                None => (String::new(), None),
            };
            let info = crate::runtime::ContainerTypeInfo {
                value_type,
                key_type,
                declared_type: Some(class_name.resolve()),
            };
            // Attach the recorded key objects BEFORE tagging: for an object
            // hash (`Hash[Int,Int].new(1 => 2)`) `tag_container_metadata`
            // re-keys the map by each key object's `.WHICH`, so it must see
            // the real keys (a plain typed hash ignores the speculative map
            // via the `has_typed_keys` gate).
            let result = if original_keys.is_empty() {
                result
            } else {
                crate::runtime::utils::set_hash_original_keys(result, original_keys)
            };
            let mut result = self.tag_container_metadata(result, info);
            if let Some(default) = hash_args.and_then(|args| args.default) {
                let default = self.type_arg_value_from_name(default);
                result = self.tag_container_default(result, default);
            }
            // ADR-0049 slice 2: decay a `Nil` value to the tagged element type.
            return Ok(self.decay_nil_container_elements(result));
        }
        // ADR-0049 slice 2: an untyped `Hash.new`/`Map.new` decays a `Nil`
        // value to `Any` (`Hash.new("a", Nil)<a>.WHAT` is `(Any)`).
        Ok(self.decay_nil_container_elements(result))
    }

    /// The element type check of a typed array's constructor: every item must
    /// match `constraint`, else `X::TypeCheck::Assignment`.
    // Cost: O(k * t), k = items, t = one type match.
    pub(crate) fn check_typed_array_items(
        &mut self,
        constraint: &str,
        items: &[Value],
    ) -> Result<(), RuntimeError> {
        for item in items {
            if !self.declared_type_accepts(constraint, item)? {
                return Err(self.typecheck_assignment_failure(constraint, item, None));
            }
        }
        Ok(())
    }


    /// `Foo[T].new(...)` on a user class that inherits `Array` or `Hash`:
    /// construct the class's own instance, give it a backing container of type
    /// `Array[T]` / `Hash[T]` (which checks the elements, now and on later
    /// stores) and rename the instance to `Foo[T]`. `None` when `name` is not
    /// such a type.
    // Cost: O(k), k = elements supplied, plus the class's own `new`.
    pub(crate) fn construct_parameterized_container_subclass(
        &mut self,
        name: Symbol,
        args: &[Value],
        skip_user_new: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        let resolved = name.resolve();
        let (head, _) = resolved.split_once('[')?;
        if !resolved.ends_with(']') || !self.types.is_user_container_head(head) {
            return None;
        }
        let (storage_key, typed) = [
            (crate::symbol::wk::array_storage(), "Array"),
            (crate::symbol::wk::hash_storage(), "Hash"),
        ]
        .into_iter()
        .find_map(|(key, base)| Some((key, self.parameterized_container_parent(&resolved, base)?)))?;
        let head = head.to_string();
        Some((|| {
            let inst = self.dispatch_new_ex(
                Value::package(Symbol::intern(&head)),
                args.to_vec(),
                skip_user_new,
            )?;
            let ValueView::Instance { attributes, id, .. } = inst.view() else {
                return Ok(inst);
            };
            let Some(storage) = attributes.as_map().get(storage_key).cloned() else {
                return Ok(inst);
            };
            // Named arguments fill a plain `Hash` and no parameterized one.
            let elements = if storage_key == crate::symbol::wk::hash_storage()
                && (skip_user_new || !self.has_user_method(&head, "new"))
            {
                args.iter()
                    .filter(|arg| !arg.is_string_pair_value())
                    .cloned()
                    .collect()
            } else {
                vec![storage]
            };
            let storage = self.dispatch_new(Value::package(typed), elements)?;
            self.types.register_parameterized_subclass(&head, &resolved);
            attributes.insert(storage_key, storage);
            Ok(Value::instance_sharing_cell(&attributes, name, id))
        })())
    }

    /// VM fast-path wrapper: build an aggregate (`Array`/`List`/`Positional`/
    /// `array`/`Hash`/`Map`) from a `Package` receiver and `.new` args, resolving
    /// any parametric type name into base + type arguments. Returns `Some` when the
    /// class is an aggregate constructor (so the VM uses the native result), else
    /// `None` so the caller falls through. The interpreter's `dispatch_new` arms
    /// delegate to the same per-type helpers, so the two paths are byte-identical.
    pub(crate) fn try_native_aggregate_construct_for_package(
        &mut self,
        class_name: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let cn_resolved = class_name.resolve();
        let parametric = Self::parse_parametric_type_name(&cn_resolved);
        if parametric.is_some()
            && let Some(result) = self.construct_parameterized_container_subclass(class_name, args, false)
        {
            return Some(result);
        }
        let (base, type_args) = if let Some((base, ta)) = &parametric {
            (base.as_str(), Some(ta.clone()))
        } else {
            (cn_resolved.as_str(), None)
        };
        match base {
            "Array" | "List" | "Positional" | "array" | "CArray" => {
                Some(self.try_native_array_construct(class_name, base, &type_args, args))
            }
            "Hash" | "Map" => Some(self.try_native_hash_construct(class_name, &type_args, args)),
            _ => None,
        }
    }
}

/// Whether an argument of a `*@args` slurpy is in a container, or is a list
/// that the slurpy flattens.
// Cost: O(1).
fn is_contained_or_flattened(arg: &Value) -> bool {
    arg.is_container_ref()
        || arg.is_hash_entry_ref_value()
        || arg.is_proxy_value()
        || arg.is_range()
        || matches!(
            arg.view(),
            ValueView::Scalar(_)
                | ValueView::Array(..)
                | ValueView::Seq(_)
                | ValueView::Slip(_)
                | ValueView::LazyList(_)
                | ValueView::Hash(_)
        )
}

// Cost: O(n), n = total number of nested items.
/// Append `items` to `out`, recursively expanding plain `List` items (the
/// way a `*@` slurpy flattens), and the elements of an Array, a Range that
/// ends and a Hash, none of them in a `$`; an itemized one stays whole.
pub(crate) fn extend_flatten_plain_lists(out: &mut Vec<Value>, items: Vec<Value>) {
    for item in items {
        match item.view() {
            ValueView::Array(inner, crate::value::ArrayKind::List) => {
                extend_flatten_plain_lists(out, inner.to_vec());
            }
            // The elements of an Array are in containers.
            ValueView::Array(inner, crate::value::ArrayKind::Array) => {
                out.extend(inner.iter().cloned());
            }
            // A shaped array is read by its leaves, whatever its dimensions.
            ValueView::Array(_, crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped) => {
                out.extend(crate::runtime::value_to_list(&item));
            }
            ValueView::Hash(_) if !item.hash_is_itemized() => {
                out.extend(crate::runtime::value_to_list(&item));
            }
            _ if item.is_range() && !crate::builtins::methods_0arg::is_infinite_range(&item) => {
                out.extend(crate::runtime::value_to_list(&item));
            }
            // A stash is a Map of its symbols.
            _ => match crate::builtins::map_hash_coerce::stash_symbols(&item) {
                Some(symbols) => out.extend(crate::runtime::value_to_list(&symbols)),
                None => out.push(item),
            },
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether `head` names a class of the program. An `Array` or `Hash` that
    /// `augment` registered is still the built-in one (#25768).
    // Cost: O(1).
    fn is_user_container_head(&self, head: &str) -> bool {
        self.has_class(head)
            && (!matches!(head, "Array" | "Hash") || self.user_declared_classes.contains(head))
    }

    /// Register `name` when it spells `Foo[T]` for a user class `Foo` that
    /// inherits from `Array` or `Hash`; any other name is left alone.
    // Cost: O(m), m = length of `Foo`'s MRO.
    pub(crate) fn register_written_parameterized_subclass(&mut self, name: &str) {
        let Some((head, _)) = name.split_once('[') else {
            return;
        };
        if self.is_user_container_head(head)
            && ["Array", "Hash"]
                .iter()
                .any(|base| self.typed_container_parent(name, base).is_some())
        {
            self.register_parameterized_subclass(head, name);
        }
    }

    /// Register `Foo[T]` as a class whose only parent is `Foo`, so an instance
    /// named `Foo[T]` dispatches like a `Foo` (the MRO is `Foo[T]`, then `Foo`'s).
    // Cost: O(m), m = length of `Foo`'s MRO (once per distinct `Foo[T]`).
    fn register_parameterized_subclass(&mut self, base: &str, name: &str) {
        if self.registry().classes.contains_key(name) {
            return;
        }
        let mut mro = vec![Symbol::intern(name)];
        mro.extend(self.class_mro(base).iter().copied());
        self.registry_mut().classes.insert(
            name.to_string(),
            super::ClassDef {
                parents: vec![base.to_string()],
                attributes: Default::default(),
                attribute_types: HashMap::new(),
                attribute_smileys: HashMap::new(),
                attribute_built: HashMap::new(),
                embedded_attributes: super::HashSet::new(),
                native_methods: super::HashSet::new(),
                mro: mro.into(),
                wildcard_handles: vec![],
                class_level_attrs: ValueMap::default(),
            }
            .into(),
        );
    }
}
