use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// `.VAR` on a subscript of a NAMED container (`@a[0]`, `%h<k>`). The
    /// compiler (`compile_expr_method_var_on_index`) hands us the element the
    /// ordinary subscript machinery read, plus the name of the container it
    /// came from.
    ///
    /// ADR-0040 slice 3: which of the two we return is decided by the *source
    /// container*, not by the element. A real, mutable `Array`/`Hash` stores
    /// each element in a `Scalar` container, so `.VAR` is a container
    /// descriptor; a `List`/`Seq`/`Range` -- and a `Map`, whose values are
    /// famously not containers -- stores the values themselves, so `.VAR` IS
    /// the element. The value side of that model is already carried by the
    /// store's itemization (slices 1-2), but a bare `Int` element has no flag
    /// to carry it: `my @c = 1, ...` and `my @l := 1, ...` hold a
    /// byte-identical first element and must answer `Scalar` and `Int`
    /// respectively.
    pub(super) fn builtin_index_var_meta(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let element = args.first().cloned().unwrap_or(Value::NIL);
        let source_name = args.get(1).map(Value::to_string_value).unwrap_or_default();
        let subscript = args.get(2);
        // Read through a capture cell: a variable an escaping closure captured
        // is a shared `ContainerRef`, which is not itself a container of
        // element Scalars (#9488).
        let container = self.env.get(&source_name).map(Value::deref_container);
        // A package stash names each symbol by its key (`$v1`, `@a`), and that
        // key -- not the variable holding the stash -- is the element
        // container's name (#16923).
        if let Some(c) = &container
            && let Some(key) = stash_key_of_element(c, &element)
        {
            return self.element_var_meta(element, None, &key, None);
        }
        // A row of a multi-dimensional shaped or jagged array is bound in its
        // slot, not held in a Scalar (rakudo's row view, #19282), so its
        // `.VAR` is the row itself.
        if let Some(c) = &container
            && (crate::runtime::utils::shaped_array_shape(c).is_some_and(|s| s.len() > 1)
                || crate::value::shaped_array::jagged_array_shape(c).is_some())
            && matches!(element.deref_container().view(), ValueView::Array(..))
        {
            return Ok(crate::value::flat::deitemize_flat_operand(&element.deref_container()));
        }
        self.element_var_meta(element, container, &source_name, subscript)
    }


    /// `.VAR` on a subscript whose source container has NO NAME: a chained
    /// subscript (`%d<a><b>`, `@g[0][1]` -- the parent is the intermediate
    /// value `%d<a>`, which lives under no variable) or a subscript of a
    /// literal (`[1,2][0]`).
    ///
    /// Raku still answers from the parent -- `[1,2][0].VAR` is `Scalar` while
    /// `(1,2)[0].VAR` is `Int` -- so the compiler
    /// (`compile_expr_method_var_on_index`) puts the parent on the stack next
    /// to the element instead of naming it. Everything the descriptor would
    /// have read from the variable degrades to what raku reports for an
    /// anonymous container: `.name` is `element`, `.dynamic` is `False`,
    /// `.default` is `(Any)` and `.of` is `(Mu)`.
    pub(super) fn builtin_anon_index_var_meta(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let container = args.first().cloned().unwrap_or(Value::NIL);
        let element = args.get(1).cloned().unwrap_or(Value::NIL);
        let subscript = args.get(2);
        // `Pkg::<$v>.VAR`: the parent is the package's stash, which names its
        // symbols by key (#16923).
        if let Some(key) = stash_key_of_element(&container, &element) {
            // An `@`/`%` symbol is the Array/Hash itself (a stash is a Map of
            // symbols, mutsu#10757): its `.VAR` is that aggregate, named by
            // its own descriptor, not a `Scalar` element descriptor.
            if matches!(element.view(), ValueView::Array(..) | ValueView::Hash(_)) {
                return Ok(element);
            }
            return self.element_var_meta(element, None, &key, None);
        }
        self.element_var_meta(element, Some(container), "", subscript)
    }

    /// `__mutsu_entry_var_meta(entry, key)`: the `.VAR` of what `CALLER::<$x>`
    /// or `OUTER::<$x>` names, whose key is the variable's name. An entry with
    /// no container is the value itself.
    // Cost: as `element_var_meta`.
    pub(super) fn builtin_entry_var_meta(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let entry = args.first().cloned().unwrap_or(Value::NIL);
        if !entry.is_container_ref() && !entry.is_proxy_value() {
            return Ok(entry);
        }
        let key = args.get(1).map(Value::to_string_value).unwrap_or_default();
        self.element_var_meta(entry, None, &key, None)
    }

    /// Build the `.VAR` descriptor for one element of `container`.
    ///
    /// `source_name` is the container's variable name, or `""` when it has
    /// none. It is used for the metadata the value cannot carry (dynamism, the
    /// name-keyed default and type constraint) and, critically, to resolve the
    /// one ambiguity ADR-0040 slice 3 left: a `LazyList` is the reified form of
    /// BOTH a real `@`-assigned Array (elements ARE containers) and a lazy
    /// `Seq` (elements are the values), and only the sigil tells them apart.
    /// The value an element bound straight to a value holds: its slot is a
    /// read-only `Immutable` cell ([`Value::bound_element`]) standing for "no
    /// container". `None` for any other element.
    // Cost: O(1).
    pub(crate) fn bound_value_of_element(element: &Value) -> Option<Value> {
        let ValueView::ContainerRef(cell) = element.view() else {
            return None;
        };
        (cell.readonly_kind() == Some(crate::ast::ReadonlyKind::Immutable))
            .then(|| cell.load().descalarize().clone())
    }

    fn element_var_meta(
        &mut self,
        element: Value,
        container: Option<Value>,
        source_name: &str,
        subscript: Option<&Value>,
    ) -> Result<Value, RuntimeError> {
        // ADR-0040 §9's bind exclusion: `@a[0] := $p` installs the `Proxy`
        // itself as that element's container. `.VAR` on such an element IS the
        // `Proxy` (raku: `@a[0].VAR.^name` is `Proxy`), so there is no
        // synthesized `Scalar` descriptor to build -- the container already
        // exists and describes itself.
        if matches!(element.view(), ValueView::Proxy { .. }) {
            return Ok(Value::proxy_var_object(element, String::new()));
        }
        // Indexed `.VAR` now receives a shared cell for mutable elements.
        // A Proxy bound into that element remains its own container, even
        // after the cell producer has exposed the slot for reflection.
        if let ValueView::ContainerRef(cell) = element.view() {
            let stored = cell.load();
            if matches!(stored.view(), ValueView::Proxy { .. }) {
                return Ok(Value::proxy_var_object(stored, String::new()));
            }
        }
        // An element bound to a value (`%h<a> := [1, 2]`, `@a[0] := 42`) has
        // no container: rakudo's BIND-KEY/BIND-POS store the value itself, so
        // `.VAR` is that value (`Array`, `Int`), not a Scalar. mutsu keeps it
        // in a read-only `Immutable` cell only so that `=` is refused (#18566).
        if let Some(value) = Self::bound_value_of_element(&element) {
            if matches!(value.view(), ValueView::Proxy { .. }) {
                return Ok(Value::proxy_var_object(value, String::new()));
            }
            return Ok(value);
        }
        // A chained subscript of an element that does not exist yet
        // (`@d[1][2]`) reads from an `Any` parent, which autovivifies into an
        // array: the element still has a container (#19080).
        let autoviv_parent = container
            .as_ref()
            .is_some_and(|c| matches!(c.view(), ValueView::Package(name) if name == crate::symbol::wk::any()));
        if let Some(c) = container.as_ref().filter(|_| !autoviv_parent) {
            // A producer Seq can be a flat stream whose value cells occur at
            // selected positions (`.kv`) or inside Pair values (`.pairs`).
            // The provenance bit identifies the producer, but the indexed
            // result still has to be a cell before it can describe a Scalar.
            // Keys and Pair records remain ordinary values.
            let producer_seq =
                matches!(c.view(), ValueView::Seq(body) if body.has_element_containers());
            if !self.types.container_elements_are_containers(c, source_name)
                || (producer_seq && !matches!(element.view(), ValueView::ContainerRef(_)))
            {
                // A List has no element containers of its own, but an element
                // can carry an aliased scalar's container from a variable.
                if let ValueView::ContainerRef(cell) = element.view() {
                    return Ok(Value::container_view(cell.clone()));
                }
                // ... unless the ELEMENT is itself itemized. `$(...)`/`$[...]`
                // IS a Scalar container -- itemization is exactly what makes a
                // list count as one element -- so `.VAR` must report it even
                // when the parent's element slots are plain values:
                // `(1, 2, 3, $(4, 5))[3].VAR.^name` is "Scalar" in raku, while
                // the non-itemized `(1, 2)[0].VAR.^name` stays "Int".
                if crate::runtime::utils::value_is_itemized_container(&element) {
                    return Ok(Value::package(crate::sym!("Scalar")));
                }
                return Ok(element);
            }
        }

        // A SLICE subscript (`@a[*]`, and any spelling the compiler's
        // `index_expr_is_slice` gate cannot see statically) hands back a `List`
        // OF the element containers, and `.VAR` on a `List` is identity -- raku
        // answers `List`, not `Scalar`. A real `Array`/`Hash` itemizes every
        // element it stores (ADR-0040 slices 1-2), so a BARE, non-itemized
        // `List` arriving here never came out of one element slot: an element
        // holding a list reads back as `$(1, 2)`, a slice as `(1, 2)`.
        // That holds for an array-context `LazyList` too: its elements reach no
        // store-side hook (the assignment stored ONE lazy value), so the force
        // itself itemizes them -- `Interpreter::itemize_lazy_array_elements`.
        if matches!(
            element.view(),
            ValueView::Array(_, crate::value::ArrayKind::List)
        ) {
            return Ok(element);
        }

        let mut attributes = std::collections::HashMap::new();
        // Rakudo names a FLAT array's/hash's element container after the
        // container it lives in (`@real[0].VAR.name` is `@real`, not a
        // synthesized `@real[]`), but an element container with no named
        // owner is called `element`: a SHAPED array's storage is a separate
        // dimensioned repr, and a chained/literal subscript's parent has no
        // variable name at all. Nothing keys off the old suffix -- a `.VAR`
        // reflection object is identified by `__mutsu_var_target`.
        let shaped = container
            .as_ref()
            .is_some_and(|c| crate::runtime::utils::shaped_array_shape(c).is_some());
        let anonymous = source_name.is_empty() || shaped;
        // An element of an array a `$` variable holds (`$x[0]`) lives in an
        // anonymous container too: rakudo names it `element` (#19080).
        // The container's own name wins over the variable's it was reached by: a
        // slurpy's elements are `element`, an attribute's are `@!a` (#23107).
        let own_name = container.as_ref().and_then(|c| match c.view() {
            ValueView::Array(data, _) => data.descriptor_name.as_deref().map(str::to_string),
            ValueView::Hash(data) => data.descriptor_name.as_deref().map(str::to_string),
            _ => None,
        });
        let base = if let Some(own) = own_name.as_deref().filter(|_| !shaped) {
            own
        } else if anonymous || (container.is_some() && !source_name.starts_with(['@', '%'])) {
            "element"
        } else {
            source_name
        };
        // An element that does not exist yet is an autovivifying container,
        // which rakudo names after its subscript: `@b[5]`, `%h{'a'}`.
        let descriptor_name = match missing_element_suffix(container.as_ref(), subscript) {
            Some(suffix) => format!("{base}{suffix}"),
            None if missing_typed_key(container.as_ref(), subscript) => {
                format!("element of {base}")
            }
            None => base.to_string(),
        };
        attributes.insert("name".to_string(), Value::str(descriptor_name));
        attributes.insert(
            "__mutsu_var_target".to_string(),
            Value::str(source_name.to_string()),
        );
        // ADR-0064: the element's own container is transparent for method
        // dispatch, so the descriptor has to carry the element it describes --
        // `__mutsu_var_target` names the CONTAINER the element lives in, and
        // nothing else can find the element again from that.
        attributes.insert("__mutsu_var_value".to_string(), element);
        attributes.insert(
            "dynamic".to_string(),
            Value::truth(self.is_var_dynamic(source_name)),
        );
        // An element's container inherits the DECLARED container's default and
        // element type: `my @a is default(0)` makes `@a[0].VAR.default` `0`,
        // and `my Int @a` makes both `.default` and `.of` `(Int)`. The
        // container-carried default comes first -- it is a property of the
        // container, not of the variable's declared type, and it travels with
        // the value through the binds and rebuilds that leave the name-keyed
        // `var_default` entry behind.
        let default_val = container
            .as_ref()
            .and_then(|c| self.container_default(c))
            .or_else(|| self.var_default(source_name).cloned())
            .or_else(|| {
                self.var_type_constraint(source_name)
                    .map(|tc| Value::package(Symbol::intern(&tc)))
            })
            .unwrap_or_else(|| Value::package(crate::symbol::wk::any()));
        attributes.insert("default".to_string(), default_val);
        let of_type = container
            .as_ref()
            .and_then(|c| self.types.container_type_metadata(c))
            .map(|info| info.value_type)
            .filter(|t| !t.is_empty())
            .or_else(|| self.var_type_constraint(source_name))
            .unwrap_or_else(|| "Mu".to_string());
        attributes.insert("of".to_string(), Value::package(Symbol::intern(&of_type)));
        // A NATIVE array (`my int @a`) stores unboxed values, so its elements
        // have no `Scalar` of their own: raku hands back a per-element-type
        // positional ref (`IntPosRef`/`UIntPosRef`/`NumPosRef`/`StrPosRef`),
        // which is a plain `Any` subclass carrying none of `Scalar`'s
        // container properties -- `.of`/`.default`/`.dynamic` all throw there.
        // Dropping those attributes is what makes them throw: they are
        // descriptor-owned (never delegated), so an absent attribute falls
        // through to ordinary dispatch and reports no such method.
        let Some(pos_ref_class) = native_element_pos_ref_class(&of_type) else {
            return Ok(Value::make_instance(crate::sym!("Scalar"), attributes));
        };
        for key in ["name", "dynamic", "default", "of"] {
            attributes.remove(key);
        }
        Ok(Value::make_instance(
            Symbol::intern(pos_ref_class),
            attributes,
        ))
    }




}

/// The key under which `container`, when it is a package stash, holds
/// `element` itself (the shared cell of an `our` scalar, or the very
/// Array/Hash of an `our @a`/`our %h`); `None` for anything else.
// Cost: O(s), s = symbols of the stash (one identity probe per symbol).
fn stash_key_of_element(container: &Value, element: &Value) -> Option<String> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = container.view()
    else {
        return None;
    };
    if !crate::value::types::is_stash_class_name(class_name.as_str()) {
        return None;
    }
    let map = attributes.as_map();
    let ValueView::Hash(symbols) = map.get("symbols")?.view() else {
        return None;
    };
    let same = |entry: &Value| match (entry.view(), element.view()) {
        (ValueView::ContainerRef(a), ValueView::ContainerRef(b)) => crate::gc::Gc::ptr_eq(&a, &b),
        (ValueView::Array(a, _), ValueView::Array(b, _)) => crate::gc::Gc::ptr_eq(&a, &b),
        (ValueView::Hash(a), ValueView::Hash(b)) => crate::gc::Gc::ptr_eq(&a, &b),
        _ => false,
    };
    symbols
        .iter()
        .find(|(_, entry)| same(entry))
        .map(|(key, _)| key.to_string())
}

/// The subscript suffix of a `.VAR` element name (`[5]`, `{'a'}`) when
/// `subscript` addresses an element `container` does not hold yet; `None`
/// for an existing element or a subscript other than one `Int` / `Str`.
// Cost: O(1) (one hash probe).
fn missing_element_suffix(container: Option<&Value>, subscript: Option<&Value>) -> Option<String> {
    let subscript = subscript?.descalarize();
    let container = container?;
    match (container.view(), subscript.view()) {
        (ValueView::Array(items, kind), ValueView::Int(i)) if kind.is_real_array() => {
            (i >= 0 && i as usize >= items.len()).then(|| format!("[{i}]"))
        }
        (ValueView::Package(name), ValueView::Int(i)) if name == crate::symbol::wk::any() => {
            (i >= 0).then(|| format!("[{i}]"))
        }
        (ValueView::Hash(map), ValueView::Str(_) | ValueView::Int(_)) if map.key_type.is_none() => {
            let key = subscript.to_string_value();
            (!map.contains_key(key.as_str())).then(|| format!("{{'{key}'}}"))
        }
        _ => None,
    }
}

/// Whether `subscript` is a key that `container`, a hash with a declared key
/// type, does not hold yet. Rakudo names such an element `element of %h`.
// Cost: O(k), k = length of the key.
fn missing_typed_key(container: Option<&Value>, subscript: Option<&Value>) -> bool {
    let (Some(container), Some(subscript)) = (container, subscript) else {
        return false;
    };
    let ValueView::Hash(map) = container.view() else {
        return false;
    };
    if map.key_type.is_none() {
        return false;
    }
    let key = subscript.descalarize();
    matches!(key.view(), ValueView::Str(_) | ValueView::Int(_))
        && !map.contains_key(crate::runtime::utils::value_which_key(key).as_str())
}

/// The positional-ref type raku uses for one element of a NATIVE array,
/// or `None` when `element_type` is not a native type. Every width maps to
/// the same class (`int8`/`int64` are both `IntPosRef`); `uint*` has its
/// own (`UIntPosRef`).
fn native_element_pos_ref_class(element_type: &str) -> Option<&'static str> {
    super::native_pos_ref::NativeRefKind::of_element(element_type).map(|kind| kind.type_name())
}

impl crate::runtime::type_state::TypeState {
    /// [`Value::elements_are_containers`] plus the two distinctions a bare
    /// `Value` cannot make.
    ///
    /// A `Map` is a `Hash` whose values are NOT containers, and mutsu tells it
    /// from a real `Hash` by the container's declared type — belt and braces
    /// with `HashData::bare_values`, which `Value::elements_are_containers`
    /// reads and which also covers the bare-valued hashes that carry no
    /// declared type (a slurpy `*%h`/`%_`, a `Match`'s capture map).
    ///
    /// A `LazyList` is genuinely ambiguous in mutsu: it is the reified form of
    /// BOTH a real `Array` assigned a lazy source (`my @a = ^Inf`, whose
    /// elements raku reports as `Scalar`) and a lazy `Seq` (`my $s = lazy
    /// gather {...}`, whose elements are the values). The variable's sigil
    /// resolves it, and does so soundly: raku rejects binding a `Seq` to an
    /// `@` variable outright ("expected Positional but got Seq"), so an
    /// `@`-sigiled `LazyList` can only have got there by assignment -- i.e. it
    /// is a real `Array`.
    fn container_elements_are_containers(&self, container: &Value, source_name: &str) -> bool {
        match container.view() {
            // Element-producing Seq values retain the source array's shared
            // element cells.  The marker is needed here because an ordinary
            // Seq stores values, while a producer Seq is the anonymous
            // subscript path's source for a real Scalar element descriptor.
            ValueView::Seq(body) => body.has_element_containers(),
            ValueView::Hash(data) => {
                !data.bare_values
                    && !matches!(
                        self.container_type_metadata(container)
                            .and_then(|info| info.declared_type)
                            .as_deref(),
                        Some("Map")
                    )
            }
            ValueView::LazyList(_) => source_name.starts_with('@'),
            _ => container.elements_are_containers(),
        }
    }
}
