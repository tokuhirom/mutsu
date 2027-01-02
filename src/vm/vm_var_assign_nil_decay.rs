use super::*;
use crate::symbol::Symbol;
use crate::value::ValueMap;

impl Interpreter {
    /// ADR-0049 slice 3: the store-time `Nil` default for a whole-container
    /// (list-)assignment, computed BEFORE the container's own type metadata
    /// has necessarily been tagged onto it -- `tag_container_metadata`/
    /// `coerce_typed_container_assignment` run later in the same opcode
    /// (`vm_var_assign_set_local.rs`, `vm_var_assign_local.rs`).
    ///
    /// Tries the container's OWN already-embedded state first, via the same
    /// two checks `typed_container_default` itself starts with (an explicit
    /// `is default(...)` value, then declared element-type metadata) -- this
    /// covers a value that already carries its container's identity (e.g. a
    /// bind/write-through source). Failing that, consults the *target
    /// variable's* own declared `is default(...)` / element-type constraint
    /// (the same ADR-0042 side table this opcode is about to embed as the
    /// container's own metadata a few lines later), so a fresh typed
    /// declaration decays to the same value the per-element ladder in
    /// `coerce_typed_array_elements` would otherwise have computed -- the two
    /// no longer disagree, and once this hook has run first, `item.is_nil()`
    /// is already false by the time that (still-needed, for other callers
    /// such as write-through reassignment and shaped-array recursion) ladder
    /// runs, so it never double-applies. Only when neither the container nor
    /// the target name is typed does this fall through to
    /// `typed_container_default`'s own generic real-Array/Hash default
    /// (`Any`).
    ///
    /// A native element type (`my int @a`) has no default to restore: the
    /// store is refused with the element type, which the caller turns into
    /// its own wording (#21189), or into the zero a slice store leaves.
    // Cost: O(1) plus the container-metadata lookups.
    pub(crate) fn assign_store_nil_default(
        &mut self,
        decl: StoreDecl<'_>,
        name: &str,
        container: &Value,
    ) -> Result<Value, crate::value::NativeNilStore> {
        use crate::value::NativeNilStore;
        // A captured or `:=`-bound `@a`/`%h` is held in a shared cell
        // (`ContainerRef`); its defaults live on the aggregate inside, so look
        // through the cell or every check below misses (#19109).
        let derefed;
        let container = if matches!(container.view(), ValueView::ContainerRef(_)) {
            derefed = container.deref_container();
            &derefed
        } else {
            container
        };
        // The defaults of an `is Array` instance are its backing array's.
        let backing = crate::vm::vm_storage_backed_instance::backing_container(container);
        let container = backing.as_ref().unwrap_or(container);
        if let Some(def) = self.container_default(container) {
            return Ok(def);
        }
        if let Some(info) = self.types.container_type_metadata(container) {
            if let Some(native) = NativeNilStore::for_type(&info.value_type) {
                return Err(native);
            }
            return Ok(if info.value_type.is_empty() {
                Value::package(crate::symbol::wk::any())
            } else if info.value_type.ends_with(')') {
                self.nominal_element_type_object(&info.value_type)
            } else {
                // A `:D` element decays to the plain type object, which
                // the element check then refuses.
                let base = crate::runtime::types::strip_type_smiley(&info.value_type).0;
                Value::package(Symbol::intern(base))
            });
        }
        if let Some(def) = self.var_default(name) {
            return Ok(def.clone());
        }
        let declared = self.decl_type_constraint(decl, name);
        if let Some(constraint) = self.declared_element_type(name, declared) {
            if let Some(native) = NativeNilStore::for_type(&constraint) {
                return Err(native);
            }
            let base = crate::runtime::types::strip_type_smiley(&constraint).0;
            return Ok(Value::package(Symbol::intern(base)));
        }
        Ok(self.element_store_default(container))
    }

    /// The value a `Nil` stored into an element of `container` becomes when
    /// nothing declares another. An element of a List that takes a store is a
    /// variable's container (`($s, 2)[0] = Nil`), which resets to `Any`; see
    /// also `Self::list_element_nil`.
    // Cost: O(1).
    pub(crate) fn element_store_default(&mut self, container: &Value) -> Value {
        if matches!(
            container.view(),
            ValueView::Array(
                _,
                crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList
            )
        ) {
            return Value::package(crate::symbol::wk::any());
        }
        self.typed_container_default(container)
    }

    /// What a `Nil` stored into the element `idx` of the List `container`
    /// becomes when that stands for an element of another container that does
    /// not exist yet (`my $l = (@d[4], 1); $l[0] = Nil`): the default there.
    /// `None` for anything else.
    // Cost: O(1), plus O(k) for such an element, k = length of its path.
    pub(super) fn list_element_nil(
        &mut self,
        container: &Value,
        idx: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let ValueView::Int(at) = idx.view() else {
            return Ok(None);
        };
        let item = container.with_deref(|list| match list.descalarize().view() {
            ValueView::Array(items, kind) if !kind.is_real_array() => usize::try_from(at)
                .ok()
                .and_then(|at| items.get(at).cloned()),
            _ => None,
        });
        match item {
            Some(item) => self.missing_element_nil(&item),
            None => Ok(None),
        }
    }

    /// The elements a growing method (`push`, `append` ...) adds to the array
    /// `container`, held by the variable `name`: a `Nil` among them is the
    /// array's default.
    // Cost: O(k), k = values.
    pub(crate) fn decay_grown_nils(
        &mut self,
        name: &str,
        container: &Value,
        mut values: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        if !values.iter().any(Value::is_nil) {
            return Ok(values);
        }
        let default = self
            .assign_store_nil_default(None, name, container)
            .map_err(|native| {
                native
                    .with_first_refused(&values)
                    .into_error(crate::value::NativeNilStoreOp::Grow)
            })?;
        for value in &mut values {
            if value.is_nil() {
                *value = default.clone();
            }
        }
        Ok(values)
    }

    /// ADR-0049 at a **chained** subscript store (`@d[0][0] = Nil`,
    /// `%h<a><b> = Nil`, and their 3+-level twin).
    ///
    /// The `Nil` lands in an element of the ROW the earlier subscripts reach,
    /// so it decays to *that* container's default -- never to the root
    /// variable's. A row is an ordinary `Array`/`Hash` that does not inherit
    /// the root's `is default(...)`, which is why raku answers `Any` for
    /// `my @d is default(42); @d[0] = [1, 2]; @d[0][0] = Nil` and `7` when the
    /// row is `:=`-bound to an `is default(7)` array. So this consults only the
    /// row's OWN embedded state, through the same `typed_container_default`
    /// ladder [`Interpreter::assign_store_nil_default`] ends on (an explicit
    /// `is default(...)`, then declared element-type metadata -- which also
    /// covers a native element's zero fill -- then the untyped `Any`), and
    /// deliberately skips the name-keyed fallback the single-subscript store
    /// takes, whose target name IS the owning container there.
    ///
    /// `row` is `None` when the chain has not been walk-created yet; a
    /// brand-new row is untyped, so it defaults like a fresh container of the
    /// kind the leaf subscript implies.
    pub(crate) fn nested_store_nil_default(
        &mut self,
        row: Option<Value>,
        leaf_positional: bool,
    ) -> Value {
        let row = row
            .map(|r| r.deref_container().descalarize().clone())
            .unwrap_or_else(|| {
                if leaf_positional {
                    Value::real_array(Vec::new())
                } else {
                    Value::hash(ValueMap::default())
                }
            });
        self.element_store_default(&row)
    }

    /// `@a = Nil` is a one-element *list* assignment whose single `Nil`
    /// element resets to the owning container's own `is default(...)` (raku:
    /// `[42]`, not `[Any]`). `coerce_to_array` is deliberately type-blind and
    /// hardcodes `Any` for a bare `Nil` RHS, and the `is default(...)` hole
    /// fixup on the SetLocal path does not run at all on the by-name
    /// `SetGlobal` store that an attribute twigil (`@!a`) compiles to.
    ///
    /// So consult both sources: the *outgoing* container's embedded default
    /// (tagged at construction for a public container attribute, and the only
    /// source available when the store is by slot) and, failing that, the
    /// name-keyed `var_default` (which method entry populates for
    /// `@!a`/`@.a`, and which is the only source for a private-only
    /// attribute, whose container is not tagged at construction). The fresh
    /// container is re-tagged, because Raku's `=` assigns *into* an Array
    /// rather than replacing it, so `@!a[5]` still yields the default
    /// afterwards.
    ///
    /// Callers gate on the RHS actually being `Nil`, so the (cheap) old-value
    /// clone is only paid on that path.
    pub(crate) fn array_assign_nil_container_default(
        &mut self,
        name: &str,
        old_container: &Value,
    ) -> Option<Value> {
        let def = self
            .container_default(old_container)
            .or_else(|| self.var_default(name).cloned())?;
        let replaced = Value::real_array(vec![def.clone()]);
        Some(self.tag_container_default(replaced, def))
    }

    /// What `@a = Nil` stores when the store finds `@a`, which holds `old`, by
    /// name: one element, its `is default` or else the type object of its
    /// elements, which a native array refuses.
    // Cost: O(1).
    pub(crate) fn array_assign_nil_by_name(
        &mut self,
        name: &str,
        old: &Value,
    ) -> Result<Value, RuntimeError> {
        if let Some(reset) = self.array_assign_nil_container_default(name, old) {
            return Ok(reset);
        }
        self.assign_store_nil_default(None, name, old)
            .map(|element| Value::real_array(vec![element]))
            .map_err(|native| native.into_error(crate::value::NativeNilStoreOp::List))
    }

    /// ADR-0049 slice 3: replaces the narrow, hardcoded-`Any`
    /// `nil_elems_to_any` fixup that used to run only for a whole-array
    /// (list-)assignment to an UNTYPED `@` variable (gated on
    /// `var_type_constraint(name).is_none()`, the ADR-0042 side table this
    /// ADR's own decision text names for retirement). Decays each `Nil`
    /// element of a freshly-built real-array value to the target's own
    /// default via [`Self::assign_store_nil_default`] regardless of whether
    /// the target is typed -- a no-op when there is nothing to decay.
    ///
    /// A `Nil` element of a native array refuses the whole assignment
    /// ("Cannot unbox a type object (Nil) to an int.", #21189).
    pub(crate) fn decay_nil_elements_for_var_assign(
        &mut self,
        name: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        self.decay_nil_elements_for_store_into(name, None, value)
    }

    /// [`Self::decay_nil_elements_for_var_assign`] for a variable reached by
    /// name (a closure's `@y = 1, Nil`): the default is the one the array
    /// stored into, `target`, carries.
    // Cost: O(e), e = elements of `value`.
    pub(crate) fn decay_nil_elements_for_store_into(
        &mut self,
        name: &str,
        target: Option<&Value>,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let value = settle_source_holes(value);
        let has_nil_elements = matches!(
            value.view(),
            ValueView::Array(items, kind)
                if kind.is_real_array() && items.iter().any(Value::is_nil)
        );
        // The staging temp of `my ($a, $b) = ...` is the RHS list: its `Nil`
        // resets each target to that target's own default (#23068).
        if !has_nil_elements || is_destructure_staging_temp(name) {
            return Ok(value);
        }
        // Only a `Nil` here: the value is already built, so a type object in
        // it may be a hole or a shape's filler rather than an assigned item.
        // A type object item is refused against the right-hand side, before
        // it is built (`refuse_native_type_object_list_assign`, #21395).
        let default = self
            .assign_store_nil_default(None, name, target.unwrap_or(&value))
            .map_err(|native| native.into_error(crate::value::NativeNilStoreOp::List))?;
        let ValueView::Array(items, kind) = value.view() else {
            unreachable!("has_nil_elements only true for ValueView::Array");
        };
        // Clone the ArrayData so shape/default/type metadata survive; only
        // the items are rewritten.
        let mut data = (**items).clone();
        data.decay_nil_elems_to(&default);
        Ok(Value::array_with_kind(crate::gc::Gc::new(data), kind))
    }

    /// A list assignment into a native array (`@d = 1, Any`, `my int @d =
    /// Any, 1`) whose right-hand side is a List with a type object item: a
    /// native element boxes no type object, so the assignment is refused as
    /// rakudo refuses it (#21395). Only a List is looked at: an Array source's
    /// type object may be a hole's read (`my str @b = @a` with `@a[0]` never
    /// set), which rakudo stores as the native zero.
    // Cost: O(e), e = items of `rhs`, plus O(1) metadata lookups when one of
    // them is a type object.
    pub(crate) fn refuse_native_type_object_list_assign(
        &mut self,
        decl: StoreDecl<'_>,
        name: &str,
        current: &Value,
        rhs: &Value,
    ) -> Result<(), RuntimeError> {
        let first = match rhs.view() {
            ValueView::Array(items, kind) if !kind.is_real_array() => items
                .iter()
                .find(|v| matches!(v.view(), ValueView::Package(_)))
                .cloned(),
            _ => None,
        };
        let Some(first) = first else {
            return Ok(());
        };
        match self.assign_store_nil_default(decl, name, current) {
            Err(native) => Err(native
                .with_got(first)
                .into_error(crate::value::NativeNilStoreOp::List)),
            Ok(_) => Ok(()),
        }
    }

    /// The elements a native array takes from the `Buf`, `Blob` or `CArray`
    /// assigned to it whole (`my uint8 @a; @a = $buf`), or `None` for any
    /// other target or source: `array[uint8].STORE` reads the buffer, while a
    /// boxed `@a = $buf` holds it as one element. `current` is the container
    /// the assignment replaces.
    // Cost: O(1) unless `raw` is such a buffer; else O(e), e = its elements.
    pub(crate) fn native_array_buffer_elements(
        &mut self,
        decl: StoreDecl<'_>,
        name: &str,
        current: &Value,
        raw: &Value,
    ) -> Option<Value> {
        let elements = crate::runtime::buf_elements::native_elements_array(raw)?;
        self.assign_store_nil_default(decl, name, current)
            .is_err()
            .then_some(elements)
    }

    /// A by-name list assignment (`@d = 1, Nil` from a closure, which
    /// compiles to `SetGlobal`) into a native array: `coerce_to_array` decays
    /// the `Nil` item to `Any` before any element type is known, so the
    /// refusal [`Self::decay_nil_elements_for_var_assign`] makes for the
    /// slot store is made here first, against the variable's current
    /// container (#21189).
    // Cost: O(e), e = top-level items of `assigned`, plus O(1) metadata lookups
    // when one of them is `Nil`.
    pub(crate) fn refuse_native_nil_list_assign(
        &mut self,
        name: &str,
        assigned: &Value,
    ) -> Result<(), RuntimeError> {
        let has_nil = match assigned.view() {
            // A type object counts only in a List, as in
            // `refuse_native_type_object_list_assign` (#21395).
            ValueView::Array(items, kind) if !kind.is_real_array() => {
                items.iter().any(crate::value::native_store_refuses)
            }
            ValueView::Array(items, _) => items.iter().any(Value::is_nil),
            _ => false,
        };
        if !has_nil {
            return Ok(());
        }
        let Some(current) = self.get_env_with_main_alias(name) else {
            return Ok(());
        };
        self.assign_store_nil_default(None, name, &current)
            .map(|_| ())
            .map_err(|native| {
                let refused = match assigned.view() {
                    ValueView::Array(items, _) => native.with_first_refused(items.iter()),
                    _ => native,
                };
                refused.into_error(crate::value::NativeNilStoreOp::List)
            })
    }

    /// ADR-0049 slice 3: the `Vec<Value>`-based counterpart of
    /// [`Self::decay_nil_elements_for_var_assign`] for call sites that build
    /// a raw item list rather than an already-tagged container value --
    /// lazy-list reification into an array-context slot
    /// (`vm_helpers_lazy.rs`) and the untyped-only `push`/`append`/`unshift`
    /// fast path (`vm_call_method_mut_ops.rs`, which bails to the slow path
    /// for any typed/metadata-tagged target before reaching this call, so
    /// the result is always the untyped `Any` default here). The rule is the
    /// store primitive's, on an untyped node (ADR-19506).
    pub(crate) fn decay_nil_vec_elements(&mut self, items: Vec<Value>) -> Vec<Value> {
        if !items.iter().any(Value::is_nil) {
            return items;
        }
        let mut node = crate::value::ArrayData::new(items);
        node.decay_nil_elems(ArrayKind::Array, |t| self.nominal_element_type_object(t));
        node.into_items()
    }
}

/// ADR-0040 slice 2: itemize every element of a freshly built real `Array`
/// on its way into the `@`-sigiled variable `name`, unless `name` is the
/// list-destructuring desugar's synthetic staging container.
///
/// `@__destructure_tmp__` / `%__destructure_tmp__` are NOT user containers:
/// they hold the RHS list itself, and `my ($a, @b) = …` reads one *value*
/// per target out of them (`src/parser/stmt/decl/destructure.rs`). Raku
/// stages that in a `Capture`/`List`, whose elements are not `Scalar`s, so
/// itemizing here would be modelling the desugar rather than the language:
/// a `%`-sigiled target would read an itemized hash and die "Odd number of
/// elements", and an `@`-sigiled one would wrap (`my @a = $[1, 2]` is
/// `[[1, 2],]`). Two other passes already key on this same name for the
/// same "this is a compiler artifact, not a user container" reason
/// (`parser/sink_warn.rs`, `compiler/expr_block.rs`). Retiring the name
/// check means changing the desugar to stage a Capture — the work
/// ADR-0040 §1.7 files as its own ticket.
pub(crate) fn itemize_elements_for_var_assign(name: &str, value: Value) -> Value {
    if is_destructure_staging_temp(name) {
        // The temp was built by `coerce_to_staging_array`, which keeps each
        // element's itemization exactly as the RHS produced it: neither
        // added here nor stripped (ADR-0079 §6).
        return value;
    }
    crate::runtime::utils::itemize_real_array_elements(value)
}

/// True for the list-destructuring desugar's synthetic staging container,
/// with or without its sigil.
pub(crate) fn is_destructure_staging_temp(name: &str) -> bool {
    crate::ast::signature_decl::is_staging_name(name)
}

/// The Array `value`, assigned to an `@` variable, with what its holes read as
/// in them (`@a[0]:delete; @d = @a`): the default of the source, which the
/// default of the target must not replace once `value` carries that one. The
/// slots of a shaped array that have no value stay holes.
// Cost: O(1) for an array without holes; else O(e), e = elements.
fn settle_source_holes(value: Value) -> Value {
    let settled = match value.view() {
        ValueView::Array(items, kind)
            if kind.is_real_array() && items.shape.is_none() && items.initialized.is_some() =>
        {
            let mut data = (**items).clone();
            let default = data.default.clone();
            data.settle_for_list_assignment(kind);
            data.default = default;
            Some(Value::array_with_kind(crate::gc::Gc::new(data), kind))
        }
        _ => None,
    };
    settled.unwrap_or(value)
}
