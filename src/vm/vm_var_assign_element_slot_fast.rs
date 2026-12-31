use super::*;
use crate::binding_desc::DeclaredConstraint;
use crate::meta_ns::MetaNs;
use crate::value::container_lane::LaneGuard;

impl Interpreter {
    /// Fast lane for a single-element store into an `Array` that a `$` scalar
    /// of the running chunk holds in its own slot: `$d[$i] = $v` and
    /// `$d[$i] := $x` / `:= &code` / `:= $d[$j]`.
    ///
    /// The `@a[$i] = $v` lane ([`Self::try_fast_array_element_assign_early`])
    /// reads its target from env, which is right for an `@` name; a `$`-held
    /// container's home is its slot (ADR-14632's `StorePlace::Slot`), so that
    /// lane declines it and every such store paid the whole generic path --
    /// ~2.5 us per `$d[$i] = 1` against ~0.2 us for `@d[$i] = 1`, and ~3.5 us
    /// per `$d[$i] := &f`. Terminal::ANSIParser builds its byte dispatch tables
    /// out of a few thousand of those binds per parser (#17429).
    ///
    /// The lane serves exactly what the generic path would do for the shape,
    /// and declines (touching nothing) for anything else:
    /// - a positional, non-negative `Int` subscript, no `=`-element share;
    /// - a plain user lexical `$` name the chunk declares untyped at
    ///   `target_slot`, with no sigilless alias, `:=` bind pair, `is default`
    ///   or immutable binding redirecting it (a readonly alias -- a parameter,
    ///   a `for` alias -- still has its Array behind it), and whose env mirror (if any)
    ///   holds the same node;
    /// - the slot holds a plain mutable `Array`/`ItemArray` without embedded
    ///   type metadata (no element type, native backing or default);
    /// - an assignment's rvalue is a plain scalar value (the allow-list the `@`
    ///   lane uses: itemizing and `Proxy` fetching are the identity on it), and
    ///   the destination element is not a container the store writes through;
    /// - a bind's source container already exists: the bound value is itself
    ///   a `ContainerRef` (an element source, promoted by the compiler's
    ///   autovivify terminal), or its single source variable already holds
    ///   one, or it is a readonly `&code` variable with no cell (the element
    ///   then holds the code object read-only). A first bind of a plain
    ///   variable, which has to promote the variable's value into a fresh
    ///   cell and install it back, stays on the generic path.
    // Cost: O(1) amortized (an in-place slot write, or a growth of the array
    // to the index, O(g) for g new slots).
    pub(crate) fn try_fast_slot_array_element_store(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_positional: bool,
        target_slot: Option<u32>,
    ) -> Option<Result<(), RuntimeError>> {
        if !is_positional {
            return None;
        }
        let stack_len = self.stack.len();
        if stack_len < 2 {
            return None;
        }
        let ValueView::Int(idx_i) = self.stack[stack_len - 1].view() else {
            return None;
        };
        if idx_i < 0 {
            return None;
        }
        let i = idx_i as usize;
        let (items, guard) = self.slot_store_array(code, name_idx, target_slot)?;
        let rhs = &self.stack[stack_len - 2];
        // `(element to store, rvalue, whether the store writes the slot itself)`.
        let (element, result, plain_slot_store) = if Self::is_bind_index_value(rhs) {
            // Read the marker in place: `split_bind_index_marker` copies the
            // source names into a fresh `Vec<Option<String>>`, an allocation
            // per bind this lane exists to avoid.
            let (value, source) = peek_bind_index_marker(rhs)?;
            let source = source.as_ref().map(Value::view);
            let source = match &source {
                Some(ValueView::Str(name)) => Some(name.as_str()),
                _ => None,
            };
            let (element, plain) = self.slot_bind_element(&value, source)?;
            (element, value, plain)
        } else {
            if !matches!(
                rhs.view(),
                ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Str(_)
                    | ValueView::Bool(_)
                    | ValueView::Rat(..)
                    | ValueView::FatRat(..)
                    | ValueView::BigRat(..)
                    | ValueView::Complex(..)
                    | ValueView::Enum { .. }
                    | ValueView::Instance { .. }
                    | ValueView::Version { .. }
            ) {
                return None;
            }
            (rhs.clone(), rhs.clone(), true)
        };
        if !store_slot_element(&items, guard, i, element, plain_slot_store) {
            return None;
        }
        self.stack.truncate(stack_len - 2);
        self.stack.push(Self::itemize_value(result));
        Some(Ok(()))
    }

    /// The `Array` an element store into the scalar `name_idx` writes in
    /// place, and the exclusion that covers it; the conditions are those of
    /// [`Self::try_fast_slot_array_element_store`].
    // Cost: O(1), O(d) for the env probes, d = env depth.
    pub(super) fn slot_store_array(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
    ) -> Option<(crate::gc::Gc<crate::value::ArrayData>, LaneGuard)> {
        let var_name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // A scalar is keyed without its sigil; `@`/`%`/`&`/`\` names, `$_`,
        // `self`, twigils and system names are all excluded here.
        if var_name.starts_with(['@', '%', '&', '\\', '$'])
            || !crate::env::is_plain_user_lexical(var_name)
        {
            return None;
        }
        let var_sym = code.const_sym(name_idx);
        let (items, kind, slot_home) = match target_slot {
            Some(slot) => {
                let slot = slot as usize;
                if slot >= self.locals.len()
                    || !code.declares_slot(slot)
                    || code.declared_constraint(slot) != DeclaredConstraint::Untyped
                    || code.locals.get(slot).map(String::as_str) != Some(var_name)
                {
                    return None;
                }
                match self.locals[slot].view() {
                    ValueView::Array(items, kind) => (items.clone(), kind, true),
                    _ => return None,
                }
            }
            // A pointy `for` parameter has no slot: the loop binds it by name,
            // and while that loop runs the env binding is the variable
            // (`for @tables -> $t { $t[$i] := ... }`). A compunit file-scope
            // lexical of the same name is reached through its cell instead,
            // so leave any name the unit-lexical store holds to the generic
            // path.
            None => {
                if !self.topic_state.name_bound_by_loop_param(var_name)
                    || !code.local_slots_of(var_sym).is_empty()
                    || !self.lexicals.unit_lexicals.read().is_empty()
                        && self.lexicals.unit_lexicals.read().contains_name(var_name)
                {
                    return None;
                }
                match self.env().get_sym(var_sym).map(Value::view) {
                    Some(ValueView::Array(items, kind)) => (items.clone(), kind, false),
                    _ => return None,
                }
            }
        };
        // Every other thread stays out of the node from the first look at it to
        // the store. Declared after `items`, so it is released first.
        let guard = LaneGuard::node(crate::gc::Gc::as_ptr(&items) as usize)?;
        if !matches!(
            kind,
            crate::value::ArrayKind::Array | crate::value::ArrayKind::ItemArray
        ) || items.has_type_meta()
        {
            return None;
        }
        if self
            .env()
            .get_sym(MetaNs::SigillessAlias.key(var_sym))
            .is_some()
            || self.bind_pair_names_container(code, var_name)
            || self.var_default(var_name).is_some()
            // A readonly ALIAS (a parameter, a `for` alias) has a container
            // behind it, and an element store does not write the variable:
            // the generic path stores into its Array the same way. The
            // immutable kinds stay on the generic path.
            || self
                .lexicals.readonly_kind_sym(var_sym)
                .is_some_and(|kind| kind != crate::ast::ReadonlyKind::Alias)
        // No unit-lexical or `our` probe for a slot: the generic store
        // reaches a compunit's file-scope cell only through a slot holding
        // that cell (`unit_lexical_container_cell_at`), and the slot here
        // holds a bare Array; a `Slot` place resolves nothing by name.
        {
            return None;
        }
        // The env mirror of a slot, when there is one, must name the same
        // node, so the in-place write below is what a by-name reader sees too.
        if slot_home {
            match self.env().get_sym(var_sym).map(Value::view) {
                None => {}
                Some(ValueView::Array(env_items, _))
                    if crate::gc::Gc::ptr_eq(&items, &env_items) => {}
                Some(_) => return None,
            }
        }
        Some((items, guard))
    }

    /// What a bind of `value`, read from the variable `source`, leaves in an
    /// element: the source's container, or a read-only element. The flag says
    /// whether the store writes the slot itself. `None` when the bind has to
    /// make the container first.
    // Cost: O(d), d = env depth.
    pub(super) fn slot_bind_element(
        &self,
        value: &Value,
        source: Option<&str>,
    ) -> Option<(Value, bool)> {
        // The general store settles an element that is bound to itself.
        if value.names_missing_element() {
            return None;
        }
        if let ValueView::ContainerRef(cell) = value.view() {
            // An element (or otherwise already promoted) source: the
            // destination becomes that very container.
            return Some((Value::container_ref(cell.clone()), false));
        }
        let Some(source) = source else {
            // No container to share: BIND-POS makes the element read-only.
            return matches!(value.view(), ValueView::Sub(_) | ValueView::Instance { .. })
                .then(|| (Value::bound_element(value.clone()), true));
        };
        // A variable source shares its container; only one that already holds
        // a cell is served here.
        if source.contains('\0') {
            return None;
        }
        match self.env().get(source).map(Value::view) {
            // The code that a parameter `&f` holds is not in the container of
            // an outer `&f` (#25828).
            Some(ValueView::ContainerRef(cell))
                if !source.starts_with('&')
                    || crate::value::identity::values_identical(
                        &Value::container_ref(cell.clone()),
                        value,
                    ) =>
            {
                let shared = Value::container_ref(cell.clone());
                (!shared.names_missing_element()).then_some((shared, false))
            }
            // A readonly `&code` source with no cell (`my &f := {...}`, a
            // `my sub`) has no container to share: the element holds the code
            // object, read-only, exactly as the generic path's
            // `readonly_code_source_without_cell` binds it.
            _ if source.starts_with('&')
                && self.lexicals.is_readonly(source)
                && !matches!(value.view(), ValueView::HashEntryRef { .. }) =>
            {
                Some((Value::bound_element(value.clone()), true))
            }
            _ => None,
        }
    }
}

/// Store `element` at `i` of `items` in place, under `guard`. `false`, with
/// nothing written, when a store that writes the slot itself (`plain`) finds a
/// container there to write through.
// Cost: O(1) amortized, O(g) for g new slots.
pub(super) fn store_slot_element(
    items: &crate::gc::Gc<crate::value::ArrayData>,
    guard: LaneGuard,
    i: usize,
    element: Value,
    plain: bool,
) -> bool {
    // An existing element the store would write THROUGH (a bound cell, a
    // Proxy, an itemized Scalar, a varref, a bound marker) is the generic
    // path's to handle -- the generic bind writes through one too, when it
    // has no container of its own to install.
    if plain && let Some(existing) = items.items().get(i) {
        match existing.view() {
            ValueView::ContainerRef(_)
            | ValueView::Scalar(_)
            | ValueView::HashEntryRef { .. }
            | ValueView::Proxy { .. }
            | ValueView::VarRef { .. } => return false,
            ValueView::Pair(name, _) if name.as_str().starts_with("__mutsu_bound") => {
                return false;
            }
            _ => {}
        }
    }
    // SAFETY: audited aliased in-place container write (see
    // `value::aliased_mut`), the same one the generic store makes for a
    // shared node (`use_inplace`): every holder of the node observes the
    // write. `items` is a `Gc` handle cloned out of the slot's view and no
    // borrow into the node is live across the write; `guard` excludes
    // every other thread from it.
    let data: &mut crate::value::ArrayData = unsafe { crate::value::gc_contents_mut(items) };
    // The value the store replaces is released after the guard.
    let displaced = data.items().get(i).cloned();
    data.store_element(i, element);
    drop(guard);
    drop(displaced);
    true
}

/// The bound value of a [`crate::vm::vm_var_assign_ops::bind_index_marker`] and its first
/// source's name (a non-empty `Str`), read without copying: the store
/// only ever consults the first source (`split_bind_index_marker`'s
/// callers). `None` for a value that is no marker or whose payload is not
/// the `[value, sources]` list the marker builds.
// Cost: O(1).
fn peek_bind_index_marker(val: &Value) -> Option<(Value, Option<Value>)> {
    let payload = match val.view() {
        ValueView::Pair(name, payload) if name == super::vm_var_assign_ops::BIND_INDEX_MARKER => {
            payload.clone()
        }
        ValueView::ValuePair(name, payload)
            if name.as_str() == Some(super::vm_var_assign_ops::BIND_INDEX_MARKER) =>
        {
            payload.clone()
        }
        _ => return None,
    };
    let ValueView::Array(items, ..) = payload.view() else {
        return None;
    };
    let value = items.first().cloned().unwrap_or(Value::NIL);
    let source = match items.get(1).map(Value::view) {
        Some(ValueView::Array(sources, ..)) => sources
            .first()
            .filter(|src| matches!(src.view(), ValueView::Str(s) if !s.is_empty()))
            .cloned(),
        _ => None,
    };
    Some((value, source))
}
