//! The container an element store makes in a `$` variable that holds a type
//! object (#23258).
//!
//! `my Int $s; $s[0] = 1` asks for a new `Array` in `$s`, so the assignment
//! that fails is the one of the `Array` to `$s`, not the one of `1` to an
//! element. The element stores make their container deep inside their own
//! walks, where the variable's declared type is out of sight. So each of them
//! calls [`Interpreter::vivify_typed_scalar`] first: it assigns the container
//! as `$s = []` would, with the declared type, the binding's readonliness and
//! a parameterized type (`my Array[Int] $s`) all honoured by that assignment.
//! The store that follows then finds a container. An unconstrained variable is
//! left to the store's own vivification.

use super::vm_check_read_only_binding::{FreeVarBinding, binding_chain_decision};
use crate::ast::ReadonlyKind;
use crate::opcode::CompiledCode;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

/// The container types the element stores vivify themselves, by weight or
/// membership (`my SetHash $s; $s<a> = True`).
const MUTABLE_QUANT_HASHES: [&str; 3] = ["SetHash", "BagHash", "MixHash"];

/// The container an element store made in a `$` variable.
pub(super) struct Vivified {
    /// The new container.
    made: Value,
    /// The type object the variable held.
    before: Value,
    /// The container of the variable, when the name is bound to another's.
    cell: Option<Value>,
}

/// The method a type serves its own element stores with.
// Cost: O(1).
fn store_protocol(positional: bool) -> &'static str {
    if positional {
        "ASSIGN-POS"
    } else {
        "ASSIGN-KEY"
    }
}

/// Type objects whose element is no place to assign to for a subscript of
/// the given kind.
// Cost: O(1).
fn has_no_element_place(type_name: &str, positional: bool) -> bool {
    matches!(type_name, "Iterable" | "Positional" | "Associative")
        || (!positional && matches!(type_name, "Set" | "Bag" | "Mix"))
}

/// Whether the subscript applied first in a chain is positional, from the
/// chunk's flag list of that chain.
// Cost: O(1).
pub(super) fn first_subscript_flag(code: &CompiledCode, flags_idx: u32) -> bool {
    match code.constants[flags_idx as usize].view() {
        ValueView::Array(flags, _) => flags.items().first().is_none_or(Value::truthy),
        _ => true,
    }
}

/// The chunk's flag list of a subscript chain, the first subscript first.
// Cost: O(d), d = subscripts.
pub(super) fn subscript_flags(code: &CompiledCode, flags_idx: u32) -> Vec<bool> {
    match code.constants[flags_idx as usize].view() {
        ValueView::Array(flags, _) => flags.items().iter().map(Value::truthy).collect(),
        _ => Vec::new(),
    }
}

/// No subscript candidate takes `Mu`, which is no `Any`.
// Cost: O(1) plus the message's length.
pub(super) fn mu_subscript_refusal(positional: bool, index: Option<&Value>) -> RuntimeError {
    let mu = Value::package(crate::sym!("Mu"));
    if !positional {
        let args: Vec<Value> = std::iter::once(mu).chain(index.cloned()).collect();
        return crate::runtime::undefined_numeric::routine_no_match("postcircumfix:<{ }>", &args);
    }
    let index = index.map_or_else(String::new, |i| format!(", {}", i.to_string_value()));
    RuntimeError::typed_msg(
        "X::Multi::NoMatch",
        format!(
            "Cannot resolve caller postcircumfix:<[ ]>((Mu){index}); none of these signatures \
             matches:"
        ),
    )
}

impl Interpreter {
    /// [`Self::vivify_typed_scalar`] for an op whose first subscript is on
    /// top of the stack.
    // Cost: as `vivify_typed_scalar`.
    pub(super) fn vivify_typed_scalar_at_top(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
        positional: bool,
    ) -> Result<Option<Vivified>, RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if name.starts_with(['@', '%']) {
            return Ok(None);
        }
        let index = self.stack.last().cloned();
        self.vivify_typed_scalar(code, name_idx, target_slot, positional, index.as_ref())
    }

    /// Make the container an element store through the `$` variable or
    /// attribute named by `name_idx` needs, when the variable holds a type
    /// object and its declared type has a say in it. `positional` and `index`
    /// describe the first subscript (the one applied to the variable).
    // Cost: O(1) for an `@`/`%` name and for a slot; O(d) for a name without
    // one, d = env tiers walked (an attribute: its cell read). The assignment
    // itself runs once, on the store that vivifies.
    pub(super) fn vivify_typed_scalar(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
        positional: bool,
        index: Option<&Value>,
    ) -> Result<Option<Vivified>, RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if name.starts_with(['@', '%', '&']) {
            return Ok(None);
        }
        let Some(type_name) = self.scalar_type_object_name(code, name_idx, target_slot) else {
            self.refuse_store_into_bound_nil(code, name_idx, target_slot)?;
            self.vivify_proxy_root(code, name_idx, target_slot, positional)?;
            return Ok(None);
        };
        self.vivify_typed_scalar_cold(code, name_idx, target_slot, positional, index, &type_name)
    }

    /// A variable bound to `Nil` (`my $r := Nil`) or a parameter that received
    /// it has no container an element store could put an Array or a Hash in.
    // Cost: O(1) for a slot, O(d) for a name without one, d = env tiers
    // walked; the read-only check only for a `Nil`.
    fn refuse_store_into_bound_nil(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let holds_nil = match target_slot {
            Some(slot) => self
                .locals
                .get(slot as usize)
                .is_some_and(|held| held.with_deref(Value::is_nil)),
            None => self
                .get_env_with_main_alias(crate::vm::vm_value_helpers::const_str(code, name_idx))
                .is_some_and(|held| held.with_deref(Value::is_nil)),
        };
        if holds_nil && self.exec_check_read_only_op(code, name_idx).is_err() {
            return Err(RuntimeError::assignment_ro_nil());
        }
        Ok(())
    }

    /// The name of the type object the `$` variable holds, `None` when it
    /// holds anything else.
    // Cost: as `vivify_typed_scalar`'s lookup.
    fn scalar_type_object_name(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
    ) -> Option<String> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let held_name = |held: &Value| {
            held.with_deref(|v| match v.view() {
                ValueView::Package(type_name) => Some(type_name.resolve()),
                // A missing element reads as the default of its container.
                ValueView::HashEntryRef { .. } => match v.hash_entry_read().view() {
                    ValueView::Package(type_name) => Some(type_name.resolve()),
                    _ => None,
                },
                _ => None,
            })
        };
        if Self::attr_twigil_base(name).is_some() {
            return held_name(&self.read_self_attr_cell(name)?);
        }
        match target_slot {
            Some(slot) => held_name(self.locals.get(slot as usize)?),
            None => held_name(&self.get_env_with_main_alias(name)?),
        }
    }

    // Cost: O(1) lookups plus the assignment.
    fn vivify_typed_scalar_cold(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
        positional: bool,
        index: Option<&Value>,
        type_name: &str,
    ) -> Result<Option<Vivified>, RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        // Only an `Any` has elements to vivify.
        if type_name == "Mu" {
            return Err(mu_subscript_refusal(positional, index));
        }
        if self.subscript_store_is_its_own(type_name, positional) {
            return Ok(None);
        }
        if positional && let Some(index) = index {
            self.check_vivifying_index(index)?;
        }
        let decl = self.store_decl(code, target_slot, false);
        let constraint = if Self::attr_twigil_base(&name).is_some() {
            self.scalar_attr_type_constraint(&name)
        } else {
            self.decl_type_constraint(decl, &name)
        };
        let typed = constraint.is_some();
        // The marker of a term is kept by name, and a term of a nested block
        // may have written it; the cell its closures share is its own.
        if name.starts_with('\\')
            && let Some(slot) = target_slot
            && let Some(held) = self.locals.get(slot as usize)
            && let Some(FreeVarBinding::Readonly(..)) = binding_chain_decision(held.clone())
        {
            return Err(RuntimeError::assignment_ro_type_object(type_name));
        }
        // Without a slot the name is an enclosing scope's: a term of that name
        // in a nested scope of this chunk has no say (#25663).
        let check = if target_slot.is_none() && name.starts_with('\\') {
            self.check_free_term_store(code, name_idx)
        } else {
            self.exec_check_read_only_op(code, name_idx)
        };
        if let Err(err) = check {
            // A typed parameter's type object has no `AT-POS` that vivifies
            // into the caller, so it is itself what cannot be modified. A
            // parameter that may hold a list keeps its read-only Scalar.
            let names_the_value = err.is_concrete_object_refusal()
                || (typed
                    || target_slot
                        .and_then(|slot| code.binding_descs.get(slot as usize))
                        .is_some_and(|desc| desc.flags.typed_readonly_param()))
                    && !constraint.is_some_and(|tc| self.constraint_admits_any_list(&tc))
                    && !self.is_iterable_class(type_name)
                || matches!(err.exception_value().view(),
                    ValueView::Instance { class_name, .. }
                        if class_name.resolve() == "X::Assignment::RO");
            return Err(if names_the_value {
                RuntimeError::assignment_ro_type_object(type_name)
            } else {
                err
            });
        }
        // The temporary of `(do { f($r) })<a> = 2`, bound to the read-only
        // container of a parameter: no mark by name says so.
        if let Some(held) = target_slot.and_then(|slot| self.locals.get(slot as usize))
            && let ValueView::ContainerRef(cell) = held.view()
            && let Some(kind) = cell.readonly_kind()
        {
            return Err(match kind {
                ReadonlyKind::TypeObject => RuntimeError::assignment_ro_type_object(type_name),
                _ => super::vm_check_read_only::readonly_binding_error(kind, held),
            });
        }
        // The name is bound to another variable's container (`$_` of a `given`,
        // an `is rw` or sigilless parameter), whose type decides.
        if Self::attr_twigil_base(&name).is_none() {
            let held = match target_slot {
                Some(slot) => self.locals.get(slot as usize).cloned(),
                None => self.get_env_with_main_alias(&name),
            };
            if let Some(held) = &held
                && matches!(held.view(), ValueView::ContainerRef(cell)
                    if crate::value::lookup_cell_constraint_unless_trivial(&cell).is_some())
            {
                let before = held.deref_container();
                self.vivify_typed_cell(held, positional, None)?;
                return Ok(Some(Vivified {
                    made: held.deref_container(),
                    before,
                    cell: Some(held.clone()),
                }));
            }
            // A missing element (`$_[0] = 1 for $s<a b>`): the container is
            // made in the element, not in the variable bound to it.
            let token = held.as_ref().map(|held| held.with_deref(Value::clone));
            if let Some(token) = token.filter(Value::is_hash_entry_ref_value)
                && let Some(terminal) = self.entry_terminal(&token)?
            {
                let (container, _) = self.vivified_container(type_name, positional)?;
                let container = container.itemize_for_element_store();
                let in_place = match held.as_ref().map(Value::view) {
                    Some(ValueView::ContainerRef(cell)) => {
                        self.materialize_entry_in_cell(&cell, &terminal, container.clone())?
                    }
                    _ if target_slot.is_none() => self.materialize_entry_in_captured_cell(
                        &name,
                        code.const_sym(name_idx),
                        &terminal,
                        container.clone(),
                    )?,
                    _ => false,
                };
                if in_place {
                    return Ok(None);
                }
                let cell = self.materialize_entry_cell(&terminal, container)?;
                let element = Value::container_ref(cell);
                self.set_env_with_main_alias(&name, element.clone());
                self.write_local_slot_or_name(code, target_slot, &name, element);
                return Ok(None);
            }
        }
        let (container, own) = self.vivified_container(type_name, positional)?;
        if !typed && !own {
            return Ok(None);
        }
        self.assign_scalar_by_name(code, name_idx, target_slot, container.clone())?;
        Ok(Some(Vivified {
            made: container,
            before: Value::package(crate::symbol::Symbol::intern(type_name)),
            cell: None,
        }))
    }

    /// `$s = value` for the `$` variable or attribute named by `name_idx`.
    // Cost: that of the assignment.
    fn assign_scalar_by_name(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
        value: Value,
    ) -> Result<(), RuntimeError> {
        self.stack.push(value);
        match target_slot {
            Some(slot) => self.exec_assign_expr_local_op_inner(code, slot)?,
            None => self.exec_assign_expr_op(code, name_idx, false)?,
        }
        self.stack.pop();
        Ok(())
    }

    /// The `result` of an element store that made the container `vivified`:
    /// rakudo assigns the container to the variable once the element is stored,
    /// so a refused store (`my Array[Int] $a; $a[0] = "x"`) leaves the variable
    /// undefined.
    // Cost: O(1) for a store that succeeded or made no container; else one
    // assignment.
    pub(super) fn settle_vivified<T>(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
        vivified: Option<Vivified>,
        result: Result<T, RuntimeError>,
    ) -> Result<T, RuntimeError> {
        let (Err(_), Some(vivified)) = (&result, vivified) else {
            return result;
        };
        // An element stored before the refused one stays.
        if !self.is_empty_container(&vivified.made) {
            return result;
        }
        match &vivified.cell {
            Some(cell) => {
                if let ValueView::ContainerRef(cell) = cell.view() {
                    Value::store_through_cell(&cell, &vivified.before);
                }
            }
            None => {
                let depth = self.stack.len();
                let undone =
                    self.assign_scalar_by_name(code, name_idx, target_slot, vivified.before);
                self.stack.truncate(depth);
                undone?;
            }
        }
        result
    }

    /// Whether the Array or Hash `made`, or an object of a class that is one,
    /// has no elements.
    // Cost: O(p), p = the class's ancestors.
    fn is_empty_container(&mut self, made: &Value) -> bool {
        let storage = made.descalarize();
        let storage = self
            .hyper_container_elements(storage)
            .unwrap_or_else(|| storage.clone());
        match storage.view() {
            ValueView::Array(items, _) => items.items().is_empty(),
            ValueView::Hash(entries) => entries.map.is_empty(),
            _ => false,
        }
    }

    /// The receiver of `$s.push(1)` where `$s` holds the type object `target`:
    /// an `Array` type of its own (`my Array[Int] $s`) is constructed and
    /// assigned first. Any other type keeps the method's own vivification.
    // Cost: O(s + p), s = the subsets the type stands on, p = the class's
    // ancestors, plus the construction.
    pub(super) fn vivify_append_receiver(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target: Value,
    ) -> Result<Value, RuntimeError> {
        let ValueView::Package(type_name) = target.view() else {
            return Ok(target);
        };
        let type_name = type_name.resolve();
        let base = type_name.split('[').next().unwrap_or(&type_name);
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if name.starts_with(['@', '%', '&'])
            || !self.type_object_vivifies_itself(&type_name, base, true)
        {
            return Ok(target);
        }
        self.exec_check_read_only_op(code, name_idx)?;
        let class = Value::package(crate::symbol::Symbol::intern(&type_name));
        let made = self.try_compiled_method_or_interpret(class, "new", Vec::new())?;
        self.stack.push(made);
        self.exec_assign_expr_op(code, name_idx, false)?;
        Ok(self.stack.pop().unwrap_or(Value::NIL).into_deref())
    }

    /// The same for a store that holds the variable's cell instead of its
    /// name (`$s<a>.push(1)`): the cell carries the declared type.
    // Cost: O(1) for a cell without a type or holding no type object.
    pub(super) fn vivify_typed_cell(
        &mut self,
        target: &Value,
        positional: bool,
        index: Option<&Value>,
    ) -> Result<(), RuntimeError> {
        let ValueView::ContainerRef(cell) = target.view() else {
            return Ok(());
        };
        if matches!(cell.load().view(), ValueView::Package(name) if name == crate::sym!("Mu")) {
            return Err(mu_subscript_refusal(positional, index));
        }
        if cell.readonly_kind().is_none() && crate::value::lookup_cell_constraint(&cell).is_none() {
            return Ok(());
        }
        let held = target.deref_container();
        let ValueView::Package(type_name) = held.view() else {
            return Ok(());
        };
        let type_name = type_name.resolve();
        if self.subscript_store_is_its_own(&type_name, positional) {
            return Ok(());
        }
        if positional && let Some(index) = index {
            self.check_vivifying_index(index)?;
        }
        let (container, _) = self.vivified_container(&type_name, positional)?;
        let container = self
            .coerce_container_cell_store(&cell, container)
            .map_err(|err| match err.is_concrete_object_refusal() {
                true => RuntimeError::assignment_ro_type_object(&type_name),
                false => err,
            })?
            .itemize_for_element_store();
        Value::store_through_cell(&cell, &container);
        Ok(())
    }

    /// The slot a deferred element (`my $r := $s<a>`) names, created with the
    /// containers on its way, each under the declared type of the variable or
    /// element that holds it.
    // Cost: O(k), k = path length.
    pub(crate) fn entry_terminal(
        &mut self,
        token: &Value,
    ) -> Result<Option<crate::value::EntryTerminal>, RuntimeError> {
        if let ValueView::HashEntryRef {
            root: crate::value::EntryRoot::Cell(cell),
            path,
            ..
        } = token.view()
            && let Some(first) = path.first()
        {
            let positional = matches!(first, crate::value::EntryStep::Index(_));
            self.vivify_typed_cell(&Value::container_ref(cell.clone()), positional, None)?;
        }
        self.vivify_typed_levels(token, None)?;
        Ok(token.hash_entry_terminal())
    }

    /// Gives the attribute behind `$obj.x` its type object `before` back after
    /// a refused `$obj.x[0] = 1` that made a container for it, as
    /// [`Self::settle_vivified`] does for a variable.
    // Cost: one accessor call and one accessor assignment.
    pub(crate) fn undo_accessor_vivification(
        &mut self,
        target: Value,
        method: &str,
        method_args: Vec<Value>,
        before: Value,
    ) -> Result<(), RuntimeError> {
        let made = self
            .try_compiled_method_or_interpret(target.clone(), method, method_args.clone())?
            .into_deref();
        if self.is_empty_container(&made) {
            self.assign_method_lvalue_with_values(
                None,
                target,
                method,
                method_args,
                before,
                false,
            )?;
        }
        Ok(())
    }

    /// The same for `$obj.x[0] = 1`, where the accessor of a scalar attribute
    /// answered a type object: the container is assigned to the attribute, and
    /// the answer is that attribute's value after it. `None` when the store
    /// keeps its own vivification.
    // Cost: one accessor assignment and one accessor call.
    pub(crate) fn vivify_accessor_container(
        &mut self,
        target: &Value,
        method: &str,
        method_args: &[Value],
        held: &Value,
        positional: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        let ValueView::Package(type_name) = held.view() else {
            return Ok(None);
        };
        let ValueView::Instance { class_name, .. } = target.view() else {
            return Ok(None);
        };
        let type_name = type_name.resolve();
        let typed = self
            .types
            .find_public_class_attribute(class_name.as_str(), method)
            .is_some_and(|attr| attr.sigil == '$');
        if !typed || type_name == "Any" || self.subscript_store_is_its_own(&type_name, positional) {
            return Ok(None);
        }
        let (container, _) = self.vivified_container(&type_name, positional)?;
        let assigned = self.assign_method_lvalue_with_values(
            None,
            target.clone(),
            method,
            method_args.to_vec(),
            container,
            false,
        );
        if let Err(err) = assigned {
            // An accessor that hands out no container answers the type object
            // itself.
            let read_only = !matches!(err.exception_value().view(),
                ValueView::Instance { class_name, .. }
                    if class_name.resolve().starts_with("X::TypeCheck"));
            return Err(if read_only {
                RuntimeError::assignment_ro_type_object(&type_name)
            } else {
                err
            });
        }
        self.try_compiled_method_or_interpret(target.clone(), method, method_args.to_vec())
            .map(Some)
    }

    /// Whether `constraint` is `Any`, `Mu` or `Cool`, or a subset or coercion
    /// of one.
    // Cost: O(s), s = the chain of subsets.
    fn constraint_admits_any_list(&self, constraint: &str) -> bool {
        let nominal = self.nominal_type_object_name_for_constraint(constraint);
        matches!(
            self.types.resolve_subset_base_type(&nominal).as_str(),
            "Any" | "Mu" | "Cool"
        )
    }

    /// Whether `type_name` is a class that does `Iterable`.
    // Cost: O(1) amortized (a memoized role lookup).
    fn is_iterable_class(&self, type_name: &str) -> bool {
        let base = type_name.split('[').next().unwrap_or(type_name);
        !self.types.is_role(base)
            && !matches!(base, "Iterable" | "Positional" | "Associative")
            && self.class_does_role(base, "Iterable")
    }

    /// Whether the type object serves the element store itself: a type with
    /// its own `ASSIGN-POS`, `ASSIGN-KEY` or `BIND-KEY`, or a mutable quant hash
    /// indexed by position. `Hash::Ordered` is vivified like any other `Hash`.
    // Cost: O(1) amortized (a memoized method lookup).
    pub(super) fn subscript_store_is_its_own(&mut self, type_name: &str, positional: bool) -> bool {
        let base = type_name.split('[').next().unwrap_or(type_name);
        if type_name == "Hash::Ordered" {
            return false;
        }
        (positional && MUTABLE_QUANT_HASHES.contains(&base))
            || self.has_user_method(type_name, store_protocol(positional))
            || (!positional && self.has_user_method(type_name, "BIND-KEY"))
    }

    /// The container a store through the type object `type_name` makes, and
    /// whether it is an instance of that very type; the refusal of a type
    /// whose elements are no place to assign to.
    // Cost: O(p), p = the class's ancestors, plus the construction.
    pub(super) fn vivified_container(
        &mut self,
        type_name: &str,
        positional: bool,
    ) -> Result<(Value, bool), RuntimeError> {
        // A subset makes the container of the type it is a subset of
        // (`subset S of Array[Int]; my S $t; $t[0] = 42`).
        let written = type_name;
        let nominal = self.types.resolve_subset_base_type(type_name);
        let type_name = nominal.as_str();
        let base = type_name.split('[').next().unwrap_or(type_name);
        if has_no_element_place(base, positional) || self.types.is_role(type_name) {
            return Err(RuntimeError::assignment_ro_type_object(type_name));
        }
        if positional && base == "List" {
            return Err(RuntimeError::parameter_invalid_concreteness(
                "List",
                written,
                store_protocol(positional),
                "self",
                true,
                true,
            ));
        }
        if MUTABLE_QUANT_HASHES.contains(&type_name) {
            let made = crate::vm::vm_quanthash_autoviv::empty_mutable_quanthash(type_name);
            return Ok((made, true));
        }
        if self.type_object_vivifies_itself(type_name, base, positional) {
            let class = Value::package(crate::symbol::Symbol::intern(type_name));
            let made = self.try_compiled_method_or_interpret(class, "new", Vec::new())?;
            return Ok((made, true));
        }
        let plain = if positional {
            Value::real_array(Vec::new())
        } else {
            Value::hash(crate::value::ValueMap::default())
        };
        Ok((plain, false))
    }

    /// Whether a positional slice store into a variable that holds `held` puts a
    /// new plain Array there: `held` is the type object of a type that has no
    /// elements of its own (`my $r = Int; $r[0, 1] = 5, 6`).
    // Cost: O(1) unless `held` is a type object; then O(p), p = its ancestors.
    pub(super) fn takes_plain_array(&mut self, held: &Value) -> bool {
        let ValueView::Package(name) = held.view() else {
            return false;
        };
        let name = self.types.resolve_subset_base_type(&name.resolve());
        let base = name.split('[').next().unwrap_or(&name);
        base != "Mu"
            && !has_no_element_place(base, true)
            && !self.types.is_role(&name)
            && !self.type_object_vivifies_itself(&name, base, true)
            && !self.types.class_has_user_method(&name, "ASSIGN-POS")
            && !self.types.class_has_user_method(&name, "AT-POS")
    }

    /// Whether a store through the type object makes an instance of that very
    /// type: a parameterized `Array`/`Hash` or a class built on one.
    // Cost: O(p), p = the class's ancestors.
    fn type_object_vivifies_itself(
        &mut self,
        type_name: &str,
        base: &str,
        positional: bool,
    ) -> bool {
        let wanted = if positional { "Array" } else { "Hash" };
        if type_name == wanted {
            return false;
        }
        base == wanted
            || (!positional && MUTABLE_QUANT_HASHES.contains(&base))
            || self
                .types
                .class_mro(type_name)
                .iter()
                .any(|ancestor| ancestor.resolve().split('[').next() == Some(wanted))
    }

    /// An index counted from the end of a container that does not exist yet
    /// is out of range before the container is made.
    // Cost: O(1), plus the call of a `*-1`.
    fn check_vivifying_index(&mut self, index: &Value) -> Result<(), RuntimeError> {
        if !matches!(index.view(), ValueView::Sub(_)) {
            return Ok(());
        }
        let resolved = self.call_index_code(index, 0)?;
        match resolved.view() {
            ValueView::Int(i) if i < 0 => Err(RuntimeError::out_of_range_named(
                "Effective index",
                resolved,
                "0..^Inf",
            )),
            _ => Ok(()),
        }
    }
}
