//! Stores into a `$` attribute whose slot holds a container: the attribute's
//! own, once something asked for it (`.VAR`, an `is rw` argument), or the one
//! of somebody else that `$!x := $var` bound. Either brings its own type,
//! `where` clause and default (`describe_attr_cell` gives the attribute's own
//! container those of the declaration), so the store goes by the container's
//! rules and not by the attribute's.

use std::sync::atomic::{AtomicBool, Ordering};

use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

type Cell = crate::gc::Gc<crate::value::ContainerCell>;

/// Whether some object's `$` attribute was ever bound to a container. A store
/// by a method (`$!x = 1`) looks at the attribute's slot only then: without a
/// bind the slot's container has the rules of the declaration.
static ANY_ATTR_BOUND_TO_CONTAINER: AtomicBool = AtomicBool::new(false);

/// Note that a `$` attribute was bound to a container.
// Cost: O(1).
#[inline]
pub(crate) fn note_attr_bound_to_container() {
    if !ANY_ATTR_BOUND_TO_CONTAINER.load(Ordering::Relaxed) {
        ANY_ATTR_BOUND_TO_CONTAINER.store(true, Ordering::Relaxed);
    }
}

/// The container a store into the attribute slot that holds `slot` goes to.
/// `None` for a plain value and for a share of an itemized value, which a
/// store replaces; and for a cell around a Proxy or an element that does not
/// exist yet, whose store is their own.
// Cost: O(1).
fn slot_container(slot: &Value) -> Option<Cell> {
    match slot.view() {
        ValueView::ContainerRef(cell) if !slot.container_ref_is_itemized() => {
            let held = cell.load();
            let stores_itself =
                held.is_proxy_value() || matches!(held.view(), ValueView::HashEntryRef { .. });
            (!stores_itself).then(|| cell.clone())
        }
        _ => None,
    }
}

/// The containers of its own that a clone of an object with the attributes
/// `attributes` gets where one of those is bound to a container of somebody
/// else (`$!x := $var`): the value, under the type, `where` clause and default
/// that the bound container brought.
// Cost: O(1), two flag reads, while no attribute was bound; else
// O(a), a = attributes.
pub(crate) fn cloned_bound_cells(
    attributes: &crate::value::InstanceAttrs,
) -> Vec<(crate::symbol::Symbol, Value)> {
    let bound_somewhere = ANY_ATTR_BOUND_TO_CONTAINER.load(Ordering::Relaxed)
        || crate::vm::vm_rw_attr_container::attr_bound_to_value_possible();
    if !bound_somewhere {
        return Vec::new();
    }
    let map = attributes.as_map();
    map.iter()
        .filter_map(|(key, slot)| {
            let cell = slot_container(slot)?;
            // `$!x := 5` leaves no container, in the clone either.
            if cell.is_readonly() {
                return Some((*key, slot.clone()));
            }
            let own = key
                .with_str(|key| cell.is_described_as_attr(key.rsplit('\0').next().unwrap_or(key)));
            if own {
                return None;
            }
            let copy = crate::gc::Gc::new(cell.with_same_rules(slot.deref_container()));
            Some((*key, Value::container_ref(copy)))
        })
        .collect()
}

impl Interpreter {
    /// `value` as `cell`, the container of the attribute `attr` of an object
    /// of `class`, takes it; an error where its type or `where` clause refuses
    /// the value.
    // Cost: O(1) plus the check of `value` against the container's type.
    pub(crate) fn check_attr_cell_store(
        &mut self,
        cell: &Cell,
        class: &str,
        attr: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        self.coerce_container_cell_store(cell, value)
            .map_err(|err| {
                let named_after =
                    crate::value::lookup_cell_constraint(cell).and_then(|c| c.assign_to);
                if named_after.as_deref().and_then(|n| n.strip_prefix("$!")) == Some(attr) {
                    self.with_attribute_complaint(class, attr, err)
                } else {
                    err
                }
            })
    }

    /// `$obj.attr = value` where the slot of the attribute of a `class` object
    /// holds `slot`. When that is a container, checks and stores the value
    /// there and answers what was stored; else `None`, and the caller stores
    /// by the attribute's declaration.
    // Cost: O(1) plus the check of `value` against the container's type.
    pub(crate) fn store_into_bound_attr_cell(
        &mut self,
        slot: Option<Value>,
        class: &str,
        attr: &str,
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(cell) = slot.as_ref().and_then(slot_container) else {
            return Ok(None);
        };
        if value.is_container_ref() {
            return Ok(None);
        }
        if value.is_nil()
            && let Some(ty) = crate::value::lookup_container_constraint(&cell)
            && cell.default_value().is_none()
            && self.constraint_refuses_nil(&ty)
        {
            let reset = self.cell_nil_reset_value(&cell);
            return Err(self
                .check_attr_cell_store(&cell, class, attr, reset)
                .err()
                .unwrap_or_else(|| {
                    RuntimeError::new("X::TypeCheck::Assignment: Nil resets no :D container")
                }));
        }
        let checked = self.check_attr_cell_store(&cell, class, attr, value.clone())?;
        let stored = if checked.is_nil() {
            self.cell_nil_reset_value(&cell)
        } else {
            Self::itemize_attr_store_value('$', checked)
        };
        Value::store_through_cell(&cell, &stored);
        Ok(Some(stored))
    }

    /// The container that the `$` attribute `name` (`!x` / `.x`) of the
    /// current `self` holds, once some attribute was bound to one.
    // Cost: O(1), a flag read while no attribute was bound to a container;
    // else O(m) as `with_self_attr`.
    pub(super) fn self_attr_container(&self, name: &str) -> Option<Cell> {
        if !ANY_ATTR_BOUND_TO_CONTAINER.load(Ordering::Relaxed) || name.starts_with(['@', '%', '&'])
        {
            return None;
        }
        self.held_attr_container(name)
    }

    /// The container that the slot of the `$` attribute `name` (`!x` / `.x`)
    /// of the current `self` holds, bound to it or its own.
    // Cost: as `with_self_attr`.
    fn held_attr_container(&self, name: &str) -> Option<Cell> {
        let (bare, is_private) = Self::attr_twigil_base(name)?;
        let self_val = self.get_env_self()?;
        self.with_self_attr(
            &self_val,
            None,
            crate::symbol::Symbol::intern(bare),
            is_private,
            '$',
            |_, map, key| map.get(key.as_str()).and_then(slot_container),
        )
        .flatten()
    }

    /// The container the attribute's slot holds, or the cell of an attribute bound
    /// to an
    /// element that does not exist yet (`$!x := %h<new>`), which a store makes.
    // Cost: as `with_self_attr`; O(1) for a name that is no attribute's.
    pub(super) fn bound_attr_holder(&self, name: &str) -> Option<Cell> {
        if !name.starts_with(['!', '.']) {
            return None;
        }
        if let Some(cell) = self.held_attr_container(name) {
            return Some(cell);
        }
        let (bare, is_private) = Self::attr_twigil_base(name)?;
        let self_val = self.get_env_self()?;
        self.with_self_attr(
            &self_val,
            None,
            crate::symbol::Symbol::intern(bare),
            is_private,
            '$',
            |_, map, key| match map.get(key.as_str())?.view() {
                ValueView::ContainerRef(cell)
                    if cell.lock().is_ok_and(|held| held.is_hash_entry_ref_value()) =>
                {
                    Some(cell.clone())
                }
                _ => None,
            },
        )
        .flatten()
    }

    /// The cell that stands for the container of the `$` attribute `name`
    /// (`!x` / `.x`) of the current `self`, as the value the slot holds, once
    /// something asked for that container. The local slot of `$!x` may still
    /// hold the plain value the method started with (#25626).
    // Cost: as `with_self_attr`.
    pub(super) fn self_attr_cell_value(&self, name: &str) -> Option<Value> {
        if !name.starts_with(['!', '.']) {
            return None;
        }
        let (bare, is_private) = Self::attr_twigil_base(name)?;
        let self_val = self.get_env_self()?;
        // A native attribute is no container: what it holds is not itself.
        if self
            .scalar_attr_type_constraint(name)
            .is_some_and(|ty| crate::runtime::native_types::is_native_type_name(&ty))
        {
            return None;
        }
        self.with_self_attr(
            &self_val,
            None,
            crate::symbol::Symbol::intern(bare),
            is_private,
            '$',
            |_, map, key| {
                map.get(key.as_str())
                    .filter(|slot| slot.is_container_ref())
                    .cloned()
            },
        )
        .flatten()
    }

    /// [`Self::scalar_attr_type_constraint_sym`] for an assignment: the type
    /// of the container the attribute holds, where it holds one.
    // Cost: O(1) on a memo hit, plus `self_attr_container`.
    pub(super) fn scalar_attr_store_constraint(
        &self,
        name: &str,
        name_sym: Option<crate::symbol::Symbol>,
    ) -> Option<String> {
        let declared = match name_sym {
            Some(sym) => self.scalar_attr_type_constraint_sym(name, sym),
            None => self.scalar_attr_type_constraint(name),
        }?;
        match self.self_attr_container(name) {
            Some(cell) => crate::value::lookup_cell_constraint_unless_trivial(&cell)
                .map(|c| c.ty.clone())
                .filter(|ty| !matches!(ty.as_str(), "Any" | "Mu")),
            None => Some(declared),
        }
    }

    /// What a `++` or `--` of the scalar attribute `name` stores: `new`, which
    /// its declared type has to accept (and may coerce), and its `where`
    /// clause too, as for an assignment.
    // Cost: O(1) on a memo hit, plus `self_attr_container`, the type check
    // and the clause.
    pub(super) fn checked_attr_step(
        &mut self,
        name: &str,
        name_sym: Option<crate::symbol::Symbol>,
        new: Value,
    ) -> Result<Value, crate::value::RuntimeError> {
        let mut new = new;
        if let Some(constraint) = self.scalar_attr_store_constraint(name, name_sym)
            // The step has already brought the value into a native type's range.
            && !crate::runtime::native_types::is_native_int_type(&constraint)
            && !matches!(constraint.as_str(), "num" | "num32" | "num64" | "str")
            && !(constraint == "Int" && new.as_int().is_some())
        {
            if !self.declared_type_accepts(&constraint, &new)? {
                return Err(self.type_check_assignment_failure(name, &constraint, &new));
            }
            new = loan_env!(self, try_coerce_value_for_constraint(&constraint, new))?;
        }
        if Self::attr_where_constraint_seen() {
            self.check_scalar_attr_where_on_assign(name, &new)?;
        }
        Ok(new)
    }

    /// What `$!x = Nil` leaves in the container that the attribute `name`
    /// holds. `None` where the attribute holds none, or one whose type has no
    /// type object to reset to (the store refuses the `Nil`).
    // Cost: O(1), plus `self_attr_container`.
    pub(super) fn self_attr_container_reset(&mut self, name: &str) -> Option<Value> {
        let cell = self.self_attr_container(name)?;
        if cell.is_readonly()
            || crate::value::cell_descriptor_hook::is_hooked(&cell)
            || (cell.default_value().is_none()
                && crate::value::lookup_container_constraint(&cell)
                    .is_some_and(|ty| self.constraint_refuses_nil(&ty)))
        {
            return None;
        }
        Some(self.cell_nil_reset_value(&cell))
    }
}
