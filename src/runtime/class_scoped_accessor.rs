//! Class-scoped attribute accessors (`my @.list`) against built-in method names.

use super::*;

/// What a `my $.x` / `our $.x` declaration says about its container.
#[derive(Clone, Default)]
pub(crate) struct ClassLevelScalar {
    pub(crate) type_constraint: Option<String>,
    /// The argument of `is default(...)`.
    pub(crate) is_default: Option<crate::opcode::DeclTraitArg>,
}

impl Registry {
    /// Record that `class` declares the class-level attribute `attr`, after
    /// those it declared before.
    // Cost: O(a), a = the class's class-level attributes.
    pub(crate) fn note_class_level_attr(&mut self, class: &str, attr: &str) {
        self.class_level_attr_names.insert(attr.to_string());
        let order = self
            .class_level_attr_order
            .entry(class.to_string())
            .or_default();
        order.retain(|known| known != attr);
        order.push(attr.to_string());
    }

    /// The class-level attributes of `class`, in the order of their
    /// declarations.
    // Cost: O(a), a = the class's class-level attributes.
    pub(crate) fn class_level_attrs_as_declared<'a>(
        &'a self,
        class: &str,
    ) -> impl Iterator<Item = &'a String> {
        let held = self.classes.get(class).map(|def| &def.class_level_attrs);
        self.class_level_attr_order
            .get(class)
            .into_iter()
            .flatten()
            .filter(move |attr| held.is_some_and(|held| held.contains_key(*attr)))
    }
}

impl Interpreter {
    /// The container of the class-level attribute `$.name`: it checks what it
    /// is assigned against the declared type, and a `Nil` resets it to its
    /// default. `initial` is the written initializer's value.
    // Cost: O(1) plus the type check of `initial`.
    pub(crate) fn class_level_scalar(
        &mut self,
        (sigil, name): (char, &str),
        decl: &ClassLevelScalar,
        initial: Option<Value>,
    ) -> Result<Value, RuntimeError> {
        let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(Value::NIL));
        let constraint = decl
            .type_constraint
            .as_deref()
            .or((sigil == '&').then_some("Callable"));
        if let Some(constraint) = constraint {
            crate::value::register_container_constraint_named(
                &cell,
                constraint,
                &format!("{sigil}!{name}"),
            );
        }
        if let Some(default) = &decl.is_default {
            cell.set_default(self.eval_decl_trait_arg(default)?);
        }
        let value = match initial {
            Some(value) => self.element_store_through_cell(&cell, value)?,
            None => decl
                .type_constraint
                .as_deref()
                .and_then(crate::native_values::native_element_default)
                .unwrap_or_else(|| self.cell_nil_reset_value(&cell)),
        };
        cell.store(Self::itemize_attr_store_value('$', value));
        Ok(Value::container_ref(cell))
    }

    /// The initial value in `owner` (the class composing the role, or the role
    /// itself) of a class-level attribute a role declares.
    // Cost: O(1) plus the evaluation of its initializer.
    pub(crate) fn role_class_level_value(
        &mut self,
        name: &str,
        decl: &super::decl_types::RoleClassLevelAttr,
        owner: &str,
    ) -> Result<Value, RuntimeError> {
        let initial = match &decl.initializer {
            Some(arg) => Some(self.eval_decl_trait_arg(arg)?),
            None => None,
        };
        match decl.sigil {
            '$' | '&' => {
                let mut scalar = decl.scalar.clone();
                if let Some(constraint) = &mut scalar.type_constraint {
                    *constraint = constraint.replace("::?CLASS", owner);
                }
                self.class_level_scalar((decl.sigil, name), &scalar, initial)
            }
            '@' => Ok(initial.unwrap_or_else(|| Value::real_array(Vec::new()))),
            '%' => Ok(initial.unwrap_or_else(|| Value::hash(ValueMap::default()))),
            _ => Ok(initial.unwrap_or(Value::NIL)),
        }
    }

    /// Return the class-scoped accessor that wins the method race at its MRO
    /// level. The probe memo stores the owner; the value stays live in the
    /// registry so later assignments are visible without invalidating it.
    // Cost: O(1) amortized; the first probe after a registry write is O(d),
    // d = MRO depth.
    pub(crate) fn winning_class_scoped_accessor(
        &mut self,
        class_name: &str,
        method: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !self.types.registry().class_level_attr_names.contains(method.as_str()) {
            return None;
        }
        let Some(super::UserMethodOrAccessor::ClassScopedAccessor(owner)) =
            self.resolve_user_method_or_accessor_sym(class_name, method)
        else {
            return None;
        };
        if !args.is_empty() {
            return Some(Err(RuntimeError::new(
                super::types::arity_message::too_many_positionals(1, 1, args.len() + 1),
            )));
        }
        self.types.registry()
            .classes
            .get(owner.as_str())?
            .class_level_attrs
            .get(method.as_str())
            .cloned()
            .map(Ok)
    }


    /// The value an assignment through a class-scoped accessor stores
    /// (`C.list = ()` for `my @.list of F`): like the declaration's
    /// initializer, it is coerced to the attribute's sigil and keeps the
    /// declared element type, so the attribute stays an `Array[F]` rather
    /// than becoming the assigned `List`.
    // Cost: O(n), n = elements assigned (the sigil coercion and element checks).
    pub(crate) fn class_scoped_attr_store_value(
        &mut self,
        class_name: &str,
        attr_name: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let Some(current) = self.types.class_level_attr_container(class_name, attr_name) else {
            return Ok(value);
        };
        if let ValueView::ContainerRef(cell) = current.view() {
            let value = self.element_store_through_cell(&cell, value)?;
            return Ok(Self::itemize_attr_store_value('$', value));
        }
        let sigil = match current.view() {
            ValueView::Array(..) => '@',
            ValueView::Hash(..) => '%',
            _ => return Ok(value),
        };
        let meta = self.types.container_type_metadata(&current);
        let value = self.class_attr_assignment_source(
            meta.as_ref().map(|m| m.value_type.as_str()),
            sigil,
            value,
        )?;
        let coerced = crate::runtime::methods_signature::coerce_attr_value_by_sigil(value, sigil).detach_shared_container();
        let Some(meta) = meta else {
            return Ok(coerced);
        };
        let elem_type = match &meta.key_type {
            Some(key) => format!("{}{{{}}}", meta.value_type, key),
            None => meta.value_type.clone(),
        };
        self.finalize_typed_container_attr(None, attr_name, sigil, &elem_type, coerced)
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether `method` called with `args` on `class_name` (its type object or
    /// an instance) is a class-scoped attribute's accessor (`my @.list`,
    /// `our $.elems`), which shadows the built-in method of the same name.
    /// A per-instance attribute's accessor of that name hides it instead.
    // Cost: O(d), d = MRO depth (two MRO walks with one hash probe per level).
    pub(crate) fn class_scoped_accessor_shadows(
        &mut self,
        class_name: &str,
        method: &str,
        args: &[Value],
    ) -> bool {
        args.is_empty()
            && self.has_class_level_attr(class_name, method)
            && !self.has_public_accessor(class_name, method)
    }
}
