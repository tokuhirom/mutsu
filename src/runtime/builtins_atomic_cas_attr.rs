//! `cas $!attr, &code` and the value an atomic store puts into a `$` variable
//! or attribute.
//!
//! An attribute's cell is the atomic primitive: the block runs on the value
//! read from it, and the result is swapped in when the cell still holds that
//! value. Nothing goes through the frame's name-keyed copies, so a block that
//! writes captured variables writes their cells as any call of it does.

use super::*;
use crate::runtime::builtins_atomic::cas_retry_matches;
use crate::token_kind::TokenKind;
use crate::value::ValueView;

/// The number a block of the form `{ $_ + 1 }` or `-> $v { $v + 1 }` adds to
/// its argument, when it is an integer literal.
// Cost: O(s), s = the block's statements (one, and its line markers).
fn added_literal(code: &Value) -> Option<Value> {
    let ValueView::Sub(sub) = code.view() else {
        return None;
    };
    if sub.empty_sig {
        return None;
    }
    let argument = match sub.params.as_slice() {
        [] => "_",
        [only] => only.as_str(),
        _ => return None,
    };
    let mut statements = sub.body.iter().filter(|s| !matches!(s, Stmt::SetLine(..)));
    let (Some(Stmt::Expr(Expr::Binary { left, op, right, .. })), None) =
        (statements.next(), statements.next())
    else {
        return None;
    };
    if *op != TokenKind::Plus {
        return None;
    }
    let added = match (left.as_ref(), right.as_ref()) {
        (Expr::Var(name), Expr::Literal(added)) | (Expr::Literal(added), Expr::Var(name))
            if name == argument =>
        {
            Value::from(added.clone())
        }
        _ => return None,
    };
    added.as_int().is_some().then_some(added)
}

/// Whether a container of the declared type `ty` takes `value` with nothing
/// to check or convert: an Int for an integer type, an object (or the type
/// object) of the very class `ty` names.
// Cost: O(|ty|).
fn plainly_of_type(value: &Value, ty: &str) -> bool {
    if value.as_int().is_some() {
        return matches!(ty, "atomicint" | "int" | "Int");
    }
    if let Some(instance) = value.as_instance() {
        return instance.class_name.as_str() == ty;
    }
    matches!(value.view(), ValueView::Package(class) if class.as_str() == ty)
}

impl Interpreter {
    /// `cas $!attr, &code`: swap what `code` answers for the attribute's value
    /// into the attribute, starting over when another thread changed it in
    /// between. The block runs outside the attributes' lock.
    // Cost: O(1) plus the block's own cost, per attempt.
    pub(super) fn cas_attr_code_loop(
        &mut self,
        name: &str,
        attrs: &crate::gc::Gc<crate::value::InstanceAttrs>,
        key: Symbol,
        code: &Value,
    ) -> Result<Value, RuntimeError> {
        let added = added_literal(code);
        let takes_value = !matches!(
            code.view(),
            ValueView::Sub(sub) if sub.params.is_empty() && sub.empty_sig
        );
        loop {
            let current = attrs.as_map().get(key).cloned().unwrap_or(Value::NIL);
            let answer = match &added {
                Some(added) if current.as_int().is_some() => {
                    crate::builtins::arith_add(current.clone(), added.clone())?
                }
                _ => {
                    let args = if takes_value {
                        vec![current.clone()]
                    } else {
                        Vec::new()
                    };
                    self.call_sub_value(code.clone(), args)?
                }
            };
            // A block may answer an unhandled Failure to report a soft miss
            // (Concurrent::Stack.pop on an empty stack): there is no value to
            // store, and `cas` answers the Failure.
            if let Some(mut err) = self.failure_to_runtime_error_if_unhandled(&answer) {
                err.control = Some(crate::value::Control::Fail);
                return Err(err);
            }
            let stored = self.atomic_assign_coerced_value(name, answer.clone())?;
            let (_, swapped) = attrs.compare_and_swap(
                key,
                |seen| cas_retry_matches(&current, seen),
                stored.clone(),
            );
            if swapped {
                // The frame's by-name copy, for the readers that still ask it.
                self.env.insert_sym_noting(Symbol::intern(name), stored.clone());
                // One item, so that a sunk `cas` leaves a Seq it stored alone.
                return Ok(Self::itemize_scalar_store_value(answer));
            }
        }
    }

    /// What an atomic store of `value` puts into `cell`, the container of the
    /// `$` variable `name`: checked against the type the container carries,
    /// which a closure over a typed variable knows by nothing else.
    // Cost: O(1) for an untyped variable and for a value that is plainly of
    // the declared type; otherwise the type check of an ordinary store.
    pub(super) fn atomic_cell_store_value(
        &mut self,
        name: &str,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let Some(constraint) = crate::value::lookup_cell_constraint_unless_trivial(cell) else {
            return self.atomic_assign_coerced_value(name, value);
        };
        if constraint.where_check.is_none()
            && constraint.hook.is_none()
            && plainly_of_type(&value, &constraint.ty)
        {
            return Ok(value);
        }
        if value.is_nil() {
            if let Some(default) = cell.default_value() {
                return Ok(default);
            }
            return self.atomic_nil_store_value(name, &constraint.ty);
        }
        // An atomic store checks a value against a coercion type and keeps it
        // as it is.
        if self.types.coercion_of(&constraint.ty).is_some()
            && self.declared_type_accepts(&constraint.ty, &value)?
        {
            return Ok(Self::itemize_scalar_store(name, value));
        }
        let value = self.coerce_container_cell_store(cell, value)?;
        Ok(Self::itemize_scalar_store(name, value))
    }

    /// What an atomic store of `Nil` puts into the variable `name` of type
    /// `constraint`: its `is default` value, else the type object, which a
    /// `:D` type refuses.
    // Cost: O(1).
    pub(super) fn atomic_nil_store_value(
        &mut self,
        name: &str,
        constraint: &str,
    ) -> Result<Value, RuntimeError> {
        if let Some(default) = self.var_default(name) {
            return Ok(default.clone());
        }
        let nominal = crate::runtime::types::strip_type_smiley(constraint).0;
        let nominal = match crate::runtime::types::parse_coercion_type(nominal) {
            Some((target, _)) => target,
            None => nominal,
        };
        let reset = Value::package(Symbol::intern(nominal));
        if self.constraint_refuses_nil(constraint) {
            return Err(self.type_check_assignment_failure(name, constraint, &reset));
        }
        Ok(reset)
    }

    /// What an atomic store of `value` puts into the attribute of `self`
    /// spelled `name` (`!count`): the value its declared type accepts or
    /// converts, or for `Nil` its default. `None` when `name` is no attribute
    /// of a class with a declared one, whose store is checked by name.
    // Cost: O(1) for an untyped attribute and for a value that is plainly of
    // the declared type; otherwise the type check of an ordinary store.
    pub(super) fn atomic_attr_store_value(
        &mut self,
        name: &str,
        value: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let bare = name.strip_prefix(['!', '.'])?;
        let class = self.attr_declaring_class(self.self_instance_class()?, name);
        let constraint = self.self_attr_type_constraint(name);
        let checked = Self::attr_where_constraint_seen();
        if !checked && !value.is_nil() {
            match constraint.as_deref() {
                None => return Some(Ok(Self::itemize_attr_store_value('$', value.clone()))),
                Some(ty) if plainly_of_type(value, ty) => return Some(Ok(value.clone())),
                Some(_) => {}
            }
        }
        // An atomic store checks a value against a coercion type and keeps it
        // as it is.
        if !value.is_nil()
            && let Some(constraint) = &constraint
            && self.types.coercion_of(constraint).is_some()
        {
            match self.declared_type_accepts(constraint, value) {
                Ok(true) => return Some(Ok(Self::itemize_attr_store_value('$', value.clone()))),
                Ok(false) => {}
                Err(error) => return Some(Err(error)),
            }
        }
        let class = class.as_str();
        Some(
            self.check_attr_store_type(class, bare, '$', value.clone())
                .map(|value| {
                    let value = self.attr_store_nil_default(class, bare, '$', value);
                    Self::itemize_attr_store_value('$', value)
                }),
        )
    }

    /// The default `Nil` resets an element of `container` to, or the value
    /// itself when it is not `Nil`.
    // Cost: O(1) plus the container's metadata lookups.
    pub(super) fn atomic_elem_store_value(&mut self, container: &Value, value: Value) -> Value {
        if value.is_nil() {
            self.typed_container_default(&container.deref_container())
        } else {
            value
        }
    }
}
