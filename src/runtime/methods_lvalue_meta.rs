//! The stores of the lvalue rows for meta-object receivers (ADR-11276 §9.241):
//! `Attribute.get_value`, a repository's `next-repo`, `Variable.var` inside a
//! trait handler, and the read-only refusal of `IO::Path.SPEC`/`CWD`. Each
//! returns `None` for a receiver it does not cover, so the assignment goes on
//! down the MRO and then down the rest of the lvalue path.

use super::*;
use crate::builtins::method_table::LvalueCall;

type Answer = Option<Result<Value, RuntimeError>>;

impl Interpreter {
    /// `$attr.get_value($obj) = $v`: `Attribute.get_value` hands back the
    /// attribute's container, so assigning to it stores into the object
    /// (`self.^get_attribute_for_usage('$!lazy').get_value(self) = $v`,
    /// AttrX::Mooish).
    // Cost: as `Attribute.set_value($obj, $v)`.
    pub(crate) fn lvalue_attribute_get_value(&mut self, call: &LvalueCall<'_>) -> Answer {
        let [object] = call.args else {
            return None;
        };
        if !matches!(call.target.view(), ValueView::Instance { class_name, .. }
            if crate::value::attribute_class::is_attribute_class(class_name))
        {
            return None;
        }
        // A scalar attribute's container is assigned to, which keeps it a
        // container; `set_value` would bind the bare value in its place.
        match self.call_method_with_values(call.target.clone(), "get_value", vec![object.clone()]) {
            Ok(held) if held.is_container_ref() || held.is_proxy_value() => {
                if let Some(stored) = self.assign_lvalue_container(&held, call.value.clone()) {
                    return Some(stored);
                }
            }
            // An `@` or `%` attribute is its own container.
            Ok(held) if matches!(held.view(), ValueView::Array(..) | ValueView::Hash(_)) => {
                match self.store_into_aggregate_lvalue(&held, call.value.clone()) {
                    Ok(None) => {}
                    Ok(Some(stored)) => return Some(Ok(stored)),
                    Err(error) => return Some(Err(error)),
                }
            }
            Ok(_) => {}
            Err(error) => return Some(Err(error)),
        }
        Some(
            self.call_method_with_values(
                call.target.clone(),
                "set_value",
                vec![object.clone(), call.value.clone()],
            )
            .map(|_| call.value.clone()),
        )
    }

    /// `$repo.next-repo = $other`: a repository's link to the next one in the
    /// chain is an `rw` attribute (`CompUnit::Repository`'s `$.next-repo`).
    /// The instance's attributes are shared, so the link is set on the
    /// repository the caller holds (Pakku hands a custom repo the chain behind
    /// it this way). The row's owners cover a user subclass through its MRO.
    // Cost: O(1).
    pub(crate) fn lvalue_repo_next_repo(&mut self, call: &LvalueCall<'_>) -> Answer {
        let ValueView::Instance { attributes, .. } = call.target.view() else {
            return None;
        };
        if !call.args.is_empty() {
            return None;
        }
        attributes.insert("next-repo", call.value.clone());
        Some(Ok(call.value.clone()))
    }

    /// `$var.var = ...` inside a variable trait handler assigns the variable
    /// the `Variable` object reflects (`trait_mod:<is>(Variable $v, ...)`).
    /// The variable lives in the declaring frame, so the value rides the trait
    /// writeback relay (`exec_apply_var_trait_op`) back to it. The handler may
    /// have mixed a role into the `Variable`.
    // Cost: O(1).
    pub(crate) fn lvalue_variable_var(&mut self, call: &LvalueCall<'_>) -> Answer {
        if !call.args.is_empty() || self.types.trait_capture.key.is_none() {
            return None;
        }
        let inner = match call.target.view() {
            ValueView::Mixin(inner, _) => inner,
            _ => call.target,
        };
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = inner.view()
        else {
            return None;
        };
        if class_name != crate::sym!("Variable")
            || !attributes.as_map().contains_key(crate::sym!("__mutsu_var_target"))
        {
            return None;
        }
        // `$v.var = 'x'` on an `@`/`%` variable assigns to it, as `@a = 'x'`
        // does: the value takes the variable's shape (rakudo: `["x"]`).
        let value = match Self::var_target_from_meta_value(call.target) {
            Some(name) => {
                let shaped =
                    crate::runtime::utils::shape_value_for_sigiled_target(&name, call.value);
                match self.keep_variable_var_constraint(call.target, &name, shaped) {
                    Ok(v) => v,
                    Err(e) => return Some(Err(e)),
                }
            }
            None => call.value.clone(),
        };
        self.types.trait_capture.value = Some(value.clone());
        Some(Ok(value))
    }

    /// An assignment through `$v.var` stores into the variable the way
    /// `@a = ...` does, so a typed `@`/`%` variable (`my Bool @b is env`)
    /// keeps its element constraint: each new element is checked against it
    /// and the new contents carry it, instead of turning the variable into an
    /// untyped `Array` that the declaring frame then refuses to take back.
    // Cost: O(1) for an untyped variable; O(n) type checks for a typed one.
    fn keep_variable_var_constraint(
        &mut self,
        target: &Value,
        name: &str,
        shaped: Value,
    ) -> Result<Value, RuntimeError> {
        if !name.starts_with(['@', '%']) {
            return Ok(shaped);
        }
        let Some(current) = self.variable_var(target) else {
            return Ok(shaped);
        };
        let current = match current.view() {
            ValueView::VarRef { value, .. } => value.clone(),
            _ => current,
        };
        let Some(info) = self.types.container_type_metadata(&current) else {
            return Ok(shaped);
        };
        if info.value_type.is_empty() || self.types.has_container_type_metadata(&shaped) {
            return Ok(shaped);
        }
        let values: Vec<Value> = match shaped.view() {
            ValueView::Array(items, _) => items.iter().cloned().collect(),
            ValueView::Hash(h) => h.values().cloned().collect(),
            _ => return Ok(shaped),
        };
        for item in &values {
            if !self.declared_type_accepts(&info.value_type, item)? {
                return Err(self.type_check_element_failure(name, &info.value_type, item));
            }
        }
        Ok(self.tag_container_metadata(shaped, info))
    }

    /// `IO::Path.SPEC = ...` / `.CWD = ...`: the accessors are not `rw`, so the
    /// assignment raises `X::Assignment::RO` naming the current value, as Raku
    /// does.
    // Cost: as the accessor's read.
    fn lvalue_io_path_readonly(&mut self, call: &LvalueCall<'_>, method: &str) -> Answer {
        // Only `IO::Path` itself: a subclass may declare its own `rw` accessor.
        if !call.args.is_empty()
            || !matches!(call.target.view(), ValueView::Instance { class_name, .. }
                if class_name == crate::sym!("IO::Path"))
        {
            return None;
        }
        let cur = self
            .call_method_with_values(call.target.clone(), method, vec![])
            .unwrap_or(Value::NIL);
        let typename = crate::value::what_type_name(&cur);
        let repr = cur.to_string_value();
        Some(Err(RuntimeError::assignment_ro_typename(&typename, &repr)))
    }

    /// `IO::Path.SPEC = ...`.
    // Cost: as `IO::Path.SPEC`.
    pub(crate) fn lvalue_io_path_spec(&mut self, call: &LvalueCall<'_>) -> Answer {
        self.lvalue_io_path_readonly(call, "SPEC")
    }

    /// `IO::Path.CWD = ...`.
    // Cost: as `IO::Path.CWD`.
    pub(crate) fn lvalue_io_path_cwd(&mut self, call: &LvalueCall<'_>) -> Answer {
        self.lvalue_io_path_readonly(call, "CWD")
    }
}
