use super::*;

impl Interpreter {
    /// The compiled method binder checks the original argument, then copies
    /// an `@`/`%` parameter's aggregate, just as the general binder does. An aggregate constraint
    /// describes the argument's container type, not each copied element.
    // Cost: O(n + c), n = copied container elements, c = parameter type check cost.
    pub(crate) fn checked_method_param_copy(
        &mut self,
        pd: &ParamDef,
        value: Value,
        predicate_verified: bool,
    ) -> Result<Value, RuntimeError> {
        let value = self.check_and_coerce_param_type(pd, value, None, None, predicate_verified, false)?;
        let value = self.param_container_copy(&pd.name, value)?;
        let role = match pd.name.chars().next() {
            Some('@') => "Positional",
            Some('%') => "Associative",
            _ => return Ok(value),
        };
        if pd.type_constraint.is_none() && !self.type_matches_value(role, &value) {
            let name = crate::runtime::types::param_display_name(pd);
            return Err(self
                .typecheck_binding_parameter_failure(&name, role, &value)
                .with_parameter_object(pd, Some(&*self)));
        }
        Ok(value)
    }

    /// The value the `is copy` parameter `name` owns for the argument `value`: `@x is copy` is `my @x = value` and `%h is copy` is
    /// `my %h = value`, a fresh mutable Array or Hash of the argument's
    /// elements whatever Positional or Associative it was (a `Range`, a
    /// `Seq`, a `Bag`, #23229). A `$` copy is a fresh Scalar holding the same
    /// Array or Hash, as in rakudo (#22954). A `Proxy` is copied as what it
    /// reads.
    // Cost: O(1) for a `$` parameter (plus the FETCH of a `Proxy`); O(n), n = elements copied, produced or
    // looked at, otherwise. An unbounded `Range` or a
    // lazy `Seq` stays lazy.
    pub(crate) fn param_container_copy(
        &mut self,
        name: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let value = self.read_copy(value)?;
        let sigil = match name.chars().next() {
            Some(sigil @ ('@' | '%')) => sigil,
            _ => return Ok(value),
        };
        let copied = self.param_container_elements(sigil, name, value)?;
        // What a `Seq` hands out may be the containers of the caller's
        // elements (`@a.grep(...)`, `@a.sort`), which the copy must not write.
        Ok(if sigil == '@' {
            copied.settle_param_elements()
        } else {
            copied
        })
    }

    /// What an `is copy` parameter holds for the argument `value`: a `Proxy`
    /// is read, also when it came as the object it is (`f($p.VAR)`), and so is an
    /// element that does not exist.
    // Cost: O(1), plus the FETCH of a `Proxy`.
    pub(crate) fn read_copy(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if value.is_proxy_value()
            || (value.is_container_ref() && value.deref_container().is_proxy_value())
        {
            return Ok(self.auto_fetch_proxy(&value)?.into_deref());
        }
        // The place of a missing element (`f(@a[3])`) is no copy of it.
        if value.with_deref(Value::is_hash_entry_ref_value) {
            return Ok(value.deref_container().hash_entry_read());
        }
        Ok(value)
    }

    /// What a read-only parameter holds for the argument `value` when that is a
    /// `Proxy`: the value it reads. Any other argument is answered as it is,
    /// the `Proxy` object itself (`$p.VAR`) too.
    // Cost: O(1), plus the FETCH of a `Proxy`.
    pub(crate) fn fetched_copy(&mut self, value: Value) -> Result<Value, RuntimeError> {
        let fetches = |value: &Value| value.is_proxy_value() && !value.is_proxy_object();
        if fetches(&value) || (value.is_container_ref() && fetches(&value.deref_container())) {
            return Ok(self.auto_fetch_proxy(&value)?.into_deref());
        }
        Ok(value)
    }

    /// The Array or Hash of the elements of `value` for
    /// [`Self::param_container_copy`].
    // Cost: as there.
    fn param_container_elements(
        &mut self,
        sigil: char,
        name: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let value = value.deitemize_for_sigil_bind();
        if sigil == '@'
            && let Some(leaves) = self.assign_from_shaped(None, &value)?
        {
            return Ok(leaves);
        }
        if matches!(value.view(), ValueView::Array(..) | ValueView::Hash(..)) {
            return Ok(value.into_param_copy(sigil));
        }
        if sigil == '%' {
            let pair = matches!(value.view(), ValueView::Pair(..) | ValueView::ValuePair(..));
            return Ok(if pair || crate::runtime::utils::is_quanthash_instance(&value) {
                crate::runtime::coerce_to_hash(value)
            } else {
                value
            });
        }
        if let ValueView::LazyList(list) = value.view() {
            return if list.preserve_lazy_on_array_assign() {
                Ok(self.lazy_array_value(&list, name))
            } else {
                let list = crate::gc::Gc::clone(&list);
                Ok(Value::real_array(self.pulling_for_binding(|vm| vm.force_lazy_list_vm(&list))?))
            };
        }
        if let ValueView::Seq(body) = value.view() {
            if let Some(lazy) = self.lazy_array_from_seq(&body)? {
                return Ok(lazy);
            }
            // An endless Seq cannot be read whole.
            if body.is_lazy() {
                return Ok(value);
            }
            let body = std::sync::Arc::clone(&body);
            return Ok(Value::real_array(self.pulling_for_binding(|vm| vm.reify_seq_body(&body))?));
        }
        // The binder refuses what is no Positional, which must reach it as is.
        if !self.type_matches_value("Positional", &value)
            && !self.type_matches_value("PositionalBindFailover", &value)
        {
            return Ok(value);
        }
        if let Some(elements) = self.array_assign_decomposed_instance(&value)? {
            return Ok(elements);
        }
        Ok(crate::runtime::coerce_to_array(value))
    }
}
