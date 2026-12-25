//! The two halves of an assignment through a call (`f(...) = v`,
//! `$obj.m(...) = v`): running the call, and storing into what it answered.
//!
//! Raku evaluates the call first, then the value, then stores. The halves are
//! apart so that `OpCode::RunAssignedCall` can run the first one before the
//! value is evaluated.

use super::*;

/// What the call on the left of an assignment answered.
pub(crate) struct AssignedCall {
    pub(crate) result: Value,
    pub(crate) store: AssignedStore,
}

/// How the value is stored into an [`AssignedCall`]'s answer.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum AssignedStore {
    /// Into the container or aggregate it is.
    Through,
    /// Into an array or hash only: the routine is not `is rw`, and the error
    /// names any other answer.
    RefuseValue,
    /// Not at all: the answer is a read-only variable.
    RefuseReadonly,
    /// Into what a method answered: a refusal names it by its own `.gist`.
    MethodAnswer,
}

impl AssignedStore {
    const ALL: [Self; 4] = [
        Self::Through,
        Self::RefuseValue,
        Self::RefuseReadonly,
        Self::MethodAnswer,
    ];
}

/// Stands where the callee's name was once the call has been made. The next
/// operand then holds the answer.
const CALL_MADE: &str = "\0call made";

impl AssignedCall {
    /// The answer of a routine that is `is rw` (or not, by `rw_capable`).
    // Cost: O(1).
    pub(crate) fn of_routine(result: Value, rw_capable: bool, readonly: bool) -> Self {
        let store = match (rw_capable, readonly) {
            (false, _) => AssignedStore::RefuseValue,
            (true, true) => AssignedStore::RefuseReadonly,
            (true, false) => AssignedStore::Through,
        };
        Self { result, store }
    }

    /// The two operands that replace the callee and its arguments.
    // Cost: O(1).
    pub(crate) fn into_operands(self) -> [Value; 2] {
        let store = Value::int(self.store as i64);
        [
            Value::str_from(CALL_MADE),
            Value::array(vec![self.result, store]),
        ]
    }

    /// Reads [`Self::into_operands`] back; `None` for any other operands.
    // Cost: O(1).
    pub(crate) fn from_operands(callee: &Value, held: &Value) -> Option<Self> {
        if callee.as_str() != Some(CALL_MADE) {
            return None;
        }
        let ValueView::Array(items, _) = held.view() else {
            return None;
        };
        let store = usize::try_from(items.get(1)?.as_int()?).ok()?;
        Some(Self {
            result: items.first()?.clone(),
            store: *AssignedStore::ALL.get(store)?,
        })
    }
}

impl Interpreter {
    /// Store `value` into what the call answered.
    // Cost: O(1) plus the store.
    pub(crate) fn store_into_assigned_call(
        &mut self,
        call: AssignedCall,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        match call.store {
            AssignedStore::Through => self.assign_through_rw_result(call.result, value),
            // `sub f { @x }; f() = 3, 4`: the array is a container of its own.
            // Rakudo names any other value the routine returned: `sub f { 10 };
            // f() = 3` is `Cannot modify an immutable Int (10)`.
            AssignedStore::RefuseValue => {
                match self.store_into_aggregate_lvalue(&call.result, value)? {
                    Some(stored) => Ok(stored),
                    None => Err(RuntimeError::assignment_ro_value(call.result)),
                }
            }
            AssignedStore::RefuseReadonly => Err(RuntimeError::readonly_variable()),
            AssignedStore::MethodAnswer => {
                let value = self.fetch_proxy_for_store(value)?;
                let value = match value.view() {
                    ValueView::ContainerRef(_) if !value.container_ref_is_itemized() => {
                        value.deref_container()
                    }
                    _ => value,
                };
                self.reify_map_grep_seq(&value)?;
                if let Some(assigned) = self.assign_lvalue_container(&call.result, value.clone()) {
                    return assigned;
                }
                if let Some(stored) = self.store_into_quanthash_lvalue(&call.result, value.clone())
                {
                    return stored;
                }
                if let Some(stored) = self.store_into_aggregate_lvalue(&call.result, value)? {
                    return Ok(stored);
                }
                if let Some(thrown) = self.element_failure_error(&call.result) {
                    return Err(thrown);
                }
                Err(self.assignment_ro_error_for(call.result))
            }
        }
    }

    /// Run the method on the left of `$obj.m(...) = value` before the value is
    /// evaluated. `None`, with nothing run, where there is nothing to observe
    /// (an attribute's accessor, a method that only names a location) or the
    /// store has rules of its own: the assignment then does both at the end.
    // Cost: O(1) for an accessor; otherwise the method's dispatch and body.
    pub(crate) fn run_assigned_method(
        &mut self,
        target: &Value,
        method: &Value,
        method_args: &Value,
    ) -> Result<Option<AssignedCall>, RuntimeError> {
        let Some(name) = method.as_str() else {
            return Ok(None);
        };
        if name.starts_with('^') || self.types.registry().any_raw_invocant_method {
            return Ok(None);
        }
        let target = match target.as_varref() {
            Some((_, inner, _)) => inner.clone(),
            None => target.clone(),
        };
        let target = target.into_deref();
        let class_name = match target.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(class_name) => class_name,
            _ => return Ok(None),
        };
        let class = class_name.as_str();
        let args = Self::sub_call_args_from_value(Some(method_args));
        let def = if name.starts_with('!') {
            self.resolve_private_method_for_vm(class, name, &args)?
                .map(|(_, def)| def)
        } else {
            if !matches!(
                self.resolve_user_method_or_accessor_of(class_name, Symbol::intern(name)),
                Some(UserMethodOrAccessor::Method)
            ) {
                return Ok(None);
            }
            self.resolve_method(class, name, &args, &target)?
        };
        let Some(def) = def else {
            return Ok(None);
        };
        if def.delegation.is_some()
            || (names_a_location(&def.body)
                && !self.user_method_call_is_wrapped(class, name, &args)?)
        {
            return Ok(None);
        }
        let aggregate = matches!(
            crate::runtime::methods_mut_rw_attr::rw_method_attribute_target(&def.body),
            Some((_, '@' | '%'))
        );
        let was_lvalue = self.in_lvalue_assignment;
        self.in_lvalue_assignment = true;
        // The pending argument sources describe the assignment's operands, not
        // this call's arguments.
        let saved_sources = self.dispatch.take_pending_call_arg_sources();
        let result = self.call_method_with_values(target, name, args);
        self.dispatch.set_pending_call_arg_sources(saved_sources);
        self.in_lvalue_assignment = was_lvalue;
        let result = result?;
        Ok(Some(AssignedCall {
            // `@!a` is the array itself, not a Scalar that holds it.
            result: if aggregate {
                result.into_deref()
            } else {
                result
            },
            store: AssignedStore::MethodAnswer,
        }))
    }
}

/// Whether a method's whole body names an attribute, or an element of one or
/// of the invocant: running it early shows nothing, and the assignment knows
/// how to store there.
// Cost: O(s), s = statements of the body.
fn names_a_location(body: &[Stmt]) -> bool {
    let mut statements = body.iter().filter(|stmt| !stmt.is_marker());
    let (Some(only), None) = (statements.next(), statements.next()) else {
        return false;
    };
    crate::runtime::methods_mut_rw_attr::rw_method_attribute_target(body).is_some()
        || crate::runtime::methods_mut_rw_attr::rw_method_self_index_target(body).is_some()
        || Interpreter::rw_method_indexed_attr_target(body).is_some()
        || matches!(only, Stmt::Expr(Expr::MethodCall { name, .. })
            if crate::sym_in!(*name, "AT-KEY" | "AT-POS"))
}
