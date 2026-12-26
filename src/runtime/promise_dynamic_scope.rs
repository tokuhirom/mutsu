//! The dynamic scope a promise carries.
//!
//! Work cued on a scheduler starts with a dynamic scope of its own (#24166).
//! Code that wants its caller's dynamic variables there does what rakudo's
//! `start` does: it binds `nqp::ctx` to a promise's `$!dynamic_context` and
//! runs the work with that promise as `$*PROMISE`. A dynamic variable the
//! running code does not find is then looked up in that context.

use super::*;

impl Interpreter {
    /// `nqp::bindattr($promise, Promise, '$!dynamic_context', $ctx)`: keep the
    /// dynamic variables `ctx` sees with the promise. False when `obj` is no
    /// promise or `ctx` no context.
    // Cost: O(d), d = dynamic variables visible in `ctx`.
    pub(super) fn bind_promise_dynamic_scope(&mut self, obj: &Value, ctx: &Value) -> bool {
        let Some(promise) = promise_of(obj) else {
            return false;
        };
        let Some(env) = self.nqp_ctx_env(ctx) else {
            return false;
        };
        let scope: ValueMap = env
            .tier_dynamic_entries()
            .into_iter()
            .map(|(name, container)| (name.resolve(), container))
            .collect();
        promise.set_dynamic_scope(Value::hash(scope));
        true
    }

    /// The dynamic variable `display` (`$*x`, `@*x`) of the scope `$*PROMISE`
    /// carries: its container, or its value when it has none.
    // Cost: O(1), a lookup of `$*PROMISE` and one hash probe.
    pub(crate) fn promise_dynamic(&self, display: &str) -> Option<Value> {
        let promise = promise_of(&self.get_env_with_main_alias("*PROMISE")?)?;
        let scope = promise.dynamic_scope()?;
        let ValueView::Hash(entries) = scope.view() else {
            return None;
        };
        entries
            .get(display.strip_prefix('$').unwrap_or(display))
            .cloned()
    }

    /// Run the op at `ip`, a store to the dynamic variable at `name_idx`, on
    /// the variable of `$*PROMISE`'s dynamic scope: it is visible by name for
    /// this op alone, and what the op leaves there goes back to the promise.
    /// `None`, with nothing run, for every other variable.
    // Cost: O(1) when the name is not dynamic or some scope declares it; else
    // O(d) plus the op, d = dynamic variables the promise carries.
    pub(crate) fn exec_on_promise_dynamic(
        &mut self,
        code: &crate::opcode::CompiledCode,
        ip: &mut usize,
        compiled_fns: &crate::opcode::CompiledFns,
        name_idx: u32,
    ) -> Option<Result<(), RuntimeError>> {
        let name = code.constants[name_idx as usize].as_str()?;
        if !matches!(name.as_bytes(), [b'*', ..] | [b'@' | b'%', b'*', ..])
            || self.env().contains_key(name)
        {
            return None;
        }
        let container = self.promise_dynamic(name)?;
        let promise = promise_of(&self.get_env_with_main_alias("*PROMISE")?)?;
        self.env_mut().insert(name.to_string(), container);
        let polls = crate::vm::vm_poll::DispatchPolls::enter(code);
        let done = self.exec_one(code, ip, compiled_fns, polls);
        if let Some(stored) = self.env_mut().remove(name)
            && let Some(scope) = promise.dynamic_scope()
            && let ValueView::Hash(entries) = scope.view()
        {
            let mut entries: ValueMap = entries
                .iter()
                .map(|(k, v)| (k.clone(), v.clone()))
                .collect();
            entries.insert(name.to_string(), stored);
            promise.set_dynamic_scope(Value::hash(entries));
        }
        Some(done)
    }
}

/// The promise `value` is or holds.
// Cost: O(1).
fn promise_of(value: &Value) -> Option<crate::value::SharedPromise> {
    let value = crate::runtime::types::unwrap_varref_value(value.clone()).into_deref();
    let held = crate::builtins::method_table::promise_channel::receiver_of(value.descalarize())?;
    match held.view() {
        ValueView::Promise(promise) => Some(promise.clone()),
        _ => None,
    }
}
