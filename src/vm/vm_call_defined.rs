//! The `.defined` probe of `with` / `andthen` / `orelse`: one implementation
//! shared by the VM's `CallDefined` opcode and TRIR's `TrOp::CallDefined`
//! (AGENTS.md "a primitive has exactly one implementation").

use crate::runtime;
use crate::value::{AttrMap, RuntimeError, Value, ValueView};

impl crate::runtime::Interpreter {
    /// Pop the value on top of the VM stack and answer its `.defined` as a
    /// `Bool` value, plus whether a user `.defined` method ran (whose caller
    /// write-back the caller drains).
    ///
    /// A `Proxy` is asked through its FETCH, as rakudo decontainerizes the
    /// invocant of `.defined`: a `with` temp keeps the Proxy raw (so
    /// `with lv() { $_ = 'a' }` reaches its STORE), and a NULL `CArray[Str]`
    /// slot is a Proxy whose FETCH gives `(Str)`. A Failure is marked handled
    /// (`Failure.defined`), whichever construct asks.
    // Cost: O(1) (an instance's has_user_method probe is memoized per class, a
    // miss O(d), d = MRO depth); with a user `.defined` method, plus its call;
    // a Proxy operand adds its FETCH.
    pub(crate) fn call_defined_on_stack(&mut self) -> Result<(Value, bool), RuntimeError> {
        self.fetch_proxy_on_top()?;
        Self::mark_failure_handled_on_stack(&mut self.stack);
        // An itemized value (`$(Int)`) is asked itself.
        let mut val = self.stack.pop().unwrap_or(Value::NIL).into_descalarized();
        val.read_missing_element();
        // A role-composed mixin (`but role { method defined {...} }`) keeps
        // its `.defined` override in a role, not a class MRO, so the
        // Instance/Package `has_user_method` path below can't see it. Route
        // it through the shared dispatch helper (Mixin + caller
        // reconciliation) exactly as `//` (`JumpIfNotNil`) does, so
        // `orelse`/`andthen`/`notandthen` agree on the override.
        if matches!(val.view(), ValueView::Mixin(..))
            && self.types.mixin_role_has_method(&val, "defined")
        {
            let defined = self.value_is_defined_dispatch(&val);
            return Ok((Value::truth(defined), false));
        }
        if val.is_junction_value() {
            return Ok((Value::truth(self.value_is_defined_dispatch(&val)), false));
        }
        // Check if the value has a user-defined .defined method
        let class_name = match val.view() {
            ValueView::Package(name) => Some(name),
            ValueView::Instance { class_name, .. } => Some(class_name),
            _ => None,
        };
        let has_user_defined = class_name
            .as_ref()
            .is_some_and(|cn| self.has_user_method(cn.as_str(), "defined"));
        if !has_user_defined {
            return Ok((Value::truth(runtime::types::value_is_defined(&val)), false));
        }
        // Call user method directly, bypassing native method dispatch
        let cn = class_name.unwrap();
        let attrs = match val.view() {
            ValueView::Instance { attributes, .. } => attributes.to_map(),
            _ => AttrMap::new(),
        };
        // An exception the method throws is the program's, as for any other
        // method call: answering the built-in definedness instead swallowed
        // it, and the enclosing CATCH resumed after the call (EEL).
        let (result, _) =
            self.vm_run_instance_method(cn.as_str(), attrs, "defined", Vec::new(), Some(val))?;
        Ok((result, true))
    }
}
