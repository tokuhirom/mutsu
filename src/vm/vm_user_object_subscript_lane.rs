//! `$obj[$i]` and `$obj{$k}` on an object whose class declares its own
//! `AT-POS`/`AT-KEY` (#23784).
//!
//! The general subscript op asks some forty questions about the operands
//! before it reaches the arm that calls the method, and that arm resolved the
//! method by name on every read: ~25k instructions against ~3k for the same
//! method called as `$obj.AT-POS($i)`. None of those questions can change the
//! answer for a plain object and a plain `Int` or `Str` subscript, so the lane
//! answers that shape first and calls the method through the receiver's
//! method-call plan, as the plain call does (`vm_method_object_plan`).

use super::*;

impl Interpreter {
    /// Answer the subscript on top of the stack (object below, key above) when
    /// the object is an ordinary instance of a class with its own accessor and
    /// the key a plain `Int` (or, in braces, a plain `Str`). `None` leaves the
    /// stack as it was for the general op.
    // Cost: O(m) for the class probes, m = classes in the MRO, plus the
    // method's planned call.
    pub(super) fn user_object_subscript_lane(
        &mut self,
        is_positional: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if self.dispatch.skip_postcircumfix_overload || self.dispatch.type_name_subscript {
            return None;
        }
        let at = self.stack.len().checked_sub(2)?;
        let class_name = self.stack[at].as_instance()?.class_name;
        let int_key = match self.stack[at + 1].view() {
            ValueView::Int(_) => true,
            ValueView::Str(_) if !is_positional => false,
            _ => return None,
        };
        let method = if is_positional {
            crate::sym!("AT-POS")
        } else {
            crate::sym!("AT-KEY")
        };
        let class = class_name.as_str();
        if !self.has_user_method_including_role(class, method.as_str())
            || !self.types.instance_is_plain_user_object(class)
            || self.user_subscript_routine_may_answer(is_positional)
        {
            return None;
        }
        let key = self.stack.pop()?;
        let object = self.stack.pop()?;
        // The key is the subscript's value; it came from no variable.
        self.dispatch.set_pending_call_arg_sources(None);
        let answer = self.try_method_object_call_plan(
            class_name,
            method,
            None,
            &object,
            std::slice::from_ref(&key),
        );
        match answer {
            Some(Ok(value)) if value.is_nil() => {
                Some(Ok(self.nil_element_answer(&object, class, int_key)))
            }
            Some(answer) => Some(answer),
            None => {
                self.stack.push(object);
                self.stack.push(key);
                None
            }
        }
    }

    /// What a subscript of `object` (an instance of `class`) answers when its
    /// accessor returned `Nil`: the container's element default, or `Any` for
    /// an `Int` subscript of a `Positional` that lists its own keys.
    // Cost: O(1) amortized, memoized class probes.
    pub(super) fn nil_element_answer(
        &mut self,
        object: &Value,
        class: &str,
        int_key: bool,
    ) -> Value {
        if int_key
            && self.type_matches_value("Positional", object)
            && self.has_user_method_including_role(class, "keys")
        {
            Value::package(crate::symbol::wk::any())
        } else {
            self.typed_container_default(object)
        }
    }

    /// Call the subscript or call protocol method `method` of `object`
    /// (`ASSIGN-POS`, `CALL-ME`) through the receiver's method-call plan when
    /// it has one, else by the full dispatch.
    // Cost: the method's planned call, or one method resolution plus the call.
    pub(super) fn call_protocol_method(
        &mut self,
        object: Value,
        method: Symbol,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if let Some(instance) = object.as_instance() {
            let owner = instance.class_name;
            if let Some(answer) =
                self.try_method_object_call_plan(owner, method, None, &object, &args)
            {
                return answer;
            }
        }
        self.try_compiled_method_or_interpret_sym(object, method, args)
    }
}
