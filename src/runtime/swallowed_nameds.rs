//! The implicit `*%_` of a built-in method at the interpreter's entry.
//!
//! Most of the handlers behind the entry answer a method only when it is
//! called with no argument at all, so `$object.raku(:z)` missed the renderer
//! of its class and `<42>.ceiling(:z)` the one of an `IntStr`.

use super::Interpreter;
use crate::symbol::Symbol;
use crate::value::Value;

impl Interpreter {
    /// `args` without the named arguments that `method` of `target` swallows,
    /// or `None` when it swallows none. The method must be a built-in one: a
    /// method of the program reads its own named arguments, and so does the
    /// `FALLBACK` of its class, so an object is asked for a renderer only.
    // Cost: O(a), a = arguments, for a call with no named argument; otherwise
    // as `strip_undeclared_nameds_sym` plus the lookup of a user's method.
    pub(crate) fn without_swallowed_nameds(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Vec<Value>> {
        if !args.iter().any(Value::is_string_pair_value) {
            return None;
        }
        // A role mixed in, or `^add_method` on such a value, may hold the method.
        if target.is_mixin_value() && !crate::value::types::is_plain_allomorph(target) {
            return None;
        }
        let renders = matches!(method, "raku" | "gist" | "Str" | "Stringy");
        if !renders && target.plain_instance_class().is_some()
            && !Self::is_buf_value(target) {
            return None;
        }
        let symbol = Symbol::intern(method);
        // `Array.^mro(:roles)` arrives here without its `^`, and the bodies of
        // the metamethods read their named arguments from `args`.
        if !renders && crate::builtins::method_table::owner_declares("Metamodel::ClassHOW", symbol) {
            return None;
        }
        let bound = if Self::is_buf_value(target) {
            crate::builtins::strip_nameds_undeclared_by(&["Buf", "Blob"], symbol, args)
        } else {
            crate::builtins::strip_undeclared_nameds_sym(symbol, args)
        }?;
        // Asked with the arguments as written: the program's method gets them.
        let shadowed = self
            .user_shadows_builtin(target, symbol, args)
            .unwrap_or(true);
        (!shadowed && !self.native_lever_a_user_override_sym(target, symbol)).then_some(bound)
    }
}
