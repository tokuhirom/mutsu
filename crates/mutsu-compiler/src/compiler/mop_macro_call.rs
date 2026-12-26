//! The call form of the MOP macros: `WHAT(x)`, `HOW(x)`, `WHO(x)`,
//! `WHICH(x)`, `WHERE(x)`, `DEFINITE(x)` and `REPR(x)` (#20164).
//!
//! Rakudo's setting declares each as `sub NAME(Mu \x) { x.NAME }`, so a
//! one-argument call means the method call on its argument. It is compiled as
//! that method call, so it takes the method-call opcode and its lanes. A
//! routine of the name the program declares (in any enclosing scope, before or
//! after the call: routines are hoisted), binds (`my &WHAT = ...`) or imports
//! is what the name means instead, and the call stays a call.
//!
//! A call with another number of positional arguments stays a call, which the
//! runtime refutes the way rakudo does: "Calling WHAT() will never work with
//! declared signature (Mu \x)".

use super::*;

/// The MOP macros with a call form.
const MOP_MACRO_CALLS: &[&str] = &["WHAT", "HOW", "WHO", "WHICH", "WHERE", "DEFINITE", "REPR"];

/// Whether a call of `name` is rewritten here.
// Cost: O(1).
pub(super) fn is_rewritten(name: &str) -> bool {
    MOP_MACRO_CALLS.contains(&name) || matches!(name, "substr-rw" | "dd")
}

impl Compiler {
    /// Compile `name(args)` as `args[0].name` when it is a MOP macro's call
    /// form with one positional argument and nothing the program declares,
    /// binds or imports takes the name. Whether it did.
    // Cost: O(d), d = routines the enclosing scopes declare.
    pub(super) fn try_compile_mop_macro_call(&mut self, name: &Symbol, args: &[Expr]) -> bool {
        let [arg] = args else {
            return false;
        };
        if Self::is_named_arg_expr(arg) {
            return false;
        }
        let text = name.resolve();
        if !MOP_MACRO_CALLS.contains(&text.as_str()) || self.routine_name_taken(*name, &text) {
            return false;
        }
        self.compile_expr(&Expr::MethodCall {
            target: Box::new(arg.clone()),
            name: *name,
            args: Vec::new(),
            modifier: None,
            quoted: false,
            sugar: false,
        });
        true
    }

    /// `substr-rw(%h<a>, ...)` is `%h<a>.substr-rw(...)`: the method call is
    /// what compiles its receiver as the element's location.
    // Cost: O(d), d = routines the enclosing scopes declare.
    pub(super) fn try_compile_element_substr_rw(&mut self, name: &Symbol, args: &[Expr]) -> bool {
        let Some((target @ Expr::Index { .. }, rest)) = args.split_first() else {
            return false;
        };
        if *name != crate::sym!("substr-rw") || self.routine_name_taken(*name, "substr-rw") {
            return false;
        }
        self.compile_expr(&Expr::MethodCall {
            target: Box::new(target.clone()),
            name: *name,
            args: rest.to_vec(),
            modifier: None,
            quoted: false,
            sugar: false,
        });
        true
    }
}
