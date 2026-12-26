//! A method call on a `Failure` (ADR-11276): its own rows first, then
//! Rakudo's `FALLBACK`, which throws the exception of the `Failure`.
//!
//! The one entry for the interpreter's call dispatch and the VM's two
//! method-call opcodes, which each carried their own copy of the "an unhandled
//! Failure explodes" check (with drifted exemption lists).

use super::*;

/// The methods an unhandled `Failure` answers without throwing even though it
/// has no row for them: the `Mu`/`Any` introspection a `Failure` inherits
/// (its identity, type and truth), and the `Exception`/`Failure` control
/// methods, which are rows of their own (`exception_control.rs`).
const ANSWERED_UNHANDLED: &[&str] = &[
    "defined",
    "item",
    "so",
    "not",
    "WHICH",
    "WHERE",
    "HOW",
    "WHY",
    "WHO",
    "WHAT",
    "DEFINITE",
    "VAR",
    "^name",
    "isa",
    "does",
    "can",
    "ACCEPTS",
    "is-handling",
    "perl",
    "rethrow",
    "die",
    "fail",
    "resume",
];

/// The methods of `Any` and `Cool` that read their invocant as a list, which a
/// `Failure` refuses also when it is handled, and the text methods that Rakudo
/// hands to its `FALLBACK`.
const REFUSED_HANDLED: &[&str] = &[
    "list", "iterator", "elems", "end", "map", "grep", "first", "sort", "reverse", "unique",
    "squish", "repeated", "head", "tail", "skip", "min", "max", "minmax", "sum", "join", "flat",
    "eager", "lazy", "cache", "Seq", "List", "Array", "Slip", "Supply", "hash", "Hash", "Map",
    "pairs", "kv", "keys", "values", "antipairs", "invert", "pairup", "pick", "roll", "rotor",
    "batch", "classify", "categorize", "reduce", "combinations", "permutations", "nodemap",
    "deepmap", "duckmap", "toggle", "slice", "snip", "zip", "rotate", "collate", "push", "pop",
    "shift", "unshift", "append", "prepend", "Range", "uc", "lc", "tc", "chars", "codes",
    "contains", "index", "substr", "comb", "match", "words", "lines", "subst", "chomp", "Date",
    "succ", "pred",
];

/// The methods of `Cool` that a handled `Failure` answers as the number it is,
/// `NaN`.
const ANSWERED_AS_NUMBER: &[&str] = &[
    "Real", "Rat", "FatRat", "Complex", "abs", "sqrt", "sin", "cos", "tan", "floor", "round",
    "ceiling", "sign", "exp", "log", "truncate", "conj", "cis", "rand",
];

/// The methods of `Cool` that a handled `Failure` answers as its text.
const ANSWERED_AS_TEXT: &[&str] = &[
    "trim", "trim-leading", "trim-trailing", "fmt", "fc", "indent", "ord", "ords", "split",
    "Version", "IO", "path", "uniname", "univals",
];

impl Interpreter {
    /// The answer of `method` called on `target` when it is a `Failure`:
    /// `Failure`'s row for the call, else, for an unhandled Failure and a
    /// method it does not answer as an object, its exception thrown (the
    /// Failure marked handled). A handled one answers a few methods as its
    /// number or its text and throws for a method it does not have. `None` for
    /// any other receiver, and for a call the rest of the dispatch answers.
    // Cost: O(k + n), k = rows named `method`, n = names in the lists above,
    // plus the cost of the row or of the method.
    pub(crate) fn failure_own_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !crate::builtins::method_table::failure::is_failure(target) {
            return None;
        }
        // A class derived from `Failure` answers with its own methods and
        // accessors first, as a subclass does (#20062).
        if let ValueView::Instance { class_name, .. } = target.view()
            && class_name != crate::sym!("Failure")
        {
            let method_sym = Symbol::intern(method);
            if self.has_user_method_of(class_name, method_sym)
                || self.has_public_accessor_memo(class_name, method_sym)
            {
                return None;
            }
        }
        let was_handled = target.is_failure_handled();
        if let Some(answer) =
            crate::builtins::method_table::failure::own_method(self, target, method, args)
        {
            // The row threw an unhandled Failure: a control exception in it is
            // for the CONTROL blocks.
            if answer.is_err()
                && !was_handled
                && target.is_failure_handled()
                && let Some(thrown) = self.throw_failed_control(target, true)
            {
                return Some(thrown.map(|()| Value::NIL));
            }
            return Some(answer);
        }
        if ANSWERED_UNHANDLED.contains(&method) {
            return None;
        }
        if target.is_failure_handled() {
            let plain = if ANSWERED_AS_NUMBER.contains(&method) {
                "Numeric"
            } else if ANSWERED_AS_TEXT.contains(&method) {
                "Str"
            } else if REFUSED_HANDLED.contains(&method) || !self.value_can_method(target, method) {
                return Some(Err(crate::builtins::method_table::failure::explode(target)));
            } else {
                return None;
            };
            let value = crate::builtins::method_table::failure::own_method(self, target, plain, &[])?;
            return Some(value.and_then(|value| {
                self.call_method_with_values(value, method, args.to_vec())
            }));
        }
        if let Some(thrown) = self.throw_failed_control(target, false) {
            return Some(thrown.map(|()| Value::NIL));
        }
        Some(Err(crate::builtins::method_table::failure::explode(target)))
    }
}
