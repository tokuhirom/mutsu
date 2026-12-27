//! The arguments a method refuses on a type object (`Int.combinations(*-1)`,
//! `Str.uniprops("Lu")`), and those of `tree`: parts of
//! [`super::refused_argument`], which decides when to ask.

use super::methods_signature_errors::{builtin_method_no_match, builtin_type_declares};
use super::refused_argument::{has_no_text, is_code, positional, regex_called_directly};
use super::*;

impl Interpreter {
    /// The error of `method` called on the type object `target` of
    /// `type_name` with a first argument that no candidate takes; `None` when
    /// one does, and for a method that answers for itself.
    // Cost: O(a) probes, a = ancestry of the type, then the message's length.
    pub(super) fn type_object_argument_refusal(
        &mut self,
        target: &Value,
        type_name: Symbol,
        method: Symbol,
        args: &[Value],
    ) -> Option<RuntimeError> {
        let first = positional(args, 0)?.into_owned();
        if crate::sym_in!(method, "pick" | "roll") {
            return self.sampling_type_refusal(type_name, method, &first);
        }
        let is_regex = Interpreter::is_regex_like_value(&first);
        let no_text = has_no_text(&first);
        if crate::sym_in!(method, "combinations") {
            // `Any`'s method, which reads the count before anything else.
            if first.is_str_value() {
                return crate::runtime::utils::check_str_numeric(&first).err();
            }
            return (no_text || is_regex).then(|| builtin_method_no_match(&first, "Int", &[]));
        }
        // The list of the type object itself, in the methods of `Any`.
        if crate::sym_in!(method, "skip") {
            return matches!(first.view(), ValueView::ValuePair(..))
                .then(|| builtin_method_no_match(&first, "Int", &[]));
        }
        if crate::sym_in!(method, "sort") {
            return (!self.type_matches_value("Callable", &first))
                .then(|| super::methods_collection_ops::sort::sort_no_match(target, args));
        }
        // An enum has the methods of its values.
        let is_core = builtin_type_declares(target, method.as_str())
            || crate::sym_in!(method, "match" | "split") && self.types.registry().enum_types.contains_key(type_name.as_str());
        if !is_core {
            return None;
        }
        if crate::sym_in!(method, "uniprop" | "uniprops" | "unimatch") {
            return Some(builtin_method_no_match(target, method.as_str(), args));
        }
        if crate::sym_in!(method, "match" | "split") {
            let text = Value::str_from("");
            let is_text = self.type_matches_value("Str", target);
            let target = if is_text { target } else { &text };
            return no_text.then(|| builtin_method_no_match(target, method.as_str(), args));
        }
        if !no_text && !is_regex {
            return None;
        }
        if crate::sym_in!(method, "roots") {
            return Some(self.typecheck_binding_parameter_failure("$n", "Cool", &first));
        }
        crate::sym_in!(method, "fmt" | "atan2" | "log" | "exp" | "round")
            .then(|| builtin_method_no_match(target, method.as_str(), args))
    }

    /// The error of `Bool.pick(/x/)` and `Int.roll({ 1 })`. Only `Bool` and the
    /// enums have a `pick` of their own.
    // Cost: O(1) probes, then the message's length.
    fn sampling_type_refusal(
        &self,
        type_name: Symbol,
        method: Symbol,
        count: &Value,
    ) -> Option<RuntimeError> {
        let is_enum = type_name == crate::sym!("Bool")
            || self.types.registry().enum_types.contains_key(type_name.as_str());
        let is_regex = Interpreter::is_regex_like_value(count);
        if crate::sym_in!(method, "pick") {
            return (is_enum && is_regex).then(|| regex_called_directly(&[Value::int(0)]));
        }
        (is_enum && is_regex || is_code(count))
            .then(|| builtin_method_no_match(count, "Numeric", &[]))
    }

    /// The error of `$target.tree(|args)`: a closure is called with each
    /// level of the list, and what follows it goes to the `tree` of the
    /// elements, which takes no other two arguments.
    // Cost: O(a) type checks and the first element, a = arguments.
    pub(super) fn tree_refusal(&mut self, target: &Value, args: &[Value]) -> Option<RuntimeError> {
        let args: Vec<Value> = args
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
            .map(|arg| arg.deref_container().descalarize().clone())
            .collect();
        if let [level] = args.as_slice()
            && !matches!(target.view(), ValueView::Package(_))
            && let Some(refusal) = level_refusal(target, level)
        {
            return Some(refusal);
        }
        let mut target = target.clone();
        let mut left = args.as_slice();
        loop {
            let refused = match left {
                [] => false,
                _ if matches!(target.view(), ValueView::Package(_)) => true,
                [level] => matches!(level.view(), ValueView::ValuePair(..)),
                [level, ..] => !self.type_matches_value("Callable", level),
            };
            if refused {
                return Some(builtin_method_no_match(&target, "tree", left));
            }
            if left.len() < 2 {
                return None;
            }
            target = match target.view() {
                ValueView::Array(items, _) => items.first()?.deref_container().descalarize().clone(),
                ValueView::Hash(_) => crate::runtime::utils::value_to_list(&target)
                    .into_iter()
                    .next()?,
                _ if target.is_range() => crate::runtime::utils::value_to_list(&target)
                    .into_iter()
                    .next()?,
                _ => return None,
            };
            left = &left[1..];
        }
    }

}

/// The error of `$target.tree($level)` for a level that is no number.
// Cost: O(n), n = chars of a level that is a string.
fn level_refusal(target: &Value, level: &Value) -> Option<RuntimeError> {
    if Interpreter::is_regex_like_value(level) {
        return Some(regex_called_directly(std::slice::from_ref(target)));
    }
    if matches!(level.view(), ValueView::Package(name) if crate::sym_in!(name, "Any" | "Mu")) {
        return Some(builtin_method_no_match(
            target,
            "tree",
            std::slice::from_ref(level),
        ));
    }
    if let ValueView::Num(count) = level.view()
        && !count.is_finite()
        && (target.is_range()
            || matches!(
                target.view(),
                ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_) | ValueView::Hash(_)
            ))
    {
        return Some(RuntimeError::cannot_convert_number(count, "Int"));
    }
    level
        .is_str_value()
        .then(|| crate::runtime::utils::check_str_numeric(level).err())
        .flatten()
}
