//! `Any`'s list-derived methods on an object that supplies its own `list`.
//!
//! Rakudo defines `Any.kv`/`.pairs`/`.antipairs`/`.keys`/`.values` and
//! `.elems`/`.Slip`/`.flat`/`.Seq`/`.Array`/`.List`/`.hash` on a
//! defined invocant as `self.list.<method>`, so a class overriding `list`
//! answers them from that list rather than as one opaque item. `ValueList`
//! (`method list() { self.List }`) is the ecosystem case: `Tuple.kv` yields
//! the tuple's own index/value pairs.

use super::*;

impl Interpreter {
    /// `self.list.<method>` for an instance whose class defines `list` but
    /// not `method` itself; `None` when the default does not apply.
    // Cost: O(1) to decline (a memoized method probe); otherwise the user
    // `list` call plus O(n), n = elements of the list it returns.
    pub(crate) fn try_any_list_view_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        if !args.is_empty()
            || !matches!(
                method,
                "kv" | "pairs"
                    | "antipairs"
                    | "keys"
                    | "values"
                    | "elems"
                    | "Slip"
                    | "flat"
                    | "Seq"
                    | "Array"
                    | "List"
                    | "hash"
                    | "any"
                    | "all"
                    | "one"
                    | "none"
            )
        {
            return Ok(None);
        }
        let ValueView::Instance { class_name, .. } = target.view() else {
            return Ok(None);
        };
        let cn = class_name.resolve();
        if self.has_user_method(&cn, method) {
            return Ok(None);
        }
        // `Range.Seq` / `Seq.Seq` read the carried range or sequence, not a
        // `list` the subclass declares (measured, #16022).
        if method == "Seq" && crate::builtins::native_base::has_iterable_payload(target) {
            return Ok(None);
        }
        // A junction of an `Iterable` object is one of what it iterates over.
        if matches!(method, "any" | "all" | "one" | "none") && target.is_iterable_instance() {
            return Ok(None);
        }
        // `Any.Seq` is `Seq.new(self.iterator)`: a class that declares its own
        // `iterator` is read through it, never through a `list` that may well
        // be written in terms of `.Seq` itself (BinaryHeap's
        // `method list { self.Seq.list }`).
        if method == "Seq" && self.has_user_method(&cn, "iterator") {
            return Ok(None);
        }
        if !self.has_user_method(&cn, "list") {
            // `Any.hash` is `self.list.hash`; a plain user class's default
            // `list` is the one-item list of itself, so `.hash` dies with
            // the odd-number-of-elements error. Only for a class whose
            // whole MRO is user-declared: a builtin ancestor owns its `hash`.
            // `my % = self` fills the hash from `self.iterator`: a class
            // that declares its own `iterator` (JsonC's `JSON-A does
            // Iterable`) answers its pairs.
            if method == "hash" && self.has_user_method(&cn, "iterator") {
                let seq = self.try_compiled_method_or_interpret(target.clone(), "Seq", Vec::new())?;
                return self
                    .try_compiled_method_or_interpret(seq, "hash", Vec::new())
                    .map(Some);
            }
            if method == "hash" && self.types.is_plain_user_class(&cn) {
                let one = Value::array(vec![target.clone()]);
                return self
                    .try_compiled_method_or_interpret(one, "hash", Vec::new())
                    .map(Some);
            }
            return Ok(None);
        }
        let list = self.try_compiled_method_or_interpret(target.clone(), "list", Vec::new())?;
        // A `list` that hands the instance back unchanged would recurse.
        if matches!(list.view(), ValueView::Instance { .. }) {
            return Ok(None);
        }
        // `Any.values` is `self.list`.
        if method == "values" {
            return Ok(Some(list));
        }
        self.try_compiled_method_or_interpret(list, method, Vec::new())
            .map(Some)
    }

    /// What the `list` method of an object's own class answers: `Any.Set`,
    /// `Any.Bag` and the set operators read `self.list`. `None` for any other
    /// value, for a class without one, for a class with a built-in parent besides
    /// `Cool` (which owns its coercions), and where `list` answers an object.
    // Cost: O(1) to decline (a memoized method probe); otherwise the user's
    // `list` call plus O(d), d = MRO depth.
    pub(crate) fn own_list_of_object(
        &mut self,
        object: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let ValueView::Instance { class_name, .. } = object.view() else {
            return Ok(None);
        };
        let class = class_name.as_str();
        if !self.has_user_method(class, "list") || !self.types.is_plain_user_class_or_cool(class) {
            return Ok(None);
        }
        let list = self.try_compiled_method_or_interpret(object.clone(), "list", Vec::new())?;
        Ok((!matches!(list.view(), ValueView::Instance { .. })).then_some(list))
    }

}

impl crate::runtime::type_state::TypeState {
    /// Whether every class in `cn`'s MRO (bar `Any`/`Mu`) is user-declared.
    /// The registry holds the `Blob` classes too, which are lists.
    // Cost: O(d), d = MRO depth.
    pub(crate) fn is_plain_user_class(&mut self, cn: &str) -> bool {
        self.is_user_class_over(cn, &["Any", "Mu"])
    }

    /// [`Self::is_plain_user_class`], where `Cool` may be a parent too.
    // Cost: O(d), d = MRO depth.
    pub(crate) fn is_plain_user_class_or_cool(&mut self, cn: &str) -> bool {
        self.is_user_class_over(cn, &["Cool", "Any", "Mu"])
    }

    /// [`Self::is_plain_user_class_or_cool`], where the class may also compose
    /// the built-in roles of a container.
    // Cost: O(d), d = MRO depth.
    pub(crate) fn is_user_class_with_built_in_roles(&mut self, cn: &str) -> bool {
        const PARENTS: &[&str] = &["Associative", "Positional", "Iterable", "Cool", "Any", "Mu"];
        self.is_user_class_over(cn, PARENTS)
    }

    // Cost: O(d), d = MRO depth.
    fn is_user_class_over(&mut self, cn: &str, built_in: &[&str]) -> bool {
        let mro = self.class_mro(cn);
        let registry = self.registry();
        mro.iter().all(|c| {
            let name = c.resolve();
            built_in.contains(&name.as_str())
                || (registry.classes.contains_key(name.as_str())
                    && !crate::runtime::utils::is_buf_or_blob_class(name.as_str()))
        })
    }
}
