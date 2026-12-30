//! `flat` over a list that holds `Iterable` instances (#15322).
//!
//! `(C.new, 9).flat` reads each element's own `iterator` when `C` does
//! `Iterable` (or is an `is Range` / `is Seq` subclass), as `for`, `.map` and
//! `my @a =` already do ([`Interpreter::try_iterable_instance_items`]). The
//! flattener itself (`builtins::flat_val`) is pure and cannot ask an instance
//! for its elements, so the interpreter-aware entries replace each such
//! element with a `List` of its elements first.

use super::*;
use crate::value::ArrayKind;

/// The core routines that iterate their list arguments, so that an `Array`
/// subclass instance among them stands for its elements as an `Array` does.
/// Routines about the object itself (`elems`, `push`) are absent.
const LIST_ROUTINES: &[&str] = &[
    "sort", "reverse", "max", "min", "minmax", "map", "grep", "first", "unique", "squish",
    "repeated", "classify", "categorize", "pick", "roll", "reduce", "produce", "join", "sprintf",
    "zip", "cross", "roundrobin", "all", "any", "one", "none", "set", "bag", "mix", "slip",
    "combinations", "permutations",
];

impl Interpreter {
    /// `args` of the core routine `name` with each bare instance that iterates
    /// replaced by the list of its elements; `None` when nothing changes.
    // Cost: O(n) tag tests for n arguments; beyond them, as
    // [`Self::iterable_instance_list`] for each instance.
    pub(crate) fn list_subclass_args(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        // The junction of one `Positional` object is that of its elements, in a
        // `$` or not.
        if let ("any" | "all" | "one" | "none", [only]) = (name, args)
            && only.plain_instance_class().is_some()
            && self.type_matches_value("Positional", only)
            && let Some(list) = self.hyper_unary_object_list(only)?
        {
            return Ok(Some(vec![list]));
        }
        let sorted = match (name, args) {
            ("sort" | "reverse", [only]) => Some((None, only)),
            ("sort", [by, only]) if crate::builtins::parameters::is_code(by) => {
                Some((Some(by), only))
            }
            _ => None,
        };
        if let Some((by, only)) = sorted
            && let ValueView::Instance { class_name, .. } = only.view()
        {
            let list = self.sole_sorted_operand(name, class_name.as_str(), only)?;
            return Ok(list.map(|list| by.cloned().into_iter().chain([list]).collect()));
        }
        if !args.iter().any(Value::is_iterable_instance) || !LIST_ROUTINES.contains(&name) {
            return Ok(None);
        }
        // `slip(@a, 4)` slips the array itself.
        if name == "slip" && args.len() > 1 {
            return Ok(None);
        }
        let mut lists = Vec::with_capacity(args.len());
        for arg in args {
            // `join`/`sprintf` read an item as its text.
            let list = if matches!(name, "max" | "min" | "any" | "all" | "one" | "none")
                && args.len() == 1
            {
                // One object that only does `Iterable` is its own maximum, and
                // the one value of its junction.
                self.subclass_storage_list(arg)
            } else if !arg.instance_is_itemized() {
                self.iterable_instance_list(arg)?
            } else if matches!(name, "join" | "sprintf") {
                self.subclass_storage_list(&arg.clone().with_instance_itemized(false))
                    .map(Self::itemize_value)
            } else {
                None
            };
            lists.push(list.unwrap_or_else(|| arg.clone()));
        }
        Ok(Some(lists))
    }

    /// The list `sort($object)` or `reverse($object)` reads, `name` being the
    /// routine and `class` that of the object; `None` when the object is one
    /// item, or answers with a method of its own.
    ///
    /// A `Positional` object is the invocant of the method, a `$` or not. Any
    /// other is a `+values`: the `list` of its class when it is `Iterable` and
    /// not held in a `$`.
    // Cost: O(1) type tests and memoized method probes, plus the object's own
    // `list` or `iterator`.
    fn sole_sorted_operand(
        &mut self,
        name: &str,
        class: &str,
        only: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let own_list = self.has_user_method(class, "list");
        if self.type_matches_value("Positional", only) {
            if self.has_user_method(class, name) {
                return Ok(None);
            }
            // `Any.sort` reads the `iterator`, `Any.reverse` the `list`.
            let reads_iterator = name == "sort" && self.has_user_method(class, "iterator");
            if own_list && !reads_iterator {
                return self
                    .call_method_with_values(only.clone(), "list", Vec::new())
                    .map(Some);
            }
            let bare = only.clone().with_instance_itemized(false);
            let inherits_list = Self::bare_subclass_storage(&bare).is_some()
                || crate::builtins::native_base::has_iterable_payload(&bare);
            return match reads_iterator || inherits_list {
                true => self.iterable_instance_list(&bare),
                false => Ok(None),
            };
        }
        if !only.is_iterable_instance() || only.instance_is_itemized() {
            return Ok(None);
        }
        if own_list {
            return self
                .call_method_with_values(only.clone(), "list", Vec::new())
                .map(Some);
        }
        Ok(self.subclass_storage_list(only))
    }

    /// The list a bare instance of an `Array`, `List` or `Hash` subclass is in
    /// list context: its elements or pairs, as the built-in container holding
    /// them. `None` for a `$`-held instance, which is one item, for one whose
    /// class has its own `iterator`, and for any other value.
    // Cost: O(1) for a list, O(n) for the n pairs of a hash.
    pub(crate) fn subclass_storage_list(&mut self, value: &Value) -> Option<Value> {
        let storage = Self::bare_subclass_storage(value)?;
        let ValueView::Instance { class_name, .. } = value.view() else {
            return None;
        };
        (!self.has_user_method(class_name.as_str(), "iterator")).then_some(storage)
    }

    /// As [`Self::subclass_storage_list`], whether or not the class has its own
    /// `iterator`: what a `+@x` parameter takes from its single argument, and
    /// what a hash initializer takes from a Hash subclass among its items.
    // Cost: O(1).
    pub(crate) fn bare_subclass_storage(value: &Value) -> Option<Value> {
        if !value.is_iterable_instance() || value.instance_is_itemized() {
            return None;
        }
        let ValueView::Instance { attributes, .. } = value.view() else {
            return None;
        };
        let attrs = attributes.as_map();
        let storage = attrs
            .get(crate::symbol::wk::array_storage())
            .or_else(|| attrs.get(crate::symbol::wk::hash_storage()))?
            .deref_container();
        Some(storage.deitemize_element())
    }

    /// `items` of a hash initializer with each bare Hash subclass instance
    /// replaced by the hash it holds, so that its pairs are spliced
    /// (`%h = %sub, k => 1`); an Array subclass is one key there.
    // Cost: O(n) tag tests; beyond them, O(1) for each instance.
    pub(crate) fn expand_hash_subclasses(items: Vec<Value>) -> Vec<Value> {
        if !items.iter().any(Value::is_iterable_instance) {
            return items;
        }
        items
            .into_iter()
            .map(|item| match Self::bare_subclass_storage(&item) {
                Some(storage) if storage.is_hash_view_value() => storage,
                _ => item,
            })
            .collect()
    }

    /// The list a bare `value` contributes to a flattening parameter
    /// (`*@x`): the storage of an Array/Hash subclass, else what the
    /// class's `iterator` gives. `None` when `value` is one item.
    // Cost: O(1), or O(n) plus the `iterator` calls for n elements.
    pub(crate) fn iterable_instance_list(
        &mut self,
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        if !value.is_iterable_instance() || value.instance_is_itemized() {
            return Ok(None);
        }
        if let Some(list) = self.subclass_storage_list(value) {
            return Ok(Some(list));
        }
        Ok(self.try_iterable_instance_items(value)?.map(|items| {
            Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(items)),
                ArrayKind::List,
            )
        }))
    }

    /// The single argument of `append`/`prepend` as the list whose elements it
    /// adds, when it is a bare instance of an Array/Hash subclass; any other
    /// argument as it is (an object of a class that only does `Iterable` is
    /// one element there, as in rakudo).
    // Cost: as [`Self::iterable_instance_list`].
    pub(crate) fn list_subclass_operand(&mut self, arg: &Value) -> Result<Value, RuntimeError> {
        let is_subclass = matches!(
            arg.view(),
            ValueView::Instance { attributes, .. }
                if attributes.contains_key(crate::symbol::wk::array_storage())
                    || attributes.contains_key(crate::symbol::wk::hash_storage())
        );
        if !is_subclass {
            return Ok(arg.clone());
        }
        Ok(self
            .iterable_instance_list(arg)?
            .unwrap_or_else(|| arg.clone()))
    }

    /// `target` (a list-like value) with every `Iterable` instance among the
    /// elements `flat` descends into replaced by a `List` of its elements;
    /// `None` when there is no such instance. `Array` elements are items
    /// (itemized) and are not descended into.
    // Cost: O(n) tag scan over the n elements `flat` would visit, plus the
    // `iterator` of each instance found. The `flat` sub and a `Seq`
    // receiver's `.flat` use it; a `List`'s `.flat` defers to its pull
    // instead (#15962).
    pub(crate) fn expand_iterable_instances(
        &mut self,
        target: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        match target.view() {
            ValueView::Array(items, kind @ (ArrayKind::List | ArrayKind::ItemList)) => Ok(self
                .expand_instance_items(items.as_slice())?
                .map(|expanded| {
                    Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(expanded)),
                        kind,
                    )
                })),
            ValueView::Seq(items) => Ok(self
                .expand_instance_items(&items)?
                .map(Value::seq)),
            _ => Ok(None),
        }
    }

    /// The items with instances expanded, or `None` when none needed it.
    fn expand_instance_items(
        &mut self,
        items: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        if !items.iter().any(may_hold_iterable_instance) {
            return Ok(None);
        }
        let mut out = Vec::with_capacity(items.len());
        let mut changed = false;
        for item in items {
            match item.view() {
                ValueView::Instance { .. } | ValueView::Mixin(..) => {
                    if let Some(list) = self.subclass_storage_list(item) {
                        out.push(list);
                        changed = true;
                        continue;
                    }
                    if !item.instance_is_itemized()
                        && let Some(elements) = self.try_iterable_instance_items(item)?
                    {
                        let elements = self
                            .expand_instance_items(&elements)?
                            .unwrap_or(elements);
                        out.push(Value::array_with_kind(
                            crate::gc::Gc::new(crate::value::ArrayData::new(elements)),
                            ArrayKind::List,
                        ));
                        changed = true;
                        continue;
                    }
                    out.push(item.clone());
                }
                ValueView::Array(inner, ArrayKind::List) => {
                    match self.expand_instance_items(inner.as_slice())? {
                        Some(expanded) => {
                            out.push(Value::array_with_kind(
                                crate::gc::Gc::new(crate::value::ArrayData::new(expanded)),
                                ArrayKind::List,
                            ));
                            changed = true;
                        }
                        None => out.push(item.clone()),
                    }
                }
                // `flat` descends into a pull list (`(Channel.list, 9).flat`);
                // read it to its end so the pure flattener sees its elements.
                ValueView::LazyList(ll) if ll.is_unfinished_pull() => {
                    let elements = self.force_lazy_list_vm(&ll)?;
                    out.push(Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(elements)),
                        ArrayKind::List,
                    ));
                    changed = true;
                }
                ValueView::Slip(inner) => match self.expand_instance_items(&inner)? {
                    Some(expanded) => {
                        out.push(Value::slip(expanded));
                        changed = true;
                    }
                    None => out.push(item.clone()),
                },
                _ => out.push(item.clone()),
            }
        }
        Ok(changed.then_some(out))
    }

    /// One chunk of a deferred `.flat` ([`crate::value::MapGrepMode::Flat`],
    /// #15962): flatten the source elements `start..end` in turn, stopping
    /// once `max_produced` elements were produced. An `Iterable` instance is
    /// read through its own `iterator` only when the pull reaches it.
    // Cost: O(t) over the t nodes under the elements consumed, plus the
    // `iterator` of each `Iterable` instance among them.
    pub(crate) fn flat_pull_items(
        &mut self,
        items: &crate::value::MapGrepItems,
        start: usize,
        end: usize,
        max_produced: Option<usize>,
        out: &mut crate::value::PullOut,
    ) -> Result<(), RuntimeError> {
        let base = out.produced.len();
        let Some(limit) = max_produced else {
            for item in items.slice(start, end) {
                out.consumed += 1;
                self.flat_one_into(&item, out)?;
            }
            return Ok(());
        };
        let mut pos = start;
        while pos < end && out.produced.len() - base < limit {
            let Some(item) = items.get(pos) else {
                break;
            };
            pos += 1;
            out.consumed += 1;
            self.flat_one_into(&item, out)?;
        }
        Ok(())
    }

    /// Append what one element of a flattened `List` contributes to `out`.
    // Cost: O(t), t = nodes under `item`, plus the `iterator` of each
    // `Iterable` instance among them.
    fn flat_one_into(
        &mut self,
        item: &Value,
        out: &mut crate::value::PullOut,
    ) -> Result<(), RuntimeError> {
        if out.reads_values
            && let ValueView::Seq(body) = item.view()
            && !body.is_cached()
            && !item.is_unread_list()
            && (body.is_map_grep_source() || body.is_gather_source())
        {
            self.pull_seq_values(&body)?;
        }
        let out = &mut out.produced;
        if item.is_scalar_leaf() {
            out.push(item.clone());
            return Ok(());
        }
        // The pure flattener reads a nested `.map`/`.grep` Seq's elements.
        self.reify_nested_map_grep_for_read_element(item)?;
        if may_hold_iterable_instance(item)
            && let Some(mut expanded) = self.expand_instance_items(std::slice::from_ref(item))?
            && let Some(expanded) = expanded.pop()
        {
            crate::builtins::flat_val(&expanded, out, true);
            return Ok(());
        }
        crate::builtins::flat_val(item, out, true);
        Ok(())
    }

    /// Whether a list-like `target` has an element `flat` would have to ask
    /// an instance about ([`Self::expand_iterable_instances`] answers it).
    // Cost: O(n) tag scan over the elements `flat` would visit.
    pub(crate) fn flat_may_hold_iterable_instance(target: &Value) -> bool {
        match target.view() {
            ValueView::Array(items, ArrayKind::List | ArrayKind::ItemList) => {
                items.iter().any(may_hold_iterable_instance)
            }
            ValueView::Seq(items) => items.iter().any(may_hold_iterable_instance),
            _ => false,
        }
    }

}

/// Whether `item` is, or contains where `flat` descends, an instance.
// Cost: O(1) for a scalar, O(m) for a nested list of m elements.
fn may_hold_iterable_instance(item: &Value) -> bool {
    // The tag settles every scalar element without decoding a view.
    if let Some(settled) = item.flat_scan_class() {
        return settled;
    }
    match item.view() {
        ValueView::Instance { .. } | ValueView::Mixin(..) => true,
        // An on-demand pull list not yet read to its end (#17435).
        ValueView::LazyList(ll) => ll.is_unfinished_pull(),
        ValueView::Array(inner, ArrayKind::List) => {
            inner.iter().any(may_hold_iterable_instance)
        }
        ValueView::Slip(inner) => inner.iter().any(may_hold_iterable_instance),
        _ => false,
    }
}
