//! Stringifying a list whose elements define their own `Str`.
//!
//! `Value::to_string_value` is a pure renderer: it knows the list shape rules
//! (space-separated, nested lists flattened) but cannot call a user-defined
//! `Str` method, so an `Instance` element rendered as the `ClassName()`
//! fallback. `.join` had always resolved elements through the interpreter;
//! `.Str` / `.Stringy` / prefix `~` had not, so `~@a` and `@a.join("")`
//! disagreed for the same array.
//!
//! Rather than duplicate the shape rules in an interpreter-aware renderer,
//! the elements are resolved *in place* — each `Instance` replaced by the
//! `Str` its class dispatches — and the resulting list handed to the same
//! pure renderer.
//!
//! A `Proxy` element resolves the same way and for the same reason (ADR-0040
//! §9.2): Rakudo renders it by calling `.Str` on it, a method call deconts its
//! invocant, and deconting a `Proxy` runs its FETCH. So it is replaced by its
//! FETCHed value, which then takes the ordinary element path — the two cases
//! compose, and a Proxy handing back an `Instance` still gets that class's
//! `.Str`.

use crate::value::{RuntimeError, Value, ValueView};

/// The aggregates a walk is inside of, so that one holding itself ends it.
type Ancestors = crate::value::ancestor_stack::AncestorStack<()>;

/// Identity of an array, a hash, a Slip or a Seq, the aggregates that can hold
/// themselves.
// Cost: O(1).
fn aggregate_node(value: &Value) -> Option<usize> {
    match value.view() {
        ValueView::Array(items, ..) => Some(crate::gc::Gc::as_ptr(&items) as usize),
        ValueView::Hash(map) => Some(crate::gc::Gc::as_ptr(&map) as usize),
        ValueView::Slip(items) => Some(items.storage_addr()),
        ValueView::Seq(body) | ValueView::HyperSeq(body) | ValueView::RaceSeq(body) => {
            Some(std::sync::Arc::as_ptr(&body) as usize)
        }
        _ => None,
    }
}

/// Identity of the `Pair` a chain step stands on: the address of its key,
/// which lives in the Pair's own heap object. Stable while the chain's root is
/// held (the root owns every later link), so a repeat means a cycle
/// (`$a = 1 => $a`), which `.Str` never finishes on rakudo.
// Cost: O(1).
fn pair_link_id(value: &Value) -> Option<usize> {
    match value.view() {
        ValueView::Pair(k, _) => Some(std::ptr::from_ref(k) as usize),
        ValueView::ValuePair(k, _) => Some(std::ptr::from_ref(k) as usize),
        _ => None,
    }
}

/// Records the links a chain walk has stood on; a revisit is a cycle.
#[derive(Default)]
struct PairChainSeen(std::collections::HashSet<usize>);

impl PairChainSeen {
    /// False when `value` is a link already walked.
    // Cost: O(1) expected.
    fn first_visit(&mut self, value: &Value) -> bool {
        pair_link_id(value).is_none_or(|id| self.0.insert(id))
    }
}

impl crate::Interpreter {
    /// Whether stringifying this value needs the interpreter: it is a list
    /// (at any nesting depth) or a `Pair` holding an `Instance` element. Everything else
    /// renders correctly from the pure `to_string_value`, so the native fast
    /// path keeps it.
    ///
    /// A self-referencing aggregate (`%h<a> = %h`) is looked into once.
    // Cost: O(n), n = the elements at every depth, up to the first hit.
    pub(crate) fn list_str_needs_interpreter(value: &Value) -> bool {
        Self::list_needs_interpreter(value, &mut Ancestors::new())
    }

    /// A range between two objects (`$date .. $later`), whose elements answer
    /// their own `Str`: a `Date` runs its formatter.
    // Cost: O(1).
    fn is_object_range(value: &Value) -> bool {
        let is_object = |end: &Value| matches!(end.view(), ValueView::Instance { .. });
        matches!(value.view(), ValueView::GenericRange { start, end, .. }
            if is_object(start) && is_object(end))
    }

    /// `$supply.list` or `$channel.list` not read to its end: a pure reader
    /// would show too few elements.
    // Cost: O(1).
    fn is_unread_pull(value: &Value) -> bool {
        matches!(value.view(), ValueView::LazyList(list) if list.is_unfinished_pull())
    }

    fn list_needs_interpreter(value: &Value, above: &mut Ancestors) -> bool {
        // Tag-probed: this runs on every `~`/`eq` operand and every
        // interpolated value (`exec_string_concat_op`), so the overwhelmingly
        // common non-list operand -- an `Int`, a `Str` -- must reject before
        // the `deref_container` clone below. The probe answers `false` only for
        // kinds that can neither be a list nor wrap one, so a rejection here is
        // exactly the `_ => false` arm of the match.
        if !value.may_hide_a_stringifiable_list() && !value.is_pair_or_hash_value() {
            return (value.is_range() && Self::is_object_range(value))
                || (value.is_lazy_list_value() && Self::is_unread_pull(value));
        }
        // The list may arrive itemized (`$[...]`, e.g. bound to a `Mu $got`
        // parameter) or behind a `ContainerRef` cell; stringification looks
        // through both.
        let value = value.deref_container();
        let value = value.descalarize();
        match value.view() {
            ValueView::Array(items, ..) => {
                let node = crate::gc::Gc::as_ptr(&items) as usize;
                Self::any_needs_interpreter(node, items.iter(), above)
            }
            ValueView::Slip(items) => {
                Self::any_needs_interpreter(items.storage_addr(), items.iter(), above)
            }
            // An already-reified Seq stringifies its elements like an Array;
            // one still holding a deferred source is left to the caller's own
            // reify guard (`reify_or_consume_seq_target`), which hands the
            // reified value back here.
            // A `Seq.new($iterator)` nothing has pulled is read by the
            // interpreter, wherever it stands in the list.
            ValueView::Seq(..) if Self::is_unread_seq(value) => true,
            ValueView::Seq(body) | ValueView::HyperSeq(body) | ValueView::RaceSeq(body) => {
                let node = std::sync::Arc::as_ptr(&body) as usize;
                value
                    .as_list_items()
                    .is_some_and(|items| Self::any_needs_interpreter(node, items.iter(), above))
            }
            // `Pair.Str` is `$!key.Str ~ "\t" ~ $!value.Str` (#21221).
            ValueView::Pair(..) | ValueView::ValuePair(..) => Self::pair_chain_needs_interpreter(value, above),
            // `Hash.Str` is its pairs' `.Str`, a line each (#23062).
            ValueView::Hash(map) => {
                let node = crate::gc::Gc::as_ptr(&map) as usize;
                Self::any_needs_interpreter(node, map.values(), above)
            }
            ValueView::LazyList(_) => Self::is_unread_pull(value),
            _ => false,
        }
    }

    /// Whether an element of the aggregate `node` needs the interpreter;
    /// `false` for an aggregate the walk is already inside.
    // Cost: as `list_str_needs_interpreter`.
    fn any_needs_interpreter<'a>(
        node: usize,
        mut items: impl Iterator<Item = &'a Value>,
        above: &mut Ancestors,
    ) -> bool {
        if above.get(node).is_some() {
            return false;
        }
        above.push(node, ());
        let needs = items.any(|item| Self::element_needs_interpreter(item, above));
        above.pop(node);
        needs
    }

    /// A string context renders a `Pair` or `Hash` value through its
    /// elements, and a `Proxy` among them owes its FETCH (ADR-0040 §9.2):
    /// `"{a => @buf[0]}"` with a bound Proxy is the fetched value, not
    /// `Proxy`. Anything else comes back untouched.
    // Cost: O(1) for a non-Pair/Hash value (a tag probe); O(n) scan for a
    // Pair/Hash, n = its elements, plus the FETCH calls when one holds a Proxy.
    pub(crate) fn fetch_nested_proxies_for_str(
        &mut self,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if value.is_pair_or_hash_value() && Self::holds_nested_proxy(&value) {
            self.resolve_proxies_in_value(&value)
        } else {
            Ok(value)
        }
    }

    /// Whether a `Pair` chain (`a => b => c`, nested on the value side) holds
    /// an element whose `Str` needs the interpreter. Walked iteratively, so a
    /// deep chain costs no native stack. A cyclic chain (`$a = 1 => $a`)
    /// answers false: the pure renderer then raises the catchable "Too deep
    /// recursion" error on it (#11217).
    // Cost: O(d), d = the chain's depth, plus the key/terminal element probes.
    fn pair_chain_needs_interpreter(value: &Value, above: &mut Ancestors) -> bool {
        let mut seen = PairChainSeen::default();
        let mut cur = value.clone();
        loop {
            if !seen.first_visit(&cur) {
                return false;
            }
            let next = match cur.view() {
                ValueView::Pair(_, v) => v.deref_container().descalarize().clone(),
                ValueView::ValuePair(k, v) => {
                    if Self::element_needs_interpreter(k, above) {
                        return true;
                    }
                    v.deref_container().descalarize().clone()
                }
                _ => return Self::element_needs_interpreter(&cur, above),
            };
            cur = next;
        }
    }

    fn element_needs_interpreter(item: &Value, above: &mut Ancestors) -> bool {
        let item = item.deref_container();
        // An element assigned from a scalar arrives ITEMIZED (`my @h = $x`
        // compiles an `ItemizeVar`), so an `Instance` element sits one `Scalar`
        // down. `.Str` on a list calls `.Str` on each element and a method call
        // deconts its invocant, so the itemization is looked through here for
        // the same reason the cell above is. Without it `my @h = $c` (with `$c`
        // an `is Array` subclass instance) reported "no interpreter needed" and
        // the pure renderer printed the `SA()` fallback for the element.
        let item = item.descalarize();
        matches!(
            item.view(),
            ValueView::Instance { .. }
                | ValueView::Mixin(..)
                | ValueView::Proxy { .. }
                // A type object answers its class's own `Str`, or warns and
                // is empty; `Nil` warns too (#23062).
                | ValueView::Package(_)
                | ValueView::Nil
        ) || crate::runtime::builtin_method_wrap::str_is_wrapped()
            // A regex warns and is its name, not its source.
            || item.is_regex_shape()
            || Self::is_unrun_nested_seq(item)
            || Self::list_needs_interpreter(item, above)
            // A `Pair`/`Hash` element holding a `Proxy` renders its FETCHed
            // value (#15772).
            || (item.is_pair_or_hash_value() && Self::value_has_proxy(item))
    }

    /// A nested `.map`/`.grep` or `gather` Seq that has not run yet: its
    /// body holds only an empty seed, so the pure renderer would print it as
    /// nothing (`(((1,2).map(*+1),),).join` gave `""`). Rakudo calls `.Str`
    /// on the element, which iterates it; here the resolver reifies it first.
    /// A Seq that was read before counts as well: the resolver refuses it.
    // Cost: O(1), a tag probe and a source-state read.
    fn is_unrun_nested_seq(item: &Value) -> bool {
        item.holds_seq_body()
            && matches!(item.view(), ValueView::Seq(body)
                | ValueView::HyperSeq(body)
                | ValueView::RaceSeq(body) if body.is_map_grep_source()
                    || body.is_gather_source()
                    || body.is_consumed())
    }

    /// Replace every `Instance` element with the string its class's `Str`
    /// dispatches, recursing into nested lists. Non-list values, and lists
    /// with no such element, are returned unchanged.
    pub(crate) fn resolve_list_element_stringifiers(
        &mut self,
        value: &Value,
    ) -> Result<Value, RuntimeError> {
        if !Self::list_str_needs_interpreter(value) {
            return Ok(value.clone());
        }
        // `callsame` of a `Str` wrapper renders the list itself; its elements
        // answer to the wrapper again.
        let bypass = self.dispatch.dispatcher_wrap_bypass.clone();
        self.dispatch
            .dispatcher_wrap_bypass
            .take_if(|(method, ..)| method == "Str");
        let resolved = self.resolve_list_stringifiers(value, &mut Ancestors::new());
        self.dispatch.dispatcher_wrap_bypass = bypass;
        resolved
    }

    /// [`Self::resolve_list_element_stringifiers`] below the aggregates
    /// `above`: a reference back to one of them stays as it is.
    fn resolve_list_stringifiers(
        &mut self,
        value: &Value,
        above: &mut Ancestors,
    ) -> Result<Value, RuntimeError> {
        let value = value.deref_container();
        let value = value.descalarize();
        // A nested un-run `.map`/`gather` element must run before its
        // elements can be read (`is_unrun_nested_seq`); reification fills
        // each body in place.
        self.reify_nested_for_text(value)?;
        let node = aggregate_node(value);
        if let Some(node) = node {
            if above.get(node).is_some() {
                return Ok(value.clone());
            }
            above.push(node, ());
        }
        let resolved = self.resolve_aggregate(value, above);
        if let Some(node) = node {
            above.pop(node);
        }
        resolved
    }

    /// `value` with its elements replaced by the strings they answer.
    // Cost: O(n) plus one `Str` call per object, n = its elements.
    fn resolve_aggregate(
        &mut self,
        value: &Value,
        above: &mut Ancestors,
    ) -> Result<Value, RuntimeError> {
        match value.view() {
            ValueView::Array(items, kind) => {
                // rakudo warns once for the holes of a sparse array.
                let mut hole_seen = false;
                let mut resolved = Vec::with_capacity(items.len());
                for (index, item) in items.iter().enumerate() {
                    let hole = items.hole_at(index);
                    if hole && hole_seen {
                        resolved.push(Value::str(String::new()));
                        continue;
                    }
                    hole_seen |= hole;
                    resolved.append(&mut self.resolve_elements(std::iter::once(item), above)?);
                }
                Ok(Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(resolved)),
                    kind,
                ))
            }
            ValueView::Slip(items) => Ok(Value::slip(self.resolve_elements(items.iter(), above)?)),
            ValueView::Seq(..) | ValueView::HyperSeq(..) | ValueView::RaceSeq(..) => {
                let items: Vec<Value> = value
                    .as_list_items()
                    .map(<[Value]>::to_vec)
                    .unwrap_or_default();
                Ok(Value::seq(self.resolve_elements(items.iter(), above)?))
            }
            ValueView::Pair(..) | ValueView::ValuePair(..) => self.resolve_pair_chain_str(value, above),
            ValueView::Hash(map) => {
                let mut data = crate::value::HashData::clone(&map);
                for item in data.map.values_mut() {
                    // A `Nil` entry reads as the hash's default, `Any`.
                    if item.is_nil() {
                        *item = Value::package(crate::sym!("Any"));
                    }
                    let mut text = self.resolve_elements(std::iter::once(&*item), above)?;
                    *item = text.remove(0);
                }
                Ok(Value::hash(data))
            }
            ValueView::LazyList(list) if list.is_unfinished_pull() => {
                let items = self.force_lazy_list_vm(&list)?;
                Ok(Value::seq(self.resolve_elements(items.iter(), above)?))
            }
            ValueView::GenericRange { .. } if Self::is_object_range(value) => {
                let items = crate::runtime::utils::value_to_list(value);
                Ok(Value::seq(self.resolve_elements(items.iter(), above)?))
            }
            _ => Ok(value.clone()),
        }
    }

    /// `Pair.Str` of a `Pair` chain: every key's `Str` and the terminal value's
    /// `Str`, tab-separated (`a => b => E` is `a\tb\t` ~ `E.Str`). Iterative,
    /// like [`Self::pair_chain_needs_interpreter`]; a cyclic chain raises the
    /// catchable "Too deep recursion" error, as the pure renderer does.
    // Cost: O(d), d = the chain's depth, plus one `Str` call per object.
    fn resolve_pair_chain_str(&mut self, value: &Value, above: &mut Ancestors) -> Result<Value, RuntimeError> {
        let mut seen = PairChainSeen::default();
        let mut parts: Vec<String> = Vec::new();
        let mut cur = value.clone();
        loop {
            if !seen.first_visit(&cur) {
                return Err(crate::value::render_guard::render_overflow_error());
            }
            let next = match cur.view() {
                ValueView::Pair(k, v) => {
                    parts.push(k.clone());
                    v.deref_container().descalarize().clone()
                }
                ValueView::ValuePair(k, v) => {
                    let r = self.resolve_elements(std::iter::once(k), above)?;
                    parts.push(r[0].to_string_value());
                    v.deref_container().descalarize().clone()
                }
                _ => {
                    let r = self.resolve_elements(std::iter::once(&cur), above)?;
                    parts.push(r[0].to_string_value());
                    break;
                }
            };
            cur = next;
        }
        Ok(Value::str(parts.join("\t")))
    }

    fn resolve_elements<'a>(
        &mut self,
        items: impl Iterator<Item = &'a Value>,
        above: &mut Ancestors,
    ) -> Result<Vec<Value>, RuntimeError> {
        let mut out = Vec::new();
        for item in items {
            // Decontainerize a `ContainerRef` element (a `:=`-bound slot, a
            // grep rw alias) so a cell-wrapped Instance still gets its
            // user-defined `.Str` -- the same decont `.join` does.
            let item = item.deref_container();
            // A `Proxy` element is a container too, and deconting one means
            // running its FETCH (ADR-0040 §9.2). The FETCHed value then takes
            // the ordinary element path below, so a Proxy that hands back an
            // Instance still gets that class's `.Str`.
            let item = if item.is_proxy_value() {
                self.resolve_proxies_in_value(&item)?
            } else {
                item
            };
            // Look through itemization for the same reason
            // `element_needs_interpreter` does -- the probe and the resolver
            // must agree on what an element *is*, or a list the probe accepted
            // would fall through this loop unchanged.
            let inner = item.descalarize();
            if let Some(r) = self.user_find_method_stringify(inner, "Str") {
                // A user `^find_method` answers `.Str`, a type object's too
                // (`find_method_intercept`).
                out.push(r?);
            } else if let Some(payload) = crate::runtime::str_subclass_payload(inner) {
                // A `Str` subclass element joins as its payload, past any
                // `Str` it declares, as rakudo's native `Str` join does (#11026).
                out.push(payload);
            } else if let Some(text) = self.wrapped_rendering(inner, crate::sym!("Str")) {
                out.push(Value::str(text?));
            } else if matches!(
                inner.view(),
                ValueView::Instance { .. } | ValueView::Mixin(..)
            ) {
                let s = self.call_method_with_values_unviewed(inner.clone(), "Str", vec![])?;
                out.push(Value::str(crate::runtime::unbox_str_answer(&s)?));
            } else if let Some(text) = self.undefined_element_str(inner)? {
                out.push(text);
            } else if let Some(name) = self.regex_str_coercion(inner) {
                out.push(name?);
            } else if Self::list_str_needs_interpreter(&item) {
                out.push(self.resolve_list_stringifiers(&item, above)?);
            } else if item.is_pair_or_hash_value() && Self::holds_nested_proxy(&item) {
                out.push(self.resolve_proxies_in_value(&item)?);
            } else {
                out.push(item);
            }
        }
        Ok(out)
    }

    /// The string an undefined element (or separator) of a stringified list
    /// contributes: the `Str` its class declares, else a warning and what the
    /// `CONTROL` handler resumes with. `None` for a defined value. The element
    /// is reached through the list, so no variable is named.
    // Cost: one `Str` dispatch or warning for an undefined value, else O(1).
    pub(crate) fn undefined_element_str(
        &mut self,
        element: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        match element.view() {
            ValueView::Nil => self
                .raise_resumable_warning(
                    "Use of Nil in string context",
                    Value::str(String::new()),
                )
                .map(Some),
            ValueView::Package(name) => {
                let type_name = name.resolve();
                if self.has_user_method(&type_name, "Str") {
                    let text = self.call_method_with_values(element.clone(), "Str", vec![])?;
                    return Ok(Some(Value::str(crate::runtime::unbox_str_answer(&text)?)));
                }
                self.warn_type_object_string_context_named(&type_name, None, false)
                    .map(Some)
            }
            _ => Ok(None),
        }
    }
}
