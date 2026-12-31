//! `.raku`/`.perl` on a container that holds a value whose repr is only
//! reachable through method dispatch.
//!
//! The pure renderer `builtins::methods_0arg::raku_repr::raku_value` owns every
//! container rule (bracket style, itemization, trailing commas, adverbial pair
//! keys, cycle detection). It has no interpreter, though, so an `Instance` leaf
//! falls through to `to_string_value()` — `[Foo.new(x => 1)].raku` rendered as
//! `[Foo()]`, and a built-in object type likewise (`(1.Supply,).raku` →
//! `(Supply(),)`).
//!
//! Rather than duplicate the container rules in an interpreter-side walk (the
//! shape `.gist` uses), this module keeps the single renderer and only rewrites
//! the *leaves*: each dispatch-needing element gets its `.raku` called through
//! the interpreter, and the resulting text is spliced back into a copy of the
//! tree as a `raku_raw` marker that `raku_value` emits verbatim.

use super::Interpreter;
use crate::builtins::methods_0arg::raku_repr::{
    needs_raku_dispatch, raku_leaf_is_iterable, raku_raw,
    raku_raw_iterable, raku_scalar_itemized,
};
use crate::value::ValueMap;
use crate::value::{ArrayData, HashData, RuntimeError, Value, ValueView};

/// Depth cap for the walk. Cycles are caught by container identity (below);
/// this only keeps a pathologically deep structure from blowing the stack.
const MAX_DEPTH: usize = 256;

/// Container identity, for the visited set. Only the `Gc`-backed containers can
/// participate in a cycle, so the others have no identity to track.
fn container_id(value: &Value) -> Option<usize> {
    match value.view() {
        ValueView::Array(data, _) => Some(crate::gc::Gc::as_ptr(&data) as usize),
        ValueView::Hash(data) => Some(crate::gc::Gc::as_ptr(&data) as usize),
        _ => None,
    }
}

fn typed_keys_contain(
    original_keys: &Option<ValueMap>,
    seen: &mut std::collections::HashSet<usize>,
    depth: usize,
) -> bool {
    original_keys.as_ref().is_some_and(|keys| {
        keys.values()
            .any(|k| contains_dispatch_leaf_seen(k, seen, depth + 1))
    })
}

/// Whether any leaf inside `value` needs method dispatch to render.
fn contains_dispatch_leaf(value: &Value) -> bool {
    let mut seen = std::collections::HashSet::new();
    contains_dispatch_leaf_seen(value, &mut seen, 0)
}

/// `seen` holds every container already walked — not just the ancestors. A
/// circular structure (`@a = 42, @a`) would otherwise be re-walked once per
/// path reaching it, which is exponential for a graph with two cyclic edges
/// (`%h = :b(%h), :c(@b); @b = %h, @b, 42` — `roast/S32-array/perl.t`).
fn contains_dispatch_leaf_seen(
    value: &Value,
    seen: &mut std::collections::HashSet<usize>,
    depth: usize,
) -> bool {
    if depth > MAX_DEPTH {
        return false;
    }
    if needs_raku_dispatch(value) || (depth > 0 && is_typed_aggregate(value)) {
        return true;
    }
    if let Some(id) = container_id(value)
        && !seen.insert(id)
    {
        return false;
    }
    match value.view() {
        ValueView::Scalar(inner) => contains_dispatch_leaf_seen(inner, seen, depth + 1),
        ValueView::ContainerRef(cell) => {
            let inner = cell.load();
            contains_dispatch_leaf_seen(&inner, seen, depth + 1)
        }
        ValueView::Hash(map) => {
            let values: Vec<Value> = map.map.values().cloned().collect();
            values
                .iter()
                .any(|v| contains_dispatch_leaf_seen(v, seen, depth + 1))
        }
        // A Set/Bag/Mix keeps its element *objects* in `original_keys`; those
        // are what `.raku` renders (the string keys are the internal index).
        ValueView::Set(data, _) => typed_keys_contain(&data.original_keys, seen, depth),
        ValueView::Bag(data, _) => typed_keys_contain(&data.original_keys, seen, depth),
        ValueView::Mix(data, _) => typed_keys_contain(&data.original_keys, seen, depth),
        ValueView::Capture { positional, named } => {
            positional
                .iter()
                .any(|v| contains_dispatch_leaf_seen(v, seen, depth + 1))
                || named
                    .values()
                    .any(|v| contains_dispatch_leaf_seen(v, seen, depth + 1))
        }
        ValueView::Pair(_, v) => contains_dispatch_leaf_seen(v, seen, depth + 1),
        ValueView::ValuePair(k, v) => {
            contains_dispatch_leaf_seen(k, seen, depth + 1)
                || contains_dispatch_leaf_seen(v, seen, depth + 1)
        }
        // A Range renders its endpoints, not its elements: an object endpoint
        // (`0..EC.new(n => 2)`, #20925) is rendered by its own `.raku`.
        ValueView::GenericRange { start, end, .. } => {
            let (start, end) = value.range_shown_ends((start, end));
            contains_dispatch_leaf_seen(start, seen, depth + 1)
                || contains_dispatch_leaf_seen(end, seen, depth + 1)
        }
        _ => match value.as_list_items() {
            Some(items) => {
                let items = items.to_vec();
                items
                    .iter()
                    .any(|v| contains_dispatch_leaf_seen(v, seen, depth + 1))
            }
            None => false,
        },
    }
}

/// Whether `value` is an `Array`/`Hash` with a declared element type
/// (`Array[Int]`, `Hash[Int]`). Nested inside another aggregate it renders
/// with its type (`(Array[Int].new(1, 2), 1)`), which only the interpreter's
/// typed-container rendering (`Interpreter::typed_container_raku`) knows, so
/// it is a leaf the walk dispatches. The aggregate being rendered is not its
/// own leaf: its `.raku` row renders it.
// Cost: O(1), an embedded-metadata read.
fn is_typed_aggregate(value: &Value) -> bool {
    matches!(value.view(), ValueView::Array(..) | ValueView::Hash(_))
        && crate::runtime::embedded_container_type_info(value)
            .is_some_and(|info| !info.value_type.is_empty())
}

/// Whether `value` is a *container* holding a leaf whose `.raku` needs method
/// dispatch — i.e. whether the pure native fast path must be bypassed so
/// [`Interpreter::raku_repr_with_dispatch`] can render it. A bare leaf is
/// excluded: it dispatches normally (routing it here would recurse).
pub(crate) fn container_needs_raku_dispatch(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Array(..)
            | ValueView::Seq(..)
            | ValueView::HyperSeq(..)
            | ValueView::RaceSeq(..)
            | ValueView::Slip(..)
            | ValueView::Hash(..)
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Scalar(..)
            | ValueView::Set(..)
            | ValueView::Bag(..)
            | ValueView::Mix(..)
            | ValueView::Capture { .. }
            | ValueView::GenericRange { .. }
    ) && contains_dispatch_leaf(value)
}

impl Interpreter {

    /// Rebuild `value` with every dispatch-needing leaf replaced by its
    /// interpreter-rendered `.raku` text. Containers are rebuilt in place with
    /// their kind/metadata preserved so the pure renderer still sees the same
    /// shape.
    fn expand_raku_leaves(
        &mut self,
        value: &Value,
        active: &mut Vec<usize>,
        depth: usize,
    ) -> Result<Value, RuntimeError> {
        if depth > MAX_DEPTH {
            return Ok(value.clone());
        }
        // A typed container inside the one being rendered keeps its type. Its
        // element `Scalar` adds no `$`: a typed array never shows one, and a
        // typed hash shows one only when itemized, which its own rendering
        // reads from the hash.
        if depth > 0 {
            let inner = match value.view() {
                ValueView::Scalar(inner) => inner.clone(),
                _ => value.clone(),
            };
            if let Some(text) = self.typed_aggregate_raku(&inner)? {
                return Ok(raku_raw_iterable(text));
            }
        }
        // A subtree with nothing to dispatch is shared as-is.
        if !contains_dispatch_leaf(value) {
            return Ok(value.clone());
        }
        // A container that is its own ancestor is left for `raku_value`'s cycle
        // placeholder; rebuilding it would recurse forever.
        if let Some(id) = container_id(value) {
            if active.contains(&id) {
                return Ok(value.clone());
            }
            active.push(id);
            let rebuilt = self.expand_container(value, active, depth);
            active.pop();
            return rebuilt;
        }
        self.expand_container(value, active, depth)
    }

    fn expand_container(
        &mut self,
        value: &Value,
        active: &mut Vec<usize>,
        depth: usize,
    ) -> Result<Value, RuntimeError> {
        // A list that is read on demand (`$supply.list`) is a List: pull it,
        // and render its elements.
        if let ValueView::LazyList(ll) = value.view()
            && ll.in_list_context()
            && !ll.renders_lazy_placeholder()
            && let Ok(items) = self.force_lazy_list(&ll)
        {
            let list = Value::array(items);
            let list = match list.view() {
                ValueView::Array(data, _) if ll.itemized => {
                    Value::array_with_kind(data.clone(), crate::value::ArrayKind::ItemList)
                }
                _ => list,
            };
            return self.expand_raku_leaves(&list, active, depth);
        }
        if needs_raku_dispatch(value) {
            // A `$`-held Array/Hash subclass shows its container.
            if raku_scalar_itemized(value)
                && let Some(text) = self.raku_repr_with_dispatch(value)?
            {
                return Ok(raku_raw_iterable(text));
            }
            let dispatch_target = value.clone().with_instance_itemized(false);
            return match self.dispatch_raku_leaf(&dispatch_target) {
                // The placeholder has to remember whether the leaf was
                // Iterable: the container splicing it back in applies raku's
                // trailing-comma rule to a lone Iterable element, and the
                // rendered text alone cannot say.
                Ok(rendered) => {
                    let text = rendered.to_string_value();
                    Ok(if raku_leaf_is_iterable(value) {
                        raku_raw_iterable(text)
                    } else {
                        raku_raw(text)
                    })
                }
                // Nothing answers `raku` for it: the pure renderer names it.
                Err(e) if e.is_dispatch_miss("raku") => Ok(value.clone()),
                Err(e) => Err(e),
            };
        }
        Ok(match value.view() {
            ValueView::Array(data, kind) => {
                let mut rebuilt = ArrayData::clone(&data);
                let items = rebuilt.take_items();
                // A real array's element is rendered as an element, without
                // a hash's `$` (`raku_value_as_element`); a typed hash leaf
                // is rendered here, so it is handed over de-itemized.
                let real = kind.is_real_array();
                rebuilt.replace_items_raw(
                    items
                        .iter()
                        .map(|item| {
                            let item = if real {
                                typed_hash_as_element(item)
                            } else {
                                item.clone()
                            };
                            self.expand_raku_leaves(&item, active, depth + 1)
                        })
                        .collect::<Result<_, RuntimeError>>()?,
                );
                Value::array_with_kind(crate::gc::Gc::new(rebuilt), kind)
            }
            ValueView::Hash(map) => {
                let entries: Vec<(String, Value)> = map
                    .map
                    .iter()
                    .map(|(k, v)| (k.clone(), v.clone()))
                    .collect();
                let mut rebuilt = HashData::clone(&map);
                for (k, v) in entries {
                    let expanded = self.expand_raku_leaves(&v, active, depth + 1)?;
                    rebuilt.map.insert(k, expanded);
                }
                let itemized = value.hash_is_itemized();
                Value::hash(rebuilt).with_hash_itemized(itemized)
            }
            ValueView::Pair(key, v) => {
                let key = key.clone();
                let v = v.clone();
                Value::pair(key, self.expand_raku_leaves(&v, active, depth + 1)?)
            }
            ValueView::ValuePair(k, v) => {
                let (k, v) = (k.clone(), v.clone());
                // A type-object key renders by its name in parens (`(P) => 7`)
                // even when its class declares `raku`/`perl`, as in rakudo; the
                // pure renderer adds the parens (`object_hash_key_repr`).
                // A `Str` with a role mixed in is the string in that position
                // (`"k" but R => 1` is `:k(1)`).
                let is_name = matches!(k.view(), ValueView::Mixin(inner, _)
                    if matches!(inner.view(), ValueView::Str(name)
                        if crate::value::raku_repr::is_adverbial_pair_key(&name)));
                let k = if is_name || matches!(k.view(), ValueView::Package(_)) {
                    k
                } else {
                    self.expand_raku_leaves(&k, active, depth + 1)?
                };
                let v = self.expand_raku_leaves(&v, active, depth + 1)?;
                Value::value_pair(k, v)
            }
            ValueView::Scalar(inner) => {
                let inner = inner.clone();
                Value::scalar(self.expand_raku_leaves(&inner, active, depth + 1)?)
            }
            ValueView::ContainerRef(cell) => {
                let inner = cell.load();
                // What a `$` variable holds is an item, and a typed hash
                // shows it.
                let inner = match value.container_ref_is_itemized() && is_typed_aggregate(&inner) {
                    true if matches!(inner.view(), ValueView::Hash(_)) => {
                        inner.with_hash_itemized(true)
                    }
                    _ => inner,
                };
                self.expand_raku_leaves(&inner, active, depth + 1)?
            }
            ValueView::Seq(_) | ValueView::HyperSeq(_) | ValueView::RaceSeq(_) => {
                // A `List`-typed view of a Seq body (what `.cache` returns)
                // is a List to Raku: expand it as one so it keeps rendering
                // as `(..)` / `$(..)` rather than `(..).Seq`.
                if let Some(as_list) = Value::seq_list_view_as_list(value) {
                    return self.expand_raku_leaves(&as_list, active, depth);
                }
                let items = self.expand_list_items(value, active, depth)?;
                match value.view() {
                    ValueView::HyperSeq(_) => Value::hyper_seq(items),
                    ValueView::RaceSeq(_) => Value::race_seq(items),
                    // The `$` a scalar variable holds the Seq in is shown.
                    _ if value.is_item_seq() => Value::seq(items).item(),
                    _ => Value::seq(items),
                }
            }
            ValueView::Capture { positional, named } => {
                let (positional, named) = (positional.clone(), named.clone());
                let positional: Vec<Value> = positional
                    .iter()
                    .map(|v| self.expand_raku_leaves(v, active, depth + 1))
                    .collect::<Result<_, RuntimeError>>()?;
                let named = named
                    .into_iter()
                    .map(|(k, v)| {
                        let expanded = self.expand_raku_leaves(&v, active, depth + 1)?;
                        Ok((k, expanded))
                    })
                    .collect::<Result<_, RuntimeError>>()?;
                Value::capture(positional, named)
            }
            ValueView::Set(data, is_mut) => {
                let mut rebuilt = crate::value::SetData::clone(&data);
                rebuilt.original_keys =
                    self.expand_typed_keys(rebuilt.original_keys, active, depth)?;
                Value::set_parts(crate::gc::Gc::new(rebuilt), is_mut)
            }
            ValueView::Bag(data, is_mut) => {
                let mut rebuilt = crate::value::BagData::clone(&data);
                rebuilt.original_keys =
                    self.expand_typed_keys(rebuilt.original_keys, active, depth)?;
                Value::bag_parts(crate::gc::Gc::new(rebuilt), is_mut)
            }
            ValueView::Mix(data, is_mut) => {
                let mut rebuilt = crate::value::MixData::clone(&data);
                rebuilt.original_keys =
                    self.expand_typed_keys(rebuilt.original_keys, active, depth)?;
                Value::mix_parts(crate::gc::Gc::new(rebuilt), is_mut)
            }
            ValueView::Slip(_) => {
                let items = self.expand_list_items(value, active, depth)?;
                Value::slip_arc(std::sync::Arc::new(items))
            }
            ValueView::GenericRange {
                start,
                end,
                excl_start,
                excl_end,
            } => {
                let plain = (start.as_ref().clone(), end.as_ref().clone());
                let shown = value.range_shown_ends((start, end));
                let shown = (
                    self.expand_raku_leaves(shown.0, active, depth + 1)?,
                    self.expand_raku_leaves(shown.1, active, depth + 1)?,
                );
                if value.range_written_ends().is_some() {
                    Value::range_with_written_ends(plain, (excl_start, excl_end), shown)
                } else {
                    Value::generic_range(shown.0, shown.1, excl_start, excl_end)
                }
            }
            _ => value.clone(),
        })
    }

    fn expand_typed_keys(
        &mut self,
        original_keys: Option<ValueMap>,
        active: &mut Vec<usize>,
        depth: usize,
    ) -> Result<Option<ValueMap>, RuntimeError> {
        original_keys
            .map(|keys| {
                keys.into_iter()
                    .map(|(k, v)| {
                        let expanded = self.expand_raku_leaves(&v, active, depth + 1)?;
                        Ok((k, expanded))
                    })
                    .collect()
            })
            .transpose()
    }

    fn expand_list_items(
        &mut self,
        value: &Value,
        active: &mut Vec<usize>,
        depth: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        let items: Vec<Value> = value
            .as_list_items()
            .map(|items| items.to_vec())
            .unwrap_or_default();
        items
            .iter()
            .map(|item| self.expand_raku_leaves(item, active, depth + 1))
            .collect()
    }


    /// Dispatch `.raku` on a leaf with the reference-cycle guard. A re-entered
    /// instance (already being rendered further up this call chain) returns its
    /// backreference name (`Bug_48`) and flags the id; the frame that first
    /// entered the instance consumes the flag and wraps its rendering in
    /// Rakudo's binding form `(my \Bug_48 = Bug.new(...))`.
    ///
    /// Every recursive `.raku` path into an instance funnels through here (the
    /// nested-leaf walker and `collect_public_raku_attrs`), so a cycle is cut
    /// exactly one hop before it would re-render. The top-level render itself
    /// registers in `raku_cycle_guards.leaf` inside the native instance renderer
    /// (`methods_instance_ops`), which performs the same wrap on exit.
    pub(crate) fn dispatch_raku_leaf(&mut self, value: &Value) -> Result<Value, RuntimeError> {
        let ValueView::Instance { class_name, id, .. } = value.view() else {
            return self.call_method_with_values(value.clone(), "raku", vec![]);
        };
        // A `$` holding an Array/Hash subclass instance: the instance inside
        // enters the guard, or it would read as a cycle of its own container.
        if raku_scalar_itemized(value)
            && let Some(text) = self.raku_repr_with_dispatch(value)?
        {
            return Ok(Value::str(text));
        }
        if self.raku_cycle_guards.leaf.revisit(&id) {
            return Ok(Value::str(raku_leaf_backref_name(
                class_name.as_str(),
                id,
            )));
        }
        self.raku_cycle_guards.leaf.enter(id);
        let result = self.call_method_with_values(value.clone(), "raku", vec![]);
        let hit = self.raku_cycle_guards.leaf.leave(&id);
        let rendered = result?;
        if hit {
            return Ok(Value::str(format!(
                "(my \\{} = {})",
                raku_leaf_backref_name(class_name.as_str(), id),
                rendered.to_string_value()
            )));
        }
        Ok(rendered)
    }

    /// The `.raku`/`.perl` text of a container holding a dispatch-needing leaf,
    /// or `None` when the pure renderer already handles the value on its own.
    pub(crate) fn raku_repr_with_dispatch(&mut self, target: &Value) -> Result<Option<String>, RuntimeError> {
        if raku_scalar_itemized(target) {
            let dispatch_target = target.clone().with_instance_itemized(false);
            let rendered = self
                .dispatch_raku_leaf(&dispatch_target)?
                .to_string_value();
            // A user `method raku` is the whole answer: the `$(...)` itemization
            // marker comes from the core `.raku` seeing its container, which an
            // override that returns its own text never does.
            if let ValueView::Instance { class_name, .. } = target.view()
                && self.has_user_method(class_name.as_str(), "raku")
            {
                return Ok(Some(rendered));
            }
            // A typed container (`Array[Int].new(1, 2)`) is not itemized by
            // its `Scalar`: rakudo prints no `$(...)` around it.
            let raw = if raku_leaf_is_iterable(target) && !rendered.starts_with("Array[") {
                raku_raw_iterable(rendered)
            } else {
                raku_raw(rendered)
            };
            return Ok(Some(crate::builtins::methods_0arg::raku_repr::raku_value(
                &Value::scalar(raw),
            )));
        }
        // A typed container holding another one renders with its own type;
        // its elements go through `raku_element_repr`.
        if let Some(text) = self.typed_aggregate_raku(target)? {
            return Ok(Some(text));
        }
        if !container_needs_raku_dispatch(target) {
            return Ok(None);
        }
        let expanded = self.expand_raku_leaves(target, &mut Vec::new(), 0)?;
        Ok(Some(crate::builtins::methods_0arg::raku_repr::raku_value(
            &expanded,
        )))
    }

    /// `.raku` of the `Capture` `inner` under the roles `suffix` names; `None`
    /// for another value.
    // Cost: as `expand_raku_leaves`, plus the length of the text.
    pub(crate) fn mixed_capture_repr(
        &mut self,
        inner: &Value,
        suffix: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(inner.view(), ValueView::Capture { .. }) {
            return None;
        }
        let expanded = match self.expand_raku_leaves(inner, &mut Vec::new(), 0) {
            Ok(expanded) => expanded,
            Err(error) => return Some(Err(error)),
        };
        let ValueView::Capture { positional, named } = expanded.view() else {
            return None;
        };
        Some(Ok(Value::str(
            crate::value::raku_repr::mixed_capture_raku(suffix, positional, named),
        )))
    }

    /// Render one element for `.raku` with leaf dispatch applied (used by the
    /// typed-container `.raku` paths, which build their own outer text).
    pub(crate) fn raku_element_repr(&mut self, value: &Value) -> Result<String, RuntimeError> {
        if let Some(text) = self.typed_aggregate_raku(value)? {
            return Ok(text);
        }
        let expanded = self.expand_raku_leaves(value, &mut Vec::new(), 0)?;
        Ok(crate::builtins::methods_0arg::raku_repr::raku_value(&expanded))
    }


    /// Render one element as a positional argument of `Array[T].new(...)`: a
    /// Pair with an identifier as its key is `"a" => 1` there, as `:a(1)`
    /// would be a named argument.
    // Cost: as `raku_element_repr`.
    pub(crate) fn raku_argument_repr(&mut self, value: &Value) -> Result<String, RuntimeError> {
        let item = value.deref_container();
        let named = match item.view() {
            ValueView::Pair(key, inner) => Some((key.to_string(), inner.clone())),
            ValueView::ValuePair(key, inner) => match key.view() {
                ValueView::Str(key) => Some((key.to_string(), inner.clone())),
                _ => None,
            },
            _ => None,
        };
        if let Some((key, inner)) = named
            && crate::value::raku_repr::is_adverbial_pair_key(&key)
        {
            let key = crate::builtins::methods_0arg::raku_repr::raku_value(&Value::str(key));
            return Ok(format!("{key} => {}", self.raku_element_repr(&inner)?));
        }
        self.raku_element_repr(value)
    }

    /// The `.raku` of a typed `Array`/`Hash` ([`is_typed_aggregate`]), or
    /// `None` for any other value.
    // Cost: as `Interpreter::typed_container_raku`.
    fn typed_aggregate_raku(&mut self, value: &Value) -> Result<Option<String>, RuntimeError> {
        if !is_typed_aggregate(value) {
            return Ok(None);
        }
        let text = self.typed_container_raku(value).transpose()?;
        Ok(text.map(|text| text.to_string_value()))
    }
}

/// The Rakudo-style backreference name for a cyclic instance:
/// `Bug_48` (class display name + instance id; Rakudo uses the `.WHERE`
/// address as the suffix, mutsu the stable instance id).
pub(crate) fn raku_leaf_backref_name(class_name: &str, id: u64) -> String {
    format!("{}_{}", crate::value::user_facing_type_name(class_name), id)
}

/// A typed hash, shaped array or Array/Hash subclass element of a real array (or its element `Scalar`),
/// de-itemized: an array element renders without a hash's `$`, as
/// `raku_value_as_element` renders an untyped one. Any other item as is.
// Cost: O(1).
fn typed_hash_as_element(item: &Value) -> Value {
    let inner = match item.view() {
        ValueView::Scalar(inner) => inner.clone(),
        // The element's own container, once something refers to it.
        ValueView::ContainerRef(_) => {
            let held = item.deref_container();
            if matches!(held.view(), ValueView::Hash(_)) && is_typed_aggregate(&held) {
                return held.with_hash_itemized(false);
            }
            item.clone()
        }
        _ => item.clone(),
    };
    if matches!(inner.view(), ValueView::Hash(_))
        && is_typed_aggregate(&inner)
        && inner.hash_is_itemized()
    {
        return inner.with_hash_itemized(false);
    }
    if raku_scalar_itemized(&inner) {
        return inner.with_instance_itemized(false);
    }
    if let ValueView::Array(data, kind @ crate::value::ArrayKind::ItemShaped) = inner.view() {
        return Value::array_with_kind(data.clone(), kind.decontainerize());
    }
    item.clone()
}
