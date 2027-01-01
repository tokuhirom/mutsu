//! A collection's `.gist` (`Array`/`List`, `Seq`, `Slip`, `Hash`/`Map`, `Pair`): the one
//! renderer the `gist` rows of `method_table::collections::render` and the
//! `dispatch_core_repr` cascade share (ADR-11276, the rendering names).

use crate::runtime;
use crate::value::gist::pair_key_gist;
use crate::value::{RuntimeError, Value, ValueView};

use super::raku_repr::promise_raku_repr;
use super::{gist_array_wrap, range_gist_string};

/// Rakudo caps an aggregate's `.gist` at the first 100 elements, then appends
/// ` ...`, so a huge array/list does not flood terminal output.
const GIST_ELEM_CAP: usize = 100;

/// Leaf-value gist for a list/array element: a WhateverCode (`*+1`) gists as
/// `WhateverCode.new`; everything else uses its string value.
fn leaf_gist(v: &Value) -> String {
    if let ValueView::Uni(u) = v.view() {
        // A Uni / normalization form gists as e.g. NFKC:0x<0066 0066>.
        let cps: Vec<String> = u
            .codepoints()
            .into_iter()
            .map(|c| format!("{c:04x}"))
            .collect();
        let form = if u.form.is_empty() { "Uni" } else { &*u.form };
        return format!("{}:0x<{}>", form, cps.join(" "));
    }
    if let ValueView::Sub(data) = v.view()
        && let Some(text) = data.whatever_code_repr()
    {
        return text;
    }
    if let ValueView::Promise(p) = v.view() {
        // Promise has no custom gist; its element gist is the `.raku` form.
        return promise_raku_repr(&p.status());
    }
    if let ValueView::Channel(_) = v.view() {
        return "Channel.new".to_string();
    }
    if let ValueView::Version { .. } = v.view() {
        // A Version element keeps its `v` prefix (`[v1.2.3]`), which its
        // bare string value drops.
        return format!("v{}", v.to_string_value());
    }
    if let ValueView::Capture { positional, named } = v.view() {
        // A Capture element keeps its call shape; its bare string value is
        // the joined `.Str` form.
        return crate::value::capture_text::capture_gist(positional, named);
    }
    v.to_string_value()
}

/// How a collection's `.gist` must be rendered, decided by one walk of it.
enum GistRoute {
    /// The pure per-type renderers below can do it.
    Native,
    /// Some element may carry a user-defined `method gist` (an instance, custom
    /// type, or type object), which the pure path here cannot dispatch — it
    /// would render the default form. Defer to the runtime slow path. (Mixin is
    /// excluded: a Mixin wrapping a List/Array renders via its inner value, so
    /// the pure path is correct and dispatching `.gist` would add a spurious
    /// paren.)
    Dispatch,
    /// The receiver reaches itself. The per-type renderers below are plain
    /// recursions with no cycle handling, so they would run until the process
    /// aborted on a stack overflow; `gist_value` is the one gist renderer that
    /// carries the cycle rule (Rakudo's `(\Array_… = …)` back-reference).
    ///
    /// TODO: an element with a user-defined `method gist` inside a *cyclic*
    /// structure renders with its default gist, because `gist_value` is pure and
    /// cannot dispatch. Fixing that needs the interpreter-side walk to carry the
    /// same visited-set discipline; a crash-free default gist is the better
    /// trade until then.
    Cyclic,
}

/// Decide a collection's gist route in a single walk.
///
/// Both questions are answered together on purpose: `.gist` renders at most
/// `GIST_ELEM_CAP` elements of each list, and the probe stops at the same cap,
/// so it never costs more than the rendering it guards. Adding a
/// second, separate cycle pass would have made every `say @big-array` walk it
/// twice.
///
/// A cycle needs an *ancestor* to repeat, not merely a container to be seen
/// twice — Rakudo renders a shared-but-not-nested container in full at each
/// occurrence — so `active` is the ancestor chain while `done` memoizes subtrees
/// already walked, which keeps a diamond-shaped graph from being re-walked once
/// per path. The depth cap is the backstop for a pathologically deep acyclic
/// structure.
/// Cost: O(t), t = nodes reachable through at most the first `GIST_ELEM_CAP`
/// elements of each list level (the rendered head; a hash level is walked whole).
fn gist_route(v: &Value) -> GistRoute {
    use crate::runtime::utils::GIST_ELEM_CAP;
    /// A `:=`-bound element holds a `ContainerRef` cell, and a cycle can close
    /// through one (`my @e; @e.push(@e)` stores a cell whose contents reach the
    /// array again), so cells are cycle participants with an identity of their
    /// own — not merely something to look through.
    fn container_id(v: &Value) -> Option<usize> {
        match v.view() {
            ValueView::Array(data, _) => Some(crate::gc::Gc::as_ptr(&data) as usize),
            ValueView::Hash(data) => Some(crate::gc::Gc::as_ptr(&data) as usize),
            ValueView::ContainerRef(cell) => Some(crate::gc::Gc::as_ptr(&cell) as usize),
            _ => None,
        }
    }
    /// `None` = nothing found under `v`; `Some(route)` stops the walk. A
    /// `Dispatch` answer may hide a cycle deeper in, but the runtime path it
    /// routes to re-checks for one, so both orders end in the same renderer.
    fn walk(
        v: &Value,
        active: &mut Vec<usize>,
        done: &mut std::collections::HashSet<usize>,
        depth: usize,
    ) -> Option<GistRoute> {
        const MAX_DEPTH: usize = 256;
        if depth > MAX_DEPTH {
            return None;
        }
        if matches!(
            v.view(),
            ValueView::Instance { .. }
                | ValueView::CustomType(..)
                | ValueView::CustomTypeInstance(_)
                | ValueView::Package(..)
                // A role mixed into an element may carry its own `gist`/`Str`
                // (`[5 but R]`), which only method dispatch reaches.
                | ValueView::Mixin(..)
                // A `Code` element renders through the Sub method handler
                // (`&name`, `-> $a  #`(Block|N)`), which this pure walk lacks.
                | ValueView::Sub(..)
                | ValueView::WeakSub(..)
                | ValueView::Routine { .. }
        ) || crate::runtime::Interpreter::quanthash_needs_element_dispatch(v)
        {
            return Some(GistRoute::Dispatch);
        }
        let id = container_id(v);
        if let Some(id) = id {
            if active.contains(&id) {
                return Some(GistRoute::Cyclic);
            }
            if done.contains(&id) {
                return None;
            }
            active.push(id);
        }
        let mut found = None;
        {
            let mut visit = |e: &Value| {
                if found.is_none() {
                    found = walk(e, active, done, depth + 1);
                }
            };
            match v.view() {
                // A list renders only its first `GIST_ELEM_CAP` elements, so
                // nothing past them can need dispatch or loop back.
                ValueView::Array(items, _) => items.iter().take(GIST_ELEM_CAP).for_each(&mut visit),
                ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
                    items.iter().take(GIST_ELEM_CAP).for_each(&mut visit)
                }
                ValueView::Slip(items) => items.iter().take(GIST_ELEM_CAP).for_each(&mut visit),
                ValueView::Junction { values, .. } => values.iter().for_each(&mut visit),
                ValueView::Hash(map) => map.values().for_each(&mut visit),
                // A capture shows the `.raku` of what it holds.
                ValueView::Capture { .. } if crate::runtime::container_needs_raku_dispatch(v) => {
                    found = Some(GistRoute::Dispatch);
                }
                ValueView::Pair(_, val) => visit(val),
                ValueView::ValuePair(k, val) => {
                    visit(k);
                    visit(val);
                }
                // A Range renders its endpoints' gist, and an object endpoint
                // (`0..^$real-object`) needs dispatch for it.
                ValueView::GenericRange { start, end, .. } => {
                    let (start, end) = v.range_shown_ends((start, end));
                    visit(start);
                    visit(end);
                }
                // Clone the cell's contents out and drop the guard before
                // descending: the renderers below hold this very lock across
                // their recursion, so a cell reached twice would deadlock rather
                // than recurse (which is exactly the shape this probe exists to
                // divert).
                ValueView::ContainerRef(cell) => {
                    let inner = cell.load();
                    visit(&inner);
                }
                ValueView::Scalar(inner) => visit(inner),
                // A finite lazy list (`$supply.list`) shows what was pulled.
                ValueView::LazyList(list) => list
                    .pulled_for_gist(GIST_ELEM_CAP)
                    .iter()
                    .flatten()
                    .for_each(&mut visit),
                _ => {}
            }
        }
        if let Some(id) = id {
            active.pop();
            if found.is_none() {
                done.insert(id);
            }
        }
        found
    }
    walk(v, &mut Vec::new(), &mut std::collections::HashSet::new(), 0).unwrap_or(GistRoute::Native)
}

/// One element's gist inside a list, `Seq` or `Slip`.
// Cost: O(d), d = rendered size of the element.
fn gist_item(v: &Value) -> String {
    let mut out = String::new();
    gist_item_into(v, &mut out);
    out
}

/// Append one element's gist to `out`. A nested list renders its elements
/// into the same buffer, so a structure nested d levels deep copies O(d)
/// bytes, not O(d^2) (#12714).
// Cost: O(d), d = rendered size of the element.
fn gist_item_into(v: &Value, out: &mut String) {
    // An `IterationBuffer` (a storage view, ADR-12700) gists as its `.raku`.
    if v.is_iteration_buffer_view() {
        out.push_str(&crate::value::raku_repr::raku_value(v));
        return;
    }
    if let Some(rendered) = crate::value::render_guard::render_on_fresh_segment(|| gist_item(v)) {
        out.push_str(&rendered);
        return;
    }
    match v.view() {
        // Clone the contents out and drop the guard before
        // recursing: a cycle can close through a cell
        // (`my @e; @e.push(@e)`), and holding the lock across
        // the recursion deadlocks instead of recursing.
        ValueView::ContainerRef(cell) => gist_item_into(&cell.load(), out),
        ValueView::HashEntryRef { .. } => gist_item_into(&v.hash_entry_read(), out),
        // `$(...)` itemized element: `.gist` drops the itemization
        // sigil, so it gists like its inner value.
        ValueView::Scalar(inner) => gist_item_into(inner, out),
        ValueView::Array(inner, kind)
            if kind != crate::value::ArrayKind::Lazy || inner.lazy_tail_done() =>
        {
            let (open, close) = super::gist_array_brackets(kind);
            gist_items_into(inner.iter(), open, close, gist_item_into, out);
        }
        // An unread `Seq` over a lazy iterator is not pulled to be shown.
        ValueView::Seq(body) if body.gists_as_lazy_placeholder() => {
            out.push_str(&crate::value::lazy_list_placeholder("gist", false))
        }
        ValueView::Seq(inner) | ValueView::HyperSeq(inner) | ValueView::RaceSeq(inner) => {
            gist_items_into(inner.iter(), "(", ")", gist_item_into, out)
        }
        ValueView::Slip(inner) => gist_items_into(inner.iter(), "(", ")", gist_item_into, out),
        _ => out.push_str(&gist_item_node(v)),
    }
}

/// `open`, each item rendered by `render` and separated by a space, `close`.
/// `...` stands for the items past the first `GIST_ELEM_CAP`.
// Cost: O(t), t = rendered size of the shown items.
fn gist_items_into<'a>(
    items: impl Iterator<Item = &'a Value>,
    open: &str,
    close: &str,
    render: fn(&Value, &mut String),
    out: &mut String,
) {
    out.push_str(open);
    for (i, item) in items.enumerate() {
        if i > 0 {
            out.push(' ');
        }
        if i == GIST_ELEM_CAP {
            out.push_str("...");
            break;
        }
        render(item, out);
    }
    out.push_str(close);
}

/// The gist of one element that is not a list or a container.
// Cost: O(d), d = rendered size of the element.
fn gist_item_node(v: &Value) -> String {
    if v.is_iteration_buffer_view() {
        return crate::value::raku_repr::raku_value(v);
    }
    match v.view() {
        ValueView::Nil => "Nil".to_string(),
        ValueView::Array(d, crate::value::ArrayKind::Lazy) if !d.lazy_tail_done() => {
            "[...]".to_string()
        }
        ValueView::LazyList(ll) if ll.is_genuinely_lazy() => {
            crate::value::lazy_list_placeholder("gist", false)
        }
        // A pulled finite lazy list (a `gather` element) is a Seq:
        // the shared gist renders it parenthesised.
        ValueView::LazyList(_) => crate::value::gist::gist_value(v),
        // Lists, containers and itemized values render in `gist_item_into`.
        ValueView::Array(..)
        | ValueView::Seq(_)
        | ValueView::HyperSeq(_)
        | ValueView::RaceSeq(_)
        | ValueView::Slip(_)
        | ValueView::ContainerRef(_)
        | ValueView::Scalar(_) => gist_item(v),
        ValueView::Hash(map) => {
            let mut sorted_keys: Vec<&String> = map.keys().collect();
            sorted_keys.sort();
            let parts: Vec<String> = sorted_keys
                .iter()
                .map(|k| {
                    // An object hash stores `.WHICH` string keys;
                    // show the original key (`True`, not `Bool|1`).
                    let key_disp = if map.has_typed_keys() {
                        pair_key_gist(&map.typed_key(k), gist_item)
                    } else {
                        (*k).clone()
                    };
                    format!("{} => {}", key_disp, gist_item(&map[*k]))
                })
                .collect();
            // A nested immutable Map gists as `Map.new((...))`, not `{...}`.
            if map.declared_type.as_deref() == Some("Map") {
                format!("Map.new(({}))", parts.join(", "))
            } else {
                format!("{{{}}}", parts.join(", "))
            }
        }
        ValueView::Pair(k, v) => format!("{} => {}", k, gist_item(v)),
        ValueView::ValuePair(k, v) => {
            let key = pair_key_gist(k, gist_item);
            format!("{} => {}", key, gist_item(v))
        }
        ValueView::Junction { kind, values } => {
            let kind_str = match kind {
                crate::value::JunctionKind::Any => "any",
                crate::value::JunctionKind::All => "all",
                crate::value::JunctionKind::One => "one",
                crate::value::JunctionKind::None => "none",
            };
            let elems = values.iter().map(gist_item).collect::<Vec<_>>().join(", ");
            format!("{}({})", kind_str, elems)
        }
        // A Match nested in a list/seq gist renders as its full
        // `Match.gist` (corner-quoted text + sub-captures), not the
        // bare matched string.
        ValueView::Instance { .. } if v.is_match_instance() => {
            crate::runtime::utils::match_gist(v, 0)
        }
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
            // A Set/Bag/Mix nested in a list/array gist keeps its
            // type-name wrapper (`Set(a b c)`), like the say/gist
            // fast path, rather than its bare-element `.Str` form.
            crate::runtime::utils::setbagmix_gist(v).unwrap_or_else(|| v.to_string_value())
        }
        _ if v.is_range() => range_gist_string(v),
        _ => leaf_gist(v),
    }
}

// A real array's (`@`-sigiled) elements are Scalar containers, so a
// cell can never hold Nil: assigning Nil reverts it to the element
// type default (`Any` for untyped), and a shaped array fills unused
// cells the same way. Gist such a cell as the type object `(Any)`.
// Lists/Seqs keep a genuine Nil, so this only applies to real arrays.
fn gist_real_array_item(v: &Value) -> String {
    let mut out = String::new();
    gist_real_array_item_into(v, &mut out);
    out
}

/// [`gist_real_array_item`], appended to `out`.
// Cost: O(d), d = rendered size of the element.
fn gist_real_array_item_into(v: &Value, out: &mut String) {
    // An `IterationBuffer` (a storage view, ADR-12700) gists as its `.raku`.
    if v.is_iteration_buffer_view() {
        out.push_str(&crate::value::raku_repr::raku_value(v));
        return;
    }
    if let Some(rendered) =
        crate::value::render_guard::render_on_fresh_segment(|| gist_real_array_item(v))
    {
        out.push_str(&rendered);
        return;
    }
    match v.view() {
        ValueView::Nil => out.push_str("(Any)"),
        ValueView::Array(inner, kind)
            if kind.is_real_array() && (!kind.is_lazy() || inner.lazy_tail_done()) =>
        {
            let (open, close) = super::gist_array_brackets(kind);
            gist_items_into(inner.iter(), open, close, gist_real_array_item_into, out);
        }
        _ => gist_item_into(v, out),
    }
}

/// The gist of a collection, or `None` for a receiver that is not one.
///
/// `Some(None)` sends the call to the interpreter (an element may carry a user
/// `gist`); `Some(Some(r))` is the answer.
// Cost: O(min(e, 100) * d), e = elements, d = rendered size of each shown element
// ; the `gist_route` probe adds O(t) for the
// whole structure, t = nodes it reaches.
pub(crate) fn collection_gist(target: &Value) -> Option<Option<Result<Value, RuntimeError>>> {
    if !matches!(
        target.view(),
        ValueView::Array(..)
            | ValueView::Seq(..)
            | ValueView::HyperSeq(..)
            | ValueView::RaceSeq(..)
            | ValueView::Slip(..)
            | ValueView::Hash(..)
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
    ) {
        return None;
    }
    // An element that is a zero-denominator Rational dies when the collection
    // gists it, as `(1/0).gist` does (GH #9608).
    if let Some(err) = runtime::utils::zero_denominator_rational_error(target) {
        return Some(Some(Err(err)));
    }
    // Route the gist: to the runtime slow path when an element may have a custom
    // `method gist` (so per-element gist dispatch is honored), or to `gist_value`
    // when the receiver is circular.
    match gist_route(target) {
        GistRoute::Dispatch => return Some(None),
        GistRoute::Cyclic => {
            return Some(Some(Ok(Value::str(runtime::utils::gist_value(target)))));
        }
        GistRoute::Native => {}
    }
    Some(Some(Ok(match target.view() {
        // A lazy (infinite-backed) array renders a bounded placeholder rather
        // than materializing its (possibly capped 100k) backing, matching
        // Rakudo's `[...]`.
        ValueView::Array(d, crate::value::ArrayKind::Lazy) if !d.lazy_tail_done() => {
            Value::str_from("[...]")
        }
        ValueView::Array(items, kind) => {
            let elem_render: fn(&Value) -> String = if kind.is_real_array() {
                gist_real_array_item
            } else {
                gist_item
            };
            // A hole gists as the container's `is default(...)` value, not the
            // `Any` marker the slot holds (`ArrayData::items_with_default`).
            let items = items.items_with_default(kind);
            // Only an actual multidimensional shape has rows. A 1-D shaped
            // array may hold an Array as one of its leaf values.
            if kind.is_shaped() && runtime::utils::shaped_array_has_rows(target) {
                let rows: Vec<String> = items.iter().map(elem_render).collect();
                return Some(Some(Ok(Value::str(format!("[{}]", rows.join("\n "))))));
            }
            Value::str(gist_array_wrap(&capped_join(&items, elem_render), kind))
        }
        // A lazy, not-yet-pulled iterator Seq (`Seq.new($lazy-iterator)`,
        // `Seq.from-loop`) gists as Rakudo's placeholder without being pulled.
        ValueView::Seq(body) if body.gists_as_lazy_placeholder() => {
            Value::str(crate::value::lazy_list_placeholder("gist", false))
        }
        ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
            Value::str(format!("({})", capped_join(&items, gist_item)))
        }
        // A lazy-tail Slip (`(1..*).Slip`, #13117) is a lazy list: `(...)`.
        ValueView::Slip(_) if crate::builtins::lazy_slip::has_lazy_tail(target) => {
            Value::str(crate::value::lazy_list_placeholder("gist", false))
        }
        ValueView::Slip(items) => Value::str(format!("({})", capped_join(&items, gist_item))),
        ValueView::Pair(k, v) => Value::str(format!("{} => {}", k, runtime::gist_value(v))),
        // A Pair-valued key is parenthesized so the outer arrow is unambiguous
        // (`(red => 2) => apples`), matching raku's gist and the `gist_value`
        // fast path.
        ValueView::ValuePair(k, v) => {
            let key_gist = pair_key_gist(k, runtime::gist_value);
            Value::str(format!("{} => {}", key_gist, runtime::gist_value(v)))
        }
        // An immutable `Map` gists as `Map.new((...))`, its first 100 sorted
        // pairs and then `...` (a `Hash` renders in full).
        ValueView::Hash(map) if map.declared_type.as_deref() == Some("Map") => {
            let mut sorted_keys: Vec<&String> = map.keys().collect();
            sorted_keys.sort();
            let mut parts: Vec<String> = sorted_keys
                .iter()
                .take(GIST_ELEM_CAP)
                .map(|k| {
                    let key_disp = pair_key_gist(&map.typed_key(k), runtime::gist_value);
                    format!("{} => {}", key_disp, runtime::gist_value(&map[*k]))
                })
                .collect();
            if sorted_keys.len() > GIST_ELEM_CAP {
                parts.push("...".to_string());
            }
            Value::str(format!("Map.new(({}))", parts.join(", ")))
        }
        ValueView::Hash(map) => {
            let mut sorted_keys: Vec<&String> = map.keys().collect();
            sorted_keys.sort();
            let parts: Vec<String> = sorted_keys
                .iter()
                .map(|k| {
                    // Object hashes store `.WHICH` string keys; show the original
                    // typed key (e.g. `a`, not `Str|a`).
                    let key_disp = pair_key_gist(&map.typed_key(k), runtime::gist_value);
                    format!("{} => {}", key_disp, runtime::gist_value(&map[*k]))
                })
                .collect();
            Value::str(format!("{{{}}}", parts.join(", ")))
        }
        _ => unreachable!("checked above"),
    })))
}

/// The first `GIST_ELEM_CAP` elements joined by a space, then ` ...` when there
/// are more (Rakudo caps aggregate gists so a huge array does not flood output).
// Cost: O(min(n, 100) * d), n = elements, d = rendered size of each shown one.
fn capped_join(items: &[Value], render: fn(&Value) -> String) -> String {
    if items.len() > GIST_ELEM_CAP {
        let mut s = items[..GIST_ELEM_CAP]
            .iter()
            .map(render)
            .collect::<Vec<_>>()
            .join(" ");
        s.push_str(" ...");
        s
    } else {
        items.iter().map(render).collect::<Vec<_>>().join(" ")
    }
}
