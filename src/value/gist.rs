use crate::value::AttrMap;
use crate::value::{Value, ValueMap, ValueView};
use num_bigint::BigInt;

/// Depth cap for the dispatch probes. Cycles are caught by container
/// identity (below); this only keeps a pathologically deep structure from
/// blowing the stack.
const GIST_PROBE_MAX_DEPTH: usize = 256;

/// Container identity, for the visited set. Only the `Gc`-backed containers can
/// participate in a cycle, so the others have no identity to track. A `:=`-bound
/// element holds a `ContainerRef` cell and a cycle can close through one
/// (`my @e; @e.push(@e)`), so cells count too.
fn container_id(value: &Value) -> Option<usize> {
    match value.view() {
        ValueView::Array(data, _) => Some(crate::gc::Gc::as_ptr(&data) as usize),
        ValueView::Hash(data) => Some(crate::gc::Gc::as_ptr(&data) as usize),
        ValueView::ContainerRef(cell) => Some(crate::gc::Gc::as_ptr(&cell) as usize),
        _ => None,
    }
}

/// Whether stringifying `value` with `.Str` needs the interpreter: it is, or
/// (through nested lists and hashes, at any position) contains, an instance or
/// mixin whose `.Str` may be user-defined, or a `.map`/`.grep`/`gather` Seq
/// that has not run yet (its body is an empty seed until the VM runs its
/// callback, so the pure renderer would print it as nothing). It walks every
/// element, because `.Str`/`.join` render all of them. Cycle-guarded.
// Cost: O(t), t = nodes reachable from `value`.
pub(crate) fn str_needs_dispatch(value: &Value) -> bool {
    fn walk(v: &Value, seen: &mut std::collections::HashSet<usize>, depth: usize) -> bool {
        if depth > GIST_PROBE_MAX_DEPTH {
            return false;
        }
        let inner = v.deref_container();
        let v = inner.descalarize();
        if let ValueView::Instance { class_name, .. } = v.view() {
            // A plain `ObjAt` / `ValueObjAt` (a `.WHICH` result) stringifies
            // to its identity text; no user method can change that (a subclass
            // or a role mixin has another class name).
            return !crate::sym_in!(class_name, "ObjAt" | "ValueObjAt");
        }
        if matches!(v.view(), ValueView::Mixin(..)) {
            return true;
        }
        if v.is_seq_value()
            && matches!(v.view(), ValueView::Seq(body)
                if body.is_map_grep_source() || body.is_gather_source())
        {
            return true;
        }
        if let Some(id) = container_id(v)
            && !seen.insert(id)
        {
            return false;
        }
        if let Some(items) = v.as_list_items() {
            return items.iter().any(|x| walk(x, seen, depth + 1));
        }
        match v.view() {
            ValueView::Hash(map) => map.values().any(|x| walk(x, seen, depth + 1)),
            _ => false,
        }
    }
    walk(value, &mut std::collections::HashSet::new(), 0)
}

/// Whether `value` reaches itself — some `Gc`-backed container is its own
/// ancestor, as in `my @c; @c = 42, @c`.
///
/// The interpreter-side gist walk (`gist_item` in
/// `runtime::methods_call_dispatch`) is a plain recursion with no cycle handling
/// of its own, so it hands a cyclic receiver to [`gist_value`] — the one gist
/// renderer that carries the cycle rule (Rakudo's `(\Array_… = …)`
/// back-reference). Keeping that rule in one renderer is why this is a handoff
/// rather than another copy of the visited-set walk. (The builtins-side fast
/// path asks the same question, but folds it into the dispatch probe it already
/// runs — `GistRoute` in `builtins::methods_0arg::dispatch_core_repr` — so a
/// large receiver is not walked twice.)
///
/// A plain DAG is *not* a cycle: Rakudo renders a shared-but-not-nested
/// container in full at each occurrence, so the probe tracks the *ancestor*
/// chain. `done` memoizes subtrees already proven acyclic, which keeps a
/// diamond-shaped graph from being re-walked once per path.
pub(crate) fn contains_cycle(value: &Value) -> bool {
    fn walk(
        v: &Value,
        active: &mut Vec<usize>,
        done: &mut std::collections::HashSet<usize>,
        depth: usize,
    ) -> bool {
        if depth > GIST_PROBE_MAX_DEPTH {
            return false;
        }
        let id = container_id(v);
        if let Some(id) = id {
            if active.contains(&id) {
                return true;
            }
            if done.contains(&id) {
                return false;
            }
            active.push(id);
        }
        let children: Vec<Value> = match v.view() {
            ValueView::Hash(map) => map.values().cloned().collect(),
            ValueView::Pair(_, val) => vec![val.clone()],
            ValueView::ValuePair(k, val) => vec![k.clone(), val.clone()],
            ValueView::Scalar(inner) => vec![inner.clone()],
            ValueView::ContainerRef(cell) => vec![cell.load()],
            // Only the rendered head of a list can loop back into the render.
            _ => match v.as_list_items() {
                Some(items) => items.iter().take(GIST_ELEM_CAP).cloned().collect(),
                None => Vec::new(),
            },
        };
        let found = children.iter().any(|c| walk(c, active, done, depth + 1));
        if let Some(id) = id {
            active.pop();
            if !found {
                done.insert(id);
            }
        }
        found
    }
    walk(
        value,
        &mut Vec::new(),
        &mut std::collections::HashSet::new(),
        0,
    )
}

/// Render the `.gist` form of a Set/Bag/Mix (and their mutable `*Hash`
/// variants): `Set(a b c)`, `Bag(a b(2))`, `Mix(a(1.5) b)`. Keys are sorted
/// for deterministic output. Returns `None` for any other value. Shared by
/// `gist_value` (the fast say/gist path) and the `.gist` method dispatch so
/// both render identically.
pub(crate) fn setbagmix_gist(value: &Value) -> Option<String> {
    setbagmix_gist_named(value, None)
}

/// [`setbagmix_gist`] with the type-name wrapper supplied by the caller, for a
/// `but`-mixed quanthash: the role belongs in the name (`Set+{R}(a)`), and only
/// the caller holding the `Mixin` value knows it.
pub(crate) fn setbagmix_gist_named(value: &Value, type_override: Option<&str>) -> Option<String> {
    match value.view() {
        ValueView::Set(s, mutable) => {
            let type_name = type_override.unwrap_or(if mutable { "SetHash" } else { "Set" });
            let ptr = crate::gc::Gc::as_ptr(&s) as usize;
            let inner = crate::value::with_quanthash_render_guard(ptr, || {
                let mut keys: Vec<&String> = s.iter().collect();
                keys.sort();
                // Render each element via its original type's gist (so a Pair element
                // is `a => 1`, not the internal `a\t1` string key); a plain Str/Int
                // element gists bare, identical to the raw key.
                keys.iter()
                    .map(|k| gist_value(&s.typed_key(k)))
                    .collect::<Vec<_>>()
                    .join(" ")
            })
            .unwrap_or_else(|| "...".to_string());
            Some(format!("{}({})", type_name, inner))
        }
        ValueView::Bag(b, mutable) => {
            let type_name = type_override.unwrap_or(if mutable { "BagHash" } else { "Bag" });
            let ptr = crate::gc::Gc::as_ptr(&b) as usize;
            let inner = crate::value::with_quanthash_render_guard(ptr, || {
                let mut keys: Vec<(&String, &BigInt)> = b.iter().collect();
                keys.sort_by_key(|(k, _)| (*k).clone());
                keys.iter()
                    .map(|(k, v)| {
                        let key = gist_value(&b.typed_key(k));
                        if **v == BigInt::from(1) {
                            key
                        } else {
                            format!("{}({})", key, v)
                        }
                    })
                    .collect::<Vec<_>>()
                    .join(" ")
            })
            .unwrap_or_else(|| "...".to_string());
            Some(format!("{}({})", type_name, inner))
        }
        ValueView::Mix(m, mutable) => {
            let type_name = type_override.unwrap_or(if mutable { "MixHash" } else { "Mix" });
            let ptr = crate::gc::Gc::as_ptr(&m) as usize;
            let inner = crate::value::with_quanthash_render_guard(ptr, || {
                let mut keys: Vec<(&String, &crate::value::MixWeight)> = m.iter().collect();
                keys.sort_by_key(|(k, _)| (*k).clone());
                keys.iter()
                    .map(|(k, v)| {
                        let key = gist_value(&m.typed_key(k));
                        match crate::value::mix_weight_render((**v).clone()) {
                            Some(w) => format!("{}({})", key, w),
                            None => key,
                        }
                    })
                    .collect::<Vec<_>>()
                    .join(" ")
            })
            .unwrap_or_else(|| "...".to_string());
            Some(format!("{}({})", type_name, inner))
        }
        _ => None,
    }
}

/// Rakudo caps an aggregate's gist at its first 100 elements, then appends
/// ` ...` (`List.gist` stops the element walk at 101), so `say @a` on a huge
/// array prints the same head `@a.gist` does, nested aggregates included.
pub(crate) const GIST_ELEM_CAP: usize = 100;

/// `v` cut down to what its gist renders, for a caller that walks the value
/// before rendering it (`say`/`note` FETCH its Proxies and check it for a
/// zero-denominator Rational or an unhandled Failure first): an Array/List or
/// a reified Seq longer than [`GIST_ELEM_CAP`] + 1 keeps only that head -- the
/// extra element is what makes the renderer emit the trailing ` ...` -- with
/// its container metadata (element type, default, holes). Anything else, and
/// an array whose rendered head loops back into itself (the cycle rendering
/// names the node by identity, which a copy would not share), is returned
/// unchanged. Elements past the head are never rendered, so Rakudo never
/// FETCHes or checks them either.
// Cost: O(k), k = the rendered head (at most GIST_ELEM_CAP + 1 elements per
// list level, walked once for the cycle probe).
pub(crate) fn gist_head(v: &Value) -> Value {
    const KEEP: usize = GIST_ELEM_CAP + 1;
    // The length test and the copy of the head read one node that another
    // thread may be shrinking in place (`shift`, `splice`): hold its stripe
    // across both, or the slice start can pass the new end (ADR-0068, #13632).
    let _guard = crate::value::container_lock::ContainerStructGuard::acquire_for(None, v);
    match v.view() {
        ValueView::Array(data, kind)
            if data.len() > KEEP
                && kind != crate::value::ArrayKind::Shaped
                && !kind.is_lazy()
                && !contains_cycle(v) =>
        {
            let mut head = crate::value::ArrayData::new(data.as_slice()[..KEEP].to_vec());
            head.value_type = data.value_type.clone();
            head.key_type = data.key_type.clone();
            head.declared_type = data.declared_type.clone();
            head.default = data.default.clone();
            head.initialized = data
                .initialized
                .as_ref()
                .map(|set| (0..KEEP).filter(|i| set.contains(i)).collect());
            head.descriptor_name = data.descriptor_name.clone();
            head.nqp_elem = data.nqp_elem;
            Value::array_with_kind(crate::gc::Gc::new(head), kind)
        }
        ValueView::Seq(items)
            if items.len() > KEEP && !items.is_lazy() && !items.has_element_containers() =>
        {
            Value::seq(items[..KEEP].to_vec())
        }
        _ => v.clone(),
    }
}

thread_local! {
    static SEEN_PTRS: std::cell::RefCell<crate::value::ancestor_stack::AncestorStack<bool>> = std::cell::RefCell::new(crate::value::ancestor_stack::AncestorStack::new());
}
/// Mark `ptr` as being rendered. Returns true when `ptr` is already an
/// ancestor — a cycle — flagging that ancestor so its exit emits the
/// binding preamble.
fn check_and_push(
    ptrs: &std::cell::RefCell<crate::value::ancestor_stack::AncestorStack<bool>>,
    ptr: usize,
) -> bool {
    let mut s = ptrs.borrow_mut();
    if let Some(looped_back_to) = s.get_mut(ptr) {
        *looped_back_to = true;
        return true; // cycle detected
    }
    s.push(ptr, false);
    false
}
/// Pop `ptr`, reporting whether the walk under it looped back to it.
fn pop_ptr(
    ptrs: &std::cell::RefCell<crate::value::ancestor_stack::AncestorStack<bool>>,
    ptr: usize,
) -> bool {
    ptrs.borrow_mut().pop(ptr).unwrap_or(false)
}
/// `(\Array_140… = [42 Array_140…])` — the binding preamble Rakudo emits on
/// the node a cycle loops back to.
fn cycle_binding(name: &str, ptr: usize, rendered: &str) -> String {
    format!("(\\{}_{} = {})", name, ptr, rendered)
}
/// Append the gist of the non-lazy Array or List `value` (whose node is
/// `items`) to `out`: its elements go into the same buffer, and a cycle that
/// loops back to it is named by a `(\\Name = ...)` preamble inserted in
/// front of what it rendered.
// Cost: O(t), t = rendered size of at most the first 100 elements (the gist
// head, as in Rakudo), plus O(t) once for the preamble of a node a cycle
// loops back to.
fn gist_array_into(
    value: &Value,
    items: &crate::value::ArrayData,
    kind: crate::value::ArrayKind,
    out: &mut String,
) {
    let ptr = items as *const crate::value::ArrayData as usize;
    // The `$id` Rakudo's `gistseen` names the node with is its type.
    let cycle_name = match kind {
        crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList => "List",
        _ => "Array",
    };
    if SEEN_PTRS.with(|seen| check_and_push(seen, ptr)) {
        out.push_str(&format!("{}_{}", cycle_name, ptr));
        return;
    }
    // A real array's (`@`-sigiled) elements are Scalar containers, so a cell
    // never holds `Nil` (ADR-0049 decays a stored `Nil` to the container's
    // default at the STORE); plain element gists are correct for every
    // element. Shaped arrays join their rows with a newline (`say my @a[2,2]`
    // prints one row per line), matching the fast-path gist.
    let sep = if kind == crate::value::ArrayKind::Shaped
        && crate::value::shaped_array::shaped_array_has_rows(value)
    {
        "\n "
    } else {
        " "
    };
    // .gist does NOT show the `$` prefix -- only .raku does.
    let (open, close) = match kind {
        crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList => ("(", ")"),
        _ => ("[", "]"),
    };
    let start = out.len();
    out.push_str(open);
    // A hole gists as the container's `is default(...)` value, not the `Any`
    // marker the slot holds (`items_with_default`).
    gist_elements_into(items.items_with_default(kind).iter(), sep, out);
    out.push_str(close);
    if SEEN_PTRS.with(|seen| pop_ptr(seen, ptr)) {
        out.insert_str(start, &format!("(\\{}_{} = ", cycle_name, ptr));
        out.push(')');
    }
}

/// Gist every element of `items`, joined by `sep`, stopping after
/// [`GIST_ELEM_CAP`] elements with a trailing ` ...`.
///
/// Cost: O(t), t = rendered size of at most the first 100 elements.
fn gist_elements<'a>(items: impl Iterator<Item = &'a Value>, sep: &str) -> String {
    let mut out = String::new();
    gist_elements_into(items, sep, &mut out);
    out
}

/// [`gist_elements`], appended to `out`.
// Cost: as `gist_elements`.
fn gist_elements_into<'a>(items: impl Iterator<Item = &'a Value>, sep: &str, out: &mut String) {
    for (i, item) in items.enumerate() {
        if i > 0 {
            out.push_str(sep);
        }
        if i == GIST_ELEM_CAP {
            out.push_str("...");
            break;
        }
        gist_into(item, out);
    }
}

pub(crate) fn gist_value(value: &Value) -> String {
    let mut out = String::new();
    gist_into(value, &mut out);
    out
}

/// Append the gist of `value` to `out`. A nested Array or List appends its
/// elements into the same buffer, so rendering a structure nested d levels
/// deep is O(d) bytes copied, not O(d^2) (#12714).
// Cost: O(t), t = rendered size (of at most the gist head of each list).
fn gist_into(value: &Value, out: &mut String) {
    // #11217: stop descending when the native stack runs low.
    if let Some(rendered) =
        crate::value::render_guard::render_on_fresh_segment(|| gist_value(value))
    {
        out.push_str(&rendered);
        return;
    }
    // An `IterationBuffer`'s gist is its `.raku` (rakudo renders the
    // elements with `.raku` in both, ADR-12700).
    if value.is_iteration_buffer_view() {
        out.push_str(&crate::value::raku_repr::raku_value(value));
        return;
    }
    match value.view() {
        ValueView::Array(d, crate::value::ArrayKind::Lazy) if !d.lazy_tail_done() => {
            out.push_str(&gist_value_node(value))
        }
        ValueView::Array(items, kind) => gist_array_into(value, &items, kind, out),
        ValueView::ContainerRef(cell) => gist_into(&cell.load(), out),
        _ => out.push_str(&gist_value_node(value)),
    }
}

/// The gist of one value that is not a non-lazy Array or a cell; the arms
/// that hold elements render them through [`gist_value`].
// Cost: O(t), t = rendered size.
fn gist_value_node(value: &Value) -> String {
    // Cycle detection for recursive data structures (shared hash/array Gcs).
    //
    // Rakudo renders a cycle the way `Mu.gistseen` does: the node the walk
    // loops back to is named after its type and address, and *that* node — not
    // the top-level one — carries a `(\Name = ...)` binding preamble:
    //
    //     my @c; @c = 42, @c;              # (\Array_140… = [42 Array_140…])
    //     my @a; my @b; @b = 1, @b; @a = 0, @b;
    //                                      # [0 (\Array_140… = [1 Array_140…])]
    //
    // The visited set is therefore *ancestor*-scoped (pushed on entry, popped
    // on exit), not walk-global: a plain DAG — the same array reachable by two
    // non-nested paths — is rendered in full both times by Rakudo, with no
    // back-reference. Each entry carries a "was looped back to" flag that the
    // revisit sets and the exit reads.
    match value.view() {
        // A Capture gists as its call shape; its string form (`.Str`, which
        // `to_string_value` answers) joins the arguments instead.
        ValueView::Capture { positional, named } => {
            crate::value::capture_text::capture_gist(positional, named)
        }
        // A Uni / normalization form gists as e.g. NFKC:0x<0066 0066>, not as
        // the plain decoded text.
        ValueView::Uni(u) => {
            let cps: Vec<String> = u
                .codepoints()
                .into_iter()
                .map(|c| format!("{c:04X}"))
                .collect();
            let form = if u.form.is_empty() { "Uni" } else { &*u.form };
            format!("{}:0x<{}>", form, cps.join(" "))
        }
        // A `:=`-bound element holds a `ContainerRef` cell; render the held
        // value so a bound element gists like a plain one (Phase 5 leak). The
        // contents are cloned out and the guard dropped before recursing: a
        // cycle can close through a cell (`my @e; @e.push(@e)`), and holding the
        // lock across the recursion would deadlock instead of reaching the cycle
        // detection above.
        ValueView::ContainerRef(cell) => {
            let inner = cell.load();
            gist_value(&inner)
        }
        // An enum value gists as its KEY, even when the enum's base type makes
        // its string context the value (`our Str enum S «:A<a>»`: `say S::A`
        // prints "A", `~S::A` is "a"). Without this arm the gist fell through
        // to `to_string_value`, which answers the Str-context form.
        ValueView::Enum { key, .. } => key.resolve(),
        // Promise has no custom gist, so it gists in the default `.raku` form.
        ValueView::Promise(p) => crate::value::raku_repr::promise_raku_repr(&p.status()),
        // Channel likewise; its bare string value reads as a type object.
        ValueView::Channel(_) => "Channel.new".to_string(),
        ValueView::Rat(_, _) | ValueView::FatRat(_, _) | ValueView::BigRat(_, _) => {
            // Rat.gist is identical to Rat.Str in Raku
            value.to_string_value()
        }
        ValueView::Array(d, crate::value::ArrayKind::Lazy) if !d.lazy_tail_done() => {
            // A lazy (infinite-backed) array renders a bounded placeholder
            // rather than materializing its capped backing (Rakudo: `[...]`).
            "[...]".to_string()
        }
        ValueView::Seq(body) if body.gists_as_lazy_placeholder() => {
            crate::value::lazy_list_placeholder("gist", false)
        }
        ValueView::LazyList(ll) if ll.is_genuinely_lazy() => {
            // A genuinely-lazy list renders raku's placeholder without forcing:
            // `[...]` held in `@` array context, `(...)` for a bare Seq.
            crate::value::lazy_list_placeholder("gist", ll.in_array_context())
        }
        // A finite lazy list whose cache is filled (a pulled `gather`) is a Seq:
        // it renders as one, parenthesised, as an element of an outer list too
        // (`[(5) (5)]` for `@nodes>>.all`).
        // Cost: O(t), t = rendered size of at most the first 100 elements.
        ValueView::LazyList(ll)
            if ll
                .cache
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .is_some() =>
        {
            let cache = ll
                .cache
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let items = cache.as_deref().unwrap_or_default();
            let (open, close) = if ll.in_array_context() {
                ("[", "]")
            } else {
                ("(", ")")
            };
            format!("{open}{}{close}", gist_elements(items.iter(), " "))
        }
        // Reached for a non-lazy Array only through `gist_into`.
        ValueView::Array(..) => {
            let mut out = String::new();
            gist_into(value, &mut out);
            out
        }
        ValueView::Hash(items) => {
            let ptr = crate::gc::Gc::as_ptr(&items) as usize;
            let cycle_name = if items.declared_type.as_deref() == Some("Map") {
                "Map"
            } else {
                "Hash"
            };
            let is_cycle = SEEN_PTRS.with(|seen| check_and_push(seen, ptr));
            if is_cycle {
                return format!("{}_{}", cycle_name, ptr);
            }
            let mut sorted_keys: Vec<&String> = items.keys().collect();
            sorted_keys.sort();
            // An object hash stores `.WHICH` keys — gist the original key
            // object (plain hashes gist the string key unchanged).
            let typed = items.has_typed_keys();
            let parts: Vec<String> = sorted_keys
                .iter()
                .map(|k| {
                    let key_gist = if typed {
                        gist_value(&items.typed_key(k))
                    } else {
                        (*k).clone()
                    };
                    format!("{} => {}", key_gist, gist_value(&items[*k]))
                })
                .collect();
            let looped = SEEN_PTRS.with(|seen| pop_ptr(seen, ptr));
            // An immutable Map gists as `Map.new((k => v, ...))`, not `{...}`
            // (matching raku and the `.raku` renderer). `Foo.enums`, `%h.Map`,
            // and `Map.new(...)` all carry the `Map` declared-type tag.
            let rendered = if items.declared_type.as_deref() == Some("Map") {
                format!("Map.new(({}))", parts.join(", "))
            } else {
                format!("{{{}}}", parts.join(", "))
            };
            if looped {
                cycle_binding(cycle_name, ptr, &rendered)
            } else {
                rendered
            }
        }
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
            // Set/Bag/Mix gist shows the type-name wrapper, e.g. `Set(a b c)`;
            // their `.Str` (the `_` fall-through) shows only the bare elements.
            setbagmix_gist(value).unwrap_or_else(|| value.to_string_value())
        }
        // `$a = 1 => $a` keeps `$a`'s container as the Pair's value, so a Pair
        // can be its own ancestor: it is tracked like an Array or Hash node.
        ValueView::Pair(k, v) => {
            let ptr = value.pair_identity().unwrap_or(0);
            if SEEN_PTRS.with(|seen| check_and_push(seen, ptr)) {
                return format!("Pair_{}", ptr);
            }
            let rendered = format!("{} => {}", k, gist_value(v));
            if SEEN_PTRS.with(|seen| pop_ptr(seen, ptr)) {
                cycle_binding("Pair", ptr, &rendered)
            } else {
                rendered
            }
        }
        ValueView::ValuePair(k, v) => {
            let ptr = value.pair_identity().unwrap_or(0);
            if SEEN_PTRS.with(|seen| check_and_push(seen, ptr)) {
                return format!("Pair_{}", ptr);
            }
            // A Pair-valued key is parenthesized so the outer arrow is
            // unambiguous: `(red => 2) => apples`, matching raku's gist.
            let key_gist = match k.view() {
                ValueView::Pair(..) | ValueView::ValuePair(..) => {
                    format!("({})", gist_value(k))
                }
                _ => gist_value(k),
            };
            let rendered = format!("{} => {}", key_gist, gist_value(v));
            if SEEN_PTRS.with(|seen| pop_ptr(seen, ptr)) {
                cycle_binding("Pair", ptr, &rendered)
            } else {
                rendered
            }
        }
        ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
            format!("({})", gist_elements(items.iter(), " "))
        }
        // A lazy-tail Slip (`(1..*).Slip`, #13117) is a lazy list.
        ValueView::Slip(_) if value.is_lazy_tail_slip() => {
            crate::value::lazy_list_placeholder("gist", false)
        }
        ValueView::Slip(items) => format!("({})", gist_elements(items.iter(), " ")),
        ValueView::Version { .. } => format!("v{}", value.to_string_value()),
        ValueView::Nil => "Nil".to_string(),
        // Range.gist is identical to Range.raku in Rakudo: it shows the range
        // notation (not the expanded elements), numeric endpoints render plainly,
        // string endpoints are quoted (`"a".."c"`), `i64::MAX`/Whatever endpoints
        // render as `Inf`/`-Inf`, and `0..^N` uses the `^N` short form. Delegate
        // to the raku renderer so all of this stays in sync.
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => crate::value::raku_repr::raku_value(value),
        // A Match nested inside a container (e.g. the values of `$/.caps` or a
        // `m:g//` result list) must still gist as `｢matched｣` plus its sub-
        // captures, matching `Match.gist`. The generic Instance fall-through
        // below would otherwise stringify it to the bare matched text.
        ValueView::Instance { id, .. } if id == crate::value::ITERATION_END_ID => {
            "IterationEnd".to_string()
        }
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if class_name == crate::sym!(crate::value::label::LABEL_CLASS) => {
            crate::value::label::label_gist(&attributes.as_map())
        }
        ValueView::Instance { attributes, .. } if value.is_match_instance() => {
            match_gist(&(attributes).as_map(), 0)
        }
        // A grammar `token`/`rule`/`regex` method object gists as its
        // declaration source (`token love { ... }`).
        ValueView::Instance { attributes, .. }
            if attributes.contains_key("__mutsu_regex_source") =>
        {
            attributes
                .as_map()
                .get("__mutsu_regex_source")
                .map(crate::value::Value::to_string_value)
                .unwrap_or_default()
        }
        // An `is Str` subclass instance gists as its string payload
        // (`Foo.new(:value("hi")).gist` → `hi`), not the generic `Class.new` —
        // `Str.gist` is the string itself.
        ValueView::Instance { attributes, .. } if attributes.contains_key("__mutsu_str_value") => {
            attributes
                .as_map()
                .get("__mutsu_str_value")
                .map(crate::value::Value::to_string_value)
                .unwrap_or_default()
        }
        // An `is Int` / `is Num` subclass gists as its payload, just like
        // Int / Num.
        ValueView::Instance { attributes, .. }
            if let Some(payload) =
                crate::value::numeric_payload::numeric_payload_of(&attributes) =>
        {
            payload.to_string_value()
        }
        // An `is Version` subclass gists as its Version payload, just like
        // Version (#8070).
        ValueView::Instance { attributes, .. }
            if attributes.contains_key("__mutsu_version_value") =>
        {
            attributes
                .as_map()
                .get("__mutsu_version_value")
                .map(crate::value::Value::to_string_value)
                .unwrap_or_default()
        }
        // An `is Pair` subclass gists as its Pair payload.
        ValueView::Instance { attributes, .. } if attributes.contains_key("__mutsu_pair_value") => {
            attributes
                .as_map()
                .get("__mutsu_pair_value")
                .map(gist_value)
                .unwrap_or_default()
        }
        // An `is Array` subclass instance gists as its backing array elements
        // (`Vector.new(1,2,3).gist` → `[1 2 3]`), not the generic `Class.new`.
        ValueView::Instance { attributes, .. }
            if attributes.contains_key(crate::symbol::wk::array_storage()) =>
        {
            gist_value(
                &attributes
                    .as_map()
                    .get(crate::symbol::wk::array_storage())
                    .cloned()
                    .unwrap_or_else(|| crate::value::Value::real_array(Vec::new())),
            )
        }
        // An `is Hash`/`is Map` subclass instance gists as its backing hash
        // entries (`Bar.new(a=>1).gist` → `{a => 1}`), not the generic
        // `Class.new` — mirrors the `is Array` arm above.
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if attributes.contains_key(crate::symbol::wk::hash_storage()) => {
            let storage = attributes
                .as_map()
                .get(crate::symbol::wk::hash_storage())
                .cloned()
                .unwrap_or_else(|| crate::value::Value::hash(ValueMap::default()));
            // An `is Map` subclass names itself (`V3.new((a => 1))`).
            crate::value::raku_repr::rename_map_subclass_repr(
                &class_name.resolve(),
                &storage,
                gist_value(&storage),
            )
        }
        // A QuantHash (`is Bag`/`is SetHash`/...) subclass instance gists as its
        // backing container under its OWN type name (`ABH(a(42) b(666))`), the
        // way raku renders a `BagHash` subclass — mirrors the `is Hash` and
        // `is Array` arms above. See `runtime/quanthash_subclass.rs`.
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if attributes.contains_key(crate::symbol::wk::baggy_data()) => {
            let storage = attributes
                .as_map()
                .get(crate::symbol::wk::baggy_data())
                .cloned()
                .unwrap_or(crate::value::Value::NIL);
            let name = class_name.resolve();
            setbagmix_gist_named(&storage, Some(&name)).unwrap_or_else(|| gist_value(&storage))
        }
        // `$(...)` itemized container: `.gist` never shows the itemization sigil,
        // so it gists exactly like its inner value (`${a=>1}.gist` → `{a => 1}`).
        ValueView::Scalar(inner) => gist_value(inner),
        // An allomorph (IntStr/NumStr/…) gists as its preserved source string
        // (`<1e3>.gist` → `1e3`, not the inner Num's `1000`); a general mixin
        // gists via its inner value.
        ValueView::Mixin(inner, mixins) => {
            if crate::value::types::allomorph_type_name(inner, mixins).is_some()
                && let Some(str_val) = mixins.get("Str")
            {
                str_val.to_string_value()
            } else if let Some(rendered) =
                setbagmix_gist_named(inner, Some(&crate::value::types::what_type_name(value)))
            {
                // A quanthash names its type in its gist, and a `but`-mixed one
                // names the role with it: `Set+{R}(a)`. Every other kind gists
                // through its inner value unchanged.
                rendered
            } else {
                gist_value(inner)
            }
        }
        // A WhateverCode (`*+1`, `*.abs`) gists as `WhateverCode.new`, not the
        // empty string its bare closure stringification would yield.
        ValueView::Sub(data) if data.whatever_code_repr().is_some() => {
            data.whatever_code_repr().unwrap_or_default()
        }
        // A Method/Submethod gists as its bare name, where a Sub gists as
        // `&name` (rakudo: `C.^lookup('m').gist` is `m`). The method objects
        // `.^lookup`/`.^methods` hand out are `Instance`s and already render
        // that way; this arm covers the ones carried as a closure value with
        // the `__mutsu_callable_type` marker -- above all the `WHEREFORE` of a
        // `Pod::Block::Declarator`, which is built before the class is
        // registered and so cannot be a real method object yet.
        ValueView::Sub(data)
            if matches!(
                data.env.get("__mutsu_callable_type").map(Value::view),
                Some(ValueView::Str(kind)) if matches!(kind.as_str(), "Method" | "Submethod")
            ) && !data.name.is_empty() =>
        {
            data.name.resolve()
        }
        _ => value.to_string_value(),
    }
}

/// Render a Match's `.gist`: the corner-quoted matched text followed by its
/// positional and named sub-captures, each on its own indented line, ordered by
/// the capture's start position (`from`) and nested recursively. This mirrors
/// Rakudo's `Match.gist`:
///
/// ```text
/// ｢a1b2｣
///  0 => ｢a1｣
///   0 => ｢a｣
///   1 => ｢1｣
///  0 => ｢b2｣
///   0 => ｢b｣
///   1 => ｢2｣
/// ```
///
/// A quantified capture (`(\w)+`) is a list of Match values, each emitted under
/// the same index. `depth` controls indentation (one leading space per level).
pub(crate) fn match_gist(attributes: &AttrMap, depth: usize) -> String {
    // A failed `.subparse` Match renders as `#<failed match>` (Rakudo).
    if attributes
        .get("__failed_match__")
        .is_some_and(|v| v.truthy())
    {
        return "#<failed match>".to_string();
    }
    let matched = attributes
        .get("str")
        .map(|s| s.to_string_value())
        .unwrap_or_default();
    let mut out = format!("\u{FF62}{}\u{FF63}", matched);

    // Flatten captures into (from, label, match-value) entries so a quantified
    // capture contributes one entry per repetition, then order by match start
    // position (named and positional interleave by position).
    let mut entries: Vec<(i64, String, Value)> = Vec::new();
    let push_capture = |label: &str, value: &Value, entries: &mut Vec<(i64, String, Value)>| {
        match value.view() {
            ValueView::Instance { attributes, .. } if value.is_match_instance() => {
                entries.push((
                    match_from(&(attributes).as_map()),
                    label.to_string(),
                    value.clone(),
                ));
            }
            // Quantified capture: a list of Match values under one index.
            ValueView::Array(items, _) => {
                for item in items.iter() {
                    if let ValueView::Instance { attributes, .. } = item.view()
                        && item.is_match_instance()
                    {
                        entries.push((
                            match_from(&(attributes).as_map()),
                            label.to_string(),
                            item.clone(),
                        ));
                    }
                }
            }
            ValueView::Seq(_) | ValueView::Slip(_) => {
                let items = crate::value::to_list::value_to_list(value);
                for item in items.iter() {
                    if let ValueView::Instance { attributes, .. } = item.view()
                        && item.is_match_instance()
                    {
                        entries.push((
                            match_from(&(attributes).as_map()),
                            label.to_string(),
                            item.clone(),
                        ));
                    }
                }
            }
            _ => {}
        }
    };

    if let Some(ValueView::Array(list, _)) = attributes.get("list").map(Value::view) {
        for (i, cap) in list.iter().enumerate() {
            push_capture(&i.to_string(), cap, &mut entries);
        }
    }
    if let Some(ValueView::Hash(named)) = attributes.get("named").map(Value::view) {
        let mut keys: Vec<&String> = named.keys().collect();
        keys.sort();
        for k in keys {
            if let Some(v) = named.get(k) {
                push_capture(k, v, &mut entries);
            }
        }
    }
    entries.sort_by_key(|(from, _, _)| *from);

    let indent = " ".repeat(depth + 1);
    for (_, label, val) in entries {
        if let ValueView::Instance { attributes, .. } = val.view() {
            out.push_str(&format!(
                "\n{}{} => {}",
                indent,
                label,
                match_gist(&(attributes).as_map(), depth + 1)
            ));
        }
    }
    out
}

/// The `from` (start offset) of a Match's attributes, or 0 when absent.
fn match_from(attributes: &AttrMap) -> i64 {
    match attributes.get("from").map(Value::view) {
        Some(ValueView::Int(n)) => n,
        _ => 0,
    }
}
