use crate::value::{ArrayKind, RuntimeError, Value, ValueView};
use num_traits::{Signed, Zero};

/// Escape a string the way Rakudo's `Str.raku` does: wrap in double quotes,
/// backslash the sigil/interpolation metacharacters, map the named control
/// escapes (`\0 \b \t \n \r`), and render every other control character
/// (Unicode category Cc: U+0000-U+001F, U+007F-U+009F) as `\x[HEX]` with
/// upper-case, no-leading-zero hex. A grapheme that would not round-trip
/// written out -- one led by a `Prepend` codepoint (it would join the closing
/// quote or the text after it), or one led by a combiner with no base (at the
/// start, or after a control character) -- is written as the codepoints of
/// the whole grapheme, `\x[600,62]`. Everything else passes through as-is.
// Cost: O(n), n = chars of `s`.
pub(crate) fn escape_raku_str(s: &str) -> String {
    use crate::grapheme_break::{UnicodeSegmentation, extends_previous, is_prepend};
    let mut out = String::with_capacity(s.len() + 2);
    out.push('"');
    // Whether the output so far ends where no grapheme can continue: the
    // opening quote, or a control character.
    let mut at_break = true;
    for grapheme in s.graphemes(true) {
        let Some(first) = grapheme.chars().next() else {
            continue;
        };
        if is_prepend(first) || (at_break && !first.is_control() && extends_previous(first)) {
            let codepoints: Vec<String> = grapheme
                .chars()
                .map(|c| format!("{:X}", c as u32))
                .collect();
            out.push_str("\\x[");
            out.push_str(&codepoints.join(","));
            out.push(']');
            at_break = false;
            continue;
        }
        for c in grapheme.chars() {
            push_raku_char(&mut out, c);
        }
        at_break = grapheme.chars().last().is_some_and(char::is_control);
    }
    out.push('"');
    out
}

/// One character of a `Str.raku` body, escaped as needed.
// Cost: O(1).
fn push_raku_char(out: &mut String, c: char) {
    match c {
        '\\' => out.push_str("\\\\"),
        '"' => out.push_str("\\\""),
        '$' => out.push_str("\\$"),
        '@' => out.push_str("\\@"),
        '%' => out.push_str("\\%"),
        '&' => out.push_str("\\&"),
        '{' => out.push_str("\\{"),
        '\0' => out.push_str("\\0"),
        '\u{8}' => out.push_str("\\b"),
        '\t' => out.push_str("\\t"),
        '\n' => out.push_str("\\n"),
        '\r' => out.push_str("\\r"),
        c if c.is_control() => out.push_str(&format!("\\x[{:X}]", c as u32)),
        c => out.push(c),
    }
}

/// Format a BigRat with a terminating decimal as an exact decimal string.
/// Assumes denominator is a power of 2 and 5 (verified by caller).
fn format_bigrat_decimal_exact(n: &num_bigint::BigInt, d: &num_bigint::BigInt) -> String {
    let negative = n.is_negative() ^ d.is_negative();
    let n_abs = n.abs();
    let d_abs = d.abs();
    let quotient = &n_abs / &d_abs;
    let remainder = &n_abs % &d_abs;
    if remainder.is_zero() {
        let prefix = if negative { "-" } else { "" };
        return format!("{}{}.0", prefix, quotient);
    }
    // Compute fractional digits by multiplying remainder by 10 repeatedly
    let mut frac_digits = String::new();
    let mut rem = remainder;
    let ten = num_bigint::BigInt::from(10u8);
    while !rem.is_zero() {
        rem *= &ten;
        let digit = &rem / &d_abs;
        rem %= &d_abs;
        frac_digits.push_str(&digit.to_string());
    }
    let prefix = if negative { "-" } else { "" };
    format!("{}{}.{}", prefix, quotient, frac_digits)
}

/// Format an f64 in Raku's Num.raku style: a finite value always includes
/// 'e' -- the shortest natural string representation, then 'e0' appended if
/// it has no exponent -- while `NaN`, `Inf` and `-Inf` are spelled bare.
/// Examples: 42e0 → "42e0", 1.5e0 → "1.5e0", 0.1e0 → "0.1e0",
///           2.026887777243374e-48 → "2.026887777243374e-48", Inf → "Inf"
pub(crate) fn format_num_raku(f: f64) -> String {
    if !f.is_finite() {
        return format_num_str(f);
    }
    if f == 0.0 {
        return if f.is_sign_negative() {
            "-0e0".to_string()
        } else {
            "0e0".to_string()
        };
    }

    // Use format_num_str to get the natural Raku string form,
    // then ensure 'e' is present.
    let s = format_num_str(f);
    if s.contains('e') || s.contains('E') {
        s.replace('E', "e")
    } else {
        format!("{}e0", s)
    }
}

/// Format an f64 as Raku's Num.Str would: shortest representation that
/// round-trips, using scientific notation only for very large/small values.
pub(crate) fn format_num_str(f: f64) -> String {
    if f.is_nan() {
        return "NaN".to_string();
    }
    if f.is_infinite() {
        return if f > 0.0 {
            "Inf".to_string()
        } else {
            "-Inf".to_string()
        };
    }
    if f == 0.0 {
        return if f.is_sign_negative() {
            "-0".to_string()
        } else {
            "0".to_string()
        };
    }
    let abs_f = f.abs();
    let sign = if f < 0.0 { "-" } else { "" };

    // For numbers that are naturally expressible without scientific notation
    // (the half-open magnitude window [1e-4, 1e16)), use fixed-point
    // representation. For others, use scientific notation — matching `Num.Str`,
    // so `1e16` prints `1e+16` while `1e15` stays `1000000000000000`.
    if (1e-4..1e16).contains(&abs_f) {
        // Find shortest fixed-point round-trip representation
        for prec in 0..=20 {
            let candidate = format!("{sign}{abs_f:.prec$}");
            if let Ok(parsed) = candidate.parse::<f64>()
                && parsed == f
            {
                // Trim trailing zeros after decimal point, but keep at least the integer
                if candidate.contains('.') {
                    let trimmed = candidate.trim_end_matches('0').trim_end_matches('.');
                    return trimmed.to_string();
                }
                return candidate;
            }
        }
    }

    // Use scientific notation for very large/small numbers
    // Find shortest round-trip in scientific notation
    for prec in 0..=17 {
        let candidate = format!("{:.prec$e}", abs_f);
        if let Ok(parsed) = candidate.parse::<f64>()
            && parsed == abs_f
        {
            // Clean up: trim trailing zeros in mantissa
            let e_pos = candidate.find('e').unwrap();
            let mantissa = &candidate[..e_pos];
            let exp_str = &candidate[e_pos + 1..];
            let mantissa = if mantissa.contains('.') {
                mantissa.trim_end_matches('0').trim_end_matches('.')
            } else {
                mantissa
            };
            // Raku always writes the exponent with an explicit sign and a
            // 2-digit minimum (`1e-05`, `1e+20`, `1e-100`), matching `Num.Str`.
            let exp_num: i32 = exp_str.parse().unwrap_or(0);
            let exp_fmt = if exp_num < 0 {
                format!("-{:02}", exp_num.unsigned_abs())
            } else {
                format!("+{:02}", exp_num)
            };
            return format!("{sign}{mantissa}e{exp_fmt}");
        }
    }

    // Fallback: full precision
    format!("{}", f)
}

/// Key of the pre-rendered-`.raku` marker pair.
///
/// A value whose correct `.raku` is only reachable through method dispatch (a
/// user instance, a built-in object type such as `Supply`/`Date`/`IO::Path`)
/// cannot be rendered by this pure module: it has no interpreter, so its `_ =>`
/// arm falls back to `to_string_value()` (`Foo()`). The interpreter-side
/// `.raku` entry point therefore dispatches those *leaves* itself and splices
/// the resulting text back into the tree as this marker, then hands the tree to
/// `raku_value` — so every container keeps its exact bracket / itemization /
/// trailing-comma rules instead of a duplicated walk having to re-derive them.
pub(crate) const RAKU_RAW_KEY: &str = "__mutsu_raku_raw";

/// Twin of [`RAKU_RAW_KEY`] for a leaf that itself does `Iterable` -- an
/// `is Array` / `is List` / `is Hash` subclass instance.
///
/// The rendered text alone cannot say whether the leaf was Iterable, and the
/// container that splices it back in has to know: a real array holding one
/// Iterable element renders a trailing comma (`[[3, 2, 1, 4],]`), which is
/// exactly the rule the marker exists to preserve. Without the distinction the
/// placeholder erased the element's Iterable-ness and the comma was dropped.
pub(crate) const RAKU_RAW_ITERABLE_KEY: &str = "__mutsu_raku_raw_iterable";

/// Marker attached to an Array/Hash subclass when a scalar assignment stores
/// it in a `$` slot. The instance itself stays bare for normal type and method
/// semantics; only the `.raku` renderer observes this marker.
pub(crate) const RAKU_SCALAR_ITEMIZED_KEY: &str = "__mutsu_raku_scalar_itemized";

pub(crate) fn raku_scalar_itemized(v: &Value) -> bool {
    matches!(
        v.view(),
        ValueView::Instance { attributes, .. }
            if attributes.contains_key(RAKU_SCALAR_ITEMIZED_KEY)
    )
}

/// Wrap an already-rendered `.raku` fragment so `raku_value` emits it verbatim.
pub(crate) fn raku_raw(rendered: String) -> Value {
    Value::pair(RAKU_RAW_KEY.to_string(), Value::str(rendered))
}

/// [`raku_raw`] for a leaf that does `Iterable`; see [`RAKU_RAW_ITERABLE_KEY`].
pub(crate) fn raku_raw_iterable(rendered: String) -> Value {
    Value::pair(RAKU_RAW_ITERABLE_KEY.to_string(), Value::str(rendered))
}

/// Whether a leaf whose `.raku` needs method dispatch is itself `Iterable`.
///
/// An `is Array` / `is List` / `is Hash` subclass instance keeps its elements
/// in the backing-store attribute every container method on it delegates to;
/// carrying that attribute is what makes the instance container-backed at all.
pub(crate) fn raku_leaf_is_iterable(v: &Value) -> bool {
    match v.view() {
        ValueView::Instance { attributes, .. } => {
            attributes.contains_key(crate::symbol::wk::array_storage())
                || attributes.contains_key(crate::symbol::wk::hash_storage())
        }
        _ => false,
    }
}

fn raku_raw_repr(v: &Value) -> Option<String> {
    // An `IterationBuffer` (a view of a storage node, ADR-12700) renders as
    // its elements' List repr with the type appended, as rakudo's does:
    // `(1, "two").IterationBuffer`, `().IterationBuffer`.
    if v.is_iteration_buffer_view() {
        let ValueView::Array(node, _) = v.view() else {
            return None;
        };
        let list = Value::array_with_kind(node.clone(), ArrayKind::List);
        return Some(format!("{}.IterationBuffer", raku_value(&list)));
    }
    match v.view() {
        ValueView::Pair(name, inner) if name == RAKU_RAW_KEY || name == RAKU_RAW_ITERABLE_KEY => {
            Some(inner.to_string_value())
        }
        _ => None,
    }
}

/// Whether this value's `.raku` needs interpreter method dispatch to be
/// correct — i.e. `raku_value` would fall through to `to_string_value()`.
///
/// `Match`/`ObjAt`/`ValueObjAt` instances are excluded: this module renders
/// them exactly (and better than dispatch would for a nested Match).
pub(crate) fn needs_raku_dispatch(v: &Value) -> bool {
    match v.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } => !(v.is_match_instance() || attributes.as_map().is_objat_instance(class_name.as_str())),
        ValueView::CustomType(_) | ValueView::CustomTypeInstance(_) => true,
        // A Code leaf needs dispatch for the same reason it does on the gist
        // side: the pure renderer has no Code arm, so a block inside a list
        // rendered as nothing at all (`(&b,).raku` came out as `(,)`). The
        // real `Code.raku` -- `-> $a { #`(Block|N) ... }` / `sub f { ... }` --
        // lives in the `Sub` method handler.
        ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. } => true,
        // A value with a role mixed in (`"foo" but Type`) may get its `.raku`
        // from that role (`method raku { callsame() ~ " but Type(...)" }`),
        // which only method dispatch reaches; the pure renderer would print
        // the bare `"foo"`.
        ValueView::Mixin(_, overrides) => overrides.keys().any(|k| k.starts_with("__mutsu_role__")),
        // A type object whose class is not a CORE type may declare its own
        // `raku`/`perl` (`class P { method perl { "pp" } }; [P].raku` is
        // `[pp]`), which only method dispatch reaches (#21323). A CORE type
        // object keeps the pure rendering (`[Int].raku`).
        ValueView::Package(name) => !is_core_type_name(name.as_str()),
        _ => false,
    }
}

/// Whether `name` is a CORE setting type, whose type object renders by its
/// name with no user method to consult.
// Cost: O(|name|), two table probes.
fn is_core_type_name(name: &str) -> bool {
    crate::builtin_types::catalog::builtin_type_info(name).is_some()
        || crate::known_types::is_known_type_constraint(name)
}

/// The `.raku` (and default `.gist`) text of a scheduler: its only
/// raku-visible attribute is `uncaught_handler`, `Callable` when unset —
/// mutsu's schedulers never carry a handler.
pub(crate) fn scheduler_raku_repr(class: &str) -> String {
    format!("{}.new(uncaught_handler => Callable)", class)
}

/// The `.raku` (and default `.gist`) text of a Promise. Rakudo renders the
/// two public attributes: the scheduler (whose own `.raku` only shows its
/// `uncaught_handler`, `Callable` when unset — mutsu promises always run on
/// the global pool with no handler) and the `PromiseStatus` enum constant.
pub(crate) fn promise_raku_repr(status: &str) -> String {
    format!(
        "Promise.new(scheduler => {}, status => PromiseStatus::{})",
        scheduler_raku_repr("ThreadPoolScheduler"),
        status
    )
}

/// The `.raku` text of an enum value: `Order::Less`, or the quoted form
/// `Color::<r-g>` when the key is not a plain identifier.
pub(crate) fn enum_raku_repr(enum_type: &str, key: &str) -> String {
    // A package-scoped enum's identity is qualified, its `.raku` is not (#9654).
    let enum_type = crate::value::user_facing_type_name(enum_type);
    // rakudo leaves a name bare only when every character is a word
    // character: a hyphenated name (`At-least-once`), a quote or a dot is
    // quoted, while `1x` is not.
    let is_ident = !key.is_empty() && key.chars().all(|c| c.is_alphanumeric() || c == '_');
    if is_ident {
        crate::qualified::qualified(
            crate::symbol::Symbol::intern(&enum_type),
            crate::symbol::Symbol::intern(key),
        )
        .as_str()
        .to_string()
    } else {
        format!("{}::<{}>", enum_type, key)
    }
}

/// The `.raku` text of a Uni / normalization form: `Uni.new(0x0061)`, with the
/// form appended when set (`Uni.new(0x0061).NFC`).
pub(crate) fn uni_raku_repr(text: &str, form: &str) -> String {
    let codepoints: Vec<String> = text
        .chars()
        .map(|c| format!("0x{:04X}", c as u32))
        .collect();
    let suffix = if form.is_empty() {
        String::new()
    } else {
        format!(".{}", form)
    };
    format!("Uni.new({}){}", codepoints.join(", "), suffix)
}

/// The `.raku` text of a Version: the `v` literal form when the canonical
/// string round-trips as a version literal (it starts with an ASCII digit —
/// Rakudo: `v6.c`, `v6.*`, `v1.2+`), else the constructor form
/// (`Version.new('True')`, `Version.new('*.6')`, bare `Version.new` when empty).
pub(crate) fn version_raku_repr(full: &str) -> String {
    if full.is_empty() {
        "Version.new".to_string()
    } else if full.starts_with(|c: char| c.is_ascii_digit()) {
        format!("v{full}")
    } else {
        format!(
            "Version.new('{}')",
            full.replace('\\', "\\\\").replace('\'', "\\'")
        )
    }
}

/// Whether a string key may be rendered in the adverbial pair form
/// `:key(value)`. Mirrors Raku's `<.ident>`: the key must start with a letter
/// or `_`, continue with word chars, and may contain `-`/`'` only when each is
/// immediately followed by another word char. A digit-leading key (`"1"`), a
/// dotted key (`"1.5"`), or a key with a trailing/doubled `-`/`'` (`"x-"`,
/// `"a--b"`) is NOT an identifier and renders as `"key" => value`.
/// Render an object-hash pair KEY for `.raku`, applying Pair.raku's
/// parenthesisation: a type-object key ((S) => 7 — bare `S => 7` would
/// re-parse as the string key "S") and a Pair key ((:a(1)) => 2) wrap in
/// parens; every other key is its plain `.raku`.
pub(crate) fn object_hash_key_repr(typed: &Value) -> String {
    match typed.view() {
        ValueView::Package(_)
        | ValueView::ParametricRole { .. }
        | ValueView::Pair(..)
        | ValueView::ValuePair(..) => format!("({})", raku_value(typed)),
        _ => raku_value(typed),
    }
}

pub(crate) fn is_adverbial_pair_key(s: &str) -> bool {
    let mut chars = s.chars().peekable();
    match chars.next() {
        Some(c) if c.is_alphabetic() || c == '_' => {}
        _ => return false,
    }
    while let Some(c) = chars.next() {
        // Combining marks continue an identifier (`a` + U+0301 + U+0302).
        if c.is_alphanumeric() || c == '_' || unicode_normalization::char::is_combining_mark(c) {
            continue;
        }
        if c == '-' || c == '\'' {
            match chars.peek() {
                Some(&n) if n.is_alphanumeric() || n == '_' => continue,
                _ => return false,
            }
        }
        return false;
    }
    true
}

// Cost: O(n), n = total length of `parts`.
/// The `.raku` text of an immutable `Map` from its already-rendered pairs:
/// `Map.new((:a(1),:b(2)))`, and the bare `Map.new` for an empty one. Rakudo
/// drops the argument list when there are no pairs, where `.gist` keeps it as
/// `Map.new(())` (so this is not the gist renderers' shape).
pub(crate) fn raku_map_new(parts: &[String]) -> String {
    if parts.is_empty() {
        "Map.new".to_string()
    } else {
        format!("Map.new(({}))", parts.join(","))
    }
}

/// Rename the `Map.new...` text an `is Map` subclass instance's backing
/// storage renders to, so the instance names its own class as rakudo does
/// (`V3.new((:a(1)))`). `storage` is the instance's `__mutsu_hash_storage`:
/// only a `Map`-tagged one (an `is Hash` subclass's is not) is renamed.
// Cost: O(n), n = length of `rendered` (one copy).
pub(crate) fn rename_map_subclass_repr(
    class_name: &str,
    storage: &Value,
    rendered: String,
) -> String {
    let is_map =
        matches!(storage.view(), ValueView::Hash(h) if h.declared_type.as_deref() == Some("Map"));
    match rendered.strip_prefix("Map.new") {
        Some(rest) if is_map => {
            format!(
                "{}.new{rest}",
                crate::value::user_facing_type_name(class_name)
            )
        }
        _ => rendered,
    }
}

/// Render a Hash/Map value in a colon-pair position.
///
/// A raw Boolean is the shorthand Pair form (`:a`/`:!a`), while a Boolean
/// inside a Scalar element container must keep its explicit constructor form.
/// The distinction is attached to the stored value, so this works for both
/// ordinary Hashes and bare-valued Maps/slurpy hashes.
pub(crate) fn raku_hash_value_repr(key: &str, value: &Value, repr: &str) -> String {
    match value.view() {
        ValueView::Bool(true) => format!(":{}", key),
        ValueView::Bool(false) => format!(":!{}", key),
        ValueView::Scalar(inner) if inner.is_nil() => format!(":{}(Any)", key),
        ValueView::Nil => format!(":{}(Nil)", key),
        _ => format!(":{}({})", key, repr),
    }
}

/// Whether a single element warrants a trailing comma when it is the sole
/// element of a real (`@`-sigil) array's `.raku`: `[1..5,]`, `[(1, 2),]`,
/// `[{:x(1)},]`, `[HyperSeq,]`. Raku's rule (List.raku) is `istype(elem,
/// Iterable)` — an Iterable's bare `.raku` literal would otherwise
/// flatten/merge into the array. This includes Iterable *type objects*
/// (`[List,]`, `[Map,]`) but not Set/Bag/Mix (QuantHashes are not Iterable
/// in Rakudo), Pair, Buf, Junction, or scalars.
fn element_needs_trailing_comma(v: &Value) -> bool {
    // An `IterationBuffer` is no Iterable (ADR-12700): `[(5,).IterationBuffer]`.
    if v.is_iteration_buffer_view() {
        return false;
    }
    match v.view() {
        ValueView::ContainerRef(cell) => {
            let inner = cell.load();
            element_needs_trailing_comma(&inner)
        }
        ValueView::Scalar(inner) => element_needs_trailing_comma(inner),
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. }
        | ValueView::Array(..)
        | ValueView::Seq(..)
        // A Slip held as an element (`my $x = slip(1, 2); my @a = $x`): `[slip(1, 2),]`.
        | ValueView::Slip(_)
        | ValueView::Hash(_) => true,
        ValueView::Package(name) => matches!(
            name.resolve().as_str(),
            "Iterable"
                | "List"
                | "Array"
                | "Slip"
                | "Seq"
                | "HyperSeq"
                | "RaceSeq"
                | "Range"
                | "Map"
                | "Hash"
                | "Stash"
                | "PseudoStash"
        ),
        // An `is Array` / `is List` / `is Hash` subclass instance does
        // Iterable just as much as the container it wraps, so it takes the
        // same trailing comma: rakudo renders `my @h = SA.new(3, 2, 1, 4)` as
        // `[[3, 2, 1, 4],]`. Such a leaf usually arrives here already replaced
        // by the dispatch placeholder, which carries the same fact under
        // `RAKU_RAW_ITERABLE_KEY`; this arm covers the direct-render path.
        ValueView::Pair(name, _) if name == RAKU_RAW_ITERABLE_KEY => true,
        ValueView::Instance { .. } => raku_leaf_is_iterable(v),
        _ => false,
    }
}

fn raku_array_wrap_counted(
    inner: &str,
    kind: ArrayKind,
    count: usize,
    single_listy: bool,
) -> String {
    // A real array with a single Iterable element renders with a trailing comma
    // so the round-trip does not flatten it: `[1..5,]`, `$[(1, 2),]`.
    let array_comma = if count == 1 && single_listy { "," } else { "" };
    match kind {
        ArrayKind::Array | ArrayKind::Shaped | ArrayKind::Lazy => {
            format!("[{}{}]", inner, array_comma)
        }
        ArrayKind::List => {
            if count == 1 {
                format!("({},)", inner)
            } else {
                format!("({})", inner)
            }
        }
        ArrayKind::ItemArray => format!("$[{}{}]", inner, array_comma),
        ArrayKind::ItemList => {
            if inner.is_empty() {
                "$( )".to_string()
            } else if count == 1 {
                format!("$({},)", inner)
            } else {
                format!("$({})", inner)
            }
        }
    }
}

/// Apply the `Scalar`-container itemization rule to an already-rendered repr.
///
/// Every value held in a `$`-container — a `$(...)` item, a `$`-sigil
/// attribute, a `:=`-bound element's cell — renders itemized when it is an
/// aggregate: `$[1, 2]`, `Foo.new(x => $[1, 2])`, `Foo.new(x => $(1, 2))`.
/// Scalars are unchanged.
///
/// Hash values are NOT rendered through this any more: ADR-0040 slice 4 makes
/// the *store* itemize them, so a hash value that must render `$[1, 2]` is
/// already an itemized value by the time the renderer sees it.
pub(crate) fn itemize_scalar_repr(v: &Value, base: String) -> String {
    // Don't double-itemize a value whose repr already carries a sigil: an
    // explicitly itemized `$[...]`, or a cycle-reference placeholder for a
    // recursive structure (`%Hash_<ptr>` / `@Array_<ptr>`).
    if base.starts_with(['$', '@', '%']) {
        return base;
    }
    // A `:=`-bound hash element holds a `ContainerRef` cell; itemize based on the
    // aggregate it *holds* so it renders like a plain hash value — `{:a($[1, 2])}`,
    // not `{:a([1, 2])}` (Phase 5 leak hardening, `docs/element-element-bind-plan.md`).
    let effective = match v.view() {
        ValueView::ContainerRef(cell) => cell.load(),
        _ => v.clone(),
    };
    match effective.view() {
        ValueView::Array(..) | ValueView::Hash(_) => {
            // A bracket/paren literal (`{...}`, `[...]`, or the typed-hash
            // `(my Int %{Int} = ...)` form) takes the bare sigil: `${...}`,
            // `$[...]`, `$(...)`. Anything else — a `Map.new(...)` / shaped
            // `Array.new(...)` repr — must be paren-wrapped so the itemization
            // stays valid Raku: `$(Map.new(...))`, not `$Map.new(...)`.
            if base.starts_with(['{', '[', '(']) {
                format!("${base}")
            } else {
                format!("$({base})")
            }
        }
        // An `is Array` / `is Hash` subclass is rendered through the
        // interpreter-side dispatch placeholder. Preserve the fact that the
        // placeholder came from an Iterable instance, so an explicit scalar
        // container around it still prints the `$` marker.
        ValueView::Pair(name, _) if name == RAKU_RAW_ITERABLE_KEY => {
            if base.starts_with(['{', '[', '(']) {
                format!("${base}")
            } else {
                format!("$({base})")
            }
        }
        ValueView::Seq(_) => format!("$({base})"),
        _ => base,
    }
}

fn raku_value_as_element(v: &Value) -> String {
    // A real array (`@`-sigiled) element is a Scalar container, so it can
    // never actually hold `Nil`: ADR-0049 decays a stored `Nil` to the
    // container's own default (`Any` for an untyped array) at the element
    // STORE, everywhere a value is written into a real array -- literal
    // construction, assignment, autovivification, push/append/unshift/
    // prepend/splice. This used to compensate for that here at render time
    // instead (the renderer-shortcut half of the "Nil is a hole sentinel"
    // collision the ADR retires); it is unreachable now that the invariant
    // holds at the store, and `t/nil-element-store-decay.t` pins the store
    // side (not this render-side compensator, which is deleted).
    // An `IterationBuffer` (a storage view, ADR-12700) renders as itself.
    if v.is_iteration_buffer_view() {
        return raku_value(v);
    }
    match v.view() {
        ValueView::Array(items, kind) => {
            let decontainerized = match kind {
                ArrayKind::ItemArray => ArrayKind::Array,
                ArrayKind::ItemList => ArrayKind::List,
                other => other,
            };
            // Re-wrap the value with de-itemized kind for rendering
            let decontainerized_val = Value::array_with_kind(items.clone(), decontainerized);
            raku_value(&decontainerized_val)
        }
        // The other two kinds ADR-0040 itemizes at the element store follow the
        // same rule as the `Array` arm above: a real-array element IS a Scalar
        // container, so the itemization it carries is not information and raku
        // does not print the sigil. `my @a; @a.push(%h); @a.raku` renders
        // `[{:x(1)},]`, not `[${:x(1)},]`, and a stored `Seq` renders
        // `[(7, 8).Seq,]`, not `[$((7, 8).Seq),]`. (A List keeps the sigil —
        // `($(%h), $[1,2]).raku` — which is why the caller only routes real
        // `@`-array elements here.) `Range` and the other `.item()`-boxed
        // kinds already render bare, because `itemize_scalar_repr` only adds
        // the sigil for Array/Hash/Seq.
        ValueView::Hash(_) if v.hash_is_itemized() => {
            raku_value(&v.clone().with_hash_itemized(false))
        }
        ValueView::Scalar(inner) if matches!(inner.view(), ValueView::Seq(_)) => {
            // The Scalar IS the element's container: a Seq it holds that is
            // itself itemized (`my @f = $seq` stores `Scalar(ItemSeq)`) must
            // not print the `$` a second time (#17117).
            match inner.view() {
                ValueView::Seq(body) if body.view() == crate::value::SeqView::ItemSeq => {
                    raku_value(&Value::seq_body(body.as_bare_seq_view()))
                }
                _ => raku_value(inner),
            }
        }
        // A real-array element's Seq is itemized on the HANDLE (`SeqView::
        // ItemSeq`, ADR-0034), not wrapped in `Scalar` like the arm above —
        // see `itemize_value_for_element_store`. Same bare-render rule:
        // render through a de-itemized handle over the same reification
        // core so the element still reads `(7, 8).Seq`, not `$((7, 8).Seq)`.
        ValueView::Seq(body) if body.view() == crate::value::SeqView::ItemSeq => {
            raku_value(&Value::seq_body(body.as_bare_seq_view()))
        }
        // A scalar-held Array/Hash subclass is expanded to a raw `.raku`
        // placeholder before the outer array is rendered. Real `@` elements
        // decontainerize that wrapper, just as they do for an itemized native
        // Array/Hash, so the placeholder must not reintroduce `$` here.
        ValueView::Scalar(inner) if raku_raw_repr(inner).is_some() => raku_value(inner),
        // A `:=`-bound element holds a `ContainerRef` cell (ADR-0036's
        // element-cell promotion). Its contents are itemized like any other
        // stored element (ADR-0040 slices 1-2), so the de-itemization above
        // has to see THROUGH the cell — otherwise a bound element and its
        // un-bound sibling in the same array disagree:
        // `my @a = {p=>1},{q=>2}; my $w := @a[0]; @a.raku` would render
        // `[${:p(1)}, {:q(2)}]` where raku renders `[{:p(1)}, {:q(2)}]`.
        // Pinned by `t/container-cell-raku-render.t`.
        ValueView::ContainerRef(cell) => {
            let inner = cell.load();
            raku_value_as_element(&inner)
        }
        // An out-of-range `:=`-bound slice element is a deferred entry token.
        // Render its read-only hole value, never the implementation token.
        ValueView::HashEntryRef { .. } => raku_value_as_element(&v.hash_entry_read()),
        _ => raku_value(v),
    }
}

/// Render array contents for `.raku`, extracted from `raku_value` so that
/// cycle detection can happen before entering the rendering loop.
fn raku_value_array(items: &[Value], kind: ArrayKind, v: &Value) -> String {
    // De-containerize elements only for real arrays (@-sigiled), not for Lists.
    // In Raku, `my @a = $[1,2]; @a.raku` strips the `$` from elements,
    // but `($[1,2], $[3,4]).raku` preserves `$` on itemized elements.
    let is_real_array = kind.is_real_array();
    let render_element = |item: &Value| -> String {
        if is_real_array {
            raku_value_as_element(item)
        } else {
            raku_value(item)
        }
    };

    // A jagged array (`my @a[2;*]`, #19282): `Array.new(:shape(2, *), (ROW, ...))`,
    // each row rendered as the array it is.
    if let Some(shape) = crate::value::shaped_array::jagged_array_shape(v) {
        let dims = shape
            .iter()
            .map(|d| d.map_or_else(|| "*".to_string(), |d| d.to_string()))
            .collect::<Vec<_>>()
            .join(", ");
        let rows = items.iter().map(raku_value_as_element).collect::<Vec<_>>();
        let comma = if rows.len() == 1 { "," } else { "" };
        return format!("Array.new(:shape({dims}), ({}{comma}))", rows.join(", "));
    }
    // Shaped arrays: Array.new(:shape(d1, d2), [row1], [row2])
    // For 1D: Array.new(:shape(N,), [elem1, elem2, ...])
    // Only render shaped prefix for the top-level shaped array, not sub-arrays.
    thread_local! {
        static IN_SHAPED_RAKU: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    }
    let already_in_shaped = IN_SHAPED_RAKU.with(|f| f.get());
    if !already_in_shaped
        && kind == crate::value::ArrayKind::Shaped
        && let Some(shape) = crate::value::shaped_array::shaped_array_shape(v)
        && !shape.is_empty()
    {
        IN_SHAPED_RAKU.with(|f| f.set(true));
        let shape_str = if shape.len() == 1 {
            // Trailing comma for 1D shapes: :shape(5,)
            format!("{},", shape[0])
        } else {
            shape
                .iter()
                .map(|d| d.to_string())
                .collect::<Vec<_>>()
                .join(", ")
        };
        let content = if shape.len() == 1 {
            // 1D shaped array: wrap all elements in a single [...]
            let inner = items
                .iter()
                .map(&render_element)
                .collect::<Vec<_>>()
                .join(", ");
            format!("[{}]", inner)
        } else {
            // Multi-dim: each top-level element is a row
            items
                .iter()
                .map(&render_element)
                .collect::<Vec<_>>()
                .join(", ")
        };
        IN_SHAPED_RAKU.with(|f| f.set(false));
        return format!("Array.new(:shape({}), {})", shape_str, content);
    }
    // A self-referential element is the array itself; `raku_value`'s cycle
    // detector renders it as the `@Array_<ptr>` back-reference, so no special
    // case is needed here.
    let rendered: Vec<_> = items.iter().map(&render_element).collect();
    let count = rendered.len();
    let inner = rendered.join(", ");
    // For a real (`@`-sigil) array, a single Iterable element needs a trailing
    // comma (`[1..5,]`) -- including a lone back-reference, which rakudo
    // renders as `((my @Array_1) = [@Array_1,])`.
    let single_listy =
        count == 1 && kind.is_real_array() && element_needs_trailing_comma(&items[0]);
    raku_array_wrap_counted(&inner, kind, count, single_listy)
}

thread_local! {
    // The arrays a `.raku` walk is inside, each with its back-reference name.
    static SEEN_PTRS: std::cell::RefCell<crate::value::ancestor_stack::AncestorStack<String>> = std::cell::RefCell::new(crate::value::ancestor_stack::AncestorStack::new());
    static ARRAY_CYCLE_FOUND: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Append the `.raku` of `v` to `out`. A nested Array or List appends its
/// elements into the same buffer, so rendering a structure nested d levels
/// deep is O(d) bytes copied, not O(d^2) (#12714).
// Cost: O(t), t = total output length of `v`'s subtree.
fn raku_value_into(v: &Value, out: &mut String) {
    if v.pair_identity().is_some() {
        out.push_str(&raku_value(v));
    } else {
        raku_value_node_into(v, out);
    }
}

/// [`raku_value_node`], appended to `out`: a non-lazy Array renders in place,
/// every other value through `raku_value_node`.
// Cost: O(t), t = total output length of `v`'s subtree.
fn raku_value_node_into(v: &Value, out: &mut String) {
    if let Some(rendered) = raku_raw_repr(v) {
        out.push_str(&rendered);
        return;
    }
    // #11217: stop descending when the native stack runs low.
    if let Some(rendered) =
        crate::value::render_guard::render_on_fresh_segment(|| raku_value_node(v))
    {
        out.push_str(&rendered);
        return;
    }
    let ValueView::Array(items, kind) = v.view() else {
        out.push_str(&raku_value_node(v));
        return;
    };
    if kind == crate::value::ArrayKind::Lazy && !items.lazy_tail_done() {
        out.push_str("[...]");
        return;
    }
    let ptr = crate::gc::Gc::as_ptr(&items) as usize;
    let var_name = format!("@Array_{}", ptr);
    // Check for cycle
    if let Some(name) = SEEN_PTRS.with(|seen| seen.borrow().get(ptr).cloned()) {
        ARRAY_CYCLE_FOUND.with(|f| f.set(true));
        out.push_str(&name);
        return;
    }
    let is_top = SEEN_PTRS.with(|seen| seen.borrow().is_empty());
    SEEN_PTRS.with(|seen| seen.borrow_mut().push(ptr, var_name.clone()));
    if is_top {
        ARRAY_CYCLE_FOUND.with(|f| f.set(false));
    }
    let start = out.len();
    // A hole renders as the container's `is default(...)` value, not the
    // `Any` marker the slot holds (`items_with_default`).
    raku_value_array_into(&items.items_with_default(kind), kind, v, out);
    let had_cycle = ARRAY_CYCLE_FOUND.with(|f| f.get());
    SEEN_PTRS.with(|seen| {
        seen.borrow_mut().pop(ptr);
    });
    if is_top && had_cycle {
        out.insert_str(start, &format!("((my {}) = ", var_name));
        out.push(')');
    }
}

/// [`raku_value_array`], appended to `out`. The brackets and the trailing
/// comma depend only on the kind and the element count, so the elements are
/// rendered straight into `out` between them.
// Cost: O(t), t = total output length of the elements' subtrees.
fn raku_value_array_into(items: &[Value], kind: ArrayKind, v: &Value, out: &mut String) {
    if kind == ArrayKind::Shaped || crate::value::shaped_array::jagged_array_shape(v).is_some() {
        out.push_str(&raku_value_array(items, kind, v));
        return;
    }
    let count = items.len();
    let single_listy =
        count == 1 && kind.is_real_array() && element_needs_trailing_comma(&items[0]);
    let array_comma = if single_listy { "," } else { "" };
    let list_comma = if count == 1 { "," } else { "" };
    let (open, close) = match kind {
        ArrayKind::List => ("(", ")"),
        ArrayKind::ItemArray => ("$[", "]"),
        ArrayKind::ItemList if count == 0 => {
            out.push_str("$( )");
            return;
        }
        ArrayKind::ItemList => ("$(", ")"),
        _ => ("[", "]"),
    };
    out.push_str(open);
    for (i, item) in items.iter().enumerate() {
        if i > 0 {
            out.push_str(", ");
        }
        if kind.is_real_array() {
            raku_value_as_element_into(item, out);
        } else {
            raku_value_into(item, out);
        }
    }
    out.push_str(match kind {
        ArrayKind::List | ArrayKind::ItemList => list_comma,
        _ => array_comma,
    });
    out.push_str(close);
}

/// [`raku_value_as_element`], appended to `out`.
// Cost: O(t), t = total output length of `v`'s subtree.
fn raku_value_as_element_into(v: &Value, out: &mut String) {
    // An `IterationBuffer` (a storage view, ADR-12700) renders as itself.
    if v.is_iteration_buffer_view() {
        out.push_str(&raku_value(v));
        return;
    }
    match v.view() {
        ValueView::Array(items, kind) => {
            let decontainerized = match kind {
                ArrayKind::ItemArray => ArrayKind::Array,
                ArrayKind::ItemList => ArrayKind::List,
                other => other,
            };
            raku_value_into(&Value::array_with_kind(items.clone(), decontainerized), out);
        }
        ValueView::ContainerRef(cell) => raku_value_as_element_into(&cell.load(), out),
        _ => out.push_str(&raku_value_as_element(v)),
    }
}

// Cycle detection for a recursive HASH structure, shared by this module's
// `raku_value` and the interpreter-side `dispatch_constrained_hash_raku` (which
// renders a *typed* hash, because that needs method dispatch for its values).
// Both walks have to see the same "currently rendering" stack, or a cycle that
// crosses from one to the other recurses forever.
thread_local! {
    static SEEN_HASH_PTRS: std::cell::RefCell<crate::value::ancestor_stack::AncestorStack<String>> = std::cell::RefCell::new(crate::value::ancestor_stack::AncestorStack::new());
    static HASH_CYCLE_FOUND: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// The name rakudo gives a hash node a `.raku` walk loops back to.
pub(crate) fn hash_cycle_var_name(ptr: usize) -> String {
    // Rakudo names the looping node after its *type*: `%Hash_<addr>`
    // (matching `@Array_<addr>`), so `.raku` round-trips.
    format!("%Hash_{}", ptr)
}

/// Push `ptr` onto the in-progress hash walk. `Err(name)` when the node is
/// already being rendered further up — the caller must emit `name` and stop.
/// `Ok(is_top)` says whether this is the outermost hash of the walk, i.e. the
/// node that carries the `((my %Hash_x) = ...)` preamble.
pub(crate) fn hash_cycle_enter(ptr: usize) -> Result<bool, String> {
    let seen = SEEN_HASH_PTRS.with(|seen| seen.borrow().get(ptr).cloned());
    if let Some(name) = seen {
        HASH_CYCLE_FOUND.with(|f| f.set(true));
        return Err(name);
    }
    let is_top = SEEN_HASH_PTRS.with(|seen| seen.borrow().is_empty());
    SEEN_HASH_PTRS.with(|seen| seen.borrow_mut().push(ptr, hash_cycle_var_name(ptr)));
    if is_top {
        HASH_CYCLE_FOUND.with(|f| f.set(false));
    }
    Ok(is_top)
}

/// Pop `ptr`, reporting whether a cycle was found while it was on the stack.
pub(crate) fn hash_cycle_exit(ptr: usize) -> bool {
    let had_cycle = HASH_CYCLE_FOUND.with(|f| f.get());
    SEEN_HASH_PTRS.with(|seen| {
        seen.borrow_mut().pop(ptr);
    });
    had_cycle
}

/// Cost: O(t), t = total output length for the whole structure (elements are
/// rendered and joined once; the cycle guard is a stack of ancestor depth).
/// The `.raku` of an `ObjAt` / `ValueObjAt` (or a role mixin over one):
/// `ValueObjAt.new("Int|42")`. A role-mixed one names its roles inside
/// `+{...}`, and an anonymous role is `<anon|N>`, not its internal key.
// Cost: O(n), n = length of the WHICH text and class name.
pub(crate) fn objat_raku(class_name: &str, which: Option<String>) -> String {
    format!(
        "{}.new(\"{}\")",
        crate::value::user_facing_type_name(class_name),
        which.unwrap_or_default()
    )
}

pub fn raku_value(v: &Value) -> String {
    // `$a = 1 => $a` keeps `$a`'s container as the Pair's value, so a Pair can
    // be its own ancestor: the node the walk loops back to is named
    // `Pair_<id>` and carries a `(my \Pair_<id> = ...)` binding.
    thread_local! {
        static PAIR_ANCESTORS: std::cell::RefCell<Vec<(usize, bool)>> = const { std::cell::RefCell::new(Vec::new()) };
    }
    let Some(ptr) = v.pair_identity() else {
        return raku_value_node(v);
    };
    let cycle = PAIR_ANCESTORS.with(|seen| {
        let mut s = seen.borrow_mut();
        if let Some(entry) = s.iter_mut().rev().find(|(p, _)| *p == ptr) {
            entry.1 = true;
            return true;
        }
        s.push((ptr, false));
        false
    });
    if cycle {
        return format!("Pair_{}", ptr);
    }
    let rendered = raku_value_node(v);
    let looped = PAIR_ANCESTORS.with(|seen| {
        let mut s = seen.borrow_mut();
        s.iter()
            .rposition(|(p, _)| *p == ptr)
            .is_some_and(|pos| s.remove(pos).1)
    });
    if looped {
        format!("(my \\Pair_{} = {})", ptr, rendered)
    } else {
        rendered
    }
}

// Cost: O(t), t = total output length of this node's subtree.
fn raku_value_node(v: &Value) -> String {
    // Cycle detection for recursive data structures: track Arc pointers
    // that we're currently rendering. If we encounter the same pointer
    // again, emit a placeholder instead of recursing infinitely.
    // A leaf the interpreter already rendered for us (see `RAKU_RAW_KEY`).
    if let Some(rendered) = raku_raw_repr(v) {
        return rendered;
    }
    // #11217: stop descending when the native stack runs low.
    if let Some(rendered) =
        crate::value::render_guard::render_on_fresh_segment(|| raku_value_node(v))
    {
        return rendered;
    }
    match v.view() {
        // A `:=`-bound element holds a `ContainerRef` cell; render the held
        // value so a bound element inside a hash/array renders like a plain one
        // (Phase 5 leak hardening).
        // Through `deref_container`, so an itemized holder word (ADR-0079)
        // renders `${...}`/`$[...]` like the itemized value it reads as.
        ValueView::ContainerRef(_) => raku_value(&v.deref_container()),
        ValueView::HashEntryRef { .. } => raku_value(&v.hash_entry_read()),
        ValueView::Array(d, crate::value::ArrayKind::Lazy) if !d.lazy_tail_done() => {
            "[...]".to_string()
        }
        ValueView::Array(..) => {
            let mut out = String::new();
            raku_value_node_into(v, &mut out);
            out
        }
        // A hyper / race sequence renders its configuration, not its
        // elements (#18690).
        ValueView::HyperSeq(items) => {
            crate::value::hyper_config::seq_raku(true, items.hyper_config())
        }
        ValueView::RaceSeq(items) => {
            crate::value::hyper_config::seq_raku(false, items.hyper_config())
        }
        ValueView::Seq(items) => {
            // ADR-0038 S2: a `SeqView::List` handle (what `.cache` on a
            // not-yet-reified Seq returns) is a `List` to Raku, so it renders as
            // one — `(1, 2, 3)`, never `(1, 2, 3).Seq`.
            if let Some(as_list) = Value::seq_list_view_as_list(v) {
                return raku_value(&as_list);
            }
            // A consumed Seq is represented as Seq.new() so that EVALing it
            // produces a pre-consumed Seq (matching Raku's behavior). Verified
            // against raku: `.raku` on an already-taken Seq shows this
            // placeholder rather than throwing `X::Seq::Consumed` — unlike
            // `.Str`/`.gist`, which do throw (docs/adr/0034).
            if items.is_consumed() {
                return "Seq.new()".to_string();
            }
            let inner = items.iter().map(raku_value).collect::<Vec<_>>().join(", ");
            let rendered = if items.len() == 1 {
                format!("({},).Seq", inner)
            } else {
                format!("({}).Seq", inner)
            };
            // A `Seq` read out of a `$` container renders the container too —
            // rakudo's `Seq.raku` checks `nqp::iscont(SELF)`, so `my $s =
            // (1, 2).Seq` shows `$((1, 2).Seq)` while a `:=`-bound one does not.
            if items.view() == crate::value::SeqView::ItemSeq {
                format!("$({})", rendered)
            } else {
                rendered
            }
        }
        ValueView::Slip(items) => {
            // The empty slip is `Empty`, with no container shown even when a
            // `$` holds one (`my $e = slip(); $e.raku` is `Empty`).
            if items.is_empty() {
                return "Empty".to_string();
            }
            let inner = items.iter().map(raku_value).collect::<Vec<_>>().join(", ");
            // A one-element slip keeps the list's trailing comma: `slip(3,)`.
            let rendered = if items.len() == 1 {
                format!("slip({},)", inner)
            } else {
                format!("slip({})", inner)
            };
            // A Slip read out of a `$` container renders the container too,
            // exactly as the `Seq` arm above does from its `ItemSeq` tag:
            // `my $x = slip(5, 6)` shows `$(slip(5, 6))` while a `:=`-bound or
            // bare one does not. The flag is the `Kind::SlipItemized` tag, so
            // it is invisible to every non-renderer consumer of the Slip.
            if v.slip_is_itemized() {
                format!("$({})", rendered)
            } else {
                rendered
            }
        }
        ValueView::Str(s) => escape_raku_str(&s),
        ValueView::Int(i) => i.to_string(),
        ValueView::Promise(p) => promise_raku_repr(&p.status()),
        // A Channel's only repr is the bare constructor (Rakudo shows no
        // attributes); its string value (`Channel`) reads as a type object.
        ValueView::Channel(_) => "Channel.new".to_string(),
        ValueView::Rat(n, d) => {
            if d == 0 {
                // A Rat retains its exact zero-denominator spelling in `.raku`.
                // This matters when the Rat is nested in an allomorph or collection,
                // where rendering cannot use the direct Rat method dispatch.
                format!("<{}/0>", n)
            } else if n % d == 0 {
                format!("{}.0", n / d)
            } else {
                // Non-integer rat: a terminating decimal reads as one, exactly
                // (an `f64` quotient would round past 15 significant digits).
                let mut dd = d.abs();
                while dd % 2 == 0 {
                    dd /= 2;
                }
                while dd % 5 == 0 {
                    dd /= 5;
                }
                if dd == 1 {
                    format_bigrat_decimal_exact(
                        &num_bigint::BigInt::from(n),
                        &num_bigint::BigInt::from(d),
                    )
                } else {
                    format!("<{}/{}>", n, d)
                }
            }
        }
        ValueView::BigRat(n, d) => {
            if d == &num_bigint::BigInt::from(0) {
                format!("<{}/0>", n)
            } else if (n % d) == num_bigint::BigInt::from(0) {
                format!("{}.0", n / d)
            } else {
                // A denominator past uint64 gets the fraction form
                // (roast S32-num/rat.t: 0.9999999999999999999999), one that
                // still fits it prints as the decimal when it terminates
                // (rakudo: `(1/2**63).raku` is the decimal).
                use num_traits::ToPrimitive;
                if d.abs().to_u64().is_none() {
                    return format!("<{}/{}>", n, d);
                }
                // Check if denominator is a power of 2 and 5 (terminating decimal)
                let mut dd = d.abs();
                while (&dd % 2u8) == num_bigint::BigInt::from(0) {
                    dd /= 2u8;
                }
                while (&dd % 5u8) == num_bigint::BigInt::from(0) {
                    dd /= 5u8;
                }
                if dd == num_bigint::BigInt::from(1u8) {
                    // Terminating decimal: compute exact representation using BigInt
                    format_bigrat_decimal_exact(n, d)
                } else {
                    format!("<{}/{}>", n, d)
                }
            }
        }
        ValueView::FatRat(n, d) => format!("FatRat.new({}, {})", n, d),
        ValueView::Bool(b) => if b { "Bool::True" } else { "Bool::False" }.to_string(),
        ValueView::Num(f) => {
            if f.is_nan() {
                "NaN".to_string()
            } else if f.is_infinite() {
                if f > 0.0 {
                    "Inf".to_string()
                } else {
                    "-Inf".to_string()
                }
            } else {
                // Num.raku must include 'e' so it round-trips as Num, not Rat.
                // Use Raku's format: significand + 'e' + exponent.
                format_num_raku(f)
            }
        }
        ValueView::Complex(r, i) => format!("<{}>", crate::value::format_complex(r, i)),
        ValueView::Pair(key, value) => {
            let ident_like = is_adverbial_pair_key(key);
            if ident_like {
                match value.view() {
                    ValueView::Bool(true) => format!(":{}", key),
                    ValueView::Bool(false) => format!(":!{}", key),
                    _ => format!(":{}({})", key, raku_value(value)),
                }
            } else {
                format!(
                    "{} => {}",
                    raku_value(&Value::str(key.clone())),
                    raku_value(value)
                )
            }
        }
        ValueView::ValuePair(key, value) => {
            // A Str enum is a Str value in Pair.raku's key position. Its own
            // `.raku` remains qualified (`Sel::Alpha`), but the Pair uses its
            // string value (`a-val`) for the colonpair/arrow decision.
            let str_key = match key.view() {
                ValueView::Str(key_str) => Some(key_str.to_string()),
                ValueView::Enum {
                    value: crate::value::EnumValue::Str(key_str),
                    ..
                } => Some(key_str.clone()),
                _ => None,
            };
            // An allomorph key (`IntStr`) is a Str too: rakudo's Pair.raku takes
            // the colonpair form when its string is identifier-like
            // (`IntStr.new(2, "k") => 1` is `:k(1)`), and the full `.raku`
            // otherwise (`IntStr.new(2, "2") => 1`).
            if str_key.is_none()
                && let ValueView::Mixin(inner, mixins) = key.view()
                && crate::value::types::allomorph_type_name(inner, mixins).is_some()
                && let Some(key_str) = mixins.get("Str").map(Value::to_string_value)
                && is_adverbial_pair_key(&key_str)
            {
                return match value.view() {
                    ValueView::Bool(true) => format!(":{}", key_str),
                    ValueView::Bool(false) => format!(":!{}", key_str),
                    _ => format!(":{}({})", key_str, raku_value(value)),
                };
            }
            if let Some(key_str) = str_key.as_deref() {
                let ident_like = is_adverbial_pair_key(key_str);
                if ident_like {
                    return match value.view() {
                        ValueView::Bool(true) => format!(":{}", key_str),
                        ValueView::Bool(false) => format!(":!{}", key_str),
                        _ => format!(":{}({})", key_str, raku_value(value)),
                    };
                }
                return format!(
                    "{} => {}",
                    raku_value(&Value::str(key_str.to_string())),
                    raku_value(value)
                );
            }
            let key_repr = if raku_raw_repr(key).is_some() {
                // A pre-rendered leaf (an instance key) is already a complete
                // term: `Foo.new(x => 1) => 1`, no disambiguating parens.
                raku_value(key)
            } else {
                match key.view() {
                    // Non-string keys that would be ambiguous as barewords need parens.
                    // A Bool key is NOT wrapped: `Bool::True` already renders
                    // unambiguously (raku prints `Bool::True => "a"`, not `(...)`).
                    ValueView::Pair(_, _)
                    | ValueView::ValuePair(_, _)
                    | ValueView::Package(_)
                    | ValueView::Nil => {
                        format!("({})", raku_value(key))
                    }
                    _ => raku_value(key),
                }
            };
            format!("{} => {}", key_repr, raku_value(value))
        }
        ValueView::Hash(map) => {
            // A `$`-scalar-itemized hash renders its inner (de-itemized) repr
            // wrapped by the itemization sigil, uniformly across every hash
            // form (`{...}` / typed `(my Int %{Int} = ...)` / `Map.new(...)`):
            // a bracket/paren literal takes the bare `$` (`${...}`, `$[...]`,
            // `$(...)`), anything else is paren-wrapped (`$(Map.new(...))`).
            if v.hash_is_itemized() {
                let base = raku_value(&v.clone().with_hash_itemized(false));
                // A cycle back-reference (`%Hash_<ptr>`) already names the
                // container, so rakudo prints it bare: `:self(%Hash_1)`, never
                // `:self($(%Hash_1))`. Same guard as `itemize_scalar_repr`.
                if base.starts_with(['$', '@', '%']) {
                    return base;
                }
                return if base.starts_with(['{', '[', '(']) {
                    format!("${base}")
                } else {
                    format!("$({base})")
                };
            }
            // An immutable Map renders as `Map.new((:k(v), ...))`.
            if map.declared_type.as_deref() == Some("Map") {
                let mut sorted_keys: Vec<&String> = map.keys().collect();
                sorted_keys.sort();
                let parts: Vec<String> = sorted_keys
                    .iter()
                    .map(|k| {
                        let v = &map[*k];
                        let typed = map.typed_key(k);
                        match typed.view() {
                            ValueView::Str(s) if is_adverbial_pair_key(&s) => {
                                raku_hash_value_repr(&s, v, &raku_value(v))
                            }
                            _ => format!("{} => {}", raku_value(&typed), raku_value(v)),
                        }
                    })
                    .collect();
                return raku_map_new(&parts);
            }
            // Cycle detection for recursive hash structures.
            // When a self-referencing hash is found, produce Raku-style output:
            //   ((my %Hash_<ptr>) = {:a(42), :b(%Hash_<ptr>)})
            let ptr = crate::gc::Gc::as_ptr(&map) as usize;
            let var_name = hash_cycle_var_name(ptr);
            let is_top = match hash_cycle_enter(ptr) {
                Ok(is_top) => is_top,
                Err(name) => return name,
            };
            let mut sorted_keys: Vec<&String> = map.keys().collect();
            sorted_keys.sort();
            let parts: Vec<String> = sorted_keys
                .iter()
                .map(|k| {
                    let v = &map[*k];
                    // Object hashes store `.WHICH` string keys (e.g. `"Int|1"`);
                    // serialize the original typed key. A `Str` typed key keeps
                    // the colon-pair / ident logic; a non-`Str` key (object hash)
                    // uses the general `key => value` form.
                    let typed = map.typed_key(k);
                    let key_str: Option<String> = match typed.view() {
                        ValueView::Str(s) => Some(s.to_string()),
                        _ => None,
                    };
                    let is_ident = key_str.as_deref().is_some_and(is_adverbial_pair_key);
                    if is_ident {
                        let k = key_str.as_deref().unwrap();
                        raku_hash_value_repr(k, v, &raku_value(v))
                    } else {
                        // Non-identifier keys: use "key" => value format
                        format!("{} => {}", object_hash_key_repr(&typed), raku_value(v))
                    }
                })
                .collect();
            let had_cycle = hash_cycle_exit(ptr);
            // A typed hash (`my Int %`, `my Int %{Str}`) renders in the
            // `(my ValueType %{KeyType} = ...)` form rather than a bare `{...}`,
            // so `.raku` round-trips its element/key type. Mirrors the slow-path
            // `dispatch_constrained_hash_raku`; kept here so the native fast path
            // and the itemized wrapper (`$(my Int %)`) stay type-aware without an
            // interpreter round-trip. (`Map` is handled above and returns early.)
            let hash_repr = if map.value_type.is_some() || map.key_type.is_some() {
                // An object hash with no element-type constraint is a
                // `:{...}` literal — rakudo's Hash[Mu,Mu], shown as `my Mu`.
                let value_type = map
                    .value_type
                    .as_deref()
                    .unwrap_or(if map.key_type.is_some() { "Mu" } else { "Any" });
                let value_type = super::type_arg_display_name(value_type);
                let key_suffix = super::shaped_hash::raku_key_suffix(
                    map.key_type.as_deref(),
                    map.declared_type.as_deref(),
                );
                let inner = parts.join(", ");
                if inner.is_empty() {
                    format!("(my {} %{})", value_type, key_suffix)
                } else {
                    format!("(my {} %{} = {})", value_type, key_suffix, inner)
                }
            } else {
                format!("{{{}}}", parts.join(", "))
            };
            if is_top && had_cycle {
                format!("((my {}) = {})", var_name, hash_repr)
            } else {
                hash_repr
            }
        }
        ValueView::Nil => "Nil".to_string(),
        // A Version renders as its `v`-prefixed literal (`v1.2`, `v1.2+`) —
        // `.Str` drops the `v`, `.raku` keeps it.
        ValueView::Version { .. } => version_raku_repr(&v.to_string_value()),
        // An enum value renders qualified (`Order::Less`); without this arm a
        // nested enum fell through to its bare string value (`Less`).
        ValueView::Enum { enum_type, key, .. } => {
            enum_raku_repr(&enum_type.resolve(), &key.resolve())
        }
        // A Uni / normalization form nested in a container keeps its
        // constructor form (`Uni.new(0x0061).NFC`), not its decoded text.
        ValueView::Uni(u) => uni_raku_repr(&u.text(), &u.form),
        // A lexical class/role's type object may carry a mangled storage
        // name (ADR-0047 P1: `Foo\u{0}<decl-id>`) -- `.raku` must show the
        // user-facing bare name.
        ValueView::Package(name) => {
            crate::value::user_facing_type_name(&name.resolve()).into_owned()
        }
        // A parameterized role type object renders as `Cup[EggNog]`.
        ValueView::ParametricRole {
            base_name,
            type_args,
        } => crate::value::parametric_role_display_name(&base_name.resolve(), type_args),
        ValueView::Range(a, b) => {
            format!(
                "{}..{}",
                range_endpoint_display(a),
                range_endpoint_display(b)
            )
        }
        ValueView::RangeExcl(a, b) => {
            if a == 0 {
                format!("^{}", range_endpoint_display(b))
            } else {
                format!(
                    "{}..^{}",
                    range_endpoint_display(a),
                    range_endpoint_display(b)
                )
            }
        }
        ValueView::RangeExclStart(a, b) => {
            format!(
                "{}^..{}",
                range_endpoint_display(a),
                range_endpoint_display(b)
            )
        }
        ValueView::RangeExclBoth(a, b) => {
            format!(
                "{}^..^{}",
                range_endpoint_display(a),
                range_endpoint_display(b)
            )
        }
        ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } => {
            let start_repr = match start.view() {
                ValueView::Whatever | ValueView::HyperWhatever => "-Inf".to_string(),
                _ => raku_value(start),
            };
            let end_repr = match end.view() {
                ValueView::Whatever | ValueView::HyperWhatever => "Inf".to_string(),
                _ => raku_value(end),
            };
            let start_sep = if excl_start { "^.." } else { ".." };
            let end_sep = if excl_end { "^" } else { "" };
            format!("{}{}{}{}", start_repr, start_sep, end_sep, end_repr)
        }
        ValueView::Scalar(inner) => {
            // $(expr) — itemized container. `.raku` shows the itemization sigil
            // shaped to the inner value: a Hash → `${...}`, an Array → `$[...]`,
            // a List/Seq → `$(...)`, and a plain scalar (Int/Str/Range/…) renders
            // unwrapped (itemizing an already-scalar value is a no-op:
            // `$(1).raku` → `1`). This is exactly the hash-value itemization rule.
            itemize_scalar_repr(inner, raku_value(inner))
        }
        ValueView::Capture { positional, named } => {
            let mut parts = Vec::new();
            for v in positional.iter() {
                // Pairs appearing as positional items in a Capture are rendered
                // with quoted key syntax ("key" => value) to distinguish them
                // from named arguments which use colonpair syntax (:key(value)).
                match v.view() {
                    // A pre-rendered leaf is not a Pair, it only wears one.
                    _ if raku_raw_repr(v).is_some() => parts.push(raku_value(v)),
                    ValueView::Pair(k, val) => {
                        parts.push(format!(
                            "{} => {}",
                            raku_value(&Value::str(k.clone())),
                            raku_value(val)
                        ));
                    }
                    ValueView::ValuePair(k, val) => {
                        parts.push(format!("{} => {}", raku_value(k), raku_value(val)));
                    }
                    _ => parts.push(raku_value(v)),
                }
            }
            let mut named_keys: Vec<&String> = named.keys().collect();
            named_keys.sort();
            for k in named_keys {
                let v = &named[k];
                if let ValueView::Bool(true) = v.view() {
                    parts.push(format!(":{}", k));
                } else if let ValueView::Bool(false) = v.view() {
                    parts.push(format!(":!{}", k));
                } else {
                    parts.push(format!(":{}({})", k, raku_value(v)));
                }
            }
            format!("\\({})", parts.join(", "))
        }
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
            setbagmix_raku(v).unwrap_or_else(|| v.to_string_value())
        }
        // An ObjAt / ValueObjAt (from `.WHICH`) renders its `.raku` as the
        // constructor form `ValueObjAt.new("Int|42")`; only `.gist` / `.Str`
        // show the bare WHICH string (`Int|42`, via `to_string_value`).
        // A Match object embedded in a collection renders via its full
        // `Match.new(...)` form, the same as a direct `$/.raku`. Without this,
        // `$/.list.raku` / `$/.caps.raku` / an array holding a Match stringified
        // the Match to its matched text instead.
        ValueView::Instance { id, .. } if id == crate::value::ITERATION_END_ID => {
            "IterationEnd".to_string()
        }
        ValueView::Instance { attributes, .. } if v.is_match_instance() => {
            crate::value::match_helpers::match_raku_repr(&attributes.as_map())
        }
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if attributes.as_map().is_objat_instance(class_name.as_str()) => {
            objat_raku(class_name.as_str(), attributes.as_map().objat_which())
        }
        ValueView::Mixin(inner, mixins) => {
            // An allomorphic value (IntStr/RatStr/NumStr/ComplexStr) renders as
            // `TypeStr.new(<numeric>, "<original string>")` — e.g. `<42>.raku`
            // → `IntStr.new(42, "42")`, `<1e3>.raku` → `NumStr.new(1000e0, "1e3")`
            // (the string half preserves the source literal). The numeric half is
            // the inner value's `.raku`. A non-allomorphic mixin falls back to its
            // inner value's `.raku`.
            if let Some(name) = crate::value::types::allomorph_type_name(inner, mixins) {
                let str_repr = mixins
                    .get("Str")
                    .map(raku_value)
                    .unwrap_or_else(|| "\"\"".to_string());
                format!("{}.new({}, {})", name, raku_value(inner), str_repr)
            } else if let Some(rendered) =
                setbagmix_raku_named(inner, Some(&crate::value::types::what_type_name(v)))
            {
                // A quanthash names its type in its `.raku`, and a `but`-mixed
                // one names the role with it: `Set+{R}.new("a")`. Every other
                // kind renders through its inner value unchanged.
                rendered
            } else {
                raku_value(inner)
            }
        }
        // A Junction renders as its constructor call over its `.raku`-rendered
        // eigenstates (`any(OpCode::A, OpCode::B)`), the same shape the
        // interpreter's own `.raku` builds for a top-level one. Without an arm
        // here a junction nested in another value — a Pair KEY above all, which
        // is exactly what `A|B => 3` makes — fell through to `to_string_value`
        // and came back gisted, so an enum eigenstate lost its qualification.
        ValueView::Junction { kind, values } => {
            let kind_name = match kind {
                crate::value::JunctionKind::Any => "any",
                crate::value::JunctionKind::All => "all",
                crate::value::JunctionKind::One => "one",
                crate::value::JunctionKind::None => "none",
            };
            let elems = values.iter().map(raku_value).collect::<Vec<_>>().join(", ");
            format!("{}({})", kind_name, elems)
        }
        // A WhateverCode (`*+1`) renders as `WhateverCode.new`, including when it
        // appears as an element of an array/list being `.raku`-rendered.
        ValueView::Sub(data) if data.whatever_code_repr().is_some() => {
            data.whatever_code_repr().unwrap_or_default()
        }
        _ => v.to_string_value(),
    }
}

/// Render the `.raku`/`.perl` form of a Set/Bag/Mix (and their mutable `*Hash`
/// variants): `Set.new(1,2,3)`, `("a"=>2,"b"=>1).Bag`, `(:a(1.5)=>1).Mix`.
/// Each element is rendered with its original type (via `typed_key`), not the
/// internal string key. Returns `None` for any other value. Shared by
/// `raku_value` (recursive element rendering) and the `.raku` method dispatch
/// so both render identically.
pub(crate) fn setbagmix_raku(v: &Value) -> Option<String> {
    setbagmix_raku_named(v, None)
}

/// [`setbagmix_raku`] with the type name supplied by the caller, for a
/// `but`-mixed quanthash: the role belongs in the name (`Set+{R}.new("a")`),
/// and only the caller holding the `Mixin` value knows it. A mixed *empty*
/// immutable Set/Bag/Mix also loses the lowercase-coercer short form — raku
/// renders `Set+{R}.new()`, not `set()`, since there is no coercer spelling
/// that carries the role.
pub(crate) fn setbagmix_raku_named(v: &Value, type_override: Option<&str>) -> Option<String> {
    match v.view() {
        // An empty *immutable* Set/Bag/Mix renders via its lowercase coercer
        // (`set()`/`bag()`/`mix()`) in Raku, not the non-empty form. The empty
        // mutable variants keep their non-empty form (`SetHash.new()` /
        // `().BagHash` / `().MixHash`), so only special-case the immutable ones.
        ValueView::Set(s, false) if s.is_empty() && type_override.is_none() => {
            Some("set()".to_string())
        }
        ValueView::Bag(b, false) if b.is_empty() && type_override.is_none() => {
            Some("bag()".to_string())
        }
        ValueView::Mix(m, false) if m.is_empty() && type_override.is_none() => {
            Some("mix()".to_string())
        }
        ValueView::Set(s, mutable) => {
            let type_name = type_override.unwrap_or(if mutable { "SetHash" } else { "Set" });
            let ptr = crate::gc::Gc::as_ptr(&s) as usize;
            let elems = crate::value::with_quanthash_render_guard(ptr, || {
                let mut keys: Vec<&String> = s.iter().collect();
                keys.sort();
                keys.iter()
                    .map(|k| raku_value(&s.typed_key(k)))
                    .collect::<Vec<_>>()
                    .join(",")
            })
            .unwrap_or_else(|| "...".to_string());
            Some(format!("{}.new({})", type_name, elems))
        }
        ValueView::Bag(b, mutable) => {
            let type_name = type_override.unwrap_or(if mutable { "BagHash" } else { "Bag" });
            let ptr = crate::gc::Gc::as_ptr(&b) as usize;
            let pairs = crate::value::with_quanthash_render_guard(ptr, || {
                let mut keys: Vec<(&String, &num_bigint::BigInt)> = b.iter().collect();
                keys.sort_by_key(|(k, _)| (*k).clone());
                keys.iter()
                    .map(|(k, w)| format!("{}=>{}", raku_value(&b.typed_key(k)), w))
                    .collect::<Vec<_>>()
                    .join(",")
            })
            .unwrap_or_else(|| "...".to_string());
            Some(format!("({}).{}", pairs, type_name))
        }
        ValueView::Mix(m, mutable) => {
            let type_name = type_override.unwrap_or(if mutable { "MixHash" } else { "Mix" });
            let ptr = crate::gc::Gc::as_ptr(&m) as usize;
            let pairs = crate::value::with_quanthash_render_guard(ptr, || {
                let mut keys: Vec<(&String, &crate::value::MixWeight)> = m.iter().collect();
                keys.sort_by_key(|(k, _)| (*k).clone());
                keys.iter()
                    .map(|(k, w)| {
                        let w_str = raku_value(&w.to_value());
                        format!("{}=>{}", raku_value(&m.typed_key(k)), w_str)
                    })
                    .collect::<Vec<_>>()
                    .join(",")
            })
            .unwrap_or_else(|| "...".to_string());
            Some(format!("({}).{}", pairs, type_name))
        }
        _ => None,
    }
}

/// Coerce a value to a native integer type (e.g. `.byte()`, `.int8()`, `.uint32()`).
/// Wraps out-of-range values using modular arithmetic.
// Cost: O(n + b), n = chars parsed from a string representation, b = integer bits.
pub(crate) fn native_int_coerce_method(
    target: &Value,
    type_name: &str,
) -> Result<Value, RuntimeError> {
    use num_bigint::BigInt as NumBigInt;
    use num_traits::ToPrimitive;

    let big_val: NumBigInt = match target.view() {
        ValueView::Package(_) if target.isa_check("Int") => {
            return Err(RuntimeError::new(
                "Can only perform big integer operations on concrete objects",
            ));
        }
        ValueView::Int(i) => NumBigInt::from(i),
        ValueView::BigInt(n) => (**n).clone(),
        ValueView::Num(f) => {
            if f.is_nan() || f.is_infinite() {
                return Err(RuntimeError::new(format!(
                    "Cannot coerce {} to {}",
                    f, type_name
                )));
            }
            NumBigInt::from(f as i128)
        }
        ValueView::Str(s) => {
            if let Ok(i) = s.parse::<i128>() {
                NumBigInt::from(i)
            } else if let Ok(f) = s.parse::<f64>() {
                NumBigInt::from(f as i128)
            } else {
                return Err(RuntimeError::new(format!(
                    "Cannot coerce '{}' to {}",
                    *s, type_name
                )));
            }
        }
        ValueView::Bool(b) => NumBigInt::from(if b { 1 } else { 0 }),
        ValueView::Rat(n, d) => {
            if d == 0 {
                return Err(RuntimeError::new("Division by zero in Rat coercion"));
            }
            NumBigInt::from(n / d)
        }
        _ => {
            // `Cool.int8` & co. are `self.Numeric.int8`: a List, Array or Hash
            // numifies to its element count.
            if let Some(count) = match target.view() {
                ValueView::Hash(map) => Some(map.len()),
                _ => target.as_list_items().map(<[Value]>::len),
            } {
                return native_int_coerce_method(&Value::int(count as i64), type_name);
            }
            // Try to coerce through string -> parse
            let s = target.to_string_value();
            if let Ok(i) = s.parse::<i128>() {
                NumBigInt::from(i)
            } else {
                NumBigInt::from(0)
            }
        }
    };

    let wrapped = crate::native_types::wrap_native_int(type_name, &big_val);

    // Convert back to Value
    if let Some(i) = wrapped.to_i64() {
        Ok(Value::int(i))
    } else {
        Ok(Value::bigint(wrapped))
    }
}

/// Format a range endpoint for display, converting i64::MAX to Inf and i64::MIN to -Inf.
fn range_endpoint_display(v: i64) -> String {
    if v == i64::MAX {
        "Inf".to_string()
    } else if v == i64::MIN {
        "-Inf".to_string()
    } else {
        v.to_string()
    }
}
