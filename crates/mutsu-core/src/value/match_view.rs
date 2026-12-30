//! ADR-0016 P5 seam: accessor helpers for the `Match` representation.
//!
//! Every consumer that reads a Raku `Match` object's internals goes through
//! these `Value` methods instead of pattern-matching the `Instance` shape
//! inline. This is the pure-refactor half of P5: once all consumers use the
//! seam, the representation behind it can swap to a dedicated lazy repr
//! (`ValueRepr::Match`) without touching the consumers again. The inventory
//! of sites is `todo/deep/adr0016-p5-match-consumer-inventory.md`.
//!
//! Accessors return owned `Value`s (an `Arc`/`Gc` bump) or plain scalars —
//! never references into the attribute map — so their signatures survive the
//! repr swap.

use super::*;

/// Internal attribute marking a grammar cursor — a Match whose `class_name` is
/// the grammar's own type rather than `Match` (raku: `Grammar` IS a `Match`
/// subclass, so `G.parse(...).^name` is `G`).
///
/// A live cursor keeps the lazy `ValueRepr::Match`, so the tag probe in
/// [`Value::is_match_instance`] answers for it directly. But the post-hoc
/// attribute rebuilds (`match_with_attrs*` for `.made`/`actions`/
/// `capture_alias_map`, the action walk's write-backs) produce plain eager
/// `Instance`s, and for those the class name is no longer the "is a Match"
/// signal.
///
/// The marker is written ONCE, into `MatchNode::materialize_map`, so every
/// eager derivative inherits it by copying the attribute map — no construction
/// site has to know about cursors. It shares the map with the other internal
/// keys (`silent_caps`, `capture_alias_map`, `reduce_time_vars`,
/// `__failed_match__`) and is never exposed through `.hash`/`.list`.
///
/// Its presence is what makes the instance a Match. Its value is `False` on
/// what `Grammar.new` answers, a Match that has matched nothing, and `True` on
/// every other.
pub const CURSOR_MATCH_MARKER: &str = "__grammar_cursor__";

/// [`CURSOR_MATCH_MARKER`] interned once, so asking an instance for it is an
/// integer-keyed probe rather than a string hash per ask (`is_match_instance`
/// runs on every `nqp::getattr`).
pub fn cursor_match_marker() -> crate::symbol::Symbol {
    static MARKER: std::sync::OnceLock<crate::symbol::Symbol> = std::sync::OnceLock::new();
    *MARKER.get_or_init(|| crate::symbol::Symbol::intern(CURSOR_MATCH_MARKER))
}

/// Internal attribute marking the cursor a method called as a rule runs on
/// (`token t { a <b> }` with `method b`): an instance of the grammar whose
/// `orig`, `from` and `pos` say what the calling rule has matched so far.
pub const LIVE_CURSOR_MARKER: &str = "__live_cursor__";

/// Internal attribute holding the callable that produced this cursor —
/// rakudo's `$!regexsub`, which is what `CURSOR_MORE` re-invokes to find the
/// next match (#7931). Written only by the cursor-protocol call path
/// (`regex_cursor`), so an ordinary `~~` Match never carries it; like the
/// other internal keys it is never exposed through `.hash`/`.list`.
pub const CURSOR_REGEXSUB_ATTR: &str = "__cursor_regexsub__";

/// `Any` methods a `Match` answers from its positional list. A `Match` is a
/// `Capture`, and `Any`'s list coercions and iteration methods are all
/// `self.list.<method>`, where `Capture.list` is the positional part (raku:
/// `('ab' ~~ /(.)(.)/).grep(*.so)` is the two sub-Matches, never the whole
/// match or its `.Str`; a grammar match with only named captures lists as
/// `()`, so its `.min` is `Inf`). `Cool.chrs` is `self.list.chrs` too.
/// `.list`/`.elems`/`.keys`/`.values`/`.kv`/`.pairs` are `Capture`'s own
/// rows, `join`/`end`/`serial` are `Any` rows whose handlers read a
/// `Match`'s captures, and `minpairs`/`maxpairs` read `self.pairs` (named
/// captures included), so none of them is in this set. `reduce` and `produce`
/// are not either: to them a `Capture`, being no `Iterable`, is one item.
// Cost: O(1), one string match.
pub fn is_capture_list_method(method: &str) -> bool {
    matches!(
        method,
        "Array"
            | "are"
            | "List"
            | "Slip"
            | "Seq"
            | "flat"
            | "cache"
            | "eager"
            | "deepmap"
            | "duckmap"
            | "nodemap"
            | "reverse"
            | "sort"
            | "unique"
            | "repeated"
            | "squish"
            | "min"
            | "max"
            | "minmax"
            | "combinations"
            | "permutations"
            | "head"
            | "tail"
            | "skip"
            | "pick"
            | "roll"
            | "first"
            | "grep"
            | "map"
            | "iterator"
            | "sum"
            | "rotor"
            | "batch"
            | "collate"
            | "classify"
            | "categorize"
            | "pairup"
            | "invert"
            | "all"
            | "any"
            | "one"
            | "none"
            | "Set"
            | "Bag"
            | "Mix"
            | "SetHash"
            | "BagHash"
            | "MixHash"
            | "chrs"
    )
}

/// Whether [`Value::match_list_receiver`]'s answer for `method` is the call's
/// answer itself: `Any.List` is `self.list` and `Any.Hash` is `self.hash`
/// (a fresh copy of the named captures), so neither is asked again of the
/// list or map (`List.List` would read an unbound capture's hole as `Nil`).
// Cost: O(1).
pub fn match_list_answers_itself(method: &str) -> bool {
    matches!(method, "List" | "Hash")
}

/// The `Str` of a live cursor with these attributes: the text its rule has
/// matched so far; empty for what `Grammar.new` answers, whatever attribute
/// called `str` the grammar declares. `None` for any other instance's.
// Cost: O(1) for any other instance; else O(p), p = the cursor's position.
pub fn live_cursor_text(map: &AttrMap) -> Option<String> {
    if map
        .get(cursor_match_marker())
        .is_some_and(|marker| !marker.truthy())
    {
        return Some(String::new());
    }
    map.get(crate::sym!("__live_cursor__"))?;
    let place = |name: Symbol| match map.get(name).map(Value::view) {
        Some(ValueView::Int(at)) => usize::try_from(at).ok(),
        _ => None,
    };
    let from = place(crate::sym!("from"))?;
    let pos = place(crate::sym!("pos"))?;
    let orig = map.get(crate::sym!("orig"))?.to_string_value();
    Some(
        orig.chars()
            .skip(from)
            .take(pos.saturating_sub(from))
            .collect(),
    )
}

impl Value {
    /// Is this value a `Match` instance (regex match object)? True for both
    /// the lazy repr (`ValueRepr::Match`, checked WITHOUT materializing) and
    /// an eager/rebuilt `Instance("Match")`.
    ///
    /// This is the ONLY correct "is a Match" test — an inline
    /// `class_name == "Match"` is not, because a grammar cursor reports the
    /// grammar's own class (raku: `Grammar` IS a `Match` subclass, so
    /// `G.parse(...).^name` is `G`). Every cursor keeps the lazy repr, so the
    /// tag probe below answers for them without any registry lookup.
    pub fn is_match_instance(&self) -> bool {
        if self.0.as_match_node().is_some() {
            return true;
        }
        // The instance's header and attribute map, without the general view
        // (ADR-22594).
        if !self.0.is_instance() {
            return false;
        }
        self.as_instance().is_some_and(|i| {
            i.class_name == crate::sym!("Match")
                || i.attributes.as_map().contains_key(cursor_match_marker())
        })
    }

    /// Whether this is a grammar's own object rather than the answer of a
    /// match: a cursor a method called as a rule runs on, or what
    /// `Grammar.new` built from no argument of `Match`'s.
    // Cost: O(1).
    pub fn is_bare_cursor(&self) -> bool {
        self.0.as_match_node().is_none()
            && self.0.is_instance()
            && self.as_instance().is_some_and(|i| {
                let map = i.attributes.as_map();
                map.contains_key(crate::sym!("__live_cursor__"))
                    || map
                        .get(cursor_match_marker())
                        .is_some_and(|marker| !marker.truthy())
            })
    }

    /// Is this value an instance mutsu classifies as an exception purely from
    /// the namespace its class name sits in (`Exception`, `X::*`, `CX::*`)?
    ///
    /// mutsu has no complete exception hierarchy to consult, so a great many
    /// sites decide "is this an exception?" from the class name alone. That
    /// test has one systematic false positive: a grammar's Match is typed by
    /// the grammar itself, not by `Match` (rakudo gives
    /// `X::Foo::G.parse($s).^name` as `X::Foo::G`), so a grammar declared
    /// under `X::` — `Crane` declares one inside
    /// `class X::Crane::PathOutOfRange`, to parse the `Range` out of an
    /// `X::OutOfRange` — hands every one of those sites a "class name in the
    /// exception namespace" that is a match object. Its `.Str`/`.gist` then
    /// rendered as `X::Foo::G with no message`, `+$/` numified THAT, and
    /// `$/ ~~ Exception` was `True`.
    ///
    /// Use this instead of spelling the namespace test inline wherever the
    /// value is at hand; the surviving bare-name checks are the ones that
    /// never see a Match (a declared parent, a parsed bareword).
    pub fn instance_is_exception_by_name(&self) -> bool {
        let ValueView::Instance { class_name, .. } = self.view() else {
            return false;
        };
        if self.is_match_instance() {
            return false;
        }
        let cn = class_name.resolve();
        cn == "Exception" || cn.starts_with("X::") || cn.starts_with("CX::")
    }

    /// The class name a Match receiver dispatches under: `"Match"` for a plain
    /// regex match, the grammar's own class for a parse cursor. Callers that
    /// used to hardcode `"Match"` for user-override / native-method lookups
    /// pass this instead, so a grammar's own `method made { ... }` wins over
    /// the native `Match.made` the way raku's MRO makes it.
    pub fn match_dispatch_class(&self) -> &'static str {
        match self.0.as_match_node() {
            Some(node) => node.cursor_class().as_str(),
            None => "Match",
        }
    }

    /// [`Self::match_dispatch_class`] as a symbol: the cursor already holds
    /// its class interned, so a symbol-keyed probe need not look the text up
    /// again.
    // Cost: O(1).
    pub fn match_dispatch_class_sym(&self) -> crate::symbol::Symbol {
        match self.0.as_match_node() {
            Some(node) => node.cursor_class(),
            None => crate::symbol::wk::match_class(),
        }
    }

    /// Read one attribute of a `Match` instance. `None` when `self` is not a
    /// Match or the attribute is absent. The internal funnel every public
    /// accessor below goes through. On an unmaterialized lazy Match, scalar
    /// attributes are answered straight from the capture node.
    fn match_attr(&self, name: &str) -> Option<Value> {
        if let Some(node) = self.0.as_match_node() {
            return node.attr(name);
        }
        if !self.is_match_instance() {
            return None;
        }
        match self.view() {
            ValueView::Instance { attributes, .. } => attributes.as_map().get(name).cloned(),
            _ => None,
        }
    }

    /// The matched text (`.Str`) as a `Value`, usually `Value::Str`.
    // Cost: O(1); O(p) for a live cursor, p = its position.
    pub fn match_str_value(&self) -> Option<Value> {
        if self.0.as_match_node().is_none()
            && let ValueView::Instance { attributes, .. } = self.view()
            && let Some(text) = live_cursor_text(&attributes.as_map())
        {
            return Some(Value::str(text));
        }
        self.match_attr("str")
    }

    /// The match's start offset (`.from`). `None` when not a Match.
    pub fn match_from(&self) -> Option<i64> {
        self.match_attr("from")?.as_int()
    }

    /// The match's end offset (`.to`). `None` when not a Match.
    pub fn match_to(&self) -> Option<i64> {
        self.match_attr("to")?.as_int()
    }

    /// Where the match's cursor ended (`.pos`): `.to`, unless a `)>` marker
    /// put `.to` short of it. `None` when not a Match.
    pub fn match_pos(&self) -> Option<i64> {
        match self.match_attr("pos") {
            Some(pos) => pos.as_int(),
            None => self.match_to(),
        }
    }

    /// The whole subject string the match ran against (`.orig`).
    pub fn match_orig(&self) -> Option<Value> {
        self.match_attr("orig")
    }

    /// The text of the subject the match ran against: `.orig` itself, or what
    /// an object there answered for its `Str` when it was matched, which
    /// the match keeps under `target`.
    // Cost: O(n), n = chars of the subject.
    pub fn match_subject_text(&self) -> Option<String> {
        let orig = self.match_orig()?;
        let kept = if orig.is_instance_value() {
            self.match_attr("target")
        } else {
            None
        };
        Some(kept.unwrap_or(orig).to_string_value())
    }

    /// The subject a still-lazy Match ran against, shared rather than
    /// copied. `None` for an eager `Instance` Match or a non-Match.
    // Cost: O(1).
    pub fn match_target(&self) -> Option<crate::value::regex_caps::MatchTarget> {
        self.0.as_match_node().map(|node| node.target.clone())
    }

    /// `.prematch` (`before`) or `.postmatch` text sliced straight from a
    /// lazy Match's shared subject. `None` for an eager `Instance` Match (or a
    /// non-Match), whose caller falls back to slicing `.orig`.
    // Cost: O(p), p = chars of the prefix/suffix returned; the subject is
    // neither copied nor re-collected.
    pub fn match_side_text(&self, before: bool) -> Option<String> {
        let node = self.0.as_match_node()?;
        let len = node.target.chars().len();
        Some(if before {
            node.target.span_str(0, node.cap.from)
        } else {
            node.target.span_str(node.cap.to, len)
        })
    }

    /// The positional-capture list (`.list`), an array `Value`.
    pub fn match_list(&self) -> Option<Value> {
        self.match_attr("list")
    }

    /// `$m[i]` on a *lazy* Match: slot `i` of its memoized capture list, or
    /// `Nil` past the end. This is what the subscript's general path answers
    /// for a Match (`target.match_list()`, then the element), read from the same
    /// memoized list, so a repeated read hands out the same child value. `None`
    /// for any value that is not a lazy Match.
    // Cost: O(1) once the list is memoized; the first read builds it, O(p),
    // p = the node's positional captures.
    pub fn lazy_match_positional_capture(&self, i: usize) -> Option<Value> {
        let node = self.0.as_match_node()?;
        // The memoized list, shared with the materialization, so this does
        // not force the node.
        Some(match node.positional_list().view() {
            ValueView::Array(items, ..) => items.get(i).cloned().unwrap_or(Value::NIL),
            _ => Value::NIL,
        })
    }

    /// The positional-capture list as `.list` presents it to Raku code.
    ///
    /// The stored `list` attribute renders an unbound interior slot (an
    /// unmatched `(x)?` before a later capture) as `Nil`, which is what the
    /// subscript reads (`$m[0]`, `$0`) answer. Rakudo's capture list is an
    /// nqp list with a *hole* there, and the access modes disagree on it:
    /// `$m.list[0]` is `Nil` (List `AT-POS` on a null) and `:exists` is
    /// False, while iterating the list (`.raku`, `.values`, `.pairs`, a
    /// list assignment) HLL-ises the null to `Mu`. This view keeps both: the
    /// slot holds the `Mu` type object and the embedded `initialized` set
    /// leaves it out, so `ArrayData::hole_at` reports it as a hole and the
    /// element read turns it back into `Nil`. Empty for a non-Match.
    // Cost: O(1) (shared) for a list without an unbound slot; O(p), p =
    // positional captures, to scan it, and to copy it when it has one.
    pub fn match_list_view(&self) -> Value {
        let Some(list) = self.match_list() else {
            return Value::array(Vec::new());
        };
        match list.view() {
            ValueView::Array(items, _) if items.iter().any(Value::is_nil) => {
                Value::capture_list_with_holes(items.to_vec(), false)
            }
            _ => list,
        }
    }

    /// The value a `Match` (or a `Capture`, or a `Backtrace`) answers `method`
    /// on in place of itself, when
    /// Rakudo's candidate for it is `self.list.METHOD` or `self.hash.METHOD`:
    /// its positional captures for [`is_capture_list_method`], its named
    /// captures for `Hash` (`Any.Hash` reads `Capture.hash`). `None` for any
    /// other method or receiver. The caller dispatches `method` on the answer
    /// (ADR-11276 §9.98), after checking that the grammar does not declare
    /// the method itself.
    // Cost: O(1) for a non-Match or another name; O(p) to copy the p
    // positional captures (or one map clone for `Hash`).
    pub fn match_list_receiver(&self, method: &str) -> Option<Value> {
        if let Some(frames) = self.backtrace_list_receiver(method) {
            return Some(frames);
        }
        // A `Capture` is the same `self.list.METHOD` / `self.hash` receiver:
        // its positional and named parts (§9.111).
        if let ValueView::Capture { positional, named } = self.view() {
            if method == "Hash" {
                return Some(Value::hash(named.clone()));
            }
            if !is_capture_list_method(method) {
                return None;
            }
            // Each positional is one element of a QuantHash: `\((1, 2), 3).Set`
            // has two.
            if matches!(
                method,
                "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash"
            ) {
                let items = positional.iter().cloned();
                return Some(Value::real_array(
                    items.map(Value::itemize_for_element_store).collect(),
                ));
            }
            return Some(Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(positional.to_vec())),
                crate::value::ArrayKind::List,
            ));
        }
        if method == "Hash" {
            if !self.is_match_instance() {
                return None;
            }
            return Some(
                self.match_named()
                    .unwrap_or_else(|| Value::hash(crate::value::ValueMap::default())),
            );
        }
        if !is_capture_list_method(method) || !self.is_match_instance() {
            return None;
        }
        Some(self.match_positional_list(method == "Array"))
    }

    /// The frames a `Backtrace` answers `method` on in place of itself, when
    /// Rakudo's candidate for it is `Any`'s `self.list.METHOD` (`elems`,
    /// `List`, `Seq`, `sort`, ...): `Backtrace` declares `list` (its frames)
    /// and inherits the rest from `Any` (ADR-11276 §9.111). `None` for a name
    /// `Backtrace` declares itself (`first`, `map`, `flat`) or any other
    /// receiver, including a user subclass.
    // Cost: O(1) for another receiver or name; O(f) to copy the f frames.
    fn backtrace_list_receiver(&self, method: &str) -> Option<Value> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = self.view()
        else {
            return None;
        };
        if class_name != crate::sym!("Backtrace")
            || matches!(method, "first" | "map" | "flat" | "list" | "Hash")
            || !(is_capture_list_method(method)
                || matches!(
                    method,
                    "elems"
                        | "end"
                        | "keys"
                        | "values"
                        | "kv"
                        | "pairs"
                        | "antipairs"
                        | "invert"
                        | "join"
                        | "Supply"
                ))
        {
            return None;
        }
        let frames = attributes
            .as_map()
            .get("frames")
            .map(crate::value::to_list::value_to_list)
            .unwrap_or_default();
        Some(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(frames)),
            crate::value::ArrayKind::List,
        ))
    }

    /// The positional captures as the list `Any`'s iteration methods walk:
    /// `Capture.list` (see [`Self::match_list_view`] for an unbound slot), so
    /// an `Array` for `.Array` and a `List` otherwise. Empty for a non-Match.
    // Cost: O(p), p = positional captures (copied once).
    pub fn match_positional_list(&self, as_array: bool) -> Value {
        let items = self
            .match_list()
            .as_ref()
            .map(crate::value::to_list::value_to_list)
            .unwrap_or_default();
        Value::capture_list_with_holes(items, as_array)
    }

    /// Build a `List` from positional capture slots, turning each unbound
    /// `Nil` slot into a `Mu` hole that `ArrayData::hole_at` recognises (see
    /// [`Self::match_list_view`]). With `as_array` the result is an `Array`
    /// whose elements are copied out of the list, so a hole becomes a plain
    /// `Mu` element (raku: `my @a = $m.list` is `[Mu, ...]`).
    // Cost: O(p), p = positional captures.
    pub fn capture_list_with_holes(items: Vec<Value>, as_array: bool) -> Value {
        if as_array {
            return Value::real_array(
                items
                    .into_iter()
                    .map(Value::unbound_capture_as_mu)
                    .collect(),
            );
        }
        if !items.iter().any(Value::is_nil) {
            return Value::array(items);
        }
        let initialized = items
            .iter()
            .enumerate()
            .filter(|(_, v)| !v.is_nil())
            .map(|(i, _)| i)
            .collect();
        let items = items
            .into_iter()
            .map(Value::unbound_capture_as_mu)
            .collect();
        let mut data = ArrayData::new(items);
        data.initialized = Some(initialized);
        Value::Array(crate::gc::Gc::new(data), ArrayKind::List)
    }

    /// An unbound positional capture slot (`Nil`) as iteration presents it:
    /// the `Mu` type object (rakudo HLL-ises the nqp-list hole to `Mu`).
    /// Every other slot is returned unchanged.
    pub fn unbound_capture_as_mu(self) -> Value {
        if self.is_nil() {
            Value::package(crate::sym!("Mu"))
        } else {
            self
        }
    }

    /// The named-capture hash (`.hash`), a hash `Value`.
    pub fn match_named(&self) -> Option<Value> {
        self.match_attr("named")
    }

    /// The named capture `key` of a Match -- what `$/<key>` and its sugar
    /// `$<key>` read -- or `Nil` when the match has none of that name.
    ///
    /// Cost: O(1) average, one probe of the named-capture map.
    pub fn match_named_capture(&self, key: &str) -> Value {
        if let Some(v) = self.match_lazy_named_capture(key) {
            return v;
        }
        match self.match_named().as_ref().map(Value::view) {
            Some(ValueView::Hash(named)) => named.get(key).cloned().unwrap_or(Value::NIL),
            _ => Value::NIL,
        }
    }

    /// The public `.hash`/`%($/)` view of named captures is an immutable Map.
    /// Internally captures use a bare-value Hash so the regex and binding paths
    /// can iterate them without exposing container metadata; tag a cloned
    /// result here at the representation boundary.
    pub fn match_named_map(&self) -> Option<Value> {
        let mut named = self.match_named()?;
        named.with_hash_mut(|hash| {
            let data = crate::gc::Gc::make_mut(hash);
            data.declared_type = Some("Map".to_string());
        });
        Some(named)
    }

    /// The callable that produced this cursor (rakudo's `$!regexsub`), or
    /// `None` for any Match that did not come out of a cursor-protocol call.
    pub fn match_cursor_regexsub(&self) -> Option<Value> {
        self.match_attr(CURSOR_REGEXSUB_ATTR)
    }

    /// The `make`-produced value (`.made`/`.ast`).
    pub fn match_ast(&self) -> Option<Value> {
        self.match_attr("ast")
    }

    /// Whether this is a failed `.subparse` Match (defined but falsy).
    pub fn match_is_failed(&self) -> bool {
        self.match_attr("__failed_match__")
            .is_some_and(|v| v.truthy())
    }

    /// The original rule name for grammar action dispatch, set on aliased
    /// captures (`<x=rule>`).
    pub fn match_action_name(&self) -> Option<String> {
        match self.match_attr("action_name")?.view() {
            ValueView::Str(s) => Some(s.to_string()),
            _ => None,
        }
    }

    /// Identity of the capture node behind a still-lazy `Match`: two Match
    /// values that present the SAME stored node compare equal here.
    ///
    /// A non-suppressing alias (`<x=rule>`) files one node under both names,
    /// so `$<x>` and `$<rule>` are the same cursor (raku: `$<x> === $<rule>`).
    /// The grammar action walk uses this to dispatch such a node's action once
    /// per parent instead of once per slot — firing it per slot multiplied
    /// exponentially through nested aliases. `None` once the Match has been
    /// rebuilt into an eager `Instance` (no shared node to compare).
    pub fn match_node_identity(&self) -> Option<usize> {
        self.0
            .as_match_node()
            .map(|node| Arc::as_ptr(&node.cap) as usize)
    }

    /// Whether this Match presents a capture node whose grammar action already
    /// ran (ADR-7576). `false` for an eager Match, which has no shared node.
    // Cost: O(1).
    pub fn match_node_reduced(&self) -> bool {
        self.0
            .as_match_node()
            .is_some_and(|node| node.cap.reduced.get())
    }

    /// Record that this Match's capture node had its grammar action run.
    // Cost: O(1).
    pub fn mark_match_node_reduced(&self) {
        if let Some(node) = self.0.as_match_node() {
            node.cap.reduced.set();
        }
    }

    /// A Match equal to `self` with the given attributes replaced — the
    /// rebuild pattern every post-hoc attribute write (`.made`/`ast`,
    /// `actions`, `capture_alias_map`, `orig`, `named`, `list`) uses.
    /// `None` when `self` is not a Match. The rebuilt Match is a fresh
    /// instance (new identity), same as the inline clone-insert-rebuild
    /// sites this replaces.
    pub fn match_with_attrs(&self, updates: Vec<(&str, Value)>) -> Option<Value> {
        if !self.is_match_instance() {
            return None;
        }
        match self.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } => {
                let attrs = attributes.as_ref().clone();
                for (k, v) in updates {
                    attrs.insert(k.to_string(), v);
                }
                Some(Value::make_instance(class_name, attrs.to_map()))
            }
            _ => None,
        }
    }

    /// `make`: store `made` as this Match's `.made`, in place. In rakudo
    /// `make` writes the one cursor object, so every holder of this Match --
    /// an action that kept its `$/`, a code block that kept `$<num>` in
    /// mid-parse, the finished parse tree -- observes it (#12954). A lazy
    /// Match writes its capture node's shared `.made` cell (without forcing
    /// the materialization) and mirrors it into the memoized attribute map
    /// when one exists; an eager Match writes its attribute map. Returns
    /// whether `self` is a Match.
    // Cost: O(1) expected for the attribute write.
    pub fn set_match_ast_in_place(&self, ast: Value) -> bool {
        if let Some(node) = self.0.as_match_node() {
            node.set_made(ast);
            return true;
        }
        if !self.is_match_instance() {
            return false;
        }
        let ValueView::Instance { attributes, .. } = self.view() else {
            return false;
        };
        attributes.insert("ast", ast);
        true
    }

    /// [`Self::match_with_attrs`], but preserving the instance identity —
    /// `Match.make` writes the updated Match back under the SAME id, because
    /// consumers re-read live objects by `(class, id)` match (see the grammar
    /// action walk). `None` when `self` is not a Match.
    pub fn match_with_attrs_keeping_id(&self, updates: Vec<(&str, Value)>) -> Option<Value> {
        if !self.is_match_instance() {
            return None;
        }
        match self.view() {
            ValueView::Instance {
                class_name,
                attributes,
                id,
            } => {
                let attrs = InstanceAttrs::clone(&attributes);
                for (k, v) in updates {
                    attrs.insert(k.to_string(), v);
                }
                Some(Value::instance_parts(
                    class_name,
                    crate::gc::Gc::new(InstanceAttrs::new(class_name, attrs.to_map(), id, false)),
                    id,
                ))
            }
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn materialized_match_ast_write_reaches_retained_cursor() {
        let cursor = Value::make_instance(crate::sym!("Match"), AttrMap::default());
        let retained = cursor.clone();
        assert!(cursor.set_match_ast_in_place(Value::int(42)));
        assert_eq!(
            retained.match_attr("ast").and_then(|v| v.as_int()),
            Some(42)
        );
    }
}
