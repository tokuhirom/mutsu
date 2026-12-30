//! What a method reads of a lazy receiver: its *pull* (ADR-13891).
//!
//! A `LazyList` is mutsu's representation of a `Seq` (or of a lazy `List` or
//! `Array`) whose iterator has not run to its end. Rakudo has no class for it:
//! its methods are those of the type it reports (`Seq`, `List`, `Array`), and
//! each of them pulls from the iterator as much as it needs. A method row
//! answers a reified receiver; a *pull* is the part of a method that runs on
//! the receiver before it is reified, registered by the owner Rakudo declares
//! the method on, next to the row it leads to:
//!
//! - it answers without reifying the rest (`AT-POS` pulls up to its index,
//!   `cache` keeps the iterator, `gist` of an infinite sequence is `(...)`),
//!   usually by handing the pulled prefix to the method's own row; or
//! - it declines (`None`), and the lazy step reifies the receiver whole when
//!   the method needs every element ([`reification`]).
//!
//! The lazy step finds the pull by walking the owners of the type the receiver
//! reports, most-derived first, so a lazy `@`-array's `AT-POS` is `Array`'s and
//! a lazy `Seq`'s is `Seq`'s. `pulls_are_declared_by_rakudo` checks every
//! pull's owner.

use crate::runtime::Interpreter;
use crate::value::{LazyList, RuntimeError, Value};

/// A pull: the interpreter, the receiver, the receiver's list, the call's
/// arguments. `None` declines.
pub(crate) type PullFn =
    fn(&mut Interpreter, &Value, &LazyList, &[Value]) -> Option<Result<Value, RuntimeError>>;

/// One method's pull on one owner.
pub(crate) struct LazyPull {
    /// The type Rakudo declares the method on.
    pub(crate) owner: &'static str,
    pub(crate) name: &'static str,
    pub(crate) pull: PullFn,
}

macro_rules! pulls {
    ($($owner:literal . $name:literal => $pull:path),* $(,)?) => {
        &[$(LazyPull { owner: $owner, name: $name, pull: $pull }),*]
    };
}

/// Every pull, in no particular order: the walk asks each owner in turn.
pub(crate) static PULLS: &[LazyPull] = pulls![
    "Seq"."AT-POS" => at_pos,
    "Seq"."EXISTS-POS" => exists_pos,
    "List"."AT-POS" => at_pos,
    "List"."EXISTS-POS" => exists_pos,
    "Array"."AT-POS" => at_pos,
    "Array"."default" => default,
    "Array"."of" => of,
    "Seq"."hyper" => super::lazy_pull_hyper::hyper,
    "Seq"."race" => super::lazy_pull_hyper::race,
    "List"."hyper" => super::lazy_pull_hyper::hyper,
    "List"."race" => super::lazy_pull_hyper::race,
    "HyperSeq"."configuration" => super::lazy_pull_hyper::hyper_configuration,
    "HyperSeq"."is-lazy" => super::lazy_pull_hyper::hyper_is_lazy,
    "RaceSeq"."configuration" => super::lazy_pull_hyper::hyper_configuration,
    "RaceSeq"."is-lazy" => super::lazy_pull_hyper::hyper_is_lazy,
    "Seq"."Bool" => super::lazy_pull_truth::bool,
    "List"."Bool" => super::lazy_pull_truth::bool,
    "Mu"."so" => super::lazy_pull_truth::bool,
    "Mu"."not" => super::lazy_pull_truth::not,
    "Seq"."cache" => cache,
    "Any"."cache" => cache,
    "Seq"."gist" => gist,
    "Seq"."Str" => str,
    "Seq"."raku" => raku,
    "List"."gist" => gist,
    "List"."Str" => str,
    "List"."raku" => raku,
    "Array"."raku" => raku,
    "Seq"."join" => join,
    "List"."join" => join,
    "Mu"."item" => item,
    "Mu"."Stringy" => stringy,
    "Any"."values" => values,
    "Any"."list" => list_context,
    "Any"."List" => list_context,
    "Any"."Seq" => seq,
    "Any"."first" => first,
    "Any"."sum" => super::lazy_refusal::sum,
    "Any"."reverse" => super::lazy_refusal::reverse,
    "Any"."pick" => super::lazy_refusal::pick,
    "Any"."roll" => super::lazy_refusal::roll,
    "Any"."elems" => super::lazy_refusal::elems,
    "Any"."end" => super::lazy_refusal::end,
    "Seq"."Numeric" => super::lazy_refusal::elems,
    "Seq"."Int" => super::lazy_refusal::elems,
    "Mu"."Numeric" => super::lazy_refusal::elems,
    "Mu"."Int" => super::lazy_refusal::elems,
    "Any"."tail" => super::lazy_refusal::tail,
    "Any"."pairup" => super::lazy_pull_whole::pairup,
    "Any"."minpairs" => super::lazy_pull_whole::minpairs,
    "Any"."maxpairs" => super::lazy_pull_whole::maxpairs,
    "Any"."slice" => super::lazy_pull_whole::slice,
    "Any"."invert" => super::lazy_pull_whole::invert,
    "Any"."collate" => super::lazy_pull_whole::collate,
    "Any"."fmt" => super::lazy_pull_whole::fmt,
    "Seq"."rotate" => super::lazy_pull_whole::rotate,
    "List"."rotate" => super::lazy_pull_whole::rotate,
];

/// How a whole-receiver force treats writes to the caller's environment.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum ReifyEnv {
    Restore,
    Preserve,
}

/// The methods that reify a lazy receiver whole before they run, when no
/// pull answered: the lazy step's step 2 and the VM's forcing lanes
/// (`lazy_lane_reification`) read this one table.
///
/// It is a table, not "every method the reported type has a row for": on an
/// infinite sequence Rakudo answers `Bool`, `is-lazy` and `lazy` without
/// reifying, and an unlisted name goes on to the rows unchanged. Audited on
/// `(1..*).map(*+0)` against Rakudo (ADR-13891 §3, 2026-10-19):
///
/// - stay lazy, and are answered before this table: `.list`, `.List`,
///   `.Array`, `.Seq`, `.values`, `.cache` (laziness-preserving coercions),
///   `.flat`, `.unique`, `.repeated`, `.squish`, `.skip`, `.rotor`,
///   `.batch`, `.produce` (the streaming adaptors), `.kv`, `.pairs`,
///   `.antipairs`, `.keys` (the index pipes), `.first`, `.head` (pull a
///   prefix);
/// - throw `X::Cannot::Lazy` from the force (a `Failure` in Rakudo for
///   `elems`, `end`, `Numeric`, `Int`, `sum`, `reverse`, `pick`, `roll`):
///   the counting, ordering and sampling methods;
/// - throw `X::Cannot::Lazy` from the force as well, and fold a sequence
///   that ends: the QuantHash and Hash coercions (`Set`, `Bag`, `Mix`, their
///   `*Hash` forms, `hash`, `Hash`, `Map`) and `Slip` -- a finite
///   `.map`/`.grep` over a `Seq.new($iterator)` is a `LazyList` the pure
///   coercions would otherwise take for one element;
/// - `hyper` and `race` are pulls (they keep an unbounded sequence lazy,
///   marked `HyperSeq`/`RaceSeq`); only a sequence that ends reifies here,
///   into the settled `HyperSeq`;
/// - `rotate`, `collate` and `Capture` need every element too; `fmt` of a lazy
///   list, and `pairup`, `slice`, `minpairs` and `maxpairs`, which read a
///   lazy list that ends, are pulls (`lazy_pull_whole`);
/// - `item` is not here: it itemizes the receiver as it is (its pull);
/// - the junction constructors (`any`, `all`, `one`, `none`) read every
///   element: a finite `.keys`/`.map` over a gather is forced first, or the
///   junction held only the reified prefix (#22276). Rakudo never finishes
///   one over an infinite sequence; the force throws `X::Cannot::Lazy`.
// Cost: O(n), n = names in the table.
pub(crate) fn reification(method: &str) -> Option<ReifyEnv> {
    match method {
        "elems" | "hyper" | "race" => Some(ReifyEnv::Preserve),
        "list" | "Array" | "Numeric" | "Int" | "end" | "first" | "grep" | "map" | "sort"
        | "reverse" | "join" | "head" | "tail" | "min" | "max" | "minmax" | "sum" | "flat"
        | "unique" | "repeated" | "squish" | "classify" | "categorize" | "produce" | "skip"
        | "rotor" | "batch" | "reduce" | "Supply" | "combinations" | "permutations" | "values"
        | "List" | "Str" | "Stringy" | "gist" | "raku" | "Seq" | "cache" | "pick" | "roll"
        | "keys" | "kv" | "pairs" | "antipairs" | "sink" | "Set" | "SetHash" | "Bag"
        | "BagHash" | "Mix" | "MixHash" | "hash" | "Hash" | "Map" | "Slip" | "any" | "all"
        | "one" | "none" | "rotate" | "collate" | "Capture" | "fmt" => Some(ReifyEnv::Restore),
        _ => None,
    }
}

/// The owners a lazy receiver's methods are looked up on: the MRO of the type
/// it reports.
// Cost: O(1).
pub(super) fn owners_of(target: &Value) -> &'static [&'static str] {
    const fn mro(name: &str) -> &'static [&'static str] {
        match crate::builtin_types::catalog::builtin_type_mro_strs(name) {
            Some(mro) => mro,
            None => panic!("a lazy receiver reports a catalogued type"),
        }
    }
    const SEQ: &[&str] = mro("Seq");
    const LIST: &[&str] = mro("List");
    const ARRAY: &[&str] = mro("Array");
    const HYPER: &[&str] = mro("HyperSeq");
    const RACE: &[&str] = mro("RaceSeq");
    match crate::value::type_name::value_type_name(target) {
        "Array" => ARRAY,
        "List" => LIST,
        "HyperSeq" => HYPER,
        "RaceSeq" => RACE,
        _ => SEQ,
    }
}

/// The pull `method` has on the lazy receiver `target`, if any: the first one
/// its reported type's MRO reaches.
// Cost: O(o * p), o = owners in the MRO (at most 5), p = registered pulls.
pub(crate) fn pull_of(target: &Value, method: &str) -> Option<PullFn> {
    let owners = owners_of(target);
    owners
        .iter()
        .find_map(|&owner| {
            PULLS
                .iter()
                .find(|entry| entry.owner == owner && entry.name == method)
                .map(|entry| entry.pull)
        })
        .or_else(|| {
            (reads_number(method) && owners.contains(&"Cool"))
                .then_some(super::lazy_refusal::elems as PullFn)
        })
}

/// Whether `method` is one of `Cool` that works on the receiver's
/// `.Numeric`, which for a list is its `.elems`.
// Cost: O(1), a match on the name.
fn reads_number(method: &str) -> bool {
    matches!(
        method,
        "abs"
            | "acos"
            | "acosec"
            | "acosech"
            | "acosh"
            | "acotan"
            | "acotanh"
            | "asec"
            | "asech"
            | "asin"
            | "asinh"
            | "atan"
            | "atanh"
            | "ceiling"
            | "chr"
            | "cis"
            | "conj"
            | "cos"
            | "cosec"
            | "cosech"
            | "cosh"
            | "cotan"
            | "cotanh"
            | "exp"
            | "floor"
            | "is-prime"
            | "log"
            | "log10"
            | "log2"
            | "rand"
            | "round"
            | "sec"
            | "sech"
            | "sign"
            | "sin"
            | "sinh"
            | "sqrt"
            | "tan"
            | "tanh"
            | "truncate"
    )
}

/// `AT-POS($i)` / `EXISTS-POS($i)`: the `postcircumfix:<[ ]>` protocol that
/// `$l[$i]` compiles to (`Language/subscripts.rakudoc`), so it pulls only as
/// many elements as the index needs, as the subscript does (#8521), and hands
/// them to the method's own row.
// Cost: O(i) pulled elements, i = the index's bound, plus the row's.
fn index(
    interp: &mut Interpreter,
    method: &str,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    let [index] = args else {
        return None;
    };
    if matches!(index.view(), crate::value::ValueView::Num(at) if !at.is_finite()) {
        let class = Value::package(crate::sym!("Seq"));
        return super::index_arg::no_position(&class, index).map(Ok);
    }
    Some(
        interp
            .force_lazy_list_for_index(list, index)
            .and_then(|prefix| {
                interp.call_method_with_values(Value::array(prefix), method, args.to_vec())
            }),
    )
}

// Cost: as [`index`].
fn at_pos(
    interp: &mut Interpreter,
    _target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    index(interp, "AT-POS", list, args)
}

// Cost: as [`index`]; O(1) for a negative index.
fn exists_pos(
    interp: &mut Interpreter,
    _target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    // A negative index never exists: `List.EXISTS-POS(Int:D $pos)` checks
    // `$pos >= 0` first, so an infinite list is not reified for it (#14039).
    if let [index] = args
        && let crate::value::ValueView::Int(n) = index.view()
        && n < 0
    {
        return Some(Ok(Value::FALSE));
    }
    index(interp, "EXISTS-POS", list, args)
}

/// The container descriptor a lazy `Array` receiver answers `default` and
/// `of` from: the `ArrayData` of an `Array` with a lazy tail (ADR-19760 §6).
/// `None` for a receiver that is not an `Array`.
// Cost: O(1) plus the clone of the default value.
fn array_descriptor(target: &Value) -> Option<(Option<Value>, Option<String>)> {
    target.with_array_inplace(|data, _| (data.default.as_deref().cloned(), data.value_type.clone()))
}

/// `Array.default` of a lazy `@` array: its container descriptor
/// (`is default(...)`, else the element type, else `Any`), as an eager array
/// answers it (#14101).
// Cost: O(1).
fn default(
    _interp: &mut Interpreter,
    target: &Value,
    _list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    let (default, value_type) = array_descriptor(target)?;
    Some(Ok(default
        .map(Value::deitemize_element)
        .or_else(|| value_type.map(|t| Value::package(crate::symbol::Symbol::intern(&t))))
        .unwrap_or_else(|| Value::package(crate::symbol::wk::any()))))
}

/// `Array.of` of a lazy `@` array: its element type, `Mu` when untyped.
// Cost: O(1).
fn of(
    _interp: &mut Interpreter,
    target: &Value,
    _list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    let (_, value_type) = array_descriptor(target)?;
    Some(Ok(Value::package(crate::symbol::Symbol::intern(
        value_type.as_deref().unwrap_or("Mu"),
    ))))
}

/// Whether the receiver `target` is itself a lazy `List`, not one in a `$`.
// Cost: O(1).
fn is_plain_list(target: &Value, list: &LazyList) -> bool {
    matches!(target.view(), crate::value::ValueView::LazyList(_))
        && list.in_list_context()
        && list.is_lazy_now()
        && !list.is_itemized()
}

/// `cache`: Rakudo's `.cache` caches elements as they are pulled, it does not
/// reify the list. A `LazyList` already keeps what it pulled, so the answer is
/// a `List` view over the same iterator; a later `$l[2,3]` sees what the
/// iterator yields then (a cat handle's `.nl-in` changed mid-iteration).
// Cost: O(1).
fn cache(
    _interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    if is_plain_list(target, list) || matches!(target.view(), crate::value::ValueView::Array(..)) {
        return Some(Ok(target.clone()));
    }
    list.cache_lazy_view().map(Ok)
}

/// `gist`/`Str`/`raku` of a list that may be infinite: rendering it would
/// reify it, so Rakudo prints a placeholder (`(...)` and `[...]` for
/// `gist`/`raku`, `...` for `Str`), and `Seq.raku` of a bare lazy `Seq`
/// renders a bounded prefix (`(1, 2, 3...).lazy.Seq`). A list that will end
/// (an eager `gather`, a cat handle's lines) declines, and is reified.
// Cost: O(1) for a placeholder; `lazy_seq_raku`'s bounded prefix otherwise.
fn render(
    interp: &mut Interpreter,
    method: &str,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() || !list.renders_lazy_now() {
        return None;
    }
    // An `Array` receiver (one with a lazy tail, read through its view)
    // renders as the array it is: `[...]` (ADR-19760 §6).
    let array = matches!(target.view(), crate::value::ValueView::Array(..));
    if method == "raku" && !array && Interpreter::lazy_seq_raku_applies(list) {
        return Some(interp.lazy_seq_raku(list).map(Value::str));
    }
    Some(Ok(Value::str(crate::value::lazy_list_placeholder(
        method, array,
    ))))
}

// Cost: as [`render`].
fn gist(
    interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    render(interp, "gist", target, list, args)
}

// Cost: as [`render`].
fn str(
    interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    render(interp, "Str", target, list, args)
}

// Cost: as [`render`].
fn stringy(
    interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    render(interp, "Stringy", target, list, args)
}

// Cost: as [`render`].
fn raku(
    interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    render(interp, "raku", target, list, args)
}

/// `join`: a list that may be infinite joins as `...` without being pulled
/// (Rakudo's `Seq.join` of a lazy iterator); one that will end declines, and is
/// reified.
// Cost: O(1).
fn join(
    _interp: &mut Interpreter,
    target: &Value,
    _list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    (args.len() <= 1 && crate::builtins::is_join_lazy(target)).then(|| Ok(Value::str_from("...")))
}

/// `item`: Rakudo's `Mu.item` puts the receiver in a `$` container as it is;
/// it reads no element, so an infinite sequence itemizes too.
// Cost: O(1).
fn item(
    _interp: &mut Interpreter,
    target: &Value,
    _list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    args.is_empty().then(|| Ok(target.clone().item()))
}

/// `list`/`List` of a live `gather`: the same sequence, reporting `List`, so
/// it stays pullable one `take` at a time (a `for` over it sees the elements
/// already taken before a later `die`), and a later reify renders a `List`
/// rather than a `Seq`. A lazy `List` is its own `.list`. Any other lazy
/// receiver declines.
// Cost: O(1).
fn list_context(
    _interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    if args.is_empty() && is_plain_list(target, list) {
        return Some(Ok(target.clone()));
    }
    (args.is_empty() && list.coroutine.is_some()).then(|| {
        Ok(Value::lazy_list(crate::gc::Gc::new(
            list.with_list_context(),
        )))
    })
}

/// `Seq` of a lazy receiver, kept lazy: a lazy `Seq` is its own `.Seq`, and a
/// lazy `List` or `Array` answers a lazy `Seq` of its elements (`(1, 2,
/// 3).lazy.Seq` and `my @l = 1..*; @l.Seq` alike). The structural
/// coercion would read only the elements an array has already pulled, and
/// answer `()` for an unread one. A receiver that is not lazy declines.
// Cost: O(1); O(c) to clone a lazy `List`, c = elements it cached.
fn seq(
    _interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    if list.is_genuinely_lazy() {
        // `target` may be the lazily tailed `Array` that `list` is a view of.
        let is_the_seq = matches!(target.view(), crate::value::ValueView::LazyList(_))
            && !list.in_list_context()
            && !list.is_itemized();
        return Some(Ok(if is_the_seq {
            target.clone()
        } else {
            Value::lazy_list(crate::gc::Gc::new(list.with_seq_context()))
        }));
    }
    crate::builtins::seq_coerce::to_seq_structural(target).map(Ok)
}

/// `first`: pull until an element matches, instead of reifying a sequence
/// that may be infinite (`Interpreter::try_lazy_gather_first`). A matcher it
/// cannot evaluate while pulling (an adverb other than `:k`, a `Bool`)
/// declines, and the receiver is reified.
// Cost: O(k) pulled elements, k = the matching element's position, each
// tested once.
fn first(
    interp: &mut Interpreter,
    _target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    if !list.needs_vm_lazy_dispatch() {
        return None;
    }
    interp.try_lazy_gather_first(list, args)
}

/// `values` of a lazy receiver, kept lazy. `Any.values` is `self.list`
/// (Rakudo's `method values() { self.list }`), so a lazy `Seq` answers its
/// list view; `List.values` (and so `Array.values`) is
/// `Seq.new(self.iterator)`, so a lazy `List` or `Array` answers a lazy `Seq`
/// of its elements. Without the pull an infinite sequence spec (`1, 2 ... *`)
/// went on to a view that read only the elements already pulled, and
/// answered `()`. A receiver that is not lazy declines, and is reified.
// Cost: O(c) to clone the list, c = elements it cached; or that of the
// receiver's `.list`.
fn values(
    interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    // A sequence that will end reifies like any other method, and answers
    // from its elements.
    if !args.is_empty() || !list.is_genuinely_lazy() {
        return None;
    }
    // `List.values` (and so `Array.values`) is `Seq.new(self.iterator)`: a
    // lazy `Seq` of the elements, not the list itself (#20136).
    if matches!(
        crate::value::type_name::value_type_name(target),
        "Array" | "List"
    ) {
        return Some(Ok(Value::lazy_list(crate::gc::Gc::new(
            list.with_seq_context(),
        ))));
    }
    Some(interp.call_method_with_values(target.clone(), "list", Vec::new()))
}

/// The lazy sequence an itemized receiver (`$seq.item`, a `Scalar` around a
/// `LazyList`) answers `method` through, as the bare one does: the pure rows
/// cannot read through the wrapper. `None` keeps the wrapper: the renderers
/// (`raku`, `gist`) show the itemization, and `VAR`/`item` read it.
// Cost: O(1).
pub(crate) fn itemized_lazy_receiver(target: &Value, method: &str) -> Option<Value> {
    match target.view() {
        crate::value::ValueView::Scalar(inner)
            if matches!(inner.view(), crate::value::ValueView::LazyList(_))
                && !matches!(method, "raku" | "gist" | "VAR" | "item") =>
        {
            Some((*inner).clone())
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::PULLS;

    /// A pull belongs to a method Rakudo declares on the pull's owner, as a
    /// row does (`rows_are_declared_by_rakudo`).
    #[test]
    fn pulls_are_declared_by_rakudo() {
        let undeclared: Vec<String> = PULLS
            .iter()
            .filter(|p| {
                !crate::builtins::method_introspection::native_method_declared(p.owner, p.name)
            })
            .map(|p| format!("{}.{}", p.owner, p.name))
            .collect();
        assert!(
            undeclared.is_empty(),
            "pulls Rakudo does not declare: {undeclared:?}"
        );
    }

    /// One pull per `(owner, name)`: the walk takes the first.
    #[test]
    fn pulls_are_unique() {
        for (i, a) in PULLS.iter().enumerate() {
            assert!(
                !PULLS[i + 1..]
                    .iter()
                    .any(|b| a.owner == b.owner && a.name == b.name),
                "duplicate pull {}.{}",
                a.owner,
                a.name
            );
        }
    }
}
