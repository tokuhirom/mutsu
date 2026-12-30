//! What a method does to an unbounded receiver it can stream: its *stream*
//! (ADR-13891 §4).
//!
//! A pull (`lazy_pull`) answers a `LazyList` from what it pulls, or refuses
//! it. A stream is the other half of the lazy step: it answers a receiver
//! that may not end with a lazy stage over it, so nothing is pulled until the
//! stage is (`(1..*).skip(2)`, `gather { ... }.batch(3)`, `(^Inf).pairs`).
//! Streams serve two receivers:
//!
//! - a genuinely lazy `LazyList` (a lazy pipe, a gather, an infinite
//!   sequence), looked up on the MRO of the type it reports, as its pulls
//!   are;
//! - an unbounded `Range` (`1..*`, `^Inf`, `"a"..*`), looked up on `Range`'s
//!   MRO.
//!
//! They are a table of their own, not more pulls, because a `Range` answers
//! the counting and sampling methods itself (`(1..*).sum` is `Inf`,
//! `(1..*).elems` throws only for a `LazyList`): the pulls' lazy refusals,
//! registered on `Any`, must not reach it. A stream is registered on the
//! owner Rakudo declares the method on (`streams_are_declared_by_rakudo`), so
//! `Range.flat`, which Rakudo declares on `Range` itself, finds no stream.

use crate::core_ext::LazyListLazyPipeCtorsExt;
use crate::runtime::Interpreter;
use crate::value::{IndexTransform, LazyList, Value, ValueView};

/// A stream: the interpreter, the receiver, the call's arguments. `None`
/// declines (an argument form only the eager implementation understands).
pub(crate) type StreamFn = fn(&mut Interpreter, &Value, &[Value]) -> Option<Value>;

/// One method's stream on one owner.
pub(crate) struct LazyStream {
    /// The type Rakudo declares the method on.
    pub(crate) owner: &'static str,
    pub(crate) name: &'static str,
    pub(crate) stream: StreamFn,
}

macro_rules! streams {
    ($($owner:literal . $name:literal => $stream:path),* $(,)?) => {
        &[$(LazyStream { owner: $owner, name: $name, stream: $stream }),*]
    };
}

/// Every stream, in no particular order: the walk asks each owner in turn.
pub(crate) static STREAMS: &[LazyStream] = streams![
    "Any"."skip" => Interpreter::stream_skip,
    "Any"."tail" => Interpreter::stream_tail,
    "Any"."head" => Interpreter::stream_head,
    "Seq"."rotate" => Interpreter::stream_rotate,
    "List"."rotate" => Interpreter::stream_rotate,
    "Any"."rotor" => Interpreter::stream_rotor,
    "Any"."batch" => Interpreter::stream_batch,
    "Any"."unique" => Interpreter::stream_unique,
    "Any"."repeated" => Interpreter::stream_repeated,
    "Any"."squish" => Interpreter::stream_squish,
    "Any"."produce" => Interpreter::stream_produce,
    "Any"."toggle" => Interpreter::stream_toggle,
    "Any"."flatmap" => Interpreter::stream_flatmap,
    // Rakudo declares `flat` on `Iterable`, which mutsu's catalogue MROs do
    // not list; `Seq` and `List` (`Array` inherits it) are where its rows
    // are.
    "Seq"."flat" => Interpreter::stream_flat,
    "List"."flat" => Interpreter::stream_flat,
    "Any"."tree" => tree,
    "Any"."pairs" => pairs,
    "Any"."antipairs" => antipairs,
    "Any"."kv" => kv,
    "Any"."keys" => keys,
    "Any"."pairup" => pairup,
    "Any"."Supply" => supply,
    "List"."Supply" => supply,
];

/// The owners `target`'s streams are looked up on, if it is a receiver a
/// stream serves: a genuinely lazy `LazyList` (the MRO of the type it
/// reports) or an unbounded `Range`.
// Cost: O(1).
fn streamed_owners(target: &Value) -> Option<&'static [&'static str]> {
    const RANGE: &[&str] = match crate::builtin_types::catalog::builtin_type_mro_strs("Range") {
        Some(mro) => mro,
        None => panic!("Range is catalogued"),
    };
    // A lazy Match streams nothing; its `view()` would materialize it.
    if target.is_lazy_match_value() {
        return None;
    }
    match target.view() {
        // A gather that has not run to its end may never end either
        // (`gather { take $_ for 1..* }`), though it does not report lazy:
        // its stages stream too, as Rakudo's iterators do (#22017). So may a
        // closure sequence that steps over its end (#24400).
        ValueView::LazyList(ll) => ((ll.is_genuinely_lazy() || ll.draws_on_open_source())
            && (ll.lazy_pipe.is_some()
                || ll.needs_vm_lazy_dispatch()
                // `(1..4).lazy`: a stage over it is lazy as it is.
                || ll.is_cache_only() && ll.is_lazy_marked()))
        .then(|| super::lazy_pull::owners_of(target)),
        // An untouched `IO::Handle.lines` / `.words` Seq: its stages pull the
        // handle a line at a time (#16065), as the `Seq` it is.
        // A gather that has not run to its end, which may never end
        // (`gather { take $_ for 1..* }`): its stages pull it one element at
        // a time (#22017).
        ValueView::Seq(body) if body.has_io_lines_pipe_source() || body.is_gather_source() => {
            Some(super::lazy_pull::owners_of(target))
        }
        _ if Interpreter::is_lazy_pipe_source(target) => Some(RANGE),
        _ => None,
    }
}

/// The stream `method` has on `target`, if `target` is a receiver streams
/// serve and the first owner of its MRO that has one for `method` does.
// Cost: O(o * s), o = owners in the MRO (at most 5), s = registered streams.
pub(crate) fn stream_of(target: &Value, method: &str) -> Option<StreamFn> {
    // These know the end of a `Seq.new($iterator)` by its `count-only`.
    if matches!(method, "tail" | "rotate")
        && matches!(target.view(), ValueView::Seq(ref body) if body.unpulled_iterator().is_some())
    {
        return None;
    }
    streamed_owners(target)?.iter().find_map(|&owner| {
        STREAMS
            .iter()
            .find(|entry| entry.owner == owner && entry.name == method)
            .map(|entry| entry.stream)
    })
}

/// How many elements `method(args)` reads before it answers: Rakudo's `.skip`
/// passes over them at the call, `.rotate` keeps them for the end, and
/// `.produce` and `.head(*-n)` stay that far ahead of what they answer.
// Cost: O(1).
pub(crate) fn pulled_at_the_call(method: &str, args: &[Value]) -> usize {
    let count = match args {
        [] => 1,
        [count] => match count.view() {
            ValueView::Int(n) if method == "head" => {
                usize::try_from(n.min(0).unsigned_abs()).unwrap_or(usize::MAX)
            }
            ValueView::Int(n) => usize::try_from(n).unwrap_or(0),
            _ => 0,
        },
        _ => 0,
    };
    match method {
        "skip" | "rotate" | "head" => count,
        "produce" => 1,
        _ => 0,
    }
}

/// Whether a `Seq` has a stream for `method`.
// Cost: O(s), s = registered streams.
pub(crate) fn stream_names(method: &str) -> bool {
    STREAMS.iter().any(|entry| entry.name == method)
}

/// A zero-argument index view (`pairs`, `antipairs`, `kv`, `keys`) as a lazy
/// index-pipe stage over the receiver.
// Cost: O(1).
fn index_pipe(target: &Value, args: &[Value], transform: IndexTransform) -> Option<Value> {
    if !args.is_empty() {
        return None;
    }
    Some(Value::lazy_list(crate::gc::Gc::new(
        LazyList::new_index_pipe(target.clone(), transform),
    )))
}

// Cost: O(1).
fn pairs(_: &mut Interpreter, target: &Value, args: &[Value]) -> Option<Value> {
    index_pipe(target, args, IndexTransform::Pairs)
}

// Cost: O(1).
fn antipairs(_: &mut Interpreter, target: &Value, args: &[Value]) -> Option<Value> {
    index_pipe(target, args, IndexTransform::AntiPairs)
}

// Cost: O(1).
fn kv(_: &mut Interpreter, target: &Value, args: &[Value]) -> Option<Value> {
    index_pipe(target, args, IndexTransform::Kv)
}

/// `.tree`, `.tree($depth)`, `.tree(*)`: the elements treed as they are read,
/// in an itemized `Seq`. A range, which has no callback to run, keeps its row.
// Cost: O(1).
fn tree(_: &mut Interpreter, target: &Value, args: &[Value]) -> Option<Value> {
    if target.is_range() {
        return None;
    }
    let depth = match args {
        [] => usize::MAX,
        [spec] => match spec.view() {
            ValueView::Int(n) => usize::try_from(n).ok().filter(|&n| n > 0)?,
            ValueView::Whatever => usize::MAX,
            ValueView::Num(n) if n == f64::INFINITY => usize::MAX,
            _ => return None,
        },
        _ => return None,
    };
    let below = if depth == usize::MAX {
        depth
    } else {
        depth - 1
    };
    let stage = Value::lazy_list(crate::gc::Gc::new(LazyList::new_index_pipe(
        target.clone(),
        IndexTransform::Tree(below),
    )));
    let ValueView::LazyList(list) = stage.view() else {
        return None;
    };
    if list.is_genuinely_lazy() {
        return Some(stage.clone());
    }
    Some(Value::scalar(Value::seq_deferred(
        crate::value::SeqSource::Gather(stage.clone()),
    )))
}

/// `pairup` of an endless range or of a `Seq.new($iterator)` nothing has
/// pulled; a lazy list has its pull.
// Cost: O(1).
fn pairup(_: &mut Interpreter, target: &Value, args: &[Value]) -> Option<Value> {
    let unread =
        matches!(target.view(), ValueView::Seq(ref body) if body.unpulled_iterator().is_some());
    (args.is_empty() && (target.is_range() || unread)).then(|| Interpreter::pairup_stage(target))
}

/// `.Supply`: its tap reads the receiver. An endless range keeps its eager
/// row, which cuts it.
// Cost: O(1).
fn supply(_: &mut Interpreter, target: &Value, args: &[Value]) -> Option<Value> {
    (args.is_empty() && !target.is_range())
        .then(|| Interpreter::make_elements_supply(target.clone(), true))
}

// Cost: O(1).
fn keys(_: &mut Interpreter, target: &Value, args: &[Value]) -> Option<Value> {
    index_pipe(target, args, IndexTransform::Keys)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every stream is registered on an owner Rakudo declares the method on.
    #[test]
    fn streams_are_declared_by_rakudo() {
        let undeclared: Vec<String> = STREAMS
            .iter()
            .filter(|s| {
                !crate::builtins::method_introspection::native_method_declared(s.owner, s.name)
            })
            .map(|s| format!("{}.{}", s.owner, s.name))
            .collect();
        assert!(
            undeclared.is_empty(),
            "streams Rakudo does not declare: {undeclared:?}"
        );
    }

    /// One stream per `(owner, name)`: the walk takes the first.
    #[test]
    fn streams_are_unique() {
        for (i, a) in STREAMS.iter().enumerate() {
            assert!(
                !STREAMS[i + 1..]
                    .iter()
                    .any(|b| a.owner == b.owner && a.name == b.name),
                "duplicate stream {}.{}",
                a.owner,
                a.name
            );
        }
    }
}
