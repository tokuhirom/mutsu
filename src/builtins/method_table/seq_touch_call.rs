//! The parts of the `Seq` consumption guard that need more than the receiver
//! (ADR-21132 D3): a *call touch*, which reads the call's arguments, and the
//! *nested reads* of the renderers, which apply to any receiver.
//!
//! - A call touch runs in `consume_seq_for_call`, the guard's entry that has
//!   the arguments, before the receiver is consumed. It may consume an
//!   argument, and names the method whose consumption the receiver gets
//!   (`Seq.ACCEPTS` against a list-like topic consumes both sides as `List`).
//! - A nested read is a rendering or flattening method that reads its
//!   receiver's elements' elements, so a not-yet-run `.map`/`.grep` `Seq`
//!   held inside the receiver is reified for reading first
//!   (`reify_nested_map_grep_for_read`). It belongs to the method protocol,
//!   whatever the receiver's type, so it is registered on the owner that
//!   declares the protocol (`Mu.raku`, `Any.flat`).

use crate::runtime::Interpreter;
use crate::value::{RuntimeError, SeqView, Value, ValueView};

/// A call touch: the interpreter, the receiver, the call's arguments. It
/// answers the method name the receiver is consumed as, or `None` to consume
/// it as the method itself.
pub(crate) type CallTouchFn =
    fn(&mut Interpreter, &Value, &mut [Value]) -> Result<Option<&'static str>, RuntimeError>;

struct CallTouch {
    owner: &'static str,
    name: &'static str,
    touch: CallTouchFn,
}

/// Every call touch, registered by the owner a `Seq` resolves the method to.
static CALL_TOUCHES: &[CallTouch] = &[
    CallTouch {
        owner: "Seq",
        name: "ACCEPTS",
        touch: accepts,
    },
    CallTouch {
        owner: "Any",
        name: "tree",
        touch: tree,
    },
    CallTouch {
        owner: "Seq",
        name: "rotate",
        touch: rotate,
    },
];

/// The call touch `method` has on a `Seq` receiver, if any.
// Cost: O(c), c = registered call touches (three), plus a memoized owner check.
pub(crate) fn call_touch_of(method: &str) -> Option<CallTouchFn> {
    CALL_TOUCHES
        .iter()
        .find(|entry| {
            entry.name == method && super::seq_resolved_owner(entry.name) == Some(entry.owner)
        })
        .map(|entry| entry.touch)
}

/// `Seq.ACCEPTS` against a list-like topic walks both sides, so it consumes
/// the receiver and a `Seq` topic as `.List` does; against any other topic it
/// is an identity test and touches nothing (measured against raku:
/// `$s.ACCEPTS(5)` twice answers `False` twice, while `$s.ACCEPTS((1,2,3))`
/// leaves `$s` consumed).
// Cost: O(1) unless the topic is a Seq, then O(n), n = its length.
fn accepts(
    interp: &mut Interpreter,
    target: &Value,
    args: &mut [Value],
) -> Result<Option<&'static str>, RuntimeError> {
    if !matches!(target.view(), ValueView::Seq(_)) {
        return Ok(None);
    }
    let [topic] = args else {
        return Ok(None);
    };
    if !matches!(
        topic.view(),
        ValueView::Seq(_) | ValueView::Array(..) | ValueView::LazyList(_)
    ) {
        return Ok(None);
    }
    if matches!(topic.view(), ValueView::Seq(_)) {
        *topic = interp.reify_or_consume_seq_target(topic.clone(), "List")?;
    }
    // A List over a source nothing has read is compared as the List.
    if matches!(target.view(), ValueView::Seq(body)
        if matches!(body.view(), SeqView::List | SeqView::ItemList))
    {
        return Ok(Some("ACCEPTS"));
    }
    Ok(Some("List"))
}

/// `Any.tree` consumes the receiver when it iterates it. `.tree(0)` is the
/// receiver itself, and `.tree(&closure)` hands it to the closure, which
/// decides (`*.elems` leaves it readable, `*.join` does not); with more
/// closures the handler takes the elements. Those get the `Seq` untouched, as
/// the `LAZY_OK` `cache` does.
// Cost: O(1).
fn tree(
    _: &mut Interpreter,
    _: &Value,
    args: &mut [Value],
) -> Result<Option<&'static str>, RuntimeError> {
    let untouched = args.first().is_some_and(|spec| {
        matches!(
            spec.view(),
            ValueView::Int(0) | ValueView::Sub(_) | ValueView::Array(..)
        )
    });
    Ok(untouched.then_some("cache"))
}

/// `Seq.rotate(0)` is the receiver itself, untouched (rakudo 2026.12); any
/// other count takes the iterator.
// Cost: O(1), plus parsing a string count.
fn rotate(
    _: &mut Interpreter,
    target: &Value,
    args: &mut [Value],
) -> Result<Option<&'static str>, RuntimeError> {
    let untouched = super::collection_rotate::is_seq_rotate_by_zero(target, "rotate", args);
    Ok(untouched.then_some("cache"))
}

/// Whether a nested read applies to `target` (always, or under a condition
/// of the receiver).
type NestedWhen = fn(&Value) -> bool;

struct NestedRead {
    /// The owner that declares the protocol; read by the oracle test only.
    #[cfg_attr(not(test), allow(dead_code))]
    owner: &'static str,
    name: &'static str,
    when: NestedWhen,
}

/// Every nested read.
static NESTED_READS: &[NestedRead] = &[
    NestedRead {
        owner: "Mu",
        name: "raku",
        when: always,
    },
    NestedRead {
        owner: "Mu",
        name: "gist",
        when: always,
    },
    NestedRead {
        owner: "Mu",
        name: "Str",
        when: always,
    },
    NestedRead {
        owner: "Mu",
        name: "Stringy",
        when: always,
    },
    NestedRead {
        owner: "Any",
        name: "flat",
        when: flat_reads_nested,
    },
];

/// Whether calling `method` on `target` reads its nested `.map`/`.grep`
/// Seqs, so the guard reifies them first.
// Cost: O(n), n = registered nested reads (five), plus the condition's.
pub(crate) fn reads_nested(target: &Value, method: &str) -> bool {
    NESTED_READS
        .iter()
        .find(|entry| entry.name == method)
        .is_some_and(|entry| (entry.when)(target))
        || (reads_elements_of_elements(method)
            && matches!(target.view(), ValueView::Array(..) | ValueView::Seq(_)))
}

/// Whether the built-in list method `method` compares its elements, counts
/// them, or goes into them: an element that is a Seq nothing has read yet
/// would look empty to it (`((1, 2).map({ $_ }), 5).Set`).
// Cost: O(1).
fn reads_elements_of_elements(method: &str) -> bool {
    matches!(
        method,
        "sum"
            | "sort"
            | "min"
            | "max"
            | "minmax"
            | "deepmap"
            | "tree"
            | "fmt"
            | "Set"
            | "SetHash"
            | "Bag"
            | "BagHash"
            | "Mix"
            | "MixHash"
            | "Hash"
            | "Map"
    )
}

// Cost: O(1).
fn always(_: &Value) -> bool {
    true
}

/// A long `List`'s `.flat` reifies each element as its pull reaches it
/// (#15962), so it skips the up-front walk.
// Cost: O(1).
fn flat_reads_nested(target: &Value) -> bool {
    !super::flat_defers_long_list(target)
}

#[cfg(test)]
mod tests {
    use super::{CALL_TOUCHES, NESTED_READS};

    /// A call touch is registered by the owner a `Seq` resolves its method
    /// to; on any other owner it would never run.
    #[test]
    fn call_touches_belong_to_the_resolved_row() {
        for entry in CALL_TOUCHES {
            assert_eq!(
                crate::builtins::method_table::seq_resolved_owner(entry.name),
                Some(entry.owner),
                "{}.{}",
                entry.owner,
                entry.name
            );
        }
    }

    /// A nested read names a protocol method Rakudo declares on its owner.
    #[test]
    fn nested_reads_are_declared_by_rakudo() {
        for entry in NESTED_READS {
            assert!(
                crate::builtins::method_introspection::native_method_declared(
                    entry.owner,
                    entry.name
                ),
                "{}.{}",
                entry.owner,
                entry.name
            );
        }
    }
}
