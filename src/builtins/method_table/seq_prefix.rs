//! The methods that read only a prefix of a sequence: `head`, `first` with no
//! matcher, and the `AT-POS` / `EXISTS-POS` subscript protocol (ADR-21132 D3).
//!
//! On an unreified `Seq` or a lazy list such a call pulls as many elements as
//! it needs and no more, so it answers on an infinite sequence. Which calls do
//! that, and how many elements they need, is registered here with the owner a
//! `Seq` resolves the method to, the way `seq_touch` registers the other
//! strategies; the VM's prefix pulls (`take_seq_prefix`, the lazy lanes) ask
//! [`prefix_call`] instead of testing method names.

use crate::value::{Value, ValueView};

/// What a prefix-reading call needs of its receiver.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum PrefixCall {
    /// `head` / `head(n)`: the first `n` elements. `lazy_result`: the call
    /// names its count (`head(n)`), and on a `Seq.new($iterator)` its answer
    /// is itself a lazy `Seq` over the iterator, which pulls nothing until
    /// it is read (rakudo's `.head(n)`).
    Head { n: usize, lazy_result: bool },
    /// `first` with no matcher: the first element.
    First,
    /// `AT-POS` / `EXISTS-POS`: the prefix its index needs
    /// (`seq_subscript_needed_count`), or every element for an index with no
    /// static bound.
    Index,
}

impl PrefixCall {
    /// The number of leading elements the call reads, when it is a count.
    // Cost: O(1).
    pub(crate) fn count(self) -> Option<usize> {
        match self {
            PrefixCall::Head { n, .. } => Some(n),
            PrefixCall::First => Some(1),
            PrefixCall::Index => None,
        }
    }
}

/// A method's prefix bound on one owner: `None` when the call, with these
/// arguments, is not a prefix read.
type BoundFn = fn(&[Value]) -> Option<PrefixCall>;

struct SeqPrefix {
    owner: &'static str,
    name: &'static str,
    bound: BoundFn,
}

/// Every prefix-reading method.
static PREFIXES: &[SeqPrefix] = &[
    SeqPrefix {
        owner: "Seq",
        name: "head",
        bound: head,
    },
    SeqPrefix {
        owner: "Any",
        name: "first",
        bound: first,
    },
    SeqPrefix {
        owner: "Seq",
        name: "AT-POS",
        bound: index,
    },
    SeqPrefix {
        owner: "Seq",
        name: "EXISTS-POS",
        bound: index,
    },
];

/// The prefix `method` called with `args` reads, if it is a prefix read.
// Cost: O(1) after the first call (a hash lookup), plus the bound's O(1).
pub(crate) fn prefix_call(method: &str, args: &[Value]) -> Option<PrefixCall> {
    type Resolved = rustc_hash::FxHashMap<&'static str, BoundFn>;
    static RESOLVED: std::sync::OnceLock<Resolved> = std::sync::OnceLock::new();
    let resolved = RESOLVED.get_or_init(|| {
        PREFIXES
            .iter()
            .filter(|entry| super::seq_resolved_owner(entry.name) == Some(entry.owner))
            .map(|entry| (entry.name, entry.bound))
            .collect()
    });
    resolved.get(method).and_then(|bound| bound(args))
}

/// `head()` reads one element, `head($n)` the first `$n` (a `Num` count is
/// truncated, a negative one is zero). A `Whatever` or callable count is not
/// a fixed prefix.
// Cost: O(1).
fn head(args: &[Value]) -> Option<PrefixCall> {
    match args {
        [] => Some(PrefixCall::Head {
            n: 1,
            lazy_result: false,
        }),
        [count] => {
            let n = match count.view() {
                ValueView::Int(n) => n.max(0) as usize,
                ValueView::Num(f) => (f as i64).max(0) as usize,
                ValueView::Bool(b) => usize::from(b),
                ValueView::Rat(_, d) if d != 0 => (count.to_f64() as i64).max(0) as usize,
                ValueView::Str(text) => text.parse::<i64>().ok()?.max(0) as usize,
                _ => return None,
            };
            Some(PrefixCall::Head {
                n,
                lazy_result: true,
            })
        }
        _ => None,
    }
}

/// `first()` with no matcher reads the first element; with one it scans.
// Cost: O(1).
fn first(args: &[Value]) -> Option<PrefixCall> {
    args.is_empty().then_some(PrefixCall::First)
}

// Cost: O(1).
fn index(_: &[Value]) -> Option<PrefixCall> {
    Some(PrefixCall::Index)
}

#[cfg(test)]
mod tests {
    use super::{PREFIXES, PrefixCall, prefix_call};
    use crate::value::Value;

    /// A prefix bound is registered by the owner a `Seq` resolves its method
    /// to: on any other owner it would never be read.
    #[test]
    fn prefixes_belong_to_the_resolved_row() {
        for entry in PREFIXES {
            assert_eq!(
                crate::builtins::method_table::seq_resolved_owner(entry.name),
                Some(entry.owner),
                "{}.{}",
                entry.owner,
                entry.name
            );
        }
    }

    #[test]
    fn prefix_calls() {
        assert_eq!(
            prefix_call("head", &[]),
            Some(PrefixCall::Head {
                n: 1,
                lazy_result: false
            })
        );
        assert_eq!(
            prefix_call("head", &[Value::int(3)]),
            Some(PrefixCall::Head {
                n: 3,
                lazy_result: true
            })
        );
        assert_eq!(prefix_call("first", &[]), Some(PrefixCall::First));
        assert_eq!(prefix_call("first", &[Value::int(1)]), None);
        assert_eq!(
            prefix_call("AT-POS", &[Value::int(2)]),
            Some(PrefixCall::Index)
        );
        assert_eq!(prefix_call("tail", &[]), None);
    }
}
