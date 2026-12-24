//! What a core list routine reads from a lone argument held in a `$`
//! container: `my $l = (1, 2); max $l`.

use crate::runtime::Interpreter;
use crate::value::{Value, ValueView};

/// How a routine's signature takes the lone argument.
#[derive(Clone, Copy, PartialEq)]
enum LoneArg {
    /// `\SELF` or `@values`: the container is transparent.
    Transparent,
    /// `+args` after a `Range:D $range` candidate: only a Range is read
    /// through its container.
    TransparentRange,
    /// `+values`: an itemized argument is one element.
    OneElement,
}

/// The rule for `name`'s list parameter, and how many positionals (the
/// matcher) come before it.
// Cost: O(1).
fn lone_arg_rule(name: &str) -> Option<(LoneArg, usize)> {
    Some(match name {
        "sum" | "sort" | "reverse" | "permutations" | "any" | "all" | "one" | "none" | "slip" => {
            (LoneArg::Transparent, 0)
        }
        "max" | "min" => (LoneArg::TransparentRange, 0),
        "unique" | "squish" | "repeated" => (LoneArg::OneElement, 0),
        "classify" | "categorize" => (LoneArg::OneElement, 1),
        _ => return None,
    })
}

/// Whether `v` is a List, Array, Hash or Range in a `$` container. An itemized
/// Seq or Slip is not: `+values` iterates it all the same.
// Cost: O(1).
fn is_itemized_list(v: &Value) -> bool {
    match v.view() {
        ValueView::Array(_, kind) => kind.is_itemized(),
        ValueView::Hash(_) => v.hash_is_itemized(),
        ValueView::Scalar(inner) => inner.is_range(),
        _ => false,
    }
}

impl Interpreter {
    /// `args` with the lone itemized list argument of the core routine `name`
    /// replaced by the list its signature makes of it; `None` when nothing
    /// changes.
    // Cost: O(n), n = arguments.
    pub(crate) fn itemized_routine_args(name: &str, args: &[Value]) -> Option<Vec<Value>> {
        let at = args.iter().position(is_itemized_list)?;
        let (rule, mut before) = lone_arg_rule(name)?;
        // `sort(&by, @values)`.
        if name == "sort" && at > 0 {
            before = 1;
        }
        let positionals = args
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
            .count();
        let index = args[..at]
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
            .count();
        if index != before || positionals != before + 1 {
            return None;
        }
        let transparent = match rule {
            LoneArg::Transparent => true,
            LoneArg::TransparentRange => matches!(args[at].view(), ValueView::Scalar(_)),
            LoneArg::OneElement => false,
        };
        let mut read = args.to_vec();
        let arg = read[at].clone();
        read[at] = if transparent {
            crate::vm::vm_zen_slice::deitemize_zen(arg)
        } else {
            Value::array(vec![arg])
        };
        Some(read)
    }
}
