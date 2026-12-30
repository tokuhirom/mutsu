//! How the core list routines take their arguments (ADR-23782).
//!
//! A row says what the parameters of one routine are, and [`bind_arguments`]
//! applies them before any handler runs, so that a handler sees one list and
//! never asks which rule turns its arguments into it. The rows follow the
//! signatures in `rakudo_candidates.txt`.
//!
//! The routines with a `+values` parameter have a row; `zip`, `cross`,
//! `roundrobin`, `set`, `bag` and `mix` go through [`spliced`]. The others
//! still read their arguments themselves.

use crate::value::{SeqView, Value, ValueView};

/// What a `+values` parameter makes of a lone argument in a `$` container.
#[derive(Clone, Copy, PartialEq, Eq)]
enum LoneItem {
    /// It is the one value (`unique($array)` answers the array).
    IsOneValue,
    /// The routine also has an `@values` candidate, which sees through the
    /// container of anything Positional (`reverse($array)`).
    PositionalIsTheList,
    /// The routine also has a `Range:D` candidate (`max($range)`).
    RangeIsTheList,
}

/// The parameters of one routine: `lead` positionals, then `+values`.
#[derive(Clone, Copy)]
struct Row {
    lead: usize,
    lone_item: LoneItem,
    /// Whether several values make a list. A routine that takes one, or that
    /// names the arguments it was given in an error, sees them as they are.
    several: bool,
    /// The named parameters. A pair with another key is a value.
    named: &'static [&'static str],
}

// Cost: O(1).
fn row(routine: &str, args: &[Value]) -> Option<Row> {
    use LoneItem::*;
    // `sort(&by, @values)`: a routine in front of the values is no value.
    let by = usize::from(args.len() > 1 && is_code(&args[0]));
    let (lead, lone_item, named): (usize, LoneItem, &'static [&'static str]) = match routine {
        "any" | "all" | "one" | "none" | "slip" | "reverse" => (0, PositionalIsTheList, &[]),
        "unique" | "repeated" | "squish" => (0, IsOneValue, &["as", "with"]),
        "max" | "min" => (0, RangeIsTheList, &["by", "k", "v", "kv", "p"]),
        "minmax" => (0, IsOneValue, &["by"]),
        "sum" | "permutations" => (0, PositionalIsTheList, &[]),
        "sort" => (by, PositionalIsTheList, &["by", "k"]),
        "cache" | "list" => (0, IsOneValue, &[]),
        "classify" | "categorize" => (1, IsOneValue, &["as", "into"]),
        "reduce" | "produce" => (1, IsOneValue, &[]),
        "head" | "tail" | "skip" => (1, IsOneValue, &[]),
        _ => return None,
    };
    Some(Row {
        lead,
        lone_item,
        several: !matches!(routine, "sum" | "permutations") && !(routine == "sort" && by == 1),
        named,
    })
}

/// Whether `arg` is a routine or a block, one with a role mixed in included.
// Cost: O(d), d = nested mixins.
pub(crate) fn is_code(arg: &Value) -> bool {
    if arg.is_lazy_match_value() {
        return false;
    }
    match arg.view() {
        ValueView::Sub(..) | ValueView::WeakSub(..) | ValueView::Routine { .. } => true,
        ValueView::Mixin(inner, ..) => is_code(inner),
        _ => false,
    }
}

/// The arguments of the core routine `name` as its parameters bind them: the
/// values of `+values` become one list, in the place of the first of them, and
/// the rest stays as it is. `None` when the arguments already have that form
/// (a lone list, a lone plain value) or the routine has no row.
///
/// Binding reads no element, so a lazy list stays lazy and a `Seq` unread.
// Cost: O(a), a = arguments and the items of the slips among them.
pub(crate) fn bind_arguments(name: &str, args: &[Value]) -> Option<Vec<Value>> {
    // Plain values only: a handler given `max(1, 2)` needs no list.
    if args.iter().all(Value::is_scalar_leaf) {
        return None;
    }
    if matches!(name, "zip" | "cross" | "roundrobin") {
        return spliced(args, true);
    }
    if matches!(name, "set" | "bag" | "mix") {
        return spliced(args, false);
    }
    let row = row(name, args)?;
    let is_named = |arg: &Value| {
        arg.is_any_pair_value()
            && matches!(arg.view(), ValueView::Pair(key, _) if row.named.contains(&key.as_str()))
    };
    let mut values = args
        .iter()
        .enumerate()
        .filter(|(_, arg)| !is_named(arg))
        .skip(row.lead);
    let (at, first) = values.next()?;
    let list = match values.next() {
        // Whether an object is the list depends on the roles of its class
        // (`Interpreter::list_subclass_args`).
        None if matches!(name, "sort" | "reverse") && first.is_instance_value() => return None,
        None => lone_value(first, row)?,
        Some(_) if !row.several => return None,
        Some(second) => {
            let mut items = Vec::with_capacity(args.len());
            for arg in [first, second.1]
                .into_iter()
                .chain(values.map(|(_, arg)| arg))
            {
                push_value(arg, &mut items);
            }
            if name == "reverse" {
                // `reverse(@a, 9)` puts each value in a `$` of its own.
                items = items
                    .into_iter()
                    .map(crate::runtime::Interpreter::itemize_value)
                    .collect();
            }
            Value::array(items)
        }
    };
    let mut bound: Vec<Value> = args[..at].to_vec();
    bound.push(list);
    bound.extend(args[at + 1..].iter().filter(|arg| is_named(arg)).cloned());
    Some(bound)
}

/// `args` with the elements of a `Slip` in its place, and, for a routine whose
/// arguments are `columns`, with an object of a list class in a `$` container
/// as a list of that one item and a hash as the list of its pairs. `None` when that changes nothing.
// Cost: O(a), a = arguments and the items of the slips among them.
fn spliced(args: &[Value], columns: bool) -> Option<Vec<Value>> {
    let is_item = |arg: &Value| columns && arg.instance_is_itemized();
    let is_pairs = |arg: &Value| {
        columns
            && !arg.is_lazy_match_value()
            && matches!(arg.view(), ValueView::Hash(_))
            && !arg.hash_is_itemized()
    };
    let is_slip = |arg: &Value| !arg.is_lazy_match_value() && names_slip(arg);
    if !args
        .iter()
        .any(|arg| is_slip(arg) || is_item(arg) || is_pairs(arg))
    {
        return None;
    }
    let mut items = Vec::with_capacity(args.len());
    for arg in args {
        push_value(arg, &mut items);
    }
    for item in &mut items {
        if is_item(item) {
            *item = Value::array(vec![item.clone()]);
        } else if is_pairs(item) {
            *item = Value::array(crate::runtime::value_to_list(item));
        }
    }
    Some(items)
}

/// Whether `arg` is a slip, or the container of a variable that holds one.
// Cost: O(1).
fn names_slip(arg: &Value) -> bool {
    matches!(
        arg.deref_container().descalarize().view(),
        ValueView::Slip(_)
    )
}

/// One of several values: itself, and only a slip gives its own, also one held
/// in the container of the variable an argument names.
// Cost: O(1), or O(s) for a slip of s items.
pub(crate) fn push_value(arg: &Value, items: &mut Vec<Value>) {
    if arg.is_lazy_match_value() {
        items.push(arg.clone());
        return;
    }
    match arg.deref_container().descalarize().view() {
        ValueView::Slip(elems) => items.extend(elems.iter().cloned()),
        _ => items.push(arg.clone()),
    }
}

/// The list a lone argument is, or `None` when the argument can stay: a list
/// without a container is the list, and a value that is no list is one value
/// to every handler.
// Cost: O(1).
fn lone_value(arg: &Value, row: Row) -> Option<Value> {
    if arg.is_scalar_leaf() || arg.is_lazy_match_value() {
        return None;
    }
    let (in_container, positional) = match arg.view() {
        ValueView::Array(_, kind) => (kind.is_itemized(), true),
        // A `Seq` is the list in a container too (`unique($seq)`), unlike a
        // `List` that is still being read.
        ValueView::Seq(body) if matches!(body.view(), SeqView::Seq | SeqView::ItemSeq) => {
            return body
                .view()
                .is_item()
                .then(|| arg.clone().deitemize_for_sigil_bind());
        }
        ValueView::Seq(body) => (body.view().is_item(), true),
        ValueView::LazyList(list) if !list.in_list_context() => {
            return list
                .itemized
                .then(|| arg.clone().deitemize_for_sigil_bind());
        }
        ValueView::LazyList(list) => (list.itemized, true),
        ValueView::Hash(_) if row.several && !arg.hash_is_itemized() => {
            return Some(Value::array(crate::runtime::value_to_list(arg)));
        }
        ValueView::Hash(_) => (arg.hash_is_itemized(), false),
        ValueView::Instance { .. } => (arg.instance_is_itemized(), true),
        ValueView::Scalar(inner) => {
            if row.lone_item == LoneItem::RangeIsTheList && inner.is_range() {
                return Some(inner.clone());
            }
            let positional = inner.is_range()
                || matches!(
                    inner.view(),
                    ValueView::Array(..) | ValueView::Seq(_) | ValueView::LazyList(_)
                );
            (true, positional)
        }
        ValueView::Slip(items) => return Some(Value::array(items.iter().cloned().collect())),
        // Not Iterable, so one value, which some handlers would take apart.
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => (true, false),
        _ => return None,
    };
    if !in_container {
        return None;
    }
    if positional && row.lone_item == LoneItem::PositionalIsTheList {
        return Some(arg.clone().deitemize_for_sigil_bind());
    }
    // A routine that takes one list refuses the value itself.
    row.several.then(|| Value::array(vec![arg.clone()]))
}

/// The place in `args` of the lone `Seq` the core routine `name` iterates and
/// so consumes (`max($seq); max($seq)` dies), if there is one. The arguments
/// are those [`bind_arguments`] leaves. Other routines read a `Seq` through its
/// cache (`any`, `sort`, `join`).
// Cost: O(a), a = arguments.
pub(crate) fn consumed_seq(name: &str, args: &[Value]) -> Option<usize> {
    if !args.iter().any(Value::is_seq_value) {
        return None;
    }
    let (lead, named): (usize, &[&str]) = match name {
        "max" | "min" => (0, &["by", "k", "v", "kv", "p"]),
        "minmax" => (0, &["by"]),
        "sum" | "flat" | "permutations" => (0, &[]),
        "classify" | "categorize" => (1, &["as", "into"]),
        "reduce" | "produce" => (1, &[]),
        "map" | "grep" | "first" => (1, &["k", "v", "kv", "p", "end"]),
        _ => return None,
    };
    let mut values = args
        .iter()
        .enumerate()
        .filter(|(_, arg)| {
            !matches!(arg.view(), ValueView::Pair(key, _) if named.contains(&key.as_str()))
        })
        .skip(lead);
    let (at, only) = values.next()?;
    let is_seq = matches!(only.view(), ValueView::Seq(body)
        if matches!(body.view(), SeqView::Seq | SeqView::ItemSeq));
    (is_seq && values.next().is_none()).then_some(at)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::builtins::rakudo_candidates::core_sub_candidates;
    use crate::builtins::rakudo_core_sub_names::CORE_SUB_NAMES;

    /// Routines with a `+values` parameter and no row, and why.
    const WITHOUT_ROW: &[(&str, &str)] = &[
        ("cross", "`spliced` leaves each argument a column"),
        ("roundrobin", "`spliced` leaves each argument a column"),
        ("zip", "`spliced` leaves each argument a column"),
        ("first", "the handler keeps the elements' containers"),
        ("grep", "the handler keeps the elements' containers"),
        ("map", "the handler keeps the elements' containers"),
        ("pick", "the handler takes the values"),
        ("roll", "the handler takes the values"),
    ];

    /// Routines with a row and no `+values` parameter, and why.
    const WITHOUT_SLURPY: &[(&str, &str)] = &[(
        "permutations",
        "its `Iterable \\n` sees through a container as an `@values` does",
    )];

    fn has_reason(reasons: &[(&str, &str)], name: &str) -> bool {
        reasons.iter().any(|(routine, _)| *routine == name)
    }

    /// The parameters of `signature`, each without its return type and `!`.
    fn parameters(signature: &str) -> Vec<&str> {
        let inner = signature.trim_start_matches(":(").trim_end_matches(')');
        let inner = inner.split("-->").next().unwrap_or("");
        inner
            .split(',')
            .map(|p| p.trim().trim_end_matches('!'))
            .filter(|p| !p.is_empty())
            .collect()
    }

    fn slurpy_place(params: &[&str]) -> Option<usize> {
        params.iter().position(|p| p.starts_with('+'))
    }

    #[test]
    fn every_routine_with_one_list_parameter_has_a_row_or_a_reason() {
        for name in CORE_SUB_NAMES.iter() {
            // Operators bind their operands themselves (ADR-23782).
            if name.contains("fix:") {
                continue;
            }
            let takes_values = core_sub_candidates(name)
                .iter()
                .any(|c| slurpy_place(&parameters(c.signature)).is_some());
            let has_row = row(name, &[]).is_some();
            if has_reason(WITHOUT_SLURPY, name) {
                assert!(has_row && !takes_values, "{name}");
                continue;
            }
            assert_eq!(
                takes_values,
                has_row || has_reason(WITHOUT_ROW, name),
                "{name}"
            );
            assert!(!(has_row && has_reason(WITHOUT_ROW, name)), "{name}");
        }
    }

    #[test]
    fn rows_agree_with_rakudos_signatures() {
        for name in CORE_SUB_NAMES.iter() {
            let Some(row) = row(name, &[]) else { continue };
            let candidates: Vec<Vec<&str>> = core_sub_candidates(name)
                .iter()
                .map(|c| parameters(c.signature))
                .collect();
            let places: Vec<usize> = candidates.iter().filter_map(|c| slurpy_place(c)).collect();
            assert!(
                places.contains(&row.lead) || has_reason(WITHOUT_SLURPY, name),
                "{name}: lead {}",
                row.lead
            );

            let whole_list = |c: &Vec<&str>| {
                c.get(row.lead)
                    .is_some_and(|p| p.starts_with('@') || matches!(*p, "\\SELF" | "Iterable \\n"))
            };
            let expected = if candidates.iter().any(whole_list) {
                "list"
            } else if candidates.iter().any(|c| c.contains(&"Range:D $range")) {
                "range"
            } else {
                "value"
            };
            let actual = match row.lone_item {
                LoneItem::PositionalIsTheList => "list",
                LoneItem::RangeIsTheList => "range",
                LoneItem::IsOneValue => "value",
            };
            assert_eq!(actual, expected, "{name}: a lone argument in a container");

            let declared: Vec<&str> = candidates
                .iter()
                .flatten()
                .filter_map(|p| p.strip_prefix(':'))
                .map(|p| p.trim_start_matches(['$', '&', '@', '%']))
                .collect();
            for named in &declared {
                assert!(row.named.contains(named), "{name}: no :{named} in the row");
            }
            // What the method behind the routine names comes in through these.
            let passes_on = candidates
                .iter()
                .flatten()
                .any(|p| p.starts_with("*%") || *p == "|c");
            for named in row.named {
                assert!(passes_on || declared.contains(named), "{name}: :{named}");
            }
        }
    }
}
