//! The interpreter twins of `Any`'s pure aggregate and transform rows
//! (ADR-11276 §9.135).
//!
//! `Any.min`, `max`, `minmax`, `minpairs`, `maxpairs`, `sort`, `unique` and
//! `repeated` have a `Handler::Narrow` row (`list_aggregate`,
//! `list_transform`) that answers a plain list with no callback. A call with a
//! callback or an adverb (`.max(&by)`, `.sort(&cmp)`, `.unique(:as(...))`), or
//! a receiver the pure row declines (an instance, a type object), is the
//! interpreter's: these rows, registered after the pure ones so the pure row
//! stays the one the guard step and `owner_row` find, take it through the same
//! routine the by-name cascade's arm called. The MRO walk (`invoke_mro`) tries
//! an owner's rows at the call's arity in turn, so it reaches the twin when
//! the pure row declines.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

/// Found by owner only, every argument and adverb handed to the routine,
/// which validates them; a type object reads as a one-item list.
const TWIN: RowFlags = RowFlags::OWNER_ONLY
    .or(RowFlags::ANY_ARGS)
    .or(RowFlags::SLURPY)
    .or(RowFlags::ANY_NAMED)
    .or(RowFlags::TYPE_OBJECT_OK);
/// [`TWIN`] for a method whose named arguments are the ones its row lists
/// (Rakudo's signature); any other is swallowed by the implicit `*%_`.
const TWIN_DECLARED: RowFlags = RowFlags::OWNER_ONLY
    .or(RowFlags::ANY_ARGS)
    .or(RowFlags::SLURPY)
    .or(RowFlags::TYPE_OBJECT_OK);
/// [`TWIN_DECLARED`] for a multi method whose every candidate is `Any:D:`.
const TWIN_DEFINITE: RowFlags = RowFlags::OWNER_ONLY
    .or(RowFlags::ANY_ARGS)
    .or(RowFlags::SLURPY)
    .or(RowFlags::DEFINITE_MULTI);
/// `minpairs`/`maxpairs(&by)` of a defined receiver.
const PAIRS_BY: RowFlags = RowFlags::OWNER_ONLY
    .or(RowFlags::ANY_ARGS)
    .or(RowFlags::SLURPY)
    .or(RowFlags::ANY_NAMED)
    .or(RowFlags::CONSUMES);
/// A `Setty`'s `minpairs`/`maxpairs` take no argument.
const TWIN_NULLARY: RowFlags = RowFlags::OWNER_ONLY.or(RowFlags::TYPE_OBJECT_OK);

/// `Any.minpairs(&by?)` / `maxpairs`. No candidate takes any other
/// positional than one Callable.
// Cost: see `Interpreter::dispatch_minmaxpairs`.
fn minmaxpairs(
    interp: &mut Interpreter,
    target: Value,
    method: &str,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    // Named arguments follow the positionals; the implicit `*%_` takes them.
    let mut positional = args
        .iter()
        .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)));
    let by = positional.next();
    if positional.next().is_some() || by.is_some_and(|by| !is_callable(by)) {
        return Some(Err(
            crate::runtime::methods_signature_errors::builtin_method_no_match(
                &target, method, args,
            ),
        ));
    }
    Some(interp.dispatch_minmaxpairs(target, method, by))
}

// Cost: O(1).
fn is_callable(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
    )
}

/// The `raku` twin of a collection owner: the receiver as it is (its
/// itemization is part of the text), rendered with each leaf's own `raku`.
macro_rules! raku_twin {
    ($owner:literal) => {
        MethodRow {
            owner: $owner,
            name: "raku",
            arity: 0,
            handler: Handler::Interp({
                fn handler(
                    interp: &mut Interpreter,
                    target: &Value,
                    _args: &[Value],
                    _named: Named<'_>,
                ) -> Option<Result<Value, RuntimeError>> {
                    interp
                        .raku_repr_with_dispatch(target)
                        .transpose()
                        .map(|text| text.map(Value::str))
                }
                handler
            }),
            flags: TWIN_NULLARY,
            named: &[],
        }
    };
}

macro_rules! twin {
    ($name:literal, $flags:expr, |$interp:ident, $target:ident, $args:ident| $body:expr) => {
        twin!("Any", $name, $flags, named: &[], |$interp, $target, $args| $body)
    };
    ($name:literal, $flags:expr, named: $named:expr, |$interp:ident, $target:ident, $args:ident| $body:expr) => {
        twin!("Any", $name, $flags, named: $named, |$interp, $target, $args| $body)
    };
    ($owner:literal, $name:literal, $flags:expr, |$interp:ident, $target:ident, $args:ident| $body:expr) => {
        twin!($owner, $name, $flags, named: &[], |$interp, $target, $args| $body)
    };
    ($owner:literal, $name:literal, $flags:expr, named: $named:expr, |$interp:ident, $target:ident, $args:ident| $body:expr) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: 0,
            handler: Handler::Interp({
                fn handler(
                    interp: &mut Interpreter,
                    target: &Value,
                    args: &[Value],
                    named: Named<'_>,
                ) -> Option<Result<Value, RuntimeError>> {
                    let mut $args = Vec::with_capacity(args.len() + named.pairs().len());
                    $args.extend(args.iter().cloned());
                    $args.extend(named.pairs().iter().cloned());
                    // A scalar-held list is the list (`my $l = (3, 1); $l.sort`).
                    let $target = target.clone().deitemize_for_sigil_bind();
                    let $interp = interp;
                    $body
                }
                handler
            }),
            flags: $flags,
            named: $named,
        }
    };
}

/// An `Any` row whose receiver-dependent answer must precede a pure row.
/// The existing list-view implementation remains the single implementation
/// of the `self.list` delegation.
macro_rules! list_view_preempt {
    ($name:literal) => {
        MethodRow {
            owner: "Any",
            name: $name,
            arity: 0,
            handler: Handler::Interp({
                fn handler(
                    interp: &mut Interpreter,
                    target: &Value,
                    args: &[Value],
                    named: Named<'_>,
                ) -> Option<Result<Value, RuntimeError>> {
                    if !named.pairs().is_empty() {
                        return None;
                    }
                    interp
                        .try_any_list_view_method(target, $name, args)
                        .transpose()
                }
                handler
            }),
            flags: LIST_VIEW_PREEMPT,
            named: &[],
        }
    };
}

const LIST_VIEW_PREEMPT: RowFlags = RowFlags::OWNER_ONLY
    .or(RowFlags::PREEMPTS_PURE)
    .or(RowFlags::ANY_NAMED);

pub(super) static ROWS: &[MethodRow] = &[
    twin!(
        "min",
        TWIN.or(RowFlags::CONSUMES).or(RowFlags::PULL_ONE),
        |interp, target, args| Some(interp.dispatch_min_max_method(target, "min", args))
    ),
    twin!(
        "max",
        TWIN.or(RowFlags::CONSUMES).or(RowFlags::PULL_ONE),
        |interp, target, args| Some(interp.dispatch_min_max_method(target, "max", args))
    ),
    twin!("minmax", TWIN_DEFINITE.or(RowFlags::CONSUMES).or(RowFlags::PULL_ONE), named: &["by"], |interp, target, args| interp
        .dispatch_minmax_method(target, "minmax", args)),
    twin!("minpairs", PAIRS_BY, |interp, target, args| {
        minmaxpairs(interp, target, "minpairs", &args)
    }),
    twin!("maxpairs", PAIRS_BY, |interp, target, args| {
        minmaxpairs(interp, target, "maxpairs", &args)
    }),
    twin!("sort", TWIN, |interp, target, args| Some(
        interp.dispatch_sort_method(target, args)
    )),
    // Rakudo declares `sort` on `Map` and `Seq` besides `List`, and the
    // `minpairs`/`maxpairs` of a `Setty`, with the same answer.
    twin!("Map", "sort", TWIN, |interp, target, args| Some(
        interp.dispatch_sort_method(target, args)
    )),
    twin!(
        "Seq",
        "sort",
        TWIN.or(RowFlags::CONSUMES),
        |interp, target, args| Some(interp.dispatch_sort_method(target, args))
    ),
    twin!("Set", "minpairs", TWIN_NULLARY, |interp, target, _args| {
        Some(interp.dispatch_minmaxpairs(target, "minpairs", None))
    }),
    twin!(
        "SetHash",
        "minpairs",
        TWIN_NULLARY,
        |interp, target, _args| Some(interp.dispatch_minmaxpairs(target, "minpairs", None))
    ),
    twin!("Set", "maxpairs", TWIN_NULLARY, |interp, target, _args| {
        Some(interp.dispatch_minmaxpairs(target, "maxpairs", None))
    }),
    twin!(
        "SetHash",
        "maxpairs",
        TWIN_NULLARY,
        |interp, target, _args| Some(interp.dispatch_minmaxpairs(target, "maxpairs", None))
    ),
    twin!("unique", TWIN_DECLARED.or(RowFlags::CONSUMES), named: &["as", "expires", "with"], |interp, target, args| Some(
        interp.dispatch_unique(target, &args)
    )),
    twin!(
        "repeated",
        TWIN.or(RowFlags::CONSUMES),
        |interp, target, args| Some(interp.dispatch_repeated(target, &args))
    ),
    // `tail` of a receiver the pure row declines: a lazy list (which refuses
    // with `X::Cannot::Lazy`), a `Seq.new($iterator)` body, an instance, a
    // count that is a `Callable` or a `Whatever` (§9.186).
    // `tail` declares no adverb, so a named argument is ignored
    // (`(1, 2, 3).tail(:zzz)` is 3).
    twin!(
        "tail",
        TWIN_DECLARED.or(RowFlags::MRO_EARLY).or(RowFlags::CONSUMES),
        |interp, target, args| {
            let counts: Vec<Value> = args
                .into_iter()
                .filter(|arg| !arg.is_string_pair_value())
                .collect();
            // `Any.tail(n)` is `self.list.tail(n)`: an instance (a `CArray`, say)
            // counts from the end of its own list, not of itself.
            if matches!(
                target.view(),
                ValueView::Instance { .. } | ValueView::Mixin(..)
            ) && let Some(answer) = via_self_list_args(interp, &target, "tail", counts.clone())
            {
                return Some(answer);
            }
            Some(interp.dispatch_tail(target, &counts))
        }
    ),
    // `head(&callable)` / `head(*)` of a finite list (§9.186).
    twin!(
        "head",
        TWIN.or(RowFlags::MRO_EARLY),
        |interp, target, args| {
            match args.as_slice() {
                // `Nil` reads as 0, with a warning.
                [count] if count.is_nil() => Some(match interp.call_reader(count, "Int") {
                    Ok(count) => super::list::head(&target, &[count])?,
                    Err(error) => Err(error),
                }),
                // `(1..*).head(Inf)`: everything, which `*` says too.
                [count]
                    if matches!(count.view(), ValueView::Num(n) if n == f64::INFINITY)
                        && crate::builtins::is_infinite_range(&target) =>
                {
                    Some(interp.call_method_with_values(target, "head", vec![Value::WHATEVER]))
                }
                // `Any.head(&callable)` is `self.list.head(&callable)` too: an
                // instance counts from the end of its own list, not of itself
                // (`class C { multi method head(Int $n) }; C.new.head(*-1)`).
                [count]
                    if matches!(
                        count.view(),
                        ValueView::Whatever
                            | ValueView::Sub(_)
                            | ValueView::WeakSub(_)
                            | ValueView::Routine { .. }
                    ) && matches!(
                        target.view(),
                        ValueView::Instance { .. } | ValueView::Mixin(..)
                    ) =>
                {
                    via_self_list_args(interp, &target, "head", vec![count.clone()])
                }
                [count]
                    if matches!(
                        count.view(),
                        ValueView::Whatever
                            | ValueView::Sub(_)
                            | ValueView::WeakSub(_)
                            | ValueView::Routine { .. }
                    ) && !matches!(target.view(), ValueView::Instance { .. })
                        && !super::terminals::is_lazy_tail_target(&target) =>
                {
                    Some(interp.dispatch_head(target, count))
                }
                // `Any.head` is `self.list.head`: an instance (its `list` may be
                // its own) reads its list's first element (#13819).
                [] if matches!(target.view(), ValueView::Instance { .. }) => {
                    via_self_list(interp, &target, "head")
                }
                _ => None,
            }
        }
    ),
    // `Any.reverse` is `self.list.reverse`, for an instance the pure row
    // declines (#13819).
    twin!("reverse", TWIN_NULLARY, |interp, target, _args| {
        // A type object is left to the rows that answer or refuse it
        // (`Supply.reverse` must die).
        if !matches!(
            target.view(),
            ValueView::Instance { .. } | ValueView::Mixin(..)
        ) {
            return None;
        }
        via_self_list(interp, &target, "reverse")
    }),
    // `fmt` with a `Format` object, or over elements whose `.Str`/`.Numeric`
    // is user code, which the pure rows decline (§9.187).
    twin!(
        "fmt",
        TWIN_DECLARED.or(RowFlags::MRO_EARLY),
        |interp, target, args| {
            // A list, a hash or a pair formats what it holds, whatever `Str` a
            // role or a string mixed into it brings.
            if let ValueView::Mixin(inner, _) = target.view()
                && crate::builtins::formats_elements(inner)
            {
                let held = inner.as_ref().clone();
                return Some(interp.call_method_with_values(held, "fmt", args.to_vec()));
            }
            interp
                .dispatch_fmt_with_format(&target, &args)
                .or_else(|| interp.dispatch_fmt_with_user_coercion(&target, &args))
        }
    ),
    // `Mu.Capture` of a receiver whose pure answer is wrong: a user object (its
    // public attributes read through their accessor methods), a `Channel` or
    // `Supply` (drained), a list with a non-`Str` `Pair` key (stringified
    // through its `.Str`), a cat handle's lines (§9.187).
    twin!(
        "Mu",
        "Capture",
        TWIN_NULLARY
            .or(RowFlags::PREEMPTS_PURE)
            .or(RowFlags::MRO_EARLY),
        |interp, target, _args| interp.try_interpreter_capture(&target)
    ),
    // `Mu.so`/`not` of an object whose class declares its own `Bool`, which
    // decides them (Rakudo's `so` is `self.Bool`); the pure rows read the
    // built-in truth (§9.249).
    twin!(
        "Mu",
        "so",
        TWIN_NULLARY.or(RowFlags::PREEMPTS_PURE),
        |interp, target, _args| interp.truth_through_user_bool(&target, false)
    ),
    twin!(
        "Mu",
        "not",
        TWIN_NULLARY.or(RowFlags::PREEMPTS_PURE),
        |interp, target, _args| interp.truth_through_user_bool(&target, true)
    ),
    // `Mu.Bool` is `self.defined`, which the class may declare.
    twin!(
        "Mu",
        "Bool",
        TWIN_NULLARY.or(RowFlags::PREEMPTS_PURE),
        |interp, target, _args| Some(interp.truth_by_own_defined(&target)?.map(Value::truth))
    ),
    // `gist` of a collection holding a value whose rendering is user code,
    // which the pure rows decline (§9.188).
    twin!("List", "gist", TWIN_NULLARY, |interp, target, _args| interp
        .collection_gist_with_dispatch(&target)),
    twin!("Map", "gist", TWIN_NULLARY, |interp, target, _args| interp
        .collection_gist_with_dispatch(&target)),
    twin!(
        "Seq",
        "gist",
        TWIN_NULLARY.or(RowFlags::PULL_ONE),
        |interp, target, _args| interp.collection_gist_with_dispatch(&target)
    ),
    twin!("Capture", "gist", TWIN_NULLARY, |interp, target, _args| {
        interp.collection_gist_with_dispatch(&target)
    }),
    twin!("Pair", "gist", TWIN_NULLARY, |interp, target, _args| interp
        .collection_gist_with_dispatch(&target)),
    // `raku` of a collection holding a value whose rendering is user code,
    // which the pure `raku` rows decline (§9.194). The receiver keeps its
    // itemization: `$(...)` is part of the text.
    raku_twin!("List"),
    raku_twin!("Map"),
    raku_twin!("Seq"),
    raku_twin!("Pair"),
    raku_twin!("Capture"),
    raku_twin!("Set"),
    raku_twin!("SetHash"),
    raku_twin!("Bag"),
    raku_twin!("BagHash"),
    raku_twin!("Mix"),
    raku_twin!("MixHash"),
    // A Range with an object endpoint renders it through the endpoint's own
    // `.raku`; `Range.gist` is the same text (#20925).
    raku_twin!("Range"),
];

// These checks precede the ordinary `Any` rows. Several names already have
// a pure row and a late interpreter twin, so a separate catalog preserves
// the ordinary owner's fallback order.
pub(crate) static PREEMPTIVE_ROWS: &[MethodRow] = &[
    // User `list` methods change `Any`'s list-derived defaults.
    list_view_preempt!("kv"),
    list_view_preempt!("pairs"),
    list_view_preempt!("antipairs"),
    list_view_preempt!("keys"),
    list_view_preempt!("values"),
    list_view_preempt!("elems"),
    list_view_preempt!("Slip"),
    list_view_preempt!("Seq"),
    list_view_preempt!("Array"),
    list_view_preempt!("List"),
    list_view_preempt!("hash"),
    list_view_preempt!("any"),
    list_view_preempt!("all"),
    list_view_preempt!("one"),
    list_view_preempt!("none"),
    MethodRow {
        owner: "Any",
        name: "flat",
        arity: 0,
        handler: Handler::Interp(preempt_flat),
        flags: LIST_VIEW_PREEMPT,
        named: &[],
    },
];

/// Expand an Iterable element before the pure `flat` row sees it; otherwise
/// delegate through a user `list` when this is an instance. Both decisions
/// previously preceded the native table as method-name checks.
// Cost: O(1) to decline; otherwise O(n), n = elements expanded or listed.
fn preempt_flat(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() || !named.pairs().is_empty() {
        return None;
    }
    let holds_instance = !matches!(
        target.view(),
        ValueView::Array(
            _,
            crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList
        )
    ) && {
        let _structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, target);
        Interpreter::flat_may_hold_iterable_instance(target)
    };
    // A `Seq` just scanned goes to the flattener itself: the `flat` row would
    // scan it again.
    if holds_instance || matches!(target.view(), ValueView::Seq(_)) {
        match interp.user_shadows_builtin(target, crate::sym!("flat"), args) {
            Ok(true) => return None,
            Ok(false) => {}
            Err(err) => return Some(Err(err)),
        }
        if !holds_instance {
            return super::list_transform::flat_plain(target, &[]);
        }
        let read = crate::value::container_read::read_operand(target.clone());
        return match interp.expand_iterable_instances(&read) {
            Ok(Some(expanded)) => super::list_transform::flat_plain(&expanded, &[]),
            Ok(None) => super::list_transform::flat_plain(target, &[]),
            Err(err) => Some(Err(err)),
        };
    }
    interp
        .try_any_list_view_method(target, "flat", args)
        .transpose()
}

/// `self.list.METHOD` for an instance: its `list` (a user one, or `Any`'s
/// one-element list of itself), then `method` on that. `None` when the
/// instance's `list` answers an instance, which would recurse.
// Cost: O(1) plus the two calls'.
fn via_self_list(
    interp: &mut Interpreter,
    target: &Value,
    method: &str,
) -> Option<Result<Value, RuntimeError>> {
    via_self_list_args(interp, target, method, Vec::new())
}

/// [`via_self_list`] for a method that takes arguments (`.tail(2)`).
// Cost: O(1) plus the two calls'.
fn via_self_list_args(
    interp: &mut Interpreter,
    target: &Value,
    method: &str,
    args: Vec<Value>,
) -> Option<Result<Value, RuntimeError>> {
    let list = match interp.call_method_with_values(target.clone(), "list", Vec::new()) {
        Ok(list) => list,
        Err(e) => return Some(Err(e)),
    };
    if matches!(list.view(), ValueView::Instance { .. }) {
        return None;
    }
    Some(interp.call_method_with_values(list, method, args))
}
