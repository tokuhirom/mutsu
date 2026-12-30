//! The rows of `HyperSeq` and `RaceSeq` (ADR-11276 §9.137): `hyper`, `race`,
//! `configuration`, `is-lazy`, `iterator`, `map`, `grep` and `raku`.
//!
//! Their bodies were a by-name block in `call_method_with_values`. Both kinds
//! have an opaque dispatch shape (`DispatchShape::is_opaque`), so every call
//! entry reaches the rows through the table; every other method of a hyper or race sequence still reads it as its
//! `List`, as Rakudo's do through `self.List`.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::value::{HyperRead, RuntimeError, Value};

type Answer = Option<Result<Value, RuntimeError>>;

/// The owners of a hyper or race sequence's rows (its opaque shape's);
/// `None` for any other value.
// Cost: O(1), a tag probe.
pub(crate) fn owners_of(target: &Value) -> Option<&'static [&'static str]> {
    use crate::value::DispatchShape;
    match target.receiver_shape()? {
        shape @ (DispatchShape::HyperSeq | DispatchShape::RaceSeq) => shape.opaque_owners(),
        _ => None,
    }
}

const OWN: RowFlags = RowFlags::ANY_ARGS.or(RowFlags::OBJECT_ARGS);

macro_rules! rows {
    ($owner:literal) => {
        [
            MethodRow {
                owner: $owner,
                name: "hyper",
                arity: 0,
                handler: Handler::Interp(hyper),
                flags: OWN.or(RowFlags::ANY_NAMED),
                named: &[],
            },
            MethodRow {
                owner: $owner,
                name: "race",
                arity: 0,
                handler: Handler::Interp(race),
                flags: OWN.or(RowFlags::ANY_NAMED),
                named: &[],
            },
            MethodRow {
                owner: $owner,
                name: "configuration",
                arity: 0,
                handler: Handler::Interp(configuration),
                flags: OWN,
                named: &[],
            },
            MethodRow {
                owner: $owner,
                name: "raku",
                arity: 0,
                handler: Handler::Interp(raku),
                flags: OWN,
                named: &[],
            },
            MethodRow {
                owner: $owner,
                name: "is-lazy",
                arity: 0,
                handler: Handler::Interp(is_lazy),
                flags: OWN,
                named: &[],
            },
            MethodRow {
                owner: $owner,
                name: "iterator",
                arity: 0,
                handler: Handler::Interp(iterator),
                flags: OWN,
                named: &[],
            },
            MethodRow {
                owner: $owner,
                name: "map",
                arity: 0,
                handler: Handler::Interp(map),
                flags: OWN.or(RowFlags::SLURPY),
                named: crate::builtins::method_table::MAP_NAMED,
            },
            MethodRow {
                owner: $owner,
                name: "grep",
                arity: 0,
                handler: Handler::Interp(grep),
                flags: OWN.or(RowFlags::SLURPY).or(RowFlags::ANY_NAMED),
                named: &[],
            },
        ]
    };
}

static HYPER: [MethodRow; 8] = rows!("HyperSeq");
static RACE: [MethodRow; 8] = rows!("RaceSeq");
pub(super) static HYPER_ROWS: &[MethodRow] = &HYPER;
pub(super) static RACE_ROWS: &[MethodRow] = &RACE;

/// The methods a hyper or race sequence answers as itself rather than as its
/// `List`: `Mu`'s type and identity introspection, and its truth. Rakudo's `HyperSeq` and
/// `RaceSeq` reach every other method through `self.List`, but these are
/// `Mu`'s and see the sequence (`(1..3).hyper.isa(HyperSeq)` is `True`,
/// `.isa(List)` is `False`).
const ANSWERS_AS_ITSELF: [&str; 15] = [
    "WHAT", "^name", "isa", "does", "defined", "DEFINITE", "WHICH", "WHERE", "item", "Bool", "so",
    "not", "raku", "perl", "can",
];

/// Whether a call of `method` on a hyper or race sequence reads the sequence
/// itself (see [`ANSWERS_AS_ITSELF`]) rather than its `List`.
// Cost: O(n), n = 15 names.
pub(crate) fn answers_as_itself(method: &str) -> bool {
    method.starts_with('^') || ANSWERS_AS_ITSELF.contains(&method)
}

/// How a call of `method` reads the elements of the sequence (measured with
/// rakudo 2026.11 for each name, #24283); `None` for a method that leaves the
/// one iterator alone.
// Cost: O(1), a match on the name.
fn read_by(method: &str) -> Option<HyperRead> {
    Some(match method {
        // `Sequence` answers these from `.cache`.
        "cache" | "gist" | "Str" | "Stringy" | "Numeric" | "AT-POS" | "EXISTS-POS" | "fmt"
        | "Int" | "Real" => HyperRead::Cache,
        "Array" | "Seq" | "eager" | "lazy" | "serial" | "flat" | "slice" | "sum" | "min"
        | "max" | "minmax" | "sort" | "unique" | "repeated" | "squish" | "head" | "tail"
        | "skip" | "first" | "batch" | "rotor" | "toggle" | "are" | "classify" | "any" | "all"
        | "none" | "one" | "deepmap" | "duckmap" | "nodemap" | "Set" | "SetHash" | "Bag"
        | "BagHash" | "Mix" | "MixHash" | "Hash" | "Map" => HyperRead::Iterator,
        "sink" | "invert" | "Capture" | "tree" | "raku" | "perl" | "can" => return None,
        _ => HyperRead::List,
    })
}

/// Whether `method` is one of `Cool` that `HyperSeq` and `RaceSeq`, which are
/// not `Cool`, do not have (`Cool.^methods` without `HyperSeq.^can`, rakudo
/// 2026.11).
// Cost: O(1), a match on the name.
fn only_cool_has(method: &str) -> bool {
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
            | "atan2"
            | "atanh"
            | "ceiling"
            | "chars"
            | "chomp"
            | "chop"
            | "chr"
            | "cis"
            | "codes"
            | "comb"
            | "Complex"
            | "conj"
            | "contains"
            | "cos"
            | "cosec"
            | "cosech"
            | "cosh"
            | "cotan"
            | "cotanh"
            | "encode"
            | "ends-with"
            | "EVAL"
            | "exp"
            | "FatRat"
            | "fc"
            | "flip"
            | "floor"
            | "indent"
            | "index"
            | "indices"
            | "IO"
            | "is-prime"
            | "lc"
            | "lines"
            | "log"
            | "log10"
            | "log2"
            | "NFC"
            | "NFD"
            | "NFKC"
            | "NFKD"
            | "Num"
            | "ord"
            | "ords"
            | "parse-names"
            | "path"
            | "rand"
            | "Rat"
            | "rindex"
            | "roots"
            | "round"
            | "samecase"
            | "samemark"
            | "samespace"
            | "sec"
            | "sech"
            | "sign"
            | "sin"
            | "sinh"
            | "sprintf"
            | "sqrt"
            | "starts-with"
            | "subst"
            | "subst-mutate"
            | "substr"
            | "substr-eq"
            | "substr-rw"
            | "tan"
            | "tanh"
            | "tc"
            | "tclc"
            | "trans"
            | "trim"
            | "trim-leading"
            | "trim-trailing"
            | "truncate"
            | "uc"
            | "UInt"
            | "unimatch"
            | "uniname"
            | "uninames"
            | "uniparse"
            | "uniprop"
            | "uniprops"
            | "unival"
            | "univals"
            | "unpolar"
            | "Version"
            | "wordcase"
            | "words"
    )
}

/// The invocant a call of `method` on `target` reaches: the `List` of a hyper
/// or race sequence for a method the sequence does not answer itself, also of
/// one held in a `$`. The caller has run a pending stage. A sequence whose
/// one iterator is gone throws `X::Seq::Consumed`.
// Cost: O(n), n = elements of the sequence; O(1) for any other target.
pub(crate) fn invocant(target: Value, method: &str) -> Result<Value, RuntimeError> {
    use crate::value::ValueView;
    let list = |held: &Value| match held.view() {
        ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
            if only_cool_has(method) {
                let class = crate::value::types::what_type_name(held);
                return Err(crate::runtime::did_you_mean::method_not_found(
                    method, &class,
                ));
            }
            if read_by(method).is_some_and(|read| !items.read_hyper(read)) {
                return Err(consumed_error(held));
            }
            if method == "serial" {
                return Ok(Some(Value::seq(items.to_vec())));
            }
            Ok(Some(Value::array_with_kind(
                Value::array_arc(items.to_vec()),
                crate::value::ArrayKind::List,
            )))
        }
        _ => Ok(None),
    };
    let seen = match target.view() {
        ValueView::HyperSeq(_) | ValueView::RaceSeq(_) if !answers_as_itself(method) => {
            list(&target)?
        }
        ValueView::Scalar(held) if !answers_as_itself(method) && !declares(method) => list(held)?,
        _ => None,
    };
    Ok(seen.unwrap_or(target))
}

/// The refusal to read the hyper or race sequence `target` again.
// Cost: O(1).
pub(crate) fn consumed_error(target: &Value) -> RuntimeError {
    let hyper = matches!(target.view(), crate::value::ValueView::HyperSeq(_));
    crate::value::seq_consumed_error_for(if hyper { "HyperSeq" } else { "RaceSeq" })
}

/// Whether `method` is one a hyper or race sequence declares itself: it reads
/// the sequence as it is, also one whose `.map` has not run yet.
// Cost: O(r), r = the eight rows.
pub(crate) fn declares(method: &str) -> bool {
    HYPER.iter().any(|row| row.name == method)
}

/// A lazy `.hyper` / `.race` (#13918) is a `LazyList` that reports
/// `HyperSeq`, so the owner walk reaches these rows with it: they hold a
/// settled body, so they decline and the lazy step answers.
// Cost: O(1).
fn lazy_hyper(t: &Value) -> bool {
    matches!(t.view(), crate::value::ValueView::LazyList(_))
}

/// The call's arguments as the routines take them.
// Cost: O(a), a = arguments of the call.
fn joined(args: &[Value], named: Named<'_>) -> Vec<Value> {
    let mut all = Vec::with_capacity(args.len() + named.pairs().len());
    all.extend(args.iter().cloned());
    all.extend(named.pairs().iter().cloned());
    all
}

// Cost: O(1).
fn hyper(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    if lazy_hyper(t) {
        return None;
    }
    Some(i.hyper_seq_rewrap(t, true))
}

// Cost: O(1).
fn race(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    if lazy_hyper(t) {
        return None;
    }
    Some(i.hyper_seq_rewrap(t, false))
}

// Cost: O(1).
fn configuration(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    if lazy_hyper(t) {
        return None;
    }
    Some(i.hyper_seq_configuration(t))
}

/// `raku`: Rakudo's `Mu.raku` over the configuration, reading no element, so
/// an infinite (lazy) hyper sequence renders too (#18690).
// Cost: O(1).
fn raku(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    use crate::value::{HyperKind, ValueView, hyper_config};
    let rendered = match t.view() {
        ValueView::LazyList(list) => match list.hyper_kind() {
            HyperKind::Hyper => hyper_config::seq_raku(true, list.hyper_config()),
            HyperKind::Race => hyper_config::seq_raku(false, list.hyper_config()),
            HyperKind::Plain => return None,
        },
        _ => crate::value::raku_repr::raku_value(t),
    };
    Some(Ok(Value::str(rendered)))
}

// Cost: O(1).
fn is_lazy(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    if lazy_hyper(t) {
        return None;
    }
    Some(Ok(Value::FALSE))
}

// Cost: O(n), n = elements of the sequence.
fn iterator(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    if lazy_hyper(t) {
        return None;
    }
    Some(i.hyper_seq_iterator(t))
}

// Cost: O(n), n = elements of the sequence (one mapper call each).
fn map(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    if lazy_hyper(t) {
        return None;
    }
    Some(i.hyper_seq_map_grep(t, "map", joined(args, named)))
}

// Cost: O(n), n = elements of the sequence (one test call each).
fn grep(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    if lazy_hyper(t) {
        return None;
    }
    Some(i.hyper_seq_map_grep(t, "grep", joined(args, named)))
}
