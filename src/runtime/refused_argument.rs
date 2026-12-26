//! The arguments a built-in method has no candidate for (#24403): `5.max(2)`,
//! `"a".index(*)`, `$date.earlier(2)`. mutsu's rows read whatever they are
//! given, so the call is refused before they run, as Rakudo's dispatch does.
//!
//! A list given for a number or a string is no such argument: a `Cool`
//! parameter coerces it (`"abc".chop((1, 2))` removes two characters).

use super::methods_signature_errors::{
    builtin_method_no_match, builtin_type_declares, make_multi_no_match_error_detailed,
};
use super::*;
use std::borrow::Cow;

/// What a built-in method takes as its first positional argument, where that
/// leaves out values its rows would read.
#[derive(Clone, Copy, PartialEq)]
enum Takes {
    /// A `Callable`.
    Code,
    /// An `Int`, not coerced.
    Integer,
    /// The name of a Unicode property.
    PropertyName,
    /// A test: something to call or to look an element up in.
    Test,
    /// As [`Takes::Test`], for a method that adds to its hash.
    Lookup,
    /// A list of time units.
    TimeUnits,
    /// Anything but what has no text (see [`has_no_text`]), which none of its
    /// candidates takes.
    Text,
    /// As [`Takes::Text`], in this method of the invocant's `Str`, which gets
    /// this named argument too.
    TextOf(&'static str, &'static str),
    /// The closures of `tree`, one for each level of the list.
    Closures,
    /// Numbers, read by this method, or lists of them.
    Numbers(&'static str),
    /// Two values of `Int`, not coerced.
    Modulus,
    /// A radix, which only an `Int`'s candidates tell from other values.
    Radix,
    /// Anything it can call this method of, which what has no text lacks.
    Coerced(&'static str),
    /// As a `Numeric` invocant's [`Takes::Text`], and any other's
    /// [`Takes::Coerced`] with `Numeric`.
    Operand,
    /// No positional argument at all.
    Nothing,
    /// A string, which it hands on as a native one.
    NativeText,
    /// A `Real`, once the invocant is a `Numeric`.
    Angle,
    /// What becomes a `Real`.
    Scale,
    /// What the parameter of this name and type binds.
    Parameter(&'static str, &'static str),
}

/// What the built-in method `method` takes; `None` when its rows refuse what
/// Rakudo refuses, or there is nothing to refuse.
// Cost: O(1).
fn takes(method: Symbol) -> Option<Takes> {
    use Takes::*;
    if crate::sym_in!(
        method,
        "max" | "min" | "minmax" | "reduce" | "produce" | "duckmap" | "deepmap" | "nodemap" | "flatmap"
    ) {
        Some(Code)
    } else if crate::sym_in!(
        method,
        "contains" | "starts-with" | "ends-with" | "index" | "rindex" | "indices" | "fmt" | "chomp"
            | "samecase" | "samemark" | "samespace" | "comb"
    ) {
        Some(Text)
    } else if crate::sym_in!(method, "uniprop" | "uniprops" | "unimatch") {
        Some(PropertyName)
    } else if crate::sym_in!(method, "classify" | "categorize") {
        Some(Test)
    } else if crate::sym_in!(method, "earlier" | "later") {
        Some(TimeUnits)
    } else if crate::sym_in!(method, "batch") {
        Some(Integer)
    } else if crate::sym_in!(method, "match") {
        Some(TextOf("match", ""))
    } else if crate::sym_in!(method, "split") {
        Some(TextOf("split", ""))
    } else if crate::sym_in!(method, "subst") {
        Some(TextOf("match", ", :g(Any)"))
    } else if crate::sym_in!(method, "tree") {
        Some(Closures)
    } else if crate::sym_in!(method, "rotor") {
        Some(Numbers("Real"))
    } else if crate::sym_in!(method, "slice") {
        Some(Numbers("Numeric"))
    } else if crate::sym_in!(method, "classify-list" | "categorize-list") {
        Some(Lookup)
    } else if crate::sym_in!(method, "chop" | "substr" | "combinations" | "indent" | "skip") {
        Some(Coerced("Int"))
    } else if crate::sym_in!(method, "exp" | "tail" | "pick" | "roll") {
        Some(Coerced("Numeric"))
    } else if crate::sym_in!(method, "expmod") {
        Some(Modulus)
    } else if crate::sym_in!(method, "base") {
        Some(Radix)
    } else if crate::sym_in!(method, "clone") {
        Some(Nothing)
    } else if crate::sym_in!(method, "unpolar") {
        Some(Angle)
    } else if crate::sym_in!(
        method,
        "can" | "yyyy-mm-dd" | "mm-dd-yyyy" | "dd-mm-yyyy" | "mm-dd" | "yyyy-mm"
    ) {
        Some(NativeText)
    } else if crate::sym_in!(method, "polymod" | "head") {
        Some(Coerced("Real"))
    } else if crate::sym_in!(method, "log" | "atan2") {
        Some(Operand)
    } else if crate::sym_in!(method, "round") {
        Some(Scale)
    } else if crate::sym_in!(method, "join") {
        Some(Parameter("$separator", "Str(Cool)"))
    } else if crate::sym_in!(method, "rotate") {
        Some(Parameter("$rotate", "Int(Cool)"))
    } else if crate::sym_in!(method, "roots") {
        Some(Parameter("$n", "Cool"))
    } else {
        None
    }
}

/// How many positional arguments the built-in method `method` takes at most;
/// `None` when its rows count them, or it takes any number.
// Cost: O(1).
fn most_positionals(method: Symbol) -> Option<usize> {
    if crate::sym_in!(
        method,
        "tail" | "first" | "grep" | "max" | "min" | "minmax" | "batch" | "join" | "log" | "roots" | "combinations" | "chomp" | "chop" | "exp"
            | "indent" | "samecase" | "samemark" | "samespace"
    ) {
        Some(1)
    } else if crate::sym_in!(method, "unique" | "repeated") {
        Some(0)
    } else {
        None
    }
}

/// Whether `args` hold more than `most` positional ones.
// Cost: O(1) unless there are more than `most` arguments; then O(a), a =
// arguments.
fn has_extra(args: &[Value], most: usize) -> bool {
    args.len() > most && positional(args, most).is_some()
}

/// The coercion a built-in applies to a list among its arguments, where its
/// rows take a number or a string only.
// Cost: O(1).
fn list_reader(method: Symbol) -> Option<&'static str> {
    if crate::sym_in!(method, "chop" | "indent" | "head" | "rotate" | "base") {
        Some("Int")
    } else if crate::sym_in!(method, "round") {
        Some("Real")
    } else if crate::sym_in!(
        method,
        "join" | "samecase" | "samemark" | "samespace" | "chomp"
    ) {
        Some("Str")
    } else {
        None
    }
}

/// Whether `value` is a collection, whose number is that of its elements.
// Cost: O(1).
pub(crate) fn is_list(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Array(..)
            | ValueView::Seq(_)
            | ValueView::LazyList(_)
            | ValueView::Hash(_)
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. }
    ) || is_quant_hash(value)
}

/// Whether `value` is no `Cool`, so that no candidate reads it as a text: a
/// `Whatever`, a pair, a block or a routine. A `Regex` is what the text
/// methods look for.
// Cost: O(1).
pub(super) fn has_no_text(value: &Value) -> bool {
    match value.view() {
        ValueView::Whatever | ValueView::ValuePair(..) => true,
        // A named regex is a routine here too.
        ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. } => {
            !Interpreter::is_regex_like_value(value)
        }
        _ => false,
    }
}

/// Whether the `Whatever` or the code `value` is one the built-in method
/// `method` reads: `$text.indent(*)`, `$text.substr(*-2)`.
// Cost: O(1).
fn reads_as_such(method: Symbol, value: &Value) -> bool {
    match value.view() {
        ValueView::Whatever => {
            crate::sym_in!(method, "indent" | "head" | "tail" | "skip" | "pick" | "roll")
        }
        ValueView::ValuePair(..) => false,
        _ => crate::sym_in!(method, "substr" | "head" | "tail" | "skip" | "pick"),
    }
}

/// Whether `value` is a `Set`, a `Bag` or a `Mix`, mutable or not.
// Cost: O(1).
fn is_quant_hash(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
    )
}

/// Whether `value` is one that can be called, or that only its class can tell.
// Cost: O(1).
pub(crate) fn may_be_callable(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Sub(_)
            | ValueView::WeakSub(_)
            | ValueView::Routine { .. }
            | ValueView::Regex(_)
            | ValueView::RegexWithAdverbs(_)
            | ValueView::Instance { .. }
            | ValueView::Mixin(..)
            | ValueView::CustomTypeInstance(_)
            | ValueView::Junction { .. }
            | ValueView::Proxy { .. }
    )
}

/// The positional argument `at`, without the variable that holds it.
// Cost: O(a), a = arguments.
fn positional(args: &[Value], at: usize) -> Option<Cow<'_, Value>> {
    let arg = args
        .iter()
        .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
        .nth(at)?;
    Some(if arg.is_container_ref() {
        Cow::Owned(arg.deref_container().descalarize().clone())
    } else {
        Cow::Borrowed(arg.descalarize())
    })
}

/// Whether the second positional argument of `method` is a position, which a
/// `Whatever` cannot be.
// Cost: O(1).
fn has_position(method: Symbol) -> bool {
    crate::sym_in!(method, "contains" | "index" | "rindex" | "indices")
}

/// Whether the count or position `number` of the built-in method `method` is
/// no `Int`. An endless count takes everything.
// Cost: O(1).
fn has_no_int(method: Symbol, number: f64) -> bool {
    if crate::sym_in!(method, "rotate" | "skip" | "combinations" | "substr") {
        !number.is_finite()
    } else if crate::sym_in!(method, "tail" | "pick" | "roll") {
        number.is_nan() || number == f64::NEG_INFINITY
    } else {
        crate::sym_in!(method, "head") && number.is_nan()
    }
}

/// What [`may_refuse`] asks about a method's name, computed once per name.
mod name_bits {
    /// [`super::takes`] knows the method.
    pub(super) const TAKES: u16 = 1 << 0;
    /// It refuses some number or string, not only a `Whatever`.
    pub(super) const STRICT: u16 = 1 << 1;
    /// [`super::list_reader`] knows the method.
    pub(super) const LIST: u16 = 1 << 2;
    /// Its second argument matters too.
    pub(super) const SECOND: u16 = 1 << 3;
    /// Its argument is a scale, which every value without a number fails.
    pub(super) const SCALE: u16 = 1 << 4;
    /// [`super::most_positionals`] knows the method.
    pub(super) const COUNTED: u16 = 1 << 5;
    /// [`super::has_no_int`] knows the method.
    pub(super) const FINITE: u16 = 1 << 6;
    /// [`super::undefined_argument::reads_type_objects`] holds.
    pub(super) const UNDEFINED: u16 = 1 << 7;
}

// Cost: O(1) after the first call for a name.
fn name_bits_of(method: Symbol) -> u16 {
    static NAMES: crate::symbol::SymbolMemo = crate::symbol::SymbolMemo::new();
    NAMES.get(method, |name| {
        let method = Symbol::intern(name);
        let takes = takes(method);
        let strict = matches!(
            takes,
            Some(
                Takes::Code
                    | Takes::Integer
                    | Takes::PropertyName
                    | Takes::Test
                    | Takes::Lookup
                    | Takes::Closures
                    | Takes::Numbers(_)
                    | Takes::Modulus
                    | Takes::TimeUnits
                    | Takes::Nothing
                    | Takes::NativeText
                    | Takes::Angle
            )
        );
        let mut bits = 0;
        for (holds, bit) in [
            (takes.is_some(), name_bits::TAKES),
            (strict, name_bits::STRICT),
            (list_reader(method).is_some(), name_bits::LIST),
            (matches!(takes, Some(Takes::Scale)), name_bits::SCALE),
            (most_positionals(method).is_some(), name_bits::COUNTED),
            (has_no_int(method, f64::NAN), name_bits::FINITE),
            (
                undefined_argument::reads_type_objects(method),
                name_bits::UNDEFINED,
            ),
            (
                has_position(method) || method == crate::sym!("substr"),
                name_bits::SECOND,
            ),
        ] {
            if holds {
                bits |= bit;
            }
        }
        bits
    })
}

/// Whether the built-in method `method` refuses some argument or coerces a
/// list among them.
// Cost: O(1).
pub(super) fn judges(method: Symbol) -> bool {
    name_bits_of(method) != 0
}

/// Whether a call of the built-in method `method` with `args` may be one that
/// is refused, or one with a list to coerce.
// Cost: O(a), a = arguments.
#[inline]
pub(super) fn may_refuse(method: Symbol, args: &[Value]) -> bool {
    let bits = name_bits_of(method);
    if bits == 0 {
        return false;
    }
    if bits & name_bits::COUNTED != 0
        && most_positionals(method).is_some_and(|most| has_extra(args, most))
    {
        return true;
    }
    if bits & name_bits::UNDEFINED != 0 && undefined_argument::has_type_object(args) {
        return true;
    }
    let Some(first) = positional(args, 0) else {
        return false;
    };
    if bits & name_bits::FINITE != 0
        && matches!(first.view(), ValueView::Num(count) if has_no_int(method, count))
    {
        return true;
    }
    if bits & name_bits::SECOND != 0
        && args.len() > 1
        && let Some(second) = positional(args, 1)
        // The length of `.substr($from, *)` may be a `Whatever`.
        && (matches!(second.view(), ValueView::Whatever) && has_position(method)
            || is_list(&second))
    {
        return true;
    }
    if bits & name_bits::STRICT == 0 {
        return bits & name_bits::TAKES != 0 && has_no_text(&first)
            || bits & name_bits::LIST != 0 && is_list(&first)
            || bits & name_bits::SCALE != 0 && crate::runtime::utils::has_no_number(&first);
    }
    match takes(method) {
        Some(Takes::Code | Takes::Test | Takes::Lookup | Takes::TimeUnits) => {
            !may_be_callable(&first)
        }
        Some(Takes::Numbers(_)) => args.iter().any(|arg| !matches!(arg.view(), ValueView::Int(_))),
        Some(Takes::Modulus) => args.iter().any(|arg| !matches!(arg.view(), ValueView::Int(_))),
        Some(Takes::Integer) => !matches!(first.view(), ValueView::Int(_)),
        Some(Takes::PropertyName | Takes::NativeText) => {
            !first.is_str_value() || has_extra(args, 1)
        }
        Some(Takes::Angle) => !matches!(first.view(), ValueView::Int(_) | ValueView::Num(_)),
        _ => true,
    }
}

impl Interpreter {
    /// The error of a call of the built-in method `method` on `target` whose
    /// first positional argument no candidate takes; `None` when one does.
    // Cost: O(a) and a type check, a = arguments; then the message's length.
    pub(super) fn argument_refusal(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Option<RuntimeError> {
        let first = positional(args, 0)?.into_owned();
        if matches!(first.view(), ValueView::Junction { .. }) {
            return None;
        }
        // `Bag.roll(* div 2)` calls the code with the total.
        if crate::sym_in!(method, "roll")
            && is_quant_hash(target)
            && may_be_callable(&first)
        {
            return None;
        }
        let unreadable = has_no_text(&first) && !reads_as_such(method, &first);
        let target = target.deref_container();
        let target = target.descalarize();
        if matches!(target.view(), ValueView::Nil | ValueView::Junction { .. }) {
            return None;
        }
        if most_positionals(method).is_some_and(|most| has_extra(args, most))
            && !self.type_matches_value("Supply", target)
        {
            use crate::runtime::types::arity_message::too_many_positionals;
            let name = method.as_str();
            return super::methods_signature_errors::builtin_multi_arity_mismatch(
                target, name, args,
            )
            .or_else(|| {
                // `Range.first` is no multi.
                (target.is_range() && name == "first").then(|| {
                    let got = args.iter().filter(|arg| !arg.is_string_pair_value()).count() + 1;
                    RuntimeError::new(too_many_positionals(2, 2, got))
                })
            });
        }
        let takes = takes(method)?;
        if takes == Takes::Closures {
            return self.tree_refusal(target, args);
        }
        // A type object answers in its own way.
        if matches!(
            target.view(),
            ValueView::Package(_)
        ) {
            return None;
        }
        // `Set` is no `Cool`, and a class of the program answers for itself.
        if !builtin_type_declares(target, method.as_str()) {
            return None;
        }
        // A `Supply`'s methods are its own, not multis.
        if !target.is_str_value() && self.type_matches_value("Supply", target) {
            return (crate::sym_in!(method, "max" | "min" | "minmax")
                && !self.type_matches_value("Callable", &first))
            .then(|| self.typecheck_binding_parameter_failure("&by", "Callable", &first));
        }
        if let ValueView::Num(count) = first.view()
            && has_no_int(method, count)
        {
            // Nothing to turn, to skip or to take, so the count is not read.
            let empty = target
                .as_list_items()
                .is_some_and(|items| items.is_empty());
            let unread = if crate::sym_in!(method, "pick" | "roll") {
                // `-Inf` is no positive count, which a Set asks first.
                !count.is_nan()
                    && (empty
                        || matches!(target.view(), ValueView::Set(..))
                        || method == crate::sym!("pick")
                            && matches!(target.view(), ValueView::Mix(..))
                        || method == crate::sym!("roll")
                            && matches!(target.view(), ValueView::Hash(_)))
            } else {
                empty && crate::sym_in!(method, "rotate" | "skip" | "tail")
            };
            return (!unread).then(|| RuntimeError::cannot_convert_number(count, "Int"));
        }
        let no_candidate = || builtin_method_no_match(target, method.as_str(), args);
        if has_position(method)
            && positional(args, 1).is_some_and(|at| matches!(at.view(), ValueView::Whatever))
        {
            return Some(no_candidate());
        }
        let no_coercion = |reader: &str| builtin_method_no_match(&first, reader, &[]);
        match takes {
            Takes::Code => (!self.type_matches_value("Callable", &first)).then(no_candidate),
            Takes::Integer => (!self.type_matches_value("Int", &first)).then(no_candidate),
            Takes::TimeUnits if !self.type_matches_value("Dateish", target) => None,
            Takes::TimeUnits => match first.view() {
                ValueView::Array(units, _) => units
                    .iter()
                    .find(|unit| !self.type_matches_value("Pair", unit))
                    .map(|unit| {
                        let unit = unit.to_string_value();
                        RuntimeError::new(format!("Can not use a {unit} as a time unit"))
                    }),
                _ => (!self.type_matches_value("Positional", &first)).then(no_candidate),
            },
            Takes::Nothing => Some(no_candidate()),
            // `Metamodel::ClassHOW.can` takes the type before the name.
            Takes::NativeText if positional(args, 1).is_some() => None,
            Takes::NativeText => (!self.type_matches_value("Str", &first)).then(|| {
                RuntimeError::new(format!(
                    "This type cannot unbox to a native string: P6opaque, {}",
                    crate::value::what_type_name(&first)
                ))
            }),
            Takes::PropertyName => {
                let second = positional(args, 1).filter(|_| crate::sym_in!(method, "unimatch"));
                std::iter::once(&first)
                    .chain(second.as_deref())
                    .any(|name| {
                        matches!(name.view(), ValueView::Package(_))
                            || !self.type_matches_value("Str", name)
                    })
                    .then(no_candidate)
            }
            // Nothing can be added to an immutable one, whatever the test.
            Takes::Lookup
                if matches!(
                    target.view(),
                    ValueView::Bag(_, false) | ValueView::Mix(_, false)
                ) =>
            {
                None
            }
            Takes::Lookup => (!["Callable", "Associative", "Iterable"]
                .iter()
                .any(|kind| self.type_matches_value(kind, &first)))
            .then(no_candidate),
            Takes::Closures => None,
            Takes::Numbers(reader) => {
                // `rotor` takes a `*`, and a pair of a length and a gap.
                let lengths = reader == "Real";
                let mut numbers = args
                    .iter()
                    .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
                    .map(|arg| arg.deref_container().descalarize().clone());
                // The indices are read one by one, up to the first past the end.
                let elems = match target.view() {
                    ValueView::Array(items, _) => items.len(),
                    ValueView::Hash(items) => items.len(),
                    _ if self.type_matches_value("Iterable", target) => usize::MAX,
                    _ => 1,
                };
                let past_end = std::cell::Cell::new(false);
                let mut read = numbers.by_ref().take_while(|_| !past_end.get());
                read.find_map(|number| match number.view() {
                    ValueView::Int(index) if !lengths => {
                        past_end.set(usize::try_from(index).is_ok_and(|index| index >= elems));
                        None
                    }
                    ValueView::Whatever | ValueView::ValuePair(..) if lengths => None,
                    ValueView::Str(_) if !lengths => {
                        crate::runtime::utils::check_str_numeric(&number).err()
                    }
                    _ => has_no_text(&number)
                        .then(|| builtin_method_no_match(&number, reader, &[])),
                })
            }
            Takes::Modulus if !self.type_matches_value("Int", target) => None,
            Takes::Modulus => ["base", "mod"].iter().enumerate().find_map(|(at, name)| {
                let number = positional(args, at)?.into_owned();
                (!self.type_matches_value("Int", &number))
                    .then(|| self.typecheck_binding_parameter_failure(name, "Int", &number))
            }),
            Takes::Test => {
                let plain = matches!(
                    first.view(),
                    ValueView::Int(_)
                        | ValueView::BigInt(_)
                        | ValueView::Num(_)
                        | ValueView::Rat(..)
                        | ValueView::Str(_)
                        | ValueView::Bool(_)
                );
                plain.then(|| {
                    let profile = format!("{}:D, List:D, :as(Callable)", crate::value::what_type_name(&first));
                    make_multi_no_match_error_detailed(
                        &format!("{method}-list"),
                        "Hash[Mu,Mu,Any]",
                        true,
                        &profile,
                        &[],
                    )
                })
            }
            Takes::Angle if self.type_matches_value("Numeric", target) => {
                (!self.type_matches_value("Real", &first))
                    .then(|| self.typecheck_binding_parameter_failure("$angle", "Real", &first))
            }
            // `Real.round(Real(Any) $scale)`.
            Takes::Scale
                if !unreadable
                    && crate::runtime::utils::has_no_number(&first)
                    && self.type_matches_value("Numeric", target) =>
            {
                Some(types::coerce_impossible_error("Real", &first))
            }
            _ if !unreadable => None,
            Takes::Angle => Some(no_coercion("Numeric")),
            Takes::Text => Some(no_candidate()),
            // An `IO::Path` reads its file first.
            Takes::TextOf(..) if self.type_matches_value("IO::Path", target) => None,
            Takes::TextOf(inner, "") => {
                let text = Value::str_from("");
                let is_text = self.type_matches_value("Str", target);
                let target = if is_text { target } else { &text };
                Some(builtin_method_no_match(target, inner, args))
            }
            Takes::TextOf(inner, named) => {
                let given = crate::value::what_type_name(&first);
                let profile = format!("{given}:D{named}");
                Some(make_multi_no_match_error_detailed(inner, "Str", true, &profile, &[]))
            }
            // The invocant is read first (`"abc".polymod(*)`).
            Takes::Coerced("Real")
                if crate::sym_in!(method, "polymod") && target.is_str_value() =>
            {
                None
            }
            Takes::Radix if self.type_matches_value("Int", target) => Some(no_candidate()),
            Takes::Radix if !self.type_matches_value("Numeric", target) => None,
            Takes::Radix => Some(self.typecheck_binding_parameter_failure("$base", "Int", &first)),
            Takes::Coerced("Real")
                if crate::sym_in!(method, "polymod")
                    && !self.type_matches_value("Int", target) =>
            {
                Some(no_coercion("Numeric"))
            }
            Takes::Scale
                if !self.type_matches_value("Numeric", target)
                    && !self.type_matches_value("Iterable", target) =>
            {
                None
            }
            // `Blob` and `Seq` have a `join` that takes anything.
            Takes::Parameter("$separator", _)
                if matches!(target.view(), ValueView::Seq(_))
                    || self.type_matches_value("Blob", target) =>
            {
                None
            }
            Takes::Coerced(reader) => Some(no_coercion(reader)),
            Takes::Operand if self.type_matches_value("Numeric", target) => Some(no_candidate()),
            Takes::Operand => Some(no_coercion("Numeric")),
            Takes::Scale => Some(types::coerce_impossible_error("Real", &first)),
            Takes::Parameter(name, wanted) => {
                Some(self.typecheck_binding_parameter_failure(name, wanted, &first))
            }
        }
    }

    /// The error of `$target.tree(|args)`: a closure is called with each
    /// level of the list, and what follows it goes to the `tree` of the
    /// elements, which takes no other two arguments.
    // Cost: O(a) type checks and the first element, a = arguments.
    fn tree_refusal(&mut self, target: &Value, args: &[Value]) -> Option<RuntimeError> {
        let args: Vec<Value> = args
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
            .map(|arg| arg.deref_container().descalarize().clone())
            .collect();
        let mut target = target.clone();
        let mut left = args.as_slice();
        loop {
            let refused = match left {
                [] => false,
                _ if matches!(target.view(), ValueView::Package(_)) => true,
                [level] => matches!(level.view(), ValueView::ValuePair(..)),
                [level, ..] => !self.type_matches_value("Callable", level),
            };
            if refused {
                return Some(builtin_method_no_match(&target, "tree", left));
            }
            if left.len() < 2 {
                return None;
            }
            target = match target.view() {
                ValueView::Array(items, _) => items.first()?.deref_container().descalarize().clone(),
                ValueView::Hash(_) => crate::runtime::utils::value_to_list(&target)
                    .into_iter()
                    .next()?,
                _ if target.is_range() => crate::runtime::utils::value_to_list(&target)
                    .into_iter()
                    .next()?,
                _ => return None,
            };
            left = &left[1..];
        }
    }

    /// `args` with a list in the first positional place (the second of
    /// `substr`, its length) read as the number or the string the built-in method `method` wants; `None` when there is none.
    // Cost: O(a), a = arguments, plus that of the coercion.
    pub(super) fn list_argument(
        &mut self,
        method: Symbol,
        args: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        let length = crate::sym_in!(method, "substr");
        let Some(reader) = list_reader(method).or(length.then_some("Int")) else {
            return Ok(None);
        };
        let Some((at, arg)) = args
            .iter()
            .enumerate()
            .filter(|(_, arg)| !matches!(arg.view(), ValueView::Pair(..)))
            .nth(usize::from(length))
        else {
            return Ok(None);
        };
        let list = arg.deref_container().descalarize().clone();
        // A `Set` is no `Cool`, which these take.
        let cool_only = reader == "Str" || crate::sym_in!(method, "rotate" | "base");
        if !is_list(&list) || cool_only && is_quant_hash(&list) {
            return Ok(None);
        }
        let mut read = args.to_vec();
        read[at] = self.call_reader(&list, reader)?;
        Ok(Some(read))
    }
}
