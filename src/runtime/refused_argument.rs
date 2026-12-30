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
    /// How many levels of a list to flatten, where the type has levels.
    Levels,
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
            | "sort"
    ) {
        Some(Code)
    } else if crate::sym_in!(
        method,
        "contains" | "starts-with" | "ends-with" | "index" | "rindex" | "indices" | "fmt" | "chomp"
            | "samecase" | "samemark" | "samespace" | "comb" | "parse-base" | "extension"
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
    } else if crate::sym_in!(method, "chop" | "substr" | "combinations" | "indent" | "skip" | "AT-POS") {
        Some(Coerced("Int"))
    } else if crate::sym_in!(method, "exp" | "tail" | "pick" | "roll") {
        Some(Coerced("Numeric"))
    } else if crate::sym_in!(method, "expmod") {
        Some(Modulus)
    } else if crate::sym_in!(method, "base") {
        Some(Radix)
    } else if crate::sym_in!(method, "clone") {
        Some(Nothing)
    } else if crate::sym_in!(method, "flat") {
        Some(Levels)
    } else if crate::sym_in!(method, "grab" | "grabpairs") {
        Some(Coerced("Real"))
    } else if crate::sym_in!(method, "base-repeating") {
        Some(Coerced("Numeric"))
    } else if crate::sym_in!(method, "unpolar") {
        Some(Angle)
    } else if crate::sym_in!(
        method,
        "can" | "truncated-to" | "yyyy-mm-dd" | "mm-dd-yyyy" | "dd-mm-yyyy" | "mm-dd" | "yyyy-mm"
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
    } else if crate::sym_in!(method, "in-timezone") {
        Some(Parameter("$timezone", "Int(Cool)"))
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

/// Whether an allomorph, a `Duration`, an `Instant`, a buffer or a `Capture`
/// declares `method` without the argument that a row its call reaches reads
/// (`<42>.chomp(2)`, `$duration.Rat(0.1)`, `$blob.flat(2)`).
// Cost: O(1).
fn has_narrower_owner(method: Symbol) -> bool {
    crate::sym_in!(method, "chomp" | "Rat" | "flat")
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
    if crate::sym_in!(method, "chop" | "indent" | "head" | "rotate" | "base" | "base-repeating" | "flat") {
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

/// Whether `value` is a plain number or a list, which a `Str:D` parameter does
/// not take. An allomorph and a mixin may be a `Str`.
// Cost: O(1).
pub(crate) fn is_number_or_list(value: &Value) -> bool {
    let value = value.deref_container();
    let value = value.descalarize();
    is_list(value)
        || matches!(
            value.view(),
            ValueView::Int(_)
                | ValueView::BigInt(_)
                | ValueView::Num(_)
                | ValueView::Rat(..)
                | ValueView::Bool(_)
        )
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
pub(crate) fn has_no_text(value: &Value) -> bool {
    match value.view() {
        ValueView::Whatever | ValueView::ValuePair(..) => true,
        // A named regex is a routine here too.
        ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. } => {
            !Interpreter::is_regex_like_value(value)
        }
        _ => false,
    }
}

/// Whether the built-in method `method` has no candidate for a `Regex` nor for
/// an object that is no `Cool`: it searches for neither, and
/// [`super::object_argument`] does not read the object.
// Cost: O(1).
fn takes_cool_only(method: Symbol) -> bool {
    crate::sym_in!(
        method,
        "fmt" | "chomp" | "samecase" | "samemark" | "samespace" | "parse-base" | "log" | "atan2" | "roots" | "base"
    )
}

/// Whether the first argument of the built-in method `method` is a number, so
/// that a `Regex`, which has none, is refused.
// Cost: O(1).
fn reads_number(method: Symbol) -> bool {
    matches!(
        takes(method),
        Some(
            Takes::Numbers(_)
                | Takes::Coerced(_)
                | Takes::Operand
                | Takes::Angle
                | Takes::Scale
                | Takes::Radix
                | Takes::Parameter(..)
        )
    )
}

/// Whether the built-in method `method` has no way to read `value`, a `Regex`
/// or an object, which [`has_no_text`] leaves out.
// Cost: O(1).
fn may_be_unreadable(method: Symbol, value: &Value) -> bool {
    match value.view() {
        ValueView::Instance { .. } => {
            takes_cool_only(method) || crate::sym_in!(method, "roll" | "round")
        }
        _ => {
            (takes_cool_only(method) || reads_number(method))
                && Interpreter::is_regex_like_value(value)
        }
    }
}

/// Whether `value` is code, a class of its own aside.
// Cost: O(1).
pub(crate) fn is_code(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
    )
}

/// The error of calling a regex as a routine on `args`, which hold no cursor:
/// `/x/("a")`, `(1, 2).toggle(/x/)`.
// Cost: O(a) plus the message's length, a = arguments.
pub(crate) fn regex_called_directly(args: &[Value]) -> RuntimeError {
    regex_with_parameters_called_directly(args, 0, Some(0))
}

/// [`regex_called_directly`] for a regex that declares parameters, of which
/// `required` must be given and `most` can be (`None`: any number). The cursor
/// comes before them.
// Cost: O(a) plus the message's length, a = arguments.
pub(crate) fn regex_with_parameters_called_directly(
    args: &[Value],
    required: usize,
    most: Option<usize>,
) -> RuntimeError {
    use crate::runtime::types::arity_message::{too_few_positionals, too_many_positionals};
    let given = args.iter().filter(|arg| !arg.is_string_pair_value());
    let mut given = given.collect::<Vec<_>>().into_iter();
    let count = given.len();
    let (required, most) = (required + 1, most.map(|most| most + 1));
    if let Some(most) = most
        && count > most
    {
        return RuntimeError::new(too_many_positionals(required, most, count));
    }
    let first = given.next();
    let Some(first) = first.filter(|_| count >= required) else {
        return RuntimeError::new(too_few_positionals(required, most, count));
    };
    let first = first.deref_container();
    let (invocant, typename) = match first.view() {
        ValueView::Str(text) => (format!("string '{}'", *text), "Str".to_string()),
        _ => {
            let name = crate::value::what_type_name(&first);
            (format!("invocant of type '{name}'"), name)
        }
    };
    let message = super::did_you_mean::naive_word_wrap(
        &format!(
            "No such method '!cursor_start' for {invocant}. Did you try to call a token / rule / regex directly?"
        ),
        72,
    );
    let attrs = [
        ("method", Value::str_from("!cursor_start")),
        ("typename", Value::str(typename)),
        ("private", Value::FALSE),
        ("message", Value::str(message)),
    ];
    RuntimeError::typed(
        "X::Method::NotFound",
        attrs
            .into_iter()
            .map(|(name, value)| (name.to_string(), value))
            .collect(),
    )
}

/// Whether the `Whatever` or the code `value` is one the built-in method
/// `method` reads: `$text.indent(*)`, `$text.substr(*-2)`.
// Cost: O(1).
fn reads_as_such(method: Symbol, value: &Value) -> bool {
    match value.view() {
        ValueView::Whatever => {
            crate::sym_in!(method, "indent" | "head" | "tail" | "skip" | "pick" | "roll" | "flat" | "grab" | "grabpairs")
        }
        ValueView::ValuePair(..) => false,
        _ => crate::sym_in!(method, "substr" | "head" | "tail" | "skip" | "pick" | "grab" | "grabpairs"),
    }
}

/// Whether `value` is a list whose `AT-POS` reads an `Int` of any index.
// Cost: O(1).
fn is_listed(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_) | ValueView::LazyList(_)
    )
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
pub(super) fn positional(args: &[Value], at: usize) -> Option<Cow<'_, Value>> {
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
    if crate::sym_in!(method, "rotate" | "skip" | "combinations" | "substr" | "roots" | "base") {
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
    /// [`super::may_be_unreadable`] may hold.
    pub(super) const PICKY: u16 = 1 << 8;
    /// [`super::has_narrower_owner`] holds.
    pub(super) const NARROWED: u16 = 1 << 9;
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
                    | Takes::Levels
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
                takes_cool_only(method)
                    || reads_number(method)
                    || crate::sym_in!(method, "roll" | "round"),
                name_bits::PICKY,
            ),
            (
                undefined_argument::reads_type_objects(method),
                name_bits::UNDEFINED,
            ),
            (
                has_position(method) || method == crate::sym!("substr"),
                name_bits::SECOND,
            ),
            (has_narrower_owner(method), name_bits::NARROWED),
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
    if bits & name_bits::NARROWED != 0 && has_extra(args, 0) {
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
    if bits & name_bits::PICKY != 0 && may_be_unreadable(method, &first) {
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
        // `$text.substr(*-2)` is an ordinary call (#24882).
        return bits & name_bits::TAKES != 0 && has_no_text(&first) && !reads_as_such(method, &first)
            // On a type object nothing else reads the text.
            || crate::sym_in!(method, "combinations") && first.is_str_value()
            || crate::sym_in!(method, "polymod") && matches!(first.view(), ValueView::Hash(_))
            || bits & name_bits::LIST != 0 && is_list(&first)
            || bits & name_bits::SCALE != 0 && crate::runtime::utils::has_no_number(&first);
    }
    match takes(method) {
        Some(Takes::Code | Takes::Test) => !is_code(&first),
        Some(Takes::Lookup) => !may_be_callable(&first),
        Some(Takes::Numbers(_)) => args.iter().any(|arg| !matches!(arg.view(), ValueView::Int(_))),
        Some(Takes::Modulus) => args.iter().any(|arg| !matches!(arg.view(), ValueView::Int(_))),
        Some(Takes::Integer) => !matches!(first.view(), ValueView::Int(_)),
        Some(Takes::Levels) => true,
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
            && !Interpreter::is_regex_like_value(&first)
        {
            return None;
        }
        // `10.polymod({ a => 1 })` divides by the hash's pairs.
        if crate::sym_in!(method, "polymod")
            && let ValueView::Hash(pairs) = first.view()
            && let Some((key, value)) = pairs.iter().next()
        {
            let pair = Value::pair(key.to_string(), value.clone());
            let reader = if self.type_matches_value("Int", target) { "Real" } else { "Numeric" };
            return Some(super::methods_signature_errors::builtin_method_no_match(&pair, reader, &[]));
        }
        let mut unreadable = has_no_text(&first) && !reads_as_such(method, &first);
        let target = target.deref_container();
        let target = target.descalarize();
        if matches!(target.view(), ValueView::Nil | ValueView::Junction { .. }) {
            return None;
        }
        if has_narrower_owner(method)
            && (crate::value::types::is_plain_allomorph(target)
                || matches!(target.view(), ValueView::Instance { class_name, .. }
                    if crate::sym_in!(class_name, "Duration" | "Instant")))
        {
            let name = crate::value::types::what_type_name(target);
            return super::type_object_refusal::core_arity_refusal(&name, method.as_str(), args);
        }
        if method == crate::sym!("flat")
            && positional(args, 0).is_some()
            && (matches!(target.view(), ValueView::Capture { .. }) || Self::is_buf_value(target))
        {
            return Some(super::methods_signature_errors::builtin_method_no_match(
                target, "flat", args,
            ));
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
        let is_regex = Interpreter::is_regex_like_value(&first);
        if may_be_unreadable(method, &first) {
            unreadable = is_regex
                || !["Cool", "Numeric", "Format"]
                    .into_iter()
                    .any(|kind| self.type_matches_value(kind, &first));
        }
        if takes == Takes::Closures {
            return self.tree_refusal(target, args);
        }
        if let ValueView::Package(name) = target.view()
            && !crate::sym_in!(
                method,
                "reduce" | "produce" | "deepmap" | "duckmap" | "nodemap" | "flatmap" | "classify" | "categorize"
            )
        {
            return self.type_object_argument_refusal(target, name, method, args);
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
            // No other number has a `base` for a `Num`.
            && (!crate::sym_in!(method, "base") || self.type_matches_value("Int", target))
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
        // A regex is code, which these methods call: with the number of
        // elements, or with the first of them.
        if is_regex {
            if crate::sym_in!(method, "head" | "tail" | "skip" | "pick" | "substr")
                || crate::sym_in!(method, "roll")
                    && (is_quant_hash(target) || matches!(target.view(), ValueView::Hash(_)))
            {
                return Some(regex_called_directly(&[Value::int(0)]));
            }
            if crate::sym_in!(method, "min" | "max" | "minmax" | "classify" | "categorize") {
                return crate::runtime::utils::value_to_list_for_receiver(target)
                    .into_iter()
                    .next()
                    .map(|element| regex_called_directly(&[element]));
            }
        }
        // `Range.roll` has a candidate for a `Cool` only.
        if unreadable && crate::sym_in!(method, "roll") {
            if target.is_range() {
                return Some(no_candidate());
            }
            // Any other calls `Numeric` of an object.
            unreadable = !matches!(first.view(), ValueView::Instance { .. });
        }
        match takes {
            // A `Seq` sorts its list.
            Takes::Code if crate::sym_in!(method, "sort") => (!self
                .type_matches_value("Callable", &first))
            .then(|| super::methods_collection_ops::sort::sort_no_match(target, args)),
            Takes::Code => (!self.type_matches_value("Callable", &first)).then(no_candidate),
            Takes::Integer => (matches!(first.view(), ValueView::Package(_))
                || !self.type_matches_value("Int", &first))
            .then(no_candidate),
            Takes::TimeUnits if !self.type_matches_value("Dateish", target) => None,
            Takes::TimeUnits => match first.view() {
                ValueView::Array(units, _) => units
                    .iter()
                    .find(|unit| !self.type_matches_value("Pair", unit))
                    .map(|unit| {
                        let unit = unit.to_string_value();
                        RuntimeError::new(format!("Can not use a {unit} as a time unit"))
                    }),
                // The first element is asked for its own first.
                _ if first.is_range() => {
                    let unit = self.pull_source_element(&first, 0).ok()??;
                    Some(RuntimeError::new(format!(
                        "This type ({}) does not support positional operations",
                        crate::value::what_type_name(&unit)
                    )))
                }
                _ => (!self.type_matches_value("Positional", &first)).then(no_candidate),
            },
            Takes::Nothing => Some(no_candidate()),
            Takes::Levels
                if ["Blob", "Capture"].iter().any(|kind| self.type_matches_value(kind, target)) =>
            {
                Some(no_candidate())
            }
            Takes::Levels if crate::vm::vm_shaped_bounds::is_native_array(target) => {
                use crate::runtime::types::arity_message::too_many_positionals;
                let got = args.iter().filter(|arg| !arg.is_string_pair_value()).count() + 1;
                Some(RuntimeError::new(too_many_positionals(1, 1, got)))
            }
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
                    ValueView::ValuePair(count, gap) if lengths => {
                        [(count, reader), (gap, "Int")].into_iter().find_map(|(part, reader)| {
                            let part = part.deref_container();
                            (is_code(&part) || Interpreter::is_regex_like_value(&part))
                                .then(|| builtin_method_no_match(&part, reader, &[]))
                        })
                    }
                    ValueView::Whatever if lengths => None,
                    ValueView::Str(_) if !lengths => {
                        crate::runtime::utils::check_str_numeric(&number).err()
                    }
                    _ => (has_no_text(&number) || Interpreter::is_regex_like_value(&number))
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
                if matches!(first.view(), ValueView::Whatever) {
                    return None;
                }
                let undefined = matches!(first.view(), ValueView::Package(_) | ValueView::Nil);
                let is_test = !undefined
                    && ["Callable", "Associative", "Iterable"]
                        .iter()
                        .any(|kind| self.type_matches_value(kind, &first));
                if is_test {
                    return None;
                }
                let type_of = |value: &Value| match value.view() {
                    ValueView::Array(_, kind) if !kind.is_real_array() => "List".to_string(),
                    _ => crate::value::what_type_name(value),
                };
                let named = |key: &str| {
                    args.iter().find_map(|arg| match arg.view() {
                        ValueView::Pair(name, value) if name == key => {
                            Some(type_of(&value.deref_container()))
                        }
                        _ => None,
                    })
                };
                let smiley = if undefined { 'U' } else { 'D' };
                // `categorize` adds the list of its invocant.
                let added = if crate::sym_in!(method, "categorize") {
                    "List:D".to_string()
                } else {
                    let undefined = matches!(target.view(), ValueView::Package(_));
                    format!("{}:{}", type_of(target), if undefined { 'U' } else { 'D' })
                };
                let profile = format!(
                    "{}:{smiley}, {added}, :as({})",
                    type_of(&first),
                    named("as").as_deref().unwrap_or("Callable"),
                );
                let into = named("into");
                Some(make_multi_no_match_error_detailed(
                    &format!("{method}-list"),
                    into.as_deref().unwrap_or("Hash[Mu,Mu,Any]"),
                    true,
                    &profile,
                    &[],
                ))
            }
            Takes::Angle if self.type_matches_value("Numeric", target) => {
                (!self.type_matches_value("Real", &first))
                    .then(|| self.typecheck_binding_parameter_failure("$angle", "Real", &first))
            }
            // `Real.round(Real(Any) $scale)`.
            Takes::Scale
                if (!unreadable || is_regex) && crate::runtime::utils::has_no_number(&first)
                    && self.type_matches_value("Numeric", target) =>
            {
                Some(types::coerce_impossible_error("Real", &first))
            }
            _ if !unreadable => None,
            Takes::Angle => Some(no_coercion("Numeric")),
            Takes::Text => Some(no_candidate()),
            // An `IO::Path` reads its file first.
            Takes::TextOf("split", _) if self.type_matches_value("IO::Path", target) => None,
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
                if !self.type_matches_value("Cool", target)
                    && !self.type_matches_value("Iterable", target) =>
            {
                None
            }
            // These have a `join` that takes anything.
            Takes::Parameter("$separator", _)
                if matches!(target.view(), ValueView::Seq(_))
                    || crate::vm::vm_shaped_bounds::is_native_array(target)
                    || self.type_matches_value("Blob", target) =>
            {
                None
            }
            // Every other value has an `AT-POS` that says what it takes.
            Takes::Coerced(_)
                if crate::sym_in!(method, "AT-POS") && !is_listed(target) =>
            {
                None
            }
            Takes::Levels => Some(no_coercion("Numeric")),
            // An immutable one gives nothing away, whatever the count.
            Takes::Coerced(_)
                if crate::sym_in!(method, "grab" | "grabpairs")
                    && !matches!(
                        target.view(),
                        ValueView::Set(_, true) | ValueView::Bag(_, true) | ValueView::Mix(_, true)
                    ) =>
            {
                None
            }
            Takes::Coerced(reader) => Some(no_coercion(reader)),
            Takes::Operand if self.type_matches_value("Numeric", target) => Some(no_candidate()),
            Takes::Operand => Some(no_coercion("Numeric")),
            // An object with a `Real` method is a scale.
            Takes::Scale
                if matches!(first.view(), ValueView::Instance { class_name, .. }
                    if self.has_user_method_memo(class_name, crate::sym!("Real"))) =>
            {
                None
            }
            Takes::Scale => Some(types::coerce_impossible_error("Real", &first)),
            Takes::Parameter(name, wanted) => {
                Some(self.typecheck_binding_parameter_failure(name, wanted, &first))
            }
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
        let cool_only = reader == "Str" || crate::sym_in!(method, "rotate" | "base" | "base-repeating");
        if !is_list(&list) || cool_only && is_quant_hash(&list) {
            return Ok(None);
        }
        // `.head(1..*)` takes everything: the range is read as `Inf` later.
        if super::count_argument::reads_endless_range(method)
            && crate::value::flat::endless_range_number(&list).is_some()
        {
            return Ok(None);
        }
        let mut read = args.to_vec();
        read[at] = self.call_reader(&list, reader)?;
        Ok(Some(read))
    }
}
