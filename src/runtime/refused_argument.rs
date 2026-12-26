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
    /// A list of time units.
    TimeUnits,
    /// Anything but a `Whatever`, which none of its candidates takes.
    NoWhatever,
    /// As [`Takes::NoWhatever`], in this method of the invocant's `Str`.
    NoWhateverAsText(&'static str, &'static str),
    /// Anything it can call this method of; a `Whatever` has none.
    Coerced(&'static str),
    /// As a `Numeric` invocant's [`Takes::NoWhatever`], and any other's
    /// [`Takes::Coerced`] with `Numeric`.
    Operand,
    /// No positional argument at all.
    Nothing,
    /// A string, which it hands on as a native one.
    NativeText,
    /// A `Real`, once the invocant is a `Numeric`.
    Angle,
    /// Indices, each a number.
    Indices,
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
            | "samecase" | "samemark" | "samespace"
    ) {
        Some(NoWhatever)
    } else if crate::sym_in!(method, "uniprop" | "uniprops" | "unimatch") {
        Some(PropertyName)
    } else if crate::sym_in!(method, "classify" | "categorize") {
        Some(Test)
    } else if crate::sym_in!(method, "earlier" | "later") {
        Some(TimeUnits)
    } else if crate::sym_in!(method, "batch") {
        Some(Integer)
    } else if crate::sym_in!(method, "match") {
        Some(NoWhateverAsText("match", "Whatever:D"))
    } else if crate::sym_in!(method, "split") {
        Some(NoWhateverAsText("split", "Whatever:D"))
    } else if crate::sym_in!(method, "subst") {
        Some(NoWhateverAsText("match", "Whatever:D, :g(Any)"))
    } else if crate::sym_in!(method, "chop" | "substr" | "combinations") {
        Some(Coerced("Int"))
    } else if crate::sym_in!(method, "exp") {
        Some(Coerced("Numeric"))
    } else if crate::sym_in!(method, "slice") {
        Some(Indices)
    } else if crate::sym_in!(method, "clone") {
        Some(Nothing)
    } else if crate::sym_in!(method, "unpolar") {
        Some(Angle)
    } else if crate::sym_in!(
        method,
        "can" | "yyyy-mm-dd" | "mm-dd-yyyy" | "dd-mm-yyyy" | "mm-dd" | "yyyy-mm"
    ) {
        Some(NativeText)
    } else if crate::sym_in!(method, "polymod") {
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
fn is_list(value: &Value) -> bool {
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
fn may_be_callable(value: &Value) -> bool {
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
                    | Takes::TimeUnits
                    | Takes::Nothing
                    | Takes::NativeText
                    | Takes::Angle
                    | Takes::Indices
            )
        );
        let mut bits = 0;
        for (holds, bit) in [
            (takes.is_some(), name_bits::TAKES),
            (strict, name_bits::STRICT),
            (list_reader(method).is_some(), name_bits::LIST),
            (matches!(takes, Some(Takes::Scale)), name_bits::SCALE),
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
    let Some(first) = positional(args, 0) else {
        return false;
    };
    if bits & name_bits::SECOND != 0
        && args.len() > 1
        && let Some(second) = positional(args, 1)
        && (matches!(second.view(), ValueView::Whatever) || is_list(&second))
    {
        return true;
    }
    if bits & name_bits::STRICT == 0 {
        return bits & name_bits::TAKES != 0 && matches!(first.view(), ValueView::Whatever)
            || bits & name_bits::LIST != 0 && is_list(&first)
            || bits & name_bits::SCALE != 0 && crate::runtime::utils::has_no_number(&first);
    }
    match takes(method) {
        Some(Takes::Code | Takes::Test | Takes::TimeUnits) => !may_be_callable(&first),
        Some(Takes::Integer) => !matches!(first.view(), ValueView::Int(_)),
        Some(Takes::PropertyName | Takes::NativeText) => !first.is_str_value(),
        Some(Takes::Angle) => !matches!(first.view(), ValueView::Int(_) | ValueView::Num(_)),
        Some(Takes::Indices) => {
            first.is_str_value() || matches!(first.view(), ValueView::Whatever)
        }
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
        let takes = takes(method)?;
        let first = positional(args, 0)?.into_owned();
        if matches!(first.view(), ValueView::Junction { .. }) {
            return None;
        }
        let whatever = matches!(first.view(), ValueView::Whatever);
        let target = target.deref_container();
        let target = target.descalarize();
        // A type object, `Nil` and a `Junction` answer in their own way.
        if matches!(
            target.view(),
            ValueView::Package(_) | ValueView::Nil | ValueView::Junction { .. }
        ) {
            return None;
        }
        // `Set` is no `Cool`, and a class of the program answers for itself.
        if !builtin_type_declares(target, method.as_str()) {
            return None;
        }
        // A `Supply`'s methods are its own, not multis.
        if self.type_matches_value("Supply", target) {
            return (crate::sym_in!(method, "max" | "min" | "minmax")
                && !self.type_matches_value("Callable", &first))
            .then(|| self.typecheck_binding_parameter_failure("&by", "Callable", &first));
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
            Takes::PropertyName => (matches!(first.view(), ValueView::Package(_))
                || !self.type_matches_value("Str", &first))
            .then(no_candidate),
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
            Takes::Indices if !whatever => crate::runtime::utils::check_str_numeric(&first).err(),
            // `Real.round(Real(Any) $scale)`.
            Takes::Scale
                if !whatever
                    && crate::runtime::utils::has_no_number(&first)
                    && self.type_matches_value("Numeric", target) =>
            {
                Some(types::coerce_impossible_error("Real", &first))
            }
            _ if !whatever => None,
            Takes::Angle | Takes::Indices => Some(no_coercion("Numeric")),
            Takes::NoWhatever => Some(no_candidate()),
            Takes::NoWhateverAsText(inner, profile) => Some(make_multi_no_match_error_detailed(
                inner, "Str", true, profile, &[],
            )),
            // The invocant is read first (`"abc".polymod(*)`).
            Takes::Coerced("Real") if target.is_str_value() => None,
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
