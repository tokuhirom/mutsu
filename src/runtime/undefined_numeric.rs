//! The numeric methods and routines on an undefined receiver (`Int.sin`,
//! `floor(Int)`, `my Str $s; $s.abs`).
//!
//! Rakudo has no single rule here: each method's own signature decides. A
//! numeric type object is refused, by the invocant's `:D`, by a `multi` with no
//! candidate, or by `X::Numeric::Uninitialized` out of `Real.Bridge`. A `Cool`
//! one is `self.Numeric.METHOD`: a warning, then the method's answer for `0`.
//! [`refusal`] is that table for the numeric types; the two entry points are
//! the method form ([`Interpreter::undefined_numeric_method`]) and the routine
//! form ([`Interpreter::undefined_numeric_sub_gate`]), which has rules of its
//! own (`abs(Int)` warns although `Int.abs` dies). Measured against rakudo
//! v2026.11 (2026-12-22, #23106). `Nil`, the other undefined `Cool` receiver,
//! gets the same answers from `vm_protocol_verdicts::nil_predispatch_verdict`.

use crate::runtime::Interpreter;
use crate::runtime::methods_signature_errors::{
    make_method_not_found_error, make_multi_no_match_error_detailed,
};
use crate::runtime::type_object_refusal::core_arity_refusal;
use crate::symbol::Symbol;
use crate::value::{ArrayKind, RuntimeError, Value, ValueView};

/// Which declarations a type object's numeric methods come from.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Kind {
    Int,
    Num,
    /// `Rat`, `FatRat`: the `Rational` role.
    Rational,
    Complex,
    /// `Real` itself and the types that only compose it (`Duration`).
    Real,
    Numeric,
    /// `Cool` and its subclasses that are not numbers.
    Cool,
}

/// The unary methods `Real` answers through `self.Bridge`.
const BRIDGED: &[&str] = &[
    "sin", "cos", "tan", "sec", "cosec", "cotan", "sinh", "cosh", "tanh", "sech", "cosech",
    "cotanh", "asin", "acos", "atan", "asec", "acosec", "acotan", "asinh", "acosh", "atanh",
    "asech", "acosech", "acotanh", "cis",
];

/// The [`BRIDGED`] methods `Num` declares as an `only` method.
const NUM_ONLY_METHODS: &[&str] = &["cosec", "cotan", "acosec", "acotan"];

impl Kind {
    /// The kind of the built-in type `name`, when it is one of the numeric
    /// ones.
    // Cost: O(|name|).
    fn of_numeric_type(name: &str) -> Option<Kind> {
        Some(match name {
            "Int" | "UInt" | "Bool" | "IntStr" => Kind::Int,
            "Num" | "NumStr" => Kind::Num,
            "Rat" | "FatRat" | "RatStr" | "Rational" => Kind::Rational,
            "Complex" | "ComplexStr" => Kind::Complex,
            "Real" | "Duration" | "Instant" => Kind::Real,
            "Numeric" => Kind::Numeric,
            _ => return None,
        })
    }

    /// The type whose method a refusal names.
    fn owner(self) -> &'static str {
        match self {
            Kind::Int => "Int",
            Kind::Num => "Num",
            Kind::Rational => "Rational",
            Kind::Complex => "Complex",
            Kind::Real => "Real",
            Kind::Numeric => "Numeric",
            Kind::Cool => "Cool",
        }
    }
}

/// Whether `method` is in the family this module answers for.
// Cost: O(1), a scan of a constant list.
pub(crate) fn is_numeric_family(method: &str) -> bool {
    matches!(
        method,
        "abs"
            | "sign"
            | "floor"
            | "ceiling"
            | "round"
            | "truncate"
            | "sqrt"
            | "exp"
            | "log"
            | "log2"
            | "log10"
            | "atan2"
            | "conj"
            | "is-prime"
    ) || BRIDGED.contains(&method)
}

/// Whether `value` is an `IO::Path` object, the one `Cool` built-in class whose
/// number is that of its string.
// Cost: O(1).
#[inline]
pub(crate) fn is_io_path(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Instance { class_name, .. } if class_name == crate::sym!("IO::Path")
    )
}

pub(crate) fn wants_defined(owner: &str, type_name: &str, method: &str) -> RuntimeError {
    RuntimeError::parameter_invalid_concreteness(owner, type_name, method, "self", true, true)
}

/// The refusal of the number of the type object `type_name` when it is that of
/// a defined value: a `Set`'s `total`, an `IO::Path`'s or a `utf8`'s own
/// `Numeric`.
// Cost: O(|type_name|).
pub(crate) fn uncounted_type_refusal(type_name: &str) -> Option<RuntimeError> {
    let (owner, method) = match type_name {
        "Set" | "SetHash" => ("Setty", "total"),
        "Bag" | "Mix" => (type_name, "total"),
        "BagHash" | "MixHash" => return Some(no_attributes(type_name)),
        "IO::Path" => (type_name, "Numeric"),
        "utf8" | "utf16" | "utf32" => ("Blob", "Numeric"),
        _ => return None,
    };
    Some(wants_defined(owner, type_name, method))
}

/// The number of a type object is `self.new`, after the warning: `Instant` has
/// no `new` to answer with.
// Cost: O(|type_name|).
pub(crate) fn refuse_made_number(type_name: &str) -> Result<(), RuntimeError> {
    if type_name == "Instant" {
        return Err(crate::runtime::native_ctor::arguments::cannot_new(crate::sym!("Instant")));
    }
    Ok(())
}

fn no_match(method: &str, type_name: &str, profile: &str) -> RuntimeError {
    make_multi_no_match_error_detailed(method, type_name, false, profile, &[])
}

/// `NAME(T)` when no candidate of the routine takes a `T`.
// Cost: O(|name| + |type_name|).
pub(crate) fn routine_no_match(name: &str, args: &[Value]) -> RuntimeError {
    let (named, positional): (Vec<&Value>, Vec<&Value>) = args
        .iter()
        // An operand is positional whatever it is.
        .partition(|arg| !name.contains(':') && matches!(arg.view(), ValueView::Pair(..)));
    let types = positional
        .into_iter()
        .chain(named)
        .map(|arg| {
            if !name.contains(':')
                && let ValueView::Pair(key, value) = arg.view()
            {
                return format!(":{key}({})", crate::value::types::what_type_name(value));
            }
            let smiley = if arg.is_package_value() || arg.is_nil() { "U" } else { "D" };
            let type_name = match arg.view() {
                ValueView::Array(_, ArrayKind::List | ArrayKind::ItemList) => "List".to_string(),
                _ => crate::value::types::what_type_name(arg),
            };
            format!("{type_name}:{smiley}")
        })
        .collect::<Vec<_>>()
        .join(", ");
    RuntimeError::typed_msg(
        "X::Multi::NoMatch",
        format!("Cannot resolve caller {name}({types}); none of these signatures matches:"),
    )
}

/// What the numeric type object `type_name` of `kind` answers `method` with;
/// `None` when the method numifies it with a warning, or has no answer here.
/// `profile` lists the types of the call's arguments.
// Cost: O(1) plus the message's length.
fn refusal(kind: Kind, type_name: &str, method: &str, profile: &str) -> Option<RuntimeError> {
    if kind == Kind::Cool {
        // `Cool` declares these for a defined invocant only.
        return matches!(method, "sqrt" | "exp" | "log")
            .then(|| no_match(method, type_name, profile));
    }
    let uninitialized = || RuntimeError::numeric_uninitialized(type_name);
    let owner = kind.owner();
    if kind == Kind::Numeric {
        return Some(match method {
            "exp" | "log" => no_match(method, type_name, profile),
            "log2" | "log10" => no_match("log", type_name, ""),
            _ => make_method_not_found_error(method, type_name, false),
        });
    }
    Some(match method {
        "abs" => match kind {
            Kind::Int | Kind::Num => wants_defined(owner, type_name, method),
            Kind::Complex => no_attributes(type_name),
            _ => uninitialized(),
        },
        "sign" => match kind {
            Kind::Complex => return None,
            Kind::Int | Kind::Num => wants_defined(owner, type_name, method),
            _ => wants_defined("Real", type_name, method),
        },
        "floor" | "ceiling" => match kind {
            Kind::Real => uninitialized(),
            _ => wants_defined(owner, type_name, method),
        },
        "truncate" | "conj" => match kind {
            Kind::Complex => wants_defined(owner, type_name, method),
            _ => wants_defined("Real", type_name, method),
        },
        "round" | "sqrt" | "exp" | "log" => no_match(method, type_name, profile),
        "log2" | "log10" => no_match("log", type_name, ""),
        "is-prime" => match kind {
            Kind::Int => RuntimeError::new(
                "Can only perform big integer operations on concrete objects".to_string(),
            ),
            Kind::Num => {
                RuntimeError::new(format!("Cannot unbox a type object ({type_name}) to a num."))
            }
            Kind::Rational => no_attributes(type_name),
            Kind::Complex => return None,
            _ => make_method_not_found_error(method, type_name, false),
        },
        "atan2" => uninitialized(),
        _ if BRIDGED.contains(&method) => match kind {
            Kind::Complex => wants_defined(owner, type_name, method),
            Kind::Num if NUM_ONLY_METHODS.contains(&method) => {
                wants_defined(owner, type_name, method)
            }
            // `Num.cis` is `Complex.new(self.cos, self.sin)`.
            Kind::Num if method == "cis" => no_match("cos", type_name, ""),
            Kind::Num => no_match(method, type_name, profile),
            _ => uninitialized(),
        },
        _ => return None,
    })
}

/// What a type object answers one of the methods [`own_method`] judges.
enum Undefined {
    Refuse(RuntimeError),
    /// The type object itself (`Rat.norm`).
    Itself,
    False,
    /// A warning, then the method's answer for the zero.
    Numify,
}

/// The methods [`own_method`] judges.
// Cost: O(1).
fn is_own_method(method: &str) -> bool {
    matches!(
        method,
        "denominator"
            | "numerator"
            | "nude"
            | "norm"
            | "succ"
            | "pred"
            | "re"
            | "im"
            | "reals"
            | "isNaN"
            | "rand"
            | "roots"
            | "unpolar"
    )
}

/// The type whose `Num` refuses the type object `type_name`.
// Cost: O(1).
fn num_owner(kind: Kind, type_name: &str) -> &str {
    match kind {
        _ if is_allomorph(type_name) => "Str",
        Kind::Cool => "Str",
        // Their own `Num`; every other `Real` has the role's.
        Kind::Real if matches!(type_name, "Duration" | "Instant") => type_name,
        _ => kind.owner(),
    }
}

// Cost: O(1).
fn is_allomorph(type_name: &str) -> bool {
    matches!(type_name, "IntStr" | "NumStr" | "RatStr" | "ComplexStr")
}

/// What the type object `type_name` of `kind` answers a method its instances
/// have for reading or stepping the number (`Rat.numerator`, `Int.succ`).
/// `None` when the type has no such method, or its own row answers it
/// (`Bool.succ`, `Str.succ`). Measured against rakudo v2026.11 (#23116).
// Cost: O(1) plus the message's length.
fn own_method(kind: Kind, type_name: &str, method: &str) -> Option<Undefined> {
    use Undefined::*;
    let owner = kind.owner();
    let wants = |owner: &str, method: &str| {
        Some(Refuse(wants_defined(owner, type_name, method)))
    };
    let uninitialized = || Some(Refuse(RuntimeError::numeric_uninitialized(type_name)));
    let attributes = || Some(Refuse(no_attributes(type_name)));
    if kind == Kind::Numeric {
        return None;
    }
    match (method, kind) {
        // The role only declares the two.
        ("denominator" | "numerator", Kind::Rational) if type_name == "Rational" => {
            wants("Mu", method)
        }
        ("denominator" | "numerator" | "nude", Kind::Rational) => attributes(),
        ("norm", Kind::Rational) => Some(Itself),
        ("succ" | "pred", _) if is_allomorph(type_name) => wants("Allomorph", method),
        ("succ" | "pred", Kind::Int) if type_name == "Bool" => None,
        ("succ" | "pred", Kind::Int | Kind::Real) => uninitialized(),
        ("succ" | "pred", Kind::Num) => wants(owner, method),
        ("succ" | "pred", Kind::Rational) => attributes(),
        ("succ" | "pred", Kind::Complex) => Some(Numify),
        ("succ" | "pred", Kind::Cool) if type_name == "Str" => wants("Str", method),
        ("re" | "im", Kind::Complex) => attributes(),
        ("reals", Kind::Complex) => wants(owner, method),
        ("isNaN", Kind::Rational) => attributes(),
        ("isNaN", Kind::Int | Kind::Real) => Some(False),
        ("isNaN", Kind::Num | Kind::Complex) => wants(owner, method),
        ("rand", Kind::Int | Kind::Real | Kind::Rational) => uninitialized(),
        ("rand", Kind::Num) => wants(owner, method),
        ("rand", Kind::Complex) => wants(num_owner(kind, type_name), "Num"),
        ("rand", Kind::Cool) if type_name == "Str" => wants("Str", "Num"),
        ("rand" | "roots" | "unpolar", Kind::Cool) => Some(Numify),
        // `Cool.roots` is `self.Complex.roots`, `Cool.unpolar` reads the number
        // through `Real.Bridge`.
        ("roots", Kind::Complex) => wants(owner, method),
        ("roots", Kind::Num) if type_name == "Num" => Some(Refuse(cannot_unbox_num())),
        ("roots", _) => wants(num_owner(kind, type_name), "Num"),
        ("unpolar", Kind::Int | Kind::Num | Kind::Real | Kind::Rational) => uninitialized(),
        _ => None,
    }
}

fn cannot_unbox_num() -> RuntimeError {
    RuntimeError::new("Cannot unbox a type object (Num) to a num.".to_string())
}

// Cost: O(n), n = length of the name.
pub(crate) fn no_attributes(type_name: &str) -> RuntimeError {
    RuntimeError::attributes_of_type_object(type_name)
}

/// Whether `method` is one of the conversions [`conversion_refusal`] judges.
// Cost: O(1).
fn is_conversion(method: &str) -> bool {
    matches!(
        method,
        "Int" | "UInt" | "Num" | "Rat" | "FatRat" | "Complex" | "Bridge" | "Numeric"
    )
}

/// What a conversion of a type object answers: an error, a warning and the
/// zero's conversion, or `None` for the types whose own rows answer it.
// Cost: O(1) plus the message's length.
fn conversion_refusal(kind: Kind, type_name: &str, method: &str) -> Option<Option<RuntimeError>> {
    let refused = |err| Some(Some(err));
    match (method, kind) {
        ("Bridge", Kind::Int | Kind::Num | Kind::Rational | Kind::Real) | ("UInt", Kind::Int)
            if type_name != "Bool" || method == "Bridge" =>
        {
            refused(RuntimeError::numeric_uninitialized(type_name))
        }
        ("UInt", Kind::Int) => refused(make_multi_no_match_error_detailed(
            "Int",
            type_name,
            false,
            "",
            &["(Bool:D $:: *%_)".to_string()],
        )),
        ("Int" | "UInt", Kind::Rational | Kind::Real) | ("UInt", Kind::Num | Kind::Complex) => {
            refused(wants_defined(kind.owner(), type_name, "Int"))
        }
        ("UInt", Kind::Cool) if type_name == "Str" => {
            refused(wants_defined("Str", type_name, "Int"))
        }
        ("Num", Kind::Num) if type_name == "Num" => None,
        ("Num", Kind::Int | Kind::Num | Kind::Rational | Kind::Complex | Kind::Real) => {
            refused(wants_defined(num_owner(kind, type_name), type_name, method))
        }
        ("Rat", Kind::Int | Kind::Num) => refused(wants_defined(kind.owner(), type_name, method)),
        // `Rat`, `FatRat` and the two moments have a `Rat` of their own.
        ("Rat", Kind::Rational | Kind::Real) => {
            let owner = match type_name {
                "Rat" | "FatRat" | "RatStr" | "Duration" | "Instant" => type_name,
                _ => "Real",
            };
            refused(wants_defined(owner, type_name, method))
        }
        ("FatRat", Kind::Int | Kind::Num) => {
            refused(wants_defined(kind.owner(), type_name, method))
        }
        ("FatRat", Kind::Rational | Kind::Real) => {
            let owner = match type_name {
                "Rat" | "RatStr" => "Rat",
                "FatRat" => "FatRat",
                _ => "Numeric",
            };
            refused(wants_defined(owner, type_name, method))
        }
        // `self.Num.Complex`, except `Complex`'s own.
        ("Complex", Kind::Num) if type_name == "Num" => refused(cannot_unbox_num()),
        ("Complex", Kind::Complex) if type_name == "ComplexStr" => {
            refused(wants_defined(type_name, type_name, method))
        }
        ("Complex", Kind::Int | Kind::Num | Kind::Rational | Kind::Real) => {
            refused(wants_defined(num_owner(kind, type_name), type_name, "Num"))
        }
        // `Str`'s own `Num` wants a string.
        ("Num", Kind::Cool) if type_name == "Str" => None,
        ("UInt" | "Num" | "Rat" | "FatRat" | "Complex", Kind::Cool) => Some(None),
        ("Rat" | "FatRat", Kind::Complex) => refused(no_match(method, type_name, "")),
        // The two roles have no zero of their own.
        ("Numeric", _) if matches!(type_name, "Real" | "Numeric") => Some(None),
        _ => None,
    }
}

/// [`refusal`] for a built-in numeric type object, asked by the method table
/// before a row of the type's instances refuses the call in the row's name.
// Cost: O(1), a scan of constant lists.
pub(crate) fn builtin_type_object_refusal(type_name: &str, method: &str) -> Option<RuntimeError> {
    if is_own_method(method) {
        return match own_method(Kind::of_numeric_type(type_name)?, type_name, method)? {
            Undefined::Refuse(err) => Some(err),
            _ => None,
        };
    }
    if !is_numeric_family(method) {
        return None;
    }
    refusal(Kind::of_numeric_type(type_name)?, type_name, method, "")
}

/// Whether `type_name` is a built-in type that does `Real`.
// Cost: O(|type_name|).
pub(crate) fn is_real_type_name(type_name: &str) -> bool {
    Kind::of_numeric_type(type_name)
        .is_some_and(|kind| !matches!(kind, Kind::Complex | Kind::Numeric))
}

/// The refusal of `.Num` on the built-in numeric type object `type_name`, which
/// a `Num(Real)` parameter coerces with. `None` for `Num` itself and a type
/// that is no `Real`.
// Cost: O(1).
pub(crate) fn num_coercion_refusal(type_name: &str) -> Option<RuntimeError> {
    let kind = Kind::of_numeric_type(type_name)
        .filter(|kind| !matches!(kind, Kind::Complex | Kind::Numeric))?;
    conversion_refusal(kind, type_name, "Num").flatten()
}

/// What `method` answers for the `0` an undefined receiver numified to.
// Cost: O(1).
pub(crate) fn answer_for_zero(
    zero: &Value,
    method: &str,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    if args.is_empty() {
        return crate::builtins::methods_0arg::native_method_0arg(zero, Symbol::intern(method));
    }
    None
}

impl Interpreter {
    /// The kind of the type object `target` and the name its messages use.
    /// `None` for any other value and for a type that is not even `Cool`.
    // Cost: O(1) for a built-in type, else O(d), d = the class's MRO depth.
    fn undefined_numeric_kind(&mut self, target: &Value) -> Option<(Kind, String)> {
        if !target.is_package_value() {
            return None;
        }
        let ValueView::Package(name) = target.view() else {
            return None;
        };
        let name = name.resolve();
        let shown = crate::value::user_facing_type_name(&name).to_string();
        if let Some(kind) = Kind::of_numeric_type(&name) {
            return Some((kind, shown));
        }
        if let Some(values) = self.types.registry().enum_types.get(name.as_str()) {
            let of_numbers = values
                .first()
                .is_some_and(|(_, v)| matches!(v, crate::value::EnumValue::Int(_)));
            return of_numbers.then_some((Kind::Int, shown));
        }
        if Self::is_builtin_type(&name) {
            return Self::type_matches("Cool", &name).then_some((Kind::Cool, shown));
        }
        if !self.types.registry().classes.contains_key(name.as_str()) {
            return None;
        }
        let mro = self.types.class_mro(&name);
        mro.iter()
            .find_map(|class| match class.as_str() {
                "Cool" => Some(Kind::Cool),
                class => Kind::of_numeric_type(class),
            })
            .map(|kind| (kind, shown))
    }

    /// `METHOD` on the number the undefined `target` coerces to: the warning
    /// (or the class's own `Numeric`), then the method.
    // Cost: one `.Numeric` call plus the method's.
    fn numify_then_call(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let number = self.numify_undefined_operand(target.clone(), "Numeric", None)?;
        self.call_method_with_values(number, method, args.to_vec())
    }

    /// Answer a numeric method called on a type object, or `None` when the
    /// call is not this module's (see the module docs).
    // Cost: O(1) name test; then O(d) for a user class, d = its MRO depth.
    pub(crate) fn undefined_numeric_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !target.is_package_value() {
            // `"9".IO.sqrt`: a path has `Cool`'s numeric methods.
            if is_io_path(target) && is_numeric_family(method) {
                if let Some(err) = core_arity_refusal("IO::Path", method, args) {
                    return Some(Err(err));
                }
                return Some(self.numify_defined_then_call(target, method, args));
            }
            return None;
        }
        if is_conversion(method) && args.is_empty() {
            let (kind, type_name) = self.undefined_numeric_kind(target)?;
            return Some(match conversion_refusal(kind, &type_name, method)? {
                Some(err) => Err(err),
                None => self.numify_then_call(target, method, args),
            });
        }
        if is_own_method(method) {
            let arity = usize::from(matches!(method, "roots" | "unpolar"));
            if args.len() != arity {
                return None;
            }
            let (kind, type_name) = self.undefined_numeric_kind(target)?;
            // An enum has its own `pred` and `succ`, for its members.
            if matches!(method, "pred" | "succ")
                && type_name != "Bool"
                && self.is_enum_type_object(target)
            {
                return Some(Err(wants_defined(&type_name, &type_name, method)));
            }
            return Some(match own_method(kind, &type_name, method)? {
                Undefined::Refuse(err) => Err(err),
                Undefined::Itself => Ok(target.clone()),
                Undefined::False => Ok(Value::FALSE),
                Undefined::Numify => self.numify_then_call(target, method, args),
            });
        }
        if !is_numeric_family(method) {
            return None;
        }
        let (kind, type_name) = self.undefined_numeric_kind(target)?;
        let core_type = if self.is_enum_type_object(target) {
            "Int"
        } else {
            &type_name
        };
        if let Some(err) = core_arity_refusal(core_type, method, args) {
            return Some(Err(err));
        }
        let profile = self.format_call_arg_profile(args);
        if let Some(err) = refusal(kind, &type_name, method, &profile) {
            return Some(Err(err));
        }
        Some(self.numify_then_call(target, method, args))
    }

    /// `NAME($x)` for a defined `$x` that is not a number: a `Cool` one (a
    /// list, a hash, a path) counts as its `.Numeric`, and anything else is
    /// refused by the routine's signature or by its `.Numeric` call. `None` for
    /// a number, a string, and a user object that answers either name itself.
    // Cost: O(1) for a number or a string; O(d) for a user object, d = its MRO
    // depth, besides the `.Numeric` call.
    fn numeric_sub_of_non_number(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let first = args[0].descalarize();
        let is_cool = match first.view() {
            ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
            | ValueView::Complex(..)
            | ValueView::Bool(_)
            | ValueView::Str(_) => {
                // `atan2(1, a => 1)`: the second argument is a number as well.
                let second = args.get(1).filter(|_| name == "atan2")?;
                return crate::runtime::require_numeric_candidate(second)
                    .err()
                    .map(Err);
            }
            // A named argument, which no candidate takes, is all there is.
            ValueView::Pair(..) if args.len() == 1 => {
                return Some(Err(RuntimeError::new(
                    "Too few positionals passed; expected 1 argument but got 0",
                )));
            }
            ValueView::Array(..)
            | ValueView::Seq(_)
            | ValueView::Hash(_)
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => true,
            ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Sub(_)
            | ValueView::WeakSub(_)
            | ValueView::Routine { .. }
            | ValueView::Set(..)
            | ValueView::Bag(..)
            | ValueView::Mix(..) => false,
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } => {
                // Every candidate is `x.NAME(...)`, a method `Real` has, and
                // so has a subclass of `Int` or `Num`.
                if crate::value::numeric_payload::numeric_payload_of(&attributes).is_some()
                    || crate::builtins::method_table::is_user_real_instance(self, first)
                {
                    return Some(self.call_method_with_values(
                        first.clone(),
                        name,
                        args[1..].to_vec(),
                    ));
                }
                if is_io_path(first) {
                    true
                } else if self.type_matches_value("Numeric", first)
                    || self.type_matches_value("Cool", first)
                    || self.has_user_method_including_role(class_name.as_str(), "Numeric")
                    || self.has_user_method_including_role(class_name.as_str(), name)
                {
                    return None;
                } else {
                    false
                }
            }
            _ => return None,
        };
        if is_cool && !matches!(name, "exp" | "cis" | "conj" | "is-prime") {
            return Some(self.numify_defined_then_call(first, name, &args[1..]));
        }
        let type_name = crate::value::types::what_type_name(first);
        Some(Err(match name {
            // Their catch-all candidate is `a.Numeric.NAME`, and a set, a bag, a
            // `Date` and a `DateTime` do have a `.Numeric`.
            "abs" | "atan2" | "floor" | "ceiling" | "round" if has_core_numeric(first) => {
                return Some(self.numify_defined_then_call(first, name, &args[1..]));
            }
            "abs" | "atan2" | "floor" | "ceiling" => {
                crate::runtime::numeric_no_match_error(&type_name)
            }
            "round" => RuntimeError::typed_msg(
                "X::Coerce::Impossible",
                format!(
                    "Impossible coercion from '{type_name}' into 'Numeric': \
                     no acceptable coercion method found"
                ),
            ),
            "conj" => return None,
            "is-prime" => make_method_not_found_error(name, &type_name, false),
            _ => routine_no_match(name, args),
        }))
    }

    /// `$x.Numeric.NAME(|args)`, where a `Failure` out of `.Numeric` throws.
    // Cost: the two calls.
    fn numify_defined_then_call(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let number = self.call_method_with_values(target.clone(), "Numeric", vec![])?;
        if let Some(err) = self.failure_to_runtime_error_if_unhandled(&number) {
            return Err(err);
        }
        self.call_method_with_values(number, method, args.to_vec())
    }

    /// The routine form: `NAME(T)` for an undefined first argument. `None`
    /// when the first argument is defined or the routine is not numeric.
    // Cost: O(1) for a defined first argument, else as
    // `undefined_numeric_method`.
    pub(crate) fn undefined_numeric_sub_gate(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let first = args.first()?;
        let is_nil = first.is_nil();
        if name == "chr" && args.len() == 1 && (is_nil || first.is_package_value()) {
            let type_name = crate::value::types::what_type_name(first);
            return Some(Err(if type_name == "Mu" {
                routine_no_match(name, args)
            } else if is_nil || self.undefined_numeric_kind(first).is_some() {
                no_match(name, if is_nil { "Nil" } else { &type_name }, "")
            } else {
                make_method_not_found_error(name, &type_name, false)
            }));
        }
        // `sum(Mu)` adds the one element to 0, and `+` takes no `Mu`.
        if name == "sum"
            && args.len() == 1
            && matches!(first.view(), ValueView::Package(n) if n == crate::sym!("Mu"))
        {
            return Some(Err(routine_no_match("infix:<+>", &[Value::int(0), first.clone()])));
        }
        // `lsb(Int:D)` is the only candidate.
        if matches!(name, "lsb" | "msb") && args.len() == 1 && (is_nil || first.is_package_value())
        {
            return Some(Err(routine_no_match(name, args)));
        }
        if !is_numeric_family(name) {
            if name == "roots"
                && crate::builtins::method_table::is_user_real_instance(self, first)
            {
                return Some(self.call_method_with_values(
                    first.clone(),
                    name,
                    args[1..].to_vec(),
                ));
            }
            return None;
        }
        if !(is_nil || first.is_package_value()) {
            return self.numeric_sub_of_non_number(name, args);
        }
        if matches!(name, "conj") {
            return None;
        }
        // A `Nil` argument is a `Cool` type object to every one of these.
        let (kind, type_name) = if is_nil {
            (Some(Kind::Cool), "Nil".to_string())
        } else {
            match self.undefined_numeric_kind(first) {
                Some((kind, type_name)) => (Some(kind), type_name),
                None => (None, crate::value::types::what_type_name(first)),
            }
        };
        let rest = &args[1..];
        let is_number = kind.is_some_and(|kind| kind != Kind::Cool);
        let numifies = match name {
            // `abs(\a)` is `abs(a.Numeric)`.
            "abs" | "atan2" => type_name != "Mu",
            "truncate" => false,
            "exp" | "cis" if !is_number => false,
            "cis" if matches!(kind, Some(Kind::Complex | Kind::Numeric)) => false,
            // Their catch-all candidate coerces any object.
            "floor" | "ceiling" | "round" if !is_number => type_name != "Mu",
            "log2" | "log10" if is_number => {
                return Some(Err(no_match("log", &type_name, "Num:D")));
            }
            "is-prime" if kind.is_none() => {
                return Some(Err(make_method_not_found_error(name, &type_name, false)));
            }
            _ if is_number => {
                return Some(self.call_method_with_values(first.clone(), name, rest.to_vec()));
            }
            _ => kind.is_some(),
        };
        if !numifies {
            return Some(Err(routine_no_match(name, args)));
        }
        // The call site noted its argument's name when the candidate numifies
        // the container; a numeric type's own coercion reads the value.
        let operand = if is_number { None } else { self.noted_operand_name() };
        Some(
            self.numify_undefined_operand(first.clone(), "Numeric", operand)
                .and_then(|number| self.call_method_with_values(number, name, rest.to_vec())),
        )
    }
}

/// Whether `value`, which is neither `Numeric` nor `Cool`, has a `.Numeric` of
/// the core.
// Cost: O(1), O(l) for a `DateTime`, l = leap seconds (a table of 28).
fn has_core_numeric(value: &Value) -> bool {
    match value.view() {
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => true,
        ValueView::Instance { attributes, .. } => {
            crate::value::temporal_core::temporal_number(&attributes.as_map()).is_some()
        }
        _ => false,
    }
}
