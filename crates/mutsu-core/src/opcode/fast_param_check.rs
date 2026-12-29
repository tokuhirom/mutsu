//! The light call paths' pure parameter type checks (moved below the VM for
//! the core crate split, ADR-22524 D2): answered from a value's shape alone,
//! so the bytecode's parameter plans (`opcode_param_fills`) can precompute with
//! them and the VM's bind sites share them.

use crate::symbol::Symbol;
use crate::value::{Value, ValueView};

/// Whether `val`, which already satisfies the nominal base of a `:D`/`:U`
/// parameter (`crate::opcode::TypeSmiley::param_kind_admits` kinds only),
/// satisfies its smiley. Every value such a base admits is a type object
/// (the base or a role mixed onto it) or a defined object, so the shape
/// decides.
// Cost: O(1).
pub fn light_param_smiley_admits(val: &Value, smiley: crate::opcode::TypeSmiley) -> bool {
    let val = val.descalarize();
    let undefined = match val.view() {
        ValueView::Package(_) => true,
        ValueView::Mixin(inner, _) => matches!(inner.view(), ValueView::Package(_)),
        _ => val.is_nil(),
    };
    undefined == (smiley == crate::opcode::TypeSmiley::Undefined)
}

/// The VM's `fast_type_check` against a constraint already classified at
/// registration time ([`crate::opcode::FastParamCheck`]).
///
/// Dispatches on the *value*'s shape once and answers from a `u8` tag,
/// where the by-name form matches the constraint string on every call and
/// re-inspects the value up to three times. The arms mirror that function
/// exactly -- keep them in step.
#[inline]
pub fn fast_type_check_tagged(
    val: &Value,
    kind: crate::opcode::FastParamType,
    name_sym: Symbol,
) -> bool {
    use crate::opcode::FastParamType as T;
    // An itemized value (`Scalar`) satisfies a nominal constraint exactly
    // when what it holds does. A Bool stored into a real Hash element is
    // itemized (`itemize_for_hash_element`), so `sub f(Bool $b)` called
    // with `%h<k>` must see the Bool, not the item (#10638).
    let val = val.descalarize();
    // This form has no interpreter to consult, so a `UInt` shape it cannot
    // answer inline is refused -- the safe direction for its one caller
    // without one (the const-fill precompute keeps such a routine off the
    // light paths). The bind sites go through `light_assisted_check`.
    if kind.interp_assisted() {
        return assisted_inline_answer(val, kind) == Some(true);
    }
    match val.view() {
        // Allomorphs and other mixins go through the full `isa_check`, as
        // in the by-name form: an `IntStr` satisfies both `Int` and `Str`.
        // A native kind's `name_sym` is its own lowercase spelling
        // (`"int"`/`"str"`/`"num"`), which `isa_check` never matches --
        // every MRO name it builds is the boxed spelling (`Value::isa_or_
        // does_check`'s `my_type` is always `"Int"`/`"Str"`/`"Num"`, never
        // lowercase). Check against the boxed counterpart instead: an
        // allomorph "is" its native type in exactly the same cases it
        // "is" the boxed one (raku: `sub f(str $x){}; f(<42>)` binds the
        // `IntStr`'s string half, just like a boxed `Str $x` would).
        // Regression: an `IntStr`/`NumStr`/... argument to a native
        // `str`/`num`/`int` parameter was wrongly rejected before this,
        // since the light path did not exist for these constraints until
        // #8686 Phase 0 admitted them.
        ValueView::Mixin(..) => match kind {
            T::NativeInt | T::NativeIntSized => val.isa_check("Int"),
            T::NativeStr => val.isa_check("Str"),
            T::NativeNum => val.isa_check("Num"),
            _ => name_sym.with_str(|n| val.isa_check(n)),
        },
        // A bare type object satisfies a smiley-less nominal constraint of
        // its own name (`Int` for `Int $a`), and `Any`/`Mu`.
        // Interning is injective, so the `Symbol` compare is exactly the
        // by-name form's `sym.as_str() == type_name`. A native `int`/
        // `str`/`num` constraint is deliberately NOT admitted by this
        // arm even when it happens to equal `name_sym`: native types
        // cannot hold a type object at all (`f(int)` dies "Cannot unbox
        // a type object ... to int" -- see the coercion step at the
        // light-call bind sites, which is where that rejection actually
        // happens for a `NativeInt`/`NativeStr`/`NativeNum` kind; no
        // legitimate caller value ever reaches this arm with one of
        // those kinds since a Raku source program has no way to name a
        // lowercase native type in term position as a bare word).
        // The `Bool` type object is an `Int` type object too (Bool is-an Int),
        // and so is a native integer type object (`uint16 ~~ Int` on rakudo:
        // NativeCall's `nativecast(Int $target-type, ...)` takes one); the
        // native float and string type objects are `Num` and `Str` ones.
        ValueView::Package(sym) => {
            kind == T::Wild
                || sym == name_sym
                || match kind {
                    T::Int => {
                        sym.with_str(|n| n == "Bool" || crate::native_types::is_native_int_type(n))
                    }
                    T::Num => sym.with_str(|n| matches!(n, "num" | "num32" | "num64")),
                    T::Str => sym.with_str(|n| n == "str"),
                    _ => false,
                }
        }
        // `NativeInt` also accepts `Bool` and `BigInt` here -- the actual
        // Bool-unbox / range-check / wrap coercion (which can fail for an
        // out-of-range `BigInt`) runs at the bind site right after this
        // check passes (#8686 Phase 0), not in this pure predicate.
        ValueView::Int(_) | ValueView::BigInt(_) => {
            matches!(kind, T::Int | T::NativeInt | T::NativeIntSized | T::Wild)
        }
        ValueView::Str(_) => matches!(kind, T::Str | T::NativeStr | T::Wild),
        ValueView::Num(_) => matches!(kind, T::Num | T::NativeNum | T::Wild),
        // `Bool` is-an `Int`: it satisfies an `Int` constraint too.
        ValueView::Bool(_) => matches!(
            kind,
            T::Bool | T::Int | T::NativeInt | T::NativeIntSized | T::Wild
        ),
        ValueView::Rat(_, _) => matches!(kind, T::Rat | T::Wild),
        // An enum value satisfies the base type its values carry (`our Str
        // enum S «:A<a>»` — `S::A` is a `Str`) as well as its own enum type,
        // which the catch-all `Wild`-only arm below cannot express. Mirrors
        // the by-name `fast_type_check`.
        ValueView::Enum {
            enum_type, value, ..
        } => match (kind, value) {
            (T::Wild, _)
            | (T::Str | T::NativeStr, crate::value::EnumValue::Str(_))
            | (T::Int | T::NativeInt | T::NativeIntSized, crate::value::EnumValue::Int(_)) => true,
            _ => enum_type == name_sym,
        },
        // Every other value shape satisfies only `Any`/`Mu` -- the
        // by-name form's `_` arm compares `value_type_name(val)` against a
        // name that, on this path, is always one of the five concrete
        // types above, so it can only be false.
        _ => kind == T::Wild,
    }
}

/// The `UInt` answer for a value whose shape alone decides it, or `None`.
// Cost: O(1).
#[inline]
pub fn uint_inline_answer(val: &Value) -> Option<bool> {
    match val.view() {
        ValueView::Int(i) => Some(i >= 0),
        ValueView::BigInt(b) => Some(b.sign() != num_bigint::Sign::Minus),
        // `False` is 0 and `True` is 1: both are non-negative `Int`s.
        ValueView::Bool(_) => Some(true),
        _ => None,
    }
}

/// The `Numeric` (or, with `real`, `Real`) answer for a value whose shape
/// alone decides it, or `None`: a built-in number is one, a string or a
/// list is not, and a type object, an allomorph, an enum value or an
/// object is left to the type matcher.
// Cost: O(1).
#[inline]
pub fn numeric_inline_answer(val: &Value, real: bool) -> Option<bool> {
    match val.view() {
        ValueView::Int(_)
        | ValueView::BigInt(_)
        | ValueView::Num(_)
        | ValueView::Bool(_)
        | ValueView::Rat(..)
        | ValueView::FatRat(..)
        | ValueView::BigRat(..) => Some(true),
        ValueView::Complex(..) => Some(!real),
        ValueView::Str(_) | ValueView::Array(..) | ValueView::Hash(_) | ValueView::Nil => {
            Some(false)
        }
        _ => None,
    }
}

/// Whether `val` is a built-in object that is plainly both an `Any` and
/// defined.
// Cost: O(1).
#[inline]
fn plain_object(val: &Value) -> bool {
    matches!(
        val.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
    )
}

/// The inline answer of an interpreter-assisted kind
/// ([`crate::opcode::FastParamType::interp_assisted`]), or `None` when
/// only the type matcher can decide `val`.
// Cost: O(1).
#[inline]
pub fn assisted_inline_answer(val: &Value, kind: crate::opcode::FastParamType) -> Option<bool> {
    use crate::opcode::FastParamType as T;
    match kind {
        T::UInt => uint_inline_answer(val),
        T::Numeric => numeric_inline_answer(val, false),
        T::Real => numeric_inline_answer(val, true),
        T::AnyDefinite => plain_object(val).then_some(true),
        T::AnyUndefined => plain_object(val).then_some(false),
        _ => None,
    }
}

/// Whether a type name is one of the basic types that the fast type check
/// handles: a light-checkable name, or a boxed concrete one, `Any` or `Mu`
/// with a `:D`/`:U` smiley (see [`crate::opcode::FastParamCheck::of_param`]).
// Cost: O(1).
pub fn is_fast_type_name(name: &str) -> bool {
    match crate::opcode::TypeSmiley::split(name) {
        (base, None) => crate::opcode::FastParamType::of(base).is_some(),
        (base, Some(smiley)) => {
            crate::opcode::FastParamType::of(base)
                .is_some_and(crate::opcode::TypeSmiley::param_kind_admits)
                || crate::opcode::FastParamType::of_top_type(base, smiley).is_some()
        }
    }
}

/// [`is_fast_type_name`] for a declared return type, which may also carry a
/// `:D` / `:U` smiley (`--> Bool:D`): the light return check answers the
/// smiley itself and the base by tag.
// Cost: O(1).
pub fn is_fast_return_type_name(name: &str) -> bool {
    is_fast_type_name(crate::opcode::TypeSmiley::split(name).0)
}
