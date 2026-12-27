use super::*;

/// The typed `X::Multi::NoMatch` a value with no `.Numeric` candidate at all
/// raises when forced into a numeric context: every one of Rakudo's generic
/// numeric infix candidates ends in `.Numeric`, so an operand whose type
/// declares none fails that dispatch rather than numifying to some default.
/// `type_name` is the operand's own Raku type (`Whatever`, `Block`, `Sub`, a
/// user class name, ...).
pub(crate) fn numeric_no_match_error(type_name: &str) -> RuntimeError {
    mu_coercion_no_match_error("Numeric", type_name)
}

/// The `X::Multi::NoMatch` a plain object raises for `.Int` / `.Numeric`:
/// `Mu` declares only the `:U` candidate of each, so a defined instance of a
/// class with no such method matches nothing.
// Cost: O(1)
pub(crate) fn mu_coercion_no_match_error(method: &str, type_name: &str) -> RuntimeError {
    mu_coercion_no_match_error_named(method, type_name, "")
}

/// [`mu_coercion_no_match_error`] for a call that also passed named
/// arguments, spelled as Rakudo lists them after the invocant (`:fail-or-nil`).
// Cost: O(1)
pub(crate) fn mu_coercion_no_match_error_named(
    method: &str,
    type_name: &str,
    named: &str,
) -> RuntimeError {
    RuntimeError::typed_msg(
        "X::Multi::NoMatch",
        format!(
            "Cannot resolve caller {method}({type_name}:D: {named}); none of these signatures matches:{}",
            crate::runtime::builtin_method_sigs::candidate_lines("Mu", method),
            type_name = crate::value::user_facing_type_name(type_name),
        ),
    )
}

/// The `X::Constructor::BadType` of `.new` on an enum (or on `Bool`).
// Cost: O(|name|).
pub(crate) fn enum_not_instantiable_error(name: &str) -> RuntimeError {
    not_instantiable_error("Enum", name)
}

/// The `X::Constructor::BadType` of `.new` on a type of the kind `what`
/// (`Enum`, `Class`) that makes no objects.
// Cost: O(|name|).
pub(crate) fn not_instantiable_error(what: &str, name: &str) -> RuntimeError {
    RuntimeError::typed_msg(
        "X::Constructor::BadType",
        crate::runtime::did_you_mean::naive_word_wrap(
            &format!(
                "{what} '{}' is insufficiently type-like to be instantiated.  Did you mean 'class'?",
                crate::value::user_facing_type_name(name)
            ),
            72,
        ),
    )
}

/// Whether `value` is of a built-in type that declares no number at all, so
/// every numeric coercion of it fails its dispatch: a `Pair`, a bare
/// `Sub`/`Block`/`Method`/`Regex`/... (#9791), a `Promise` or
/// `Channel`, and a bare `Whatever`/`HyperWhatever` held in a variable (a curried `WhateverCode` is built at parse time and
/// never reaches an operator as itself).
// Cost: O(1)
pub(crate) fn has_no_number(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Whatever
            | ValueView::HyperWhatever
            | ValueView::Sub(_)
            | ValueView::WeakSub(_)
            | ValueView::Routine { .. }
            | ValueView::Regex(_)
            | ValueView::RegexWithAdverbs(_)
            | ValueView::Promise(_)
            | ValueView::Channel(_)
    )
}

/// `Err` when `value` has no candidate for `coercion` (`Numeric`, `Real` or
/// `Int`) and would otherwise silently numify to a wrong default (see
/// [`has_no_number`]). Every other operand — including an `Instance`, whose
/// own `.Numeric`/`.Bridge` bridging lives in `coerce_infix_operand_numeric` —
/// is `Ok(())`. A `Blob` and a `Capture` have a `Numeric` (their number of
/// elements) and no `Real`.
// Cost: O(1)
pub(crate) fn require_coercion_candidate(
    value: &Value,
    coercion: &str,
) -> Result<(), RuntimeError> {
    let held;
    let value = if value.is_container_ref() {
        held = value.deref_container();
        &held
    } else {
        value
    };
    if has_no_number(value)
        || coercion == "Int" && matches!(value.view(), ValueView::Version { .. })
        || coercion == "Real"
            && (matches!(value.view(), ValueView::Capture { .. })
                || crate::value::value_buf::buf_target(value).is_some())
    {
        return Err(mu_coercion_no_match_error(
            coercion,
            &crate::value::types::what_type_name(value),
        ));
    }
    Ok(())
}

/// [`require_coercion_candidate`] of an operand of the numeric infix `op`. A
/// `Version` has no number either, though the comparisons have a candidate for
/// two of them (`v1 < v2`).
// Cost: O(1)
pub(crate) fn require_infix_candidate(value: &Value, op: &str) -> Result<(), RuntimeError> {
    let coercion = infix_operand_coercion(op);
    if matches!(value.view(), ValueView::Version { .. })
        && !is_chain_comparison_op(op)
    {
        return Err(mu_coercion_no_match_error(coercion, "Version"));
    }
    require_coercion_candidate(value, coercion)
}

/// [`require_coercion_candidate`] for `.Numeric`, which a `Version` lacks too.
// Cost: O(1)
pub(crate) fn require_numeric_candidate(value: &Value) -> Result<(), RuntimeError> {
    if matches!(value.view(), ValueView::Version { .. }) {
        return Err(mu_coercion_no_match_error(
            "Numeric",
            value_type_name(value),
        ));
    }
    require_coercion_candidate(value, "Numeric")
}

/// The coercion method the generic candidate of the numeric infix `op` calls
/// on its operands.
// Cost: O(1)
pub(crate) fn infix_operand_coercion(op: &str) -> &'static str {
    match op {
        "div" => "Int",
        "%" | "%%" | "!%%" | "mod" | "<" | ">" | "<=" | ">=" | "<=>" => "Real",
        _ => "Numeric",
    }
}

pub(crate) fn is_chain_comparison_op(op: &str) -> bool {
    matches!(
        op,
        "==" | "!="
            | "<"
            | ">"
            | "<="
            | ">="
            | "==="
            | "=~="
            | "!=="
            | "=:="
            | "eqv"
            | "eq"
            | "ne"
            | "lt"
            | "gt"
            | "le"
            | "ge"
            | "before"
            | "after"
            | "~~"
            | "!~~"
            | "cmp"
            | "leg"
            | "<=>"
    ) || is_set_relation_op(op)
        || op.strip_prefix('!').is_some_and(is_set_relation_op)
        || matches!(
        op.strip_prefix('!'),
        Some("==")
            | Some("===")
            | Some("=:=")
            | Some("eqv")
            | Some("eq")
            | Some("ne")
            | Some("lt")
            | Some("gt")
            | Some("le")
            | Some("ge")
            | Some("before")
            | Some("after")
            | Some("cmp")
            | Some("leg")
            | Some("<=>")
    )
}

/// The set membership and set relation operators, in every spelling: like
/// the comparisons, they are chain-associative (`[⊆] $a, $b, $c` is
/// `$a ⊆ $b and $b ⊆ $c`).
// Cost: O(1).
pub(crate) fn is_set_relation_op(op: &str) -> bool {
    matches!(
        op,
        "(elem)"
            | "∈"
            | "∉"
            | "(cont)"
            | "∋"
            | "∌"
            | "(<=)"
            | "⊆"
            | "⊈"
            | "(>=)"
            | "⊇"
            | "⊉"
            | "(<)"
            | "⊂"
            | "⊄"
            | "(>)"
            | "⊃"
            | "⊅"
            | "(==)"
            | "≡"
            | "≢"
    )
}

/// Env marker identifying the identity-function carrier Sub built by
/// [`identity_callable`]. Resolved by `call_sub_value` the same way a
/// `__mutsu_compose_left`/`right` composition carrier is.
pub(crate) const IDENTITY_CALLABLE_MARKER: &str = "__mutsu_identity_callable";

/// The identity function `-> $x { $x }`, as a `Callable` value.
///
/// This is `infix:<∘>`'s zero-argument value: composing nothing leaves its
/// argument unchanged. It is built as a marker carrier rather than an AST
/// closure so it needs neither a compiler round-trip nor an interpreter
/// handle — `reduction_identity` is a pure function of the operator name.
pub(crate) fn identity_callable() -> Value {
    use std::sync::atomic::{AtomicU64, Ordering};
    static IDENTITY_ID: AtomicU64 = AtomicU64::new(2_000_000);
    let mut env = crate::env::Env::new();
    env.insert(IDENTITY_CALLABLE_MARKER.to_string(), Value::TRUE);
    Value::make_sub_with_id(
        crate::sym!(""),
        crate::sym!("<identity>"),
        vec!["arg0".to_string()],
        Vec::new(),
        Vec::new(),
        false,
        env,
        IDENTITY_ID.fetch_add(1, Ordering::Relaxed),
    )
}

/// Return the zero-argument identity for a reduction operator.
///
/// `None` distinguishes operators with no zero-argument meaning from operators
/// whose identity is itself undefined (notably `orelse`).  Callers which are
/// actually evaluating an empty reduction must turn `None` into the
/// `X::NoZeroArgMeaning` Failure required by Raku.
pub(crate) fn reduction_identity_opt(op: &str) -> Option<Value> {
    // `%%` is chain-associative for non-empty reductions, but unlike the
    // comparison operators it has no zero-argument candidate in Rakudo.
    if op == "%%" {
        return None;
    }
    if is_chain_comparison_op(op) {
        return Some(Value::TRUE);
    }
    Some(match op {
        "+" | "-" | "+|" | "+^" => Value::int(0),
        "*" | "**" => Value::int(1),
        "+&" => Value::int(-1), // +^0 (all bits set)
        "~" | "~|" | "~^" => Value::str(String::new()),
        "&&" | "and" | "?&" => Value::TRUE,
        "||" | "or" | "?|" | "^^" => Value::FALSE,
        "?^" => Value::FALSE,
        "//" => Value::package(crate::symbol::wk::any()),
        "orelse" => Value::NIL,
        "andthen" | "notandthen" => Value::TRUE,
        "xor" => Value::FALSE,
        "min" => Value::num(f64::INFINITY),
        "max" => Value::num(f64::NEG_INFINITY),
        "minmax" => Value::generic_range(
            Value::num(f64::INFINITY),
            Value::num(f64::NEG_INFINITY),
            false,
            false,
        ),
        // Junction operators
        "&" => Value::junction(crate::value::JunctionKind::All, Vec::new()),
        "|" => Value::junction(crate::value::JunctionKind::Any, Vec::new()),
        "^" => Value::junction(crate::value::JunctionKind::One, Vec::new()),
        // Set operators
        "(-)" | "∖" | "(|)" | "∪" | "(&)" | "∩" | "(^)" | "⊖" => Value::set(HashSet::new()),
        "(.)" | "⊍" | "(+)" | "⊎" => Value::bag(HashMap::new()),
        // Comma: empty list
        "," => Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(Vec::new())),
            ArrayKind::List,
        ),
        // Zip: empty Seq (Raku returns a Seq for arity-0 Z)
        "X" | "Z" => Value::seq(Vec::new()),
        // Function composition: the identity element of `∘` is the identity
        // FUNCTION, so `[∘]` over an empty operand list is a working `Callable`
        // (`my &composed = [∘]; composed("foo")` returns `"foo"`), not a scalar.
        "o" | "\u{2218}" => identity_callable(),
        _ => {
            // Hyper operator forms: >>op<<, >>op>>, <<op<<, <<op>>
            if let Some(inner) = crate::compiled_operator::strip_hyper_delimiters(op) {
                return reduction_identity_opt(inner);
            }
            return None;
        }
    })
}

/// Identity lookup for contexts where an unknown operator historically means
/// `Nil`. Empty reduction evaluation should use [`reduction_identity_opt`].
pub(crate) fn reduction_identity(op: &str) -> Value {
    reduction_identity_opt(op).unwrap_or(Value::NIL)
}
