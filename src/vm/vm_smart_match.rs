use crate::runtime::Interpreter;
use crate::value::{Value, ValueView};
use crate::vm::vm_match_operands::MatchRead;

/// Whether `class_name` names the built-in `IO::Path` family — `IO::Path` plus
/// its SPEC-variant subclasses. Rakudo declares `ACCEPTS` (and the file-test
/// `:e`/`:d`/… candidates) on `IO::Path`, so every subclass inherits them;
/// matching the exact name only made `IO::Path::Unix.new('/foo/').add('bar') ~~
/// IO::Path::Unix.new('/foo/bar')` fall through to the generic instance
/// comparison and answer False.
fn is_io_path_family(class_name: &crate::symbol::Symbol) -> bool {
    Interpreter::is_io_path_lexical_class(class_name.as_str())
}

/// Extract path and CWD from IO::Path attributes.
fn io_path_attrs(attrs: &crate::gc::Gc<crate::value::InstanceAttrs>) -> (String, String) {
    let path = attrs
        .as_map()
        .get("path")
        .map(|v: &Value| v.to_string_value())
        .unwrap_or_default();
    let cwd = attrs
        .as_map()
        .get("cwd")
        .map(|v: &Value| v.to_string_value())
        .unwrap_or_else(|| {
            std::env::current_dir()
                .map(|p| p.to_string_lossy().to_string())
                .unwrap_or_else(|_| ".".to_string())
        });
    (path, cwd)
}

/// Check if a value requires interpreter-based smart matching when used as LHS.
/// These types have their own dispatch (junction threading, callable invocation,
/// regex matching, type hierarchy checks, etc.).
fn needs_interpreter_lhs(v: &Value) -> bool {
    matches!(
        v.view(),
        ValueView::Junction { .. }
            | ValueView::Sub(_)
            | ValueView::Regex(_)
            | ValueView::RegexWithAdverbs { .. }
            | ValueView::Routine { .. }
            | ValueView::Package(_)
            | ValueView::CustomType { .. }
            | ValueView::ParametricRole { .. }
    )
}

/// Try to evaluate a smart match between `left` and `right` without needing the
/// interpreter.  Returns `Some(bool)` for type pairs that can be resolved purely
/// from the values themselves, or `None` when the interpreter is required (regex
/// matching, callable invocation, type-object checks with class registries, etc.).
/// True when `v` is a numeric matcher for smart-match purposes — a bare numeric
/// type or a numeric allomorph/mixin (`<5>`, `<5.0>`, `42 but Role`). Used to
/// decide whether an allomorph LHS should compare by its numeric base.
pub(crate) fn is_numericish_matcher(v: &Value) -> bool {
    match v.view() {
        ValueView::Int(_)
        | ValueView::BigInt(_)
        | ValueView::Num(_)
        | ValueView::Rat(_, _)
        | ValueView::FatRat(_, _)
        | ValueView::BigRat(_, _)
        | ValueView::Complex(_, _) => true,
        ValueView::Mixin(inner, _) => is_numericish_matcher(inner.as_ref()),
        _ => false,
    }
}

/// `~~` between two plain numbers of which one is a big integer or rational:
/// their `==`. `None` for any other pair.
// Cost: O(1) for any other pair, else O(d), d = digits of the bigger operand.
pub(crate) fn big_number_match(left: &Value, right: &Value) -> Option<bool> {
    let big = |v: &Value| matches!(v.view(), ValueView::BigInt(_) | ValueView::BigRat(..));
    let equal = crate::vm::vm_comparison_ops::numbers_equal;
    if !big(left) && !big(right) {
        return None;
    }
    match (left.view(), right.view()) {
        (ValueView::Mixin(..), _) | (_, ValueView::Mixin(..)) => None,
        (ValueView::Complex(re, im), _) if is_numericish_matcher(right) => {
            Some(im == 0.0 && equal(&Value::num(re), right))
        }
        (_, ValueView::Complex(re, im)) if is_numericish_matcher(left) => {
            Some(im == 0.0 && equal(left, &Value::num(re)))
        }
        _ if is_numericish_matcher(left) && is_numericish_matcher(right) => {
            Some(equal(left, right))
        }
        _ => None,
    }
}

/// Whether two machine-size fractions `(numerator, denominator)` are equal.
/// The products are 128 bits wide: they pass an `i64`.
// Cost: O(1).
pub(crate) fn rats_equal(a: (i64, i64), b: (i64, i64)) -> bool {
    i128::from(a.0) * i128::from(b.1) == i128::from(b.0) * i128::from(a.1)
}

/// `Str ~~ Numeric`: whether `text` stands for the number `matcher`
/// (`"0x10" ~~ 16`, `"" ~~ 0`). A string that is no number matches none.
// Cost: O(n) to read a number of up to 18 digits, n = bytes of `text`.
pub(crate) fn text_number_match(text: &str, matcher: &Value) -> bool {
    let Some(number) = crate::runtime::str_numeric::parse_raku_str_to_numeric(text) else {
        return false;
    };
    pure_smart_match(&number, matcher)
        .unwrap_or_else(|| crate::vm::vm_comparison_ops::numbers_equal(&number, matcher))
}

/// `Iterable ~~ Numeric`: `Numeric.ACCEPTS` compares `topic == self`, so a
/// list, a buffer, a hash, a QuantHash or a Seq smart-matched against a number
/// numifies through its own `.Numeric` -- the element count of a list, hash,
/// Set or Seq, the total weight of a Bag or Mix -- which is
/// [`crate::value::radix_numeric::coerce_to_numeric`], the one numification the numeric
/// operators use (#17915). `[1,2,3] ~~ 3`, `set(1,2) ~~ 2` and
/// `blob8.new(0 xx 32) ~~ 32` (the EC dist's `blob8 $seed where b div 8`
/// constraint) are True. `None` when `left` is none of these or `right` is not
/// a plain number. Shared by the VM's `pure_smart_match` and the interpreter's
/// `smart_match`.
// Cost: O(1) for a list, hash, Set or Seq whose count is stored; O(k) for a
// Bag/Mix total, k = keys.
pub(crate) fn positional_numeric_smart_match(left: &Value, right: &Value) -> Option<bool> {
    if !is_numericish_matcher(right) || matches!(right.view(), ValueView::Mixin(..)) {
        return None;
    }
    let numeric = match left.view() {
        ValueView::Array(..)
        | ValueView::Hash(..)
        | ValueView::Set(..)
        | ValueView::Bag(..)
        | ValueView::Mix(..) => crate::value::radix_numeric::coerce_to_numeric(left.clone()),
        // A Seq whose elements are already there (a deferred source is left
        // to the interpreter, which can pull it).
        ValueView::Seq(body) if !body.needs_touch() => {
            crate::value::radix_numeric::coerce_to_numeric(left.clone())
        }
        ValueView::Instance { attributes, .. }
            if crate::value::value_buf::has_buf_elems(&attributes) =>
        {
            Value::int(crate::value::value_buf::buf_len_or_zero(&attributes) as i64)
        }
        // A `Match` is the number its text stands for.
        ValueView::Instance { .. } if left.is_match_instance() => {
            return Some(text_number_match(&left.to_string_value(), right));
        }
        // A `Date` is its day count, a `DateTime` the seconds of its Instant.
        ValueView::Instance { attributes, .. } => {
            match crate::builtins::arith::instance_instant_value(left) {
                Some(tai) => Value::num(tai),
                None => crate::value::temporal_core::temporal_number(&attributes.as_map())?,
            }
        }
        _ => return None,
    };
    // `NaN` asks whether the topic is one.
    if Interpreter::value_is_nan(right) {
        return Some(Interpreter::value_is_nan(&numeric));
    }
    Some(super::vm_match_operands::numbers_match(&numeric, right))
}

/// `IO::Path ~~ :e/:d/:f/:l/:r/:w/:x/:rw/:rwx/:s/:z` file-test result (and
/// negated forms `:!e`, ...), shared by the `Pair`- and `ValuePair`-flavour
/// match arms in `pure_smart_match` below.
pub(crate) fn io_path_file_test_result(
    key: &str,
    negated: bool,
    path_str: Option<String>,
    cwd_str: Option<String>,
) -> bool {
    let Some(p) = path_str else {
        return negated;
    };
    let cwd = cwd_str.unwrap_or_else(|| {
        std::env::current_dir()
            .map(|path| path.to_string_lossy().into_owned())
            .unwrap_or_else(|_| ".".to_string())
    });
    let absolute = std::path::Path::new(&cwd).join(&p);
    // The method's own test; a missing path answers False, like the
    // method's Failure does in boolean context.
    let result = crate::runtime::io_file_test(&absolute, key).unwrap_or(false);
    if negated { !result } else { result }
}

pub(crate) fn pure_smart_match(left: &Value, right: &Value) -> Option<bool> {
    // Scalar itemization does not change a Range's smart-match value semantics.
    // Preserve the wrapper for item/list-context decisions elsewhere, then read
    // through it here before the Range-specific arms below.
    if let ValueView::Scalar(inner) = left.view()
        && inner.is_range()
    {
        return pure_smart_match(inner, right);
    }
    if let ValueView::Scalar(inner) = right.view()
        && inner.is_range()
    {
        return pure_smart_match(left, inner);
    }
    match super::vm_match_operands::read_match_operands(left, right) {
        Some(MatchRead::Answer(answer)) => return Some(answer),
        Some(MatchRead::Operands(left, right)) => return pure_smart_match(&left, &right),
        None => {}
    }
    // An allomorph / numeric mixin (`<5.0>` RatStr) on the LHS compares by its
    // numeric base when the matcher is numeric: `<5.0> ~~ 5` and `<5.0> ~~ <5>`
    // are True. Guard on a numeric RHS so a Str matcher keeps the allomorph's
    // string half (`<5.0> ~~ "5"` stays False, `~~ "5.0"` stays True).
    if let ValueView::Mixin(inner, _) = left.view()
        && is_numericish_matcher(right)
    {
        return pure_smart_match(&inner.as_ref().clone(), right);
    }
    // Symmetrically, a numeric LHS against an allomorph RHS matcher compares by
    // the RHS's numeric base (`5.0 ~~ <5>` is True). A Str LHS is excluded, so
    // `"5.0" ~~ <5>` keeps the RHS allomorph's string-matcher semantics (False).
    if let ValueView::Mixin(inner, _) = right.view()
        && (is_numericish_matcher(left)
            || matches!(left.view(), ValueView::Bool(_)) && is_numericish_matcher(right))
    {
        return pure_smart_match(left, &inner.as_ref().clone());
    }

    // `Str.ACCEPTS` reads the text of a string itself, not the `.Str` of a
    // role mixed into it: `("abc" but "shown") ~~ "abc"`.
    if let ValueView::Mixin(inner, _) = left.view()
        && let (ValueView::Str(text), ValueView::Str(matcher)) = (inner.view(), right.view())
    {
        return Some(*text == *matcher);
    }

    match (left.view(), right.view()) {
        // Whatever / HyperWhatever on RHS always matches (`$x ~~ (**)` is True for
        // any value — a bare `**` pattern matches everything, like `*`).
        (_, ValueView::Whatever | ValueView::HyperWhatever) => Some(true),

        // A Str matcher uses the enum's string form, like Str.ACCEPTS on
        // any other defined topic.
        (ValueView::Enum { .. }, ValueView::Str(matcher)) => {
            Some(**matcher == left.to_string_value())
        }

        // Two members of one enum match when they are the same member, whatever
        // their values are.
        (
            ValueView::Enum {
                enum_type: left_type,
                index: left_index,
                ..
            },
            ValueView::Enum {
                enum_type: right_type,
                index: right_index,
                ..
            },
        ) if left_type == right_type => Some(left_index == right_index),

        // The remaining enum comparisons use the underlying value, as in
        // Raku's `Enumeration.ACCEPTS` — even a
        // plain `Int ~~ SomeEnumConstant` matches when the numbers agree, and
        // this even crosses enum types (`Red ~~ Apple` is True when both
        // underlying values are 0). Without this, `given/when` against an enum
        // constant derived from a bitmask (`$byte +& CBOR_MajorType_Mask`, a
        // very common CBOR/binary-protocol idiom) always silently fell through
        // to the interpreter's generic string-equality fallback, comparing the
        // stringified Int ("0") against the enum key's own name ("CBOR_UInt")
        // — always False. Recursing after unwrapping propagates `None` (so
        // junction autothreading etc. on the OTHER side still falls through to
        // the interpreter unaffected) whenever the unwrapped comparison isn't
        // itself handled by a `pure_smart_match` arm.
        (ValueView::Enum { value: v, .. }, _) => pure_smart_match(&v.to_value(), right),
        (_, ValueView::Enum { value: v, .. }) => pure_smart_match(left, &v.to_value()),

        // DateTime ~~ Date: compare date parts
        (
            ValueView::Instance {
                class_name: left_class,
                attributes: left_attrs,
                ..
            },
            ValueView::Instance {
                class_name: right_class,
                attributes: right_attrs,
                ..
            },
        ) if left_class == crate::sym!("DateTime") && right_class == crate::sym!("Date") => {
            let (y, m, d, _, _, _, _) =
                crate::builtins::methods_0arg::temporal::datetime_attrs(&(left_attrs).as_map());
            let (ry, rm, rd) =
                crate::builtins::methods_0arg::temporal::date_attrs(&(right_attrs).as_map());
            Some(y == ry && m == rm && d == rd)
        }

        // Version ~~ Version
        (
            ValueView::Version { .. },
            ValueView::Version {
                parts, plus, minus, ..
            },
        ) => Some(Interpreter::version_smart_match(left, parts, plus, minus)),
        // An object of an `is Version` class is matched as the version it holds.
        (ValueView::Instance { attributes, .. }, ValueView::Version { .. })
            if attributes.contains_key(crate::symbol::wk::version_payload()) =>
        {
            let held = attributes
                .as_map()
                .get(crate::symbol::wk::version_payload())
                .cloned()?;
            pure_smart_match(&held, right)
        }

        // When RHS is NaN, check if LHS is also NaN
        (_, ValueView::Num(b)) if b.is_nan() && !needs_interpreter_lhs(left) => {
            Some(Interpreter::value_is_nan(left))
        }
        (ValueView::Num(a), _)
            if a.is_nan()
            && !needs_interpreter_lhs(right)
            // A Pair names a method to ask.
            && !matches!(right.view(), ValueView::Pair(..) | ValueView::ValuePair(..)) =>
        {
            Some(Interpreter::value_is_nan(right))
        }
        // `0/0` is NaN too: cross-multiplied it would equal every number.
        (_, ValueView::Rat(0, 0) | ValueView::FatRat(0, 0)) if !needs_interpreter_lhs(left) => {
            Some(Interpreter::value_is_nan(left))
        }
        (ValueView::Rat(0, 0) | ValueView::FatRat(0, 0), _) if is_numericish_matcher(right) => {
            Some(Interpreter::value_is_nan(right))
        }

        // Complex comparisons (NaN-aware)
        (ValueView::Complex(ar, ai), ValueView::Complex(br, bi)) => {
            let a_nan = ar.is_nan() || ai.is_nan();
            let b_nan = br.is_nan() || bi.is_nan();
            if a_nan && b_nan {
                Some(true)
            } else if a_nan || b_nan {
                Some(false)
            } else {
                Some(ar == br && ai == bi)
            }
        }
        (ValueView::Int(a), ValueView::Complex(br, bi)) => Some((a as f64) == br && bi == 0.0),
        (ValueView::Complex(ar, ai), ValueView::Int(b)) => Some(ar == (b as f64) && ai == 0.0),
        (ValueView::Num(a), ValueView::Complex(br, bi)) => {
            if a.is_nan() && (br.is_nan() || bi.is_nan()) {
                Some(true)
            } else {
                Some(a == br && bi == 0.0)
            }
        }
        (ValueView::Complex(ar, ai), ValueView::Num(b)) => {
            if b.is_nan() && (ar.is_nan() || ai.is_nan()) {
                Some(true)
            } else {
                Some(ar == b && ai == 0.0)
            }
        }
        (ValueView::Complex(ar, ai), ValueView::Rat(n, d)) => {
            if d != 0 {
                Some(ar == (crate::value::rat_to_f64(n, d)) && ai == 0.0)
            } else {
                Some(false)
            }
        }
        (ValueView::Rat(n, d), ValueView::Complex(br, bi)) => {
            if d != 0 {
                Some((crate::value::rat_to_f64(n, d)) == br && bi == 0.0)
            } else {
                Some(false)
            }
        }

        // `Numeric.ACCEPTS` is `==`, which reads an operand too big for the
        // arms below exactly: `10**30 ~~ 1e30`.
        _ if big_number_match(left, right).is_some() => big_number_match(left, right),

        // Numeric equality
        (ValueView::Int(a), ValueView::Int(b)) => Some(a == b),
        (ValueView::Num(a), ValueView::Num(b)) => Some(a == b),
        (ValueView::Int(a), ValueView::Num(b)) => Some((a as f64) == b),
        (ValueView::Num(a), ValueView::Int(b)) => Some(a == (b as f64)),
        (ValueView::Rat(an, ad), ValueView::Rat(bn, bd)) => Some(rats_equal((an, ad), (bn, bd))),
        (ValueView::Int(a), ValueView::Rat(n, d)) => Some(rats_equal((a, 1), (n, d))),
        (ValueView::Rat(n, d), ValueView::Int(b)) => Some(rats_equal((n, d), (b, 1))),

        // String equality
        (ValueView::Str(a), ValueView::Str(b)) => Some(*a == *b),

        // Str ~~ Numeric: the number the string stands for.
        (ValueView::Str(a), _)
            if is_numericish_matcher(right) && !matches!(right.view(), ValueView::Mixin(..)) =>
        {
            Some(text_number_match(&a, right))
        }
        // A `Str` compares as a string: `30 ~~ "30.0"` is False.
        (ValueView::Int(a), ValueView::Str(b)) => Some(b.as_str() == a.to_string()),
        (ValueView::Nil, ValueView::Str(s)) => Some(s.is_empty()),

        // Array/List and Blob/Buf ~~ Numeric (see `positional_numeric_smart_match`).
        (ValueView::Array(..) | ValueView::Instance { .. }, _)
            if positional_numeric_smart_match(left, right).is_some() =>
        {
            positional_numeric_smart_match(left, right)
        }

        // IO::Path ~~ IO::Path: compare by cleanup.absolute
        (
            ValueView::Instance {
                class_name: cn_a,
                attributes: attrs_a,
                ..
            },
            ValueView::Instance {
                class_name: cn_b,
                attributes: attrs_b,
                ..
            },
        ) if is_io_path_family(&cn_a) && is_io_path_family(&cn_b) => Some(
            Interpreter::io_path_accepts_key(&attrs_a.as_map())
                == Interpreter::io_path_accepts_key(&attrs_b.as_map()),
        ),

        // Buf/Blob ~~ Buf/Blob: compare byte contents
        (
            ValueView::Instance {
                class_name: cn_a, ..
            },
            ValueView::Instance {
                class_name: cn_b, ..
            },
        ) if crate::runtime::utils::is_buf_or_blob_class(cn_a.as_str())
            && crate::runtime::utils::is_buf_or_blob_class(cn_b.as_str()) =>
        {
            Some(Interpreter::buf_order(left, right).is_eq())
        }

        // Instance ~~ Instance: value types use eqv, others use identity
        (
            ValueView::Instance { class_name: lc, .. },
            ValueView::Instance { class_name: rc, .. },
        ) if lc == rc
            && matches!(
                lc.resolve().as_ref(),
                "Date" | "DateTime" | "Duration" | "Instant"
            ) =>
        {
            // `DateTime.ACCEPTS` is `==`: the same instant, whatever the time
            // zone (#18818).
            if lc == crate::sym!("DateTime")
                && let (
                    ValueView::Instance { attributes: la, .. },
                    ValueView::Instance { attributes: ra, .. },
                ) = (left.view(), right.view())
            {
                use crate::value::temporal_core::datetime_attrs;
                use crate::value::temporal_second::datetime_to_tai_nanos;
                return Some(
                    datetime_to_tai_nanos(&datetime_attrs(&la.as_map()))
                        == datetime_to_tai_nanos(&datetime_attrs(&ra.as_map())),
                );
            }
            Some(left.eqv(right))
        }

        // A Match on the right is an already-decided match result, so it passes through
        // like a Bool does: `$_ ~~ ($str ~~ /a/)` is true whatever the topic is. This is
        // what makes `EXPR when $x ~~ /re/` work with no `given` to set the topic.
        (_, ValueView::Instance { .. }) if right.is_match_instance() => Some(right.truthy()),

        // Mu instances: Mu ~~ Mu.new is True
        (
            ValueView::Package(lhs_type),
            ValueView::Instance {
                class_name: rhs_class,
                ..
            },
        ) if rhs_class == crate::sym!("Mu") => Some(lhs_type == crate::sym!("Mu")),

        // When LHS is a type object (Package) and RHS is not a Package/type,
        // return false (handled more completely in the interpreter for type hierarchy)
        (ValueView::Package(_), ValueView::Instance { .. }) => Some(false),

        // When RHS is a Bool, result is that Bool
        (_, ValueView::Bool(b))
            if !matches!(
                left.view(),
                ValueView::Package(_) | ValueView::Instance { .. }
            ) && !needs_interpreter_lhs(left) =>
        {
            Some(b)
        }

        // Hash ~~ Hash is `self eqv m`, which may run user code: a different
        // type or size answers here, the rest in the interpreter's matcher.
        (ValueView::Hash(lmap), ValueView::Hash(rmap)) => {
            let differs =
                left.is_immutable_map() != right.is_immutable_map() || lmap.len() != rmap.len();
            differs.then_some(false)
        }

        // Set ~~ Bag: all set elements must exist in Bag with count 1
        (ValueView::Set(set, _), ValueView::Bag(bag, _)) => Some(
            set.len() == bag.len()
                && set.iter().all(|key| {
                    bag.get(key)
                        .is_some_and(|count| *count == num_bigint::BigInt::from(1))
                }),
        ),

        // Bag ~~ Set: keys must match (counts are ignored)
        (ValueView::Bag(bag, _), ValueView::Set(set, _)) => {
            let bag_keys: std::collections::HashSet<&String> = bag.keys().collect();
            Some(bag_keys.len() == set.len() && bag_keys.iter().all(|key| set.contains(*key)))
        }

        // Set ~~ Mix: all set elements must exist in Mix with unit weights
        (ValueView::Set(set, _), ValueView::Mix(mix, _)) => Some(
            set.len() == mix.len()
                && set.iter().all(|key| {
                    mix.get(key)
                        .is_some_and(|weight| weight.is_finite() && *weight == 1.0)
                }),
        ),

        // Mix ~~ Set: the Mix's keys, whatever their weights
        (ValueView::Mix(mix, _), ValueView::Set(set, _)) => {
            Some(mix.len() == set.len() && mix.iter().all(|(key, _)| set.contains(key)))
        }

        // Array ~~ Hash: check if any element exists as a key
        (ValueView::Array(items, ..), ValueView::Hash(map)) => {
            Some(items.iter().any(|item| hash_holds_key(&map, item)))
        }

        // Scalar ~~ Hash: check key existence
        // (but not for types that have more specific matches above — a Pair
        // LHS, either flavour, defers to the interpreter's dedicated
        // Hash ~~ Pair key/value-match semantics, ADR-0021)
        (_, ValueView::Hash(map))
            if !matches!(
                left.view(),
                ValueView::Regex(_)
                    // Its elements are the keys, once they are read.
                    | ValueView::Seq(_)
                    | ValueView::RegexWithAdverbs { .. }
                    | ValueView::Hash(_)
                    | ValueView::Array(..)
                    | ValueView::Pair(..)
                    | ValueView::ValuePair(..)
            ) && !needs_interpreter_lhs(left) =>
        {
            Some(hash_holds_key(&map, left))
        }

        // Range ~~ Range: LHS is subset of RHS
        (_, _) if left.is_range() && right.is_range() => {
            Some(Interpreter::range_in_range(left, right))
        }

        // Range ~~ Numeric: numify range (element count) and compare
        (_, _) if left.is_range() && right.is_numeric() => {
            Some(Interpreter::range_count_equals(left, right))
        }

        // Value ~~ Range: containment check
        // Exclude types that have their own smartmatch handling so they fall
        // through to the interpreter.
        (_, _)
            if right.is_range()
                && !needs_interpreter_lhs(left)
                && !matches!(
                    left.view(),
                    ValueView::Hash(_)
                        | ValueView::Array(..)
                        | ValueView::Seq(_)
                        | ValueView::Slip(_)
                        | ValueView::LazyList(_)
                )
                // A path compares its text.
                && !matches!(
                    left.view(),
                    ValueView::Instance { class_name, .. }
                        if Interpreter::is_io_path_lexical_class(class_name.as_str())
                )
                && !super::vm_range_accepts::is_placed_by_cmp(left, right) =>
        {
            Some(Interpreter::value_in_range(left, right))
        }

        // IO::Path ~~ Pair(:e), :d, :f, :r, :w, :x, :rw, :rwx, :s, :z file tests
        // Also handles negated forms: :!e, :!d, :!f, :!r, :!w, :!x, :!rw, :!rwx, :!s, :!z
        // Note: Str ~~ :d is NOT supported (per Raku spec, only IO::Path has these methods)
        // ADR-0021: a bare colonpair on the RHS of `~~` (`$file ~~ :e`) is not
        // an argument list, so it mints the positional flavour by default —
        // accept `ValuePair` identically to `Pair`.
        (
            ValueView::Instance {
                class_name,
                attributes,
                ..
            },
            ValueView::Pair(key, val),
        ) if is_io_path_family(&class_name)
            && matches!(val.view(), ValueView::Bool(_))
            && matches!(
                key.as_str(),
                "e" | "d" | "f" | "l" | "r" | "w" | "x" | "rw" | "rwx" | "s" | "z"
            ) =>
        {
            let negated = matches!(val.view(), ValueView::Bool(false));
            let (path_str, cwd_str) = io_path_attrs(&attributes);
            Some(io_path_file_test_result(
                key.as_str(),
                negated,
                Some(path_str),
                Some(cwd_str),
            ))
        }
        (
            ValueView::Instance {
                class_name,
                attributes,
                ..
            },
            ValueView::ValuePair(key, val),
        ) if is_io_path_family(&class_name)
            && matches!(val.view(), ValueView::Bool(_))
            && matches!(key.view(), ValueView::Str(s) if matches!(
                s.as_str(),
                "e" | "d" | "f" | "l" | "r" | "w" | "x" | "rw" | "rwx" | "s" | "z"
            )) =>
        {
            let negated = matches!(val.view(), ValueView::Bool(false));
            let key = key.to_string_value();
            let (path_str, cwd_str) = io_path_attrs(&attributes);
            Some(io_path_file_test_result(
                &key,
                negated,
                Some(path_str),
                Some(cwd_str),
            ))
        }

        // Str/Int/Cool ~~ IO::Path: convert LHS to IO::Path and compare cleanup.absolute
        (
            _,
            ValueView::Instance {
                class_name: cn_b,
                attributes: attrs_b,
                ..
            },
        ) if is_io_path_family(&cn_b) && !needs_interpreter_lhs(left) => {
            let lhs_str = left.to_string_value();
            Some(
                Interpreter::io_path_accepts_key_of_str(&lhs_str)
                    == Interpreter::io_path_accepts_key(&attrs_b.as_map()),
            )
        }

        // IO::Path ~~ Str: compare path string representation with string.
        // In Raku, Str.ACCEPTS(IO::Path) stringifies the IO::Path and compares.
        // This handles cases like `dir().grep("filename")` after chdir.
        (ValueView::Instance { class_name: cn, .. }, ValueView::Str(s))
            if is_io_path_family(&cn) =>
        {
            Some(left.to_string_value() == s.as_str())
        }

        // Date/DateTime ~~ Str: Str.ACCEPTS(Date/DateTime) compares the
        // temporal value's string representation with the matcher.
        (ValueView::Instance { class_name: cn, .. }, ValueView::Str(s))
            if matches!(cn.resolve().as_ref(), "Date" | "DateTime") =>
        {
            Some(left.to_string_value() == s.as_str())
        }

        // The `Systemic` objects (`$*KERNEL ~~ 'linux'`, `$*DISTRO ~~ 'ubuntu'`)
        // stringify through their `Str` method row, which needs the
        // interpreter: not decided here (see `Interpreter::smart_match_into`).
        (ValueView::Instance { class_name: cn, .. }, ValueView::Str(_))
            if matches!(
                cn.resolve().as_ref(),
                "Kernel" | "Distro" | "VM" | "Raku" | "Perl" | "Compiler"
            ) =>
        {
            None
        }

        // Instance ~~ Instance identity check (generic, after all specific instance checks).
        // Exclude Signature (needs special ACCEPTS logic) and X::AdHoc (needs payload delegation).
        (
            ValueView::Instance {
                class_name: lc,
                id: id_a,
                ..
            },
            ValueView::Instance {
                class_name: rc,
                id: id_b,
                ..
            },
        ) if lc != crate::sym!("Signature")
            && rc != crate::sym!("Signature")
            && lc != crate::sym!("X::AdHoc")
            // `Str.ACCEPTS`, which a class derived from `Str` has, compares the
            // topic's string (`'a'.IO ~~ $str`).
            && (crate::runtime::str_subclass_payload(right).is_none()
                || crate::runtime::str_subclass_payload(left).is_some()) =>
        {
            Some(id_a == id_b)
        }

        // Default: fall through to interpreter
        _ => None,
    }
}

/// Whether matching against `matcher` compares the topic's elements. A type
/// asks what the topic is, and a code value or a Pair is handed the topic
/// itself.
// Cost: O(1); O(v) for a Junction, v = its values at every level.
fn matcher_reads_elements(matcher: &Value) -> bool {
    match matcher.view() {
        ValueView::Package(_)
        | ValueView::Nil
        | ValueView::ParametricRole { .. }
        | ValueView::CustomType { .. }
        | ValueView::Sub(_)
        | ValueView::Routine { .. }
        | ValueView::Pair(..)
        | ValueView::ValuePair(..) => false,
        ValueView::Junction { values, .. } => values.iter().any(matcher_reads_elements),
        _ => true,
    }
}

/// Whether `right` is a Capture and `left` a value that is not one, so that
/// they cannot match. An object or a mixin is left to its own rules.
// Cost: O(1).
pub(crate) fn is_capture_matcher_refusal(left: &Value, right: &Value) -> bool {
    matches!(right.view(), ValueView::Capture { .. })
        && !matches!(
            left.unwrap_varref().deref_container().descalarize().view(),
            ValueView::Capture { .. }
                | ValueView::Junction { .. }
                | ValueView::Instance { .. }
                | ValueView::Mixin(..)
        )
}

impl Interpreter {
    /// Perform a smart match, trying pure value matching first, falling back to
    /// the interpreter for complex cases (regex, callable, type checks, etc.).
    /// Reify a *safely finite* lazy list (a plain gather / a pipe bottoming
    /// out in a finite source) to a `Seq` so it participates in list
    /// smartmatch by value — `(gather { take 1; take 2 }) ~~ (1, 2)` must
    /// compare elements, not an unforced placeholder. Returns `None` for
    /// anything genuinely lazy (never forces an infinite source).
    fn reify_finite_lazy_for_match(
        &mut self,
        v: &Value,
        err: &mut Option<crate::value::RuntimeError>,
    ) -> Option<Value> {
        let ValueView::LazyList(ll) = v.view() else {
            return None;
        };
        // A list that `.is-lazy` (the explicit `lazy` marker included, over
        // a source that would bottom out) is never read: a lazy list does not
        // match (#21065).
        if ll.is_lazy_now() {
            return None;
        }
        let finite = if ll.lazy_pipe.is_some() {
            ll.pipe_bottoms_out_finite()
        } else {
            !ll.is_genuinely_lazy() && (ll.coroutine.is_some() || ll.compiled_code.is_some())
        };
        if !finite {
            return None;
        }
        match self.force_lazy_list_vm(&ll) {
            Ok(items) => Some(Value::seq(items)),
            Err(e) => {
                err.get_or_insert(e);
                None
            }
        }
    }

    /// Whether `left ~~ right`, or the exception raised while matching (see
    /// [`Interpreter::try_smart_match`]).
    // Cost: as `vm_smart_match_into`.
    pub(crate) fn vm_try_smart_match(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<bool, crate::value::RuntimeError> {
        let mut err = None;
        let matched = self.vm_smart_match_into(left, right, &mut err);
        match err.or_else(|| crate::runtime::runtime_init::regex_match_error(right)) {
            Some(e) => Err(e),
            None => Ok(matched),
        }
    }

    /// [`Self::vm_try_smart_match`], leaving the first exception raised while
    /// matching in `err`.
    pub(crate) fn vm_smart_match_into(
        &mut self,
        left: &Value,
        right: &Value,
        err: &mut Option<crate::value::RuntimeError>,
    ) -> bool {
        // `Bool.ACCEPTS(Mu \topic)` answers the Bool itself and never reads its
        // topic: `@xs.map({ ... }) ~~ True` runs no callback, and a junction
        // topic does not autothread (rakudo).
        if let ValueView::Bool(b) = right.view() {
            return b;
        }
        // `Capture.ACCEPTS` takes a Capture and nothing else: a list with the
        // same elements is none.
        if is_capture_matcher_refusal(left, right) {
            return false;
        }
        if !self.reify_match_operands(left, right, err) {
            return false;
        }
        // A native type object (`int`, `uint8`, `num64`, `str`) accepts only
        // itself: a value reaching here has no native container, so `when
        // uint8`, `uint8.ACCEPTS(5)` and `.grep(int)` answer False for it as
        // rakudo does (#20929). The `~~` op resolves its declared-native left
        // side before it gets here.
        if let Some(matched) = self.direct_native_lhs_match(None, false, None, left, right) {
            return matched;
        }
        // A list with a role mixed in matches by its elements. (A Hash matcher
        // compares with `eqv`, which also asks for the same type.)
        if matches!(
            right.view(),
            ValueView::Array(..)
                | ValueView::Seq(_)
                | ValueView::Set(..)
                | ValueView::Bag(..)
                | ValueView::Mix(..)
        ) && let Some(elements) = self.types.mixed_in_elements(left)
        {
            return self.vm_smart_match_into(&elements, right, err);
        }
        let pair = |v: &Value| matches!(v.view(), ValueView::Pair(..) | ValueView::ValuePair(..));
        if pair(right)
            && let ValueView::Mixin(inner, _) = left.view()
            && pair(inner)
        {
            return self.vm_smart_match_into(inner, right, err);
        }
        // ADR-0058: list matching reads a Seq's elements through pure code, so
        // a still-deferred `.map`/`.grep` operand has to run its callback
        // first. A type, a code value or a Pair never compares them, so the
        // operand stays unread (#24280).
        let type_topic = matches!(left.view(), ValueView::Package(_));
        let read = [(left, matcher_reads_elements(right)), (right, !type_topic)];
        for (operand, compares) in read {
            if compares && let Err(e) = self.reify_map_grep_seq(operand) {
                // Rakudo's `List.ACCEPTS` and `Numeric.ACCEPTS` answer False
                // for a topic whose block dies; every other matcher lets the
                // exception out.
                let swallows = std::ptr::eq(operand, left)
                    && (is_numericish_matcher(right)
                        || matches!(right.view(), ValueView::Array(..) | ValueView::Slip(_)));
                if !swallows {
                    err.get_or_insert(e);
                }
                return false;
            }
        }
        // A plain gather matched against a list is read whole (ADR-11678); a
        // type or a code matcher does not need its elements. Either side may
        // be the gather: `$seq ~~ gather {...}` compares elements too, so two
        // separate gathers taking the same values match (#21043).
        let list_side = |v: &Value| matches!(v.view(), ValueView::Array(..) | ValueView::Seq(..));
        for (side, other) in [(left, right), (right, left)] {
            // A `lazy gather` stays unread: a lazy list never matches.
            if Self::is_gather_seq(side)
                && list_side(other)
                && !self.dispatch_is_lazy_method(side).truthy()
                && let Err(e) = self.reify_gather_seq(side)
            {
                *err = Some(e);
                return false;
            }
            // So is a `Seq.new($iterator)`, unless its iterator is lazy.
            if let ValueView::Seq(body) = side.view()
                && list_side(other)
                && body.unpulled_iterator().is_some()
            {
                let pulled =
                    crate::builtins::method_table::seq_touch::lazy_unpulled_iterator(self, &body)
                        .and_then(|lazy| {
                            if lazy {
                                Ok(())
                            } else {
                                self.pull_seq_body(&body)
                            }
                        });
                if let Err(e) = pulled {
                    *err = Some(e);
                    return false;
                }
            }
        }
        // Force finite lazy operands first so list matching sees their
        // elements (see reify_finite_lazy_for_match).
        // A type matcher (`$list ~~ Positional`) never reads the elements, so
        // it must not run a lazy list's body: a gather classed finite by shape
        // (`loop { take 1 }`) would spin forever.
        if !matches!(right.view(), ValueView::Package(_))
            && let Some(forced) = self.reify_finite_lazy_for_match(left, err)
        {
            return self.vm_smart_match_into(&forced, right, err);
        }
        if !matches!(left.view(), ValueView::Package(_))
            && let Some(forced) = self.reify_finite_lazy_for_match(right, err)
        {
            return self.vm_smart_match_into(left, &forced, err);
        }
        // `$x ~~ $obj` where $obj's class defines a user `ACCEPTS` dispatches
        // `$obj.ACCEPTS($x)` — the core smartmatch protocol. Check this BEFORE
        // `pure_smart_match`, whose generic Instance~~Instance arm would otherwise
        // short-circuit to an identity check and never reach the dispatch. Junction
        // LHS is excluded so junction autothreading still applies. Mirrors the
        // interpreter `smart_match` arm (the grep/given paths reach that one).
        // A role composed onto the matcher supplies `ACCEPTS` just as a class
        // does — whether it was mixed in at runtime (`5 but Weird`) or composed
        // by an `enum Flags does Weird (...)` declaration. Both used to fall
        // straight into `pure_smart_match`, which compares the underlying
        // values and never reaches the override.
        let right_has_user_accepts = match right.view() {
            ValueView::Instance { class_name, .. } => {
                let class_name = class_name.resolve();
                self.has_user_method(&class_name, "ACCEPTS")
                    && match self.user_accepts_applies(&class_name, right, left) {
                        Ok(applies) => applies,
                        Err(e) => {
                            err.get_or_insert(e);
                            false
                        }
                    }
            }
            // An allomorph matcher reads an object through its `.Str` and
            // `.Numeric` (`Allomorph.ACCEPTS`, §9.191).
            ValueView::Mixin(_, mixins) => {
                self.types.mixin_composes_method(right, "ACCEPTS")
                    || (mixins.contains_key("Str")
                        && matches!(left.view(), ValueView::Instance { .. }))
            }
            ValueView::Enum { .. } | ValueView::Package(_) => {
                self.types.enum_composes_role_method(right, "ACCEPTS")
            }
            _ => false,
        };
        // A matcher composing `Real` has `Numeric.ACCEPTS` (`a == self`),
        // which the interpreter's smartmatch compares through the operator;
        // the pure arms would read an instance by identity (#13894).
        if matches!(right.view(), ValueView::Instance { .. })
            && !matches!(left.view(), ValueView::Junction { .. })
            && crate::builtins::method_table::is_user_real_instance(self, right)
        {
            return self.smart_match_into(left, right, err);
        }
        // A `Date`/`DateTime` matcher (or one of a subclass, which has its
        // parent's `ACCEPTS`) compares by value; the pure arms read a subclass
        // instance by identity (#18818).
        if !right_has_user_accepts
            && matches!(left.view(), ValueView::Instance { .. })
            && matches!(right.view(), ValueView::Instance { .. })
            && let Some(accepted) = self.dateish_accepts(left, right)
        {
            return accepted;
        }
        // `Mu.ACCEPTS` is `===`, which a class that overrides `WHICH` gives
        // value semantics: `D.new(1) ~~ D.new(1)` (NepaliDateTime, #22966).
        // The pure arm compares by address.
        if !right_has_user_accepts && let Some(identical) = self.user_which_identical(left, right) {
            return identical;
        }
        if right_has_user_accepts && !matches!(left.view(), ValueView::Junction { .. }) {
            let answer =
                self.try_compiled_method_or_interpret(right.clone(), "ACCEPTS", vec![left.clone()]);
            return self.match_answer_truth(answer, err);
        }
        // A WhateverCode is a callable matcher, even though it does not expose
        // an explicit signature for the `when` fast path. Invoke it with the
        // topic before falling through to the interpreter's generic matcher;
        // this also preserves method calls on Pair topics such as `*.key`.
        if Self::is_whatever_code_value(right) {
            let callable_topic = match left.view() {
                // Compiled calls run `ContainerizePair` before binding a
                // positional Pair. Internal callable dispatch must preserve
                // that distinction too, or the Pair is mistaken for a named
                // argument and the WhateverCode sees `Any` as its topic.
                ValueView::Pair(key, value) => {
                    Value::value_pair(Value::str(key.clone()), value.clone())
                }
                _ => left.clone(),
            };
            let (_params, param_defs) = self.callable_signature(right);
            let call_args = if param_defs.is_empty() {
                vec![callable_topic]
            } else {
                let mut positional_required = 0usize;
                let mut positional_total = 0usize;
                for pd in &param_defs {
                    if pd.named || pd.is_invocant {
                        continue;
                    }
                    if pd.slurpy || pd.double_slurpy || pd.onearg {
                        positional_total = positional_total.max(1);
                        continue;
                    }
                    positional_total += 1;
                    if pd.required || (!pd.optional_marker && pd.default.is_none()) {
                        positional_required += 1;
                    }
                }
                if positional_required > 1 {
                    return false;
                }
                if positional_total == 0 {
                    Vec::new()
                } else {
                    vec![callable_topic.clone()]
                }
            };
            let answer = self.vm_call_on_value(right.clone(), call_args, None);
            return self.match_answer_truth(answer, err);
        }
        // An enum value matcher compares numerically, so an object topic with
        // its own `.Numeric` reaches the interpreter's numeric-ACCEPTS arm
        // through the enum's underlying value (`$message ~~ Error`).
        if let ValueView::Instance { class_name, .. } = left.view()
            && let right_decont = right.deref_container()
            && let ValueView::Enum { value, .. } = right_decont.descalarize().view()
            && self.has_user_method(class_name.as_str(), "Numeric")
        {
            return self.vm_smart_match_into(left, &value.to_value(), err);
        }
        // `Numeric.ACCEPTS` reads the topic through its own `.Numeric`, and one
        // that throws does not match (`class N is Int { method Numeric { die } }`).
        if let ValueView::Instance { class_name, .. } = left.view()
            && is_numericish_matcher(right)
            && self.has_user_method(class_name.as_str(), "Numeric")
            // Two `Int`s are compared as they are.
            && !(matches!(right.view(), ValueView::Int(_) | ValueView::BigInt(_))
                && self.types.class_mro(class_name.as_str()).contains(&crate::sym!("Int")))
        {
            return match self.try_compiled_method_or_interpret(left.clone(), "Numeric", vec![]) {
                Ok(number) => {
                    // A Failure it answers is handled by the match.
                    number.mark_failure_handled();
                    crate::runtime::types::value_is_defined(&number)
                        && self.vm_smart_match_into(&number, right, err)
                }
                Err(_) => false,
            };
        }
        // `Range.ACCEPTS` compares against the endpoints' numeric values: an
        // endpoint object doing `Real` is read through its `.Bridge` (#20925).
        if Self::is_object_endpoint_range(right) {
            match self.object_endpoint_range_bridged(right) {
                Ok(Some(bridged)) => return self.vm_smart_match_into(left, &bridged, err),
                Ok(None) => {}
                Err(e) => {
                    err.get_or_insert(e);
                    return false;
                }
            }
        }
        // An instance of a QuantHash subclass is compared by what it holds; a
        // class with its own `ACCEPTS` was asked above.
        let holds_quanthash = |v: &Value| {
            matches!(v.view(), ValueView::Instance { attributes, .. }
                if crate::runtime::instance_backing::InstanceBacking::Baggy.is_in(&attributes))
        };
        if holds_quanthash(left)
            && (holds_quanthash(right)
                || matches!(
                    right.view(),
                    ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
                ))
        {
            let held = crate::runtime::utils::set_operand;
            return self.vm_smart_match_into(&held(left), &held(right), err);
        }
        // Try pure matching first
        if let Some(result) = pure_smart_match(left, right) {
            return result;
        }

        // Any ~~ Pair: call method named by pair key on the object, coerce result
        // to Bool, and compare with pair value coerced to Bool.
        // Per S03: ?."{X.key}" === ?X.value
        // Exclude types with their own Pair smartmatch semantics (Hash and the QuantHashes check key+value).
        // Both `Pair` (string-keyed) and `ValuePair` (`key => val`
        // literals are built as ValuePair) reach here.
        let pair_key_val = match right.view() {
            ValueView::Pair(key, val) => Some((key.clone(), val.clone())),
            ValueView::ValuePair(key, val) => Some((key.to_string_value(), val.clone())),
            _ => None,
        };
        if let Some((method_name, val)) = pair_key_val
            && !matches!(
                left.view(),
                // An associative looks the key up.
                ValueView::Hash(_)
                    | ValueView::Set(..)
                    | ValueView::Bag(..)
                    | ValueView::Mix(..)
                    // A Pair LHS has its own Pair-vs-Pair smartmatch (key AND value
                    // equality), NOT method-key dispatch — `("a"=>"b") ~~ ("a"=>"b")`
                    // must compare, not call method `a` on the left Pair.
                    | ValueView::Pair(..)
                    | ValueView::ValuePair(..)
            )
        {
            // The type object of a hash is an associative without elements.
            if self.is_hash_type_object(left) {
                let absent = Value::package(crate::sym!("Any"));
                return self.vm_smart_match_into(&absent, &val, err);
            }
            // Route the key-method call through the Interpreter's unified compiled-first
            // dispatch (ledger §1): user-defined methods run as compiled bytecode;
            // only native/reflective methods bottom out at the interpreter.
            match self.try_compiled_method_or_interpret(left.clone(), &method_name, Vec::new()) {
                Ok(result) => {
                    return self.match_answer_truth(Ok(result), err)
                        == self.match_answer_truth(Ok(val), err);
                }
                // `Nil` answers `Nil` to any method it does not have.
                Err(_) if left.is_nil() => return !self.match_answer_truth(Ok(val), err),
                Err(e) => {
                    // Non-existing method or attribute dies; the caller
                    // decides whether that propagates.
                    err.get_or_insert(crate::builtins::method_table::pair_matcher_hint(
                        e,
                        &method_name,
                    ));
                    return false;
                }
            }
        }

        // Fall back to interpreter for complex cases
        loan_env!(self, smart_match_into(left, right, err))
    }
}

/// Whether `map` has the key `key`, which an object hash finds by its identity
/// and any other hash by its text.
// Cost: one lookup, plus the text or the `.WHICH` of the key.
fn hash_holds_key(map: &crate::value::HashData, key: &Value) -> bool {
    if map.key_type.is_some() {
        map.contains_key(&crate::runtime::utils::value_which_key(key))
    } else {
        map.contains_key(&key.to_string_value())
    }
}
