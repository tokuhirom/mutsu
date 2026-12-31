use super::*;
pub use crate::anon_names::is_internal_anon_type_name;
use crate::builtins::unicode::unicode_decimal_digit_value;
use crate::value::types::is_stash_class_name;
use num_bigint::BigInt as NumBigInt;
use num_traits::{Signed, Zero};

// Cost: O(1) (a prefix/suffix test and a short digit parse).
/// Whether `name` is an internal `__ANON_*__` marker of a type that Raku shows
/// WITHOUT a name — an anonymous enum, whose type object is the empty `()`.
/// An anonymous `class`/`grammar`/`role` marker is not: it is a named type
/// whose name is `<anon|N>` (see [`anon_type_display_name`]), so `.WHAT`,
/// `.gist` and `.^name` of it keep the marker and render that name.
pub fn is_nameless_anon_type_name(name: &str) -> bool {
    is_internal_anon_type_name(name) && anon_type_display_name(name).is_none()
}

/// An anonymous `class`/`grammar`/`role` is registered under an internal
/// `__ANON_<KIND>_<N>__` name; Rakudo displays these as `<anon|N>` (the
/// number is arbitrary, only distinct within a run). Returns the display
/// form for those three kinds; anonymous enums (whose type displays as the
/// empty name) and internal non-type `__ANON_*` markers return None.
/// Cycle guard for rendering QuantHash elements: a self-referential
/// SetHash/BagHash/MixHash (`%sh ,= 1` — rakudo#4678) holds itself as an
/// element, and rendering decodes elements via `typed_key`, so an unguarded
/// render recurses forever. Returns `None` when `ptr` is already being
/// rendered on this thread (the caller substitutes a placeholder).
pub fn with_quanthash_render_guard<R>(ptr: usize, f: impl FnOnce() -> R) -> Option<R> {
    thread_local! {
        static RENDERING: std::cell::RefCell<std::collections::HashSet<usize>> =
            std::cell::RefCell::new(std::collections::HashSet::new());
    }
    let entered = RENDERING.with(|r| r.borrow_mut().insert(ptr));
    if !entered {
        return None;
    }
    let out = f();
    RENDERING.with(|r| {
        r.borrow_mut().remove(&ptr);
    });
    Some(out)
}

fn anon_type_display_name(name: &str) -> Option<String> {
    // An anonymous type declared inside a package is registered under the
    // package-qualified marker (`Mx::__ANON_CLASS_2__`), but it has no name of
    // its own, so the enclosing package is not part of its display.
    let bare;
    let name = if crate::qualified::is_qualified_str(name) {
        bare = crate::qualified::unqualified_part(crate::qualified::known_symbol(name));
        bare.as_str()
    } else {
        name
    };
    // `my Int $x where * > 0`'s refined type has no name of its own.
    if name.starts_with("__mutsu_anon_subset_") {
        return Some("<anon>".to_string());
    }
    crate::anon_names::anon_marker_display(name)
}

/// The names of Rakudo's metamodel classes and metaroles, without their
/// `Metamodel::` prefix (every one but `Primitives`, which is a Raku class).
// Cost: O(log n), n = the number of names (binary search over a sorted table).
pub fn is_core_metamodel_name(name: &str) -> bool {
    static NAMES: &[&str] = &[
        "Archetypes",
        "ArrayType",
        "AttributeContainer",
        "BUILDALL",
        "BUILDPLAN",
        "BaseType",
        "BoolificationProtocol",
        "C3MRO",
        "ClassHOW",
        "CoercionHOW",
        "Composing",
        "ConcreteRoleHOW",
        "Concretization",
        "ConcretizationCache",
        "Configuration",
        "ContainerSpecProtocol",
        "CurriedRoleHOW",
        "DefaultParent",
        "DefiniteHOW",
        "Documenting",
        "EnumHOW",
        "Explaining",
        "Finalization",
        "GenericHOW",
        "GrammarHOW",
        "LanguageRevision",
        "MROBasedMethodDispatch",
        "MROBasedTypeChecking",
        "MetaMethodContainer",
        "MethodContainer",
        "MethodDelegation",
        "Mixins",
        "ModuleHOW",
        "MultiMethodContainer",
        "MultipleInheritance",
        "Naming",
        "NativeHOW",
        "NativeRefHOW",
        "Nominalizable",
        "PackageHOW",
        "ParametricRoleGroupHOW",
        "ParametricRoleHOW",
        "PrivateMethodContainer",
        "REPRComposeProtocol",
        "RoleContainer",
        "RolePunning",
        "Stashing",
        "SubsetHOW",
        "Trusting",
        "TypePretense",
        "Versioning",
    ];
    NAMES.binary_search(&name).is_ok()
}

/// The name the stub of a `my module S { ... }` waits under for its
/// definition. `name` is the written name or the definition's own storage
/// name; an `our` stub waits under the written name.
// Cost: O(n), n = bytes of the name.
pub fn my_package_stub_name(name: &str) -> String {
    format!("{}\u{0}my-stub", user_facing_type_name(name))
}

/// A lexically-scoped `my class`/`my role` whose bare name collides with an
/// earlier same-named lexical declaration is stored in the registry under a
/// mangled internal name `Foo\u{0}<site-id>` so its instances keep their own
/// identity (see `exec_register_class_op`). The `\u{0}` separator can never
/// appear in a source identifier, so the user-facing name is just everything
/// before it. Anonymous class/grammar/role internal names display as
/// Rakudo's `<anon|N>`. This is a pure function so `display.rs` (which has
/// no interpreter context) can map the name for `.gist`/`.raku`/`say`.
///
/// A NESTED lexical declaration (e.g. `my monitor Store { my class Session
/// {...} }`) mangles each `::`-qualified segment independently, producing
/// `Store\u{0}<id1>::Session\u{0}<id2>` — so every segment is stripped, not
/// just the first, or a display would keep only `Store` and silently drop
/// `::Session`.
pub fn user_facing_type_name(name: &str) -> std::borrow::Cow<'_, str> {
    // The null string of `nqp::null_s`.
    if name == "VMNullStr" {
        return std::borrow::Cow::Borrowed("Str");
    }
    // The role an enum composes as is named after the enum.
    if let Some(key) = name.strip_suffix(super::ENUM_ROLE_SITE) {
        return std::borrow::Cow::Owned(user_facing_type_name(key).into_owned());
    }
    // A role parameterized with a value is named after the value's type
    // (#23445).
    if let Some(shown) = super::value_arg_role_display::value_arg_role_display_name(name) {
        return std::borrow::Cow::Owned(shown);
    }
    // A parameterized type is named without its named arguments (#15504).
    if let std::borrow::Cow::Owned(plain) = super::constraint_without_named_args(name) {
        return std::borrow::Cow::Owned(user_facing_type_name(&plain).into_owned());
    }
    // `:_` is the "either" smiley — it constrains nothing, and Rakudo does not
    // keep it in the type object's name (`(Int:_).^name` is `Int`, while `:D`
    // and `:U` ARE kept). Normalising it here — a display-only site — leaves
    // constraint matching, which reads the real name through
    // `strip_type_smiley`, untouched.
    if let Some(base) = name.strip_suffix(":_") {
        return std::borrow::Cow::Owned(user_facing_type_name(base).into_owned());
    }
    // Nor is it kept in the source of a coercion type (`Int(Str:_)`).
    if name.contains(":_)") {
        return std::borrow::Cow::Owned(
            user_facing_type_name(&name.replace(":_)", ")")).into_owned(),
        );
    }
    // A mixin class (`C+{R,__ANON_ROLE_0__}`) names its roles inside braces:
    // each is demangled on its own.
    if name.contains("+{") && (name.contains('\u{0}') || name.contains("__ANON_")) {
        let display = mixin_class_user_facing_name(name);
        if display != name {
            return std::borrow::Cow::Owned(display);
        }
    }
    // The element type of an attribute with a `where` (`Positional[<anon>]`).
    if let Some((outer, argument)) = name.split_once("[__mutsu_anon_subset_") {
        let rest = argument.trim_start_matches(|c: char| c.is_ascii_digit());
        return std::borrow::Cow::Owned(
            user_facing_type_name(&format!("{outer}[<anon>{rest}")).into_owned(),
        );
    }
    if !name.contains('\u{0}') {
        // Fast path: nothing mangled anywhere, no allocation needed.
        if let Some(display) = anon_type_display_name(name) {
            return std::borrow::Cow::Owned(display);
        }
        // A package-scoped enum is registered under its qualified identity
        // but displays under its declared name (#9654, `enum_display.rs`).
        if let Some(declared) = super::enum_display_name(name) {
            return std::borrow::Cow::Owned(declared);
        }
        return std::borrow::Cow::Borrowed(name);
    }
    // An enum of a lexical package (`my package P { our enum E }`) is keyed
    // under the package's storage name and displays as declared too (#17477).
    if let Some(declared) = super::enum_display_name(name) {
        return std::borrow::Cow::Owned(declared);
    }
    let segments = crate::qualified::segments(crate::symbol::Symbol::intern(name));
    // An anonymous type has no name of its own, so a trailing anonymous
    // segment drops the enclosing package (`Mx::__ANON_ROLE_0__\0<id>`).
    if let Some(display) = segments
        .last()
        .and_then(|last| anon_type_display_name(&strip_site_keys(last.as_str())))
    {
        return std::borrow::Cow::Owned(display);
    }
    let demangled = segments
        .iter()
        .map(|segment| segment.as_str())
        .map(|segment| {
            let base = strip_site_keys(segment);
            anon_type_display_name(&base).unwrap_or(base)
        })
        .collect::<Vec<_>>()
        .join("::");
    std::borrow::Cow::Owned(demangled)
}

/// Strip the internal `\u{0}...` suffix from one name segment. Everything
/// from the first `\u{0}` on is internal, except the argument list of a
/// curried lexical role (`R\u{0}<id>[Int]` displays as `R[Int]`), the rest
/// of a mixin type naming a lexical role (`C+{R\u{0}<id>}` displays as
/// `C+{R}`, `C+{R\u{0}<id>,S}` as `C+{R,S}`, and `C\u{0}<id>+{R}` as `C+{R}`
/// for a lexical class), a lexical type closing a parameter list
/// (`Associative[Dest\u{0}<id>]` displays as `Associative[Dest]`), a
/// definiteness smiley (`Foo\u{0}<id>:D` displays as `Foo:D`) and the source
/// type of a coercion (`Foo\u{0}<id>(Int)` displays as `Foo(Int)`).
// Cost: O(n), n = the segment's length.
fn strip_site_keys(segment: &str) -> String {
    let Some((short, rest)) = segment.split_once('\u{0}') else {
        return segment.to_string();
    };
    // A role mixed in with named arguments only (`C+{R[]\u{0}<args>}`,
    // `parameterized_mixin_role_key`) displays without brackets.
    let short = short.strip_suffix("[]").unwrap_or(short);
    let rest = rest.trim_start_matches(|c: char| c.is_ascii_digit());
    let smiley = rest
        .get(..2)
        .filter(|smiley| matches!(*smiley, ":D" | ":U"))
        .unwrap_or_default();
    let rest = &rest[smiley.len()..];
    let closes = |c| matches!(c, '[' | ']' | '}' | ',' | '+' | '(' | ')');
    if rest.starts_with(closes) || (rest.is_empty() && !smiley.is_empty()) {
        format!("{short}{smiley}{}", strip_site_keys(rest))
    } else {
        short.to_string()
    }
}

/// Format a Num in scientific notation matching Raku's output (e.g. `1e+40`, `-1e-05`).
fn format_num_scientific(f: f64) -> String {
    // Use Rust's {:e} format and ensure the exponent has an explicit sign
    let s = format!("{:e}", f);
    // Rust produces e.g. "1e40" or "1e-5"; Raku uses "1e+40" and "1e-05"
    if let Some(pos) = s.rfind('e') {
        let (mantissa, exp_part) = s.split_at(pos + 1); // exp_part is e.g. "40" or "-5"
        let exp_with_sign = if let Some(stripped) = exp_part.strip_prefix('-') {
            format!("-{:02}", stripped.parse::<i32>().unwrap_or(0).abs())
        } else {
            format!("+{}", exp_part)
        };
        format!("{}{}", mantissa, exp_with_sign)
    } else {
        s
    }
}

/// Format a `Num` exactly as Rakudo's `Num.Str` does.
///
/// This is the single definition of Raku `Num` rendering: `Complex.Str` builds
/// its two components with it too (Rakudo's `Complex.Str` is literally
/// `$!re ~ sign ~ $!im.abs ~ 'i'`), so the scientific-notation threshold cannot
/// drift between `say 6.1e-17` and `say 6.1e-17 + 1i`.
pub fn format_num(f: f64) -> String {
    if f.is_nan() {
        "NaN".to_string()
    } else if f.is_infinite() {
        if f > 0.0 {
            "Inf".to_string()
        } else {
            "-Inf".to_string()
        }
    } else if f == 0.0 && f.is_sign_negative() {
        "-0".to_string()
    } else if f.fract() == 0.0 {
        let abs = f.abs();
        if abs >= 1e16 || (abs != 0.0 && abs < 1e-4) {
            // Scientific notation for very large/small integer-valued Nums
            format_num_scientific(f)
        } else {
            format!("{}", f as i64)
        }
    } else {
        // Fractional Num: Raku renders in scientific notation once the
        // magnitude leaves [1e-4, 1e16) -- e.g. `1e-5` prints `1e-05`,
        // not `0.00001`. Rust's `{}` never switches to scientific, so
        // apply the same threshold as the integer-valued branch.
        let abs = f.abs();
        if !(1e-4..1e16).contains(&abs) {
            format_num_scientific(f)
        } else {
            format!("{}", f)
        }
    }
}

/// Whether `ch` is a letter, General_Category `L`. `is_alphabetic` takes the
/// numerals (`Ⅰ`) and the circled letters too.
// Cost: O(1) for ASCII, else a table lookup.
fn is_letter(ch: char) -> bool {
    if ch.is_ascii() {
        return ch.is_ascii_alphabetic();
    }
    crate::builtins::unicode::unicode_general_category(ch).starts_with('L')
}

/// Whether `ch` continues a word: a letter, a digit, `_`, or a mark on one.
// Cost: as `is_letter`.
fn continues_word(ch: char) -> bool {
    if ch.is_ascii() {
        return ch.is_ascii_alphanumeric() || ch == '_';
    }
    let category = crate::builtins::unicode::unicode_general_category(ch);
    category.starts_with(['L', 'M']) || category == "Nd"
}

/// Split `s` into (segment, is_word) runs the way Raku's `wordcase` does: a
/// "word" starts with a letter (`_` is none, so `_foo` has the word `foo`) and
/// may join further ones via `-`/`'`. Non-word characters are returned as their own
/// (segment, false) runs so callers can rebuild the string verbatim.
pub fn wordcase_segments(s: &str) -> Vec<(String, bool)> {
    let chars: Vec<char> = s.chars().collect();
    let len = chars.len();
    let mut segments = Vec::new();
    let mut i = 0;
    let mut gap_start = 0;
    while i < len {
        if is_letter(chars[i]) {
            if gap_start < i {
                segments.push((chars[gap_start..i].iter().collect(), false));
            }
            let word_start = i;
            // Consume the first letter and the word characters after it
            i += 1;
            while i < len && continues_word(chars[i]) {
                i += 1;
            }
            // Try to consume more idents separated by - or '
            loop {
                if i < len
                    && (chars[i] == '-' || chars[i] == '\'')
                    && i + 1 < len
                    && is_letter(chars[i + 1])
                {
                    i += 1; // consume separator
                    i += 1; // consume first char of next ident
                    while i < len && continues_word(chars[i]) {
                        i += 1;
                    }
                } else {
                    break;
                }
            }
            segments.push((chars[word_start..i].iter().collect(), true));
            gap_start = i;
        } else {
            i += 1;
        }
    }
    if gap_start < len {
        segments.push((chars[gap_start..len].iter().collect(), false));
    }
    segments
}

/// `s` with `transform` applied to each word of [`wordcase_segments`].
pub fn wordcase_with(s: &str, mut transform: impl FnMut(&str) -> String) -> String {
    let mut result = String::new();
    for (segment, is_word) in wordcase_segments(s) {
        if is_word {
            result.push_str(&transform(&segment));
        } else {
            result.push_str(&segment);
        }
    }
    result
}

pub fn format_complex(r: f64, i: f64) -> String {
    // A Complex component renders exactly as the `Num` it is: Rakudo's
    // `Complex.Str` concatenates `$!re.Str` and `$!im.abs.Str`, so the
    // scientific-notation threshold is `Num.Str`'s, not a second one.
    let fmt_num = format_num;
    // Use \i notation when imaginary part is Inf, -Inf, or NaN
    let imag_special = i.is_infinite() || i.is_nan();
    let suffix = if imag_special { "\\i" } else { "i" };
    if i == 0.0 && !i.is_sign_negative() {
        format!("{}+0i", fmt_num(r))
    } else if i == 0.0 && i.is_sign_negative() {
        format!("{}-0i", fmt_num(r))
    } else if i.is_nan() {
        format!("{}+NaN\\i", fmt_num(r))
    } else if i < 0.0 || (i.is_infinite() && i.is_sign_negative()) {
        format!("{}-{}{}", fmt_num(r), fmt_num(i.abs()), suffix)
    } else {
        format!("{}+{}{}", fmt_num(r), fmt_num(i), suffix)
    }
}

/// Format a rational as its decimal string exactly as Rakudo's `Rational.Str`.
///
/// Rakudo does NOT print the full exact expansion of a terminating decimal:
/// it rounds *every* Rat to a fixed number of fractional digits and strips the
/// trailing zeros. There is no terminating/non-terminating split. The digit
/// count is (see rakudo `src/core.c/Rational.rakumod`):
///   Rat:    |denom| < 100_000 ? 6 : chars(|denom|) + 1
///   FatRat: |denom| < 100_000 ? 6 : chars(|denom|) + chars(whole) + 5
/// then `round(fract * 10^digits)`, left-zero-padded to `digits`, trailing
/// zeros stripped.
///
/// `Rat` is `Rational[Int, uint64]` in Rakudo, so an arithmetic result whose
/// denominator does not fit `uint64` degrades to `Num`. `Rational.Str` reaches
/// its fractional part through such an operation, which means a `Rat` with an
/// over-64-bit denominator computes `round(fract * 10^digits)` in **f64**, not
/// exactly -- `0.1234567890123456789012345.Str` is `0.1234567890123456824475648`
/// there, the f64 value re-expanded to the digit budget, and not the exact
/// `0.1234567890123456789012345`. `FatRat` is `Rational[Int, Int]` and never
/// degrades, so it keeps the exact expansion. See `f64_scaled_fraction` below.
fn format_rat_str_bigint(numer: &NumBigInt, denom: &NumBigInt, is_fatrat: bool) -> String {
    // Callers guarantee denom != 0.
    let sign = numer.is_negative() ^ denom.is_negative();
    let n = numer.abs();
    let d = denom.abs();
    let whole = &n / &d;
    let rem = &n % &d; // fract = rem / d, with 0 <= rem < d
    let sign_str = if sign { "-" } else { "" };

    if rem.is_zero() {
        return format!("{}{}", sign_str, whole);
    }

    // Rakudo guards floating-point noise for Rats near an integer: when the
    // exact fractional part coerces to exactly 1.0 as a Num, emit the next Int.
    if !is_fatrat && crate::value::bigrat_to_f64(&rem, &d) == 1.0 {
        return format!("{}{}", sign_str, &whole + 1u8);
    }

    let hundred_k = NumBigInt::from(100_000u32);
    let digits: usize = if d < hundred_k {
        6
    } else if is_fatrat {
        d.to_string().len() + whole.to_string().len() + 5
    } else {
        d.to_string().len() + 1
    };

    // s = round(fract * 10^digits) = round(rem * 10^digits / d), rounding half
    // up (Rakudo `.round` = floor(x + 1/2); rem/d is non-negative).
    let scale = NumBigInt::from(10u8).pow(digits as u32);
    // A `Rat` whose denominator does not fit `uint64` reaches this product
    // through a degraded (`Num`) operation in Rakudo, so the multiply and the
    // rounding both happen in f64 there. Falls back to the exact computation
    // when f64 cannot carry the scale at all (a denominator of a few hundred
    // digits overflows to infinity; rakudo itself is not self-consistent in
    // that regime, so staying finite and exact is the better answer).
    let rounded = match (!is_fatrat && d > NumBigInt::from(u64::MAX))
        .then(|| f64_scaled_fraction(&rem, &d, &scale))
        .flatten()
    {
        Some(via_f64) => via_f64,
        None => {
            let scaled = &rem * &scale;
            (&scaled * 2u8 + &d) / (&d * 2u8)
        }
    };

    let mut s = rounded.to_string();
    // Defensive carry guard: if rounding rolled fract over to 10^digits, the
    // value became the next integer. (Rakudo's digit formula makes this
    // unreachable, but keep the whole part correct if it ever happens.)
    if s.len() > digits {
        return format!("{}{}", sign_str, &whole + 1u8);
    }
    if s.len() < digits {
        s = format!("{}{}", "0".repeat(digits - s.len()), s);
    }
    let trimmed = s.trim_end_matches('0');
    if trimmed.is_empty() {
        format!("{}{}", sign_str, whole)
    } else {
        format!("{}{}.{}", sign_str, whole, trimmed)
    }
}

/// `round(rem / d * scale)` evaluated in f64, as Rakudo's degraded-`Rat`
/// `Rational.Str` does it: the fraction and the power of ten each become a
/// `Num` first, so the product carries only f64 precision and the digits the
/// caller emits are the f64 value's, not the fraction's.
///
/// Returns `None` when the f64 route cannot produce an answer at all -- the
/// scale overflows to infinity -- leaving the caller on its exact path. (Rakudo
/// is not self-consistent for a denominator that large; an exact expansion is
/// the better answer there than an `Inf`.)
fn f64_scaled_fraction(rem: &NumBigInt, d: &NumBigInt, scale: &NumBigInt) -> Option<NumBigInt> {
    use num_traits::{FromPrimitive, ToPrimitive};
    let fract = crate::value::bigrat_to_f64(rem, d);
    if fract == 0.0 {
        // The fraction underflowed f64, so every digit rakudo emits is a zero
        // and the whole part is the answer (`Rat.new(1, 10**400).Str` is `0`).
        return Some(NumBigInt::from(0u8));
    }
    let rounded = (fract * scale.to_f64()? + 0.5).floor();
    if !rounded.is_finite() {
        return None;
    }
    NumBigInt::from_f64(rounded)
}

impl Value {
    pub fn to_string_value(&self) -> String {
        // Stringifying an unmaterialized lazy Match is just its matched text
        // (the `str` attribute the eager arm below reads) — skip the
        // materializing `view()` decode.
        if let Some(node) = self.0.as_match_node()
            && node.forced().is_none()
        {
            return node.span_text();
        }
        match self.view() {
            // A `VarRef` is a transient binder wrapper: it stringifies as the
            // variable's value.
            ValueView::VarRef { value, .. } => value.to_string_value(),
            // `Buf`/`Blob` element storage never surfaces as a Raku-level
            // value; a buffer stringifies through the `X::Buf::AsStr` path on
            // the instance holding this. Latin-1 keeps the bytes recoverable
            // if one ever leaks into a diagnostic.
            ValueView::BufStorage(b) => b.bytes.iter().map(|&c| c as char).collect(),
            ValueView::RakuAst(node) => crate::rakuast::node_gist(node),
            ValueView::Int(i) => i.to_string(),
            ValueView::BigInt(n) => n.to_string(),
            ValueView::Num(f) => format_num(f),
            // The body's text copied as it is: `to_string` would go through
            // `Display`, whose formatter pads into a growing buffer.
            ValueView::Str(s) => {
                let text: &str = &s;
                text.to_owned()
            }
            ValueView::Bool(true) => "True".to_string(),
            ValueView::Bool(false) => "False".to_string(),
            ValueView::Range(a, b) => {
                // .Str on a finite range iterates elements and joins with spaces.
                // An unbounded or very large range keeps range notation, with
                // `*` for an infinite end (as rakudo's `1..Inf`.Str is `1..*`).
                if b.saturating_sub(a) > 1_000_000 || b == i64::MAX || a == i64::MIN {
                    format!(
                        "{}..{}",
                        int_range_end_text(a, true),
                        int_range_end_text(b, false)
                    )
                } else {
                    (a..=b).map(|i| i.to_string()).collect::<Vec<_>>().join(" ")
                }
            }
            ValueView::RangeExcl(a, b) => {
                if b.saturating_sub(a) > 1_000_000 || b == i64::MAX || a == i64::MIN {
                    format!(
                        "{}..^{}",
                        int_range_end_text(a, true),
                        int_range_end_text(b, false)
                    )
                } else {
                    (a..b).map(|i| i.to_string()).collect::<Vec<_>>().join(" ")
                }
            }
            ValueView::RangeExclStart(a, b) => {
                if b.saturating_sub(a) > 1_000_000 || b == i64::MAX || a == i64::MIN {
                    format!(
                        "{}^..{}",
                        int_range_end_text(a, true),
                        int_range_end_text(b, false)
                    )
                } else {
                    (a + 1..=b)
                        .map(|i| i.to_string())
                        .collect::<Vec<_>>()
                        .join(" ")
                }
            }
            ValueView::RangeExclBoth(a, b) => {
                if b.saturating_sub(a) > 1_000_000 || b == i64::MAX || a == i64::MIN {
                    format!(
                        "{}^..^{}",
                        int_range_end_text(a, true),
                        int_range_end_text(b, false)
                    )
                } else {
                    (a + 1..b)
                        .map(|i| i.to_string())
                        .collect::<Vec<_>>()
                        .join(" ")
                }
            }
            ValueView::GenericRange {
                start,
                end,
                excl_start,
                excl_end,
            } => {
                let is_infinite = matches!(
                    end.view(),
                    ValueView::Whatever | ValueView::HyperWhatever | ValueView::Sub(_)
                ) || matches!(end.view(), ValueView::Num(n) if n.is_infinite() && n.is_sign_positive())
                    // An unbounded start (`-Inf..5`, `*..5`) never expands.
                    || matches!(start.view(), ValueView::Whatever | ValueView::HyperWhatever)
                    || matches!(start.view(), ValueView::Num(n) if n.is_infinite() && n.is_sign_negative());
                if !is_infinite {
                    let items = crate::value::to_list::value_to_list(self);
                    // `value_to_list` may return `[self.clone()]` for non-expandable ranges
                    // (e.g. NaN endpoints). Avoid recursive `.Str` by only expanding when
                    // the single returned item is not itself a GenericRange.
                    let single_generic_range = items.len() == 1
                        && matches!(
                            items.first().map(Value::view),
                            Some(ValueView::GenericRange { .. })
                        );
                    if !single_generic_range {
                        return items
                            .iter()
                            .map(|v| v.to_str_context())
                            .collect::<Vec<_>>()
                            .join(" ");
                    }
                }
                let start_sep = if excl_start { "^.." } else { ".." };
                let end_sep = if excl_end { "^" } else { "" };
                format!(
                    "{}{}{}{}",
                    generic_range_end_text(start),
                    start_sep,
                    end_sep,
                    generic_range_end_text(end)
                )
            }
            ValueView::Array(d, crate::value::ArrayKind::Lazy) if !d.lazy_tail_done() => {
                "...".to_string()
            }
            // Cost: O(t), t = total chars of the joined element strings (one `join`,
            // no repeated concatenation). Backs `.Str`, `~@a` and `"@a[]"`.
            ValueView::Array(items, kind) => {
                if let Some(rendered) =
                    crate::value::render_guard::render_on_fresh_segment(|| self.to_string_value())
                {
                    return rendered;
                }
                // Cycle detection for recursive array structures
                thread_local! {
                    static SEEN_ARR_PTRS: std::cell::RefCell<crate::value::ancestor_stack::AncestorStack<()>> = std::cell::RefCell::new(crate::value::ancestor_stack::AncestorStack::new());
                }
                let ptr = crate::gc::Gc::as_ptr(&items) as usize;
                let is_cycle = SEEN_ARR_PTRS.with(|seen| seen.borrow().get(ptr).is_some());
                if is_cycle {
                    return "[...]".to_string();
                }
                SEEN_ARR_PTRS.with(|seen| seen.borrow_mut().push(ptr, ()));
                // The walk reads the live range another thread's `push`/`shift`
                // rewrites under the node's stripe (ADR-0068): take it too. A
                // leaf (rendering runs no user code); nested renders no-op.
                let structure =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, self);
                // A hole stringifies as the container's `is default(...)` value,
                // not the `Any` marker the slot holds (`items_with_default`).
                let result = items
                    .items_with_default(kind)
                    .iter()
                    .map(|v| v.to_str_context())
                    .collect::<Vec<_>>()
                    .join(" ");
                drop(structure);
                SEEN_ARR_PTRS.with(|seen| {
                    seen.borrow_mut().pop(ptr);
                });
                result
            }
            ValueView::LazyList(ll) => {
                if ll.is_genuinely_lazy() {
                    // Str/interpolation of a genuinely-lazy list renders `...`
                    // (Rakudo) rather than materializing the sequence.
                    "...".to_string()
                } else {
                    // A fully-realized cached lazy list stringifies like a list.
                    ll.cache
                        .lock()
                        .unwrap()
                        .as_ref()
                        .map_or_else(String::new, |items| {
                            items
                                .iter()
                                .map(|v| v.to_string_value())
                                .collect::<Vec<_>>()
                                .join(" ")
                        })
                }
            }
            // The string of codepoints in any form is in NFC, as every `Str`.
            ValueView::Uni(u) => crate::ucd::normalize::nfc(
                crate::grapheme_break::escape_literal_marker_owned(u.text().to_string()),
            ),
            ValueView::Hash(items) => {
                if let Some(rendered) =
                    crate::value::render_guard::render_on_fresh_segment(|| self.to_string_value())
                {
                    return rendered;
                }
                // Cycle detection for recursive hash structures
                thread_local! {
                    static SEEN_HASH_PTRS: std::cell::RefCell<crate::value::ancestor_stack::AncestorStack<()>> = std::cell::RefCell::new(crate::value::ancestor_stack::AncestorStack::new());
                }
                let ptr = crate::gc::Gc::as_ptr(&items) as usize;
                let is_cycle = SEEN_HASH_PTRS.with(|seen| seen.borrow().get(ptr).is_some());
                if is_cycle {
                    return "{...}".to_string();
                }
                SEEN_HASH_PTRS.with(|seen| seen.borrow_mut().push(ptr, ()));
                // As for an Array above: a concurrent insert can rehash the map.
                let structure =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, self);
                let mut pairs: Vec<_> = items
                    .iter()
                    .map(|(k, v)| {
                        // Object hashes store `.WHICH` string keys; show the
                        // original typed key (e.g. `1`, not `Int|1`).
                        format!(
                            "{}\t{}",
                            items.typed_key(k).to_string_value(),
                            v.to_string_value()
                        )
                    })
                    .collect();
                drop(structure);
                pairs.sort();
                SEEN_HASH_PTRS.with(|seen| {
                    seen.borrow_mut().pop(ptr);
                });
                pairs.join("\n")
            }
            ValueView::Rat(n, d) => {
                if d == 0 {
                    if n == 0 {
                        "NaN".to_string()
                    } else if n > 0 {
                        "Inf".to_string()
                    } else {
                        "-Inf".to_string()
                    }
                } else {
                    format_rat_str_bigint(&NumBigInt::from(n), &NumBigInt::from(d), false)
                }
            }
            ValueView::FatRat(a, b) => {
                if b == 0 {
                    if a == 0 {
                        "NaN".to_string()
                    } else if a > 0 {
                        "Inf".to_string()
                    } else {
                        "-Inf".to_string()
                    }
                } else {
                    format_rat_str_bigint(&NumBigInt::from(a), &NumBigInt::from(b), true)
                }
            }
            ValueView::BigRat(n, d) => {
                if d.is_zero() {
                    if n.is_zero() {
                        "NaN".to_string()
                    } else if n.is_positive() {
                        "Inf".to_string()
                    } else {
                        "-Inf".to_string()
                    }
                } else if (n % d).is_zero() {
                    format!("{}", n / d)
                } else if self.is_bigfatrat() {
                    // A FatRat has unlimited precision: apply the FatRat digit
                    // budget over the full big-integer expansion (`format_rat_str_bigint`
                    // computes the decimal directly, so a huge denominator never
                    // produces `Inf`, unlike an f64 fallback).
                    format_rat_str_bigint(n, d, true)
                } else {
                    // A big Rat follows raku's fixed digit-budget rounding
                    // (`Rational.Str`): `|denom| < 100_000 ? 6 : chars(|denom|) + 1`.
                    // Mirrors the i64 Rat arm above. An over-`uint64` denominator
                    // additionally makes the digits come out of f64, as rakudo's
                    // degraded-`Rat` arithmetic does -- `format_rat_str_bigint`
                    // owns that rule, so this arm does not need to know about it.
                    // (It used to shortcut such a Rat through its `Num` value
                    // entirely, which is what dropped
                    // `0.1234567890123456789012345.Str` to 17 significant digits.)
                    format_rat_str_bigint(n, d, false)
                }
            }
            ValueView::Complex(r, i) => format_complex(r, i),
            // A `Set` renders each element by its `Str`, a `Bag`/`Mix` by its
            // `gist` (`Baggy.Str`: `bag(a => 1).Str` is `a => 1`).
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
                let mut elem = crate::value::quanthash_render::default_str_elem(self);
                crate::value::quanthash_render::quanthash_str_with(self, &mut elem)
                    .unwrap_or_default()
            }
            // Pair `.Str` is `key.Str ~ "\t" ~ value.Str`; an undefined type-object
            // value stringifies to "" in Str context (raku warns + empty), NOT to
            // its `.gist` `(Any)`. Using `to_str_context` here is what makes
            // `(B => Any).Str eq (B => Mu).Str` (both "B\t"), so `is %h<k>:!p,
            // (k => SomeType)` compares equal for any type-object default
            // (S32-hash/adverbs object-hash missing-key defaults).
            ValueView::Pair(k, v) => {
                if let Some(rendered) =
                    crate::value::render_guard::render_on_fresh_segment(|| self.to_string_value())
                {
                    return rendered;
                }
                format!("{}\t{}", k, v.to_str_context())
            }
            ValueView::ValuePair(k, v) => {
                if let Some(rendered) =
                    crate::value::render_guard::render_on_fresh_segment(|| self.to_string_value())
                {
                    return rendered;
                }
                format!("{}\t{}", k.to_str_context(), v.to_str_context())
            }
            // String context is the enum's `.Str`, which for a base-typed
            // `Str enum` is the VALUE, not the key (`our Str enum S «:A<a>»;
            // ~S::A` is "a"). `.gist` keeps answering the key and has its own
            // path, so only string context changes here.
            ValueView::Enum { key, value, .. } => {
                value.stringy_text().unwrap_or_else(|| key.resolve())
            }
            ValueView::Package(s) => {
                let resolved = s.resolve();
                if let Some(renamed) = super::type_rename_display(&resolved) {
                    format!("({renamed})")
                } else if is_nameless_anon_type_name(&resolved) {
                    "()".to_string()
                } else {
                    format!("({})", user_facing_type_name(&resolved))
                }
            }
            ValueView::ParametricRole {
                base_name,
                type_args,
            } => format!(
                "({})",
                crate::value::parametric_role_display_name(base_name.as_str(), type_args)
            ),
            // Rakudo: Code stringifies to its bare name (`~&say` is "say",
            // with a coercion warning mutsu does not emit).
            ValueView::Routine { name, .. } => name.resolve(),
            ValueView::Sub(data) => data.name.resolve(),
            ValueView::WeakSub(weak) => match weak.upgrade() {
                Some(data) => data.name.resolve(),
                None => String::new(),
            },
            // The `IterationEnd` sentinel (a `Mu` instance) stringifies as its
            // name, as rakudo's `Mu.Str` special-cases it.
            ValueView::Instance { id, .. } if id == crate::value::ITERATION_END_ID => {
                "IterationEnd".to_string()
            }
            // A plain `ObjAt` / `ValueObjAt` (every `.WHICH`, joined into hash
            // keys and identity strings): checked by class symbol ahead of the
            // attribute probes and the exception-name test below, none of
            // which can claim it. Subclasses take the later arm.
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("ObjAt") || class_name == crate::sym!("ValueObjAt") => {
                attributes
                    .as_map()
                    .objat_which()
                    .unwrap_or_else(|| format!("{}()", class_name))
            }
            // ADR-0064: a `.VAR` reflection object is a CONTAINER, and a
            // container stringifies as the value it holds -- Raku's `is
            // [1,2,3][1].VAR, 2` passes because binding the container to a
            // parameter decontainerizes it. Method dispatch on the descriptor
            // already delegates (`.Str`/`.gist`); this is the same rule for the
            // Value-level renderer that `Test`'s `is` and `~` reach directly.
            ValueView::Instance { attributes, .. }
                if attributes
                    .as_map()
                    .contains_key(crate::sym!("__mutsu_var_target")) =>
            {
                attributes
                    .as_map()
                    .get(crate::sym!("__mutsu_var_value"))
                    .map(|v: &Value| v.with_deref(|inner| inner.to_string_value()))
                    .unwrap_or_default()
            }
            // `class CM is Str {}; CM('x')` boxes the coerced built-in
            // payload into this attribute (`types::native_backed_class`) --
            // stringify as that payload, the same way rakudo's `CM` shares
            // the `Str`'s own P6opaque. Checked ahead of the class-name-keyed
            // arms below: a user class can be named anything, so this must
            // not wait behind them.
            ValueView::Instance { attributes, .. }
                if attributes
                    .as_map()
                    .contains_key(super::types::NATIVE_BACKING_ATTR) =>
            {
                attributes
                    .as_map()
                    .get(super::types::NATIVE_BACKING_ATTR)
                    .map(|v: &Value| v.to_string_value())
                    .unwrap_or_default()
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("Backtrace") => attributes
                .as_map()
                .get(crate::sym!("text"))
                .map(|v: &Value| v.to_string_value())
                .unwrap_or_default(),
            // A `CompUnit` (from `need` / `resolve`) stringifies as its
            // short-name, as in Rakudo.
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("CompUnit") => attributes
                .as_map()
                .get(crate::sym!("short-name"))
                .map(|v: &Value| v.to_string_value())
                .unwrap_or_default(),
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("IO::Path")
                || class_name.as_str().starts_with("IO::Path::") =>
            {
                attributes
                    .as_map()
                    .get(crate::sym!("path"))
                    .map(|v: &Value| v.to_string_value())
                    .unwrap_or_else(|| format!("{}()", class_name))
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if self.instance_is_exception_by_name() => attributes
                .as_map()
                .get(crate::sym!("message"))
                .map(|v: &Value| v.to_string_value())
                .unwrap_or_else(|| format!("{}()", class_name)),
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if attributes.as_map().is_objat_instance(class_name.as_str()) => attributes
                .as_map()
                .objat_which()
                .unwrap_or_else(|| format!("{}()", class_name)),
            ValueView::Instance { .. } if self.is_match_instance() => self
                .match_str_value()
                .map(|v| v.to_string_value())
                .unwrap_or_default(),
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("Proc") => attributes
                .as_map()
                .get(crate::sym!("exitcode"))
                .map(|v: &Value| v.to_string_value())
                .unwrap_or_else(|| format!("{}()", class_name)),
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if crate::value::buf_class_names::is_buf_or_blob_class(class_name.as_str()) => {
                crate::value::value_buf::with_buf_elems(&attributes, |bytes| {
                    if bytes.is_empty() {
                        // An empty Blob/Buf *instance* gists as `Blob:0x<>` (the
                        // hex body is just empty), not `Blob()` — that spelling
                        // is reserved for the type object, which gists as
                        // `(Blob)` via a separate path.
                        format!("{}:0x<>", class_name)
                    } else {
                        let width = crate::value::value_buf::buf_elem_width(class_name.as_str());
                        let hex: Vec<String> = bytes
                            .iter()
                            .map(|b| crate::value::value_buf::elem_hex(b, width))
                            .collect();
                        format!("{}:0x<{}>", class_name, hex.join(" "))
                    }
                })
                .unwrap_or_else(|| format!("{}()", class_name))
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!(crate::value::label::LABEL_CLASS) => {
                crate::value::label::label_str(&attributes.as_map())
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("Instant") => {
                format!(
                    "Instant:{}",
                    seconds_text(attributes.as_map().get(crate::sym!("value")))
                )
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("Duration") => {
                seconds_text(attributes.as_map().get(crate::sym!("value")))
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if is_stash_class_name(class_name.as_str()) => attributes
                .as_map()
                .get(crate::sym!("name"))
                .map(|v: &Value| user_facing_type_name(&v.to_string_value()).into_owned())
                .unwrap_or_default(),
            ValueView::Instance { attributes, .. }
                if crate::value::temporal_core::is_date(&attributes.as_map()) =>
            {
                let (y, m, d) = crate::value::temporal_core::date_attrs(&(attributes).as_map());
                crate::value::temporal_core::format_date(y, m, d)
            }
            ValueView::Instance { attributes, .. }
                if crate::value::temporal_core::is_datetime(&attributes.as_map()) =>
            {
                let parts = crate::value::temporal_core::datetime_attrs(&(attributes).as_map());
                crate::value::temporal_core::format_datetime(&parts)
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("Pod::Block::Declarator") => attributes
                .as_map()
                .get(crate::sym!("contents"))
                .map(|v: &Value| v.to_string_value())
                .unwrap_or_default(),
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("StrDistance") => attributes
                .as_map()
                .get(crate::sym!("after"))
                .map(|v: &Value| v.to_string_value())
                .unwrap_or_default(),
            // A subclass of native `Str` (`class Foo is Str {}`) carries its
            // string payload in the reserved `__mutsu_str_value` attribute, the
            // twin of `__mutsu_int_value` for `is Int`. Stringifying it must
            // yield that payload, not the generic `Foo()` placeholder — which is
            // also what makes `.chars`/`.uc`/`eq` work on such an instance.
            ValueView::Instance { attributes, .. }
                if attributes.contains_key("__mutsu_str_value") =>
            {
                attributes
                    .as_map()
                    .get(crate::sym!("__mutsu_str_value"))
                    .map(Value::to_string_value)
                    .unwrap_or_default()
            }
            // A subclass of native `Int` or `Num` carries its numeric payload
            // in the reserved slot seeded by both `new` and `bless`.
            ValueView::Instance { attributes, .. }
                if let Some(payload) = super::numeric_payload::numeric_payload_of(&attributes) =>
            {
                payload.to_string_value()
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("Method")
                || class_name == crate::sym!("Submethod")
                || class_name == crate::sym!("Sub")
                || class_name == crate::sym!("Routine")
                || crate::value::attribute_class::is_attribute_class(class_name) =>
            {
                attributes
                    .as_map()
                    .get(crate::sym!("name"))
                    .map(|v: &Value| v.to_string_value())
                    .unwrap_or_else(|| format!("{}()", class_name))
            }
            // A subclass of native `Version` (`class Foo is Version {}`) carries
            // its built `Version` in `__mutsu_version_value` (#8070); stringify
            // as that Version, e.g. `v1.2.3`.
            ValueView::Instance { attributes, .. }
                if attributes.contains_key("__mutsu_version_value") =>
            {
                attributes
                    .as_map()
                    .get(crate::sym!("__mutsu_version_value"))
                    .map(Value::to_string_value)
                    .unwrap_or_default()
            }
            // ... and one of `Pair` as its pair: the key, a tab and the value.
            ValueView::Instance { attributes, .. }
                if attributes.contains_key(crate::symbol::wk::pair_payload()) =>
            {
                attributes
                    .as_map()
                    .get(crate::symbol::wk::pair_payload())
                    .map(Value::to_string_value)
                    .unwrap_or_default()
            }
            // A `Failure` gists as its wrapped exception's message (safe even
            // when unhandled -- `.gist` never triggers the "used a Failure"
            // fault), prefixed once it has been marked handled. This is the
            // raw fallback used where no method dispatch is available (e.g. a
            // `Failure` embedded in a `Junction`); the generic `{}()` arm
            // below would otherwise render the type repr `Failure()` instead.
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if crate::value::failure_class::is_failure_class(class_name) => {
                let msg = attributes
                    .as_map()
                    .get(crate::sym!("exception"))
                    .map(Value::to_string_value)
                    .unwrap_or_else(|| "Failed".to_string());
                if self.is_failure_handled() {
                    format!("(HANDLED) {}", msg)
                } else {
                    msg
                }
            }
            // Rakudo's `Mu.Str` on a plain instance is `Name<identity>`: distinct
            // objects stringify (and so `eq`) differently even with equal attributes.
            // A storage name (a lexical class's `K\0<id>`, a role pun's `R\0pun`)
            // shows its user-facing spelling, as `.^name` does.
            ValueView::Instance { class_name, id, .. } => {
                format!("{}<{}>", user_facing_type_name(class_name.as_str()), id)
            }
            ValueView::Junction { kind, values } => {
                let kind_str = match kind {
                    JunctionKind::Any => "any",
                    JunctionKind::All => "all",
                    JunctionKind::One => "one",
                    JunctionKind::None => "none",
                };
                let elems = values
                    .iter()
                    .map(|v| v.to_string_value())
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("{}({})", kind_str, elems)
            }
            ValueView::Regex(pattern) => self.regex_display_source(pattern.as_str()),
            ValueView::RegexWithAdverbs(a) => {
                let mut pattern = a.display_pattern.as_deref().unwrap_or(a.pattern.as_str());
                // Adverbs are prepended to the execution spelling so the
                // legacy regex matcher can see them. They are metadata, not
                // part of the source shown by Regex.gist.
                for modifier in [":ratchet ", ":s ", ":m ", ":i "] {
                    if let Some(rest) = pattern.strip_prefix(modifier) {
                        pattern = rest;
                    }
                }
                pattern = pattern
                    .strip_prefix(mutsu_syntax::regex_source_scan::OPERATOR_BODY_MARK)
                    .unwrap_or(pattern);
                let global = &a.global;
                let exhaustive = &a.exhaustive;
                let overlap = &a.overlap;
                let repeat = &a.repeat;
                let nth = &a.nth;
                let ignore_case = &a.ignore_case;
                let sigspace = &a.sigspace;
                let samecase = &a.samecase;
                let samespace = &a.samespace;
                let mut prefix = if let Some(source) = a.source_adverbs.as_ref() {
                    source
                        .iter()
                        .map(|(name, argument)| match argument {
                            Some(argument) => format!(":{name}({argument})"),
                            None => format!(":{name}"),
                        })
                        .collect::<String>()
                } else if let Some(tree) = a.source_tree.as_ref() {
                    tree.adverbs
                        .iter()
                        .map(|adverb| match &adverb.argument {
                            Some(argument) => format!(":{}({argument})", adverb.name),
                            None => format!(":{}", adverb.name),
                        })
                        .collect::<String>()
                } else {
                    String::new()
                };
                if prefix.is_empty() {
                    if *ignore_case {
                        prefix.push_str(":i");
                    }
                    if *sigspace {
                        prefix.push_str(":s");
                    }
                    if *global {
                        prefix.push_str(":g");
                    }
                    if *exhaustive {
                        prefix.push_str(":ex");
                    }
                    if *overlap {
                        prefix.push_str(":ov");
                    }
                    if let Some(count) = repeat {
                        prefix.push_str(&format!(":x({})", count.to_string_value()));
                    }
                    if let Some(index) = nth {
                        prefix.push_str(&format!(":nth({})", index.to_string_value()));
                    }
                    if *samecase {
                        prefix.push_str(":ii");
                    }
                    if *samespace {
                        prefix.push_str(":ss");
                    }
                }
                format!("rx{prefix}/{pattern}/")
            }
            ValueView::Version {
                parts,
                plus,
                minus,
                text,
            } => {
                let s = text
                    .map(str::to_string)
                    .unwrap_or_else(|| Self::version_parts_to_string(parts));
                if plus {
                    format!("{}+", s)
                } else if minus {
                    format!("{}-", s)
                } else {
                    s
                }
            }
            // A not-yet-read `IO::Handle.lines`/`.words` source (formerly the
            // separate `LazyIoLines`, always shown as this opaque marker
            // here) reached this bypass path (raw interpolation, `~$x`, ...)
            // without going through the method-dispatch reify guard first —
            // show the same placeholder rather than an empty join.
            ValueView::Seq(items) if items.is_io_lines_source() => "(...)".to_string(),
            ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
                items.retain_rendered();
                let addr = Arc::as_ptr(&items) as usize;
                joined_elements(self, addr, &mut items.iter())
            }
            ValueView::Slip(items) => {
                joined_elements(self, items.storage_addr(), &mut items.iter())
            }
            ValueView::Promise(p) => {
                format!("Promise<{}>", crate::value::which_id::shown(p.which_id()))
            }
            ValueView::Channel(_) => "Channel".to_string(),
            ValueView::Nil => String::new(),
            ValueView::Whatever => "*".to_string(),
            ValueView::HyperWhatever => "**".to_string(),
            // Stringification is `Capture.Str`; the call-shape form is `.gist`
            // (`gist_value`).
            ValueView::Capture { positional, named } => {
                super::capture_text::capture_str(positional, named)
            }
            ValueView::Mixin(inner, mixins) => {
                if let Some(str_val) = mixins.get("Str") {
                    str_val.to_string_value()
                } else if let (ValueView::Bool(_), Some(ValueView::Bool(b))) =
                    (inner.view(), mixins.get("Bool").map(Value::view))
                {
                    // `True but False`: Bool stringifies from the effective
                    // boolean (`self ?? 'True' !! 'False'`), so follow `.Bool`.
                    if b { "True" } else { "False" }.to_string()
                } else {
                    inner.to_string_value()
                }
            }
            ValueView::Proxy { .. } => "Proxy".to_string(),
            ValueView::CustomType(c) => {
                if c.name.is_empty() {
                    "(CustomType)".to_string()
                } else {
                    format!("({})", c.name)
                }
            }
            ValueView::CustomTypeInstance(d) => format!("{}()", d.type_name),
            ValueView::Scalar(inner) => inner.to_string_value(),
            // An aggregate is read out of its cell first: its elements may lead
            // back to the cell, whose lock is held below.
            ValueView::ContainerRef(_) => self
                .with_deref(|held| (!held.is_list_or_hash()).then(|| held.to_string_value()))
                .unwrap_or_else(|| self.deref_container().to_string_value()),
            ValueView::ContainerView(_) => self.with_deref(Value::to_string_value),
            ValueView::LazyThunk(thunk_data) => {
                // If already forced, display the cached value
                let cache = thunk_data.cache.lock().unwrap();
                if let Some(ref cached) = *cache {
                    cached.to_string_value()
                } else {
                    // Not yet forced — display as a thunk placeholder
                    "lazy(...)".to_string()
                }
            }
            ValueView::HashEntryRef { .. } => self.hash_entry_read().to_string_value(),
        }
    }

    /// Stringify a value in Raku's Str context.
    /// Type objects (Package) become empty string; everything else uses to_string_value.
    /// A container (`ContainerRef`, e.g. the item slot `(11, $T)` keeps for
    /// `$T`) is looked through first, so a type object held in one is still
    /// the empty string rather than its gist `(Any)`.
    // Cost: O(len of the rendered string).
    pub fn to_str_context(&self) -> String {
        // An unforced lazy Match is its matched text; `view()` would force it.
        if self.is_unforced_plain_match() {
            return self.to_string_value();
        }
        match self.view() {
            ValueView::Package(_) => String::new(),
            ValueView::ContainerRef(_) => self.deref_container().to_str_context(),
            _ => self.to_string_value(),
        }
    }

    /// [`Value::to_str_context`] without the copy when the value already is a
    /// plain `Str`: the payload is borrowed, so a comparison of two strings
    /// costs what the comparison itself costs (O(1) for `eq` on different
    /// lengths, O(common prefix) for an ordering) instead of O(n1 + n2).
    // Cost: O(1) for a plain Str; otherwise as `to_str_context`.
    pub fn str_context_cow(&self) -> std::borrow::Cow<'_, str> {
        match self.as_str() {
            Some(s) => std::borrow::Cow::Borrowed(s),
            None => std::borrow::Cow::Owned(self.to_str_context()),
        }
    }

    /// [`Value::to_string_value`] without the copy for a plain `Str`.
    // Cost: O(1) for a plain Str; otherwise as `to_string_value`.
    pub fn string_value_cow(&self) -> std::borrow::Cow<'_, str> {
        match self.as_str() {
            Some(s) => std::borrow::Cow::Borrowed(s),
            None => std::borrow::Cow::Owned(self.to_string_value()),
        }
    }

    pub fn version_parts_to_string(parts: &[VersionPart]) -> String {
        parts
            .iter()
            .map(|p| match p {
                VersionPart::Num(n) => n.to_string(),
                VersionPart::Str(s) => s.clone(),
                VersionPart::Whatever => "*".to_string(),
            })
            .collect::<Vec<_>>()
            .join(".")
    }

    /// Parse a version string into parts, handling:
    /// - `.`, `-`, `+`, `/` as separators
    /// - `_` as a letter
    /// - Transitions between digits and non-digit/non-separator chars create implicit splits
    /// - Leading zeros stripped from numeric parts
    pub fn parse_version_string(s: &str) -> (Vec<VersionPart>, bool, bool) {
        let (mut parts, _, plus, minus) = Self::parse_version_string_spelled(s);
        if parts.is_empty() {
            parts.push(VersionPart::Num(0));
        }
        (parts, plus, minus)
    }

    /// Build a `Version` from its string form, preserving the *source spelling*
    /// of every part for stringification.
    ///
    /// Rakudo keeps the original text of each part: `Version.new("1.02.3").Str`
    /// is `"1.02.3"` (not `"1.2.3"`) while `.parts` still reports `(1, 2, 3)`.
    /// Only the separators are normalized to `.`.
    pub fn version_from_str(s: &str) -> Value {
        let (parts, spellings, plus, minus) = Self::parse_version_string_spelled(s);
        // A text without a part (`"+"`) is the empty version.
        if parts.is_empty() {
            return Value::version_with_text(parts, false, false, None);
        }
        let spelled = spellings.join(".");
        // Only carry the text when it differs from what the parts alone render
        // to, so the overwhelmingly common `v1.2.3` case stays allocation-free.
        let text =
            (spelled != Self::version_parts_to_string(&parts)).then(|| spelled.into_boxed_str());
        Value::version_with_text(parts, plus, minus, text)
    }

    /// `parse_version_string` plus the source spelling of each produced part
    /// (parallel to `parts`, so `spellings[i]` is the text `parts[i]` came from).
    fn parse_version_string_spelled(s: &str) -> (Vec<VersionPart>, Vec<String>, bool, bool) {
        let mut plus = false;
        let mut minus = false;
        let mut raw = s;
        if let Some(stripped) = raw.strip_suffix('+') {
            plus = true;
            raw = stripped;
        } else if let Some(stripped) = raw.strip_suffix('-') {
            minus = true;
            raw = stripped;
        }

        let mut parts = Vec::new();
        let mut spellings: Vec<String> = Vec::new();
        let mut current = String::new();
        let mut is_digit_run = false;
        let flush = |parts: &mut Vec<VersionPart>,
                     spellings: &mut Vec<String>,
                     current: &mut String,
                     is_digit: bool| {
            parts.push(Self::make_version_part(current, is_digit));
            spellings.push(std::mem::take(current));
        };

        for ch in raw.chars() {
            let is_digit = unicode_decimal_digit_value(ch).is_some();
            match ch {
                // Rakudo splits a version string into `*`, digit runs and
                // alphabetic runs, which `_` belongs to; any other character
                // (`.`, `-`, `!`, ...) is a separator, so `Version.new("!2.0")`
                // is `v2.0`.
                c if c != '_'
                    && c != '*'
                    && !is_digit
                    && (!c.is_alphabetic() || c.is_numeric()) =>
                {
                    if !current.is_empty() {
                        flush(&mut parts, &mut spellings, &mut current, is_digit_run);
                    }
                    is_digit_run = false;
                }
                // Each `*` is a part of its own (`1**` is `1.*.*`).
                '*' => {
                    if !current.is_empty() {
                        flush(&mut parts, &mut spellings, &mut current, is_digit_run);
                    }
                    parts.push(VersionPart::Whatever);
                    spellings.push("*".to_string());
                    is_digit_run = false;
                }
                c if is_digit => {
                    if !current.is_empty() && !is_digit_run {
                        // Transition from alpha to digit
                        flush(&mut parts, &mut spellings, &mut current, false);
                    }
                    current.push(c);
                    is_digit_run = true;
                }
                c => {
                    if !current.is_empty() && is_digit_run {
                        // Transition from digit to alpha
                        flush(&mut parts, &mut spellings, &mut current, true);
                    }
                    current.push(c);
                    is_digit_run = false;
                }
            }
        }
        if !current.is_empty() {
            flush(&mut parts, &mut spellings, &mut current, is_digit_run);
        }

        (parts, spellings, plus, minus)
    }

    fn make_version_part(s: &str, is_digit: bool) -> VersionPart {
        if is_digit {
            // A number past a machine word wraps, as rakudo's native one does.
            VersionPart::Num(
                s.chars()
                    .filter_map(unicode_decimal_digit_value)
                    .fold(0i64, |n, d| n.wrapping_mul(10).wrapping_add(i64::from(d))),
            )
        } else {
            VersionPart::Str(s.to_string())
        }
    }
}

/// [`user_facing_type_name`] of a mixin class name: the base and every role of
/// each `+{...}` group are demangled separately.
// Cost: O(n), n = the name's length.
fn mixin_class_user_facing_name(key: &str) -> String {
    let mut out = String::new();
    let mut rest = key;
    while let Some(at) = rest.find("+{") {
        out.push_str(&user_facing_type_name(&rest[..at]));
        let after = &rest[at + 2..];
        let Some(close) = after.find('}') else {
            out.push_str(&rest[at..]);
            return out;
        };
        out.push_str("+{");
        let roles: Vec<String> = after[..close]
            .split(',')
            .map(|role| user_facing_type_name(role).into_owned())
            .collect();
        out.push_str(&roles.join(","));
        out.push('}');
        rest = &after[close + 1..];
    }
    out.push_str(&user_facing_type_name(rest));
    out
}

/// The text of an `Int` range end in unexpanded `.Str` notation: an end at
/// the `i64` limit stands for an infinite one and prints as `*`.
// Cost: O(1).
fn int_range_end_text(n: i64, is_start: bool) -> String {
    if (is_start && n == i64::MIN) || (!is_start && n == i64::MAX) {
        "*".to_string()
    } else {
        n.to_string()
    }
}

/// The text of a generic range end in unexpanded `.Str` notation: an infinite
/// or Whatever end prints as `*`, as rakudo's `Range.Str` does.
// Cost: O(|v|), the end's own stringification.
fn generic_range_end_text(v: &Value) -> String {
    match v.view() {
        ValueView::Whatever | ValueView::HyperWhatever => "*".to_string(),
        ValueView::Num(n) if n.is_infinite() => "*".to_string(),
        _ => v.to_string_value(),
    }
}

/// The seconds an `Instant` or a `Duration` holds, as text: the `Str` of its
/// Rat, which is exact at any size.
// Cost: O(d), d = digits of the value.
fn seconds_text(seconds: Option<&Value>) -> String {
    match seconds {
        Some(v) if v.to_f64().is_finite() => v.to_string_value(),
        Some(v) => v.to_f64().to_string(),
        None => "0".to_string(),
    }
}

/// The `.Str` of a Slip or a Seq `list` over the elements at `addr`: they are
/// joined by a space. One that holds itself shows `(...)` there, as an Array
/// shows `[...]`; rakudo does not end.
// Cost: O(t), t = rendered size of the elements.
fn joined_elements(list: &Value, addr: usize, items: &mut dyn Iterator<Item = &Value>) -> String {
    if let Some(rendered) =
        crate::value::render_guard::render_on_fresh_segment(|| list.to_string_value())
    {
        return rendered;
    }
    thread_local! {
        static SEEN_LISTS: std::cell::RefCell<crate::value::ancestor_stack::AncestorStack<()>> = std::cell::RefCell::new(crate::value::ancestor_stack::AncestorStack::new());
    }
    if SEEN_LISTS.with(|seen| seen.borrow().get(addr).is_some()) {
        return "(...)".to_string();
    }
    SEEN_LISTS.with(|seen| seen.borrow_mut().push(addr, ()));
    let texts: Vec<_> = items.map(|v| v.to_str_context()).collect();
    SEEN_LISTS.with(|seen| seen.borrow_mut().pop(addr));
    texts.join(" ")
}
