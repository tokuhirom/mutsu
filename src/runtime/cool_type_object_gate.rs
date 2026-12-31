//! `Cool`'s string methods on an undefined `Cool` receiver (`Str.comb`,
//! `Int.uc`, `substr(Str, 0, 2)`).
//!
//! Every candidate raku declares for these methods takes a *defined* invocant
//! (`Cool:D`/`Str:D`), so calling one on a `Cool` type object is
//! `X::Multi::NoMatch` ("Cannot resolve caller comb(Str:U: )"). `Str` is the
//! one exception: it declares `:U` candidates for the case-mapping and
//! counting methods, which stringify the type object to `""` with the usual
//! uninitialized-value warning (`Str.uc` is `""`, `Str.chars` is `0`).
//!
//! mutsu's by-name native cascades recognized the method NAME and answered
//! out of the stringified receiver -- and a type object stringifies to its
//! gist, so `Str.comb` produced `("(", "S", "t", "r", ")")` and `Str.chars`
//! answered `5` (#9772). This gate is the `Cool`-subtype sibling of
//! [`super::any_cool_method_gate`], which covers the `Any`/`Mu` type objects
//! (those do not answer `Cool`'s methods at all).

use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

/// String methods whose every raku candidate requires a defined invocant.
/// Verified against rakudo v2026.07 on `Str`, `Int`, `Num`, `Rat`, `Bool`,
/// `Cool`, `List`, `Hash`, `Range` and `Seq` type objects (2026-09-27).
///
/// `split`, `match`, `samecase`, `encode` and `fmt` are deliberately absent:
/// raku answers them differently per type (`Int.split` returns `("",)`,
/// `Str.match` returns `Any`), so they keep their current behaviour.
const DEFINITE_ONLY: &[&str] = &[
    "chars",
    "chomp",
    "chop",
    "chr",
    "chrs",
    "codes",
    "comb",
    "contains",
    "ends-with",
    "fc",
    "flip",
    "indent",
    "index",
    "indices",
    "lc",
    "lines",
    "NFC",
    "NFD",
    "NFKC",
    "NFKD",
    "ord",
    "ords",
    "rindex",
    "samecase",
    "samemark",
    "starts-with",
    "subst",
    "substr",
    "substr-eq",
    "substr-rw",
    "tc",
    "tclc",
    "trans",
    "trim",
    "trim-leading",
    "trim-trailing",
    "uc",
    "uniname",
    "uninames",
    "uniprops",
    "wordcase",
    "words",
];

/// The subset of [`DEFINITE_ONLY`] that `Str` also declares for `Str:U`: they
/// stringify the type object to `""` (with a warning) and answer from that.
const STR_UNDEFINED_STRINGIFIES: &[&str] =
    &["chars", "codes", "fc", "flip", "lc", "tc", "tclc", "uc"];

/// The builtin `Cool` type objects the gate applies to. Allomorphs (`IntStr`,
/// ...) are left out: raku refuses those with `X::Parameter::InvalidConcreteness`
/// rather than `X::Multi::NoMatch`.
fn cool_type_object(target: &Value) -> Option<String> {
    let ValueView::Package(name) = target.view() else {
        return None;
    };
    let name = name.resolve();
    let is_cool = name == "Cool"
        || (!matches!(
            name.as_str(),
            "IntStr" | "NumStr" | "RatStr" | "ComplexStr" | "Allomorph"
        ) && Interpreter::is_builtin_type(&name)
            && Interpreter::type_matches("Cool", &name));
    is_cool.then(|| name.to_string())
}

/// The `DEFINITE_ONLY` methods whose only `Str` candidate is `Str:D`: an
/// allomorph type object fails binding the invocant
/// (`X::Parameter::InvalidConcreteness`); the other names are `multi`s that
/// find no candidate (`X::Multi::NoMatch`). Verified against rakudo
/// v2026.07 on `IntStr` (2026-10-14).
const STR_D_SINGLE_CANDIDATE: &[&str] = &[
    "chars", "chomp", "chop", "codes", "comb", "fc", "flip", "lc", "subst", "substr", "tc",
    "tclc", "trim", "trim-leading", "trim-trailing", "uc", "words",
];

/// What an allomorph type object (`IntStr`, ...) answers a [`DEFINITE_ONLY`]
/// method with.
// Cost: O(k), k = the names of `STR_D_SINGLE_CANDIDATE`.
fn allomorph_refusal(type_name: &str, method: &str) -> RuntimeError {
    if STR_D_SINGLE_CANDIDATE.contains(&method) {
        RuntimeError::parameter_invalid_concreteness("Str", type_name, method, "self", true, true)
    } else {
        super::methods_signature_errors::make_multi_no_match_error_detailed(
            method, type_name, false, "", &[],
        )
    }
}

/// The subject argument of a `Cool` string routine whose sub form is the
/// method on that argument: the first one, except `comb($matcher, $input)`.
fn string_sub_subject<'a>(name: &str, args: &'a [Value]) -> Option<&'a Value> {
    match name {
        "comb" => args.get(1),
        "chars" | "chomp" | "chop" | "codes" | "fc" | "flip" | "index" | "indices" | "lc"
        | "lines" | "ord" | "ords" | "rindex" | "substr" | "substr-rw" | "tc" | "tclc" | "trim"
        | "trim-leading" | "trim-trailing" | "uc" | "uniname" | "uninames" | "wordcase"
        | "words" => args.first(),
        _ => None,
    }
}

/// The text methods a number answers itself: `Int.uniname` and its kin name
/// the character of that code point, and `fmt` hands the number to `sprintf`.
const NUMBERS_OWN_TEXT_METHODS: [&str; 5] = ["fmt", "uniname", "uniprop", "unival", "unimatch"];

/// The methods that `Str` has itself, on its own characters: a string with
/// another one mixed in reads that one for the rest of `Cool`'s.
const STRINGS_OWN_TEXT_METHODS: [&str; 17] = [
    "substr",
    "contains",
    "split",
    "subst",
    "trans",
    "match",
    "index",
    "rindex",
    "indices",
    "starts-with",
    "ends-with",
    "IO",
    "comb",
    "substr-eq",
    "wordcase",
    "fmt",
    "path",
];

/// Whether the `Cool` method `method` of a value like `inner` is
/// `self.Str.METHOD`, so that a `Str` mixed into the value answers it.
// Cost: O(m + f), m = the names, f = length of a format.
fn reads_mixed_in_text(inner: &Value, method: &str, args: &[Value]) -> bool {
    let named = crate::builtins::method_table::cool_text_for_shapeless(method)
        || matches!(
            method,
            "IO" | "match" | "substr-eq" | "path" | "Version" | "univals" | "uniprops" | "uniname"
                | "uniprop"
        );
    if inner.is_numeric() || matches!(inner.view(), ValueView::Bool(_)) {
        return (named || matches!(method, "join" | "sprintf"))
            && (!NUMBERS_OWN_TEXT_METHODS.contains(&method) || formats_text(method, args));
    }
    named
        && !matches!(method, "fmt" | "unival" | "unimatch")
        && matches!(
            inner.view(),
            ValueView::Array(..)
                | ValueView::Hash(_)
                | ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
        )
}

/// Whether `method` is an `.indent` that adds spaces.
// Cost: O(1).
fn indents_text(method: &str, args: &[Value]) -> bool {
    method == "indent"
        && matches!(args, [steps] if matches!(steps.view(), ValueView::Int(n) if n > 0))
}

/// Whether `method` is a `.fmt` that writes a text (`.fmt`, `.fmt("%-5s")`),
/// which is the object's `Str` and not its number.
// Cost: O(f), f = length of the format.
fn formats_text(method: &str, args: &[Value]) -> bool {
    if method != "fmt" {
        return false;
    }
    let Some(format) = args.first() else {
        return true;
    };
    let format = format.to_string_value();
    format
        .split_once('%')
        .and_then(|(_, directive)| directive.chars().find(|c| c.is_ascii_alphabetic()))
        == Some('s')
}

/// Whether `target` is an object of a class that derives from `Array` or
/// `Hash`, with the elements it holds.
// Cost: O(1).
pub(crate) fn holds_elements(target: &Value) -> bool {
    // Asking a lazy Match for its attributes would build them all.
    if target.is_lazy_match_value() {
        return false;
    }
    let ValueView::Instance { attributes, .. } = target.view() else {
        return false;
    };
    attributes.contains_key(crate::symbol::wk::array_storage())
        || attributes.contains_key(crate::symbol::wk::hash_storage())
}

impl Interpreter {
    /// The sub-form twin of [`Self::cool_type_object_string_method`]:
    /// `substr($undefined, 0, 2)` answers what `$undefined.substr(0, 2)` does
    /// -- `X::Method::NotFound` for `Any`/`Mu`, the `Cool` type-object answer
    /// otherwise -- instead of slicing the type object's gist.
    // Cost: O(|name|), a constant-table match.
    pub(crate) fn type_object_string_sub_gate(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let subject = string_sub_subject(name, args)?;
        // `uniname(Nil)`: `Nil` is a `Cool` type object whose only candidate
        // wants a defined invocant, like `Int:U`.
        if subject.is_nil() && name == "uniname" {
            return Some(Err(
                super::methods_signature_errors::make_multi_no_match_error_detailed(
                    name,
                    "Nil",
                    false,
                    "",
                    &[],
                ),
            ));
        }
        if !matches!(subject.view(), ValueView::Package(_)) {
            return None;
        }
        if let Some(err) = super::any_cool_method_gate::cool_method_not_found(subject, name) {
            return Some(Err(err));
        }
        let subject = subject.clone();
        self.cool_type_object_string_method(&subject, name, &[])
    }

    /// `Cool`'s text and search methods are `self.Str.METHOD`: a `Cool`
    /// instance whose class declares its own `Str` is read through it, not
    /// through the default instance rendering (`C<21>`; #13035). `None` for any
    /// other call.
    // Cost: O(1) name test, then O(d) for the MRO of an instance with a `Str`.
    pub(crate) fn cool_instance_text_via_str(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if let ValueView::Mixin(inner, mixins) = target.view() {
            // `Int but 'in'` is a type object still.
            if inner.is_package_value() {
                if self.types.mixin_role_has_method(target, method) {
                    return None;
                }
                return self.cool_type_object_string_method(inner, method, args);
            }
            if mixins.contains_key(crate::value::types::VALUE_MIXIN_MARKER)
                // An allomorph (`<3> but 'al'`) is a string of its own.
                && let Some(text) = crate::value::types::allomorph_text(mixins)
            {
                let text = text.clone();
                return self.mixed_in_text(target, inner, text, method, args);
            }
            // An allomorph's text is not a method's.
            if !mixins.keys().any(|k| k.starts_with("__mutsu_role__")) {
                return None;
            }
            return self.role_text_via_str(target, inner, method, args);
        }
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        let number = crate::builtins::native_base::numeric_subclass_payload(target).is_some();
        if !(crate::builtins::method_table::cool_text_for_shapeless(method)
            || number && matches!(method, "join" | "IO" | "match" | "substr-eq" | "sprintf"))
            || number && NUMBERS_OWN_TEXT_METHODS.contains(&method) && !formats_text(method, args)
            || super::str_subclass_stringy::str_subclass_payload(target).is_some()
        {
            return None;
        }
        // The text of an `is Array` / `is Hash` object is that of its elements,
        // which `Str` knows. `.unival` of a list is that of its `Int`.
        let holds_elements = !matches!(method, "fmt" | "unival") && holds_elements(target);
        let class_name = class_name.resolve();
        if !(holds_elements || self.has_user_method(&class_name, "Str"))
            || self.has_user_method_including_role(&class_name, method)
            || !self
                .types.class_mro(&class_name)
                .contains(&crate::sym!("Cool"))
        {
            return None;
        }
        let text = match self.call_method_with_values(target.clone(), "Str", Vec::new()) {
            Ok(text) => text,
            Err(err) => return Some(Err(err)),
        };
        Some(self.call_method_with_values(text, method, args.to_vec()))
    }

    /// [`Self::cool_instance_text_via_str`] of a value with a string mixed in
    /// (`3 but 'three'`), which gives it a `Str` that answers the string. A
    /// string reads its own characters: `Str` has these methods itself, except
    /// those it takes from `Cool`.
    // Cost: O(m) for the name test, m = `Cool`'s text names, plus the call.
    fn mixed_in_text(
        &mut self,
        target: &Value,
        inner: &Value,
        text: Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if self.types.mixin_role_has_method(target, method) {
            return None;
        }
        if inner.is_str_value() {
            // `Str.indent` adds in front of the lines of `self.Str`, and takes
            // away from its own.
            if indents_text(method, args) {
                return Some(self.call_method_with_values(text, method, args.to_vec()));
            }
            return (STRINGS_OWN_TEXT_METHODS.contains(&method)
                && !(method == "fmt" && args.is_empty()))
            .then(|| self.call_method_with_values(inner.clone(), method, args.to_vec()));
        }
        if !reads_mixed_in_text(inner, method, args) {
            return None;
        }
        Some(self.call_method_with_values(text, method, args.to_vec()))
    }

    /// [`Self::cool_instance_text_via_str`] of a number or a list with a role
    /// mixed in that declares `Str` (`5 but role { method Str { … } }`).
    // Cost: O(m) for the name test, then the role walk and the two calls.
    fn role_text_via_str(
        &mut self,
        target: &Value,
        inner: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !(reads_mixed_in_text(inner, method, args)
            || inner.is_str_value() && indents_text(method, args))
            // The composition's own method of that name runs instead.
            || self.types.mixin_role_has_method(target, method)
            || !self.types.mixin_role_has_method(target, "Str")
        {
            return None;
        }
        let text = match self.dispatch_mixin_method_call(target, "Str", Vec::new())? {
            Ok(text) => text,
            Err(err) => return Some(Err(err)),
        };
        Some(self.call_method_with_values(text, method, args.to_vec()))
    }

    /// `Cool`'s numeric methods are `self.Numeric.METHOD` (Rakudo's `Cool.abs`
    /// and kin): a `Cool` instance whose class declares its own `Numeric` is
    /// read through it (`class C is Cool { method Numeric { -4.5 } };
    /// C.new.abs`). `None` for any other call, and for a `Numeric` that answers
    /// the instance itself. A `Real` class has the role's rows instead
    /// (ADR-11276 §9.179).
    // Cost: O(m) for the name test, m = `Cool`'s numeric names, then O(d) for
    // the MRO of an instance with a `Numeric`, plus the two calls.
    pub(crate) fn cool_instance_number_via_numeric(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        if !crate::value::cool_numeric_method(method)
            || !self.has_user_method(class_name.as_str(), "Numeric")
            || self.has_user_method_including_role(class_name.as_str(), method)
            || !self
                .types
                .class_mro(class_name.as_str())
                .contains(&crate::sym!("Cool"))
        {
            return None;
        }
        let number =
            match self.try_compiled_method_or_interpret(target.clone(), "Numeric", Vec::new()) {
                Ok(number) => number,
                Err(err) => return Some(Err(err)),
            };
        if number == *target {
            return None;
        }
        Some(self.try_compiled_method_or_interpret(number, method, args.to_vec()))
    }

    /// `Cool.fmt` with the default format: `sprintf('%s', self)` of a `Cool` type
    /// object, which stringifies to `""` with the uninitialized-value warning
    /// (`Str.fmt` and `Int.fmt` are `""`). A call with a format already
    /// reaches the method table, which formats the type object the same way.
    // Cost: O(1), a name test and the type-object probe.
    pub(crate) fn cool_type_object_default_fmt(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if method != "fmt" || !args.is_empty() {
            return None;
        }
        let type_name = cool_type_object(target)?;
        Some(
            self.warn_type_object_string_context(&type_name, false)
                .map(|_| Value::str(String::new())),
        )
    }

    /// What `method`, one of [`STR_UNDEFINED_STRINGIFIES`], answers for the
    /// type object of `shown`, a `Str`: that of `""`, with a warning.
    // Cost: O(1) plus the warning.
    fn stringified_type_object(
        &mut self,
        shown: &str,
        method: &str,
    ) -> Result<Value, RuntimeError> {
        self.warn_type_object_string_context(shown, false)?;
        Ok(if matches!(method, "chars" | "codes") {
            Value::int(0)
        } else {
            Value::str(String::new())
        })
    }

    /// [`Self::stringified_type_object`] for the subset `subset` of `Str`, which
    /// the warning names. `None` for any other type or call.
    // Cost: O(d), d = subsets between `subset` and its base type.
    pub(crate) fn stringified_subset(
        &mut self,
        subset: &str,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let stringifies = args.is_empty()
            && STR_UNDEFINED_STRINGIFIES.contains(&method)
            && self.types.resolve_subset_base_type(subset) == "Str";
        stringifies.then(|| self.stringified_type_object(subset, method))
    }

    /// Answer a `Cool` string method called on a builtin `Cool` type object,
    /// or `None` when the call is not gated (see the module docs).
    // Cost: O(|method|), a scan of two short constant tables.
    pub(crate) fn cool_type_object_string_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !DEFINITE_ONLY.contains(&method) {
            return None;
        }
        if let ValueView::Package(name) = target.view()
            && matches!(
                name.as_str(),
                "IntStr" | "NumStr" | "RatStr" | "ComplexStr"
            )
        {
            return Some(Err(allomorph_refusal(name.as_str(), method)));
        }
        let type_name = cool_type_object(target)?;
        if let Some(refusal) =
            super::type_object_refusal::core_arity_refusal(&type_name, method, args)
        {
            return Some(Err(refusal));
        }
        if type_name == "Str" && STR_UNDEFINED_STRINGIFIES.contains(&method) {
            return Some(self.stringified_type_object(&type_name, method));
        }
        let profile = self.format_call_arg_profile(args);
        Some(Err(
            super::methods_signature_errors::make_multi_no_match_error_detailed(
                method,
                &type_name,
                false,
                &profile,
                &[],
            ),
        ))
    }
}
