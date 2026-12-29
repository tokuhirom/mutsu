//! The `.message` of the `X::Syntax` exceptions, for one a program builds
//! itself (`X::Syntax::Missing.new(what => 'block').message`): a thrown one
//! mostly carries the text its throw site made.

use super::exception_message::{attr_str, attr_str_or, defined_attr};
use super::exception_message_core::{capitalized, fill, has_no_slot, type_name};
use crate::value::{AttrMap, Value, ValueView};

/// Each message whose text only fills attributes in: the class below
/// `X::Syntax::`, whether rakudo word-wraps the text, and the text. `{name}`
/// is the attribute `name` (empty when undefined), `{name|text}` the same with
/// a default, and `{{` a brace.
const TEMPLATES: &[(&str, bool, &str)] = &[
    (
        "AddCategorical::TooFewParts",
        false,
        "Not enough symbols provided for categorical of type {category}; needs {needs}",
    ),
    (
        "AddCategorical::TooManyParts",
        false,
        "Too many symbols provided for categorical of type {category}; needs only {needs}",
    ),
    ("Adverb", false, "You can't adverb {what}"),
    (
        "AmbiguousAdverb",
        false,
        "Cannot determine the destination for named argument: {adverb}\nTry placing parentheses around the desired callsite to disambiguate.",
    ),
    (
        "Argument::MOPMacro",
        false,
        "Cannot give arguments to {macro}",
    ),
    (
        "Augment::Adverb",
        false,
        "Cannot put adverbs on a typename when augmenting",
    ),
    (
        "Augment::Illegal",
        false,
        "Cannot augment {package} because it is closed",
    ),
    (
        "Augment::WithoutMonkeyTyping",
        false,
        "augment not allowed without 'use MONKEY-TYPING'",
    ),
    (
        "CannotMeta",
        false,
        "Cannot {meta} {operator} because {dba} operators are {reason}",
    ),
    (
        "Coercer::TooComplex",
        false,
        "Coercer is too complex. Only type objects, with optional type smileys, or empty parentheses, implying 'Any', are supported.",
    ),
    (
        "Comment::Embedded",
        false,
        "Opening bracket required for #` comment",
    ),
    (
        "ConditionalOperator::PrecedenceTooLoose",
        false,
        "Precedence of {operator} is too loose to use inside ?? !!; please parenthesize",
    ),
    (
        "ConditionalOperator::SecondPartGobbled",
        false,
        "Your !! was gobbled by the expression in the middle; please parenthesize",
    ),
    (
        "ConditionalOperator::SecondPartInvalid",
        false,
        "Please use !! rather than {second-part}",
    ),
    ("Confused", false, "{reason|Confused}"),
    (
        "Doc::Declarator::MissingDeclarand",
        false,
        "Missing declarand for {position|trailing} declarator doc",
    ),
    (
        "Extension::Category",
        false,
        "Cannot add tokens of category '{category}'",
    ),
    ("Extension::Null", false, "Null operator is not allowed"),
    (
        "Extension::TooComplex",
        false,
        "Colon pair value '{name}' too complex to use in name",
    ),
    (
        "InfixInTermPosition",
        false,
        "Preceding context expects a term, but found infix {infix} instead.",
    ),
    ("Malformed", false, "Malformed {what}"),
    (
        "Malformed::Elsif",
        false,
        "In Raku, please use \"elsif' instead of \"{what|else if}\"",
    ),
    ("Missing", false, "Missing {what}"),
    ("Name::Null", false, "Name component may not be null"),
    (
        "NegatedPair",
        false,
        "Argument not allowed on negated pair with key '{key}'",
    ),
    (
        "NoSelf",
        false,
        "Variable {variable} used where no 'self' is available",
    ),
    (
        "NonAssociative",
        false,
        "Operators '{left}' and '{right}' are non-associative and require parentheses",
    ),
    (
        "NonListAssociative",
        false,
        "Only identical operators may be list associative; since '{left}' and '{right}' differ, they are non-associative and you need to clarify with parentheses",
    ),
    (
        "Number::IllegalDecimal",
        false,
        "Decimal point must be followed by digit",
    ),
    (
        "Number::RadixOutOfRange",
        false,
        "Radix {radix} out of range (allowed: 2..36)",
    ),
    ("P5", false, "This appears to be Perl code"),
    (
        "ParentAsHash",
        true,
        "Parent class specification is probably missing some whitespace. Found '{type} is {parent}{{ ...', which tries to specify a parent with a '{what}'. You probably meant '{type} is {parent} {{ ...'.",
    ),
    (
        "Perl5Var",
        false,
        "Weird unrecognized variable name: {name}",
    ),
    (
        "Pod::BeginWithDirective",
        false,
        "={for|begin} may not be followed by directive '{directive}'",
    ),
    (
        "Pod::BeginWithoutIdentifier",
        false,
        "=begin must be followed by an identifier; (did you mean \"=begin pod\"?)",
    ),
    (
        "Pod::DeclaratorLeading",
        false,
        "Opening bracket required for #| declarator block",
    ),
    (
        "Pod::DeclaratorTrailing",
        false,
        "Opening bracket required for #= declarator block",
    ),
    (
        "Regex::Adverb",
        false,
        "Adverb {adverb} not allowed on {construct}",
    ),
    (
        "Regex::Alias::LongName",
        false,
        "Can only alias to a short name (without '::')",
    ),
    (
        "Regex::InsignificantWhitespace",
        true,
        "Space is not significant here; please use quotes or :s (:sigspace) modifier (or, to suppress this warning, omit the space, or otherwise change the spacing).",
    ),
    (
        "Regex::MalformedRange",
        false,
        "Malformed Range. If attempting to use variables for end points, wrap the entire range in curly braces.",
    ),
    (
        "Regex::NonQuantifiable",
        false,
        "Can only quantify a construct that produces a match",
    ),
    (
        "Regex::NullRegex",
        true,
        "Null regex not allowed. Please use .comb if you wanted to produce a sequence of characters from a string.",
    ),
    (
        "Regex::SolitaryBacktrackControl",
        false,
        "Backtrack control ':' does not seem to have a preceding atom to control",
    ),
    (
        "Regex::SolitaryQuantifier",
        false,
        "Quantifier quantifies nothing",
    ),
    (
        "Regex::SpacesInBareRange",
        false,
        "Spaces not allowed in bare range.",
    ),
    (
        "Regex::UnrecognizedMetachar",
        false,
        "Unrecognized regex metacharacter {metachar} (must be quoted to match literally)",
    ),
    (
        "Regex::UnrecognizedModifier",
        false,
        "Unrecognized regex modifier :{modifier}",
    ),
    ("Regex::Unterminated", false, "Regex not terminated."),
    ("Reserved", false, "The {reserved} is reserved{instead}"),
    (
        "Self::WithoutObject",
        false,
        "'self' used where no object is available",
    ),
    (
        "Signature::InvocantMarker",
        false,
        "Can only use : as invocant marker in a signature after the first parameter",
    ),
    (
        "Signature::InvocantNotAllowed",
        false,
        "Can only use the : invocant marker in the signature for a method",
    ),
    (
        "Term::MissingInitializer",
        false,
        "Term definition requires an initializer",
    ),
    (
        "Type::Adverb",
        false,
        "Cannot use adverb {adverb} on a type name (only 'ver', 'auth' and 'api' are understood)",
    ),
    (
        "UnlessElse",
        false,
        "\"unless\" does not take \"{keyword}\", please rewrite using \"if\"",
    ),
    (
        "Regex::UnrecognizedBoundary",
        false,
        "Unrecognized regex boundary '<|{boundary}>'. The known boundaries are '<|w>' (word) and '<|c>' (codepoint).",
    ),
    (
        "Variable::BadType",
        true,
        "Class '{type:type|Mu}' is insufficiently type-like to qualify a variable. Did you mean 'class'?",
    ),
    (
        "Variable::ConflictingTypes",
        false,
        "{inner:type} not allowed here; variable list already declared with type {outer:type}",
    ),
    (
        "Variable::IndirectDeclaration",
        false,
        "Cannot declare a variable by indirect name (use a hash instead?)",
    ),
    (
        "Variable::Initializer",
        false,
        "Cannot use variable {name|<anon>} in declaration to initialize itself",
    ),
    ("Variable::Match", false, "Cannot declare a match variable"),
    (
        "Variable::Numeric",
        false,
        "Cannot declare a numeric {what|variable}",
    ),
    (
        "Variable::Twigil",
        false,
        "Cannot use a '{twigil}' twigil on a '{scope} {name}' {what|variable}{additional}.",
    ),
    (
        "Variable::SignatureAssignment",
        false,
        "Cannot use assignment when declaring a variable via signature binding.\n    Did you mean to use binding?  If so, use `:=` instead of `=`.\n    Or did you mean to use list assignment?  If so, don't use `:(...)`\n      (the signature literal syntax) on the left-hand side.",
    ),
    (
        "Variable::SignatureWithoutInitializer",
        false,
        "Variable declaration using a signature literal requires an initializer.\n    Did you mean to declare a list of variables with `(...)` instead of\n    a signature literal with `:(...)`?",
    ),
    (
        "WithoutElse",
        false,
        "\"without\" does not take \"{keyword}\", please rewrite using \"with\"",
    ),
];

/// Whether [`TEMPLATES`] holds a text for `class_name` that names no attribute.
// Cost: O(t + n), t = the templates, n = length of the text.
pub(super) fn is_fixed_text(class_name: &str) -> bool {
    class_name.strip_prefix("X::Syntax::").is_some_and(|class| {
        TEMPLATES
            .iter()
            .any(|(name, _, template)| *name == class && has_no_slot(template))
    })
}

/// The message of an `X::Syntax::...` exception, or `None` for a class with
/// no text of its own here.
// Cost: O(t + n), t = the templates, n = length of the message.
pub(super) fn syntax_message(class_name: &str, attrs: &AttrMap) -> Option<String> {
    let class = class_name.strip_prefix("X::Syntax::")?;
    if let Some((_, wrap, template)) = TEMPLATES.iter().find(|(name, ..)| *name == class) {
        let text = fill(template, attrs);
        return Some(if *wrap { wrapped(&text) } else { text });
    }
    Some(match class {
        "BlockGobbled" => match attr_str(attrs, "what").as_str() {
            "" => "Expression needs parens to avoid gobbling block".to_string(),
            what => format!("Function '{what}' needs parens to avoid gobbling block"),
        },
        "DuplicatedPrefix" => {
            let prefixes = attr_str(attrs, "prefixes");
            let prefix: String = prefixes.chars().take(1).collect();
            format!(
                "Expected a term, but found either infix {prefixes} or redundant prefix {prefix}\n  \
                 (to suppress this message, please use a space like {prefix} {prefix})"
            )
        }
        "Extension::SpecialForm" => {
            let mut text = fill(
                "Cannot override {category} operator '{opname}', as it is a special form handled \
                 directly by the compiler",
                attrs,
            );
            if let Some(hint) = defined_attr(attrs, "hint") {
                text.push('\n');
                text.push_str(&hint.to_string_value());
            }
            text
        }
        "KeywordAsFunction" => {
            let word = attr_str(attrs, "word");
            let place = if defined_attr(attrs, "needparens").is_some_and(Value::truthy) {
                "around the"
            } else {
                "instead of"
            };
            wrapped(&format!(
                "The word '{word}' is interpreted as a '{word}()' function call. Please use \
                 whitespace {place} parentheses."
            ))
        }
        "Pod::BeginWithoutEnd" => {
            let kind = attr_str(attrs, "type");
            match attr_str(attrs, "instead").as_str() {
                "" => format!(
                    "'=begin' not terminated by matching '{}=end {kind}'",
                    attr_str(attrs, "spaces")
                ),
                instead => format!(
                    "Expected \"=end {kind}\" to terminate \"=begin {kind}\"; found \"=end \
                     {instead}\" instead."
                ),
            }
        }
        "Regex::SolitaryModifier" => {
            let modifiers = super::exception_message_core::attr_strings(attrs, "modifiers");
            crate::ast::compile_error_typed::solitary_modifier_message(
                &modifiers.join(" "),
                modifiers.len() > 1,
                attrs.get("branch").is_some_and(|branch| branch.truthy()),
            )
        }
        "Regex::QuantifierValue" => {
            let set = |name| defined_attr(attrs, name).is_some_and(Value::truthy);
            let text = if set("inf") {
                "Minimum quantity to match for quantifier cannot be Inf. Did you mean to use + or \
                 * quantifiers instead of **?"
            } else if set("non-numeric") {
                "Cannot use non-Numeric or NaN value as quantifier"
            } else if set("non-numeric-range") {
                "Cannot use Range with non-Numeric or NaN end points as quantifier"
            } else if set("empty-range") {
                "Cannot use empty Range as quantifier"
            } else {
                "Invalid quantifier value"
            };
            text.to_string()
        }
        "Number::LiteralType" => literal_type_message(attrs),
        "Regex::Unspace" => {
            let text = attr_str(attrs, "char");
            let code = u32::from(text.chars().next()?);
            wrapped(&format!(
                "No unspace allowed in regex; if you meant to match the literal character, please \
                 enclose in single quotes ('{text}') or use a backslashed form like \\x{code:x}."
            ))
        }
        "Variable::MissingInitializer" => {
            let implicit = match attr_str(attrs, "implicit").as_str() {
                "" => String::new(),
                implicit => format!(" (implicit {implicit})"),
            };
            let needs = match defined_attr(attrs, "maybe").is_some_and(Value::truthy) {
                true => "may need",
                false => "needs",
            };
            let what = attr_str(attrs, "what");
            let required = match what.as_str() {
                "attribute" => "marked as required or ",
                _ => "",
            };
            format!(
                "{} definition of type {}{implicit} {needs} to be {required}given an initializer",
                capitalized(&what),
                attr_str(attrs, "type")
            )
        }
        // `$.a` in a submethod: the attribute itself is `$!a`.
        "VirtualCall" => {
            let call = attr_str(attrs, "call");
            let attribute = call.replacen('.', "!", 1);
            format!(
                "Virtual method call {call} may not be used on partially constructed object (maybe \
                 you mean {attribute} for direct attribute access here?)"
            )
        }
        _ => return None,
    })
}

/// `X::Syntax::Number::LiteralType`: `value` cannot go into the variable
/// `varname` of type `vartype`.
// Cost: O(n), n = length of the message.
fn literal_type_message(attrs: &AttrMap) -> String {
    let value = attrs.get("value").cloned().unwrap_or(Value::NIL);
    let raku = crate::value::raku_repr::raku_value(&value);
    let vartype = attrs.get("vartype").map(type_name).unwrap_or_default();
    let (native, boxed) = match vartype.as_str() {
        "num" => (true, "Num"),
        "int" => (true, "Int"),
        "str" => (true, "Str"),
        other => (false, other),
    };
    let native = native || defined_attr(attrs, "native").is_some_and(Value::truthy);
    let shown = match native {
        true => boxed.to_lowercase(),
        false => boxed.to_string(),
    };
    let valuetype = attr_str_or(attrs, "valuetype", &type_name(&value));
    let common = common_numeric_type(&valuetype, boxed);
    let suggestion = attr_str_or(attrs, "suggestiontype", common);
    let respelled = match native {
        true => None,
        false => respelled_number(&value, boxed),
    };
    wrapped(&format!(
        "Cannot assign a literal of type {valuetype} ({raku}) to a {}variable ({}) of type \
         {shown}. You can declare the variable to be of type {suggestion}, or try to coerce the \
         value with {raku}.{boxed} or {boxed}({raku}){}.",
        if native { "native " } else { "" },
        attr_str(attrs, "varname"),
        respelled.map_or(String::new(), |text| format!(
            ", or just write the value as {text}"
        )),
    ))
}

/// The type that holds values of both types `a` and `b`.
// Cost: O(1).
fn common_numeric_type<'a>(a: &'a str, b: &str) -> &'a str {
    let real = |name: &str| matches!(name, "Int" | "Num" | "Rat" | "FatRat");
    match () {
        _ if a == b => a,
        _ if real(a) && real(b) => "Real",
        _ if (real(a) || a == "Complex") && (real(b) || b == "Complex") => "Numeric",
        _ => "Cool",
    }
}

/// How a number of type `wanted` with the value of `value` is written, for the
/// types whose spelling the message offers.
// Cost: O(d), d = digits.
fn respelled_number(value: &Value, wanted: &str) -> Option<String> {
    if let (ValueView::Complex(..), "Complex") = (value.view(), wanted) {
        return Some(crate::value::raku_repr::raku_value(value));
    }
    let number = match value.view() {
        ValueView::Complex(re, im) if im == 0.0 => re,
        ValueView::Complex(..) => return None,
        ValueView::Str(text) => text.trim().parse().ok()?,
        _ => value.to_f64(),
    };
    let number = match wanted {
        "Int" if number.is_finite() => Value::int(number as i64),
        "Num" => Value::num(number),
        "Complex" => Value::complex(number, 0.0),
        "Rat" if number.fract() == 0.0 => return Some(format!("{number:.1}")),
        "Rat" => Value::str(number.to_string()),
        _ => return None,
    };
    Some(match number.view() {
        ValueView::Str(text) => text.to_string(),
        _ => crate::value::raku_repr::raku_value(&number),
    })
}

/// Rakudo's `.naive-word-wrapper`.
// Cost: O(n), n = length of `text`.
fn wrapped(text: &str) -> String {
    crate::word_wrap::naive_word_wrap(text, 72)
}
