//! The RakuAST node of a literal value the frontend cannot spell by itself
//! (ADR-21905 D5): a rational or complex number, a version, a regex, a
//! signature, an allomorph, an object. The frontend asks through
//! `model_hooks::view_value_literal`.

use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::view::{
    empty_val_quote, leaf_field, name_from_identifier, node_field, quoted_string,
    regex_declaration_with_body, regex_node, signature, simple_type_node, unsupported, word_quote,
};
use crate::rakuast::{Item, RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::regex_tree::RegexTree;
use crate::scope::NameScope;
use crate::value::{ItemValueExt, LiteralValueExt, RuntimeError, Value, ValueView};

/// [`crate::rakuast::model_hooks::ModelHooks::view_value_literal`].
// Cost: as [`view_value`].
pub fn view_literal(
    names: &NameScope,
    lit: &crate::ast::Literal,
) -> Result<RakuAstNode, ParseFailure> {
    view_value(names, &lit.to_value())
}

fn view_value(names: &NameScope, v: &Value) -> Result<RakuAstNode, ParseFailure> {
    // `Nil` is a type object written as a bareword, not a literal value: raku
    // renders it `Type::Simple.new(Name.from-identifier("Nil"))`, exactly like
    // `Int`. mutsu's parser resolves the bareword to the value eagerly, so the
    // check has to come before the `view_node()` match — `Nil`'s view is not a
    // variant this function would otherwise recognize.
    if v.is_nil() {
        return Ok(simple_type_node("Nil"));
    }
    match v.view() {
        ValueView::Int(_) | ValueView::BigInt(_) => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::IntLiteral,
            fields: vec![leaf_field(None, Item::from_value(v))],
        }),
        ValueView::Rat(..) | ValueView::FatRat(..) | ValueView::BigRat(..) => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::RatLiteral,
            fields: vec![leaf_field(None, Item::from_value(v))],
        }),
        ValueView::Num(_) => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::NumLiteral,
            fields: vec![leaf_field(None, Item::from_value(v))],
        }),
        ValueView::Str(_) => Ok(quoted_string(Item::from_value(v))),
        // A type the parser resolved to its type object (`Any`) is the same
        // `Type::Simple` an unresolved bareword type (`Int`) renders as.
        ValueView::Package(name) => {
            crate::rakuast::type_call::package_literal(names, name.as_str())
        }
        // The parser folds the term `Empty` to the empty Slip it denotes;
        // raku keeps the name.
        ValueView::Slip(items) if items.is_empty() => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::TermName,
            fields: vec![node_field(None, name_from_identifier("Empty"))],
        }),
        // `True`/`False` are enum values: `Term::Enum.from-identifier('True')`.
        ValueView::Bool(b) => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::TermEnum,
            fields: vec![leaf_field(
                None,
                Item::str(if b { "True" } else { "False" }.to_string()),
            )],
        }),
        // `2i` / `3.5i`: the parser folds the imaginary literal to the
        // Complex value; rakudo keeps the number under a `Postfix("i")`.
        ValueView::Complex(re, im)
            if re == 0.0
                && !re.is_sign_negative()
                && im.is_finite()
                && im >= 0.0
                && !im.is_sign_negative() =>
        {
            crate::rakuast::imaginary_literal::from_value(im)
        }
        // `<1+2i>`: a complex number written whole.
        ValueView::Complex(..) => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::ComplexLiteral,
            fields: vec![leaf_field(None, Item::from_value(v))],
        }),
        // `q:nfc'…'` and its siblings: see `nf_quote`.
        ValueView::Uni(uni) => uni_node(uni),
        // `v6.d`, `v1.2.3+`.
        ValueView::Version { .. } => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::VersionLiteral,
            fields: vec![leaf_field(None, Item::from_value(v))],
        }),
        ValueView::Mixin(..) if is_empty_allomorph(v) => Ok(empty_val_quote()),
        ValueView::Mixin(..) => match allomorph_word(v) {
            Some(word) => Ok(word_quote(word)),
            None => Err(unsupported("mixin literal")),
        },
        // `:(Int $x)`: the parser folds a signature literal to a `Signature`
        // value, which keeps the declared parameters it was built from;
        // rakudo wraps them in a `FakeSignature`.
        ValueView::Instance { class_name, .. } if class_name == crate::sym!("Signature") => {
            signature_literal(names, v)
        }
        // The parser defers a Perl 5 construct's `X::Obsolete` into the unit as
        // `die(<instance>)`; rakudo throws it while compiling, so it is the
        // unit's compile error, not a conversion gap.
        ValueView::Instance { class_name, .. } if class_name == crate::sym!("X::Obsolete") => {
            Err(RuntimeError::from_exception_value(v.clone()).into())
        }
        // `regex { }` / `token { }` / `rule { }` as a term: the parser keeps
        // the declarator's tree on the value.
        ValueView::Regex(_) => match v.regex_source_tree() {
            Some(tree) if tree.declaration_kind.is_some() => anon_regex_declaration(names, v, tree),
            _ if super::begin_left::is_left_regex(v) => super::object_literal::view_node(v),
            _ => Err(unsupported("literal Regex without a declarator tree")),
        },
        // `∅`
        ValueView::Set(set, false) if set.iter().next().is_none() => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::TermEmptySet,
            fields: Vec::new(),
        }),
        _ => super::object_literal::view_node(v),
    }
}

/// An anonymous `regex`/`token`/`rule` term: the named declaration's node
/// without its `name`.
// Cost: O(n), n = size of the regex tree and signature.
fn anon_regex_declaration(
    names: &NameScope,
    v: &Value,
    tree: &RegexTree,
) -> Result<RakuAstNode, ParseFailure> {
    use crate::regex_tree::RegexDeclKind;
    let class = match tree.declaration_kind {
        Some(RegexDeclKind::Token) => RakuAstClass::TokenDeclaration,
        Some(RegexDeclKind::Rule) => RakuAstClass::RuleDeclaration,
        _ => RakuAstClass::RegexDeclaration,
    };
    let params = v
        .regex_signature()
        .map(|p| (*p).clone())
        .unwrap_or_default();
    let mut declaration = regex_declaration_with_body(
        names,
        class,
        None,
        (None, None),
        &params,
        regex_node(names, &tree.body)?,
        Vec::new(),
    )?;
    crate::rakuast::regex_declaration::retain_value_source(&mut declaration, &Item::from_value(v));
    Ok(declaration)
}

/// `FakeSignature.new(Signature(parameters => (...)[, returns => Type]))` for a
/// `:(...)` literal. A signature without its declared parameters (the permissive
/// fallback parse) stays the boundary.
// Cost: O(n), n = size of the parameter list.
fn signature_literal(names: &NameScope, v: &Value) -> Result<RakuAstNode, ParseFailure> {
    let info = crate::value::signature::extract_sig_info(v)
        .ok_or_else(|| unsupported("signature literal"))?;
    let Some(defs) = info.param_defs.as_deref() else {
        return Err(unsupported("signature literal without declared parameters"));
    };
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::FakeSignature,
        fields: vec![node_field(
            None,
            signature(names, defs, false, info.return_type.as_deref())?,
        )],
    })
}

/// The word of an allomorph literal (`<42>` is `IntStr` 42 spelled "42"), or
/// `None` for any other mixin. Only a word `parser::angle_words_expr` reads
/// back as this one allomorph qualifies: one without whitespace or a
/// quote-word escape, and not the bracket content of a numeric literal term
/// (`<1/2>` is a `Rat`, not a `RatStr`).
// Cost: O(k), k = length of the word.
fn allomorph_word(v: &Value) -> Option<&str> {
    let ValueView::Mixin(inner, overrides) = v.view() else {
        return None;
    };
    let overrides = overrides.overrides();
    if overrides.len() != 1 {
        return None;
    }
    let word = overrides.get("Str")?.as_str()?;
    let numeric = matches!(
        inner.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
            | ValueView::Num(_)
            | ValueView::Complex(..)
    );
    let plain = !word.is_empty()
        && !word
            .chars()
            .any(|c| c.is_whitespace() || matches!(c, '\\' | '<' | '>' | '#'));
    (numeric && plain && !crate::parser::angle_word_is_numeric_literal(word)).then_some(word)
}

/// [`crate::rakuast::model_hooks::ModelHooks::literal_carried`].
// Cost: O(1) (a regex: O(n), n = its nodes).
pub fn literal_carried(lit: &crate::ast::Literal) -> bool {
    let v = lit.to_value();
    {
        match v.view() {
            // The regex a `token`/`rule`/`regex` declaration holds: carried when it has
            // no code, whose copy would keep the spelled parse's annotations.
            ValueView::Regex(_) => {
                v.regex_source_tree()
                        .is_some_and(|tree| tree.declaration_kind.is_some())
                        // A regex a parse-time `BEGIN` left is the object itself
                        // (#20558).
                        || crate::rakuast_model::begin_left::is_left_regex(&(v))
            }
            ValueView::RegexWithAdverbs(_)
                if crate::rakuast_model::begin_left::is_left_regex(&(v)) =>
            {
                true
            }
            // The live stand-in a declaration adopts (ADR-19903) is the object
            // itself, not a parsed routine to read back; so is a routine a
            // parse-time `BEGIN` left (ADR-20166).
            ValueView::Sub(_) => {
                crate::rakuast_model::minted::is_minted(&(v))
                    || crate::rakuast_model::begin_left::is_left(&(v))
            }
            ValueView::RegexWithAdverbs(_) | ValueView::WeakSub(_) | ValueView::Instance { .. } => {
                false
            }
            _ => true,
        }
    }
}

/// A normalized-quote literal as its `QuotedString`.
// Cost: O(n), n = codepoints of the literal.
fn uni_node(uni: &crate::value::UniData) -> Result<RakuAstNode, ParseFailure> {
    let Some(processor) = crate::rakuast::nf_quote::processor(&uni.form) else {
        return Err(crate::rakuast::view::unsupported(&format!(
            "literal {} value",
            uni.form
        )));
    };
    let mut quoted = quoted_string(Item::str(uni.text()));
    quoted.fields.insert(
        0,
        RakuAstField {
            name: Some("processors"),
            value: RakuAstFieldValue::List(vec![Item::str_from(processor)]),
        },
    );
    Ok(quoted)
}

/// Whether `v` is the `IntStr` of the empty string, which only a `:v` quote
/// (`q:v//`) writes: `<>` is an empty list.
// Cost: O(1).
fn is_empty_allomorph(v: &Value) -> bool {
    let ValueView::Mixin(inner, overrides) = v.view() else {
        return false;
    };
    let overrides = overrides.overrides();
    matches!(inner.view(), ValueView::Int(0))
        && overrides.len() == 1
        && overrides.get("Str").and_then(|text| text.as_str()) == Some("")
}
