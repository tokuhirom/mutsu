//! The `X::*` compile errors that both the parser and the runtime raise,
//! spelled out once (ADR-21905 D4).
//!
//! A class whose attributes and message a parse-time check and a run-time
//! check must agree on is described here; the runtime's `RuntimeError`
//! constructor of the same name builds its exception from this description, so
//! the two cannot drift apart.

use super::compile_error::{CompileError, ErrAttr, ErrAttrs};
use crate::symbol::Symbol;

/// The `message` text an exception of `class_name` stores for `text`: rakudo's
/// `X::Undeclared::Symbols` message ends in a newline.
// Cost: O(n), n = length of `text`.
pub fn exception_message_text(class_name: &str, text: &str) -> String {
    if class_name == "X::Undeclared::Symbols" && !text.ends_with('\n') {
        format!("{text}\n")
    } else {
        text.to_string()
    }
}

/// What a program that uses the trait `kind NAME` has to `use` for it.
// Cost: O(1).
fn forgotten_import(kind: &str, name: &str) -> Option<&'static str> {
    match (kind, name) {
        ("is", "cached") => Some("experimental :cached"),
        (
            "is",
            "cpp-const" | "cpp-ref" | "encoded" | "mangled" | "native" | "nativeconv" | "symbol",
        ) => Some("NativeCall"),
        ("is", "test-assertion") => Some("Test"),
        ("will", "complain") => Some("experimental :will-complain"),
        _ => None,
    }
}

/// The lines rakudo lists under "expecting any of" for the unknown trait
/// `kind NAME` of `declaring`; a variable's error has none.
// Cost: O(1).
fn expected_traits(kind: &str, name: &str, declaring: &str) -> &'static [&'static str] {
    const ROUTINE: &[&str] = &[
        "rw raw default DEPRECATED inlinable onlystar export leading_docs",
        "trailing_docs revision-gated implementation-detail hidden-from-backtrace",
        "hidden-from-USAGE pure nodal equiv tighter looser assoc",
        "",
        "or did you forget to 'use NativeCall'?",
    ];
    match (kind, declaring) {
        ("will", "an attribute") => &["lazy"],
        ("is", "an attribute") => &[
            "rw",
            "readonly",
            "box_target",
            "leading_docs",
            "trailing_docs",
        ],
        ("is", "a parameter") => &[
            "rw",
            "readonly",
            "copy",
            "raw",
            "required",
            "item",
            "leading_docs",
            "trailing_docs",
        ],
        ("is", "sub" | "method" | "submethod" | "regex") if name == "native" => ROUTINE,
        ("is", "sub" | "method" | "submethod" | "regex") => &ROUTINE[..3],
        _ => &[],
    }
}

impl CompileError {
    /// An exception of `class_name` whose `message` attribute is `text`
    /// (normalized by [`exception_message_text`]).
    // Cost: O(n), n = attributes.
    fn typed(class_name: &str, mut attrs: ErrAttrs, text: String) -> Self {
        attrs.insert(
            "message",
            ErrAttr::str(exception_message_text(class_name, &text)),
        );
        CompileError::make_instance(Symbol::intern(class_name), attrs)
    }

    /// The `message` attribute, or the class name when it has none.
    // Cost: O(n), n = attributes.
    pub fn message(&self) -> String {
        self.attr_str("message")
            .map_or_else(|| self.class_name().to_string(), str::to_string)
    }

    /// An exception of `class_name` carrying only a message.
    // Cost: O(n), n = length of `message`.
    pub fn typed_msg(class_name: &str, message: impl Into<String>) -> Self {
        CompileError::typed(class_name, ErrAttrs::new(), message.into())
    }

    /// `X::CompUnit::UnsatisfiedDependency`: no repository provides `module`.
    // Cost: O(n), n = length of `module`.
    pub fn unsatisfied_dependency(module: &str) -> Self {
        let msg = format!("Could not find {module} in:\n    (module repositories)");
        let mut attrs = ErrAttrs::new();
        attrs.insert("specification", ErrAttr::str_from(module));
        CompileError::typed("X::CompUnit::UnsatisfiedDependency", attrs, msg)
    }

    /// `X::Undeclared::Symbols` for a type used before its declaration, with
    /// the `post_types` hash `{ name => [line] }` rakudo's `.post_types` has.
    // Cost: O(n), n = length of `name` and `message`.
    pub fn post_declared_type_symbols(name: &str, message: String) -> Self {
        let mut attrs = ErrAttrs::new();
        attrs.insert("message", ErrAttr::str(message.clone()));
        attrs.insert("symbol", ErrAttr::str_from(name));
        attrs.insert(
            "post_types",
            ErrAttr::Hash(vec![(
                name.to_string(),
                ErrAttr::array(vec![ErrAttr::Lit(crate::ast::Literal::int(1))]),
            )]),
        );
        CompileError::typed("X::Undeclared::Symbols", attrs, message)
    }

    /// `X::Undeclared::Symbols` for a bareword routine nothing declares, with
    /// no suggestions.
    // Cost: O(n), n = length of `name` and `message`.
    pub fn undeclared_routine_symbols(name: &str, message: String) -> Self {
        let mut attrs = ErrAttrs::new();
        attrs.insert("message", ErrAttr::str(message.clone()));
        attrs.insert("symbol", ErrAttr::str_from(name));
        attrs.insert(
            "routine_suggestion",
            ErrAttr::Hash(vec![(name.to_string(), ErrAttr::array(Vec::new()))]),
        );
        attrs.insert("suggestions", ErrAttr::array(Vec::new()));
        CompileError::typed("X::Undeclared::Symbols", attrs, message)
    }

    /// `X::Obsolete`: obsolete (Perl 5) syntax, naming the construct and its
    /// Raku spelling in `.old` / `.replacement`.
    // Cost: O(n), n = length of the two spellings.
    pub fn obsolete(old: &str, replacement: &str) -> Self {
        let msg = crate::word_wrap::naive_word_wrap(
            &format!("Unsupported use of {old}. In Raku please use: {replacement}."),
            72,
        );
        let mut attrs = ErrAttrs::new();
        attrs.insert("old", ErrAttr::str_from(old));
        attrs.insert("replacement", ErrAttr::str_from(replacement));
        CompileError::typed("X::Obsolete", attrs, msg)
    }

    /// `X::Obsolete` for a Perl 5 dereference block (`${$x}`, `@{$x}`, `%{$x}`).
    ///
    /// rakudo names the *written* construct rather than a placeholder, and
    /// offers both Raku spellings — the hard ref and the symbolic ref — so
    /// `.old`/`.replacement` (which roast matches on) read e.g.
    /// `${$scalar}` / `$($scalar) for hard ref or $::($scalar) for symbolic ref`.
    ///
    /// A name alone (`${name}`) is Perl's way to end the name, which `$name` or,
    /// in a string, `{$name}` does; captures count from 0 instead of 1.
    // Cost: O(n), n = length of `inner`.
    pub fn obsolete_p5_deref(sigil: char, inner: &str, in_string: bool) -> Self {
        let old = format!("{sigil}{{{inner}}}");
        if inner.is_empty() || inner.contains(|c: char| !c.is_alphanumeric() && c != '_') {
            return CompileError::obsolete(
                &old,
                &format!("{sigil}({inner}) for hard ref or {sigil}::({inner}) for symbolic ref"),
            );
        }
        let name = match inner.parse::<u64>() {
            Ok(number) if number > 0 => (number - 1).to_string(),
            _ => inner.to_string(),
        };
        let replacement = match in_string {
            true => format!("{{{sigil}{name}}}"),
            false => format!("{sigil}{name}"),
        };
        CompileError::obsolete(&old, &replacement)
    }

    /// `X::Comp::Trait::Unknown`: an unknown `is` trait on a variable or
    /// constant.
    // Cost: O(n), n = length of `trait_name`.
    pub fn unknown_variable_trait(trait_name: &str) -> Self {
        Self::unknown_trait("is", trait_name, " variable")
    }

    /// The same for a parameter of a declared signature.
    // Cost: O(n), n = length of `trait_name`.
    pub fn unknown_parameter_trait(trait_name: &str) -> Self {
        Self::unknown_trait("is", trait_name, "a parameter")
    }

    /// `X::Comp::Trait::Unknown` for the trait `kind NAME` of `declaring`
    /// ("sub", "an attribute"), with the traits rakudo's setting takes there.
    // Cost: O(n), n = length of the names.
    pub fn unknown_trait(kind: &str, name: &str, declaring: &str) -> Self {
        let mut msg =
            format!("Can't use unknown trait '{kind}' -> '{name}' in {declaring} declaration.");
        if let Some(import) = forgotten_import(kind, name) {
            msg.push_str(&format!("\nDid you forget 'use {import}'?"));
        }
        let mut attrs = ErrAttrs::new();
        attrs.insert("type", ErrAttr::str_from(kind));
        attrs.insert("subtype", ErrAttr::str_from(name));
        attrs.insert("declaring", ErrAttr::str_from(declaring));
        let expected = expected_traits(kind, name, declaring).iter();
        let expected = expected.map(|one| ErrAttr::str_from(one)).collect();
        attrs.insert("highexpect", ErrAttr::array(expected));
        CompileError::typed("X::Comp::Trait::Unknown", attrs, msg)
    }

    /// The message and the attributes of the `X::Comp::Trait::Invalid` for
    /// `is item` on `param`, a parameter without an `@` or `%`.
    // Cost: O(n), n = length of the name.
    pub fn item_trait_attrs(param: &str) -> (String, ErrAttrs) {
        let reason = "only '@' or '%' sigiled parameters can be constrained to itemized arguments";
        let message = format!("Cannot use 'is item' on parameter '{param}' because:\n    {reason}");
        let mut attrs = ErrAttrs::new();
        for (key, value) in [
            ("message", message.as_str()),
            ("type", "is"),
            ("subtype", "item"),
            ("declaring", "parameter"),
            ("name", param),
            ("reason", reason),
        ] {
            attrs.insert(key, ErrAttr::str(value.to_string()));
        }
        (message, attrs)
    }

    /// The same error, for an element of a declarator's list.
    // Cost: O(n), n = length of the name.
    pub fn item_trait_on_scalar(param: &str) -> Self {
        let (message, attrs) = Self::item_trait_attrs(param);
        CompileError::typed("X::Comp::Trait::Invalid", attrs, message)
    }

    /// `X::Syntax::WithoutElse`: `without` followed by an `else`-family keyword.
    // Cost: O(1).
    pub fn without_else(keyword: &str) -> Self {
        let msg = format!("\"without\" does not take \"{keyword}\", please rewrite using \"with\"");
        let mut attrs = ErrAttrs::new();
        attrs.insert("keyword", ErrAttr::str_from(keyword));
        CompileError::typed("X::Syntax::WithoutElse", attrs, msg)
    }

    /// `X::Syntax::UnlessElse`: `unless` followed by an `else`-family keyword.
    /// roast matches the `keyword` attribute (`S04-statements/unless.t`).
    // Cost: O(1).
    pub fn unless_else(keyword: &str) -> Self {
        let msg = format!("\"unless\" does not take \"{keyword}\", please rewrite using \"if\"");
        let mut attrs = ErrAttrs::new();
        attrs.insert("keyword", ErrAttr::str_from(keyword));
        CompileError::typed("X::Syntax::UnlessElse", attrs, msg)
    }

    /// `X::Syntax::DuplicatedPrefix`: a run of the same prefix character where
    /// a term was expected (`~~1`, `^^5`). rakudo reports the run in
    /// `prefixes`, which `roast/S03-operators/misc.t` matches on, and suggests
    /// the spaced spelling in a second line.
    // Cost: O(n), n = length of `prefixes`.
    pub fn duplicated_prefix(prefixes: &str) -> Self {
        let single = prefixes
            .chars()
            .next()
            .map(String::from)
            .unwrap_or_default();
        let msg = format!(
            "Expected a term, but found either infix {prefixes} or redundant prefix {single}\n  \
             (to suppress this message, please use a space like {single} {single})"
        );
        let mut attrs = ErrAttrs::new();
        attrs.insert("prefixes", ErrAttr::str_from(prefixes));
        CompileError::typed("X::Syntax::DuplicatedPrefix", attrs, msg)
    }

    /// `X::Comp::Trait::Scope`: a trait applied under a scope that does not
    /// take it.
    ///
    /// `type`/`subtype` split the trait (`is` / `export`), `declaring` names
    /// what carries it, `scope` the declarator used, and `supported` the list
    /// of declarators that would have worked — all four are matched by
    /// `roast/S11-modules/import.t`.
    // Cost: O(n), n = number of supported scopes.
    pub fn trait_scope(
        trait_type: &str,
        subtype: &str,
        declaring: &str,
        scope: &str,
        supported: &[&str],
    ) -> Self {
        let supported_list = supported.join(", ");
        let msg = format!(
            "Can't apply trait '{trait_type} {subtype}' on a {scope} scoped {declaring}. \
             Only {supported_list} scoped {declaring}s are supported."
        );
        let mut attrs = ErrAttrs::new();
        attrs.insert("type", ErrAttr::str_from(trait_type));
        attrs.insert("subtype", ErrAttr::str_from(subtype));
        attrs.insert("declaring", ErrAttr::str_from(declaring));
        attrs.insert("scope", ErrAttr::str_from(scope));
        attrs.insert(
            "supported",
            ErrAttr::array(supported.iter().map(|s| ErrAttr::str_from(s)).collect()),
        );
        CompileError::typed("X::Comp::Trait::Scope", attrs, msg)
    }

    /// `X::Placeholder::Mainline` (`kind == "mainline"`) or
    /// `X::Placeholder::Block`: a placeholder variable used where no
    /// signature-capable block can capture it.
    // Cost: O(n), n = length of `placeholder`.
    pub fn placeholder_scope(kind: &str, placeholder: &str) -> Self {
        let (type_name, message) = if kind == "mainline" {
            (
                "X::Placeholder::Mainline",
                format!(
                    "Cannot use placeholder parameter {} outside of a sub or block",
                    placeholder
                ),
            )
        } else {
            (
                "X::Placeholder::Block",
                format!(
                    "Placeholder variable '{}' may not be used here because the \
                     surrounding block does not take a signature.",
                    placeholder
                ),
            )
        };
        let mut attrs = ErrAttrs::new();
        attrs.insert("message", ErrAttr::str(message));
        attrs.insert("placeholder", ErrAttr::str_from(placeholder));
        CompileError::make_instance(Symbol::intern(type_name), attrs)
    }

    /// `X::Syntax::Number::RadixOutOfRange`: a `:N<...>` radix outside 2..36.
    // Cost: O(1).
    pub fn radix_out_of_range(radix: i64) -> Self {
        let msg = format!("Radix {radix} out of range (allowed: 2..36)");
        let mut attrs = ErrAttrs::new();
        attrs.insert("radix", ErrAttr::int(radix));
        CompileError::typed("X::Syntax::Number::RadixOutOfRange", attrs, msg)
    }
}

/// The message of `X::Syntax::Heredoc::AmbiguousName` / `::HiddenName` for
/// the heredoc body name `symbol`; `None` for any other class.
// Cost: O(n), n = length of the message.
pub fn heredoc_name_message(class_name: &str, symbol: &str) -> Option<String> {
    let text = match class_name {
        "X::Syntax::Heredoc::AmbiguousName" => format!(
            "Name '{symbol}' in a heredoc body is ambiguous: it means one declaration where the \
             heredoc starts and another where its body is written"
        ),
        "X::Syntax::Heredoc::HiddenName" => format!(
            "Name '{symbol}' in a heredoc body is declared only inside a block that closes on the \
             heredoc's line, before the body. Move the closing brace of the block after the \
             body to use it"
        ),
        _ => return None,
    };
    Some(crate::word_wrap::naive_word_wrap(&text, 72))
}

/// The message of `X::Syntax::Regex::SolitaryModifier` for `modifiers`, joined
/// with blanks.
// Cost: O(n), n = length of the message.
pub fn solitary_modifier_message(modifiers: &str, plural: bool, branch: bool) -> String {
    let (s, does, itself, it) = if plural {
        ("s", "do", "themselves", "them")
    } else {
        ("", "does", "itself", "it")
    };
    let rest = if branch {
        format!(
            ", so this branch would match the empty string. To apply {it} to every branch, put \
             the branches in a group: {modifiers} [ ... ]"
        )
    } else {
        ".".to_string()
    };
    let text = format!(
        "Null regex not allowed. The regex modifier{s} {modifiers} {does} not match anything by \
         {itself}{rest}"
    );
    crate::word_wrap::naive_word_wrap(&text, 72)
}
