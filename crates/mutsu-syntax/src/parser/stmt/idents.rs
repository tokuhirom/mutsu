//! Identifier, keyword, and variable-name parsing helpers.
//!
//! Moved out of `stmt/mod.rs` (§7-8 cohesive split). These functions parse
//! Raku identifiers, qualified names, keywords, and variable names. They are
//! re-exported from `mod.rs` at their original visibility so external callers
//! (`stmt::<name>` / `super::<name>`) keep working unchanged.

use super::*;

/// Whether a word ends where `rest` starts: no identifier character follows,
/// nor an apostrophe that joins one (`last'x`, `not'x`).
// Cost: O(1).
pub fn ends_word(rest: &str) -> bool {
    !is_ident_char(rest.as_bytes().first().copied())
        && !rest.starts_with(char::is_alphanumeric)
        && !rest
            .strip_prefix('\'')
            .is_some_and(|r| r.starts_with(crate::parser::helpers::is_raku_identifier_start))
}

/// Try to match a keyword at the start of input, ensuring word boundary.
///
/// This is the single place the parser recognizes a Raku keyword by spelling,
/// which makes it the seam an L10N slang vocabulary hooks: under an active
/// `L10N::XX` vocabulary the localized spelling stands in for `kw` (and, for a
/// keyword the vocabulary *replaces* rather than aliases, the ASCII spelling
/// stops matching). See `stmt::simple::l10n`.
// Cost: O(k), k = length of `kw`.
pub fn keyword<'a>(kw: &str, input: &'a str) -> Option<&'a str> {
    if let Some(decision) = crate::parser::stmt::simple::l10n_match_keyword(kw, input) {
        return decision;
    }
    // The first byte rules most keywords out without a string comparison:
    // this is asked for every statement keyword at every statement start.
    if let Some(&first) = kw.as_bytes().first()
        && input.as_bytes().first() != Some(&first)
    {
        return None;
    }
    if input.starts_with(kw) && ends_word(&input[kw.len()..]) {
        Some(&input[kw.len()..])
    } else {
        None
    }
}

/// True when `input` begins a `unit class`/`unit role`/`unit grammar`
/// declaration (the semicolon, rest-of-unit form), whose following statements
/// must be captured as the type's body. `unit module`/`unit package` are
/// deliberately excluded — their package context is set compiler-side instead.
///
/// A declarator keyword registered by a `use`d module's `EXPORTHOW::DECLARE`
/// block (`monitor`, from the bundled `OO::Monitors`) is a package declarator
/// peer to `class` and counts too: `unit monitor Foo;` must capture the rest of
/// the file as `Foo`'s body exactly like `unit class Foo;` does.
pub fn starts_unit_class_role_grammar(input: &str) -> bool {
    let Some(r) = keyword("unit", input) else {
        return false;
    };
    let Ok((r, _)) = ws1(r) else {
        return false;
    };
    keyword("class", r).is_some()
        || keyword("role", r).is_some()
        || keyword("grammar", r).is_some()
        || super::simple::declare_keyword_names()
            .iter()
            .any(|kw| keyword(kw, r).is_some())
}

/// Parse an identifier (alphanumeric, _, -).
/// Hyphen is only allowed when followed by an alphabetic char (not a digit).
pub fn ident(input: &str) -> PResult<'_, String> {
    let (rest, name) = parse_raku_ident(input)?;
    Ok((rest, normalize_raku_identifier(name)))
}

/// Parse a Raku-style identifier.
/// Allows hyphens and apostrophes between word segments, but only when followed by a letter.
/// e.g. `foo-bar` is valid, `doesn't` is valid, but `foo-3` stops at `foo`.
pub fn parse_raku_ident<'a>(input: &'a str) -> PResult<'a, &'a str> {
    // Check first character: underscore or Unicode alphabetic character.
    let first = input
        .chars()
        .next()
        .ok_or_else(|| PError::expected("identifier"))?;
    if !is_raku_identifier_start(first) {
        return Err(PError::expected("identifier"));
    }
    let mut end = first.len_utf8();
    // Continue consuming identifier characters
    let mut chars = input[end..].chars().peekable();
    while let Some(&c) = chars.peek() {
        if is_raku_identifier_continue(c) {
            end += c.len_utf8();
            chars.next();
        } else if c == '-' || c == '\'' {
            // Hyphen/apostrophe is part of identifier only if followed by a letter
            let mut lookahead = chars.clone();
            lookahead.next(); // skip the hyphen/apostrophe
            if let Some(&next) = lookahead.peek() {
                if is_raku_identifier_start(next) {
                    end += 1; // consume the hyphen/apostrophe
                    chars.next();
                } else {
                    break;
                }
            } else {
                break;
            }
        } else {
            break;
        }
    }
    let end = super::simple::slang_identifier_end(input, end);
    Ok((&input[end..], &input[..end]))
}

/// Parse a qualified identifier (Foo::Bar::Baz).
/// `X::Syntax::Name::Null` — a qualified name with an empty component, e.g.
/// `Foo::::Bar` or `$a::::b`.
pub(super) fn name_null_error() -> PError {
    let msg = "Name component may not be null".to_string();
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Syntax::Name::Null"),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex))
}

pub fn qualified_ident(input: &str) -> PResult<'_, String> {
    let (mut rest, name) = ident(input)?;
    let mut full = name;
    while rest.starts_with("::") {
        let r = &rest[2..];
        // `Foo::::Bar` / `$a::::b` — an empty component between `::` separators
        // is a null name component, which Raku rejects at compile time.
        if r.starts_with("::") {
            return Err(name_null_error());
        }
        // Handle ::<SYMBOL> subscript syntax (e.g., CORE::<&run>)
        if let Some(after_bracket) = r.strip_prefix('<')
            && let Some(end) = after_bracket.find('>')
        {
            let symbol = &after_bracket[..end];
            full.push_str("::");
            full.push_str(symbol);
            rest = &after_bracket[end + 1..];
            continue;
        }
        if let Ok((r2, part)) = ident(r) {
            full.push_str("::");
            full.push_str(&part);
            rest = r2;
        } else {
            return Err(PError::expected_at("identifier after '::'", r));
        }
    }
    Ok((rest, full))
}

/// The variable at the start of `input` that a list of variables or a
/// signature takes though no code can name it: `my ($a, @!)`, `sub f(%/) { }`.
/// Answers what follows it and the name of an anonymous one of its sigil.
// Cost: O(1).
pub fn unnameable_variable(input: &str) -> Option<(&str, &'static str)> {
    let name = match input.as_bytes().first()? {
        b'@' => "__ANON_ARRAY__",
        b'%' => "__ANON_HASH__",
        _ => return None,
    };
    let after = input[1..].strip_prefix(['!', '/'])?;
    (!after.starts_with(is_raku_identifier_start)).then_some((after, name))
}

/// The `@!`, `%/`, `&!`, … at the start of `input`: a variable that a list of
/// variables or a signature declares though no code can name it.
// Cost: O(1).
pub fn error_variable(input: &str) -> Option<&str> {
    let after = input
        .strip_prefix(['@', '%', '&'])?
        .strip_prefix(['!', '/'])?;
    (!after.starts_with(is_raku_identifier_start)).then(|| &input[..2])
}

/// [`var_name`] with the reserved-`$self` rename applied (ADR-0061): a scalar
/// spelled `$self` yields [`crate::env_key_names::LEX_SELF`] instead of the plain key
/// `self`, which belongs to a method's invocant.
///
/// Use this at DECLARATION and ASSIGNMENT sites (`my $self`, `$self = ...`,
/// `constant $self`, `my ($self, $x)`), where the parsed name becomes an env
/// key directly. Do NOT use it for signature parameters: a `ParamDef` keeps its
/// sigil-less `name` for introspection (`.signature.params[0].name` re-adds the
/// sigil), and `ParamDef::storage_name` maps such a `$self` parameter onto the
/// reserved lexical key.
pub fn lexical_var_name(input: &str) -> PResult<'_, String> {
    if let Some(sigil @ ('$' | '@' | '%' | '&')) = input.chars().next()
        && let Some(error) = crate::parser::primary::var::doc_var_error(sigil, &input[1..])
    {
        return Err(error);
    }
    crate::parser::primary::var::refuse_dynamic_in_package(input)?;
    let (rest, name) = var_name(input)?;
    if input.starts_with('$') && name == "self" {
        return Ok((rest, crate::env_key_names::LEX_SELF.to_string()));
    }
    Ok((rest, name))
}

/// Where the symbol of `infix:<...>` ends: the `>` that closes the bracket,
/// past nested `<...>` and characters escaped with a backslash.
// Cost: O(l), l = the symbol's length.
fn operator_symbol_end(after_open: &str) -> Option<usize> {
    let mut depth = 1u32;
    let mut chars = after_open.char_indices();
    while let Some((i, c)) = chars.next() {
        match c {
            '>' => {
                depth -= 1;
                if depth == 0 {
                    return Some(i);
                }
            }
            '<' => depth += 1,
            '\\' => {
                chars.next();
            }
            _ => {}
        }
    }
    None
}

/// Parse a variable name ($x, @arr, %hash) and return just the name part.
pub fn var_name(input: &str) -> PResult<'_, String> {
    if input.starts_with('$')
        || input.starts_with('@')
        || input.starts_with('%')
        || input.starts_with('&')
    {
        let r = &input[1..];
        // Detect Perl 5 special variables before parsing twigils.
        // `-> %!, %! { }`: a parameter may have that name.
        if let Some(sigil) = input.chars().next().filter(|c| *c != '&')
            && !input.starts_with("%!")
            && let Some(err) = crate::parser::primary::var::perl5_var_error(sigil, r)
        {
            return Err(err);
        }
        // Handle twigils
        let (r, twigil) =
            if r.starts_with('*') || r.starts_with('?') || r.starts_with('!') || r.starts_with('^')
            {
                (&r[1..], &r[..1])
            } else {
                (r, "")
            };
        // Handle $_ special. `$_x`, `$__x` and `$_ä` are ordinary identifiers,
        // so only a `_` that is not followed by another identifier character
        // is the topic.
        if input.starts_with('$')
            && r.starts_with('_')
            && !r[1..]
                .chars()
                .next()
                .is_some_and(|c| c.is_alphanumeric() || c == '_')
        {
            return Ok((&r[1..], "_".to_string()));
        }
        // Handle $/ special
        if input.starts_with('$') && r.starts_with('/') {
            return Ok((&r[1..], "/".to_string()));
        }
        // Handle callable operator references: &infix:<...>, &prefix:<...>, ...
        if input.starts_with('&') {
            for op_kind in ["infix", "prefix", "postfix", "term", "circumfix"] {
                if let Some(after_kind) = r.strip_prefix(op_kind)
                    && let Some(after_colon) = after_kind.strip_prefix(':')
                {
                    if let Some(after_open) = after_colon.strip_prefix("<<")
                        && let Some(end) = after_open.find(">>")
                    {
                        let symbol = &after_open[..end];
                        return Ok((&after_open[end + 2..], format!("{op_kind}:<{symbol}>")));
                    }
                    if let Some(after_open) = after_colon.strip_prefix('<')
                        && let Some(end) = operator_symbol_end(after_open)
                    {
                        let symbol =
                            crate::parser::stmt::sub::unescape_operator_symbol(&after_open[..end]);
                        return Ok((&after_open[end + 1..], format!("{op_kind}:<{symbol}>")));
                    }
                }
            }
        }
        // Handle $! as a special variable (not twigil + name)
        if input.starts_with('$') && twigil == "!" {
            // If no identifier follows, this is the $! error variable
            if r.is_empty() || !r.chars().next().is_some_and(is_raku_identifier_start) {
                return Ok((r, "!".to_string()));
            }
        }
        if twigil.is_empty()
            && let Some(after_bracket) = r.strip_prefix("::<")
            && let Some(end) = after_bracket.find('>')
        {
            let symbol = &after_bracket[..end];
            if !symbol.is_empty() {
                return Ok((&after_bracket[end + 1..], format!("::<{symbol}>")));
            }
        }
        // A fatal qualified-name error (e.g. a null component `$a::::b`) must
        // propagate, not fall through to the `$foo::` / anonymous-variable arms.
        if let Err(e) = qualified_ident(r)
            && e.is_fatal()
        {
            return Err(e);
        }
        // Handle bare $ (anonymous variable) — no name after sigil
        if let Ok((rest, name)) = qualified_ident(r) {
            let (rest, name) = declared_name_colonpairs(rest, name)?;
            let full = if twigil.is_empty() {
                name
            } else {
                format!("{}{}", twigil, name)
            };
            Ok((rest, full))
        } else if let Ok((after_ident, ident_name)) = ident(r)
            && after_ident.starts_with("::")
            && twigil.is_empty()
        {
            // Variable with trailing :: (e.g., `$foo::`) — package-stash variable.
            // In Raku, `my $foo::` declares a variable named `$foo::` (distinct from `$foo`).
            let rest = &after_ident[2..];
            Ok((rest, format!("{}::", ident_name)))
        } else if input.starts_with('$') && twigil.is_empty() {
            // Anonymous scalar variable: bare $
            Ok((r, "__ANON_STATE#".to_string()))
        } else if input.starts_with('@') && twigil.is_empty() {
            Ok((r, "__ANON_ARRAY__".to_string()))
        } else if input.starts_with('%') && twigil.is_empty() {
            Ok((r, "__ANON_HASH__".to_string()))
        } else if input.starts_with('&') && twigil.is_empty() {
            Ok((r, "__ANON_CODE__".to_string()))
        } else {
            Err(PError::expected("variable name"))
        }
    } else {
        Err(PError::expected("variable name"))
    }
}

/// The colonpairs of a declared variable's extended name (`:foo<g h>` of
/// `my $today:foo<g h>`), appended to `name` in their canonical spelling, and
/// the text after them.
// Cost: O(n), n = length of the colonpairs.
pub fn declared_name_colonpairs(mut rest: &str, mut name: String) -> PResult<'_, String> {
    while rest.starts_with(':') && !rest.starts_with("::") {
        let after_colon = &rest[1..];
        // Key-less colon pair: `my $take-me:<home>` / `:«home»` / `:['home']`.
        if let Some((canonical, r2)) =
            crate::parser::primary::var::parse_anon_adverb_value(after_colon)
        {
            name.push(':');
            name.push_str(&canonical);
            rest = r2;
            continue;
        }
        if let Ok((r2, suffix)) = ident(after_colon) {
            name.push(':');
            name.push_str(&suffix);
            rest = r2;
            // Double colon after adverb is X::Syntax::Confused
            if rest.starts_with("::") {
                return Err(PError::fatal(
                    "X::Syntax::Confused: Confused (double colon in variable adverb)".to_string(),
                ));
            }
            // Parse adverb value: <...>, «...», [...], (...)
            if let Some((canonical, r3)) = crate::parser::primary::var::parse_adverb_value_pub(rest)
            {
                name.push_str(&canonical);
                rest = r3;
            }
        } else {
            break;
        }
    }
    Ok((rest, name))
}
