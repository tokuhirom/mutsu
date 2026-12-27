use super::super::super::expr::expression;
use super::super::super::parse_result::{PError, PResult, parse_char};
use super::ws;
use crate::ast::Expr;

pub fn is_supported_variable_trait(trait_name: &str) -> bool {
    if matches!(trait_name, "default" | "export" | "dynamic") {
        return true;
    }
    // `my @a is array[int]`: the declaration has the element type.
    if trait_name.starts_with("array[") {
        return true;
    }
    // Native typed buffer traits (e.g. `my @a is buf8`, `my @a is blob16`)
    if is_lowercase_buffer_type(trait_name) {
        return true;
    }
    // Type-ish variable traits are accepted in roast (e.g. `is List`, `is Map`).
    trait_name
        .chars()
        .next()
        .is_some_and(|c| c.is_ascii_uppercase())
}

/// Whether `name` is one of the buffer types whose names are lowercase
/// (`buf8`, `blob16`, `utf8`).
// Cost: O(1).
pub(super) fn is_lowercase_buffer_type(name: &str) -> bool {
    matches!(
        name,
        "buf"
            | "blob"
            | "buf8"
            | "buf16"
            | "buf32"
            | "buf64"
            | "blob8"
            | "blob16"
            | "blob32"
            | "blob64"
            | "utf8"
    )
}

/// Whether `is NAME` on an `@`/`%` attribute names its container type: a
/// capitalized name (the class registration refuses one that is no type),
/// `array`, a lowercase buffer type, or a lowercase type this unit declares.
/// `rest` follows the name: such a type with an argument (`is doc('x')`) is the
/// trait of its name.
// Cost: O(1) lookups.
pub(super) fn names_attribute_container(name: &str, rest: &str) -> bool {
    name == "array"
        || name.starts_with(|c: char| c.is_ascii_uppercase())
        || is_lowercase_buffer_type(name)
        || !rest.starts_with(['(', '<']) && crate::parser::stmt::simple::is_user_declared_type(name)
}

/// The rest of the container type an attribute's `is` trait names, after its
/// first segment `first`: `::`-qualified segments, a `[...]` parameterization
/// (`Array[Int]`, `R::G::A`) and a definedness smiley, which changes nothing.
// Cost: O(n), n = length of the type's spelling.
pub(super) fn attribute_container_type<'a>(first: &str, rest: &'a str) -> (String, &'a str) {
    let mut full = first.to_string();
    let mut tr = rest;
    while let Some((r2, seg)) = tr
        .strip_prefix("::")
        .and_then(|after| crate::parser::stmt::ident(after).ok())
    {
        full.push_str("::");
        full.push_str(&seg);
        tr = r2;
    }
    if tr.starts_with('[') {
        let mut depth = 0u32;
        for (i, ch) in tr.char_indices() {
            match ch {
                '[' => depth += 1,
                ']' => depth -= 1,
                _ => {}
            }
            if depth == 0 {
                full.push('[');
                full.push_str(tr[1..i].trim());
                full.push(']');
                return (full, &tr[i + 1..]);
            }
        }
        return (full, tr);
    }
    (full, strip_variable_trait_smiley(tr))
}

/// Consume a definedness smiley attached to a variable-trait type name.
///
/// Raku accepts forms such as `my @items is List:D = ...`; the smiley
/// qualifies the type named by the trait, but does not change which variable
/// trait is applied.  Keep the trait name itself bare so the runtime trait
/// handler sees the same `List`/user-class name as it does without the smiley.
pub(super) fn strip_variable_trait_smiley(input: &str) -> &str {
    if input.starts_with(":D") || input.starts_with(":U") || input.starts_with(":_") {
        &input[2..]
    } else {
        input
    }
}

pub(super) fn parse_export_trait_tags(input: &str) -> PResult<'_, Vec<String>> {
    let (mut rest, _) = ws(input)?;
    let mut tags = Vec::new();
    if !rest.starts_with('(') {
        return Ok((rest, tags));
    }
    let after_open = &rest[1..];
    let mut depth = 1usize;
    let mut end: Option<usize> = None;
    for (i, ch) in after_open.char_indices() {
        match ch {
            '(' => depth += 1,
            ')' => {
                depth -= 1;
                if depth == 0 {
                    end = Some(i);
                    break;
                }
            }
            _ => {}
        }
    }
    let end = end.ok_or_else(|| PError::expected("closing ')' in export trait"))?;
    let inner = &after_open[..end];
    rest = &after_open[end + 1..];
    let mut i = 0usize;
    while i < inner.len() {
        let c = inner[i..].chars().next().unwrap_or('\0');
        let c_len = c.len_utf8();
        if c.is_whitespace() || c == ',' {
            i += c_len;
            continue;
        }
        if c == ':' {
            i += c_len;
            if let Some(next) = inner[i..].chars().next()
                && next == '!'
            {
                i += next.len_utf8();
            }
            let start = i;
            while i < inner.len() {
                let ch = inner[i..].chars().next().unwrap_or('\0');
                if ch.is_alphanumeric() || ch == '_' || ch == '-' {
                    i += ch.len_utf8();
                } else {
                    break;
                }
            }
            if i > start {
                let tag = inner[start..i].to_string();
                if !tags.iter().any(|t| t == &tag) {
                    tags.push(tag);
                }
            }
            continue;
        }
        i += c_len;
    }
    let (rest, _) = ws(rest)?;
    Ok((rest, tags))
}

/// Return whether the optional parenthesized argument after `is export` is a
/// tag list rather than a declaration body. Enum pair-list bodies use the same
/// parentheses, so `is export (A => 1)` and `is export (:A(1))` must be left
/// for the enum parser.
pub(super) fn has_export_tag_argument(input: &str) -> bool {
    // Whitespace is significant here. `is export(:tag)` is a trait argument,
    // while `is export (:value, ...)` starts the enum's value list. Consuming
    // the whitespace would make those two spellings indistinguishable.
    let Some(mut inner) = input.strip_prefix('(') else {
        return false;
    };
    inner = inner.trim_start_matches(|c: char| c.is_whitespace() || c == ',');
    let Some(after_colon) = inner.strip_prefix(':') else {
        return false;
    };
    let after_colon = after_colon.strip_prefix('!').unwrap_or(after_colon);
    let name_len = after_colon
        .char_indices()
        .take_while(|(_, c)| c.is_alphanumeric() || *c == '_' || *c == '-')
        .last()
        .map_or(0, |(i, c)| i + c.len_utf8());
    if name_len == 0 {
        return false;
    }
    let after_name = after_colon[name_len..].trim_start();
    !after_name.starts_with('(') && !after_name.starts_with("=>")
}

pub(super) fn parse_sigilless_decl_name(input: &str) -> PResult<'_, String> {
    // A name a slang's `sigilless-variable` token accepts (`my 👍 = 42`).
    if let Some(len) = super::super::simple::sigilless_variable_len(input)? {
        return Ok((&input[len..], input[..len].to_string()));
    }
    super::super::parse_sub_name_pub(input)
}

pub(in crate::parser::stmt) fn parse_array_shape_suffix(input: &str) -> PResult<'_, Vec<Expr>> {
    let (rest, _) = parse_char(input, '[')?;
    let (rest, _) = ws(rest)?;
    if let Some(after_empty_dim) = rest.strip_prefix(';') {
        let (after_empty_dim, _) = ws(after_empty_dim)?;
        if after_empty_dim.starts_with(']') {
            let (rest, _) = parse_char(after_empty_dim, ']')?;
            crate::parser::add_parse_warning(
                "Ignoring [Nil] as shape specification, did you mean 'my Nil @foo' ?".into(),
                crate::parser::primary::current_line_number(input),
            );
            return Ok((rest, Vec::new()));
        }
    }
    let mut dims = Vec::new();
    let mut rest = rest;

    while !rest.starts_with(']') {
        let (r, dim) = expression(rest)?;
        dims.push(dim);
        let (r, _) = ws(r)?;
        if r.starts_with(',') || (r.starts_with(';') && !r.starts_with(";;")) {
            let sep = if r.starts_with(',') { ',' } else { ';' };
            let (r, _) = parse_char(r, sep)?;
            let (r, _) = ws(r)?;
            rest = r;
            continue;
        }
        rest = r;
    }

    let (rest, _) = parse_char(rest, ']')?;
    Ok((rest, dims))
}

pub(super) fn shaped_array_new_expr(dims: Vec<Expr>) -> Expr {
    crate::ast::shaped_decl::new_expr(dims)
}

pub(super) fn shaped_array_new_with_data_expr(dims: Vec<Expr>, data: Expr) -> Expr {
    crate::ast::shaped_decl::new_with_data_expr(dims, data)
}

/// Register the type a declaration captures (`my ::T $x`, `my (::T $x)`) in
/// the scope around it.
// Cost: O(1).
pub(super) fn register_captured_type(name: &str) {
    crate::type_captures::note(name);
    super::super::simple::register_type_capture(name);
    super::super::simple::register_user_term_symbol(name);
}

pub(in crate::parser) fn register_term_symbol_from_decl_name(name: &str) {
    if let Some(callable_name) = name.strip_prefix('&') {
        super::super::simple::register_user_callable_term_symbol(callable_name);
        // Also register operator categories (infix, prefix, postfix, circumfix,
        // postcircumfix) as user subs so the parser recognizes them as operators.
        // This handles `constant &infix:<op> = ...` style declarations.
        if callable_name.starts_with("infix:")
            || callable_name.starts_with("prefix:")
            || callable_name.starts_with("postfix:")
            || callable_name.starts_with("circumfix:")
            || callable_name.starts_with("postcircumfix:")
        {
            super::super::simple::register_user_sub(callable_name);
        } else if is_plain_sub_name(callable_name) {
            // A plain `&name` declaration (e.g. `my &plan = ...`) makes a bare
            // `name` callable as a list-op, so `name +EXPR` parses the `+` as a
            // prefix on the argument rather than as a binary operator term.
            super::super::simple::register_user_sub(callable_name);
        }
    } else {
        // Don't register keywords as term symbols — they must be handled
        // by the keyword-specific paths in identifier_or_call, not as
        // bare words via declared_term_symbol. E.g. `my $sub` should not
        // cause `sub` to be treated as a bare word on the RHS.
        // A statement-prefix word (`my \sink`, `constant quietly`) is the
        // exception: rakudo lets such a term shadow the prefix where no
        // whitespace follows it, which `declared_term_shadows_prefix` decides
        // at each occurrence (#19364).
        if !is_parser_keyword(name) || super::super::simple::is_statement_prefix_word(name) {
            super::super::simple::register_user_term_symbol(name);
        } else {
            // `my \loop = 3; say loop;`: the name is declared all the same, so
            // that no complaint about the keyword applies to it.
            super::super::simple::register_imported_value_term(name);
        }
    }
}

/// Whether `name` is a plain sub identifier (letter/underscore start, no `:<...>`
/// operator-category marker), as opposed to an operator declaration.
fn is_plain_sub_name(name: &str) -> bool {
    let mut chars = name.chars();
    matches!(chars.next(), Some(c) if c.is_alphabetic() || c == '_')
        && !name.contains(':')
        && !is_parser_keyword(name)
}

pub fn normalize_language_version(version_token: &str) -> String {
    // The dot after `v6` is optional: `use v6c` is `use v6.c`.
    let revision = version_token
        .strip_prefix("v6")
        .map(|rest| rest.strip_prefix('.').unwrap_or(rest))
        .unwrap_or("");
    if revision.ends_with('+') {
        // `v6.c+` is satisfied by the newest revision, which is the one taken.
        "6.e".to_string()
    } else if revision.starts_with('c') {
        "6.c".to_string()
    } else if revision.starts_with('e') || revision.starts_with('*') {
        // `v6.*` selects the newest language revision the compiler supports.
        "6.e".to_string()
    } else {
        // `use v6.d` and bare `use v6` both select 6.d (rakudo's default).
        "6.d".to_string()
    }
}

pub(super) fn is_parser_keyword(name: &str) -> bool {
    matches!(
        name,
        "if" | "unless"
            | "for"
            | "while"
            | "until"
            | "given"
            | "when"
            | "loop"
            | "repeat"
            | "try"
            | "do"
            | "gather"
            | "sub"
            | "method"
            | "my"
            | "our"
            | "has"
            | "class"
            | "role"
            | "module"
            | "use"
            | "need"
            | "import"
            | "require"
            | "return"
            | "last"
            | "next"
            | "redo"
            | "die"
            | "say"
            | "print"
            | "put"
            | "note"
            | "with"
            | "without"
            | "supply"
            | "react"
            | "whenever"
            | "start"
            | "quietly"
            | "sink"
            | "let"
    )
}

/// The compile-time refusal rakudo raises for `has $.x := ...`.
///
/// An attribute's per-instance storage is created by the constructor, so there
/// is nothing for `:=` to bind at declaration time. Only the class-level
/// spellings (`my $.x := ...`, `our $.x := ...`) name a container that already
/// exists, and those are parsed by `try_dot_twigil_attr` instead. Verified
/// against `raku -e 'class C { has $.x := 1 }'`, which raises `X::Comp::AdHoc`
/// with exactly this message.
pub(in crate::parser::stmt) fn attribute_bind_initializer_error() -> PError {
    const MSG: &str = "Cannot use := to initialize an attribute";
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(MSG.to_string()),
    );
    attrs.insert(
        "payload",
        crate::ast::compile_error::ErrAttr::str(MSG.to_string()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Comp::AdHoc"),
        attrs,
    );
    PError::fatal_with_exception(MSG.to_string(), Box::new(ex))
}

/// Parse fake-infix adverb arguments: `:key<val> :key2<val2>`.
pub(super) fn parse_fake_infix_adverbs(input: &str) -> PResult<'_, Vec<Expr>> {
    let mut args = Vec::new();
    let mut r = input;
    while r.starts_with(':') && !r.starts_with("::") {
        if let Ok((r2, arg)) = crate::parser::primary::misc::colonpair_expr(r) {
            args.push(arg);
            let (r3, _) = ws(r2)?;
            r = r3;
        } else {
            break;
        }
    }
    Ok((r, args))
}
