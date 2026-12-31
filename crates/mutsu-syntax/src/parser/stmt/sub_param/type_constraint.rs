use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult};
use crate::symbol::Symbol;

/// Position of the smiley colon in a type constraint, if it has one.
///
/// Only a colon at bracket depth zero introduces the *type's own* smiley: in
/// `Array[Str:D]` the colon belongs to the parameterisation's inner type, and
/// the outer type has no smiley at all. Scanning with a plain `rfind(':')`
/// mistook that inner one for the outer smiley and rejected `my Array[Str:D]
/// @k` — a legal declaration used throughout `Config::TOML`.
///
/// `::` is a package separator, not a smiley.
fn smiley_colon_pos(tc: &str) -> Option<usize> {
    let mut depth = 0i32;
    let mut found = None;
    let mut prev_colon = false;
    for (i, c) in tc.char_indices() {
        match c {
            '[' | '(' | '{' => depth += 1,
            ']' | ')' | '}' => depth = (depth - 1).max(0),
            ':' if depth == 0 => {
                if prev_colon {
                    // Second colon of `::` — and it also cancels the first,
                    // which was recorded on the previous iteration.
                    found = None;
                } else {
                    found = Some(i);
                }
                prev_colon = !prev_colon;
                continue;
            }
            _ => {}
        }
        prev_colon = false;
    }
    found
}

/// The comma-separated `arguments` of a parametric type that are type names; a
/// value (`R["a:b"]`, `R[:x]`) has no smiley.
// Cost: O(n), n = length of `arguments`.
fn top_level_arguments(arguments: &str) -> Vec<&str> {
    let mut parts = Vec::new();
    let (mut depth, mut start) = (0i32, 0usize);
    for (i, c) in arguments.char_indices() {
        match c {
            '[' | '(' | '{' => depth += 1,
            ']' | ')' | '}' => depth -= 1,
            ',' if depth == 0 => {
                parts.push(&arguments[start..i]);
                start = i + 1;
            }
            _ => {}
        }
    }
    parts.push(&arguments[start..]);
    parts
        .into_iter()
        .map(str::trim)
        .filter(|part| {
            let name = part.split(['[', '(']).next().unwrap_or(part);
            name.starts_with(char::is_alphabetic)
                && name
                    .chars()
                    .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\'' | ':'))
        })
        .collect()
}

/// The length of the identifier a type smiley is written as. A `-` belongs to
/// it only between a word character and a letter, so the arrow of
/// `Int:D--> Bool` is not part of the smiley.
// Cost: O(n), n = length of the smiley.
fn smiley_word_end(s: &str) -> usize {
    let bytes = s.as_bytes();
    (0..bytes.len())
        .find(|&i| match bytes[i] {
            b'_' => false,
            b'-' => i == 0 || !bytes.get(i + 1).is_some_and(u8::is_ascii_alphabetic),
            b => !b.is_ascii_alphanumeric(),
        })
        .unwrap_or(bytes.len())
}

/// Check for invalid type smileys (e.g. Int:foo) in a type constraint string.
/// Valid smileys are :D, :U, and :_. Anything else raises X::InvalidTypeSmiley,
/// at the end of the smiley in `source`, which starts at the written type. The
/// types in its brackets (`Array[Int:foo]`) are checked too.
// Cost: O(|tc|), plus the scan of `source` for the smiley when it is refused.
pub fn check_invalid_type_smiley(tc: &str, source: &str) -> Result<(), PError> {
    // `--> q:c/b/`: a string, no type.
    if crate::parser::heredoc_timing::starts_adverbed_quote(tc) {
        return Ok(());
    }
    if let Some((_, arguments)) = tc.split_once('[')
        && let Some((arguments, _)) = arguments.rsplit_once(']')
    {
        for argument in top_level_arguments(arguments) {
            check_invalid_type_smiley(argument, source)?;
        }
    }
    if let Some(colon_pos) = smiley_colon_pos(tc) {
        let after_colon = &tc[colon_pos + 1..];
        // Extract the smiley portion: only alphanumeric and underscore/hyphen chars
        let smiley_end = smiley_word_end(after_colon);
        let smiley = &after_colon[..smiley_end];
        if !smiley.is_empty()
            && smiley != "D"
            && smiley != "U"
            && smiley != "_"
            && smiley.chars().next().is_some_and(|c| c.is_alphabetic())
        {
            let mut attrs = crate::ast::compile_error::ErrAttrs::new();
            attrs.insert(
                "name",
                crate::ast::compile_error::ErrAttr::str(smiley.to_string()),
            );
            attrs.insert(
                "message",
                crate::ast::compile_error::ErrAttr::str(format!(
                    "Invalid type smiley ':{}' used, only ':D', ':U' and ':_' are allowed",
                    smiley
                )),
            );
            let ex = crate::ast::compile_error::CompileError::make_instance(
                Symbol::intern("X::InvalidTypeSmiley"),
                attrs,
            );
            let written = format!(":{smiley}");
            let after = source
                .find(&written)
                .map_or(source, |at| &source[at + written.len()..]);
            return Err(PError::fatal_with_exception_at(
                format!(
                    "Invalid type smiley ':{smiley}' used, only ':D', ':U' and ':_' are allowed"
                ),
                Box::new(ex),
                after,
            ));
        }
    }
    Ok(())
}

pub fn parse_generic_suffix(input: &str) -> PResult<'_, String> {
    if !input.starts_with('[') {
        return Ok((input, String::new()));
    }
    let mut depth = 0usize;
    let mut end = 0usize;
    for (idx, ch) in input.char_indices() {
        match ch {
            '[' => depth += 1,
            ']' => {
                if depth == 0 {
                    return Err(PError::expected("matching ']'"));
                }
                depth -= 1;
                if depth == 0 {
                    end = idx + ch.len_utf8();
                    break;
                }
            }
            _ => {}
        }
    }
    if end == 0 {
        return Err(PError::expected("matching ']'"));
    }
    use crate::parser::heredoc_timing::{literal_heredocs, pull_type_arguments};
    if let Some((written, rest)) = pull_type_arguments(input, end)?
        && let Some(written) = literal_heredocs(written)
    {
        return Ok((rest, written));
    }
    Ok((&input[end..], input[..end].to_string()))
}

/// The smiley written after the type arguments of the type that a parser read
/// from the start of `input` up to `rest` (`D` for `Array[Int]:D $x`), which
/// rakudo refuses: the smiley goes before them (`Array:D[Int]`).
// Cost: O(n), n = the length of the type.
pub fn smiley_after_type_arguments<'a>(input: &'a str, rest: &str) -> Option<&'a str> {
    let written = input[..input.len() - rest.len()].trim_end();
    let (head, smiley) = written.split_at_checked(written.len().checked_sub(1)?)?;
    (matches!(smiley, "D" | "U" | "_") && head.ends_with("]:")).then_some(smiley)
}

/// Refuses a declaration's type `::?NAME` of a NAME that no `::?NAME` has.
// Cost: O(n), n = length of the name.
pub(in crate::parser::stmt) fn refuse_unknown_pseudo_type(input: &str) -> Result<(), PError> {
    let Some(after) = input.strip_prefix("::?") else {
        return Ok(());
    };
    let Ok((_, name)) = crate::parser::stmt::ident_pub(after) else {
        return Ok(());
    };
    if matches!(name.as_str(), "PACKAGE" | "MODULE" | "CLASS" | "ROLE") {
        return Ok(());
    }
    let symbol = format!("::?{name}");
    Err(crate::parser::stmt::decl::refusal(
        "X::NoSuchSymbol",
        &format!("No such symbol '{symbol}'"),
        &[("symbol", &symbol)],
        input,
    ))
}

/// The type `written` with `R[]` as `R`, also inside of other arguments
/// (`Array[R[]]`): no arguments name the type itself, unless it takes none,
/// which is refused later. An argument that is a string is not looked into.
// Cost: O(n), n = length of the type; one lookup by name for empty brackets.
pub fn drop_empty_type_arguments(written: String) -> String {
    if !written.contains('[') || written.contains(['"', '\'', '<']) {
        return written;
    }
    let mut kept = String::with_capacity(written.len());
    let mut rest = written.as_str();
    while let Some(open) = rest.find('[') {
        kept.push_str(&rest[..open]);
        let inner = rest[open + 1..].trim_start();
        match inner.strip_prefix(']') {
            Some(behind) if !names_type_without_arguments(&kept) => rest = behind,
            _ => {
                kept.push('[');
                rest = &rest[open + 1..];
            }
        }
    }
    kept.push_str(rest);
    kept
}

/// Whether empty brackets stay behind `text`: it ends in no name, or in the
/// name of a type that takes no arguments.
// Cost: O(n), n = length of the name.
fn names_type_without_arguments(text: &str) -> bool {
    let start = text
        .rfind(|c: char| !(c.is_alphanumeric() || matches!(c, '_' | '-' | ':')))
        .map_or(0, |at| {
            at + text[at..].chars().next().map_or(1, char::len_utf8)
        });
    let name = &text[start..];
    name.is_empty() || crate::parser::stmt::simple::takes_no_type_argument(name)
}

pub fn parse_type_constraint_expr(input: &str) -> Option<(&str, String)> {
    // Handle ::?CLASS and ::?ROLE pseudo-types
    let (mut rest, mut type_name) = if let Some(r) = input.strip_prefix("::?CLASS") {
        (r, "::?CLASS".to_string())
    } else if let Some(r) = input.strip_prefix("::?ROLE") {
        (r, "::?ROLE".to_string())
    } else if let Some(after_open) = input.strip_prefix("::(") {
        // Indirect type constraints use the same expression form as an
        // indirect type term, but must remain part of the parameter metadata
        // until the parameter is bound (the expression can depend on scope).
        let mut depth = 1usize;
        let mut close = None;
        for (idx, ch) in after_open.char_indices() {
            match ch {
                '(' => depth += 1,
                ')' => {
                    depth -= 1;
                    if depth == 0 {
                        close = Some(idx);
                        break;
                    }
                }
                _ => {}
            }
        }
        let close = close?;
        let inner = after_open[..close].trim();
        (&after_open[close + 1..], format!("::({inner})"))
    // Handle type capture variables like `::a` (e.g., `my ::a $a`)
    } else if input.starts_with("::")
        && input[2..]
            .chars()
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_')
    {
        let r = &input[2..];
        let end = r
            .find(|c: char| !c.is_alphanumeric() && c != '_' && c != '-')
            .unwrap_or(r.len());
        (&r[end..], format!("::{}", &r[..end]))
    } else {
        super::super::qualified_ident(input).ok()?
    };
    while rest.starts_with('[') {
        let (r2, suffix) = parse_generic_suffix(rest).ok()?;
        type_name = drop_empty_type_arguments(type_name + &suffix);
        rest = r2;
    }
    if crate::parser::primary::ident::starts_with_type_smiley(rest) {
        let smiley = &rest[..2];
        rest = &rest[2..];
        // A definedness smiley may precede the parametrization (`Array:D[Int]`)
        // as well as follow it (`Array[Int]:D`). Consume any `[...]` that trails
        // the smiley and re-append the smiley last, so downstream type handling
        // always sees the canonical `Name[params]:D` form.
        while rest.starts_with('[') {
            let (r2, suffix) = parse_generic_suffix(rest).ok()?;
            type_name = drop_empty_type_arguments(type_name + &suffix);
            rest = r2;
        }
        type_name.push_str(smiley);
    } else if rest.starts_with(':')
        && rest[1..]
            .chars()
            .next()
            .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
    {
        // Invalid type smiley like :foo — include it in the type name
        // so the caller can detect and report it as X::InvalidTypeSmiley
        let end = smiley_word_end(&rest[1..]);
        type_name.push_str(&rest[..end + 1]);
        rest = &rest[end + 1..];
    }

    let (rest, type_name) = parse_of_type_constraint_chain(rest, type_name)?;

    // Tight behind the type: `my Int (Str)` declares a list.
    if let Some(after_open) = rest.strip_prefix('(') {
        let (after_ws, _) = ws(after_open).ok()?;
        if let Some(r3) = after_ws.strip_prefix(')') {
            let (r3, _) = ws(r3).ok()?;
            return Some((r3, format!("{}()", type_name)));
        }
        if let Some((inner_r, source_type)) = parse_type_constraint_expr(after_ws) {
            let (inner_r, _) = ws(inner_r).ok()?;
            if let Some(r3) = inner_r.strip_prefix(')') {
                let (r3, _) = ws(r3).ok()?;
                return Some((r3, format!("{}({})", type_name, source_type)));
            }
        }
    }
    Some((rest, type_name))
}

pub fn parse_of_type_constraint_chain(input: &str, base_type: String) -> Option<(&str, String)> {
    let mut rest = input;
    let mut type_name = base_type;
    loop {
        let (r_ws, _) = ws(rest).ok()?;
        let Some(after_of) = super::super::keyword("of", r_ws) else {
            break;
        };
        let (after_of, _) = ws(after_of).ok()?;
        let Some((r_elem, elem_type)) = parse_type_constraint_expr(after_of) else {
            break;
        };
        type_name = format!("{}[{}]", type_name, elem_type);
        rest = r_elem;
    }
    Some((rest, type_name))
}

/// Strip a leading `::T` **type capture** from a signature fragment, returning
/// the remaining input and the captured name.
///
/// Only an identifier capture qualifies. The pseudo-types `::?CLASS` / `::?ROLE`
/// and the indirect form `::(expr)` stay where they are: both are consumed as
/// nominal constraints elsewhere, so they keep their `::` spelling inside
/// `ParamDef::type_constraint`.
///
/// A definedness smiley directly after the capture (`::T:D`, `::GrammarType:U`)
/// is consumed and discarded. Rakudo reports such a parameter's `.type` as
/// `Any` and enforces nothing — `sub f(::T:U $x) { }; f(42)` runs — so keeping
/// the smiley would type-check where the reference implementation does not.
pub fn strip_type_capture(input: &str) -> Option<(&str, String)> {
    strip_type_capture_with_smiley(input).map(|(rest, name, _)| (rest, name))
}

/// [`strip_type_capture`], also answering the capture's smiley (`::T:D` ->
/// `":D"`): rakudo reads `::T:D $x` as `::T Any:D $x` (#19020).
// Cost: O(n), n = the capture name's length.
pub fn strip_type_capture_with_smiley(input: &str) -> Option<(&str, String, Option<&'static str>)> {
    let after_colons = input.strip_prefix("::")?;
    if after_colons.starts_with('?') || after_colons.starts_with('(') {
        return None;
    }
    let (rest, name) = super::super::ident(after_colons).ok()?;
    for smiley in [":D", ":U", ":_"] {
        if rest.starts_with(smiley) {
            return Some((&rest[2..], name, Some(smiley)));
        }
    }
    Some((rest, name, None))
}

pub fn parse_implicit_invocant_marker(input: &str) -> Option<(&str, String)> {
    if crate::parser::heredoc_timing::starts_adverbed_quote(input)
        || input.starts_with('$')
        || input.starts_with('@')
        || input.starts_with('%')
        || input.starts_with('&')
        || input.starts_with('*')
        || input.starts_with(':')
    {
        return None;
    }
    let (mut rest, mut type_name) = super::super::qualified_ident(input).ok()?;
    while rest.starts_with('[') {
        let (r2, suffix) = parse_generic_suffix(rest).ok()?;
        type_name = drop_empty_type_arguments(type_name + &suffix);
        rest = r2;
    }
    if rest.starts_with(":D") || rest.starts_with(":U") || rest.starts_with(":_") {
        type_name.push_str(&rest[..2]);
        rest = &rest[2..];
    }
    // The marker may be written apart from the type it marks: `method m(C:D :)`
    // and `method m(C : $y)` (Tree::Binary::Role::BinaryTree writes the first)
    // declare exactly the same anonymous typed invocant as the glued `C:D:`.
    // Only the glued spelling was accepted, so a signature with a gap failed at
    // its closing paren and took the whole enclosing file down with it.
    let (rest, _) = ws(rest).ok()?;
    let after_colon = rest.strip_prefix(':')?;
    if after_colon.starts_with(':') {
        return None;
    }
    // If the character after ':' is alphanumeric or '_', this is likely a type
    // smiley (e.g., Int:foo) rather than an invocant marker (e.g., Int: $self).
    // Invocant markers must be followed by whitespace, sigil, or ')'.
    if after_colon
        .chars()
        .next()
        .is_some_and(|c| c.is_alphanumeric() || c == '_')
    {
        return None;
    }
    // A gap before the colon and a sigil right after it is a NAMED parameter
    // carrying a type (`sub f(Int :$x)`), not an invocant — the invocant marker
    // never binds the thing to its right. Without this the gap allowed above
    // would swallow every typed named parameter in the language.
    // Glued on both sides it is one too (`sub f(Str:$m)`): rakudo asks for the
    // space after an invocant's colon.
    if after_colon.starts_with(['$', '@', '%', '&']) {
        return None;
    }
    let (after_colon, _) = ws(after_colon).ok()?;
    Some((after_colon, type_name))
}
