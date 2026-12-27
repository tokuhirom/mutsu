//! Anonymous regex declarators retain signatures, trees and written source.
use crate::ast::Expr;
use crate::ast::regex_lit::RegexLit;
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult, parse_char};
use crate::parser::primary::regex::stray_closer::declaration_error;
use crate::parser::stmt::class::token_body::{
    names_sym, parse_raw_braced_regex_body, parse_token_like_name,
};
use crate::symbol::Symbol;

/// The optional `<signature>` of an anonymous `token`/`regex`/`rule` term
/// (`token ( Str:D $text! where { … } ) { … }`). Mirrors the named
/// declarator's signature parse in `grammar_module::token_decl`; the caller
/// only commits to the declarator reading once a `{` body follows, so a
/// parse failure here simply falls through to the ordinary term handling.
fn parse_anon_regex_signature(input: &str) -> PResult<'_, Vec<crate::ast::ParamDef>> {
    let (r, _) = parse_char(input, '(')?;
    let (r, _) = ws(r)?;
    let (r, param_defs) = crate::parser::stmt::parse_param_list_pub(r)?;
    let (r, _) = ws(r)?;
    let (r, _) = parse_char(r, ')')?;
    let (r, _) = ws(r)?;
    Ok((r, param_defs))
}

/// The term `token NAME { ... }`: a declaration as a statement is, whose value
/// is the regex. `None` when no name or no body follows.
// Cost: O(n), n = the text of the declaration.
pub(super) fn named_regex_term<'a>(
    input: &'a str,
    rest: &'a str,
) -> Result<Option<(&'a str, Expr)>, PError> {
    let (named, _) = ws(rest)?;
    let Ok((after, _)) = parse_token_like_name(named) else {
        return Ok(None);
    };
    if !ws(after)?.0.starts_with(['{', '(', 'i']) {
        return Ok(None);
    }
    match crate::parser::stmt::token_decl_pub(input) {
        Ok((after, stmt)) => Ok(Some((after, Expr::DoStmt(Box::new(stmt))))),
        Err(error) if error.is_fatal() => Err(error),
        Err(_) => Ok(None),
    }
}

/// The anonymous declarator term `token { ... }`, and — since rakudo's
/// `regex_def` is `<deflongname>? <signature>? '{' <p6regex> '}'`, with the
/// name and the signature independently optional — `token ( $x ) { ... }` too.
/// The signature rides on the produced Regex value (there is no named
/// `token_defs` entry to hang it on), so a `<&$re('a')>` subrule reference can
/// bind it. The name of `anon token a { }` installs nothing (#22962); it is
/// the value's `.name`. `None` when no body follows.
// Cost: O(n), n = the text of the term.
pub(super) fn anon_regex_term<'a>(
    input: &'a str,
    declarator: &str,
    rest: &'a str,
) -> Result<Option<(&'a str, Expr)>, PError> {
    let kind = match declarator {
        "rule" => crate::regex_tree::RegexDeclKind::Rule,
        "regex" => crate::regex_tree::RegexDeclKind::Regex,
        _ => crate::regex_tree::RegexDeclKind::Token,
    };
    let (r, _) = ws(rest)?;
    let (r, name) = match r.strip_prefix("::") {
        Some(after) => (ws(after)?.0, None),
        None => match parse_token_like_name(r) {
            Ok((after, name)) => (ws(after)?.0, Some(name)),
            Err(_) => (r, None),
        },
    };
    let (r, params) = match r.starts_with('(').then(|| parse_anon_regex_signature(r)) {
        Some(Ok((after, params))) => (after, Some(params)),
        _ => (r, None),
    };
    if !r.starts_with('{') {
        return Ok(None);
    }
    let word = match declarator {
        "rule" => "rule",
        "regex" => "regex",
        _ => "token",
    };
    let (after, pattern) = parse_raw_braced_regex_body(r, word, rest.trim_start())?;
    let has_sym = name.as_deref().is_some_and(names_sym);
    let mut value = anon_regex_value(input, r, after, &pattern, kind, params, has_sym)?;
    if let Some(name) = name {
        value = value.with_name(Symbol::intern(&name));
    }
    let literal = crate::ast::Literal::regex_lit(value);
    Ok(Some((after, Expr::Literal(literal))))
}

/// The execution pattern of an anonymous `token`/`regex`/`rule` term: the
/// body normalized the way a named declarator's is, then given that
/// declarator's implicit `rule` whitespace and ratchet semantics.
/// The value of an anonymous `regex`/`token`/`rule` term. `body_region` is the
/// input at the body's `{` and `after` what follows its `}`, which locate the
/// body in the unit; the value carries the source tree (with the declarator
/// kind) so the RakuAST frontend can render it as a declaration.
fn anon_regex_value(
    declaration_region: &str,
    body_region: &str,
    after: &str,
    raw_body: &str,
    kind: crate::regex_tree::RegexDeclKind,
    params: Option<Vec<crate::ast::ParamDef>>,
    has_sym: bool,
) -> Result<RegexLit, PError> {
    use crate::parser::stmt::class::token_body::normalize_token_pattern;
    let body_source = source_prefix(body_region, after.len()).ok_or_else(|| {
        PError::fatal("Anonymous regex body lost its source boundary".to_string())
    })?;
    let declaration_source = source_prefix(declaration_region, after.len()).ok_or_else(|| {
        PError::fatal("Anonymous regex declaration lost its source boundary".to_string())
    })?;
    // The body's code blocks run when the regex is matched, from this text;
    // `$?LINE` is a compile-time constant of the place they are written, so it
    // is folded here, while that place is known (#16603).
    let body_line = crate::parser::primary::current_line_number(body_region)
        + body_region
            .find(raw_body)
            .map_or(0, |at| body_region[..at].matches('\n').count() as i64);
    let folded_body = fold_line_in_code_blocks(raw_body, body_line);
    // The source tree is the body as written: it is what the RakuAST view
    // reads, where `$?LINE` keeps its spelling (#18291). It is parsed at its
    // place in the unit, so its own `$?LINE` already reads that line.
    let source = normalize_token_pattern(raw_body);
    crate::parser::primary::regex::validate_rule_body(&source, has_sym).map_err(|error| {
        let word = match kind {
            crate::regex_tree::RegexDeclKind::Rule => "rule",
            crate::regex_tree::RegexDeclKind::Regex => "regex",
            crate::regex_tree::RegexDeclKind::Token => "token",
        };
        let name = declaration_region[word.len()..].trim_start();
        declaration_error(error, body_region, after, word, name)
    })?;
    crate::parser::primary::regex::solitary_modifier::refuse_in_declaration(body_region, after)?;
    let raw_body = folded_body.as_str();
    let unit_base =
        crate::parser::primary::fragment_attempts::unit_offset_of_copy(body_source, &source);
    let tree = crate::parser::primary::regex::regex_tree_in_unit(
        &source,
        true,
        matches!(kind, crate::regex_tree::RegexDeclKind::Rule),
        unit_base,
        body_region,
    )?
    .map(|mut tree| {
        tree.declaration_kind = Some(kind);
        tree
    });
    let value = RegexLit::anon_code(finalize_anon_regex_pattern(raw_body, kind), params);
    let value = match tree {
        Some(tree) => value.with_source_tree(tree),
        None => value,
    };
    Ok(value.with_declared_source(declaration_source))
}

/// `body` with each `$?LINE` inside a `{ ... }` code block replaced by the
/// line it is written on. `first_line` is the line of the body's opening `{`
/// (`body` starts right after it). Quoted text and escapes are skipped.
// Cost: O(n), n = body length.
pub fn fold_line_in_code_blocks(body: &str, first_line: i64) -> String {
    if !body.contains("$?LINE") {
        return body.to_string();
    }
    let mut out = String::with_capacity(body.len());
    let (mut depth, mut line) = (0usize, first_line);
    let mut quote: Option<char> = None;
    let mut chars = body.char_indices().peekable();
    while let Some((i, c)) = chars.next() {
        if c == '\\' {
            out.push(c);
            if let Some((_, n)) = chars.next() {
                out.push(n);
            }
            continue;
        }
        if c == '\n' {
            line += 1;
        }
        match quote {
            Some(q) => {
                if c == q {
                    quote = None;
                }
            }
            None => match c {
                '\'' | '"' if depth == 0 => quote = Some(c),
                '{' => depth += 1,
                '}' => depth = depth.saturating_sub(1),
                '$' if depth > 0 => {
                    let rest = &body[i..];
                    if let Some(after) = rest.strip_prefix("$?LINE")
                        && !after.starts_with(|n: char| n.is_alphanumeric() || n == '_' || n == '-')
                    {
                        out.push_str(&line.to_string());
                        for _ in 0.."$?LINE".len() - 1 {
                            chars.next();
                        }
                        continue;
                    }
                }
                _ => {}
            },
        }
        out.push(c);
    }
    out
}

fn finalize_anon_regex_pattern(body: &str, kind: crate::regex_tree::RegexDeclKind) -> String {
    use crate::parser::stmt::class::token_body::{
        finalize_anon_declarator_pattern, normalize_token_pattern,
    };
    finalize_anon_declarator_pattern(&normalize_token_pattern(body), kind)
}

// Cost: O(1), UTF-8 source boundaries are checked before slicing.
fn source_prefix(region: &str, after_len: usize) -> Option<&str> {
    region
        .len()
        .checked_sub(after_len)
        .and_then(|end| region.get(..end))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn invalid_source_boundaries_are_parse_errors() {
        for (declaration, body, after) in [
            ("token {", "{", "too long"),
            ("token {\u{e9}}", "{\u{e9}}", "xx"),
        ] {
            assert!(
                anon_regex_value(
                    declaration,
                    body,
                    after,
                    "",
                    crate::regex_tree::RegexDeclKind::Token,
                    None,
                    false
                )
                .is_err()
            );
        }
        assert_eq!(source_prefix("\u{e9}}", 1), Some("\u{e9}"));
    }
}
