//! Regex, version, and topic-method-call literal parsers.
//!
//! Contains three indivisible parsers:
//!   - `regex_lit`          (~800 lines): parses rx//, m//, s///, S///, tr///, ss///, ...
//!   - `version_lit`        (~27 lines):  parses v6.c, v1.2.3, etc.
//!   - `topic_method_call`  (~330 lines): parses .method, .[], .<>, .(), .++, etc.
//!
//! All three exceed or approach the 500-line limit individually but are not
//! decomposable at a function boundary without semantic change.

use super::unit_tree::regex_tree_in_unit;
use crate::ast::regex_lit::RegexLit;
use crate::ast::{Expr, SubstThunk};
use crate::parser::expr::{
    expression, expression_no_word_logical, is_angle_subscript_key_char,
    starts_with_loose_word_logical,
};
use crate::parser::fat_arrow::FatArrow;
use crate::parser::helpers::{
    consume_unspace, delim_is_identifier_continuation, split_angle_words, ws,
};
use crate::parser::parse_result::{PError, PResult, parse_char, parse_tag, take_while1};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

use super::adverbs::{
    MatchAdverbs, adverbs_need_value, apply_inline_match_adverbs, build_regex_with_adverbs,
    parse_compact_match_adverbs, parse_match_adverbs, reject_trailing_p5_modifiers,
    starts_with_adverb, validate_regex_pattern_or_perror,
};
use super::call_args::{
    has_unescaped_statement_boundary, parse_call_arg_list, parse_colon_method_arg,
};
use super::quoted_terms::refuse_interpolated;
use super::rakuast_adverbs::rakuast_regex_adverbs;
use super::scan::{scan_to_delim, scan_to_delim_replacement};
use super::stray_closer::RegexHome;
use super::subst_source::{dynamic_match_expr, subst_expr};
use super::trans::{TransHead, check_ranges, parse_trans_adverbs, process_trans_escapes};
use super::unterminated;

/// Parse the optional message argument of a stub listop (`...`, `!!!`, `???`).
/// These sit at "list prefix precedence" (`operators.rakudoc`'s `listop C«...»` /
/// `!!!` / `???` sections): looser than the comma but tighter than the loose
/// word-logicals (`and`/`or`/`xor`/`andthen`/`orelse`), and may take no
/// argument at all. `r` is positioned right after the operator token and its
/// trailing whitespace.
/// The message a stub operator wrote, or none: a stub without one carries no
/// argument, and the runtime supplies `ast::stub::DEFAULT_MESSAGE`.
fn parse_stub_message(r: &str) -> PResult<'_, Vec<Expr>> {
    // Arguments take white space: `...1` is two terms.
    let (after, _) = ws(r)?;
    if after.len() == r.len() {
        return Ok((r, Vec::new()));
    }
    let r = after;
    if r.starts_with(';')
        || r.is_empty()
        || r.starts_with('}')
        || r.starts_with(')')
        || r.starts_with(']')
        || r.starts_with(',')
        || crate::parser::primary::ident::predicates::is_stmt_modifier_ahead(r)
        || starts_with_loose_word_logical(r)
    {
        return Ok((r, Vec::new()));
    }
    let (r, msg) = expression_no_word_logical(r)?;
    Ok((r, vec![msg]))
}

/// `origin` is the regex's text in the unit being parsed; `source` is that
/// text, possibly behind a prefix of inline adverbs (`:i `). Knowing where it
/// starts lets the code blocks' statements be numbered for `use trace`. `at` is
/// the rest of the unit from the regex on.
// Cost: that of `regex_tree_in_unit`.
fn static_regex_expr(
    value: RegexLit,
    source: &str,
    origin: &str,
    at: &str,
) -> Result<Expr, PError> {
    let unit_base = source
        .ends_with(origin)
        .then(|| crate::parser::primary::fragment_attempts::unit_offset(origin))
        .flatten()
        .and_then(|offset| offset.checked_sub(source.len() - origin.len()));
    Ok(
        match regex_tree_in_unit(source, false, false, unit_base, at)? {
            Some(tree) => Expr::RegexLiteral {
                value: value.with_source_tree(tree.clone()),
                tree,
            },
            None => Expr::Literal(crate::ast::Literal::regex_lit(value)),
        },
    )
}

/// A delimiter that unambiguously opens a regex once the `m`/`rx`/`s` keyword
/// has been read: the four bracket pairs and `/`. Reaching the end of input
/// while scanning one of these is an unterminated regex and nothing else, so
/// the parse can commit to a diagnosis instead of backtracking.
///
/// The other delimiters `m//` accepts (`m-…-`, `m!…!`, …) stay recoverable:
/// `m-bar` is an ordinary identifier, and the existing statement-boundary check
/// below exists precisely because those candidates are ambiguous.
fn delim_commits_to_regex(open_ch: char) -> bool {
    // A NON-ASCII symbol delimiter commits too. The ambiguity the ASCII
    // delimiters have does not exist there: `m☃…` cannot be an identifier
    // (`☃` is not an identifier character) and cannot be `m` followed by an
    // operator, so once it is read the only reading left is a regex. Without
    // this, an unterminated `m☃.☄` backtracked all the way out and was
    // reported as a generic `X::Syntax::Confused` ("Bogus postfix: ☃") instead
    // of the `X::Comp::Group` rakudo raises
    // (`roast/S02-literals/quoting-unicode.t`). Letters stay excluded so a
    // unicode *identifier* (`mλ`) is still an identifier.
    matches!(open_ch, '/' | '{' | '[' | '(' | '<')
        || (!open_ch.is_ascii() && !open_ch.is_alphanumeric() && !open_ch.is_whitespace())
}

/// `.[...]` / `.{...}`: the subscript `parsed` of the topic.
// Cost: O(1).
fn topic_subscript(parsed: crate::parser::expr::ParsedBracketIndex, is_positional: bool) -> Expr {
    let target = Box::new(Expr::Var("_".to_string()));
    match parsed {
        crate::parser::expr::ParsedBracketIndex::Single(index) => Expr::Index {
            target,
            index: Box::new(index),
            is_positional,
            spelling: crate::ast::IndexSpelling::TopicSubscript,
        },
        crate::parser::expr::ParsedBracketIndex::MultiDim(dimensions) => Expr::MultiDimIndex {
            target,
            dimensions,
            is_positional,
        },
    }
}

/// The error for a substitution in brackets, `s{a}`, that no assignment
/// follows at `after`.
// Cost: O(w), w = white space at `after`.
fn missing_assignment_error(after: &str) -> PError {
    let next = after.trim_start();
    if next.starts_with(['{', '[', '(', '<', '«']) {
        return PError::obsolete_at("brackets around replacement", "assignment syntax", after);
    }
    PError::fatal("X::Syntax::Missing: Missing assignment operator".to_string())
        .or_at(if next.is_empty() { next } else { after })
}

/// The replacement half `input` starts with, and the text behind its closing
/// delimiter. The bodies of the heredocs its closures start (`s/a/{q:to/E/}/`)
/// are moved from the second into the first.
// Cost: O(n), n = length of the replacement (and of the rest of the unit when
// the replacement starts a heredoc).
fn scan_replacement(
    input: &str,
    open_ch: char,
    close_ch: char,
    is_paired: bool,
) -> Option<(&str, &str)> {
    let (replacement, rest) = scan_to_delim_replacement(input, open_ch, close_ch, is_paired)?;
    Some(
        crate::parser::stmt::class::token_heredoc::pull_quote_heredocs(replacement, rest)
            .unwrap_or((replacement, rest)),
    )
}

/// The pattern `input` starts with, as [`scan_replacement`] reads a
/// replacement (`m/{q:to/E/}/`).
// Cost: as [`scan_replacement`].
fn scan_pattern(
    input: &str,
    open_ch: char,
    close_ch: char,
    is_paired: bool,
) -> Option<(&str, &str)> {
    let (pattern, rest) = scan_to_delim(input, open_ch, close_ch, is_paired)?;
    Some(
        crate::parser::stmt::class::token_heredoc::pull_quote_heredocs(pattern, rest)
            .unwrap_or((pattern, rest)),
    )
}

/// The error for a substitution whose replacement half has no end:
/// `s/abc/d`.
// Cost: O(1).
fn malformed_replacement_error(close_ch: char) -> PError {
    PError::fatal(format!(
        "X::Syntax::Malformed: Malformed Replacement part; couldn't find final {close_ch}"
    ))
}

pub(in crate::parser) fn regex_lit(input: &str) -> PResult<'_, Expr> {
    // y/// is obsolete — reject with X::Obsolete
    if input.starts_with("y/")
        || input.starts_with("y[")
        || input.starts_with("y{")
        || input.starts_with("y|")
    {
        return Err(PError::obsolete_at("y///", "tr///", &input[1..]));
    }

    // qr// is obsolete Perl 5 syntax — reject with X::Obsolete
    if input.starts_with("qr/") || input.starts_with("qr{") || input.starts_with("qr[") {
        return Err(PError::obsolete_at(
            "qr for regex quoting",
            "rx//",
            &input[2..],
        ));
    }

    // A declared symbol shadows every named quote language spelled the same way
    // — `m`, `s`, `S`, `tr`, `TR`, `rx` alike. One check up front, rather than a
    // different ad-hoc guard per construct below. See
    // `crate::parser::quote_shadow` for the rule and its adverb exception.
    if crate::parser::quote_shadow::quote_lang_shadowed(input) {
        return Err(PError::expected("regex literal"));
    }

    // rx/pattern/ or rx{pattern}
    if let Ok((rest, _)) = parse_tag(input, "rx") {
        // `rx(o)` without whitespace before `(` should be parsed as an
        // identifier call, not a regex with paren delimiters.  Require at
        // least one whitespace or adverb before `(`.
        if rest.starts_with('(') {
            return Err(PError::expected("regex delimiter"));
        }
        let (spec, adverbs) =
            parse_match_adverbs(rest, "rx").map_err(|error| error.or_at(input))?;
        let pre_ws_len = spec.len();
        let (spec, _) = ws(spec)?;
        let had_ws = spec.len() != pre_ws_len;
        // rx allows any non-word character as its delimiter (e.g. `rx|...|`,
        // `rx!...!`), matching the general rule used by `m//` and `s///` — not
        // just the bracket pairs. Brackets nest; every other delimiter uses the
        // same character to open and close.
        let Some(open_ch) = spec.chars().next() else {
            return Err(PError::expected("regex delimiter"));
        };
        // `:` is never a delimiter — it starts an adverb (`rx :foo:` is an error).
        // `(` is only a delimiter after whitespace (`rx:i(a)` is call-like syntax).
        let is_delim = !open_ch.is_alphanumeric()
            && (open_ch != '_' || had_ws)
            && open_ch != ':'
            && !open_ch.is_whitespace()
            && (open_ch != '(' || had_ws)
                // A closing bracket never opens a quote construct: `k(s)` is a
                // call argument named `s`, not `s)...)` (#17176).
                && !matches!(open_ch, ')' | ']' | '}')
            && (had_ws || !delim_is_identifier_continuation(spec));
        // Don't treat `rx.method` as a regex with a `.` delimiter when the `.`
        // is followed by an identifier (a method call on a bare `rx`).
        let looks_like_method =
            !had_ws && open_ch == '.' && spec.len() > 2 && starts_method_name(&spec[1..]);
        if !is_delim || looks_like_method {
            return Err(PError::expected("regex delimiter"));
        }
        let (close_ch, is_paired) = super::scan::regex_delim_close(open_ch);
        let r = &spec[open_ch.len_utf8()..];
        let scan_result = scan_pattern(r, open_ch, close_ch, is_paired);
        if let Some((pattern, rest)) = scan_result {
            reject_trailing_p5_modifiers(rest)?;
            validate_regex_pattern_or_perror(
                pattern,
                pattern,
                r,
                RegexHome::Quote(open_ch, close_ch),
            )?;
            // Rakudo keeps the outer adverbs on the `QuotedRegex` node
            // (`rx:i/a/` is `adverbs => (ColonPair::True("i"),)` around the
            // plain body), so the tree is parsed from the written body. The
            // value still carries the inline `:i ` prefix execution reads.
            if let Some(tree_adverbs) = rakuast_regex_adverbs(&adverbs, false)
                && !tree_adverbs.is_empty()
                && let Some(mut tree) = regex_tree_in_unit(
                    pattern,
                    false,
                    adverbs.sigspace,
                    crate::parser::primary::fragment_attempts::unit_offset(pattern),
                    r,
                )?
            {
                tree.adverbs = tree_adverbs;
                let inline = apply_inline_match_adverbs(pattern.to_string(), &adverbs);
                let value = build_regex_with_adverbs(inline, &adverbs);
                return Ok((
                    rest,
                    Expr::RegexLiteral {
                        value: value.with_source_tree(tree.clone()),
                        tree,
                    },
                ));
            }
            if adverbs_need_value(&adverbs) {
                let pattern = apply_inline_match_adverbs(pattern.to_string(), &adverbs);
                return Ok((
                    rest,
                    Expr::Literal(crate::ast::Literal::regex_lit(build_regex_with_adverbs(
                        pattern, &adverbs,
                    ))),
                ));
            }
            // Plain-Regex path: still fold in the compile-time inline modifiers
            // (`:i`/`:m`/`:s`/`:ratchet`) as a `:m …`-style prefix. Without this,
            // an adverb that is NOT in `adverbs_need_value` — notably
            // `:ignoremark`/`:m` on `rx//` — was silently dropped, so
            // `rx:ignoremark /ä/` compiled to a bare `ä` and lost its mark
            // insensitivity (the `m:ignoremark` form already prepends `:m`).
            let origin = pattern;
            let pattern = apply_inline_match_adverbs(pattern.to_string(), &adverbs);
            return Ok((
                rest,
                static_regex_expr(
                    build_regex_with_adverbs(pattern.clone(), &adverbs),
                    &pattern,
                    origin,
                    r,
                )?,
            ));
        }
        if delim_commits_to_regex(open_ch) {
            return Err(unterminated::error(r, RegexHome::Quote(open_ch, close_ch)));
        }
        return Err(PError::expected("regex closing delimiter"));
    }

    // ... / … — stub operator (Yada-Yada)
    // Must be checked before the sequence operator. Only matches as a primary
    // expression (statement start), not in infix position.
    if let Some(r) = input
        .strip_prefix("...")
        .or_else(|| input.strip_prefix("…"))
    {
        // Make sure it's not "...^"/"…^" (sequence exclude-end) — that's handled in infix.
        if !r.starts_with('^') {
            super::stub_worries::check(input, r);
            let (r, args) = parse_stub_message(r)?;
            return Ok((
                r,
                Expr::Call {
                    name: Symbol::intern(crate::ast::stub::FAIL),
                    args,
                    listop: false,
                },
            ));
        }
    }

    // !!! — fatal stub operator
    if let Some(r) = input.strip_prefix("!!!") {
        let (r, args) = parse_stub_message(r)?;
        return Ok((
            r,
            Expr::Call {
                name: Symbol::intern(crate::ast::stub::DIE),
                args,
                listop: false,
            },
        ));
    }

    // ??? — admonitory stub operator
    if let Some(r) = input.strip_prefix("???") {
        let (r, args) = parse_stub_message(r)?;
        return Ok((
            r,
            Expr::Call {
                name: Symbol::intern(crate::ast::stub::WARN),
                args,
                listop: false,
            },
        ));
    }

    // ss/pattern/replacement/ — shorthand for s:ss/.../.../
    // Also supports adverbs: ss:g/pattern/replacement/
    // `ss` additionally allows whitespace before a bracketing delimiter
    // (e.g. `ss (foo) = 'bar'`), since `ss` is always a substitution.
    if let Some(after_ss) = input.strip_prefix("ss")
        && !crate::parser::stmt::simple::is_user_declared_sub("ss")
        && let Some(first_ch) = after_ss.chars().next()
        && (starts_with_adverb(after_ss)
            || (!first_ch.is_alphanumeric()
                && first_ch != '_'
                && first_ch != '('
                && !first_ch.is_whitespace())
            || (first_ch.is_whitespace()
                && after_ss.trim_start().starts_with(['(', '[', '{', '<'])))
    {
        let has_adverbs = starts_with_adverb(after_ss);
        let (spec, mut adverbs) = if has_adverbs {
            parse_match_adverbs(after_ss, "s").map_err(|error| error.or_at(input))?
        } else {
            (after_ss, MatchAdverbs::default())
        };
        // ss implies :ss (:samespace + :sigspace)
        adverbs.samespace = true;
        adverbs.sigspace = true;
        let pre_ws_len = spec.len();
        let spec = if has_adverbs || first_ch.is_whitespace() {
            ws(spec)?.0
        } else {
            spec
        };
        let had_ws = spec.len() != pre_ws_len;
        if let Some(open_ch) = spec.chars().next() {
            // `(` is only a delimiter after whitespace (`ss:g(a)` is call-like).
            // `:` is never a delimiter -- it starts an adverb, or (when what
            // follows isn't a valid adverb name, e.g. the second `:` of a
            // package-qualified `Pkg::sub()`) rakudo rejects it outright
            // ("Colons may not be used to delimit quoting constructs"); either
            // way `Pkg::sub()` must fall through to identifier/call parsing
            // instead of misparsing as `ss` with `:` delimiters (#8363).
            let is_delim = !open_ch.is_alphanumeric()
                && (open_ch != '_' || had_ws)
                && open_ch != ':'
                && !open_ch.is_whitespace()
                && (open_ch != '(' || had_ws)
                // (closing bracket: see the first `is_delim` above, #17176)
                && !matches!(open_ch, ')' | ']' | '}')
                && (had_ws || !delim_is_identifier_continuation(spec));
            let looks_like_method =
                !had_ws && open_ch == '.' && spec.len() > 2 && starts_method_name(&spec[1..]);
            if is_delim && !looks_like_method {
                let (close_ch, is_paired) = super::scan::regex_delim_close(open_ch);
                let r = &spec[open_ch.len_utf8()..];
                // The substitution *pattern* half: a trailing `$` is the anchor,
                // never `$/`, since the delimiter always separates pattern from
                // replacement (`s/foo$/.bar/`). Use the subst-pattern scanner so
                // the separator is not swallowed.
                let scan_fn = scan_to_delim;
                if let Some((pattern, after_pat)) = scan_fn(r, open_ch, close_ch, is_paired) {
                    let r2 = if is_paired {
                        let (r2, _) = ws(after_pat)?;
                        r2.strip_prefix(open_ch).unwrap_or(r2)
                    } else {
                        after_pat
                    };
                    let replacement_scan = if is_paired && !r2.starts_with(open_ch) {
                        None
                    } else {
                        scan_replacement(r2, open_ch, close_ch, is_paired)
                    };
                    if replacement_scan.is_none() && !is_paired && delim_commits_to_regex(open_ch) {
                        return Err(malformed_replacement_error(close_ch).or_at(r2));
                    }
                    if let Some((replacement, rest)) = replacement_scan {
                        reject_trailing_p5_modifiers(rest)?;
                        if open_ch != '\'' {
                            refuse_interpolated(replacement, r2)?;
                        }
                        let pattern_raw = pattern;
                        let pattern = apply_inline_match_adverbs(pattern.to_string(), &adverbs);
                        validate_regex_pattern_or_perror(
                            &pattern,
                            pattern_raw,
                            r,
                            RegexHome::Substitution(close_ch),
                        )?;
                        return Ok((
                            rest,
                            subst_expr(
                                true,
                                (pattern_raw, r),
                                pattern,
                                replacement.to_string(),
                                &adverbs,
                                None,
                            )?,
                        ));
                    }
                    // Bracketing `ss[pattern] = replacement` assignment form.
                    if is_paired {
                        // `ss[pattern] op= value`
                        if let Some(assigned) = super::subst::compound_assignment(
                            after_pat,
                            true,
                            (pattern, r),
                            close_ch,
                            &adverbs,
                        )? {
                            return Ok(assigned);
                        }
                        let (after_pat_ws, _) = ws(after_pat)?;
                        if let Some(after_eq) = after_pat_ws.strip_prefix('=')
                            && !after_eq.starts_with('=')
                        {
                            // The replacement is a thunk evaluated per match,
                            // as for `s[pattern] = EXPR`.
                            let (after_eq_ws, _) = ws(after_eq)?;
                            let (rest, replacement_expr) = expression_no_word_logical(after_eq_ws)?;
                            let pattern_raw = pattern;
                            let pattern = apply_inline_match_adverbs(pattern.to_string(), &adverbs);
                            validate_regex_pattern_or_perror(
                                &pattern,
                                pattern_raw,
                                r,
                                RegexHome::Substitution(close_ch),
                            )?;
                            return Ok((
                                rest,
                                subst_expr(
                                    true,
                                    (pattern_raw, r),
                                    pattern,
                                    String::new(),
                                    &adverbs,
                                    Some(Box::new(SubstThunk::assign(replacement_expr))),
                                )?,
                            ));
                        }
                    }
                    if is_paired && delim_commits_to_regex(open_ch) {
                        return Err(missing_assignment_error(after_pat));
                    }
                } else if delim_commits_to_regex(open_ch) {
                    return Err(unterminated::error(r, RegexHome::Substitution(close_ch)));
                }
            }
        }
    }

    // s with arbitrary delimiter: s/pattern/replacement/, s^pattern^replacement^, etc.
    // Also supports adverbs: s:mm/pattern/replacement/, s:i:g/pattern/replacement/
    // A declared `s` (of any kind) is handled by the `quote_lang_shadowed` check
    // at the top of this function, including its `s:g/.../.../` adverb exception.
    if let Some(after_s) = input.strip_prefix('s')
        && !after_s.is_empty()
    {
        // Parse optional adverbs between s and delimiter
        let has_adverbs = starts_with_adverb(after_s);
        let (spec, adverbs) = if has_adverbs {
            parse_match_adverbs(after_s, "s").map_err(|error| error.or_at(input))?
        } else {
            (after_s, MatchAdverbs::default())
        };
        // Allow whitespace between adverbs and delimiter (e.g. s:Perl5 /pattern/)
        let pre_ws_len = spec.len();
        let spec = ws(spec)?.0;
        let had_ws = spec.len() != pre_ws_len;
        if let Some(open_ch) = spec.chars().next() {
            // `(` is only a delimiter after whitespace (`s(a)` is a call).
            // `:` is never a delimiter -- see the matching comment on `ss`'s
            // `is_delim` above (#8363).
            let is_delim = !open_ch.is_alphanumeric()
                && (open_ch != '_' || had_ws)
                && open_ch != ':'
                && !open_ch.is_whitespace()
                && (open_ch != '(' || had_ws)
                // (closing bracket: see the first `is_delim` above, #17176)
                && !matches!(open_ch, ')' | ']' | '}')
                && (had_ws || !delim_is_identifier_continuation(spec));
            // Don't treat s.identifier as substitution when the identifier is 2+ chars
            // (likely a method call on bare 's'). Single-char like s.a.b. is still valid regex.
            let looks_like_method =
                !had_ws && open_ch == '.' && spec.len() > 2 && starts_method_name(&spec[1..]);
            if is_delim && !looks_like_method {
                let (close_ch, is_paired) = super::scan::regex_delim_close(open_ch);
                let r = &spec[open_ch.len_utf8()..];
                // The substitution *pattern* half: a trailing `$` is the anchor,
                // never `$/`, since the delimiter always separates pattern from
                // replacement (`s/foo$/.bar/`). Use the subst-pattern scanner so
                // the separator is not swallowed.
                let scan_fn = scan_to_delim;
                if let Some((pattern, after_pat)) = scan_fn(r, open_ch, close_ch, is_paired) {
                    // For paired delimiters, skip optional whitespace and opening delimiter
                    let r2 = if is_paired {
                        let (r2, _) = ws(after_pat)?;
                        r2.strip_prefix(open_ch).unwrap_or(r2)
                    } else {
                        after_pat
                    };
                    let replacement_scan = if is_paired && !r2.starts_with(open_ch) {
                        None
                    } else {
                        scan_replacement(r2, open_ch, close_ch, is_paired)
                    };
                    if replacement_scan.is_none() && !is_paired && delim_commits_to_regex(open_ch) {
                        return Err(malformed_replacement_error(close_ch).or_at(r2));
                    }
                    if let Some((replacement, rest)) = replacement_scan {
                        if !is_paired
                            && open_ch == '-'
                            && (has_unescaped_statement_boundary(pattern)
                                || has_unescaped_statement_boundary(replacement))
                        {
                            return Err(PError::expected("substitution"));
                        }
                        // Reject obsolete Perl 5 trailing flags on substitution
                        // (`s/a/b/i` -> use `s:i/a/b/`), mirroring `m//`.
                        reject_trailing_p5_modifiers(rest)?;
                        if open_ch != '\'' {
                            refuse_interpolated(replacement, r2)?;
                        }
                        let pattern_raw = pattern;
                        let pattern = apply_inline_match_adverbs(pattern.to_string(), &adverbs);
                        validate_regex_pattern_or_perror(
                            &pattern,
                            pattern_raw,
                            r,
                            RegexHome::Substitution(close_ch),
                        )?;
                        return Ok((
                            rest,
                            subst_expr(
                                true,
                                (pattern_raw, r),
                                pattern,
                                replacement.to_string(),
                                &adverbs,
                                None,
                            )?,
                        ));
                    }
                    let (after_pat_ws, _) = ws(after_pat)?;
                    // `s[pattern] op= value`
                    if let Some(assigned) = super::subst::compound_assignment(
                        after_pat,
                        true,
                        (pattern, r),
                        close_ch,
                        &adverbs,
                    )? {
                        return Ok(assigned);
                    }
                    if let Some(after_eq) = after_pat_ws.strip_prefix('=') {
                        // The replacement is always the expression, even a lone
                        // literal: `s{a} = q{$x}` assigns the string `$x` as
                        // written, uninterpolated, and `.AST` keeps the
                        // `Assignment` and the expression.
                        if !is_paired && open_ch == '-' && has_unescaped_statement_boundary(pattern)
                        {
                            return Err(PError::expected("substitution"));
                        }
                        let (after_eq_ws, _) = ws(after_eq)?;
                        // Item-assignment precedence: `s{p} = "" and f()` assigns
                        // only `""`; `and f()` belongs to the enclosing statement.
                        let (rest, replacement_expr) = expression_no_word_logical(after_eq_ws)?;
                        // Compiling to a `Subst` node (rather than
                        // `$_ = $_.subst(...)`) makes the expression
                        // value the proper Match / List-of-Match result (so e.g.
                        // `+(s:g[(\w)] = $0 x 2)` yields the match count) and sets
                        // `$/` to a List under `:g`.
                        let pattern_raw = pattern;
                        let p = apply_inline_match_adverbs(pattern.to_string(), &adverbs);
                        validate_regex_pattern_or_perror(
                            &p,
                            pattern_raw,
                            r,
                            RegexHome::Substitution(close_ch),
                        )?;
                        let pattern = p;
                        // Carry the RHS expression itself: it is compiled as a
                        // thunk evaluated once per match with `$/`, `$0`, ...
                        // bound to that match (see `Expr::Subst::replacement_thunk`).
                        return Ok((
                            rest,
                            subst_expr(
                                true,
                                (pattern_raw, r),
                                pattern,
                                String::new(),
                                &adverbs,
                                Some(Box::new(SubstThunk::assign(replacement_expr))),
                            )?,
                        ));
                    }
                    if is_paired && delim_commits_to_regex(open_ch) {
                        return Err(missing_assignment_error(after_pat));
                    }
                } else if delim_commits_to_regex(open_ch) {
                    return Err(unterminated::error(r, RegexHome::Substitution(close_ch)));
                }
            }
        }
    }

    // S/pattern/replacement/ — non-destructive substitution
    // Supports adverbs before the delimiter: S:i/.../.../
    // A declared `S` is handled by the `quote_lang_shadowed` check at the top of
    // this function.
    if let Some(after_s) = input.strip_prefix('S') {
        let (spec, adverbs) =
            parse_match_adverbs(after_s, "S").map_err(|error| error.or_at(input))?;
        // Allow whitespace between adverbs and the delimiter (e.g.
        // `S:g /pattern/replacement/`), mirroring the lowercase `s` parser.
        let pre_ws_len = spec.len();
        let spec = ws(spec)?.0;
        let had_ws = spec.len() != pre_ws_len;
        if let Some(open_ch) = spec.chars().next() {
            // `(` is only a delimiter after whitespace (`S(a)` is a call).
            // `:` is never a delimiter -- see the matching comment on `ss`'s
            // `is_delim` above (#8363).
            let is_delim = !open_ch.is_alphanumeric()
                && (open_ch != '_' || had_ws)
                && open_ch != ':'
                && !open_ch.is_whitespace()
                && (open_ch != '(' || had_ws)
                // (closing bracket: see the first `is_delim` above, #17176)
                && !matches!(open_ch, ')' | ']' | '}')
                && (had_ws || !delim_is_identifier_continuation(spec));
            let looks_like_method =
                !had_ws && open_ch == '.' && spec.len() > 2 && starts_method_name(&spec[1..]);
            if is_delim && !looks_like_method {
                let (close_ch, is_paired) = super::scan::regex_delim_close(open_ch);
                let r = &spec[open_ch.len_utf8()..];
                // The substitution *pattern* half: a trailing `$` is the anchor,
                // never `$/`, since the delimiter always separates pattern from
                // replacement (`s/foo$/.bar/`). Use the subst-pattern scanner so
                // the separator is not swallowed.
                let scan_fn = scan_to_delim;
                if let Some((pattern, after_pat)) = scan_fn(r, open_ch, close_ch, is_paired) {
                    let r2 = if is_paired {
                        let (r2, _) = ws(after_pat)?;
                        r2.strip_prefix(open_ch).unwrap_or(r2)
                    } else {
                        after_pat
                    };
                    let replacement_scan = if is_paired && !r2.starts_with(open_ch) {
                        None
                    } else {
                        scan_replacement(r2, open_ch, close_ch, is_paired)
                    };
                    if replacement_scan.is_none() && !is_paired && delim_commits_to_regex(open_ch) {
                        return Err(malformed_replacement_error(close_ch).or_at(r2));
                    }
                    if let Some((replacement, rest)) = replacement_scan {
                        if !is_paired
                            && open_ch == '-'
                            && (has_unescaped_statement_boundary(pattern)
                                || has_unescaped_statement_boundary(replacement))
                        {
                            return Err(PError::expected("substitution"));
                        }
                        reject_trailing_p5_modifiers(rest)?;
                        if open_ch != '\'' {
                            refuse_interpolated(replacement, r2)?;
                        }
                        let pattern_raw = pattern;
                        let pattern = apply_inline_match_adverbs(pattern.to_string(), &adverbs);
                        validate_regex_pattern_or_perror(
                            &pattern,
                            pattern_raw,
                            r,
                            RegexHome::Substitution(close_ch),
                        )?;
                        return Ok((
                            rest,
                            subst_expr(
                                false,
                                (pattern_raw, r),
                                pattern,
                                replacement.to_string(),
                                &adverbs,
                                None,
                            )?,
                        ));
                    }
                    let (after_pat_ws, _) = ws(after_pat)?;
                    // `S[pattern] op= value`
                    if let Some(assigned) = super::subst::compound_assignment(
                        after_pat,
                        false,
                        (pattern, r),
                        close_ch,
                        &adverbs,
                    )? {
                        return Ok(assigned);
                    }
                    if let Some(after_eq) = after_pat_ws.strip_prefix('=') {
                        // A lone literal is an expression too (see the `s` form).
                        if !is_paired && open_ch == '-' && has_unescaped_statement_boundary(pattern)
                        {
                            return Err(PError::expected("substitution"));
                        }
                        // Expression-based replacement (e.g. S[(o)] = $0.uc).
                        // Item-assignment precedence: stop before `and`/`or`/...
                        let (after_eq_ws, _) = ws(after_eq)?;
                        let (rest, replacement_expr) = expression_no_word_logical(after_eq_ws)?;
                        // Carry the RHS expression as a thunk evaluated once per
                        // match with `$/`, `$0`, ... bound to that match.
                        // Crucially this does NOT rebind `$_` (it stays the
                        // surrounding topic) nor steal the enclosing block's
                        // placeholder parameters (`$^a`) -- both of which the
                        // AnonSub `.subst` lowering would incorrectly do. Mirrors
                        // the destructive `s[pattern] = expr` path above.
                        let pattern_raw = pattern;
                        let pattern = apply_inline_match_adverbs(pattern.to_string(), &adverbs);
                        validate_regex_pattern_or_perror(
                            &pattern,
                            pattern_raw,
                            r,
                            RegexHome::Substitution(close_ch),
                        )?;
                        return Ok((
                            rest,
                            subst_expr(
                                false,
                                (pattern_raw, r),
                                pattern,
                                String::new(),
                                &adverbs,
                                Some(Box::new(SubstThunk::assign(replacement_expr))),
                            )?,
                        ));
                    }
                    if is_paired && delim_commits_to_regex(open_ch) {
                        return Err(missing_assignment_error(after_pat));
                    }
                } else if delim_commits_to_regex(open_ch) {
                    return Err(unterminated::error(r, RegexHome::Substitution(close_ch)));
                }
            }
        }
    }

    // tr[:adverbs]/from/to/ or TR[:adverbs]/from/to/
    // Supports arbitrary delimiters: tr/.../.../  tr|...|...|  tr[...][...]  tr{...}{...}
    let is_tr_upper = input.starts_with("TR");
    if let Some(r) = input
        .strip_prefix("tr")
        .or_else(|| input.strip_prefix("TR"))
        .and_then(parse_trans_adverbs)
    {
        let TransHead {
            rest: r,
            open: open_ch,
            close: close_ch,
            is_paired,
            delete,
            complement,
            squash,
            adverbs,
        } = r;
        if let Some(end) = super::trans::trans_half_end(r, close_ch) {
            let from = &r[..end];
            let from_source = r;
            let r = &r[end + close_ch.len_utf8()..]; // skip close delimiter
            // For paired delimiters, skip optional whitespace and open delimiter of second part
            let r = if is_paired {
                let r = r.trim_start();
                if let Some(r2) = r.strip_prefix(|c: char| c == open_ch) {
                    r2
                } else {
                    r
                }
            } else {
                r
            };
            let Some(rend) = super::trans::trans_half_end(r, close_ch) else {
                return Err(PError::fatal(format!(
                    "X::Comp::AdHoc: Malformed replacement part; couldn't find final {close_ch}"
                ))
                .or_at(r));
            };
            let to = &r[..rend];
            let rest = &r[rend + close_ch.len_utf8()..];
            check_ranges(from, from_source)?;
            check_ranges(to, r)?;
            if is_tr_upper {
                reject_trailing_p5_modifiers(rest)?;
            }
            return Ok((
                rest,
                Expr::Transliterate {
                    from: process_trans_escapes(from, from_source)?,
                    to: process_trans_escapes(to, r)?,
                    delete,
                    complement,
                    squash,
                    non_destructive: is_tr_upper,
                    adverbs,
                },
            ));
        }
        if delim_commits_to_regex(open_ch) {
            return Err(PError::fatal(format!(
                "X::Comp::AdHoc: Couldn't find terminator {close_ch}"
            ))
            .or_at(&r[r.len()..]));
        }
    }

    // m/pattern/ or m{pattern} or m[pattern]
    // m with arbitrary delimiter: m/.../, m{...}, m[...], m^...^, m!...!, etc.
    // Also allow modifiers before delimiter: m:2x/.../, m:x(2)/.../, m:g:i/.../
    // A declared `m` is handled by the `quote_lang_shadowed` check at the top of
    // this function (which, unlike the old `is_user_declared_sub("m")` guard,
    // still lets the unambiguous adverb form `m:i/.../` through).
    if let Some(after_m) = input.strip_prefix('m')
        && !after_m.starts_with_fat_arrow()
        && !after_m.starts_with("::")
    {
        let (spec, mut adverbs) =
            parse_match_adverbs(after_m, "m").map_err(|error| error.or_at(input))?;
        // `m:x(2)(a)`: after a `:` adverb, `(` is a delimiter too (#22962).
        // A compact one (`ms(...)`) is not: that is a call.
        let mut had_adverb = spec.len() != after_m.len();
        let mut spec = parse_compact_match_adverbs(spec, &mut adverbs);
        // `ms:g/.../`: the compact form takes adverbs of its own.
        if !had_adverb && adverbs.sigspace && spec.starts_with(':') {
            let after = spec;
            (spec, adverbs) =
                parse_match_adverbs(after, "m").map_err(|error| error.or_at(input))?;
            adverbs.sigspace = true;
            had_adverb = spec.len() != after.len();
        }
        let pre_ws_len = spec.len();
        let (spec, _) = ws(spec)?;
        let had_ws = spec.len() != pre_ws_len || had_adverb;
        // After stripping whitespace, check if this is a fat arrow pair (e.g., `m => 1000`).
        // The initial `=>` check above only catches `m=>` without whitespace.
        if spec.starts_with_fat_arrow() {
            return Err(PError::expected("regex literal"));
        }
        if let Some(open_ch) = spec.chars().next() {
            // `(` is only a delimiter after whitespace — `m(9)` / `mm(9)` are
            // calls to user routines named `m` / `mm`, never a regex.
            // `:` is never a delimiter -- see the matching comment on `ss`'s
            // `is_delim` in this file (#8363).
            let is_delim = !open_ch.is_alphanumeric()
                && (open_ch != '_' || had_ws)
                && open_ch != ':'
                && !open_ch.is_whitespace()
                && (open_ch != '(' || had_ws)
                // (closing bracket: see the first `is_delim` above, #17176)
                && !matches!(open_ch, ')' | ']' | '}')
                && (had_ws || !delim_is_identifier_continuation(spec));
            if is_delim {
                let (close_ch, is_paired) = super::scan::regex_delim_close(open_ch);
                let r = &spec[open_ch.len_utf8()..];
                let scan_result = scan_pattern(r, open_ch, close_ch, is_paired);
                if let Some((pattern, rest)) = scan_result {
                    // Disambiguate `m-foo` style identifiers (e.g., user-defined
                    // callable names like `m-bar`) from `m-...-` regex literals.
                    // If the `-`-delimited candidate spans a statement boundary,
                    // treat it as a non-match and let identifier parsing handle it.
                    if !is_paired && open_ch == '-' && has_unescaped_statement_boundary(pattern) {
                        return Err(PError::expected("regex literal"));
                    }
                    // Detect obsolete Perl 5 trailing modifiers (e.g., m/pattern/i)
                    reject_trailing_p5_modifiers(rest)?;
                    let source_pattern = pattern.to_string();
                    let unit_base = crate::parser::primary::fragment_attempts::unit_offset(pattern);
                    let pattern = apply_inline_match_adverbs(source_pattern.clone(), &adverbs);
                    validate_regex_pattern_or_perror(
                        &pattern,
                        &source_pattern,
                        r,
                        RegexHome::Quote(open_ch, close_ch),
                    )?;
                    // m// always matches against $_ (unlike rx//)
                    let regex_val = if adverbs_need_value(&adverbs) {
                        build_regex_with_adverbs(pattern, &adverbs)
                    } else {
                        RegexLit::plain(pattern)
                    };
                    if let Some(tree_adverbs) = rakuast_regex_adverbs(&adverbs, true)
                        && let Some(mut tree) = regex_tree_in_unit(
                            &source_pattern,
                            false,
                            adverbs.sigspace,
                            unit_base,
                            r,
                        )?
                    {
                        tree.match_immediately = true;
                        tree.adverbs = tree_adverbs;
                        let regex_val = regex_val.with_source_tree(tree.clone());
                        if let Some(dynamic) = dynamic_match_expr(&regex_val, &mut adverbs) {
                            return Ok((rest, dynamic));
                        }
                        return Ok((
                            rest,
                            Expr::MatchRegexTree {
                                value: regex_val,
                                tree,
                            },
                        ));
                    }
                    if let Some(dynamic) = dynamic_match_expr(&regex_val, &mut adverbs) {
                        return Ok((rest, dynamic));
                    }
                    return Ok((rest, Expr::MatchRegex(regex_val)));
                }
                if delim_commits_to_regex(open_ch) {
                    return Err(unterminated::error(r, RegexHome::Quote(open_ch, close_ch)));
                }
            }
        }
    }

    // `//` with nothing after it that could be a right operand is an empty
    // regex, which rakudo rejects as X::Syntax::Regex::NullRegex (`"a" ~~ //`,
    // `EVAL '//'`). Followed by a term it may still be the defined-or infix,
    // which a caller trying a term first reaches by backtracking
    // (`END { … } // ""`), so that case declines as before.
    if let Some(after) = input.strip_prefix("//")
        && after
            .trim_start()
            .chars()
            .next()
            .is_none_or(|c| matches!(c, ';' | '}' | ')' | ']' | ','))
    {
        return Err(crate::parser::stmt::class::null_regex_error().or_at(after));
    }
    // Bare /pattern/
    if let Some(r) = input.strip_prefix('/') {
        match scan_pattern(r, '/', '/', false) {
            Some((pattern, rest)) if !pattern.is_empty() => {
                reject_trailing_p5_modifiers(rest)?;
                validate_regex_pattern_or_perror(pattern, pattern, r, RegexHome::Slashes)?;
                let value = RegexLit::plain(pattern.to_string());
                let regex = static_regex_expr(value, pattern, pattern, r)?;
                // The engine takes `<>`, for which there is no tree.
                if matches!(regex, Expr::Literal(_))
                    && let Some(error) = unterminated::refused(r, RegexHome::Slashes)
                {
                    return Err(error);
                }
                return Ok((rest, regex));
            }
            // `regex_lit` is only reached in *term* position, where a leading
            // `/` cannot be division — so running off the end of the input here
            // is an unterminated regex, not a reason to backtrack.
            None => return Err(unterminated::error(r, RegexHome::Slashes)),
            _ => {}
        }
    }

    Err(PError::expected("regex literal"))
}

/// Parse a version literal: v5.26.1, v6.c, v6c, v6.d.2
pub(in crate::parser::primary) fn version_lit(input: &str) -> PResult<'_, Expr> {
    let (rest, _) = parse_char(input, 'v')?;
    // Must start with a digit (v6c is valid, but vtest is an identifier)
    if rest.is_empty() || !rest.as_bytes()[0].is_ascii_digit() {
        return Err(PError::expected("version number"));
    }
    // A version literal's parts are digits, dots, and short alpha markers
    // (`v6.c`, `v6c`), with `*`/`+` wildcards. `-` and `_` are NOT version
    // separators — `-` is an identifier joiner, so `v4-split` is the ordinary
    // identifier `v4-split`, not the version `v4` minus `split`. (Raku matches
    // the longest identifier first.)
    let (rest, version) = take_while1(rest, |c: char| {
        c.is_alphanumeric() || matches!(c, '_' | '.' | '*' | '+')
    })?;
    // A `+` ends the literal: `v1.2+.plus` calls a method.
    let (version, rest) = match version.find('+') {
        Some(at) => (&version[..=at], &input[2 + at..]),
        None => (version, rest),
    };
    // `v1..v2` is the range `v1 .. v2`: a version's parts are separated by a
    // single dot, so the run ends where `..` begins.
    let (version, rest) = match version.find("..") {
        Some(at) => (&version[..at], &input[1 + at..]),
        None => (version, rest),
    };
    // A v-plus-digits spelling is also a valid routine identifier. When it is
    // immediately followed by call parentheses, let the identifier parser
    // handle it so declared routines such as `sub v1 {}; v1()` win, and an
    // undeclared `v1()` receives the normal undeclared-routine diagnostic.
    if !version.contains(['.', '*', '+']) && rest.starts_with('(') {
        return Err(PError::expected("version number"));
    }
    // If the version chars are immediately followed by an identifier joiner
    // (`-` / `'`) leading into another word char, the whole run is one
    // identifier (`v4-split`, `v1'foo`), not a version term — reject so the
    // identifier parser handles it.
    if let Some(after) = rest.strip_prefix(['-', '\''])
        && after.starts_with(|c: char| c.is_ascii_alphanumeric() || c == '_')
    {
        return Err(PError::expected("version number"));
    }
    // Don't consume trailing '.' — it's likely a method call (e.g. v1.2.3.WHAT)
    // But only if the char after '.' is uppercase (method) or not alphanumeric
    let (version, rest) = if let Some(stripped) = version.strip_suffix('.') {
        // Check what follows: if it's an uppercase letter, it's a method call
        let after = &input[1 + version.len()..];
        if after.is_empty()
            || after.starts_with(|c: char| c.is_ascii_uppercase() || !c.is_ascii_alphanumeric())
        {
            (stripped, &input[1 + version.len() - 1..])
        } else {
            (version, rest)
        }
    } else {
        (version, rest)
    };
    // A trailing `-` that is NOT followed by a word char is Raku's version
    // "minus" marker (`v1.2.3-`, `v5.2-` — scopes a smart-match to the whole
    // version). The identifier-joiner case (`-` before a word char, `v4-split`)
    // already returned Err above, so a `-` reaching here is always the marker.
    // Consume it into the version string so `parse_version_string` records the
    // flag. (`rest` is a suffix of `input`, so its offset is `len - rest.len()`.)
    let (version, rest) = if let Some(after_minus) = rest.strip_prefix('-') {
        let minus_off = input.len() - rest.len();
        (&input[1..=minus_off], after_minus)
    } else {
        (version, rest)
    };
    // `v33 => False` is a pair whose key is the bareword `v33` (the fat-arrow
    // operator quotes a preceding identifier), not the version literal `v33`.
    if rest.trim_start_matches([' ', '\t']).starts_with_fat_arrow()
        && version.bytes().all(|b| b.is_ascii_alphanumeric())
    {
        return Err(PError::expected("version number"));
    }
    Ok((rest, Expr::Literal(crate::ast::Literal::version(version))))
}

/// Parse a topicalized method call: .say, .uc, .defined, etc.
pub(in crate::parser::primary) fn topic_method_call(input: &str) -> PResult<'_, Expr> {
    if !input.starts_with('.') || input.starts_with("..") {
        return Err(PError::expected("topic method call"));
    }
    let r = &input[1..];
    // `.::` with no name after it is the same error as the postfix form
    // (`$x.::`) — raku's "Malformed class-qualified postfix call". The topic
    // form never reached that check, so a bare `.::` fell through every
    // alternative and came out as the generic "Confused."
    // (`roast/S12-methods/qualified.t`).
    if let Some(after_colons) = r.strip_prefix("::")
        && !after_colons.starts_with(|c: char| c.is_alphanumeric() || c == '_')
    {
        return Err(PError::malformed(
            "class-qualified postfix call",
            after_colons,
        ));
    }
    // Topic superscript powers use the same postfix syntax as explicit
    // invocants: `.³` means `$_ ** 3`, not a method named `³`. List::Divvy
    // uses this spelling inside a WhateverCode (`map({ .³ })`).
    if let Some((exp, len)) = crate::parser::expr::parse_superscript_exp(r) {
        return Ok((
            &r[len..],
            Expr::Binary {
                left: Box::new(Expr::Var("_".to_string())),
                op: TokenKind::StarStar,
                right: Box::new(Expr::Literal(exp)),
                form: Default::default(),
            },
        ));
    }
    // `.&$c`, `.&(...)`: a callable value applied to the topic, which the
    // postfix loop reads as it does `$x.&$c` (#23182). The block and the named
    // forms are read below.
    if r.starts_with("&$") || r.starts_with("&(") {
        return crate::parser::expr::postfix_expr_continue(input, Expr::Var("_".to_string()));
    }
    // `.Int::abs`: a class-qualified method on the topic, which the postfix
    // loop reads as it does `$x.Int::abs` (#22962).
    if let Ok((after, _)) = crate::parser::parse_result::take_while1(r, |c: char| {
        c.is_alphanumeric() || c == '_' || c == '-'
    }) && after.starts_with("::")
        && after[2..].starts_with(|c: char| c.is_alphabetic() || c == '_')
    {
        return crate::parser::expr::postfix_expr_continue(input, Expr::Var("_".to_string()));
    }
    // .=method — mutating topic method call: $_ = $_.method(args)
    crate::parser::helpers::refuse_dotty_infix(input)?;
    if let Some(stripped) = r.strip_prefix('=') {
        let (r, _) = ws(stripped)?;
        // `.="$name"()`, `.=&f`, `.=[1]`: every call that is no plain method
        // name is read as it is on a written `$_`.
        if !r.starts_with(crate::parser::helpers::is_raku_identifier_start) {
            return crate::parser::expr::parse_dot_assign(r, Expr::Var("_".to_string()));
        }
        if let Ok((r, method_name)) = crate::parser::parse_result::take_while1(r, |c: char| {
            c.is_alphanumeric() || c == '_' || c == '-'
        }) {
            let method_name = method_name.to_string();
            let r_before_ws = r;
            let (r, _) = ws(r)?;
            // Parse optional args
            let (r, args) = if r.starts_with('(') {
                let (r, _) = parse_char(r, '(')?;
                let (r, _) = ws(r)?;
                let (r, args) = parse_call_arg_list(r)?;
                let (r, _) = ws(r)?;
                let (r, _) = parse_char(r, ')')?;
                (r, args)
            } else if r_before_ws.starts_with(':')
                && !r_before_ws.starts_with("::")
                && !r_before_ws.starts_with(":=")
            {
                // Colon-arg form: .=method: arg. The arg list is a comma-list at
                // listop precedence, so each element stops before the loose
                // word-logical ops (`andthen`/`and`/`or`): `.=new: 1 andthen $y`
                // is `(.=new: 1) andthen $y`, not `.=new(1 andthen $y)`.
                let r = &r_before_ws[1..];
                let (r, _) = ws(r)?;
                let (r, first_arg) = crate::parser::expr::listop_arg_expr(r)?;
                let mut args = vec![first_arg];
                let mut r_inner = r;
                loop {
                    let (r2, _) = ws(r_inner)?;
                    if r2.starts_with(':')
                        && !r2.starts_with("::")
                        && let Ok((r3, arg)) = crate::parser::primary::misc::colonpair_expr(r2)
                    {
                        args.push(arg);
                        r_inner = r3;
                        continue;
                    }
                    if !r2.starts_with(',') {
                        r_inner = r2;
                        break;
                    }
                    let r2 = &r2[1..];
                    let (r2, _) = ws(r2)?;
                    let (r2, next) = crate::parser::expr::listop_arg_expr(r2)?;
                    args.push(next);
                    r_inner = r2;
                }
                (r_inner, args)
            } else if r.starts_with(':') && !r.starts_with("::") {
                // Fake-infix adverb form: .=method :key<val>
                let mut args = Vec::new();
                let mut r_inner = r;
                while r_inner.starts_with(':') && !r_inner.starts_with("::") {
                    if let Ok((r2, arg)) = crate::parser::primary::misc::colonpair_expr(r_inner) {
                        args.push(arg);
                        let (r3, _) = ws(r2)?;
                        r_inner = r3;
                    } else {
                        break;
                    }
                }
                (r_inner, args)
            } else {
                (r, Vec::new())
            };
            let method_call = Expr::MethodCall {
                target: Box::new(Expr::Var("_".to_string())),
                name: crate::symbol::Symbol::intern(&method_name),
                args,
                modifier: None,
                quoted: false,
                sugar: false,
            };
            // A leading-dot `.=meth` in *expression* position (e.g. the RHS of an
            // `andthen`/`orelse` chain) is the topic's `.=` in expression form.
            // The whole-container topic write-through (`given @a { .=uc }`) is
            // the *statement* form, which `expr_stmt` builds.
            return Ok((
                r,
                crate::parser::stmt::assign::written_topic_dotty_assignment(method_call),
            ));
        }
    }
    // .++ and .-- — postfix increment/decrement on $_
    if let Some(rest) = r.strip_prefix("++") {
        return Ok((
            rest,
            Expr::spelled(
                Expr::PostfixOp {
                    op: TokenKind::PlusPlus,
                    expr: Box::new(Expr::Var("_".to_string())),
                },
                || crate::ast::spelled::Spelling::TopicPostfix,
            ),
        ));
    }
    if let Some(rest) = r.strip_prefix("--") {
        return Ok((
            rest,
            Expr::spelled(
                Expr::PostfixOp {
                    op: TokenKind::MinusMinus,
                    expr: Box::new(Expr::Var("_".to_string())),
                },
                || crate::ast::spelled::Spelling::TopicPostfix,
            ),
        ));
    }
    // .() — invoke topic as callable
    if r.starts_with('(') {
        let (r, _) = parse_char(r, '(')?;
        let (r, _) = ws(r)?;
        let (r, args) = parse_call_arg_list(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        return Ok((
            r,
            Expr::spelled(
                Expr::CallOn {
                    target: Box::new(Expr::Var("_".to_string())),
                    args,
                },
                || crate::ast::spelled::Spelling::TopicPostfix,
            ),
        ));
    }
    // `.<>` / `.«»` — the zen slice on the topic. There are no keys to parse, so
    // rather than restate the zero-width case (and, after it, the `:k`/`:v`/`:kv`
    // adverbs it may carry), hand the subscript back to the undotted postfix
    // branches by yielding the bare topic with the opener unconsumed: `.<>` is
    // exactly `$_<>`. Test::Describe's `prepare-param($_, %pars).() for .<>` is
    // the shape that found this.
    if r.starts_with("<>") || r.starts_with("\u{ab}\u{bb}") {
        return Ok((r, Expr::Var("_".to_string())));
    }
    // .<key> topical hash/associative lookup: equivalent to $_<key>.
    //
    // `<=` and `<=>` are NOT excluded: a leading dot is only ever a term here,
    // and no term position in Raku can be followed by a comparison operator, so
    // `.<=>` is the key `=` exactly as `%h<=>` is (rakudo agrees). `<<` stays
    // out because it opens the interpolating word quote, which the postfix
    // layer parses.
    if r.starts_with('<') && !r.starts_with("<<") {
        let r2 = &r[1..];
        if let Some(end) = r2.find('>') {
            let content = &r2[..end];
            let keys = split_angle_words(content);
            // `.<...>` is `$_<...>`, so its keys follow the same rule the undotted
            // subscript does: `<...>` is a Q-style word quote, and every
            // non-whitespace character is an ordinary member of a word. This used
            // to be a third, more restrictive hand-written copy of that character
            // set (missing `=`, `(`, `)`, `#`, `,`, ...), so `.<ref-obj-num,>`
            // (PDF::IO::Writer) was not a subscript in any reading and the whole
            // enclosing method failed to parse.
            if !keys.is_empty()
                && keys
                    .iter()
                    .all(|key| !key.is_empty() && key.chars().all(is_angle_subscript_key_char))
            {
                let rest = &r2[end + 1..];
                let index_expr = if keys.len() == 1 {
                    Expr::Literal(crate::ast::Literal::str(keys[0].to_string()))
                } else {
                    Expr::ArrayLiteral(
                        keys.into_iter()
                            .map(|k| Expr::Literal(crate::ast::Literal::str(k.to_string())))
                            .collect(),
                    )
                };
                return Ok((
                    rest,
                    Expr::Index {
                        target: Box::new(Expr::Var("_".to_string())),
                        index: Box::new(index_expr),
                        is_positional: false,
                        spelling: crate::ast::IndexSpelling::TopicAngle,
                    },
                ));
            }
        }
    }
    // `.[]` — the zen slice on the topic ($_[]), same trick as `.<>` above:
    // hand the bare topic back with the bracket unconsumed so the general
    // postfix layer's zen-slice handling (identity, `:exists`/adverb forms,
    // `:=` binding) applies uniformly instead of being duplicated here.
    // CSS::Nested's `:declarations(.[])` is the shape that found this — the
    // `.[index]` branch below always expects at least one index expression,
    // so an immediately-closed `.[]` fell through to "Confused."
    if let Some(bracket_rest) = r.strip_prefix('[')
        && let Ok((after_ws, _)) = ws(bracket_rest)
        && after_ws.starts_with(']')
    {
        return Ok((r, Expr::Var("_".to_string())));
    }
    // .[index] — topicalized index access on $_
    if let Some(r) = r.strip_prefix('[') {
        let (r, _) = ws(r)?;
        // A subscript takes a comma-separated *slice* list, not a single
        // expression: `.[0, 1]` is the topic's two-element slice, exactly like
        // `$_[0, 1]` and `$x.[0, 1]`. `expression` stops at the comma, so the
        // `]` check below failed and the whole term fell through to "Confused"
        // (Test::Async's `Test::Async::Base` writes `|.[0, 1]`).
        let (r, parsed) = crate::parser::expr::parse_bracket_indices_inner(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ']')?;
        return Ok((r, topic_subscript(parsed, true)));
    }
    // `.{}` — the zen slice on the topic ($_{}), same trick as `.[]` above:
    // hand the bare topic back with the brace unconsumed so the general
    // postfix layer's zen-slice handling (identity, `:exists`/adverb forms)
    // applies uniformly instead of being duplicated here. The `.{index}`
    // branch below always expects at least one index expression, so an
    // immediately-closed `.{}` fell through to "Confused."
    if let Some(brace_rest) = r.strip_prefix('{')
        && let Ok((after_ws, _)) = ws(brace_rest)
        && after_ws.starts_with('}')
    {
        return Ok((r, Expr::Var("_".to_string())));
    }
    // .{index} — topicalized hash/associative lookup on $_
    if let Some(r) = r.strip_prefix('{') {
        let (r, _) = ws(r)?;
        let (r, parsed) = crate::parser::expr::parse_bracket_indices_inner(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, '}')?;
        return Ok((r, topic_subscript(parsed, false)));
    }
    // .&foo(...) / .&foo: ... — call a code object/sub with topic as first arg
    if let Some(r) = r.strip_prefix('&') {
        // `.&{ ... }` — an inline block as the callee, called with the topic.
        if r.starts_with('{') {
            let (rest, block) = crate::parser::primary::primary(r)?;
            let mut args = vec![Expr::Var("_".to_string())];
            let rest = if rest.starts_with('(') {
                let (rest, _) = parse_char(rest, '(')?;
                let (rest, _) = ws(rest)?;
                let (rest, call_args) = parse_call_arg_list(rest)?;
                args.extend(call_args);
                let (rest, _) = ws(rest)?;
                let (rest, _) = parse_char(rest, ')')?;
                rest
            } else {
                rest
            };
            return Ok((
                rest,
                Expr::spelled(
                    Expr::CallOn {
                        target: Box::new(block),
                        args,
                    },
                    || crate::ast::spelled::Spelling::TopicPostfix,
                ),
            ));
        }
        // `.&?ROUTINE` / `.&*dyn`: a twigilled code variable as the callee.
        if r.starts_with(['?', '*'])
            && r[1..].starts_with(crate::parser::helpers::is_raku_identifier_start)
        {
            let (rest, callee) = crate::parser::primary::primary(&input[1..])?;
            let mut args = vec![Expr::Var("_".to_string())];
            let rest = if rest.starts_with('(') {
                let (rest, _) = parse_char(rest, '(')?;
                let (rest, _) = ws(rest)?;
                let (rest, call_args) = parse_call_arg_list(rest)?;
                args.extend(call_args);
                let (rest, _) = ws(rest)?;
                let (rest, _) = parse_char(rest, ')')?;
                rest
            } else {
                rest
            };
            return Ok((
                rest,
                Expr::spelled(
                    Expr::CallOn {
                        target: Box::new(callee),
                        args,
                    },
                    || crate::ast::spelled::Spelling::TopicPostfix,
                ),
            ));
        }
        // The callee's name follows the identifier rules, apostrophe joints
        // included (`.&lit'r`).
        let (rest, name) = crate::parser::primary::var::parse_ident_with_hyphens(r)?;
        let mut args = vec![Expr::Var("_".to_string())];
        let rest = if rest.starts_with('(') {
            let (rest, _) = parse_char(rest, '(')?;
            let (rest, _) = ws(rest)?;
            let (rest, call_args) = parse_call_arg_list(rest)?;
            args.extend(call_args);
            let (rest, _) = ws(rest)?;
            let (rest, _) = parse_char(rest, ')')?;
            rest
        } else if let Ok((r2, _)) = ws(rest) {
            if r2.starts_with(':') && !r2.starts_with("::") && !r2.starts_with(":=") {
                let r3 = &r2[1..];
                let (r3, _) = ws(r3)?;
                let (r3, first_arg) = expression(r3)?;
                args.push(first_arg);
                let mut r_inner = r3;
                loop {
                    let (r4, _) = ws(r_inner)?;
                    if !r4.starts_with(',') {
                        break;
                    }
                    let r4 = &r4[1..];
                    let (r4, _) = ws(r4)?;
                    let (r4, next) = expression(r4)?;
                    args.push(next);
                    r_inner = r4;
                }
                r_inner
            } else {
                rest
            }
        } else {
            rest
        };
        return Ok((
            rest,
            Expr::spelled(
                Expr::CallOn {
                    target: Box::new(Expr::CodeVar(name.to_string())),
                    args,
                },
                || crate::ast::spelled::Spelling::TopicPostfix,
            ),
        ));
    }
    // Quoted method name on the topic: ."$method"() / .'method'() — equivalent to
    // $_."$method"(). Mirrors the explicit-invocant path; quoted method names
    // require parenthesized arguments.
    //
    // A modifier may precede the quote (`.?"$name"()`, Red's inflator), exactly as it may on an explicit invocant (`$x.?"$name"()`,
    // which has always parsed). This branch used to run before the modifier
    // was consumed, so the two spellings could not be combined on the topic and
    // the whole enclosing block failed to parse.
    let (r_quote, quoted_modifier) = if let Some(stripped) = r.strip_prefix('^') {
        (stripped, Some('^'))
    } else if let Some(stripped) = r.strip_prefix('?') {
        (stripped, Some('?'))
    } else if let Some(stripped) = r.strip_prefix('+') {
        (stripped, Some('+'))
    } else if let Some(stripped) = r.strip_prefix('*') {
        (stripped, Some('*'))
    } else {
        (r, None)
    };
    if (r_quote.starts_with('"') || r_quote.starts_with('\''))
        && let Some((r, qname)) = crate::parser::expr::parse_called_quoted_method_name(r_quote)?
    {
        let (r, _) = parse_char(r, '(')?;
        let (r, _) = ws(r)?;
        let (r, args) = parse_call_arg_list(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        let topic = Box::new(Expr::Var("_".to_string()));
        return Ok((
            r,
            match qname {
                crate::parser::expr::QuotedMethodName::Static(name) => Expr::MethodCall {
                    target: topic,
                    name: Symbol::intern(&name),
                    args,
                    modifier: quoted_modifier,
                    quoted: true,
                    sugar: false,
                },
                crate::parser::expr::QuotedMethodName::Dynamic(name_expr) => {
                    Expr::DynamicMethodCall {
                        target: topic,
                        name_expr: Box::new(name_expr),
                        args,
                        modifier: quoted_modifier,
                        quoted: true,
                    }
                }
            },
        ));
    }
    // `.+name` / `.*name` call every candidate along the MRO, as on an
    // explicit invocant (`$x.+name`).
    let (r, modifier) = if let Some(stripped) = r.strip_prefix('^') {
        (stripped, Some('^'))
    } else if let Some(stripped) = r.strip_prefix('?') {
        (stripped, Some('?'))
    } else if let Some(stripped) = r.strip_prefix('+') {
        (stripped, Some('+'))
    } else if r.starts_with('*') && !r.starts_with("**") {
        (&r[1..], Some('*'))
    } else {
        (r, None)
    };
    if let Some(m) = modifier {
        crate::parser::expr::reject_modified_non_identifier(m, r)?;
    }
    // Indirect method name held in a variable, on the topic: `.$name`, `.@names`,
    // `.%h<k>`. This mirrors the explicit-invocant postfix path (`$x.$name`), which
    // builds a `DynamicMethodCall` whose `name_expr` is the variable — a Code object
    // there is invoked with the invocant, a Str names the method. The topic form had
    // no such branch, so `{.$function}` (python::itertools, #7954) died in the
    // method-name parse below. `.&name` keeps its own `CallOn`/`CodeVar` path above.
    if r.starts_with(['$', '@', '%']) {
        let (r, name_expr) = crate::parser::primary::primary(r)?;
        let r = consume_unspace(r);
        let topic = || Box::new(Expr::Var("_".to_string()));
        if r.starts_with('(') {
            let (r, _) = parse_char(r, '(')?;
            let (r, _) = ws(r)?;
            let (r, args) = parse_call_arg_list(r)?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, ')')?;
            return Ok((
                r,
                Expr::DynamicMethodCall {
                    target: topic(),
                    name_expr: Box::new(name_expr),
                    args,
                    modifier,
                    quoted: false,
                },
            ));
        }
        return Ok((
            r,
            Expr::DynamicMethodCall {
                target: topic(),
                name_expr: Box::new(name_expr),
                args: Vec::new(),
                modifier,
                quoted: false,
            },
        ));
    }
    // Parse the method name with the proper Raku hyphen rule: a `-` is part of
    // the identifier only when followed by another identifier char, so `.value--`
    // is `.value` followed by postfix `--`, not a method named `value--`.
    let name_start = r;
    let (rest, name) = crate::parser::primary::var::parse_ident_with_hyphens(r)?;
    let name = Symbol::intern(name);
    // Detect illegal space between method name and parens: .method (args) is Confused
    // Raku requires no space between method name and opening paren.
    let mut rest = rest;
    if (rest.starts_with(' ') || rest.starts_with('\t')) && !rest.starts_with('\\') {
        let after_ws = rest.trim_start_matches([' ', '\t']);
        // A `(...)`-delimited set/baggy infix operator on the topic
        // (`for @pairs { .value (elem) $set }`) is an *operator*, not a
        // space-separated call-arg list — see the matching check in
        // postfix/loop_.rs for the explicit-invocant form.
        let is_set_infix_op =
            crate::parser::expr::precedence_meta_ops::starts_with_set_infix_op(after_ws);
        if after_ws.starts_with('(') && !is_set_infix_op {
            // A slang's `methodop` token (Slang::Tuxic's) may take `.method
            // (args)` as a call with the parenthesized arguments.
            if crate::parser::stmt::simple::slang_methodop_takes_spaced_args(name_start, after_ws)?
            {
                rest = after_ws;
            } else {
                return Err(PError::expected_at(
                    "Confused. no space allowed between method name and the left parenthesis",
                    rest,
                ));
            }
        }
    }
    // Handle unspace between method name and parens: .method\ (args)
    let rest = consume_unspace(rest);
    if rest.starts_with('(') {
        let (rest, _) = parse_char(rest, '(')?;
        let (rest, _) = ws(rest)?;
        let (rest, args) = parse_call_arg_list(rest)?;
        let (rest, _) = ws(rest)?;
        let (rest, _) = parse_char(rest, ')')?;
        return Ok((
            rest,
            Expr::MethodCall {
                target: Box::new(Expr::Var("_".to_string())),
                name,
                args,
                modifier,
                quoted: false,
                sugar: true,
            },
        ));
    }
    // Colon-arg syntax: `.method: arg, arg2` -- the same list as
    // `$obj.method: ...`, including its trailing-comma and statement-modifier
    // rules (`.label: :for($id), $text, unless $hide;`, HTML::Component).
    let (r2, _) = ws(rest)?;
    // `.fill :preserve` -- whitespace, then a colonpair: an adverb on the
    // call (`.fill(:preserve)`), as on `$_.fill :preserve`, not the colon
    // argument list (which read `preserve` as a bareword argument, Cairo).
    if r2.len() < rest.len()
        && r2.starts_with(':')
        && !r2.starts_with("::")
        && let Ok((after, first)) = crate::parser::primary::misc::colonpair_expr(r2)
    {
        let mut args = vec![first];
        let mut r_inner = after;
        loop {
            let (r3, _) = ws(r_inner)?;
            if r3.len() < r_inner.len()
                && r3.starts_with(':')
                && !r3.starts_with("::")
                && let Ok((r4, arg)) = crate::parser::primary::misc::colonpair_expr(r3)
            {
                args.push(arg);
                r_inner = r4;
                continue;
            }
            break;
        }
        return Ok((
            r_inner,
            Expr::MethodCall {
                target: Box::new(Expr::Var("_".to_string())),
                name,
                args,
                modifier,
                quoted: false,
                sugar: true,
            },
        ));
    }
    if r2.starts_with(':') && !r2.starts_with("::") && !r2.starts_with(":=") {
        let (r_inner, args) =
            crate::parser::stmt::assign::parse_colon_args_with(r2, parse_colon_method_arg)?;
        return Ok((
            r_inner,
            Expr::MethodCall {
                target: Box::new(Expr::Var("_".to_string())),
                name,
                args,
                modifier,
                quoted: false,
                sugar: true,
            },
        ));
    }
    Ok((
        rest,
        Expr::MethodCall {
            target: Box::new(Expr::Var("_".to_string())),
            name,
            args: Vec::new(),
            modifier,
            quoted: false,
            sugar: true,
        },
    ))
}

/// Whether a method name of two characters or more starts `input`: after a
/// `.` it reads as a call on a bare `s`, where one character is a pattern
/// (`s.a.b.`).
// Cost: O(1).
fn starts_method_name(input: &str) -> bool {
    let mut chars = input.chars();
    chars.next().is_some_and(|c| c.is_alphabetic() || c == '_')
        && chars
            .next()
            .is_some_and(|c| c.is_alphanumeric() || c == '_' || c == '-')
}
