use crate::ast::Expr;
use crate::ast::parsed::{WordItem, WordSource};
use crate::ast::spelled::Spelling;
use crate::parser::helpers::{is_non_breaking_space, split_angle_words};
use crate::parser::parse_result::{PError, PResult};
use crate::parser::primary::quote_adverbs::QuoteFlags;
use crate::parser::primary::string::parse_quotewords_quoted_atom;
use crate::symbol::Symbol;

use super::allomorph::{angle_number_term, angle_word_is_numeric_literal, angle_word_literal};

/// Parse a < > quote-word list.
pub fn angle_list(input: &str) -> PResult<'_, Expr> {
    parse_quote_word_list(input, "<", ">", true, false)
}

/// A `<…>` word list in term position. Unlike [`angle_list`], whose callers
/// want the plain expression (an `is trait<arg>` argument), it keeps the raw
/// text between the brackets when the parse asks for spellings (ADR-12199): RakuAST
/// writes `<a b  c>` as `QuotedString(processors => <words val>, segments =>
/// ("a b  c",))`. A single numeric literal (`<1/2>`, `<1+2i>`) is a number
/// term, not a quote, and keeps no spelling.
pub fn angle_term(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = angle_list(input)?;
    // `input` is `<` + content + `>` + `rest`.
    let content = &input[1..input.len() - rest.len() - 1];
    if matches!(expr, Expr::Literal(_)) && angle_word_is_numeric_literal(content) {
        return Ok((rest, expr));
    }
    Ok((
        rest,
        Expr::spelled(without_comma_operator(expr), || {
            Spelling::Words(content.into())
        }),
    ))
}

/// The words of a quote are a list of their own: a declared `infix:<,>`, which
/// a comma list calls, takes no part in it.
// Cost: O(1) unless some infix is declared; then O(s + n), s = enclosing parser
// scopes, n = words.
fn without_comma_operator(expr: Expr) -> Expr {
    match expr {
        Expr::ArrayLiteral(words)
            if words.len() > 1
                && crate::parser::expr::any_user_infix()
                && crate::parser::stmt::simple::is_user_defined_infix(",") =>
        {
            Expr::MethodCall {
                target: Box::new(Expr::BareWord("List".to_string())),
                name: Symbol::intern("new"),
                args: words,
                modifier: None,
                quoted: false,
                sugar: Default::default(),
            }
        }
        expr => expr,
    }
}

/// Parse a « » quote-word list.
pub fn french_quote_list(input: &str) -> PResult<'_, Expr> {
    parse_quote_word_list(input, "«", "»", false, true)
}

/// Parse a << >> quote-word list.
pub fn double_angle_list(input: &str) -> PResult<'_, Expr> {
    parse_quote_word_list(input, "<<", ">>", false, true)
}

/// A `«…»` term; see [`angle_term`].
pub fn french_quote_term(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = french_quote_list(input)?;
    Ok((rest, without_comma_operator(expr)))
}

/// A `<<…>>` term; see [`angle_term`].
pub fn double_angle_term(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = double_angle_list(input)?;
    Ok((rest, without_comma_operator(expr)))
}

/// The source of a `«…»` / `<<…>>` list or interpolating angle subscript: the
/// raw text as `processors => <quotewords val>`; one that interpolates or
/// quotes a word also has segments.
fn quotewords_source(content: &str, delimiter: Option<char>) -> WordSource {
    if crate::parser::primary::string::word_quote_text_is_plain(content) {
        WordSource::Plain {
            quotewords: true,
            text: content.into(),
        }
    } else {
        WordSource::Interpolating {
            text: content.into(),
            delimiter,
            interpolates: true,
        }
    }
}

fn parse_quote_word_list<'a>(
    input: &'a str,
    open: &str,
    close: &str,
    reject_lt_operators: bool,
    quoted_words: bool,
) -> PResult<'a, Expr> {
    let Some(input) = input.strip_prefix(open) else {
        return Err(PError::expected("quote-word list"));
    };
    // `<->` is the arrow of a block with writable parameters, not the word `-`.
    // Any other word may start with a hyphen: `<-1/0>`, `<-½>`, `<- a - b ->`.
    //
    // A leading `=` is NOT rejected: this parser only runs in *term* position
    // (the infix `<`/`<=`/`<=>` operators are parsed elsewhere, after a term),
    // where `<=>`, `<==>`, `<=foo>` are ordinary quote-words (`'='`, `'=='`,
    // `'=foo'`) — matching Rakudo. Rejecting `=` broke both the bare word-quote
    // `<=>` and the hash subscript `%h<=>`.
    if reject_lt_operators && input.starts_with("->") {
        return Err(PError::expected("angle list"));
    }
    let end = if quoted_words {
        find_quote_word_close(input, open, close)
    } else if close == ">" {
        find_nested_angle_close(input)
    } else {
        input.find(close)
    };
    let Some(end) = end else {
        crate::parser::unclosed::quote(
            if open == "<" {
                "quote words"
            } else {
                crate::parser::unclosed::SHELL_WORDS
            },
            input,
        );
        return Err(PError::expected("closing quote-word delimiter"));
    };
    let content = &input[..end];
    let rest = &input[end + close.len()..];
    // A bare *empty* `<>` is the obsolete Perl diamond. `< >` (with whitespace)
    // is a legal empty `List`, so only the truly-empty form errors.
    if reject_lt_operators && content.is_empty() {
        return Err(crate::parser::parse_result::PError::obsolete_at(
            "<>",
            "lines() to read input, ('') to represent a null string or () to \
             represent an empty list",
            input,
        ));
    }
    if reject_lt_operators && content == "STDIN" {
        return Err(crate::parser::parse_result::PError::obsolete_at(
            "<STDIN>",
            "$*IN.lines (or add whitespace to suppress warning)",
            input,
        ));
    }
    if quoted_words {
        let items = split_quotish_words(content, Some((open, close)))?;
        return Ok((
            rest,
            crate::rakuast::word_list_expr(
                items,
                true,
                quotewords_source(content, open.chars().next()),
            ),
        ));
    }
    Ok((rest, angle_words_expr(content)))
}

/// The term a plain `<…>` quote-word list with bracket content `content`
/// evaluates to: one allomorph (or a numeric literal term) for a single word,
/// a list for several.
// Cost: O(n), n = length of `content`.
pub fn angle_words_expr(content: &str) -> Expr {
    let glued = glue_nested_angle_whitespace(content);
    let words = split_angle_words(&glued);
    if words.len() == 1 {
        // `<...>` is quote-words, and quote-words always yield the *allomorph*
        // (IntStr, RatStr, NumStr, ComplexStr). The only exceptions are Raku's
        // dedicated numeric literal terms `<nu/de>` and `<re±im i>`, which the
        // grammar recognises solely when the bracket content is exactly that
        // literal — padding whitespace disqualifies it. So build the allomorph
        // first and unwrap it only for a genuine literal term, which is what
        // makes `<42/10>` a Rat but `< 42/10 >` a RatStr.
        Expr::Literal(if angle_word_is_numeric_literal(content) {
            angle_number_term(content)
        } else {
            angle_word_literal(words[0])
        })
    } else {
        // Multi-element lists are always plain quote-words, so every
        // number-shaped word stays allomorphic.
        let exprs = words
            .iter()
            .map(|w| Expr::Literal(crate::parser::angle_word_literal(w)))
            .collect();
        Expr::ArrayLiteral(exprs)
    }
}

/// Inside a nested `<...>` pair of a `<...>` quote-word list, rakudo drops the
/// whitespace right after the inner `<` and right before the inner `>`:
/// `<a < b > c>` is `("a", "<b>", "c")` and `<& < > '>` is `("&", "<>", "'")`.
/// Whitespace in the middle of the pair still separates words
/// (`<a < b c > d>` is `("a", "<b", "c>", "d")`).
// Cost: O(n), n = length of `content`.
fn glue_nested_angle_whitespace(content: &str) -> std::borrow::Cow<'_, str> {
    if !content.contains('<') {
        return std::borrow::Cow::Borrowed(content);
    }
    let mut out = String::with_capacity(content.len());
    let mut depth = 0usize;
    let mut skip_ws = false;
    let mut chars = content.chars();
    while let Some(c) = chars.next() {
        if c == '\\' {
            skip_ws = false;
            out.push(c);
            if let Some(next) = chars.next() {
                out.push(next);
            }
            continue;
        }
        if skip_ws && c.is_whitespace() && !is_non_breaking_space(c) {
            continue;
        }
        skip_ws = false;
        match c {
            '<' => {
                depth += 1;
                skip_ws = true;
            }
            '>' if depth > 0 => {
                depth -= 1;
                while out
                    .chars()
                    .next_back()
                    .is_some_and(|l| l.is_whitespace() && !is_non_breaking_space(l))
                {
                    out.pop();
                }
            }
            _ => {}
        }
        out.push(c);
    }
    std::borrow::Cow::Owned(out)
}

/// Where the word list of a subscript ends: at the closer that no quote or
/// escape hides (`%h<<'a>>b'>>`), else at the first one there is, whose words
/// then name the quote that stayed open.
// Cost: O(n), n = length of `input` up to the closer.
pub fn word_list_end(input: &str, open: &str, close: &str) -> Option<usize> {
    find_quote_word_close(input, open, close).or_else(|| input.find(close))
}

pub fn find_quote_word_close(input: &str, open: &str, close: &str) -> Option<usize> {
    let mut i = 0usize;
    // The first closer read as a hyper operator.
    let mut hyper: Option<usize> = None;
    let mut quoted_by: Option<char> = None;
    // A backslash takes the next character out of the text's syntax, inside a
    // quote and outside one (`«\"»`, `«a\»b»`).
    let mut escaped = false;
    // Only a full copy of the opener nests (`<< a <<b>> c >>`,
    // `« a «b» c »`); each one needs its own closer before the list ends.
    let mut depth = 0usize;
    // A `<` inside `<< >>` / `« »` is word text, not a nested opener (rakudo:
    // `<< < <= >>` is `("<", "<=")`, `<< a<b >>` is `"a<b"`). Only the closing
    // delimiter is special, and a `>>` immediately followed by another `>` is
    // not it: that first `>` ends a subscript in the last word (`<<$h<a>>>`).
    while i < input.len() {
        let rest = &input[i..];
        if quoted_by.is_none() && rest.starts_with('\\') {
            i += 1 + rest[1..].chars().next()?.len_utf8();
            continue;
        }
        if quoted_by.is_none() && rest.starts_with(open) {
            depth += 1;
            i += open.len();
            continue;
        }
        if quoted_by.is_none() && depth > 0 && rest.starts_with(close) {
            depth -= 1;
            i += close.len();
            continue;
        }
        if quoted_by.is_none()
            && rest.starts_with(close)
            && !rest
                .strip_prefix(close)
                .is_some_and(|after| close == ">>" && after.starts_with('>'))
        {
            // `«@a».abs()»`: a hyper call of the variable before it, when
            // another closer ends the list.
            if hyper_call_in_words(&input[..i], &rest[close.len()..]) {
                hyper.get_or_insert(i);
                i += close.len();
                continue;
            }
            return Some(i);
        }
        if quoted_by.is_none() && rest.starts_with("#`") {
            let after = skip_quotish_embedded_comment(&rest[2..])?;
            i = input.len() - after.len();
            continue;
        }
        if quoted_by.is_none() && rest.starts_with('#') {
            let end = rest.find('\n').unwrap_or(rest.len());
            i += end;
            continue;
        }
        let mut chars = rest.chars();
        let ch = chars.next()?;
        let ch_len = ch.len_utf8();
        if let Some(quote) = quoted_by {
            if escaped {
                escaped = false;
            } else if ch == '\\' {
                escaped = true;
            } else if ch == quote
                // A low-9 opener (`„b c“`, `‚b‘`) closes with either high
                // quote (#22962).
                || (quote == '\u{201E}' && matches!(ch, '\u{201C}' | '\u{201D}'))
                || (quote == '\u{201A}' && matches!(ch, '\u{2018}' | '\u{2019}'))
            {
                quoted_by = None;
            }
        } else if ch == '\'' && joins_colonpair_name(&input[..i], &rest[1..]) {
            // `«a:b'c»`: the apostrophe is part of the pair's name.
        } else if ch == '"'
            || ch == '\''
            || ch == '\u{201C}'
            || ch == '\u{201D}'
            || ch == '\u{201E}'
            || ch == '\u{2018}'
            || ch == '\u{2019}'
            || ch == '\u{201A}'
        {
            quoted_by = Some(match ch {
                '"' => '"',
                '\'' => '\'',
                '\u{201C}' => '\u{201D}',
                '\u{201D}' => '\u{201D}',
                '\u{201E}' => '\u{201E}',
                '\u{2018}' => '\u{2019}',
                '\u{2019}' => '\u{2019}',
                '\u{201A}' => '\u{201A}',
                _ => unreachable!(),
            });
        }
        i += ch_len;
    }
    hyper
}

/// Whether an apostrophe between `before` and `after` joins two parts of a
/// colonpair's name (`:b'c-d`, `:!b'c`) instead of opening a quote.
// Cost: O(k), k = length of the name in front of it.
fn joins_colonpair_name(before: &str, after: &str) -> bool {
    let is_start = |c: char| c.is_alphabetic() || c == '_';
    let head =
        before.trim_end_matches(|c: char| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''));
    after.starts_with(is_start)
        && before[head.len()..].starts_with(is_start)
        && before.ends_with(|c: char| c.is_alphanumeric() || c == '_')
        && head.strip_suffix('!').unwrap_or(head).ends_with(':')
}

/// Whether a closer between `before` and `after` is the hyper operator of a
/// method call on an interpolated variable: `@a».abs(`.
// Cost: O(k), k = lengths of the variable's and the method's names.
fn hyper_call_in_words(before: &str, after: &str) -> bool {
    let is_name = |c: char| c.is_alphanumeric() || matches!(c, '_' | '-');
    let before = before.strip_suffix("[]").unwrap_or(before);
    let variable = before.trim_end_matches(is_name);
    let name = &before[variable.len()..];
    let Some(method) = after.strip_prefix('.') else {
        return false;
    };
    let call = method.trim_start_matches(is_name);
    name.starts_with(|c: char| c.is_alphabetic() || c == '_')
        && variable.ends_with(['@', '$', '%'])
        && call.len() < method.len()
        && call.starts_with('(')
}

/// Find the closing `>` for `<...>`, handling nested `<>` pairs
/// (e.g. `<:13<01>/:13<07>>`).
pub fn find_nested_angle_close_pub(input: &str) -> Option<usize> {
    find_nested_angle_close(input)
}

fn find_nested_angle_close(input: &str) -> Option<usize> {
    let mut depth: usize = 0;
    let mut i = 0usize;
    let bytes = input.as_bytes();
    while i < bytes.len() {
        let b = bytes[i];
        // Backslash escapes the next byte (allows `\<`, `\>`, `\\` etc.)
        if b == b'\\' && i + 1 < bytes.len() {
            i += 2;
            continue;
        }
        if b == b'<' {
            depth += 1;
        } else if b == b'>' {
            if depth == 0 {
                return Some(i);
            }
            depth -= 1;
        }
        i += 1;
    }
    None
}

/// The words of an interpolating angle subscript (`%h«...»` / `%h<<...>>`),
/// split by the qqww word-splitter so quoted words (`"$x"`, `'lit'`) and sigil
/// interpolation (`$x`, `@a[]`, `%h{}`) behave exactly as in a standalone
/// `«...»` term.
///
/// Fails on a quote that nothing closes (`%h«"»`), as the term does.
pub fn angle_words_subscript_items(content: &str) -> Result<Vec<WordItem>, PError> {
    split_quotish_words(content, None)
}

/// The index expression of an interpolating angle subscript: a single word
/// yields a scalar key, several a slice (matching Rakudo's `%h«a b»`). RakuAST
/// writes it `LiteralHashIndex(index => QuotedString(processors => <quotewords
/// val>, ...))`. Falls back to a plain literal key if the content cannot be
/// tokenised as quote-words.
pub fn spelled_subscript_index_expr(content: &str, delimiter: char) -> Result<Expr, PError> {
    match angle_words_subscript_items(content) {
        Ok(items) => Ok(crate::rakuast::word_list_expr(
            items,
            true,
            quotewords_source(content, Some(delimiter)),
        )),
        Err(error) if error.is_fatal() => Err(error),
        Err(_) => Ok(Expr::Literal(crate::ast::Literal::str(content.to_string()))),
    }
}

/// `rest` starts, inside a word list, with a quote that nothing closes.
pub fn unclosed_word_quote(rest: &str) -> PError {
    let (kind, close) = match rest.chars().next() {
        Some('"') => ("double", '"'),
        Some('\'') => ("single", '\''),
        Some('\u{201C}' | '\u{201D}' | '\u{201E}') => ("curly double", '\u{201D}'),
        Some('\u{2018}' | '\u{2019}' | '\u{201A}') => ("curly single", '\u{2019}'),
        _ => ("corner", '\u{FF63}'),
    };
    let final_ = if close == '\'' {
        "\"'\"".to_string()
    } else {
        format!("'{close}'")
    };
    PError::fatal_at(
        format!("Unable to parse expression in {kind} quotes; couldn't find final {final_}"),
        rest,
    )
}

/// `delims` is the list's own `(open, close)` pair when known: a nested copy of
/// it ends the word it is glued to (`<< a<<b>>c >>` is `("a<<", "b", ">>c")`).
fn split_quotish_words(
    content: &str,
    delims: Option<(&str, &str)>,
) -> Result<Vec<WordItem>, PError> {
    let mut words = Vec::new();
    let mut rest = content;
    let flags = QuoteFlags::qq_double();
    loop {
        rest = trim_quotish_ws_and_comments(rest)?;
        if rest.is_empty() {
            break;
        }
        if let Some((r, quoted)) = parse_quoted_word(rest)? {
            words.push(WordItem::Expr(crate::rakuast::quoted_word_val(quoted)));
            rest = r;
            continue;
        }
        if let Some((len, pair)) = colonpair_word(rest)? {
            words.extend(pair);
            rest = &rest[len..];
            continue;
        }
        let word_len = find_quotish_word_end(rest, delims, &flags);
        if word_len == 0 {
            return Err(unclosed_word_quote(rest));
        }
        let (word, r) = rest.split_at(word_len);
        if word.contains('$')
            || word.contains('@')
            || word.contains('%')
            || word.contains('&')
            || word.contains('{')
            || word.contains('\\')
        {
            let expr =
                crate::parser::primary::quote_adverbs::process_content_with_flags(word, &flags)
                    .map_err(|error| error.within(content, word))?;
            words.push(WordItem::Atom {
                string: expr,
                allomorphic: true,
            });
        } else {
            // «...» and <<...>> are equivalent to qqww:v, so fractions
            // also produce allomorphic types (RatStr).
            words.push(WordItem::Expr(Expr::Literal(
                crate::parser::angle_word_literal(word),
            )));
        }
        rest = r;
    }
    Ok(words)
}

fn trim_quotish_ws_and_comments(mut input: &str) -> Result<&str, PError> {
    loop {
        let trimmed = trim_breaking_ws(input);
        if trimmed.len() != input.len() {
            input = trimmed;
            continue;
        }
        if let Some(after) = input.strip_prefix("#`") {
            input = skip_quotish_embedded_comment(after)
                .ok_or_else(|| PError::expected("Opening bracket required for #` comment"))?;
            continue;
        }
        if let Some(after) = input.strip_prefix('#') {
            let end = after.find('\n').unwrap_or(after.len());
            input = &after[end..];
            continue;
        }
        return Ok(input);
    }
}

fn skip_quotish_embedded_comment(input: &str) -> Option<&str> {
    let mut chars = input.chars();
    let open = chars.next()?;
    let close = match open {
        '(' => ')',
        '[' => ']',
        '{' => '}',
        '<' => '>',
        '\u{00AB}' => '\u{00BB}',
        '\u{201C}' => '\u{201D}',
        '\u{201D}' => '\u{201D}',
        '\u{201E}' => '\u{201D}',
        '\u{2018}' => '\u{2019}',
        '\u{2019}' => '\u{2019}',
        '\u{201A}' => '\u{2019}',
        _ => return None,
    };
    let mut count = 1usize;
    let mut rest = chars.as_str();
    while rest.starts_with(open) {
        count += 1;
        rest = &rest[open.len_utf8()..];
    }
    let close_seq: String = std::iter::repeat_n(close, count).collect();
    let open_seq: String = std::iter::repeat_n(open, count).collect();
    if count == 1 {
        let mut depth = 1i32;
        let mut scan = rest;
        while !scan.is_empty() {
            let ch = scan.chars().next().unwrap();
            if ch == open {
                depth += 1;
            } else if ch == close {
                depth -= 1;
                if depth == 0 {
                    return Some(&scan[ch.len_utf8()..]);
                }
            }
            scan = &scan[ch.len_utf8()..];
        }
        None
    } else {
        let mut depth = 1i32;
        let mut scan = rest;
        while !scan.is_empty() {
            if scan.starts_with(&close_seq) {
                depth -= 1;
                if depth == 0 {
                    return Some(&scan[close_seq.len()..]);
                }
                scan = &scan[close_seq.len()..];
            } else if scan.starts_with(&open_seq) {
                depth += 1;
                scan = &scan[open_seq.len()..];
            } else {
                let ch = scan.chars().next().unwrap();
                scan = &scan[ch.len_utf8()..];
            }
        }
        None
    }
}

/// A `:!` with no name after it; `rest` follows the `!`.
fn malformed_false_pair(rest: &str) -> PError {
    use crate::ast::compile_error::{CompileError, ErrAttr};
    let message = "Malformed False pair; expected identifier";
    let exception = CompileError::make_exception(
        "X::Syntax::Malformed",
        &[
            ("message", ErrAttr::str(message.to_string())),
            (
                "what",
                ErrAttr::str("False pair; expected identifier".to_string()),
            ),
        ],
    );
    PError::fatal_with_exception_at(message.to_string(), Box::new(exception), rest)
}

/// The colonpair a word list reads at `input`: the bytes it takes and the items
/// it stands for, which are the pair or the words of `:<a b>` (whose colon only
/// separates them from what precedes). `None` when `input` starts with none.
///
/// Fails on a name whose value does not parse (`:a(1`).
// Cost: a parse of the colonpair.
pub fn colonpair_word(input: &str) -> Result<Option<(usize, Vec<WordItem>)>, PError> {
    let Some(after) = input.strip_prefix(':') else {
        return Ok(None);
    };
    let digits = after.len() - after.trim_start_matches(|c: char| c.is_ascii_digit()).len();
    match after[digits..].chars().next() {
        // `:16<ff>` is a word that is a number.
        Some('<') => {
            let Some(end) = find_quote_word_close(&after[digits + 1..], "<", ">") else {
                return Ok(None);
            };
            let len = 1 + digits + 1 + end + 1;
            let word = &input[..len];
            if digits == 0 {
                let words = split_angle_words(&word[2..len - 1])
                    .into_iter()
                    .map(|w| WordItem::Expr(Expr::Literal(angle_word_literal(w))))
                    .collect();
                return Ok(Some((len, words)));
            }
            return Ok(crate::numeral::parse_numeral(word).is_ok().then(|| {
                (
                    len,
                    vec![WordItem::Expr(Expr::Literal(angle_word_literal(word)))],
                )
            }));
        }
        Some(c) if c.is_alphabetic() || c == '_' => {}
        Some('!') if digits == 0 => {
            let name = &after[1..];
            if !name.starts_with(|c: char| c.is_alphabetic() || c == '_') {
                return Err(malformed_false_pair(name));
            }
        }
        // rakudo has parsed the block before it refuses it.
        Some('{') if digits == 0 => {
            let rest = crate::parser::stmt::block(after).map_or(after, |(rest, _)| rest);
            return Err(PError::comp_adhoc_at(
                "Not allowed to create a block with a colon prefix".to_string(),
                rest,
            ));
        }
        Some('$' | '@' | '%' | '&') if digits == 0 => {}
        _ => return Ok(None),
    }
    let (rest, pair) = match crate::parser::primary::colonpair_expr(input) {
        Ok(parsed) => parsed,
        Err(error) if error.is_fatal() => return Err(error),
        Err(_) => return Ok(None),
    };
    let len = input[..input.len() - rest.len()].trim_end().len();
    let item = Expr::MethodCall {
        target: Box::new(pair),
        name: Symbol::intern("item"),
        args: vec![],
        modifier: None,
        quoted: false,
        sugar: false,
    };
    Ok(Some((len, vec![WordItem::Expr(item)])))
}

/// Whether a number with a radix starts at `input` (`:16<ff>`): a word of a
/// `«»` quote, plain text of a `ww` quote.
// Cost: O(d), d = digits of the radix.
pub fn starts_radix_word(input: &str) -> bool {
    input.strip_prefix(':').is_some_and(|after| {
        let tail = after.trim_start_matches(|c: char| c.is_ascii_digit());
        tail.len() < after.len() && tail.starts_with('<')
    })
}

/// Whether a colonpair starts at `input`, which ends the word before it.
// Cost: as [`colonpair_word`].
pub fn starts_colonpair_word(input: &str) -> bool {
    !matches!(colonpair_word(input), Ok(None))
}

fn find_quotish_word_end(input: &str, delims: Option<(&str, &str)>, flags: &QuoteFlags) -> usize {
    let mut escaped = false;
    // An interpolation belongs to its word, blanks and quotes in it included
    // (`«$h{ "a" }»`, `«{ 1 + 2 }x»`).
    let mut interpolated = 0;
    for (idx, c) in input.char_indices() {
        if idx < interpolated {
            continue;
        }
        // `«\"»`, `«a \# b»`: an escaped character is text of the word.
        if std::mem::take(&mut escaped) {
            continue;
        }
        if c == '\\' {
            escaped = !input[idx + 1..].starts_with(|c: char| c.is_whitespace());
            continue;
        }
        if let Some(after) = flags.word_interpolation_end(&input[idx..]) {
            interpolated = input.len() - after.len();
            continue;
        }
        // A colonpair is a word of its own (`«a:<b>c»` is `a`, `b`, `c`).
        if idx > 0 && c == ':' && starts_colonpair_word(&input[idx..]) {
            return idx;
        }
        if let Some((open, close)) = delims {
            // A nested opener closes the word it ends; a nested closer starts
            // a new one (rakudo: `<< a<<b>>c >>` is `("a<<", "b", ">>c")`).
            if input[idx..].starts_with(open) {
                return idx + open.len();
            }
            if idx > 0 && input[idx..].starts_with(close) {
                return idx;
            }
        }
        if (c.is_whitespace() && !is_non_breaking_space(c))
            || c == '#'
            || c == '"'
            || c == '\''
            || c == '\u{201C}'
            || c == '\u{2018}'
            || c == '\u{201D}'
            || c == '\u{2019}'
            || c == '\u{201E}'
            || c == '\u{201A}'
            || c == '\u{FF62}'
        {
            return idx;
        }
    }
    input.len()
}

fn trim_breaking_ws(input: &str) -> &str {
    let mut idx = 0usize;
    for (i, c) in input.char_indices() {
        if !c.is_whitespace() || is_non_breaking_space(c) {
            idx = i;
            break;
        }
        idx = i + c.len_utf8();
    }
    &input[idx..]
}

fn parse_quoted_word(input: &str) -> Result<Option<(&str, Expr)>, PError> {
    parse_quotewords_quoted_atom(input)
}
