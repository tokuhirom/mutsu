use super::*;
use crate::ast::Expr;
use crate::ast::parsed::{WordItem, WordSource};
use crate::parser::fat_arrow::FatArrow;
use crate::parser::parse_result::{PError, PResult};

use super::helpers::literal_str;
/// Parse Q quoting with arbitrary delimiters: Q!...!, Q{...}, Q/.../, etc.
/// Q means no interpolation and no escape processing — content is taken verbatim.
pub fn big_q_string(input: &str) -> PResult<'_, Expr> {
    use crate::parser::primary::quote_adverbs::{
        QuoteFlags, parse_colon_adverbs, parse_fused_adverbs_big_q,
    };

    let rest = input
        .strip_prefix('Q')
        .ok_or_else(|| PError::expected("Q string"))?;
    // `Q::Name` is a package-qualified identifier, not a quote construct.
    if rest.starts_with("::") {
        return Err(PError::expected("Q string"));
    }
    // A declared symbol wins over the quoting language, as it does in raku:
    // with `role Q { }` in scope, `$c does Q; say "x";` is a `does` against the
    // role, not a `Q`-quote delimited by `;` that swallows the next statement.
    // (`raku -e 'say Q;abc;'` prints `abc`; adding `role Q {}` makes it complain
    // that the routine `abc` is undeclared.) The rule is not type-specific — an
    // enum value, a `constant`, or a `sub` named `Q` shadows it just the same.
    if crate::parser::quote_shadow::quote_lang_shadowed(input) {
        return Err(PError::expected("Q string"));
    }

    // Parse fused adverbs (Qs, Qa, Qb, etc.)
    let mut flags = QuoteFlags::bare_q_big();
    let rest = parse_fused_adverbs_big_q(rest, &mut flags);

    // Parse colon-separated adverbs (:b, :s, :q, :qq, :to, etc.)
    let rest = parse_colon_adverbs(rest, &mut flags)?;

    // Handle :to (heredoc)
    if flags.heredoc {
        return parse_to_heredoc_with_flags(rest, &flags, flags.qq_mode);
    }

    // `Q => ...` is the pair key `Q`, not a `Q`-quote with `=` as its delimiter.
    if rest.trim_start().starts_with_fat_arrow() {
        return Err(PError::expected("Q string"));
    }

    // `(` directly after the construct name/adverbs is call syntax, never a
    // delimiter — Raku requires whitespace before a paren delimiter (`Q (...)`).
    if rest.starts_with('(') {
        return Err(PError::expected("Q string"));
    }

    // `Q-a-b` is the routine `Q-a-b` — see the `q` parser below.
    if crate::parser::helpers::delim_is_identifier_continuation(rest) {
        return Err(PError::expected("Q string"));
    }

    // `Qa::B` is the package-qualified name `Qa::B`, not `Q` with the fused
    // adverb `a` and `:` as its delimiter: `::` is never a delimiter.
    if rest.starts_with("::") {
        return Err(PError::expected("Q string"));
    }

    quoted_content(rest, flags)
}

/// The node of a word quote written with `flags` over `text`, holding its
/// `items`: rakudo renders it as one `QuotedString` with `words` / `quotewords`
/// processors. A quote that interpolates keeps its segments.
fn word_quote_node(
    flags: &crate::parser::primary::quote_adverbs::QuoteFlags,
    text: &str,
    items: Vec<WordItem>,
) -> Expr {
    let source = if flags.quotewords
        && !super::word_quote_text_is_plain_mode(text, flags.has_interpolation())
    {
        WordSource::Interpolating {
            text: text.into(),
            delimiter: None,
            interpolates: flags.has_interpolation(),
        }
    } else {
        WordSource::Plain {
            quotewords: flags.quotewords,
            text: text.into(),
        }
    };
    let node = crate::rakuast::word_list_expr(items, flags.val, source);
    if flags.format {
        crate::ast::quote_processing::format(node)
    } else {
        node
    }
}

/// Apply execute, word-split, and format post-processing to a quote expression.
pub fn apply_post_processing<'a>(
    after: &'a str,
    expr: Expr,
    flags: &crate::parser::primary::quote_adverbs::QuoteFlags,
) -> PResult<'a, Expr> {
    if flags.format {
        let mut inner = flags.clone();
        inner.format = false;
        let (after, string) = apply_plain_post_processing(after, expr, &inner)?;
        return Ok((after, crate::ast::quote_processing::format(string)));
    }
    apply_plain_post_processing(after, expr, flags)
}

fn apply_plain_post_processing<'a>(
    after: &'a str,
    expr: Expr,
    flags: &crate::parser::primary::quote_adverbs::QuoteFlags,
) -> PResult<'a, Expr> {
    // Wrap in execute if :x
    if flags.execute {
        return Ok((after, crate::ast::quote_processing::exec(expr)));
    }

    // Handle :w/:ww word splitting
    if flags.quotewords
        && let Expr::Literal(ref lit) = expr
        && let crate::ast::LitView::Str(s) = lit.view()
    {
        let items = parse_quotewords_items(s, flags)?;
        return Ok((after, word_quote_node(flags, s, items)));
    }

    if flags.words || flags.quotewords {
        if let Expr::Literal(ref lit) = expr
            && let crate::ast::LitView::Str(s) = lit.view()
        {
            let words: Vec<WordItem> = if flags.val {
                crate::parser::helpers::split_angle_words(s)
                    .into_iter()
                    .map(|w| WordItem::Expr(Expr::Literal(crate::parser::angle_word_literal(w))))
                    .collect()
            } else {
                crate::parser::helpers::split_angle_words(s)
                    .into_iter()
                    .map(|w| WordItem::Expr(Expr::Literal(literal_str(w.to_string()))))
                    .collect()
            };
            return Ok((after, word_quote_node(flags, s, words)));
        }
        return Ok((after, crate::rakuast::words_atom_expr(expr, flags.val)));
    }

    if flags.val {
        return Ok((after, crate::rakuast::quoted_word_val(expr)));
    }
    Ok((after, expr))
}

/// Parse q{...}, q[...], q(...), q<...>, q/.../ quoting forms.
pub fn q_string(input: &str) -> PResult<'_, Expr> {
    use crate::parser::primary::quote_adverbs::{
        QuoteFlags, parse_colon_adverbs, parse_fused_adverbs_small_q,
    };

    if !input.starts_with('q') {
        return Err(PError::expected("q string"));
    }
    // A declared symbol wins over the quoting language, as in raku — see the
    // note in `big_q_string`. `class qw { }` is unusual but legal, and once
    // declared, `qw` is that type everywhere.
    if crate::parser::quote_shadow::quote_lang_shadowed(input) {
        return Err(PError::expected("q string"));
    }
    let mut after_q = &input[1..];
    // `q::Name` and `qq::Name` are package-qualified identifiers, not quote
    // constructs. Check before `qq` detection and colon-adverb parsing.
    if after_q.starts_with("::") || after_q.starts_with("q::") {
        return Err(PError::expected("q string"));
    }

    // q:nfc, q:nfd, q:nfkc, q:nfkd — Unicode normalization adverbs
    for nf_form in &[":nfkc", ":nfkd", ":nfc", ":nfd"] {
        if let Some(rest_after_nf) = after_q.strip_prefix(nf_form) {
            return parse_nf_form(rest_after_nf, &nf_form[1..]);
        }
    }

    // Start with q defaults (single-quote semantics)
    let mut flags = QuoteFlags::q_single();

    // Check for qq first (before fused adverbs, since qqww = qq + ww)
    if after_q.starts_with('q') {
        let after_qq = &after_q[1..];
        // A fused adverb is only an adverb if a delimiter (not another letter) follows it.
        let fused = |word: &str| {
            after_qq
                .strip_prefix(word)
                .is_some_and(|r| r.chars().next().is_some_and(|c| !c.is_alphanumeric()))
        };
        // qq is valid if followed by a delimiter, a colon adverb, or a known fused adverb.
        // Whitespace counts: Raku allows `qq /.../` and even a newline before the delimiter.
        let qq_valid = after_qq
            .chars()
            .next()
            .is_some_and(|c| !c.is_alphanumeric())
            || fused("ww")
            || fused("w")
            || fused("to");
        if qq_valid {
            flags.q_mode = false;
            flags.qq_mode = true;
            after_q = after_qq;
        }
    }

    // Parse fused adverbs (qw, qww, qb — also qqww, qqw via the qq detection above)
    after_q = parse_fused_adverbs_small_q(after_q, &mut flags);

    // Parse colon-separated adverbs (:b, :s, :a, :h, :f, :c, :x, :w, :ww, :to, etc.)
    after_q = parse_colon_adverbs(after_q, &mut flags)?;

    // Handle :to (heredoc)
    // Only qq semantics interpolate everything; a selective adverb such as `:c` must
    // interpolate closures alone, so it goes through the flag-driven path instead.
    if flags.heredoc {
        return parse_to_heredoc_with_flags(after_q, &flags, flags.qq_mode);
    }

    // `(` directly after the construct name/adverbs is call syntax, never a
    // delimiter — Raku requires whitespace before a paren delimiter (`q (...)`,
    // `qq (...)`, `qw (...)`). This covers `q(`, `q((`, `qq(`, `qw(`, `q:w(`, ...
    if after_q.starts_with('(') {
        return Err(PError::expected("q string"));
    }

    // `#` cannot be used as a quoting delimiter (it starts a comment).
    let trimmed_after_q = after_q.trim_start();
    if trimmed_after_q.starts_with('#') {
        return Err(PError::fatal(
            "# cannot be used as a quote delimiter".to_string(),
        ));
    }

    // `q => ...` is the pair key `q`, not a `q`-quote with `=` as its delimiter.
    // (rakudo accepts `=` as a delimiter for `q=foo=`, but `=>` is a fat arrow.)
    if trimmed_after_q.starts_with_fat_arrow() {
        return Err(PError::expected("q string"));
    }

    // `q-a-b` is the routine `q-a-b`, not `q` with a `-` delimiter: `-`/`'`
    // continue an identifier when an alphabetic follows.
    if crate::parser::helpers::delim_is_identifier_continuation(after_q) {
        return Err(PError::expected("q string"));
    }

    // `qw::B` / `qa::B` are package-qualified names, not `q` with a fused
    // adverb and `:` as the delimiter: `::` is never a delimiter.
    if after_q.starts_with("::") {
        return Err(PError::expected("q string"));
    }

    quoted_content(after_q, flags)
}

/// The error of a quote whose delimiter `after_q` starts with and does not
/// come again. A bracket is noted where it is read (`read_bracketed`), and a
/// character that may be an operator after a name (`q - 1`) leaves the choice
/// to the other rules: they get `e`.
// Cost: O(w + l), w = whitespace before the delimiter, l = cost of a line
// number.
fn unterminated_quote_error(after_q: &str, e: PError) -> PError {
    let quote = after_q.trim_start();
    match quote.chars().next() {
        Some(delim) if !e.is_fatal() && matches!(delim, '/' | '|') => {
            let line = crate::parser::primary::current_line_number(quote);
            PError::fatal(format!(
                "X::Comp::AdHoc: Couldn't find terminator {delim} (corresponding {delim} was at line {line})"
            ))
        }
        _ => e,
    }
}

/// The quote whose delimiter `after_q` starts with, read with `flags`: what `Q`
/// and `q` share once their adverbs are read.
// Cost: O(n), n = length of the quote.
fn quoted_content(
    after_q: &str,
    mut flags: crate::parser::primary::quote_adverbs::QuoteFlags,
) -> PResult<'_, Expr> {
    use crate::parser::primary::quote_adverbs::process_content_with_flags;

    if let Some((open, close)) = quote_delimiters(after_q) {
        flags.quote_open = Some(open);
        flags.quote_close = Some(close);
    }

    // Read delimited content
    let escape = flags.q_mode || flags.qq_mode || flags.backslash;
    let (rest, content) =
        read_delimited_content_interpolating(after_q, escape, flags.interpolating())
            .map_err(|e| unterminated_quote_error(after_q, e))?;

    // For q-mode with symmetric delimiters, pre-process \<delim> → <delim>
    let delim_char = after_q.trim_start().chars().next().unwrap_or('/');
    let is_symmetric =
        !matches!(delim_char, '{' | '[' | '(' | '<') && unicode_bracket_close(delim_char).is_none();
    if is_symmetric
        && flags.q_mode
        && !flags.qq_mode
        && delim_char != '\''
        && !flags.has_interpolation()
        && !flags.full_backslash()
        // `\qq[…]` and its family re-quote their body, whatever the delimiter.
        && !content.contains("\\q")
    {
        let processed = process_q_escapes(content, delim_char);
        let expr = Expr::Literal(literal_str(processed));
        return apply_post_processing(rest, expr, &flags);
    }

    // When delimiter is {}, disable closure interpolation (Raku spec)
    if delim_char == '{' && flags.closure {
        flags.closure = false;
    }
    if delim_char == '{' && flags.qq_mode {
        // qq{...} — disable closure interp by switching to explicit flags
        flags.qq_mode = false;
        flags.scalar = true;
        flags.array = true;
        flags.hash = true;
        flags.function = true;
        flags.backslash = true;
        // closure stays false
    }

    // The bodies of heredocs that a closure of the quote starts.
    let (rest, content) = match flags
        .interp_closure()
        .then(|| crate::parser::stmt::class::token_heredoc::pull_quote_heredocs(content, rest))
        .flatten()
    {
        Some((content, rest)) => (rest, content),
        None => (rest, content),
    };

    // Process content with flags
    if flags.quotewords {
        let items = parse_quotewords_items(content, &flags)
            .map_err(|error| error.within(after_q, content))?;
        return Ok((rest, word_quote_node(&flags, content, items)));
    }
    let expr = process_content_with_flags(content, &flags)
        .map_err(|error| error.within(after_q, content))?;

    // Apply post-processing (execute, word-split, format)
    apply_post_processing(rest, expr, &flags)
}

/// Parse q:nfc/q:nfd/q:nfkc/q:nfkd forms.
pub fn parse_nf_form<'a>(rest_after_nf: &'a str, nf_name: &str) -> PResult<'a, Expr> {
    // Same rule as the other quote forms: a paren delimiter needs whitespace.
    if rest_after_nf.starts_with('(') {
        return Err(PError::expected("q string"));
    }
    let (rest, content) = read_delimited_content(rest_after_nf, false)?;
    let literal = normalized_quote(nf_name, content).ok_or_else(|| PError::expected("q string"))?;
    Ok((rest, literal))
}

/// The literal a `q:nfc` / `q:nfd` / `q:nfkc` / `q:nfkd` quote of `content`
/// denotes: the `Uni` subtype `adverb` names, holding `content` normalized to
/// that form. `None` when `adverb` is no normalization form. The RakuAST
/// lowering of the same quote calls this too.
// Cost: O(n), n = length of `content`.
pub fn normalized_quote(adverb: &str, content: &str) -> Option<Expr> {
    use unicode_normalization::UnicodeNormalization;
    let normalized: String = match adverb {
        "nfc" => content.nfc().collect(),
        "nfd" => content.nfd().collect(),
        "nfkc" => content.nfkc().collect(),
        "nfkd" => content.nfkd().collect(),
        _ => return None,
    };
    Some(Expr::Literal(crate::ast::Literal::uni(
        &adverb.to_uppercase(),
        &normalized,
    )))
}
