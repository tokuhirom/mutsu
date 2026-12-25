use crate::ast::Expr;
use crate::parser::parse_result::PError;
use crate::symbol::Symbol;

use super::super::expr::expression;
use super::string::{
    finalize_interpolation, interpolate_var, process_escape_sequence, unrecognized_backslash_perror,
};

/// Flags representing which interpolation modes are active in a Q/q quoting form.
#[derive(Clone, Default)]
pub(in crate::parser) struct QuoteFlags {
    pub backslash: bool,  // :b — full escape sequences (\n, \t, etc.)
    pub scalar: bool,     // :s — interpolate $variables
    pub array: bool,      // :a — interpolate @variables[]
    pub hash: bool,       // :h — interpolate %variables<>
    pub function: bool,   // :f — interpolate &functions()
    pub closure: bool,    // :c — interpolate {blocks}
    pub execute: bool,    // :x — execute as shell command
    pub words: bool,      // :w — split on whitespace
    pub quotewords: bool, // :ww — split with quote protection
    pub heredoc: bool,    // :to — heredoc
    pub format: bool,     // :o / :format — sprintf format
    pub val: bool,        // :v — produce allomorphic (val) types for words
    pub q_mode: bool,     // :q — single-quote semantics (\\ and \')
    pub qq_mode: bool,    // :qq — double-quote semantics (all interpolation)
    pub quote_open: Option<char>,
    pub quote_close: Option<char>,
}

impl QuoteFlags {
    /// Create flags for Q (no processing).
    pub fn bare_q_big() -> Self {
        Self::default()
    }

    /// Create flags for q (single-quote mode).
    pub fn q_single() -> Self {
        Self {
            q_mode: true,
            ..Default::default()
        }
    }

    /// Create flags for qq (double-quote mode).
    pub fn qq_double() -> Self {
        Self {
            qq_mode: true,
            ..Default::default()
        }
    }

    /// Refuses a quote adverb that does not exist, or one that would choose
    /// between `q` and `qq` again.
    fn check_adverb(&self, name: &str) -> Result<(), PError> {
        let base = match name {
            "q" | "single" => "q",
            "qq" | "double" => "qq",
            "b" | "backslash" | "s" | "scalar" | "a" | "array" | "h" | "hash" | "f"
            | "function" | "c" | "closure" | "x" | "exec" | "execute" | "w" | "words" | "ww"
            | "quotewords" | "to" | "heredoc" | "v" | "val" | "regex" | "nfc" | "nfd" | "nfkc"
            | "nfkd" => return Ok(()),
            // `Format` is a type of 6.e, and its quote came with it.
            "o" | "format" if crate::parser::current_language_version_starts_with("6.e") => {
                return Ok(());
            }
            _ => return Err(PError::comp_adhoc(format!("Unrecognized adverb: :{name}"))),
        };
        if self.q_mode || self.qq_mode {
            return Err(PError::comp_adhoc(format!("Too late for :{base}")));
        }
        Ok(())
    }

    /// Apply a named adverb (enable).
    pub fn apply_adverb(&mut self, name: &str) {
        match name {
            "b" | "backslash" => self.backslash = true,
            "s" | "scalar" => self.scalar = true,
            "a" | "array" => self.array = true,
            "h" | "hash" => self.hash = true,
            "f" | "function" => self.function = true,
            "c" | "closure" => self.closure = true,
            "x" | "exec" | "execute" => self.execute = true,
            // The processors run in the order written: words cut after `:v` are
            // plain strings.
            "w" | "words" => {
                self.words = true;
                self.val = false;
            }
            "ww" | "quotewords" => {
                self.quotewords = true;
                self.val = false;
            }
            "to" | "heredoc" => self.heredoc = true,
            "o" | "format" => {
                self.format = true;
                self.words = false;
                self.quotewords = false;
                self.val = false;
            }
            "v" | "val" => self.val = true,
            "q" | "single" => self.q_mode = true,
            "qq" | "double" => self.qq_mode = true,
            _ => {} // ignore unknown adverbs
        }
    }

    /// Expand qq_mode into individual flags so that negated adverbs can
    /// selectively disable specific interpolation features.
    pub fn expand_qq_mode(&mut self) {
        if self.qq_mode {
            self.qq_mode = false;
            self.backslash = true;
            self.scalar = true;
            self.array = true;
            self.hash = true;
            self.function = true;
            self.closure = true;
        }
    }

    /// Negate a named adverb (disable).
    pub fn negate_adverb(&mut self, name: &str) {
        match name {
            "b" | "backslash" => self.backslash = false,
            "s" | "scalar" => self.scalar = false,
            "a" | "array" => self.array = false,
            "h" | "hash" => self.hash = false,
            "f" | "function" => self.function = false,
            "c" | "closure" => self.closure = false,
            "x" | "exec" | "execute" => self.execute = false,
            "w" | "words" => self.words = false,
            "ww" | "quotewords" => self.quotewords = false,
            "to" | "heredoc" => self.heredoc = false,
            // A processor already installed by a positive adverb remains
            // installed when that adverb is later negated (Rakudo).
            "o" | "format" => {}
            "v" | "val" => self.val = false,
            "q" | "single" => self.q_mode = false,
            "qq" | "double" => self.qq_mode = false,
            _ => {} // ignore unknown adverbs
        }
    }

    /// Whether full backslash escapes are active.
    pub fn full_backslash(&self) -> bool {
        self.backslash || self.qq_mode
    }

    /// Whether any variable/closure interpolation is active.
    pub fn has_interpolation(&self) -> bool {
        self.scalar || self.array || self.hash || self.function || self.closure || self.qq_mode
    }

    /// The flags, when they interpolate anything.
    // Cost: O(1).
    pub fn interpolating(&self) -> Option<&Self> {
        self.has_interpolation().then_some(self)
    }

    /// What follows the interpolation `rest` starts with, if these flags read
    /// one there.
    // Cost: O(n), n = the length of the interpolation (a trial parse).
    pub fn interpolation_end<'a>(&self, rest: &'a str) -> Option<&'a str> {
        if rest.starts_with('{') {
            let (after, inner) = self
                .interp_closure()
                .then(|| crate::parser::primary::string::parse_braced_interpolation(rest))
                .flatten()?;
            return super::string::parse_closure_part(inner.trim())
                .ok()
                .map(|_| after);
        }
        // A refused term reads as no interpolation here: the parse of the
        // content reports it.
        try_interpolate_with_flags(rest, &mut Vec::new(), &mut String::new(), self)
            .ok()
            .flatten()
    }

    /// [`Self::interpolation_end`] for a character of a word: only one that can
    /// open an interpolation is tried.
    pub fn word_interpolation_end<'a>(&self, rest: &'a str) -> Option<&'a str> {
        (self.has_interpolation() && rest.starts_with(['$', '@', '%', '&', '{']))
            .then(|| self.interpolation_end(rest))
            .flatten()
    }

    /// Whether scalar interpolation is active.
    fn interp_scalar(&self) -> bool {
        self.scalar || self.qq_mode
    }

    /// Whether array interpolation is active.
    fn interp_array(&self) -> bool {
        self.array || self.qq_mode
    }

    /// Whether hash interpolation is active.
    fn interp_hash(&self) -> bool {
        self.hash || self.qq_mode
    }

    /// Whether function interpolation is active.
    fn interp_function(&self) -> bool {
        self.function || self.qq_mode
    }

    /// Whether closure interpolation is active.
    pub fn interp_closure(&self) -> bool {
        self.closure || self.qq_mode
    }

    /// Whether this is raw Q mode (no processing at all).
    pub fn is_raw(&self) -> bool {
        !self.full_backslash() && !self.q_mode && !self.has_interpolation()
    }
}

/// Parse colon-separated adverbs from the input string.
/// Returns the remaining input after all adverbs.
/// Example: ":s:b:c" → flags.scalar=true, flags.backslash=true, flags.closure=true
pub(super) fn parse_colon_adverbs<'a>(
    mut input: &'a str,
    flags: &mut QuoteFlags,
) -> Result<&'a str, PError> {
    loop {
        // Allow whitespace before each colon (e.g. "q :heredoc :c \"EOF\"").
        // Only commit the trim when a `:` adverb actually follows — otherwise
        // the caller must still see the whitespace, which decides whether a
        // following `(` is a delimiter (`q (...)`) or call syntax (`q(...)`).
        let trimmed = input.trim_start();
        let Some(r) = trimmed.strip_prefix(':') else {
            break;
        };
        // Handle negated adverbs (:!a, :!c, etc.)
        let (negated, r) = if let Some(after_bang) = r.strip_prefix('!') {
            (true, after_bang)
        } else {
            (false, r)
        };
        let end = r
            .find(|c: char| !c.is_alphanumeric() && c != '_' && c != '-')
            .unwrap_or(r.len());
        if end == 0 {
            break;
        }
        let adverb_name = &r[..end];
        let localized_name =
            crate::parser::stmt::simple::l10n_adverb_alias("adverb-q", adverb_name);
        let adverb_name = localized_name.as_deref().unwrap_or(adverb_name);
        let after = &r[end..];
        // A negated adverb reads as a colonpair, which has no room for a value.
        if negated && after.starts_with(['<', '[']) {
            return Err(crate::parser::primary::misc::negated_pair_value(
                adverb_name,
            ));
        }
        // `(` right after an adverb is the value of a colonpair, which no
        // adverb of a quote takes (`q:w (1 2)` is a delimiter).
        if after.starts_with('(')
            && let Ok((rest, _)) = crate::parser::primary::container::paren_expr(after)
        {
            let value = &after[..after.len() - rest.len()];
            return Err(PError::comp_adhoc(format!(
                "Invalid adverb value for :{adverb_name}{value}: RakuAST::Circumfix::Parentheses"
            )));
        }
        if !negated {
            flags.check_adverb(adverb_name)?;
        }
        if negated {
            // When negating in qq mode, expand qq_mode into individual flags first
            // so that selective negation works (e.g. qq:!a:!c disables array+closure
            // but keeps scalar, hash, function, backslash).
            flags.expand_qq_mode();
            flags.negate_adverb(adverb_name);
        } else {
            flags.apply_adverb(adverb_name);
        }
        input = after;
    }
    Ok(input)
}

/// Parse fused adverb letters after Q (e.g., Qs, Qa, Qb, Qh, Qf, Qc, Qx, Qw, Qww).
/// Returns the remaining input after the fused adverb.
pub(super) fn parse_fused_adverbs_big_q<'a>(input: &'a str, flags: &mut QuoteFlags) -> &'a str {
    let not_alnum = |r: &str| r.chars().next().is_some_and(|c| !c.is_alphanumeric());
    // Try multi-char fused adverbs first
    if let Some(r) = input.strip_prefix("ww")
        && not_alnum(r)
    {
        flags.quotewords = true;
        return r;
    }
    // Qto/.../ is the fused spelling of Q:to/.../
    if let Some(r) = input.strip_prefix("to")
        && not_alnum(r)
    {
        flags.heredoc = true;
        return r;
    }
    // Single-char fused adverbs
    type Setter = fn(&mut QuoteFlags);
    let fused: &[(char, Setter)] = &[
        ('s', |f| f.scalar = true),
        ('a', |f| f.array = true),
        ('b', |f| f.backslash = true),
        ('h', |f| f.hash = true),
        ('f', |f| f.function = true),
        ('c', |f| f.closure = true),
        ('x', |f| f.execute = true),
        ('w', |f| f.words = true),
    ];
    for &(ch, setter) in fused {
        if let Some(r) = input.strip_prefix(ch)
            && not_alnum(r)
        {
            setter(flags);
            return r;
        }
    }
    input
}

/// Parse fused adverb letters after q (e.g., qb, qw, qww).
pub(super) fn parse_fused_adverbs_small_q<'a>(input: &'a str, flags: &mut QuoteFlags) -> &'a str {
    let not_alnum = |r: &str| r.chars().next().is_some_and(|c| !c.is_alphanumeric());
    if let Some(r) = input.strip_prefix("ww")
        && not_alnum(r)
    {
        flags.quotewords = true;
        return r;
    }
    // qto/.../ and qqto/.../ are the fused spellings of q:to/.../ and qq:to/.../
    if let Some(r) = input.strip_prefix("to")
        && not_alnum(r)
    {
        flags.heredoc = true;
        return r;
    }
    if let Some(r) = input.strip_prefix('w')
        && not_alnum(r)
    {
        flags.words = true;
        return r;
    }
    if let Some(r) = input.strip_prefix('b')
        && not_alnum(r)
    {
        flags.backslash = true;
        return r;
    }
    if let Some(r) = input.strip_prefix('a')
        && not_alnum(r)
    {
        flags.array = true;
        return r;
    }
    input
}

/// Process quoted content according to the given flags.
/// This is the unified content processing function for all Q/q forms.
pub(in crate::parser) fn process_content_with_flags(
    content: &str,
    flags: &QuoteFlags,
) -> Result<Expr, PError> {
    // Raw Q mode — no processing at all
    if flags.is_raw() {
        return Ok(Expr::Literal(crate::ast::Literal::str(content.to_string())));
    }

    // q mode with only :q (single-quote semantics) — minimal processing
    if flags.q_mode && !flags.full_backslash() && !flags.has_interpolation() {
        return process_q_mode_content(content, flags);
    }

    // General processing with selective interpolation
    let mut parts: Vec<Expr> = Vec::new();
    let mut current = String::new();
    let mut rest = content;

    while !rest.is_empty() {
        // Backslash handling
        if rest.starts_with('\\') && rest.len() > 1 {
            if flags.full_backslash() {
                // `\q[...]`/`\qq[...]`/`\qw[...]` re-quote their body; they
                // produce an expression, so they are tried before the
                // char-level escape handler (which only appends to `current`).
                if let Some(r) = process_q_escape(rest, &mut parts, &mut current)? {
                    rest = r;
                    continue;
                }
                if let Some(r) = process_b_mode_escape(rest, &mut current, flags)? {
                    rest = r;
                    continue;
                }
                let (c, after_escape) = escaped_char(rest).unwrap();
                if c.is_alphanumeric() || c == '_' {
                    return Err(unrecognized_backslash_perror(c));
                }
                // Unknown non-word escape in :b mode stays literal.
                current.push('\\');
                current.push(c);
                rest = after_escape;
                continue;
            } else if flags.q_mode {
                // q-mode: handle \\, \', and \qq[]/\q:adverb{} escapes
                if let Some(r) =
                    process_q_escape_in_interpolating(rest, &mut parts, &mut current, flags)?
                {
                    rest = r;
                    continue;
                }
                // Not a recognized q escape — keep literal
                let (c, after_escape) = escaped_char(rest).unwrap();
                current.push('\\');
                current.push(c);
                rest = after_escape;
                continue;
            }
        }

        // Closure interpolation. The body may be a whole statement list
        // (`qq!{ my $t = 1; $t + 1 }!`), not just one expression, and is its
        // own Block (call frame, placeholder owner), so it goes through the
        // same helper the `"..."` parser uses.
        if flags.interp_closure()
            && rest.starts_with('{')
            && let Some((after, inner)) =
                crate::parser::primary::string::parse_braced_interpolation(rest)
        {
            let expr = super::string::parse_closure_part(inner.trim())?;
            if !current.is_empty() {
                parts.push(Expr::Literal(crate::ast::Literal::str(std::mem::take(
                    &mut current,
                ))));
            }
            parts.push(expr);
            rest = after;
            continue;
        }

        // Variable/function interpolation
        if flags.has_interpolation()
            && let Some(r) = try_interpolate_with_flags(rest, &mut parts, &mut current, flags)?
        {
            rest = r;
            continue;
        }

        // Regular character
        let ch = rest.chars().next().unwrap();
        current.push(ch);
        rest = &rest[ch.len_utf8()..];
    }

    Ok(finalize_interpolation(parts, current))
}

fn escaped_char(rest: &str) -> Option<(char, &str)> {
    let after_backslash = rest.strip_prefix('\\')?;
    let c = after_backslash.chars().next()?;
    Some((c, &after_backslash[c.len_utf8()..]))
}

/// Process content in q mode (single-quote semantics).
/// Only handles \\, \', and \qq[]/\q:adverb{} escapes.
fn process_q_mode_content(content: &str, flags: &QuoteFlags) -> Result<Expr, PError> {
    // Check for \qq or \q: escape sequences that need special handling
    if content.contains("\\qq")
        || content.contains("\\q:")
        || content.contains("\\q/")
        || content.contains("\\q[")
        || content.contains("\\q{")
        || content.contains("\\q(")
        || content.contains("\\q<")
        || content.contains("\\q|")
    {
        return process_q_mode_with_escapes(content, flags);
    }
    process_q_mode_with_escapes(content, flags)
}

/// Process q-mode content that contains \qq[] or \q:adverb{} escapes.
fn process_q_mode_with_escapes(content: &str, flags: &QuoteFlags) -> Result<Expr, PError> {
    let mut parts: Vec<Expr> = Vec::new();
    let mut current = String::new();
    let mut rest = content;

    while !rest.is_empty() {
        if rest.starts_with('\\') && rest.len() > 1 {
            if let Some(r) = process_q_escape(rest, &mut parts, &mut current)? {
                rest = r;
                continue;
            }
            // Not a recognized escape — keep literal backslash and char
            let Some((c, after_escape)) = escaped_char(rest) else {
                break;
            };
            if is_q_literal_escape(c, flags) {
                current.push(c);
                rest = after_escape;
            } else {
                current.push('\\');
                current.push(c);
                rest = after_escape;
            }
            continue;
        }

        let ch = rest.chars().next().unwrap();
        current.push(ch);
        rest = &rest[ch.len_utf8()..];
    }

    Ok(finalize_interpolation(parts, current))
}

/// Handle the embedded-quote escape family — `\q[...]`, `\qq[...]`,
/// `\q:adverbs[...]`, `\qw[...]`, `\qqw[...]` — at the start of `input`,
/// pushing the re-quoted body onto `parts` and returning the remainder.
/// Returns `None` when `input` does not start with such an escape.
///
/// `Language/quoting.rakudoc` ("Escaping") makes these legal inside EVERY
/// quoting construct, `q`, `qq`, `"..."` and heredocs alike, so this is the one
/// implementation all of the interpolation walks call: `double_quoted_string`
/// (and its smart-quote twin), `interpolate_string_content_with_modes`, and
/// `process_content_with_flags` in both its `:b` (qq) and `q` branches. They
/// used to disagree — only the `q`-with-adverbs walk knew the escape at all, so
/// `"a\qq[1+1]b"` and an `s///` replacement (which now runs on the shared `qq`
/// walk) died with "Unrecognized backslash sequence: '\q'".
pub(in crate::parser::primary) fn process_q_escape<'a>(
    input: &'a str,
    parts: &mut Vec<Expr>,
    current: &mut String,
) -> Result<Option<&'a str>, PError> {
    // \qqw[...] / \qw[...] — embedded quote-words (checked before \qq so the
    // trailing `w` isn't consumed as a plain \qq delimiter).
    if let Some((after, words)) = super::string::try_embedded_qw(input)? {
        if !current.is_empty() {
            parts.push(Expr::Literal(crate::ast::Literal::str(std::mem::take(
                current,
            ))));
        }
        parts.push(words);
        return Ok(Some(after));
    }

    // \qq[...] — interpolate inner content as qq
    if let Some(after_qq) = input.strip_prefix("\\qq")
        && let Some(r) = parse_inline_quote(after_qq, &QuoteFlags::qq_double())?
    {
        let (after, expr) = r;
        if !current.is_empty() {
            parts.push(Expr::Literal(crate::ast::Literal::str(std::mem::take(
                current,
            ))));
        }
        parts.push(expr);
        return Ok(Some(after));
    }

    // \q:adverb{...} — interpolate with specified adverbs
    if let Some(after_q) = input.strip_prefix("\\q") {
        if after_q.starts_with(':') {
            let mut flags = QuoteFlags::q_single();
            let after_adverbs = parse_colon_adverbs(after_q, &mut flags)?;
            if let Some(r) = parse_inline_quote(after_adverbs, &flags)? {
                let (after, expr) = r;
                if !current.is_empty() {
                    parts.push(Expr::Literal(crate::ast::Literal::str(std::mem::take(
                        current,
                    ))));
                }
                parts.push(expr);
                return Ok(Some(after));
            }
        }
        // \q/.../ — plain q (no interpolation)
        let Some(first) = after_q.chars().next() else {
            return Ok(None);
        };
        if !first.is_alphanumeric() && !first.is_whitespace() {
            let flags = QuoteFlags::q_single();
            if let Some(r) = parse_inline_quote(after_q, &flags)? {
                let (after, expr) = r;
                if !current.is_empty() {
                    parts.push(Expr::Literal(crate::ast::Literal::str(std::mem::take(
                        current,
                    ))));
                }
                parts.push(expr);
                return Ok(Some(after));
            }
        }
    }

    Ok(None)
}

/// Parse an inline quote from the given position (after \qq or \q:adverb).
/// Returns (remaining, expr) on success.
fn parse_inline_quote<'a>(
    input: &'a str,
    flags: &QuoteFlags,
) -> Result<Option<(&'a str, Expr)>, PError> {
    let Some(first) = input.chars().next() else {
        return Ok(None);
    };
    if first.is_alphanumeric() || first.is_whitespace() {
        return Ok(None);
    }
    let mut flags = flags.clone();

    let bracket_close = match first {
        '{' => Some('}'),
        '[' => Some(']'),
        '(' => Some(')'),
        '<' => Some('>'),
        _ => super::string::unicode_bracket_close_pub(first),
    };

    flags.quote_open = Some(first);
    flags.quote_close = Some(bracket_close.unwrap_or(first));

    if let Some(close) = bracket_close {
        let Ok((rest, content)) = super::string::read_bracketed(input, first, close, true) else {
            return Ok(None);
        };
        let expr = process_content_with_flags(content, &flags)?;
        return Ok(Some((rest, expr)));
    }

    // Symmetric delimiter
    let body = &input[first.len_utf8()..];
    let Some(end) = body.find(first) else {
        return Ok(None);
    };
    let content = &body[..end];
    let rest = &body[end + first.len_utf8()..];
    let expr = process_content_with_flags(content, &flags)?;
    Ok(Some((rest, expr)))
}

/// Process a backslash escape in :b mode (full backslash + optional sigil escaping).
/// Returns `Some(remaining)` when the escape was handled, and the error of a
/// malformed one.
fn process_b_mode_escape<'a>(
    rest: &'a str,
    current: &mut String,
    flags: &QuoteFlags,
) -> Result<Option<&'a str>, PError> {
    let Some((c, after_escape)) = escaped_char(rest) else {
        return Ok(None);
    };

    // Handle backslash-escaped sigils that would otherwise trigger interpolation
    if flags.has_interpolation() {
        match c {
            '$' if flags.interp_scalar() => {
                current.push('$');
                return Ok(Some(after_escape));
            }
            '@' if flags.interp_array() => {
                current.push('@');
                return Ok(Some(after_escape));
            }
            '%' if flags.interp_hash() => {
                current.push('%');
                return Ok(Some(after_escape));
            }
            '&' if flags.interp_function() => {
                current.push('&');
                return Ok(Some(after_escape));
            }
            '{' if flags.interp_closure() => {
                current.push('{');
                return Ok(Some(after_escape));
            }
            _ => {}
        }
    }

    // Standard escape sequences via existing handler
    if let Some((r, _needs_continue)) =
        process_escape_sequence(rest, current, &['%', '&', '{', '}', '\'', '"'])?
    {
        return Ok(Some(r));
    }

    // Non-word character: strip backslash (e.g. \| → |)
    if !c.is_alphanumeric() && c != '_' {
        current.push(c);
        return Ok(Some(after_escape));
    }

    Ok(None)
}

/// Handle q-mode escapes (\\ and \') within interpolating q content.
fn process_q_escape_in_interpolating<'a>(
    rest: &'a str,
    parts: &mut Vec<Expr>,
    current: &mut String,
    _flags: &QuoteFlags,
) -> Result<Option<&'a str>, PError> {
    let Some((c, after_escape)) = escaped_char(rest) else {
        return Ok(None);
    };
    match c {
        _ if is_q_literal_escape(c, _flags) => {
            current.push(c);
            Ok(Some(after_escape))
        }
        'q' => process_q_escape(rest, parts, current),
        _ => Ok(None),
    }
}

fn is_q_literal_escape(c: char, flags: &QuoteFlags) -> bool {
    // In q mode a backslash only escapes itself and the active delimiters
    // (`q{fo\'o}` keeps the backslash). The bare `'` case only applies when
    // no delimiter is recorded (plain `'...'` content processed here).
    c == '\\'
        || flags.quote_open == Some(c)
        || flags.quote_close == Some(c)
        || (flags.quote_open.is_none() && c == '\'')
}

/// Try interpolation based on quote flags (selective per-sigil).
fn try_interpolate_with_flags<'a>(
    rest: &'a str,
    parts: &mut Vec<Expr>,
    current: &mut String,
    flags: &QuoteFlags,
) -> Result<Option<&'a str>, PError> {
    if rest.starts_with('$') && flags.interp_scalar() {
        return interpolate_var(rest, parts, current);
    }

    if rest.starts_with('@') && flags.interp_array() {
        if !flags.qq_mode {
            // In selective :a mode, a bare `@name` stays literal; it interpolates
            // only when followed by a postcircumfix `[...]` or a `.method` call.
            let after_at = &rest[1..];
            if after_at.starts_with('*') || after_at.starts_with('!') || after_at.starts_with('?') {
                // twigil — skip to name
            } else {
                let name_end = after_at
                    .find(|c: char| !c.is_alphanumeric() && c != '_' && c != '-')
                    .unwrap_or(after_at.len());
                if name_end == 0 {
                    return Ok(None);
                }
                let after_name = &after_at[name_end..];
                if !after_name.starts_with('[') && !after_name.starts_with('.') {
                    return Ok(None); // bare @name without postcircumfix or method call
                }
            }
        }
        return interpolate_var(rest, parts, current);
    }

    if rest.starts_with('%') && flags.interp_hash() {
        if !flags.qq_mode {
            // In selective :h mode, a bare `%name` stays literal; it interpolates
            // only with a postcircumfix `<...>` / `{...}` or a `.method` call.
            let after_pct = &rest[1..];
            let name_end = after_pct
                .find(|c: char| !c.is_alphanumeric() && c != '_' && c != '-')
                .unwrap_or(after_pct.len());
            if name_end == 0 {
                return Ok(None);
            }
            let after_name = &after_pct[name_end..];
            if !after_name.starts_with('<')
                && !after_name.starts_with('{')
                && !after_name.starts_with('.')
            {
                return Ok(None);
            }
        }
        return interpolate_var(rest, parts, current);
    }

    if rest.starts_with('&') && flags.interp_function() {
        return Ok(try_interpolate_function(rest, parts, current));
    }

    Ok(None)
}

/// Interpolate a &function() call.
fn try_interpolate_function<'a>(
    rest: &'a str,
    parts: &mut Vec<Expr>,
    current: &mut String,
) -> Option<&'a str> {
    if !rest.starts_with('&') {
        return None;
    }
    let after_amp = &rest[1..];
    let name_end = after_amp
        .find(|c: char| !c.is_alphanumeric() && c != '_' && c != '-')
        .unwrap_or(after_amp.len());
    if name_end == 0 {
        return None;
    }
    let name = &after_amp[..name_end];
    let after_name = &after_amp[name_end..];

    // Must be followed by ( to be interpolated
    if !after_name.starts_with('(') {
        return None;
    }

    // Find matching )
    let paren_content = &after_name[1..];
    let mut depth = 1usize;
    let mut end = None;
    for (i, ch) in paren_content.char_indices() {
        if ch == '(' {
            depth += 1;
        }
        if ch == ')' {
            depth -= 1;
            if depth == 0 {
                end = Some(i);
                break;
            }
        }
    }
    let end = end?;

    let args_str = &paren_content[..end];
    let after_paren = &paren_content[end + 1..];

    // Parse arguments
    let args = if args_str.is_empty() {
        vec![]
    } else if let Ok((rem, expr)) = expression(args_str.trim()) {
        if rem.trim().is_empty() {
            vec![expr]
        } else {
            vec![Expr::Literal(crate::ast::Literal::str(
                args_str.to_string(),
            ))]
        }
    } else {
        vec![Expr::Literal(crate::ast::Literal::str(
            args_str.to_string(),
        ))]
    };

    if !current.is_empty() {
        parts.push(Expr::Literal(crate::ast::Literal::str(std::mem::take(
            current,
        ))));
    }
    parts.push(Expr::Call {
        name: Symbol::intern(name),
        args,
        listop: false,
    });

    Some(after_paren)
}
