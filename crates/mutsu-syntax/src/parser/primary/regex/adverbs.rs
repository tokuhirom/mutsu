//! Adverb parsing, validation, and regex-with-adverbs building.

use std::sync::Arc;

use super::stray_closer::{RegexHome, regex_error};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::regex_lit::{RegexLit, RegexLitAdverbs};
use crate::parser::helpers::parenthesized;
use crate::parser::parse_result::{PError, PResult};
use crate::symbol::Symbol;

/// Validate a regex pattern at parse time, converting any ParseFailure to a
/// PError. `written` is the regex as it stands in the unit, whose rest from
/// there on is `text`.
// Cost: the engine's parse of `pattern`.
pub(super) fn validate_regex_pattern_or_perror(
    pattern: &str,
    written: &str,
    text: &str,
    home: RegexHome<'_>,
) -> Result<(), PError> {
    check_quoted_terms(pattern)
        .and_then(|()| crate::parse_hooks::validate_regex(pattern))
        .map_err(|error| regex_error(error, written, text, home))?;
    super::solitary_modifier::refuse(written, text)
}

/// The compile error of a `"…"` term of `pattern` with Perl 5's `->` after an
/// interpolated variable (`/"$x->y"/`), as in a string.
// Cost: O(n), n = length of `pattern`.
fn check_quoted_terms(pattern: &str) -> Result<(), ParseFailure> {
    if !pattern.contains("->") {
        return Ok(());
    }
    let refused = std::cell::RefCell::new(None);
    crate::regex_qq_atoms::replace_atoms(pattern, |body| {
        if body.contains("->")
            && let Err(error) = crate::parser::interpolate_qq_content(body)
        {
            refused.borrow_mut().get_or_insert(error);
        }
        None
    });
    refused.into_inner().map_or(Ok(()), Err)
}

/// Validate the body of a `token`, `rule` or `regex` declaration at parse time.
// Cost: the engine's parse of `pattern`.
pub(in crate::parser) fn validate_rule_body(
    pattern: &str,
    has_sym: bool,
) -> Result<(), ParseFailure> {
    check_quoted_terms(pattern)?;
    crate::parse_hooks::validate_regex_declaration(pattern, has_sym)
}

/// `construct` does not take `adverb`.
fn regex_adverb_error(adverb: &str, construct: &str) -> PError {
    let message = format!("Adverb {adverb} not allowed on {construct}");
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "adverb",
        crate::ast::compile_error::ErrAttr::str(adverb.to_string()),
    );
    attrs.insert(
        "construct",
        crate::ast::compile_error::ErrAttr::str(construct.to_string()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::Regex::Adverb"),
        attrs,
    );
    PError::fatal_with_exception(message, Box::new(ex))
}

/// Adverbs parsed from a match/subst/rx expression.
#[derive(Default)]
pub(super) struct MatchAdverbs {
    /// Adverbs in source order, retained for RakuAST. The execution fields
    /// below intentionally remain the normalized representation used by the
    /// existing matcher.
    pub(super) source: Vec<(String, Option<String>)>,
    pub(super) global: bool,
    pub(super) exhaustive: bool,
    pub(super) overlap: bool,
    /// Raw `:x` adverb argument spec: a count (`"3"`) or a range (`"1..3"`),
    /// kept as a string so the substitution can support range arguments.
    pub(super) repeat: Option<String>,
    pub(super) ignore_case: bool,
    pub(super) ignore_mark: bool,
    pub(super) samemark: bool,
    pub(super) samecase: bool,
    pub(super) sigspace: bool,
    pub(super) samespace: bool,
    pub(super) ratchet: bool,
    pub(super) pos: bool,
    /// Literal argument of `:pos(N)` (anchor position), if given.
    pub(super) pos_value: Option<usize>,
    /// Non-literal argument of `:pos(EXPR)` (e.g. `:p($!pos)`), parsed as a
    /// full expression to be re-evaluated at every match. Mutually exclusive
    /// with `pos_value` (a literal parses into that field instead).
    pub(super) pos_expr: Option<Box<crate::ast::Expr>>,
    pub(super) continue_: bool,
    /// Literal argument of `:continue(N)` / `:c(N)` (search-from position), if given.
    pub(super) continue_value: Option<usize>,
    /// Non-literal argument of `:continue(EXPR)` / `:c(EXPR)`. See `pos_expr`.
    pub(super) continue_expr: Option<Box<crate::ast::Expr>>,
    pub(super) nth: Option<String>,
}

impl MatchAdverbs {
    /// Set the flag fields from the flags `source` lists; `:ii`, `:mm` and
    /// `:ss` imply `:i`, `:m` and `:s`.
    // Cost: O(a), a = number of adverbs.
    fn set_flags_from_source(&mut self) {
        let has = |flag: &str| {
            self.source
                .iter()
                .any(|(name, _)| flag_adverb(name) == Some(flag))
        };
        let (samecase, samemark, samespace) = (has("ii"), has("mm"), has("ss"));
        let (ignore_case, ignore_mark, sigspace) = (has("i"), has("m"), has("s"));
        let (ratchet, global, exhaustive, overlap) = (has("r"), has("g"), has("ex"), has("ov"));
        self.samecase = samecase;
        self.samemark = samemark;
        self.samespace = samespace;
        self.ignore_case = ignore_case || samecase;
        self.ignore_mark = ignore_mark || samemark;
        self.sigspace = sigspace || samespace;
        self.ratchet = ratchet;
        self.global = global;
        self.exhaustive = exhaustive;
        self.overlap = overlap;
    }
}

/// The short name of the on/off adverb `name`; `None` for one that takes a
/// value (`:x`, `:nth`, `:pos`, ...).
fn flag_adverb(name: &str) -> Option<&'static str> {
    Some(match name {
        "i" | "ignorecase" => "i",
        "ii" | "samecase" => "ii",
        "m" | "ignoremark" => "m",
        "mm" | "samemark" => "mm",
        "s" | "sigspace" => "s",
        "ss" | "samespace" => "ss",
        "r" | "ratchet" => "r",
        "g" | "global" => "g",
        "ex" | "exhaustive" => "ex",
        "ov" | "overlap" => "ov",
        _ => return None,
    })
}

/// True for boolean-switch regex adverbs that take no runtime value (unlike the
/// value adverbs `:x`, `:nth`, `:pos`, `:continue`, `:g`).
pub(super) fn is_boolean_flag_adverb(name: &str) -> bool {
    matches!(
        name,
        "i" | "ignorecase"
            | "ii"
            | "samecase"
            | "s"
            | "sigspace"
            | "ss"
            | "samespace"
            | "m"
            | "ignoremark"
            | "mm"
            | "samemark"
            | "r"
            | "ratchet"
            | "ex"
            | "exhaustive"
            | "ov"
            | "overlap"
    )
}

/// True when a boolean-flag adverb argument is not a compile-time constant.
/// These adverbs (`:i`, `:m`, `:s`, ...) are compile-time switches, so their
/// value must be a literal (`:i(1)`, `:i(True)`) — any variable reference
/// (`:i($i)`, `:i(@*ARGS[0])`, `:i($obj.attr)`) is X::Value::Dynamic. We detect
/// non-constness by the presence of a sigil that begins a variable name (a
/// regular or twigil'd lexical/dynamic/attribute variable).
fn contains_dynamic_var(src: &str) -> bool {
    let bytes = src.as_bytes();
    bytes.windows(2).any(|w| {
        matches!(w[0], b'$' | b'@' | b'%' | b'&')
            && (w[1].is_ascii_alphabetic()
                || matches!(w[1], b'_' | b'*' | b'!' | b'.' | b'^' | b':' | b'<'))
    })
}

/// Whether `construct` takes the regex adverb `name`: a regex literal takes none
/// that says where to match, a substitution none that finds overlapping
/// matches, and only a substitution has a replacement to give the case, the
/// marks or the spacing of the match to.
fn construct_takes(construct: &str, name: &str) -> bool {
    match name {
        "ov" | "overlap" | "ex" | "exhaustive" => construct == "m",
        "g" | "global" | "p" | "pos" | "c" | "continue" | "x" | "nth" | "st" | "nd" | "rd"
        | "th" => construct != "rx",
        "ii" | "samecase" | "mm" | "samemark" | "ss" | "samespace" => {
            matches!(construct, "s" | "S")
        }
        _ => true,
    }
}

/// Reject obsolete Perl 5 trailing regex modifiers (e.g., m/pattern/i, m/pattern/g).
/// In Raku, adverbs come before the delimiter (:i, :g), not after.
pub(super) fn reject_trailing_p5_modifiers(rest: &str) -> Result<(), PError> {
    // Collect consecutive ASCII lowercase letters immediately after closing delimiter
    let modifier_str: String = rest
        .chars()
        .take_while(|c| c.is_ascii_lowercase())
        .collect();
    if !modifier_str.is_empty() {
        // Check if the next char after the modifier letters is NOT alphanumeric/underscore/hyphen
        // (to avoid false positives like m/foo/method where "method" is an identifier)
        let after_mods = &rest[modifier_str.len()..];
        let next_ch = after_mods.chars().next();
        let is_standalone = match next_ch {
            None => true,
            Some(c) => !c.is_ascii_alphanumeric() && c != '_' && c != '-',
        };
        if is_standalone {
            let old = format!("/{}", modifier_str);
            let replacement = match modifier_str.as_str() {
                "m" => "^^ and $$ anchors",
                "s" => ". to match any character",
                "i" => ":i or :ignorecase adverb",
                "x" => ":x or :sigspace adverb",
                "g" => ":g or :global adverb",
                "e" => "an EVAL block",
                _ => "a Raku adverb",
            };
            return Err(PError::obsolete(&old, replacement));
        }
    }
    Ok(())
}

/// Raku allows whitespace between a quote-like operator and its adverbs, and
/// between consecutive adverbs (`s :g :i/pat/repl/`, `m :i /B/`, `tr :d/b//`).
/// Returns `input` with that leading whitespace stripped, but ONLY when an
/// adverb really follows — a plain `s /pat/repl/` (whitespace before the
/// *delimiter*) must be left untouched, because the callers use the presence of
/// that whitespace to decide whether `(` opens a delimiter or a call.
pub(super) fn skip_ws_before_adverb(input: &str) -> Option<&str> {
    let trimmed = input.trim_start();
    if trimmed.len() == input.len() {
        return None;
    }
    let rest = trimmed.strip_prefix(':')?;
    let c = rest.chars().next()?;
    // `::Foo` is a package name, never an adverb; an adverb name starts with an
    // identifier character (`:g`, `:samecase`) or a digit (`:2nd`).
    (c.is_ascii_alphanumeric() || c == '_').then_some(trimmed)
}

/// True when `input` opens with an adverb, with or without leading whitespace.
pub(super) fn starts_with_adverb(input: &str) -> bool {
    input.starts_with(':') || skip_ws_before_adverb(input).is_some()
}

/// Parse a `:pos(EXPR)` / `:continue(EXPR)` adverb argument that is not a
/// compile-time literal as a standalone Raku expression (e.g. `$!pos`,
/// `$obj.offset`), to be re-evaluated fresh at every match — see
/// `Expr::MatchRegexDynamicAdverbs`. Returns `None` (the same "no explicit
/// position" fallback as before dynamic arguments were supported) when `src`
/// does not parse cleanly as one expression with nothing left over.
fn parse_dynamic_adverb_arg(src: &str) -> Option<Box<crate::ast::Expr>> {
    match crate::parser::expr::expression(src) {
        Ok((rest, expr)) if rest.trim().is_empty() => Some(Box::new(expr)),
        _ => None,
    }
}

/// Parse the adverbs of a quoting construct. `construct` is the name Rakudo
/// reports an adverb the construct does not take against: `m`, `rx`, `s` or
/// `S` (`ms`/`ss` report as `m`/`s`).
pub(super) fn parse_match_adverbs<'a>(
    input: &'a str,
    construct: &str,
) -> PResult<'a, MatchAdverbs> {
    let mut spec = input;
    let mut adverbs = MatchAdverbs::default();
    loop {
        if !spec.starts_with(':') {
            match skip_ws_before_adverb(spec) {
                Some(after_ws) => spec = after_ws,
                None => break,
            }
        }
        let mut r = &spec[1..];
        // `:!i`: a negated flag adverb (#22962).
        let negated = r.starts_with('!');
        if negated {
            r = &r[1..];
        }
        let mut leading_digits = String::new();
        while let Some(ch) = r.chars().next() {
            if ch.is_ascii_digit() {
                leading_digits.push(ch);
                r = &r[ch.len_utf8()..];
            } else {
                break;
            }
        }

        let mut name = String::new();
        while let Some(ch) = r.chars().next() {
            if ch.is_alphanumeric() || ch == '_' || ch == '-' {
                name.push(ch);
                r = &r[ch.len_utf8()..];
            } else {
                break;
            }
        }
        if name.is_empty() {
            break;
        }
        if let Some(canonical) = crate::parser::stmt::simple::l10n_adverb_alias("adverb-rx", &name)
        {
            name = canonical;
        }
        if !construct_takes(construct, &name) {
            return Err(regex_adverb_error(&name, construct));
        }

        let mut arg: Option<&str> = None;
        if !negated && r.starts_with('(') {
            let Some((content, after)) = parenthesized(r) else {
                return Err(PError::expected("closing ')' in regex modifier"));
            };
            arg = Some(content);
            r = after;
        }

        // A value-taking match adverb (`:nth`, `:th`, `:x`) takes its argument
        // in parens only. Square brackets are regex *delimiters*, so
        // `m:nth[5]/fo+/` would read `[5]` as the pattern and choke on the
        // trailing `/fo+/` — Rakudo reports the cascade as X::Comp::Group.
        // Reject the bracket form directly with the same exception type.
        if arg.is_none()
            && leading_digits.is_empty()
            && matches!(name.as_str(), "nth" | "st" | "nd" | "rd" | "th" | "x")
            && r.starts_with('[')
        {
            let message = format!(
                "Adverb :{} takes its argument in parentheses, not square brackets",
                name
            );
            let mut attrs = crate::ast::compile_error::ErrAttrs::new();
            attrs.insert(
                "message",
                crate::ast::compile_error::ErrAttr::str(message.clone()),
            );
            let ex = crate::ast::compile_error::CompileError::make_instance(
                Symbol::intern("X::Comp::Group"),
                attrs,
            );
            return Err(PError::fatal_with_exception(message, Box::new(ex)));
        }

        // The argument of a value adverb is read where the match is built. A
        // mistake in it (`:nth("\d")`) is the unit's compile error.
        if let Some(source) = arg
            && matches!(
                name.as_str(),
                "nth" | "st" | "nd" | "rd" | "th" | "x" | "p" | "pos" | "c" | "continue"
            )
            && source.contains(|c: char| !c.is_ascii_digit())
        {
            crate::parser::parse_result::matched(
                crate::parser::primary::parse_bounded_call_arg_list(source.trim()),
            )?;
        }

        // A boolean-flag regex adverb (`:i`, `:s`, `:m`, ...) is a compile-time
        // switch and cannot take a runtime value: `m:i(@*ARGS[0])/`, and as
        // Rakudo reads it also `m:i(1)/`, is X::Value::Dynamic ("Adverb i value
        // must be known at compile time"). `:ex(0)` and `:ov(0)` are read.
        if let Some(arg_src) = arg
            && is_boolean_flag_adverb(&name)
            && (contains_dynamic_var(arg_src) || !matches!(flag_adverb(&name), Some("ex" | "ov")))
        {
            let message = format!("Adverb {} value must be known at compile time", name);
            let mut attrs = crate::ast::compile_error::ErrAttrs::new();
            attrs.insert(
                "message",
                crate::ast::compile_error::ErrAttr::str(message.clone()),
            );
            let ex = crate::ast::compile_error::CompileError::make_instance(
                Symbol::intern("X::Value::Dynamic"),
                attrs,
            );
            return Err(PError::fatal_with_exception(message, Box::new(ex)));
        }

        // A flag may be switched off, and the last spelling of it wins:
        // `:!i`, `:0i`, `:g(0)`, and `:i:!i`.
        if let Some(flag) = flag_adverb(&name) {
            let number = arg.map_or(leading_digits.as_str(), str::trim);
            let is_zero = !number.is_empty() && number.bytes().all(|b| b == b'0');
            adverbs
                .source
                .retain(|(earlier, _)| flag_adverb(earlier) != Some(flag));
            if !negated && !is_zero {
                adverbs.source.push((name, None));
            }
            spec = r;
            continue;
        }

        let source_name = if leading_digits.is_empty() {
            name.clone()
        } else {
            format!("{leading_digits}{name}")
        };
        adverbs.source.push((source_name, arg.map(str::to_string)));

        if name == "p" || name == "pos" {
            adverbs.pos = true;
            // `:pos(N)` anchors the match to character offset N. A non-literal
            // argument (`:pos($x)`) is parsed as a full expression and
            // re-evaluated at every match; if that also fails to parse, the
            // position stays None, falling back to $/.to (previous behavior).
            if let Some(s) = arg {
                let trimmed = s.trim();
                if let Ok(n) = trimmed.parse::<usize>() {
                    adverbs.pos_value = Some(n);
                } else if !trimmed.is_empty() {
                    adverbs.pos_expr = parse_dynamic_adverb_arg(trimmed);
                }
            }
        } else if name == "c" || name == "continue" {
            adverbs.continue_ = true;
            if let Some(s) = arg {
                let trimmed = s.trim();
                if let Ok(n) = trimmed.parse::<usize>() {
                    adverbs.continue_value = Some(n);
                } else if !trimmed.is_empty() {
                    adverbs.continue_expr = parse_dynamic_adverb_arg(trimmed);
                }
            }
        } else if matches!(name.as_str(), "nth" | "st" | "nd" | "rd" | "th") {
            // `:st`, `:nd`, `:rd` and `:th` are exact aliases of `:nth` (S05 /
            // `Language/regexes.rakudoc`: "There's actually no difference
            // between the `:nth` adverb and the rest. You choose them only
            // based on legibility"). Both the ordinal-prefix spelling
            // (`:1st`, `:2nd`, `:3rd`, `:4th`) and the parenthesised argument
            // (`:st(1|8)`, `:nth(1,3)`) select the same match ordinal(s).
            if !leading_digits.is_empty() {
                adverbs.nth = Some(leading_digits.clone());
            } else if let Some(raw) = arg {
                adverbs.nth = Some(raw.trim().to_string());
            }
        } else if name == "x" {
            // `:x(N)` (exact count) or `:x(1..3)` (range): keep the raw argument
            // string for the substitution to parse. `:Nx` carries the count in
            // `leading_digits`.
            if let Some(raw) = arg {
                let trimmed = raw.trim();
                if !trimmed.is_empty() {
                    adverbs.repeat = Some(trimmed.to_string());
                }
            } else if !leading_digits.is_empty() {
                adverbs.repeat = Some(leading_digits.clone());
            }
        } else if !leading_digits.is_empty() && name == "x" {
            adverbs.repeat = Some(leading_digits.clone());
        } else {
            // Any other adverb — including the Perl 5 regex adverb `:P5` /
            // `:Perl5`, which Rakudo and roast dropped (ADR-0138) — is one this
            // construct does not take.
            return Err(regex_adverb_error(&name, construct));
        }

        spec = r;
    }
    adverbs.set_flags_from_source();
    Ok((spec, adverbs))
}

pub(super) fn parse_compact_match_adverbs<'a>(
    input: &'a str,
    adverbs: &mut MatchAdverbs,
) -> &'a str {
    // The ONLY colonless compact match adverb Raku recognizes is a single
    // `s` directly after `m` (`ms/pattern/`, shorthand for `m:s/pattern/`,
    // per roast/S05-modifier/sigspace.t). Every other letter combination —
    // `mg`, `mi`, `mp5`, `mss`, etc. — is NOT valid Raku (`raku -e 'mi/x/'`
    // dies "Missing required term after infix"); a real routine call or
    // bareword can start with `m` followed by any of those letters (e.g. a
    // `whenever`-bound sigilless `\msg` used as `msg.gist`), so consuming
    // more than this one specific case here mis-parses an ordinary
    // identifier as a bogus regex literal (see
    // news/2026-08/compact-match-adverb-overreach-mis-parses-bareword.md).
    if let Some(rest) = input.strip_prefix('s') {
        adverbs.sigspace = true;
        adverbs.source.push(("s".to_string(), None));
        rest
    } else {
        input
    }
}

pub(super) fn apply_inline_match_adverbs(pattern: String, adverbs: &MatchAdverbs) -> String {
    let inline: String = [
        (adverbs.ratchet, ":ratchet "),
        (adverbs.sigspace, ":s "),
        (adverbs.ignore_mark, ":m "),
        (adverbs.ignore_case, ":i "),
    ]
    .into_iter()
    .filter_map(|(on, adverb)| on.then_some(adverb))
    .collect();
    if inline.is_empty() {
        return pattern;
    }
    crate::regex_source_scan::behind_adverbs(&inline, &pattern)
}

/// Check whether adverbs require a RegexWithAdverbs value (vs plain Regex).
pub(super) fn adverbs_need_value(adverbs: &MatchAdverbs) -> bool {
    adverbs.global
        || adverbs.exhaustive
        || adverbs.overlap
        || adverbs.repeat.is_some()
        || adverbs.nth.is_some()
        || adverbs.pos
        || adverbs.continue_
        || adverbs.ignore_case
        || adverbs.sigspace
        || adverbs.samecase
        || adverbs.samespace
}

/// The regex literal of `pattern` written with the parsed `adverbs`.
pub(super) fn build_regex_with_adverbs(pattern: String, adverbs: &MatchAdverbs) -> RegexLit {
    RegexLit::adverbed(
        pattern,
        RegexLitAdverbs {
            global: adverbs.global,
            exhaustive: adverbs.exhaustive,
            overlap: adverbs.overlap,
            pos: adverbs.pos,
            pos_value: adverbs.pos_value,
            continue_: adverbs.continue_,
            continue_value: adverbs.continue_value,
            ignore_case: adverbs.ignore_case,
            sigspace: adverbs.sigspace,
            samecase: adverbs.samecase,
            samespace: adverbs.samespace,
            source_adverbs: Some(Arc::new(adverbs.source.clone())),
            display_pattern: None,
        },
    )
}
