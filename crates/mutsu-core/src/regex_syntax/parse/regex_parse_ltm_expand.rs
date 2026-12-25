//! The regex parser's LTM-prefix expansion of a pattern's text.
//!
//! Pure functions of the text, kept on [`RegexParser`] rather than on
//! `Interpreter` so the parser names no runtime (#20250).

use super::regex_parser::RegexParser;

impl RegexParser<'_> {
    pub fn expand_ltm_pattern(pattern: &str, sigspace: bool) -> String {
        // A leading embedded declaration (`:my %*X = (); …`) is main-slang code,
        // not part of the separated-quantifier pattern — hold it aside so a `%` in
        // it is never treated as a separator, then expand only the remainder.
        let trimmed = pattern.trim_start();
        if let Some(decl_end) = Self::leading_regex_decl_end(trimmed) {
            let lead_ws = &pattern[..pattern.len() - trimmed.len()];
            let decl = &trimmed[..decl_end];
            let rest = &trimmed[decl_end..];
            return format!(
                "{lead_ws}{decl}{}",
                Self::expand_ltm_pattern(rest, sigspace)
            );
        }
        // A leading `^` / `^^` start-of-string/line anchor is not part of the
        // quantified atom. The whole-string LTM regexes below would otherwise
        // fold it into the atom (`^\d ** 4 % '.'` -> atom `^\d`, which is not a
        // single atom), defeating single-atom detection and mis-expanding the
        // pattern as a bare `%` separator (so the anchored form silently dropped
        // the separator). Hold the anchor aside, expand the rest, re-prepend it.
        {
            let anchor_len = if trimmed.starts_with("^^") {
                2
            } else if trimmed.starts_with('^') {
                1
            } else {
                0
            };
            if anchor_len > 0 {
                let lead_ws = &pattern[..pattern.len() - trimmed.len()];
                let anchor = &trimmed[..anchor_len];
                let rest = &trimmed[anchor_len..];
                return format!(
                    "{lead_ws}{anchor}{}",
                    Self::expand_ltm_pattern(rest, sigspace)
                );
            }
        }
        let compact: String = Self::compact_regex_whitespace(pattern);
        if compact.is_empty() {
            return pattern.to_string();
        }
        // A block quantifier is match-time code, not a literal count that can
        // be lowered by the string-based LTM expansion below. In particular,
        // the bare `%` expansion would otherwise rewrite `** {2} % ','` before
        // the native parser can attach the separator to its `RepeatCode` token.
        // Leave the whole pattern for the normal parser, which evaluates the
        // block with the current capture environment.
        if Self::contains_block_quantifier(&compact) {
            return pattern.to_string();
        }

        // Under sigspace, a separated quantifier is parsed natively: the
        // per-token parser records the separator's `<.ws>` boundaries in the
        // separator plan (`consume_repeat_separator`), which keeps a frugal
        // quantifier's priority and a capture's structure intact. Expanding
        // it to text here lost both (#10339).
        if sigspace && Self::has_unquoted_ltm_separator(pattern) {
            return pattern.to_string();
        }
        if let Some(counted) = crate::regex_syntax::ltm_split::split_counted_atom(&compact) {
            let atom = counted.atom;
            let frugal = counted.frugal;
            let count_spec = counted.count;
            let sep_mode = counted.sep.map(|(mode, _)| mode);
            let full_sep_str = counted.sep.map_or("", |(_, sep)| sep);
            if frugal && (sep_mode.is_none() || !sigspace) {
                return pattern.to_string();
            }
            // `%` takes only a single atom as separator
            let (sep_atom_str, sep_rest_str) = if sep_mode.is_some() {
                Self::split_first_atom(full_sep_str)
            } else {
                (String::new(), String::new())
            };
            let sep = if sep_mode.is_some() {
                Some(sep_atom_str.as_str())
            } else {
                None
            };
            let is_single_atom = Self::is_single_regex_atom(atom);
            // The string-based LTM expansion (which duplicates the atom text and
            // wraps alternations in `(...)`) renumbers captures and introduces
            // spurious positional groups. It is only needed for the separator
            // form `**N..M %sep`. For a plain `**N..M` whose atom contains a
            // capture (positional `(...)` or named `<name>`), defer to the
            // normal parser, which produces a proper `Repeat` quantifier with
            // capture folding that preserves the Match structure.
            let atom_has_capture =
                Self::atom_contains_capture(atom) || Self::atom_contains_named_capture(atom);
            // The separator form `**N..M %sep` was previously always string-
            // expanded, which renumbers a capturing atom's group into one
            // spurious positional slot per repetition (`(\d)**4 % '.'` yielded
            // `0,1,2,3` instead of folding all four into group `0`). The native
            // separated-quantifier path now folds separated captures
            // correctly, so when the atom or the separator carries a capture
            // (and sigspace is off — the spaced expansion still inserts `<ws>`
            // the native path lacks), defer to it. Mirrors the bare-`%` path.
            // An interpolated separator is no text to glue to the atom.
            let sep_has_capture = sep.is_some_and(|s| {
                Self::atom_contains_capture(s)
                    || Self::atom_contains_named_capture(s)
                    || s.starts_with(['$', '@'])
            });
            if sep_mode.is_some() && !sigspace && (atom_has_capture || sep_has_capture) {
                return pattern.to_string();
            }
            if is_single_atom && (sep_mode.is_some() || !atom_has_capture) {
                // Detect empty range (e.g. 2..1) before LTM expansion
                let (parsed_min, parsed_max) = Self::parse_quantifier_range(count_spec);
                if let Some(max_val) = parsed_max
                    && parsed_min > max_val
                {
                    return pattern.to_string();
                }
                // A plain (no-separator) BOUNDED `**min..max` (including an
                // exact `**N`) strings out to an alternation of fully
                // unrolled literal repeats below, one branch per count from
                // `max` down to `min`. That loses the quantifier's own
                // identity: LTM measurement of the resulting bare
                // `RegexAtom::Alternation` credits it with its LONGEST
                // branch's real length and, unlike a quantifier, does not
                // end `litlen` at the atom. Rakudo's declarative prefix for
                // a bounded repeat never exceeds `min(min+1, max)`, and
                // never contributes to `litlen` at all (#9637) — both of
                // which the native `RegexQuant::Repeat` parser already
                // gets right (`build_counted`, and `regex_ltm_litend`'s
                // "a quantifier closes `litlen`" rule), so defer to it for any
                // BOUNDED count instead of string-unrolling. The unbounded
                // `**min..*` shape below is unaffected by #9637 and keeps
                // the string expansion.
                if sep_mode.is_none() && parsed_max.is_some() {
                    return pattern.to_string();
                }
                let use_spaced = sigspace && pattern.len() != compact.len();
                let expanded = if use_spaced {
                    Self::build_ltm_expansion_spaced(atom, count_spec, sep_mode, sep)
                } else {
                    Self::build_ltm_expansion(atom, count_spec, sep_mode, sep)
                };
                return if sep_rest_str.is_empty() {
                    expanded
                } else if use_spaced {
                    format!("{expanded} {sep_rest_str}")
                } else {
                    format!("{expanded}{sep_rest_str}")
                };
            }
            // The atom in front of `**` is NOT a single atom — i.e. the
            // quantified atom has preceding tokens (`Z "b" ** 2 % "; "`).
            // Letting the bare-`%` expansion below at it would treat the WHOLE
            // prefix (`Z"b"**2`) as the repeated atom and mangle the pattern
            // (the separator was silently dropped between real iterations).
            // The per-token parser attaches `Repeat` + separator natively at
            // any token position, so defer to it. (Sigspace still falls
            // through: the spaced expansion inserts `<ws>` around the
            // separator, which the native path does not.)
            if sep_mode.is_some() && !sigspace {
                return pattern.to_string();
            }
            // Fall through to let the normal parser handle ** quantifiers
        }
        if !Self::has_unquoted_ltm_separator(pattern) {
            return pattern.to_string();
        }
        if let Some((atom, sep_mode, full_sep)) =
            crate::regex_syntax::ltm_split::split_bare_separator(&compact)
        {
            let atom = atom.to_string();
            if !sigspace && (atom.ends_with("*?") || atom.ends_with("+?")) {
                return pattern.to_string();
            }
            let sep_mode = Some(sep_mode);
            // `%` takes only a single atom as separator; split off the remainder.
            let (sep_atom, sep_rest) = Self::split_first_atom(full_sep);
            let sep = Some(sep_atom.as_str());
            // So is an interpolated one (`a+ % $sep`): glued to the atom's text,
            // `$sep` and `a` would read as the variable `$sepa`.
            if sep_atom.trim_start().starts_with(['[', '$', '@']) {
                return pattern.to_string();
            }
            // When the quantified atom or the separator contains a capture, the
            // string-based expansion (`atom[sep atom]*`) would renumber captures
            // and break the Match structure. Leave the `%`/`%%` text in place so
            // the per-token parser builds a proper separator-quantifier instead.
            //
            // Under sigspace (`:s`), however, the string expansion correctly
            // inserts `<ws>` matchers around the separator, which the native
            // separator-quantifier path does not yet handle. So only defer to the
            // native path when sigspace is NOT active.
            //
            // The native separator-quantifier path now backtracks the separator
            // and an optional trailing separator against an outer anchor, so it
            // correctly handles sequential
            // alternation (`||`) atoms and frugal separators (`(.+?)`) too — and
            // unlike the string expansion it preserves the per-iteration capture
            // structure. So whenever a capture is present (and sigspace is off),
            // defer to the native path regardless of backtracking shape.
            if !sigspace
                && (Self::atom_contains_capture(&atom)
                    || Self::atom_contains_named_capture(&atom)
                    || Self::atom_contains_capture(&sep_atom)
                    || Self::atom_contains_named_capture(&sep_atom))
            {
                return pattern.to_string();
            }
            let use_spaced = sigspace && pattern.len() != compact.len();
            let build_with_rest = |expanded: String| -> String {
                if sep_rest.is_empty() {
                    expanded
                } else if use_spaced {
                    format!("{expanded} {sep_rest}")
                } else {
                    format!("{expanded}{sep_rest}")
                }
            };
            let expand = if use_spaced {
                Self::build_ltm_expansion_spaced
            } else {
                Self::build_ltm_expansion
            };
            let sp = if use_spaced { " " } else { "" };
            if let Some((prefix, quantified_tail)) = Self::split_simple_quantified_atom(&atom) {
                // `quantified_tail` still carries its trailing quantifier (e.g.
                // "\w+", "u*"). Split it off and translate it into the repetition
                // count, otherwise the atom is double-quantified: `\w+ %% X` would
                // expand to `\w+ (X \w+)*` (each iteration greedily eats a run)
                // instead of `\w (X \w)*` (one `\w` per separated item).
                let q = quantified_tail.chars().last().unwrap_or('+');
                let base = &quantified_tail[..quantified_tail.len() - q.len_utf8()];
                let count = match q {
                    '*' => "0..*",
                    '?' => "0..1",
                    _ => "1..*",
                };
                return build_with_rest(format!(
                    "{prefix}{sp}{}",
                    expand(base, count, sep_mode, sep)
                ));
            }
            // Handle prefix + quantified bracket: e.g. `'u'<cp>+` where 'u' is a
            // non-repeating prefix and only the bracket atom repeats with the separator.
            if let Some((prefix, bracket_atom, count_spec)) =
                Self::split_prefix_and_quantified_bracket(&atom)
            {
                return build_with_rest(format!(
                    "{prefix}{sp}{}",
                    expand(&bracket_atom, &count_spec, sep_mode, sep)
                ));
            }
            // Handle bracket-delimited atoms with quantifiers (e.g. `<value>*`)
            if let Some((base, count_spec)) = Self::strip_bracket_quantifier(&atom) {
                return build_with_rest(expand(&base, &count_spec, sep_mode, sep));
            }
            // Handle a `[...]` group atom with a trailing quantifier (`[.]+`,
            // `[[.]+?]*`): quantify the group once per separated item.
            if let Some((base, count_spec)) = Self::strip_group_quantifier(&atom) {
                return build_with_rest(expand(&base, &count_spec, sep_mode, sep));
            }
            // Anything else in front of the `%` is not one quantified atom: a
            // run of tokens ending in one (`b [\d]+ % "-"`, `. [x]+ % ','`).
            // Expanding that whole run as the repeated atom repeated the
            // prefix too and dropped the separator between real iterations, so
            // defer to the per-token parser, which attaches the separator to
            // the quantified token natively -- as the `**` branch above does.
            return pattern.to_string();
        }
        pattern.to_string()
    }

    pub fn build_ltm_expansion(
        atom: &str,
        count_spec: &str,
        sep_mode: Option<&str>,
        sep: Option<&str>,
    ) -> String {
        Self::build_ltm_expansion_inner(atom, count_spec, sep_mode, sep, false)
    }

    pub fn build_ltm_expansion_spaced(
        atom: &str,
        count_spec: &str,
        sep_mode: Option<&str>,
        sep: Option<&str>,
    ) -> String {
        Self::build_ltm_expansion_inner(atom, count_spec, sep_mode, sep, true)
    }

    pub fn build_ltm_expansion_inner(
        atom: &str,
        count_spec: &str,
        sep_mode: Option<&str>,
        sep: Option<&str>,
        spaced: bool,
    ) -> String {
        let (min, max) = Self::parse_quantifier_range(count_spec);

        let allow_trailing_sep = matches!(sep_mode, Some("%%"));
        let sep = sep.unwrap_or_default();
        let sp = if spaced { " " } else { "" };
        // In spaced mode, insert explicit <ws> around the separator inside
        // repetition groups so sigspace works at iteration boundaries.
        let sws = if spaced { "<ws>" } else { "" };

        let repeat_atom = |count: usize| -> String {
            if spaced {
                let atoms: Vec<&str> = (0..count).map(|_| atom).collect();
                atoms.join(" ")
            } else {
                atom.repeat(count)
            }
        };
        let build_exact_list_inner = |count: usize, trailing: bool| -> String {
            if count == 0 {
                return String::new();
            }
            let mut out = atom.to_string();
            for _ in 1..count {
                out.push_str(&format!("{sws}{sep}{sws}{atom}"));
            }
            if trailing && allow_trailing_sep {
                out.push_str(&format!("[{sws}{sep}]?"));
            }
            out
        };
        let build_exact_list = |count: usize| -> String { build_exact_list_inner(count, true) };

        if sep_mode.is_none() {
            return match max {
                // `**0` matches exactly zero repetitions — an empty match, not a
                // null regex. Emit an empty string literal (a zero-width atom)
                // rather than a bare empty pattern, which would be rejected as
                // X::Syntax::Regex::NullRegex.
                Some(max) if max == min => {
                    if min == 0 {
                        "''".to_string()
                    } else {
                        repeat_atom(min)
                    }
                }
                Some(max) => {
                    // For `**0..max`, build the 1..=max alternatives and make the
                    // whole group optional (`[...]?`) for the zero-rep case,
                    // instead of appending an empty trailing alternation branch
                    // like `(aa|a|)` — that empty branch would be misdetected as
                    // a null regex.
                    let lo = if min == 0 { 1 } else { min };
                    let alts: Vec<String> = (lo..=max).rev().map(repeat_atom).collect();
                    let core = if alts.len() == 1 {
                        alts.into_iter().next().unwrap_or_default()
                    } else {
                        // Non-capturing `[...]`: a plain `**N..M` on a
                        // non-capturing atom must not introduce a positional
                        // capture (`(...)` would). Capture-bearing atoms never
                        // reach this string-expansion path.
                        format!("[{}]", alts.join("|"))
                    };
                    if min == 0 { format!("[{core}]?") } else { core }
                }
                None => format!("{}[{sp}{atom}]*", repeat_atom(min)),
            };
        }

        if max.is_none() && min == 1 && atom.ends_with('?') && !sep.is_empty() {
            if allow_trailing_sep {
                return format!("{atom}[{sws}{sep}]?");
            }
            return atom.to_string();
        }

        match max {
            Some(max) if max == min => build_exact_list(min),
            Some(max) => {
                // LONGEST alternative first, and never an EMPTY trailing branch.
                //
                // Order: `|` is LTM, so with a purely declarative atom the
                // longest branch wins whatever the order — but an atom carrying
                // a code block ends the declarative prefix (ADR-0009), every
                // branch then measures the same prefix, and the tie breaks by
                // ORDER. Ascending order made `[ \w+ { $c++ } ] ** 1..3 % ','`
                // on "a,b,c" match just `a`, while `[ \w+ ] ** 1..3 % ','`
                // matched the whole string. A separated quantifier is greedy,
                // so the longest branch has to come first.
                //
                // Zero: `build_exact_list(0)` is the empty string, and putting
                // it LAST would make `[AA|A|]` — a trailing empty branch, which
                // is misdetected as a null regex (`roast/S05-metasyntax/
                // proto-token-ltm.t`). Build `1..=max` and make the whole group
                // optional instead. Both rules mirror the no-separator arm
                // above, which already builds its alternatives `.rev()` and
                // wraps a `**0..max` in `[...]?`.
                let lo = if min == 0 { 1 } else { min };
                let alts: Vec<String> = (lo..=max).rev().map(build_exact_list).collect();
                let core = if alts.len() == 1 {
                    alts.into_iter().next().unwrap_or_default()
                } else {
                    // Non-capturing `[...]`: a `**N..M % sep` on a
                    // non-capturing atom must not introduce a positional
                    // capture (`(...)` would, and `$/.list` answered 1 element
                    // where raku answers 0). Capture-bearing atoms and
                    // separators never reach this string expansion — they are
                    // deferred to the native separated-quantifier path above,
                    // precisely so their capture structure survives.
                    format!("[{}]", alts.join("|"))
                };
                if min == 0 { format!("[{core}]?") } else { core }
            }
            None => {
                if min == 0 {
                    // 0..* with separator: [atom[sep atom]*]?
                    let mut inner = format!("{atom}[{sws}{sep}{sws}{atom}]*");
                    if allow_trailing_sep {
                        inner.push_str(&format!("[{sws}{sep}]?"));
                    }
                    format!("[{inner}]?")
                } else {
                    // Use inner without trailing sep — the trailing sep is
                    // added after the unbounded repetition group below.
                    let mut out = build_exact_list_inner(min, false);
                    out.push_str(&format!("[{sws}{sep}{sws}{atom}]*"));
                    if allow_trailing_sep {
                        out.push_str(&format!("[{sws}{sep}]?"));
                    }
                    out
                }
            }
        }
    }
}
