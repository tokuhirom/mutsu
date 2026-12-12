use super::regex_quote_scan::RegexQuoteCursor;
use super::*;

impl Interpreter {
    /// Try to parse an inline scope modifier from the remaining source after ':'.
    /// Returns `Some(remaining)` if a modifier was recognized (and flags updated),
    /// or `None` if no modifier matched.
    pub(super) fn try_parse_inline_modifier<'a>(
        remaining: &'a str,
        ratchet: &mut bool,
        ignore_case: &mut bool,
        ignore_mark: &mut bool,
        sigspace: &mut bool,
    ) -> Option<&'a str> {
        fn is_word_boundary(rest: &str) -> bool {
            rest.is_empty() || !rest.starts_with(|c: char| c.is_ascii_alphanumeric() || c == '_')
        }
        // An adverb ends wherever an identifier would: the next character just
        // has to not continue the adverb's name. Anything else (a quote,
        // bracket, backslash, metacharacter) is the start of the atom the
        // modifier scopes over, and Rakudo needs no space there — `/:i'not('/`
        // is how CSS::Grammar spells every case-insensitive CSS keyword.
        // Longer adverbs (`:my`, `:sym<…>`, `:ss`) are still rejected, because
        // their next character IS an identifier character.
        //
        // The spellings, as rakudo takes them: `:i` / `:ignorecase` switch the
        // mode on, `:!i` off, and an integer argument — `:i(0)` or the prefix
        // form `:0i` — switches it on unless the integer is zero. A negated
        // adverb takes no argument (`:!i(1)`: the `(1)` is the next atom), and
        // a non-integer argument (`:i($x)`) is not taken either.
        let (negated, rest) = match remaining.strip_prefix('!') {
            Some(rest) => (true, rest),
            None => (false, remaining),
        };
        let digits = if negated {
            0
        } else {
            rest.bytes().take_while(u8::is_ascii_digit).count()
        };
        let prefix_value = (digits > 0).then(|| rest[..digits].bytes().any(|b| b != b'0'));
        let rest = &rest[digits..];
        const NAMES: [(&str, &str); 4] = [
            ("ratchet", "r"),
            ("ignorecase", "i"),
            ("ignoremark", "m"),
            ("sigspace", "s"),
        ];
        for (index, (long, short)) in NAMES.iter().enumerate() {
            let Some(after) = rest
                .strip_prefix(long)
                .filter(|after| is_word_boundary(after))
                .or_else(|| rest.strip_prefix(short).filter(|after| is_word_boundary(after)))
            else {
                continue;
            };
            let (value, after) = if negated {
                (false, after)
            } else if let Some(value) = prefix_value {
                (value, after)
            } else if let Some(arg) = after.strip_prefix('(')
                && let Some(close) = arg.find(')')
                && close > 0
                && arg[..close].bytes().all(|b| b.is_ascii_digit())
            {
                (arg[..close].bytes().any(|b| b != b'0'), &arg[close + 1..])
            } else {
                (true, after)
            };
            let flag = match index {
                0 => &mut *ratchet,
                1 => &mut *ignore_case,
                2 => &mut *ignore_mark,
                _ => &mut *sigspace,
            };
            *flag = value;
            return Some(after);
        }
        None
    }

    /// Whether a group `body` written inside a `:m` scope opens by switching
    /// `:m` off (`[:!m á]`, `[:m(0) á]`): its leading modifiers, read by
    /// [`Self::try_parse_inline_modifier`], leave ignoremark off. Such a group
    /// is a mark-exact level for its whole body, every `|` branch included
    /// (#18847).
    // Cost: O(m), m = the length of the body's leading modifiers.
    pub(super) fn group_opens_mark_exact(body: &str) -> bool {
        let (mut ratchet, mut ignore_case, mut ignore_mark, mut sigspace) =
            (false, false, true, false);
        let mut rest = body.trim_start();
        while let Some(after_colon) = rest.strip_prefix(':')
            && let Some(after) = Self::try_parse_inline_modifier(
                after_colon,
                &mut ratchet,
                &mut ignore_case,
                &mut ignore_mark,
                &mut sigspace,
            )
        {
            rest = after.trim_start();
        }
        !ignore_mark
    }

    /// ADR-0022 Slice 5: toggles `RegexToken::from_runtime_interpolation` in
    /// the tokenizer that runs immediately after this interpolation pass,
    /// within the same `parse_regex_uncached` call. Wrapping a substituted
    /// span in a pair of these (push once before, once after) marks every
    /// `RegexAtom::Literal` token the tokenizer builds from that span as
    /// non-declarative for LTM ranking. A reserved control character that
    /// can never appear in ordinary pattern source, mirroring
    /// `SILENT_ACTION_MARKER_PREFIX`'s convention — it never survives past
    /// the tokenizer, which strips every occurrence without emitting an
    /// atom for it, so it cannot leak into a matched literal or a
    /// displayed pattern string.
    pub(crate) const NON_DECLARATIVE_INTERP_MARK: char = '\u{1}';

    /// Was `name` (a bare, sigilless scalar name, e.g. `"x"` for `$x`)
    /// declared with `constant` and thus a value Rakudo inlines as a
    /// literal at compile time (ADR-0022 §2's "constants participate" —
    /// see the `__mutsu_constant_var::` marker written by
    /// `exec_set_local_op_inner`)? An ordinary `my`/`state`/param scalar
    /// answers `false` here even if it happens to never be reassigned:
    /// only a genuine `constant` is a Rakudo compile-time value.
    pub(in crate::runtime) fn is_compile_time_constant_scalar(&self, name: &str) -> bool {
        self.constant_marker_visible(name)
    }

    /// Whether the `'` at `at` sits inside a `"..."` literal of the pattern
    /// (`"method '" $m "' must"`), where it is plain text rather than the opener
    /// of a single-quoted literal.
    // Cost: O(n), n = `at`.
    fn regex_quote_in_dq(chars: &[char], at: usize) -> bool {
        let (mut in_sq, mut in_dq, mut esc) = (false, false, false);
        for &c in &chars[..at] {
            if esc {
                esc = false;
            } else if c == '\\' {
                esc = true;
            } else if c == '\'' && !in_dq {
                in_sq = !in_sq;
            } else if c == '"' && !in_sq {
                in_dq = !in_dq;
            }
        }
        in_dq
    }

    pub(super) fn interpolate_regex_scalars(&self, pattern: &str) -> Result<String, RuntimeError> {
        self.interpolate_regex_scalars_traced(pattern).map(|(out, _)| out)
    }

    /// [`Self::interpolate_regex_scalars`], also reporting whether the pass
    /// consulted anything but the text: a variable read (`$name`, `${name}`,
    /// `@name`, `@$name`, `(@name)`, a qq atom's thunk or array), or the
    /// enclosing pattern's `:my` names. When it did not, the output is a pure
    /// function of `pattern`, so `parse_regex` may memoize the parse by the
    /// text (`REGEX_PURE_DYNAMIC_PARSE_CACHE`). Every branch below that reads
    /// state sets `consulted` before it does.
    // Cost: O(n + k), n = the pattern's length, k = the variables it splices.
    pub(super) fn interpolate_regex_scalars_traced(
        &self,
        pattern: &str,
    ) -> Result<(String, bool), RuntimeError> {
        let consulted = std::cell::Cell::new(false);
        let chars: Vec<char> = pattern.chars().collect();
        // The quote state at `i`, carried forward as `i` advances.
        let mut quotes = RegexQuoteCursor::new();
        let mut out = String::new();
        let mut i = 0usize;
        // Scalar names introduced by an in-pattern `:my $v …` / `:let $v …`. A
        // later bare `$v` must NOT be pre-substituted from the outer `env` here —
        // its value is a *match-time* lexical (often set by a code block), so it
        // is left verbatim for the structural parser to lower to a `VarInterp`
        // atom (read from `caps.regex_vars` while matching). Tracked
        // left-to-right; a `:my` always precedes its uses.
        // A `:my` of an *enclosing* pattern counts too: this text may be one of
        // its sub-patterns, parsed by a nested call (see `ENCLOSING_REGEX_VARS`).
        let mut declared_my_vars: std::collections::HashSet<String> =
            std::collections::HashSet::new();
        // A name the text itself declares is decided by the text; any other
        // is decided by the enclosing pattern or by a variable read.
        let is_regex_local = |name: &String, declared: &std::collections::HashSet<String>| {
            if declared.contains(name) {
                return true;
            }
            consulted.set(true);
            super::regex::regex_helpers::is_enclosing_regex_var(name)
        };
        // A rule body's runtime-parameter declaration block
        // (`regex_rule_params`): its names are bound when the rule runs, so a
        // bare `$name` stays in the text, as for a `:my` lexical. The block is
        // copied through for the structural parser.
        if let Some((names, rest)) = super::regex::regex_rule_params::split_rule_params(pattern) {
            declared_my_vars.extend(names.map(str::to_string));
            let block_len = pattern.len() - rest.len();
            out.push_str(&pattern[..block_len]);
            i = pattern[..block_len].chars().count();
        }
        while i < chars.len() {
            let ch = chars[i];
            // # starts a comment — skip without interpolation.
            // #`[...] is an embedded comment; plain # is a line comment.
            if ch == '#' {
                let end = super::regex_parse::regex_comment_end(&chars, i)
                    .expect("comment marker was checked");
                out.extend(chars[i..end].iter());
                i = end;
                continue;
            }
            // A single-quoted literal (`'{{'`) is copied verbatim: its braces are
            // text, not a code block, so a `$var` after it must still be
            // interpolated. Not an apostrophe in an identifier, an escaped
            // quote, or a quote inside a `<[ ... ]>` class (no `]` between).
            if ch == '\''
                && !Self::regex_quote_in_dq(&chars, i)
                && !(i > 0 && (chars[i - 1].is_alphanumeric() || matches!(chars[i - 1], '\\' | '[')))
                && let Some(len) = chars[i + 1..]
                    .iter()
                    .scan(false, |esc, &c| {
                        let stop = !*esc && c == '\'';
                        let bad = c == ']';
                        *esc = !*esc && c == '\\';
                        Some((stop, bad))
                    })
                    .position(|(stop, bad)| stop || bad)
                && chars[i + 1 + len] == '\''
            {
                out.extend(chars[i..=i + 1 + len].iter());
                i += len + 2;
                continue;
            }
            // Skip code blocks { ... } — don't interpolate variables inside them
            if ch == '{' {
                let mut depth = 1usize;
                out.push(ch);
                i += 1;
                while i < chars.len() && depth > 0 {
                    let c = chars[i];
                    if c == '{' {
                        depth += 1;
                    } else if c == '}' {
                        depth -= 1;
                    }
                    out.push(c);
                    i += 1;
                }
                continue;
            }
            // Skip an embedded declaration `:my $x = …;` / `:our …;` / `:constant …;`
            // — its body is main-slang code, not a pattern, so a `%*var` / `@var`
            // in it (`:my %*PLAYED = ()`) must NOT be interpolated as a regex
            // variable reference. Copy through verbatim up to the `;`.
            if ch == ':' {
                let rest: String = chars[i + 1..].iter().collect();
                if rest.starts_with("my ")
                    || rest.starts_with("our ")
                    || rest.starts_with("constant ")
                    || rest.starts_with("let ")
                    || rest.starts_with("temp ")
                {
                    let decl_start = i;
                    while i < chars.len() {
                        let c = chars[i];
                        out.push(c);
                        i += 1;
                        if c == ';' {
                            break;
                        }
                    }
                    // Record the scalar names this declaration introduces so a
                    // later bare `$name` is preserved for match-time interpolation.
                    // `:my`/`:let` introduce a fresh regex-local lexical outright.
                    // `:our` looks like it refers to "existing storage" the same
                    // way `:temp`/`:constant` do, but it does not: its assigned
                    // value lives only in the match's `regex_vars` (written by the
                    // `VarDecl` atom at match time — see
                    // `regex_var_decl_atom`), never in `env`.
                    // Before ADR-0022 Slice 5 this went unnoticed because the
                    // LTM-measurement pass ran `:our`'s initializer for real (an
                    // ADR-0009 violation Slice 5 fixed), which happened to leave a
                    // real `env` entry behind for this fallback to find. Fixing
                    // that leak exposed this: without it, a later bare `$our`
                    // resolved against `env`, found nothing, and got replaced with
                    // the always-fails atom `<!>` (`roast/S05-modifier/my.t` test
                    // 12, `Grammar.parse` on `token TOP { :our $our = …; … $our }`).
                    // `:temp`/`:constant` keep the "existing storage" treatment —
                    // both genuinely write somewhere `env` can see (a real outer
                    // lexical for `:temp`, the `__mutsu_constant_var::` marker plus
                    // the constant's own value for `:constant`).
                    if rest.starts_with("my ")
                        || rest.starts_with("let ")
                        || rest.starts_with("our ")
                    {
                        let decl: String = chars[decl_start..i].iter().collect();
                        for name in super::regex_parse_core::scalar_names_in_decl(&decl) {
                            declared_my_vars.insert(name);
                        }
                    }
                    continue;
                }
            }
            // A `"..."` atom the compiler lowered to a qq thunk: splice the
            // thunk's result (installed with the regex's scope) as a literal.
            if crate::regex_qq_atoms::is_dq_opener(ch)
                && {
                    consulted.set(true);
                    true
                }
                && let Some(next) = self.splice_regex_qq_thunk_result(&chars, i, &mut out)
            {
                i = next;
                continue;
            }
            // Array interpolation in regex groups: (@name) / ( @name )
            // Expand to an alternation group from the current array value.
            if ch == '(' {
                let mut j = i + 1;
                while j < chars.len() && chars[j].is_whitespace() {
                    j += 1;
                }
                if j < chars.len() && chars[j] == '@' {
                    j += 1;
                    let name_start = j;
                    while j < chars.len()
                        && (chars[j].is_alphanumeric() || chars[j] == '_' || chars[j] == '-')
                    {
                        j += 1;
                    }
                    if j > name_start {
                        let mut k = j;
                        while k < chars.len() && chars[k].is_whitespace() {
                            k += 1;
                        }
                        if k < chars.len() && chars[k] == ')' {
                            consulted.set(true);
                            let bare_name: String = chars[name_start..j].iter().collect();
                            let sigiled_name = format!("@{}", bare_name);
                            let value = self
                                .env
                                .get(&sigiled_name)
                                .cloned()
                                .or_else(|| self.env.get(&bare_name).cloned())
                                .or_else(|| self.regex_package_chain_var_fallback(&sigiled_name))
                                .unwrap_or(Value::NIL);
                            let value = value.into_deref();
                            let entries: Vec<String> = match value.view() {
                                ValueView::Array(items, ..) => items
                                    .iter()
                                    .map(|v| {
                                        Self::escape_regex_scalar_literal(&v.to_string_value())
                                    })
                                    .collect(),
                                ValueView::Seq(items) => items
                                    .iter()
                                    .map(|v| {
                                        Self::escape_regex_scalar_literal(&v.to_string_value())
                                    })
                                    .collect(),
                                ValueView::Slip(items) => items
                                    .iter()
                                    .map(|v| {
                                        Self::escape_regex_scalar_literal(&v.to_string_value())
                                    })
                                    .collect(),
                                ValueView::Nil => Vec::new(),
                                _ => {
                                    vec![Self::escape_regex_scalar_literal(
                                        &value.to_string_value(),
                                    )]
                                }
                            };
                            if entries.is_empty() {
                                out.push_str("()");
                            } else {
                                out.push('(');
                                out.push_str(&entries.join("|"));
                                out.push(')');
                            }
                            i = k + 1;
                            continue;
                        }
                    }
                }
            }
            if ch == '\\' {
                out.push(ch);
                i += 1;
                if i < chars.len() {
                    out.push(chars[i]);
                    i += 1;
                }
                continue;
            }
            // Skip <...> angle brackets — don't interpolate variables inside them.
            // The tokenizer handles <$var>, <@var>, <{code}>, etc. directly.
            // A `<` inside a quoted literal (`'<' $tag`) is a literal char:
            // skipping it as an angle construct swallowed the pattern up to the
            // next `>`, so a following `$tag` was never interpolated
            // (Template::HAML's `find-and-preserve`, #10638).
            // `<<` is the left-word-boundary atom, not the start of a `<...>`
            // construct: emit it verbatim so a following `$var` is interpolated
            // (`s:g/<<$name>>/…/`, Inline::BASIC).
            if ch == '<'
                && chars.get(i + 1) == Some(&'<')
                && !quotes.inside_any(&chars, i)
            {
                out.push_str("<<");
                i += 2;
                continue;
            }
            if ch == '<' && !quotes.inside_any(&chars, i) {
                out.push(ch);
                let rest = &chars[i + 1..];
                let consumed = super::regex_parse_core::scan_angle_assertion_consumed(rest);
                out.extend(rest.iter().take(consumed));
                i += 1 + consumed;
                continue;
            }
            // A `$name` the parse entry points hoisted as a match-time lexical
            // (`with_match_time_scalars`, #14510) is left in the text below for
            // the structural parser's `VarInterp`; that is every bound scalar.
            // What is still spliced here: a `constant` (inlined at compile
            // time, part of the declarative LTM prefix, as on rakudo), a
            // `"..."` literal's text, and a name no scope binds.
            if ch == '$' {
                // `$$` is the end-of-line anchor, not a scalar reference. It has
                // to be recognised BEFORE the `${…}` branch below: in `/ . $${ … } /`
                // the `{` opens a code block, and reading `${ $c = $¢ }` as a
                // variable named " $c = $¢ " silently replaced the anchor plus the
                // whole block with the empty interpolation of an unknown name.
                if i + 1 < chars.len() && chars[i + 1] == '$' {
                    out.push('$');
                    out.push('$');
                    i += 2;
                    continue;
                }
                let inside_sq = quotes.inside_single(&chars, i);
                let mut j = i + 1;
                if j < chars.len() && chars[j] == '{' {
                    j += 1;
                    let name_start = j;
                    while j < chars.len() && chars[j] != '}' {
                        j += 1;
                    }
                    if j < chars.len() && j > name_start {
                        // Inside single-quoted regex literals, $ is not interpolated
                        if inside_sq {
                            out.push('$');
                            i += 1;
                            continue;
                        }
                        let name: String = chars[name_start..j].iter().collect();
                        // `${name}` is Perl 5's braced scalar: rejected, as on
                        // rakudo, rather than spliced (#18925). The parse-time
                        // validator already refuses it in a literal pattern;
                        // this covers a pattern built at run time.
                        if let Some(err) = crate::regex_syntax::obsolete_braced_name(
                            &name,
                            quotes.inside_double(&chars, i),
                        ) {
                            return Err(err);
                        }
                        // Braces holding anything but a bare identifier are no
                        // variable at all: Raku has no `${...}`, so the `$` is the
                        // end-of-string anchor and the `{ ... }` a code block
                        // (`... ${ $LEAF-IDX = 1 }`, Router::Boost; #21408).
                        // Reading it as a variable named " 1 " spliced `<!>`.
                        if !quotes.inside_double(&chars, i) {
                            out.push('$');
                            i += 1;
                            continue;
                        }
                        // A `:my`-declared regex-local var: leave `${name}`
                        // verbatim for the parser's match-time `VarInterp` lowering.
                        if is_regex_local(&name, &declared_my_vars) {
                            out.extend(chars[i..=j].iter());
                            i = j + 1;
                            continue;
                        }
                        let value = self
                            .env
                            .get(&name)
                            .cloned()
                            .or_else(|| self.env.get(&format!("${name}")).cloned())
                            .or_else(|| self.regex_package_chain_var_fallback(&format!("${name}")))
                            .unwrap_or(Value::NIL);
                        let value = value.into_deref();
                        Self::check_hash_in_regex(&value)?;
                        // The `"..."` tokenizer arm strips the mark and makes
                        // the whole literal a non-declarative atom.
                        let inside_qq = quotes.inside_double(&chars, i);
                        let is_const = self.is_compile_time_constant_scalar(&name);
                        if !is_const {
                            out.push(Self::NON_DECLARATIVE_INTERP_MARK);
                        }
                        // A Regex value: reroute through the `<$var>` tokenizer arm
                        // (rather than splicing its pattern body here) so its
                        // captures get isolated the same way `<$var>` isolates
                        // them (see `RegexAtom::CaptureIsolatedGroup`). Not inside a
                        // double-quoted regex literal — that domain is re-read
                        // verbatim as literal text by the structural parser's own
                        // `"..."` scanner, which would turn `<$name>` into four+
                        // literal characters instead of an assertion.
                        if !inside_qq
                            && matches!(
                                value.view(),
                                ValueView::Regex(_) | ValueView::RegexWithAdverbs(_)
                            )
                        {
                            out.push_str(&format!("<${name}>"));
                        } else if !inside_qq
                            && super::regex::regex_alias_var_call::ends_with_sigil_alias(&out)
                        {
                            out.push('[');
                            Self::push_value_as_regex_pattern(&value, &mut out);
                            out.push(']');
                        } else {
                            Self::push_value_as_regex_pattern(&value, &mut out);
                        }
                        if !is_const {
                            out.push(Self::NON_DECLARATIVE_INTERP_MARK);
                        }
                        i = if inside_qq {
                            j + 1
                        } else {
                            super::regex_variable_alias::variable_alias_end(&chars, j + 1)
                                .unwrap_or(j + 1)
                        };
                        continue;
                    }
                } else if j < chars.len()
                    && (chars[j].is_alphabetic()
                        || chars[j] == '_'
                        || matches!(chars[j], '*' | '?' | '^' | '.'))
                {
                    let name_start = j;
                    // Skip twigil if present
                    if matches!(chars[j], '*' | '?' | '^' | '.') {
                        j += 1;
                    }
                    while j < chars.len() {
                        if chars[j].is_alphanumeric() || chars[j] == '_' || chars[j] == '-' {
                            j += 1;
                        } else if chars[j] == ':'
                            && chars.get(j + 1) == Some(&':')
                            && chars.get(j + 2).is_some_and(|c| c.is_alphabetic() || *c == '_')
                        {
                            // `$Pkg::var`: a package-qualified scalar.
                            j += 2;
                        } else {
                            break;
                        }
                    }
                    // Inside single-quoted regex literals, $ is not interpolated
                    if inside_sq {
                        out.push('$');
                        i += 1;
                        continue;
                    }
                    // Inside a double-quoted regex literal, a `$var.method(...)`
                    // chain is a qq-string method-call interpolation (Raku
                    // interpolates `"$x.uc()"`), not a scalar followed by a
                    // match-any `.`. A bare `/ $x.foo() /` is a Raku syntax
                    // error, so this only applies within `"..."`. The chain is
                    // rewritten to a `$( … )` contextualizer, which the
                    // structural parser lowers to a match-time
                    // `RegexAtom::CodeInterp` matched literally (#10157).
                    if let Some(chain_end) = scan_interp_method_chain(&chars, j)
                        && quotes.inside_double(&chars, i)
                    {
                        out.push_str("$(");
                        out.extend(chars[i..chain_end].iter());
                        out.push(')');
                        i = chain_end;
                        continue;
                    }
                    let name: String = chars[name_start..j].iter().collect();
                    // A `:my`-declared regex-local var: leave `$name` verbatim so
                    // the structural parser lowers it to a match-time `VarInterp`
                    // atom instead of pre-substituting an outer-scope value here.
                    if is_regex_local(&name, &declared_my_vars) {
                        out.extend(chars[i..j].iter());
                        // `$foo=ATOM` is an alias to the variable: the atom
                        // is dropped (#14628).
                        i = if quotes.inside_double(&chars, i) {
                            j
                        } else {
                            super::regex_variable_alias::variable_alias_end(&chars, j).unwrap_or(j)
                        };
                        continue;
                    }
                    // A `<$re>` reference re-resolving `$re`'s OWN
                    // pattern text (issue #8951) must see `$re`'s
                    // defining scope before this call's ambient
                    // `self.env` — see `REGEX_INTERP_CLOSURE_SCOPE`.
                    let value = super::regex::regex_helpers::interp_closure_scope_get(&name)
                        .or_else(|| self.env.get(&name).cloned())
                        .or_else(|| self.env.get(&format!("${name}")).cloned())
                        .or_else(|| self.regex_package_chain_var_fallback(&format!("${name}")))
                        .unwrap_or(Value::NIL);
                    let value = value.into_deref();
                    Self::check_hash_in_regex(&value)?;
                    let inside_qq = quotes.inside_double(&chars, i);
                    // A dynamic variable is read where the cursor reaches it
                    // (a code block earlier in the pattern, or the rule that
                    // binds it, may set it): left verbatim, the structural
                    // parser lowers it to a match-time `VarInterp` (#14510).
                    if name.starts_with('*') && !inside_qq {
                        out.extend(chars[i..j].iter());
                        i = j;
                        continue;
                    }
                    let is_const = self.is_compile_time_constant_scalar(&name);
                    if !is_const {
                        out.push(Self::NON_DECLARATIVE_INTERP_MARK);
                    }
                    // A Regex value: reroute through the `<$var>` tokenizer arm so
                    // its captures get isolated (see the `${name}` arm above and
                    // `RegexAtom::CaptureIsolatedGroup`'s doc comment). Skipped inside a
                    // double-quoted regex literal (same reason as the `${name}`
                    // arm).
                    if !inside_qq
                        && matches!(
                            value.view(),
                            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_)
                        )
                    {
                        out.push_str(&format!("<${name}>"));
                    } else if !inside_qq
                        && super::regex::regex_alias_var_call::ends_with_sigil_alias(&out)
                    {
                        // The alias names the whole value (see
                        // `ends_with_sigil_alias`).
                        out.push('[');
                        Self::push_value_as_regex_pattern(&value, &mut out);
                        out.push(']');
                    } else {
                        Self::push_value_as_regex_pattern(&value, &mut out);
                    }
                    if !is_const {
                        out.push(Self::NON_DECLARATIVE_INTERP_MARK);
                    }
                    // `$foo=ATOM` is an alias to the variable: the atom is dropped
                    // (#14628).
                    i = if inside_qq {
                        j
                    } else {
                        super::regex_variable_alias::variable_alias_end(&chars, j).unwrap_or(j)
                    };
                    continue;
                } else if j < chars.len() && chars[j] == '(' {
                    // $( expr ) — scalar contextualizer. Left in the text for
                    // the structural parser, which lowers it to a
                    // `RegexAtom::CodeInterp` evaluated at match time (#10157).
                    if inside_sq {
                        out.push('$');
                        i += 1;
                        continue;
                    }
                    if let Some(close) =
                        super::regex::regex_code_interp::code_interp_close(&chars, j)
                    {
                        out.extend(chars[i..=close].iter());
                        i = close + 1;
                        continue;
                    }
                }
            }
            if ch == '@' {
                // Inside a single-quoted regex literal `@` is literal. Inside a
                // double-quoted one it follows qq-string rules (`"@a"` is
                // literal, `"@a[]"` interpolates the space-joined elements),
                // not the bare-`@name` alternation expansion below.
                if quotes.inside_single(&chars, i) {
                    out.push('@');
                    i += 1;
                    continue;
                }
                if quotes.inside_double(&chars, i)
                    && {
                        consulted.set(true);
                        true
                    }
                    && let Some(next) = self.interpolate_qq_array_in_regex(&chars, i, &mut out)
                {
                    i = next;
                    continue;
                }
                let mut j = i + 1;
                // @$var — dereference scalar as array for alternation
                if j < chars.len() && chars[j] == '$' {
                    j += 1; // skip '$'
                    let name_start = j;
                    while j < chars.len()
                        && (chars[j].is_alphanumeric() || chars[j] == '_' || chars[j] == '-')
                    {
                        j += 1;
                    }
                    if j > name_start {
                        consulted.set(true);
                        let bare_name: String = chars[name_start..j].iter().collect();
                        let value = self
                            .env
                            .get(&bare_name)
                            .cloned()
                            .or_else(|| self.env.get(&format!("${bare_name}")).cloned())
                            .unwrap_or(Value::NIL);
                        // `@$scalar` explicitly asks for the aggregate held
                        // by the scalar, so strip the item wrapper before
                        // reading through a shared cell.
                        let value = value.into_descalarized().into_deref();
                        let elements = match value.view() {
                            ValueView::Array(arr, _) => arr.as_ref().clone(),
                            ValueView::Seq(items) => crate::value::ArrayData::new(items.to_vec()),
                            ValueView::Slip(items) => {
                                crate::value::ArrayData::new(items.to_vec())
                            }
                            _ => crate::value::ArrayData::new(vec![value]),
                        };
                        // TODO: unlike bare `@name` below, a Regex-valued
                        // element here (`@$var` dereferences a scalar, not a
                        // named array variable) has no `<@name>` tokenizer
                        // form to reroute through, so its captures still leak
                        // into the outer match (same leak as bug 2's `<@var>`
                        // case, just not yet closed for this dereferenced
                        // form). Splicing the raw pattern text is unchanged
                        // from before this fix.
                        let mut alts = Vec::new();
                        for elt in &elements {
                            match elt.view() {
                                ValueView::Regex(pat) => alts.push(pat.to_string()),
                                ValueView::RegexWithAdverbs(a) => alts.push(a.pattern.to_string()),
                                _ => alts.push(Self::escape_regex_scalar_literal(
                                    &elt.to_string_value(),
                                )),
                            }
                        }
                        // ADR-0046 Slice 1 / ADR §2.1 probe R: `@$var` array
                        // deref interpolation terminates the declarative LTM
                        // prefix unconditionally, same as bare `@name` below --
                        // no `constant` exemption exists for the `@` sigil
                        // (probe J), unlike the `$`-scalar case.
                        Self::push_regex_interpolated_alternation_marked(&mut out, &alts);
                        i = j;
                        continue;
                    }
                }
                // `@*name`: the `*` twigil stays part of the name, as its
                // env key spells it.
                let twigil = usize::from(
                    chars.get(j) == Some(&'*')
                        && chars
                            .get(j + 1)
                            .is_some_and(|c| c.is_alphabetic() || *c == '_'),
                );
                if j + twigil < chars.len()
                    && (chars[j + twigil].is_alphabetic() || chars[j + twigil] == '_')
                {
                    let name_start = j;
                    j += twigil;
                    while j < chars.len()
                        && (chars[j].is_alphanumeric() || chars[j] == '_' || chars[j] == '-')
                    {
                        j += 1;
                    }
                    consulted.set(true);
                    let bare_name: String = chars[name_start..j].iter().collect();
                    let sigiled_name = format!("@{bare_name}");
                    let value =
                        super::regex::regex_helpers::interp_closure_scope_get(&sigiled_name)
                            .or_else(|| self.env.get(&sigiled_name).cloned())
                            .or_else(|| self.env.get(&bare_name).cloned())
                            .or_else(|| self.regex_package_chain_var_fallback(&sigiled_name))
                            .unwrap_or(Value::NIL);
                    // Slice 2a: a `=`-array-shared source (`my $r = @var`) promotes
                    // `@var` to a `ContainerRef` cell; deref it so the array
                    // interpolates as alternation instead of stringifying the cell.
                    // A scalar assignment may preserve itemization as
                    // `Scalar(ContainerRef(cell))`; bare `@name` needs the
                    // aggregate behind that wrapper for alternation.
                    let value = value.into_descalarized().into_deref();
                    let elements = match value.view() {
                        ValueView::Array(arr, _) => arr.as_ref().clone(),
                        ValueView::Seq(items) => crate::value::ArrayData::new(items.to_vec()),
                        ValueView::Slip(items) => crate::value::ArrayData::new(items.to_vec()),
                        _ => crate::value::ArrayData::new(vec![value]),
                    };
                    // A Regex-valued element: reroute the whole alternation
                    // through the `<@var>` tokenizer arm (which strips each
                    // element's captures — see `array_var_alternation_atom`)
                    // instead of splicing pattern text directly, same
                    // reasoning as the bare-`$var` arms above. String-only
                    // arrays keep the existing text-splice path unchanged.
                    if elements.iter().any(|elt| {
                        matches!(
                            elt.view(),
                            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_)
                        )
                    }) {
                        out.push_str(&format!("<{sigiled_name}>"));
                        i = j;
                        continue;
                    }
                    let mut alts = Vec::new();
                    for elt in &elements {
                        match elt.view() {
                            ValueView::Regex(pat) => alts.push(pat.to_string()),
                            ValueView::RegexWithAdverbs(a) => alts.push(a.pattern.to_string()),
                            _ => {
                                alts.push(Self::escape_regex_scalar_literal(&elt.to_string_value()))
                            }
                        }
                    }
                    // ADR-0046 Slice 1 / ADR §2.1 probe I/J: bare `@name`
                    // interpolation terminates the declarative LTM prefix
                    // unconditionally -- unlike the `$`-scalar case, there is
                    // no `constant` exemption for `@` (probe J: `constant
                    // @copts` terminates exactly like `my @opts`).
                    Self::push_regex_interpolated_alternation_marked(&mut out, &alts);
                    i = if quotes.inside_double(&chars, i) {
                        j
                    } else {
                        super::regex_variable_alias::variable_alias_end(&chars, j).unwrap_or(j)
                    };
                    continue;
                } else if j < chars.len()
                    && chars[j] == '('
                    && let Some(close) =
                        super::regex::regex_code_interp::code_interp_close(&chars, j)
                {
                    // `@( expr )` — list contextualizer. Left in the text for
                    // the structural parser, which lowers it to a
                    // `RegexAtom::CodeInterp` evaluated at match time
                    // (#10157); that atom terminates the declarative LTM
                    // prefix unconditionally (ADR-0046 §2.1 probe Q), like
                    // the bare `@name` above.
                    out.extend(chars[i..=close].iter());
                    i = close + 1;
                    continue;
                }
            }
            out.push(ch);
            i += 1;
        }
        Ok((out, consulted.get()))
    }

    /// Convert a Value to its regex pattern representation and push to output.
    /// Handles Nil (always-fail), Regex, Junction (alternation), and literals.
    /// Check if a pattern string contains `$varname` references to undeclared
    /// variables. Used by the `<$var>` handler to detect undeclared variables
    /// in the resolved pattern content (one level of reinterpretation).
    pub(super) fn check_undeclared_vars_in_pattern(&self, pattern: &str) -> Option<RuntimeError> {
        let chars: Vec<char> = pattern.chars().collect();
        let mut i = 0;
        while i < chars.len() {
            if chars[i] == '$' {
                let mut j = i + 1;
                // `$?LINE` & co. are compile-time constants of the code that
                // mentions them, never variables to look up (#16603).
                let compile_time_const = chars.get(j) == Some(&'?');
                // Skip twigil if present
                if j < chars.len() && matches!(chars[j], '*' | '?' | '^' | '.') {
                    j += 1;
                }
                if !compile_time_const
                    && j < chars.len()
                    && (chars[j].is_alphabetic() || chars[j] == '_')
                {
                    let name_start = i + 1; // include twigil in name
                    let mut end = j;
                    while end < chars.len()
                        && (chars[end].is_alphanumeric() || chars[end] == '_' || chars[end] == '-')
                    {
                        end += 1;
                    }
                    let name: String = chars[name_start..end].iter().collect();
                    // A `<$re>` reference re-resolving `$re`'s own pattern
                    // text (issue #8951) must check `$re`'s defining scope
                    // too, or a legitimately-captured lexical is reported as
                    // undeclared just because it is absent from THIS call's
                    // ambient `self.env` — see `REGEX_INTERP_CLOSURE_SCOPE`.
                    if super::regex::regex_helpers::interp_closure_scope_get(&name).is_none()
                        && self.env.get(&name).is_none()
                        && self.env.get(&format!("${name}")).is_none()
                    {
                        let symbol = format!("${name}");
                        let msg = format!("Variable '{symbol}' is not declared");
                        let mut attrs = std::collections::HashMap::new();
                        attrs.insert("symbol".to_string(), Value::str(symbol));
                        attrs.insert("message".to_string(), Value::str(msg.clone()));
                        let ex = Value::make_instance(Symbol::intern("X::Undeclared"), attrs);
                        let mut err = RuntimeError::new(msg.to_string());
                        err.exception = Some(Box::new(ex));
                        return Some(err);
                    }
                    i = end;
                    continue;
                }
            }
            i += 1;
        }
        None
    }

    pub(super) fn push_value_as_regex_pattern(value: &Value, out: &mut String) {
        match value.view() {
            ValueView::Nil => out.push_str("<!>"),
            ValueView::Regex(pat) => out.push_str(&pat),
            ValueView::RegexWithAdverbs(a) => out.push_str(&a.pattern),
            ValueView::Junction { values, .. } => {
                // Expand junction values as alternation [v1|v2|...]
                // TODO: same capture leak as bug 2 of
                // `todo/tickets/stored-regex-loses-its-defining-scope-lexicals.md`
                // (out of scope for that fix): a Regex-valued junction member's
                // pattern text is spliced verbatim here, so `any(rx/(a)/, ...)`
                // interpolated into an outer regex still leaks its positional and
                // named captures into the outer match's numbering. Fixing this
                // would need the same `<$var>`-style reroute (there is no
                // `<$var>`-junction tokenizer form to reroute through yet).
                out.push('[');
                for (idx, v) in values.iter().enumerate() {
                    if idx > 0 {
                        out.push('|');
                    }
                    match v.view() {
                        ValueView::Regex(pat) => out.push_str(&pat),
                        ValueView::RegexWithAdverbs(a) => out.push_str(&a.pattern),
                        _ => out.push_str(&Self::escape_regex_scalar_literal(&v.to_string_value())),
                    }
                }
                out.push(']');
            }
            _ => out.push_str(&Self::escape_regex_scalar_literal(&value.to_string_value())),
        }
    }

    /// Check if a value is a Hash and throw X::Syntax::Reserved if so.
    fn check_hash_in_regex(value: &Value) -> Result<(), RuntimeError> {
        if matches!(value.view(), ValueView::Hash(_)) {
            let msg = "The use of hashes in regexes is reserved";
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("message".to_string(), Value::str(msg.to_string()));
            let ex = Value::make_instance(Symbol::intern("X::Syntax::Reserved"), attrs);
            let mut err = RuntimeError::new(msg);
            err.exception = Some(Box::new(ex));
            return Err(err);
        }
        Ok(())
    }

    pub(in crate::runtime) fn escape_regex_scalar_literal(input: &str) -> String {
        let mut out = String::new();
        for ch in input.chars() {
            // Whitespace cannot be backslash-escaped in regex source: `\ ` is the
            // unspace form, which raku rejects ("No unspace allowed in regex").
            // Emit the codepoint form instead so an interpolated " ", "\t" or
            // "\r\n" still matches literally.
            if ch.is_whitespace() {
                out.push_str(&format!("\\x[{:02X}]", ch as u32));
                continue;
            }
            // Escape EVERY non-identifier char, not an enumerated metachar
            // list: an interpolated scalar matches *literally* (raku does not
            // re-parse it as regex source), and the enumerated approach leaked
            // whichever metachar it forgot — `~` (the goal-match marker)
            // survived to the structural parser as a bare `TildeMarker` atom
            // and panicked the matcher (Text::CSV 55_combi with `~` as a
            // quote/sep/escape char). A backslash before any non-alphanumeric
            // char is always a literal in regex slang, so blanket-escaping is
            // safe; alphanumerics and `_` must stay bare (escaping them would
            // CREATE class shorthands like `\d`/`\w`).
            if !ch.is_alphanumeric() && ch != '_' {
                out.push('\\');
            }
            out.push(ch);
        }
        out
    }

    /// Whether `s` has a `{` or `}` that is regex code (or the end of an
    /// injected code block) rather than a literal character. Tracks single quotes, double quotes, backslash escapes and
    /// `<[...]>` character classes; a quote or class left unterminated is
    /// answered conservatively (any `{` counts), so a malformed pattern can
    /// never hide a code block behind a stray quote.
    // Cost: O(n), n = pattern length.
    fn has_code_brace(s: &str) -> bool {
        let chars: Vec<char> = s.chars().collect();
        let mut i = 0usize;
        let (mut in_squote, mut in_dquote, mut in_class) = (false, false, false);
        let mut prev: Option<char> = None;
        while i < chars.len() {
            let c = chars[i];
            if c == '\\' {
                // The escaped character is never a delimiter or a brace.
                prev = chars.get(i + 1).copied().or(Some(c));
                i += 2;
                continue;
            }
            if in_squote {
                if c == '\'' {
                    in_squote = false;
                }
            } else if in_class {
                if c == ']' {
                    in_class = false;
                }
            } else if in_dquote {
                if c == '"' {
                    in_dquote = false;
                } else if c == '{' || c == '}' {
                    return true;
                }
            } else {
                match c {
                    // An unbalanced `}` closes a code block the pattern never
                    // opened (`1} if say "pwnd"; #`): as dangerous as a `{`.
                    '{' | '}' => return true,
                    // An apostrophe inside an identifier (`don't`) is not a quote.
                    '\'' if !prev.is_some_and(|p| p.is_alphanumeric() || p == '_') => {
                        in_squote = true
                    }
                    '"' => in_dquote = true,
                    '[' if prev == Some('<')
                        || (matches!(prev, Some('+' | '-' | '!'))
                            && i >= 2
                            && chars[i - 2] == '<') =>
                    {
                        in_class = true
                    }
                    _ => {}
                }
            }
            prev = Some(c);
            i += 1;
        }
        // Unterminated quote or class: do not trust the scan.
        (in_squote || in_dquote || in_class) && (s.contains('{') || s.contains('}'))
    }

    /// Check if a regex pattern string contains dangerous code that could
    /// be used for injection attacks. Returns true if the pattern is dangerous.
    pub(super) fn contains_dangerous_regex_code(pattern: &str) -> bool {
        let s = pattern.trim();
        // Check for nested assertions: <$var>, <@var> inside a reinterpreted string
        if s.contains("<$") || s.contains("<@") {
            return true;
        }
        // Check for code interpolation patterns
        if s.contains("$(") || s.contains("@(") {
            return true;
        }
        // A `{` that opens a code block (`{ ... }`, `<{ ... }>`, `<?{ ... }>`, a
        // closure inside a double-quoted string). A `{` or `}` that is only a
        // character -- single-quoted (`'{'`), backslash-escaped (`\{`), in a
        // `<[...]>` class, or a lone `}` -- is not code, and rakudo accepts it
        // in an interpolated pattern (`'a' '{' ',' '3' '}'`).
        if Self::has_code_brace(s) {
            return true;
        }
        // Check for dynamic lookups: <::(...)>
        if s.contains("::(") {
            return true;
        }
        // Check for double-quoted strings with interpolation. A naive
        // split-on-`"` parity count misfires on a `"` that is itself just a
        // literal character inside a single-quoted literal (`'boundary="'`)
        // or a character class (`<-["]>` — matching anything but `"`), both
        // legal regex source with no double-quote region at all: verified
        // against `raku` directly, `'a' ~~ /<$p>/` for
        // `$p = Q/'boundary="' $<b>=[<-["]>+] '"'/` matches (see
        // `t/regex-interp-capture-alias.t`). Track single-quote and `[...]`
        // char-class state so a `"` inside either is never treated as a
        // double-quote delimiter.
        if s.contains('"') {
            let mut in_squote = false;
            let mut in_dquote = false;
            let mut class_depth: u32 = 0;
            let mut dq_chunk = String::new();
            for c in s.chars() {
                match c {
                    '[' if !in_squote && !in_dquote => class_depth += 1,
                    ']' if !in_squote && !in_dquote && class_depth > 0 => class_depth -= 1,
                    '\'' if !in_dquote && class_depth == 0 => in_squote = !in_squote,
                    '"' if !in_squote && class_depth == 0 => {
                        if in_dquote
                            && (dq_chunk.contains('$')
                                || dq_chunk.contains('@')
                                || dq_chunk.contains('%')
                                || dq_chunk.contains('&'))
                        {
                            return true;
                        }
                        in_dquote = !in_dquote;
                        dq_chunk.clear();
                    }
                    _ if in_dquote => dq_chunk.push(c),
                    _ => {}
                }
            }
        }
        // Check for named rule with parens containing code: <alpha(...)>
        if super::regex_ltm_split::contains_named_rule_call_with_args(s) {
            return true;
        }
        // Check for :my variable declaration
        if s.contains(":my ") || s.contains(":our ") {
            return true;
        }
        // Check for "$x:(..." extended colonpair syntax
        if s.contains(":(") {
            return true;
        }
        false
    }

    /// Check if a regex pattern string contains a longname alias
    /// (e.g., `<IO::File=bar>` or `<::IO::File=bar>`): a `::` in the alias
    /// position, i.e. before the first `=` that is not a `=>` fat arrow.
    /// A long name on the RHS (`<dt=Foo::Bar::rule>`) is a legal aliased
    /// call to a fully-qualified subrule and must NOT be flagged.
    pub(super) fn contains_longname_alias(pattern: &str) -> bool {
        let s = pattern.trim();
        let bytes = s.as_bytes();
        let mut i = 0;
        while i < bytes.len() {
            if bytes[i] == b'=' {
                if i + 1 < bytes.len() && bytes[i + 1] == b'>' {
                    i += 2;
                    continue;
                }
                // Pattern text, not a symbol: split without interning.
                return crate::qualified::text_segments(&s[..i]).nth(1).is_some();
            }
            i += 1;
        }
        false
    }

    /// Validate the tail of a subrule-assertion name. Per S05, no characters
    /// other than the recognised continuations may follow the initial
    /// identifier of a `<ident...>` subrule. Returns a malformed-regex error
    /// when, for example, a bare regex metacharacter (`*`, `|`, `&`, ...)
    /// immediately follows the identifier (e.g. `<test*>`). A proto-regex
    /// candidate reference such as `<value:sym<number>>` or
    /// `<value:<number>>` is the one additional valid continuation: the
    /// variant name is enclosed in its own angle brackets.
    pub(super) fn check_subrule_name_tail(name: &str) -> Option<RuntimeError> {
        let proto_variant = name.find('<').is_some_and(|open| {
            name.ends_with('>') && (name[..open].ends_with(":sym") || name[..open].ends_with(':'))
        });
        let mut chars = name.chars().peekable();
        // The leading identifier must start with an alphabetic char or `_`.
        match chars.peek() {
            Some(c) if c.is_alphabetic() || *c == '_' => {}
            _ => return None,
        }
        // Consume the (possibly long) identifier: word characters plus the
        // intra-identifier connectors `-`, `'`, and `::` package separators.
        while let Some(&c) = chars.peek() {
            if c.is_alphanumeric() || c == '_' || c == '-' || c == '\'' || c == ':' {
                chars.next();
            } else {
                break;
            }
        }
        // Whatever remains is the tail. An empty tail or a tail beginning with
        // an allowed continuation is fine; anything else is malformed.
        match chars.peek() {
            // End of name, argument list, alias, method-args, or a passed regex.
            None | Some('(') | Some('=') => None,
            Some(c) if c.is_whitespace() => None,
            Some('<') if proto_variant => None,
            Some(_) => {
                let msg = "Unable to parse regex; couldn't find delimiter";
                let mut attrs = std::collections::HashMap::new();
                attrs.insert("message".to_string(), Value::str(msg.to_string()));
                let ex =
                    Value::make_instance(Symbol::intern("X::Syntax::Regex::Unterminated"), attrs);
                let mut err = RuntimeError::new(msg);
                err.exception = Some(Box::new(ex));
                Some(err)
            }
        }
    }

    /// Create an X::Syntax::Regex::Alias::LongName error.
    pub(super) fn make_longname_alias_error() -> RuntimeError {
        let msg = "Can't use a long name as a regex alias";
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("message".to_string(), Value::str(msg.to_string()));
        let ex = Value::make_instance(Symbol::intern("X::Syntax::Regex::Alias::LongName"), attrs);
        let mut err = RuntimeError::new(msg);
        err.exception = Some(Box::new(ex));
        err
    }

    /// The `X::SecurityPolicy::Eval` a prohibited regex interpolation throws,
    /// with rakudo's payload; its message is the class's own.
    pub(super) fn make_security_policy_error() -> RuntimeError {
        let mut attrs = std::collections::HashMap::new();
        attrs.insert(
            "payload".to_string(),
            Value::str("Prohibited regex interpolation".to_string()),
        );
        let ex = Value::make_instance(Symbol::intern("X::SecurityPolicy::Eval"), attrs);
        RuntimeError::from_exception_value(ex)
    }
}

/// Starting at `start` (just past a scanned `$var` name), scan a chain of
/// `.method(...)` calls (`.flip()`, `.flip().uc()`, `.substr(0,3)`), respecting
/// nested parens in the argument lists. Returns the end index of the chain when
/// it contains at least one parenthesized method call, else `None` (a bare
/// `.method` without parens does not interpolate). Used to interpolate a
/// `$var.method(...)` term inside a double-quoted regex literal.
fn scan_interp_method_chain(chars: &[char], start: usize) -> Option<usize> {
    let mut i = start;
    let mut saw_call = false;
    while i < chars.len() && chars[i] == '.' {
        let mut k = i + 1;
        let id_start = k;
        while k < chars.len() && (chars[k].is_alphanumeric() || chars[k] == '_' || chars[k] == '-')
        {
            k += 1;
        }
        if k == id_start || k >= chars.len() || chars[k] != '(' {
            break;
        }
        let mut depth = 0usize;
        while k < chars.len() {
            match chars[k] {
                '(' => depth += 1,
                ')' => {
                    depth -= 1;
                    if depth == 0 {
                        k += 1;
                        break;
                    }
                }
                _ => {}
            }
            k += 1;
        }
        if depth != 0 {
            break;
        }
        i = k;
        saw_call = true;
    }
    saw_call.then_some(i)
}
