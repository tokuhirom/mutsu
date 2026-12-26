use super::regex_quote_scan::RegexQuoteCursor;
use super::*;

impl Interpreter {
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
                && !regex_quote_in_dq(&chars, i)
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
                if let Some(declarator) = mutsu_syntax::regex_source_scan::regex_declarator(&rest)
                {
                    let decl_start = i;
                    i = crate::regex_code_nested::decl_clause_end(&chars, i);
                    out.extend(&chars[decl_start..i]);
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
                    if matches!(declarator, "my" | "let" | "our")
                    {
                        let decl: String = chars[decl_start..i].iter().collect();
                        for name in super::regex_parse_core::scalar_names_in_decl(&decl) {
                            declared_my_vars.insert(name);
                        }
                        declared_my_vars.extend(super::regex_parse_core::array_names_in_decl(&decl));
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
                        let sigiled_name: String = chars[name_start - 1..j].iter().collect();
                        if k < chars.len()
                            && chars[k] == ')'
                            && !is_regex_local(&sigiled_name, &declared_my_vars)
                        {
                            consulted.set(true);
                            let bare_name: String = chars[name_start..j].iter().collect();
                            let value = self
                                .env
                                .get(&sigiled_name)
                                .cloned()
                                .or_else(|| self.env.get(&bare_name).cloned())
                                .or_else(|| self.regex_package_chain_var_fallback(&sigiled_name))
                                .unwrap_or(Value::NIL);
                            let value = value.into_deref().without_regex_roles();
                            let entries: Vec<String> = match value.view() {
                                ValueView::Array(items, ..) => items
                                    .iter()
                                    .map(|v| {
                                        escape_regex_scalar_literal(&v.to_string_value())
                                    })
                                    .collect(),
                                ValueView::Seq(items) => items
                                    .iter()
                                    .map(|v| {
                                        escape_regex_scalar_literal(&v.to_string_value())
                                    })
                                    .collect(),
                                ValueView::Slip(items) => items
                                    .iter()
                                    .map(|v| {
                                        escape_regex_scalar_literal(&v.to_string_value())
                                    })
                                    .collect(),
                                ValueView::Nil => Vec::new(),
                                _ => {
                                    vec![escape_regex_scalar_literal(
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
            // `<$.x>`: the accessor's value read as a pattern, `<{ $.x }>`.
            if ch == '<'
                && !quotes.inside_any(&chars, i)
                && let Some(end) = accessor_interp_end(&chars, i + 1)
                && chars.get(end) == Some(&'>')
            {
                out.push_str("<{");
                out.extend(chars[i + 1..end].iter());
                out.push_str("}>");
                i = end + 1;
                continue;
            }
            // `<@x>`, `<?@x>`, `<!@x>`, `<y=@x>` of an array the pattern
            // declares: `<@(@x)>`, read at match time too. So is `<@$x>` or
            // `<$$x>` of any variable, and an array under an alias, which
            // keeps the captures of the element that matched.
            if ch == '<'
                && !quotes.inside_any(&chars, i)
                && let Some((at, end)) = array_assertion(&chars, i)
                && (chars[at + 1] == '$'
                    || chars[at - 1] == '='
                    || is_regex_local(&chars[at..end].iter().collect(), &declared_my_vars))
            {
                // `<.@x>` captures nothing, as `<@x>` does not.
                out.extend(chars[i..at].iter().filter(|c| **c != '.'));
                out.push(chars[at]);
                out.push('(');
                out.extend(chars[at..end].iter());
                out.push_str(")>");
                i = end + 1;
                continue;
            }
            if ch == '<' && !quotes.inside_any(&chars, i) {
                out.push(ch);
                let rest = &chars[i + 1..];
                let consumed = super::regex_parse_core::scan_angle_assertion_consumed(rest);
                // A look-around body may declare: its names are the pattern's.
                let body = &rest[..consumed.min(rest.len())];
                for at in (0..body.len()).filter(|&at| body[at] == ':') {
                    let decl: String = body[at + 1..].iter().collect();
                    if matches!(
                        mutsu_syntax::regex_source_scan::regex_declarator(&decl),
                        Some("my" | "let" | "our")
                    ) {
                        let end = crate::regex_code_nested::decl_clause_end(body, at);
                        let decl: String = body[at..end].iter().collect();
                        declared_my_vars
                            .extend(super::regex_parse_core::scalar_names_in_decl(&decl));
                        declared_my_vars
                            .extend(super::regex_parse_core::array_names_in_decl(&decl));
                    }
                }
                out.extend(rest.iter().take(consumed));
                i += 1 + consumed;
                continue;
            }
            // `@x` of an array the pattern declares, whose elements are only
            // known where the cursor reaches it: the contextualizer `@(@x)`.
            if ch == '@'
                && !quotes.inside_any(&chars, i)
                && let Some(end) = array_name_end(&chars, i)
                && is_regex_local(&chars[i..end].iter().collect(), &declared_my_vars)
            {
                out.push_str("@(");
                out.extend(chars[i..end].iter());
                out.push(')');
                i = end;
                continue;
            }
            // `$.x`, `@.x`, `$.x(1)`: a call on `self`, made where the cursor
            // reaches it: the contextualizer `$($.x)` (#23182).
            if !quotes.inside_any(&chars, i)
                && let Some(end) = accessor_interp_end(&chars, i)
            {
                out.push(ch);
                out.push('(');
                out.extend(chars[i..end].iter());
                out.push(')');
                i = end;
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
                        let value = value.into_deref().without_regex_roles();
                        check_hash_in_regex(&value)?;
                        // The `"..."` tokenizer arm strips the mark and makes
                        // the whole literal a non-declarative atom.
                        let inside_qq = quotes.inside_double(&chars, i);
                        let is_const = self.is_compile_time_constant_scalar(&name);
                        if !is_const {
                            out.push(crate::runtime::regex_parser::RegexParser::NON_DECLARATIVE_INTERP_MARK);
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
                            push_value_as_regex_pattern(&value, &mut out);
                            out.push(']');
                        } else {
                            push_value_as_regex_pattern(&value, &mut out);
                        }
                        if !is_const {
                            out.push(crate::runtime::regex_parser::RegexParser::NON_DECLARATIVE_INTERP_MARK);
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
                    let value = value.into_deref().without_regex_roles();
                    check_hash_in_regex(&value)?;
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
                        out.push(crate::runtime::regex_parser::RegexParser::NON_DECLARATIVE_INTERP_MARK);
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
                        push_value_as_regex_pattern(&value, &mut out);
                        out.push(']');
                    } else {
                        push_value_as_regex_pattern(&value, &mut out);
                    }
                    if !is_const {
                        out.push(crate::runtime::regex_parser::RegexParser::NON_DECLARATIVE_INTERP_MARK);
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
                        let elements = self.interpolated_elements(value);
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
                                _ => alts.push(escape_regex_scalar_literal(
                                    &elt.to_string_value(),
                                )),
                            }
                        }
                        // ADR-0046 Slice 1 / ADR §2.1 probe R: `@$var` array
                        // deref interpolation terminates the declarative LTM
                        // prefix unconditionally, same as bare `@name` below --
                        // no `constant` exemption exists for the `@` sigil
                        // (probe J), unlike the `$`-scalar case.
                        crate::runtime::regex_parser::RegexParser::push_regex_interpolated_alternation_marked(&mut out, &alts);
                        i = j;
                        continue;
                    }
                }
                // `@*name`, `@^name`: the twigil stays part of the name, as
                // its env key spells it.
                let twigil = usize::from(
                    matches!(chars.get(j), Some('*' | '^'))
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
                    let elements = self.interpolated_elements(value);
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
                                alts.push(escape_regex_scalar_literal(&elt.to_string_value()))
                            }
                        }
                    }
                    // ADR-0046 Slice 1 / ADR §2.1 probe I/J: bare `@name`
                    // interpolation terminates the declarative LTM prefix
                    // unconditionally -- unlike the `$`-scalar case, there is
                    // no `constant` exemption for `@` (probe J: `constant
                    // @copts` terminates exactly like `my @opts`).
                    crate::runtime::regex_parser::RegexParser::push_regex_interpolated_alternation_marked(&mut out, &alts);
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
    ///
    /// `is_text`: the pattern is a string's text, which declares nothing
    /// itself, so its arrays and hashes are checked too.
    // Cost: O(n) plus one env lookup per variable, n = length of the pattern.
    pub(super) fn check_undeclared_vars_in_pattern(
        &self,
        pattern: &str,
        is_text: bool,
    ) -> Option<RuntimeError> {
        for (sigil, name) in pattern_variables(pattern) {
            let symbol = format!("{sigil}{name}");
            // A `<$re>` reference re-resolving `$re`'s own pattern
            // text (issue #8951) must check `$re`'s defining scope
            // too, or a legitimately-captured lexical is reported as
            // undeclared just because it is absent from THIS call's
            // ambient `self.env` — see `REGEX_INTERP_CLOSURE_SCOPE`.
            let known = |key: &str| {
                super::regex::regex_helpers::interp_closure_scope_get(key).is_some()
                    || self.env.get(key).is_some()
            };
            let undeclared = if sigil == '$' {
                !known(&name) && self.env.get(&symbol).is_none()
            } else {
                is_text && !known(&symbol) && self.get_our_var(&symbol).is_none()
            };
            if undeclared {
                let msg = format!(
                    "Variable '{symbol}' is not declared. Perhaps you forgot a 'sub' if this was\nintended to be part of a signature?"
                );
                let mut attrs = crate::value::ValueMap::default();
                attrs.insert("symbol".to_string(), Value::str(symbol));
                attrs.insert("message".to_string(), Value::str(msg));
                return Some(RuntimeError::typed("X::Undeclared", attrs));
            }
        }
        None
    }



}

/// The variables the text of a pattern reads, by sigil and name (twigil
/// included), outside its literals, character classes, comments and code. A
/// compile-time constant (`$?LINE`, #16603) and a `%` that separates the
/// repetitions of the atom before it are none. Nor is a variable that a
/// `:my ...;` clause before it declares.
// Cost: O(n * d), n = length of the pattern, d = variables it declares.
fn pattern_variables(pattern: &str) -> Vec<(char, String)> {
    let chars: Vec<char> = pattern.chars().collect();
    let is_word = |ch: &char| ch.is_alphanumeric() || matches!(ch, '_' | '-');
    let mut found = Vec::new();
    let mut declared: Vec<(char, String)> = Vec::new();
    let mut before = '|';
    let mut i = 0;
    while let Some(&ch) = chars.get(i) {
        let mut end = i + 1;
        match ch {
            '\\' => end = i + 2,
            '\'' => {
                while chars.get(end).is_some_and(|c| *c != '\'') {
                    end += if chars[end] == '\\' { 2 } else { 1 };
                }
                end += 1;
            }
            '{' => end = matching_close(&chars, i, '}').map_or(end, |at| at + 1),
            ':' if mutsu_syntax::regex_source_scan::declares_at(&chars, i) => {
                end = crate::regex_code_nested::decl_clause_end(&chars, i);
                // What is left of the `=` are the names, the rest is code.
                let clause = &chars[i..end];
                let names = clause.iter().position(|c| *c == '=').unwrap_or(clause.len());
                for (at, sigil) in clause[..names].iter().enumerate() {
                    if matches!(sigil, '$' | '@' | '%') {
                        let name = clause[at + 1..names].iter().take_while(|c| is_word(c));
                        declared.push((*sigil, name.collect()));
                    }
                }
            }
            '<' if matches!(chars.get(end), Some('[' | '-' | '+')) => {
                while chars.get(end).is_some_and(|c| *c != '>') {
                    end += if chars[end] == '\\' { 2 } else { 1 };
                }
            }
            '#' => end = crate::runtime::regex_parse::regex_comment_end(&chars, i).unwrap_or(end),
            '$' | '@' | '%' => {
                let twigil = chars
                    .get(end)
                    .filter(|c| matches!(c, '*' | '?' | '^' | '.'));
                let start = end + usize::from(twigil.is_some());
                let separates = ch == '%' && !matches!(before, '|' | '&' | '[' | '(');
                if chars.get(start).is_some_and(|c| c.is_alphabetic() || *c == '_') {
                    let len = chars[start..].iter().take_while(|c| is_word(c)).count();
                    let name: String = chars[end..start + len].iter().collect();
                    let variable = (ch, name);
                    if twigil != Some(&'?') && !separates && !declared.contains(&variable) {
                        found.push(variable);
                    }
                    end = start + len;
                }
            }
            _ => {}
        }
        if !ch.is_whitespace() {
            before = ch;
        }
        i = end;
    }
    found
}

/// The end of the array name `@name` that starts at `at`; `None` when no plain
/// name follows the `@`.
// Cost: O(n), n = length of the name.
fn array_name_end(chars: &[char], at: usize) -> Option<usize> {
    let name = chars.get(at + 1..).filter(|_| chars.get(at) == Some(&'@'))?;
    name.first()
        .filter(|c| c.is_alphabetic() || **c == '_')?;
    let len = name
        .iter()
        .take_while(|c| c.is_alphanumeric() || matches!(c, '_' | '-'))
        .count();
    Some(at + 1 + len)
}

/// Where the variable of the assertion `<@x>`, `<@$x>` or `<$$x>` at `open`
/// starts and ends (its contextualizer sigil included), also
/// behind a `?`, a `!`, a `.` or an alias `y=`.
// Cost: O(n), n = length of the assertion.
fn array_assertion(chars: &[char], open: usize) -> Option<(usize, usize)> {
    let mut at = open + 1;
    if matches!(chars.get(at), Some('?' | '!' | '.')) {
        at += 1;
    } else if !matches!(chars.get(at), Some('@' | '$')) {
        let alias = chars.get(at..)?;
        let is_word = |c: &char| c.is_alphanumeric() || matches!(c, '_' | '-' | '\'');
        let len = alias.iter().take_while(|c| is_word(c)).count();
        at += len + 1;
        if len == 0 || chars.get(at - 1) != Some(&'=') {
            return None;
        }
    }
    let end = if chars.get(at + 1) == Some(&'$') && matches!(chars.get(at), Some('@' | '$')) {
        // The name after the inner sigil ends as an array's does.
        let name = chars.get(at + 2..)?;
        name.first().filter(|c| c.is_alphabetic() || **c == '_')?;
        at + 2
            + name
                .iter()
                .take_while(|c| c.is_alphanumeric() || matches!(c, '_' | '-'))
                .count()
    } else {
        array_name_end(chars, at)?
    };
    (chars.get(end) == Some(&'>')).then_some((at, end))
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

impl Interpreter {
    /// The elements an interpolated array alternates over, each regex among
    /// them (a named one, or one with roles) as `listed_regex_value` says.
    // Cost: O(e), e = elements.
    fn interpolated_elements(&self, value: Value) -> Vec<Value> {
        let items = match value.view() {
            ValueView::Array(items, _) => items.iter().cloned().collect(),
            ValueView::Seq(items) => items.to_vec(),
            ValueView::Slip(items) => items.to_vec(),
            _ => vec![value],
        };
        items
            .into_iter()
            .map(|item| self.listed_regex_value(item))
            .collect()
    }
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
                    _ => out.push_str(&escape_regex_scalar_literal(&v.to_string_value())),
                }
            }
            out.push(']');
        }
        _ => out.push_str(&escape_regex_scalar_literal(&value.to_string_value())),
    }
}

/// Check if a value is a Hash and throw X::Syntax::Reserved if so.
fn check_hash_in_regex(value: &Value) -> Result<(), RuntimeError> {
    if matches!(value.view(), ValueView::Hash(_)) {
        let msg = "The use of hashes in regexes is reserved";
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("message".to_string(), Value::str(msg.to_string()));
        let ex = Value::make_instance(crate::sym!("X::Syntax::Reserved"), attrs);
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

/// Starting at `start` (just past a scanned `$var` name), scan the postfix
/// chain a double-quoted string would interpolate: calls (`.flip().uc()`) and
/// subscripts (`<m>`, `[1]`, `{$k}`, each also after a `.`). As in a string,
/// the chain ends at its last closing bracket, so a trailing bare `.method`
/// is text. Returns the end index, or `None` when nothing follows the name.
/// Used to interpolate a `$var.method(...)` or `$var<key>` term inside a
/// double-quoted regex literal.
// Cost: O(n), n = chars of the chain.
fn scan_interp_method_chain(chars: &[char], start: usize) -> Option<usize> {
    let mut end = None;
    let mut i = start;
    while let Some(&c) = chars.get(i) {
        let open = if c == '.' { i + 1 } else { i };
        let mut k = open;
        if c == '.' {
            while k < chars.len()
                && (chars[k].is_alphanumeric() || chars[k] == '_' || chars[k] == '-')
            {
                k += 1;
            }
        }
        let called = k > open;
        let closer = match chars.get(k) {
            Some('(') if called => ')',
            // `.name` with no call yet: more of the chain may follow, and a
            // subscript only after another `.` (`$f.txt[0]` is text).
            Some('.') if called => {
                i = k;
                continue;
            }
            _ if called => break,
            Some('<') => '>',
            Some('[') => ']',
            Some('{') => '}',
            _ => break,
        };
        let Some(after) = matching_close(chars, k, closer) else {
            break;
        };
        i = after;
        end = Some(after);
    }
    end
}

/// The index past the `closer` that matches the opening bracket at `open`.
// Cost: O(n), n = chars up to it.
fn matching_close(chars: &[char], open: usize, closer: char) -> Option<usize> {
    let opener = chars[open];
    let mut depth = 0usize;
    for (at, &c) in chars.iter().enumerate().skip(open) {
        if c == opener {
            depth += 1;
        } else if c == closer {
            depth -= 1;
            if depth == 0 {
                return Some(at + 1);
            }
        }
    }
    None
}

/// The index just past the accessor call `$.name`, `@.name` or `$.name(...)`
/// that starts at `chars[i]`; `None` when none does.
// Cost: O(n), n = the call's length.
fn accessor_interp_end(chars: &[char], i: usize) -> Option<usize> {
    if !matches!(chars.get(i), Some('$' | '@')) || chars.get(i + 1) != Some(&'.') {
        return None;
    }
    let starts_name = |c: Option<&char>| c.is_some_and(|c| c.is_alphabetic() || *c == '_');
    if !starts_name(chars.get(i + 2)) {
        return None;
    }
    let mut j = i + 3;
    while let Some(c) = chars.get(j) {
        let joins = matches!(c, '-' | '\'') && starts_name(chars.get(j + 1));
        if !(c.is_alphanumeric() || *c == '_' || joins) {
            break;
        }
        j += 1;
    }
    if chars.get(j) == Some(&'(')
        && let Some(close) = super::regex::regex_code_interp::code_interp_close(chars, j)
    {
        return Some(close + 1);
    }
    Some(j)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn interpolate_array_var_into_alternation() {
        let mut interp = Interpreter::default();
        interp.env.insert(
            "@list".to_string(),
            Value::array(vec![
                Value::str_from("x"),
                Value::str_from("xx"),
                Value::str_from("xxxx"),
            ]),
        );
        let interpolated = interp.interpolate_regex_scalars(" ||@list ").unwrap();
        // ADR-0046 Slice 1: the spliced alternation is wrapped in
        // `NON_DECLARATIVE_INTERP_MARK` (`\u{1}`) so the tokenizer marks its
        // tokens as non-declarative for LTM ranking (array interpolation
        // terminates the declarative prefix unconditionally, ADR §2.1). The
        // `||` sequential-alternation separator is still correctly detected
        // from the real preceding text, not the mark.
        assert_eq!(
            interpolated,
            format!(
                " ||{mark}x||xx||xxxx{mark} ",
                mark = crate::runtime::regex_parser::RegexParser::NON_DECLARATIVE_INTERP_MARK
            )
        );
    }

    #[test]
    fn scalar_inside_single_quoted_regex_atom_is_literal() {
        let interp = Interpreter::default();
        let interpolated = interp.interpolate_regex_scalars("'$param'").unwrap();
        // $ inside single-quoted regex atoms should not be interpolated —
        // the $ is kept literal per Raku spec.
        assert_eq!(interpolated, "'$param'");
    }
}
