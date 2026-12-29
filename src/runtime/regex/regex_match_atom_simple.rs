use super::super::*;
use super::regex_casefold::casefold_eq;
use crate::regex_syntax::case_runs::casefold_text_end;
use super::regex_eval_class::{
    class_matches_cluster_base, class_matches_crlf, composite_item_matches,
    composite_probe_chars,
};
use super::regex_grammar_cursor::RuleEntry;
use super::regex_helpers::{
    LTM_DECLARATIVE_MODE, grapheme_end, is_grapheme_boundary, is_word_char, matches_named_builtin,
};
use super::regex_ltm_fate::{ltm_fate_frame_close_into, ltm_fate_frame_open, ltm_record_fate};
use super::regex_ltm_rank::{LtmAtomMode, ltm_atom_mode};
use crate::runtime::regex_parse::RegexParseMode;

impl Interpreter {
    /// Match `<~~>`: re-match the enclosing regex (whose source text the atom
    /// carries) at `pos`. The recursive invocation gets its own discarded
    /// `Match`, so its captures never reach the caller's `$/`.
    ///
    /// A recursion that re-enters the same source at the same position cannot
    /// consume anything, so it fails rather than looping — without that guard
    /// `rx/ <~~> a /` would recurse until the stack ran out.
    pub(super) fn regex_match_recurse_self(
        &mut self,
        source: &str,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
    ) -> Option<usize> {
        use crate::runtime::regex_parse::RECURSE_SELF_STACK;
        let already_active = RECURSE_SELF_STACK.with(|s| {
            s.borrow()
                .iter()
                .any(|(src, at)| *at == pos && &**src == source)
        });
        if already_active {
            return None;
        }
        let pattern = self.with_object_texts(|me| me.parse_regex(source))?;
        let key: std::rc::Rc<str> = std::rc::Rc::from(source);
        RECURSE_SELF_STACK.with(|s| s.borrow_mut().push((key, pos)));
        let out = self
            .regex_match_end_from_caps_in_pkg(&pattern, chars, pos, pkg)
            .map(|(end, _discarded_caps)| end);
        RECURSE_SELF_STACK.with(|s| {
            s.borrow_mut().pop();
        });
        out
    }

    /// The end of one atom at `pos`, without captures: the position-only
    /// matcher the compiled engine's `Assert` op and the LTM NFA's probe leaves
    /// use. A subrule's dynamically-scoped (`$*`) parameters are established
    /// for the duration of this call and torn down here.
    pub(super) fn regex_match_atom_in_pkg(
        &mut self,
        atom: &RegexAtom,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
        ignore_case: bool,
    ) -> Option<usize> {
        let mut dyn_saved = None;
        // Ratcheted grammar tokens use this no-capture matcher for their
        // subrules. Keep the same grammar-rule dynamic-variable frame as the
        // capture-bearing matchers; otherwise a `:temp $*N = ...` declaration
        // is absent precisely on the fast path used by ordinary `token`s.
        let grammar_frame = match atom {
            RegexAtom::Named(name)
                if !LTM_DECLARATIVE_MODE.with(std::cell::Cell::get)
                    && self.grammar_rule_declares_dynvars(&name.spec().lookup_name) =>
            {
                self.enter_grammar_rule_dynvars(
                    &name.spec().lookup_name,
                    None,
                    RuleEntry::cursor((chars, pos, pkg)),
                )
            }
            _ => None,
        };
        let out =
            self.regex_match_atom_in_pkg_inner(atom, chars, pos, pkg, ignore_case, &mut dyn_saved);
        if let Some(frame) = grammar_frame {
            let _ = self.exit_grammar_rule_dynvars(frame);
        }
        if let Some(saved) = dyn_saved {
            self.restore_subrule_dynamic_params(saved);
        }
        out
    }

    fn regex_match_atom_in_pkg_inner(
        &mut self,
        atom: &RegexAtom,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
        ignore_case: bool,
        dyn_saved: &mut Option<super::regex_dynparams::SavedDynParams>,
    ) -> Option<usize> {
        // ADR-0022 §4.2: under declarative-prefix measurement this no-capture
        // prober follows the shared `ltm_atom_mode` classifier, as the NFA does.
        // `SequentialAlternation` is handled specially below (its own arm);
        // `CodeAssertion` already returns `Some(pos)` unconditionally here
        // (zero-width, never executed — this function never runs code), which
        // is a safe (if imprecise for a plain block) default under mode.
        let wrapped_token = match atom {
            RegexAtom::Named(name) => {
                self.token_method_has_wrap_chain(pkg.as_str(), &name.spec().lookup_name)
            }
            RegexAtom::WsRule => self.token_method_has_wrap_chain(pkg.as_str(), "ws"),
            _ => false,
        };
        if LTM_DECLARATIVE_MODE.with(std::cell::Cell::get) && !wrapped_token {
            match ltm_atom_mode(atom) {
                LtmAtomMode::Terminate
                    if !super::regex_ltm_rank::ltm_leading_ws_is_transparent(atom, pos) =>
                {
                    ltm_record_fate(pos);
                    return None;
                }
                LtmAtomMode::Terminate => {}
                LtmAtomMode::TerminateAfter(inner) => {
                    self.ltm_record_lookahead_fates(inner, chars, pos, pkg);
                    return None;
                }
                LtmAtomMode::SkipZeroWidth => return Some(pos),
                LtmAtomMode::Normal => {}
            }
        }
        // Group, CaptureGroup, Alternation, ZeroWidth, CodeAssertion can match zero-width
        match atom {
            RegexAtom::Group(pattern) | RegexAtom::CaptureIsolatedGroup(pattern) => {
                return self.regex_match_end_from_in_pkg(pattern, chars, pos, pkg);
            }
            RegexAtom::CaptureIsolatedGroupScoped(pattern, scope) => {
                // Same as the plain `CaptureIsolatedGroup` arm above, but the
                // interpolated regex closed over its own defining scope
                // (issue #8951) — install it for the duration of this atom's
                // match.
                let saved = self.install_env_scope(scope);
                let result = self.regex_match_end_from_in_pkg(pattern, chars, pos, pkg);
                self.uninstall_regex_closure_scope(Some(saved));
                return result;
            }
            RegexAtom::CaptureGroup(pattern) => {
                return self.regex_match_end_from_in_pkg(pattern, chars, pos, pkg);
            }
            RegexAtom::GoalMatch {
                goal,
                inner,
                goal_text,
            } => {
                if let Some(inner_end) = self.regex_match_end_from_in_pkg(inner, chars, pos, pkg) {
                    if let Some(goal_end) =
                        self.regex_match_end_from_in_pkg(goal, chars, inner_end, pkg)
                    {
                        return Some(goal_end);
                    }
                    crate::runtime::regex::regex_resolve::record_goal_failure(goal_text, inner_end);
                }
                return None;
            }
            RegexAtom::Alternation(alternatives) => {
                // ADR-0022 §4.4(c): keep the alternative ranked best by (prefix_len desc, litlen
                // desc), ties broken by declaration order (iterating in
                // written order, replacing only on a strict improvement).
                let mut best: Option<((usize, usize), usize)> = None;
                for alt in alternatives {
                    let matched = self.regex_match_end_from_in_pkg(alt, chars, pos, pkg);
                    if let Some(end) = matched {
                        let rank = self.ltm_branch_rank_key(alt, chars, pos, pkg);
                        let replace = best
                            .as_ref()
                            .map(|(best_rank, _)| rank > *best_rank)
                            .unwrap_or(true);
                        if replace {
                            best = Some((rank, end));
                        }
                    }
                }
                return best.map(|(_, end)| end);
            }
            RegexAtom::SequentialAlternation(alternatives) => {
                for alt in alternatives {
                    if let Some(end) = self.regex_match_end_from_in_pkg(alt, chars, pos, pkg) {
                        return Some(end);
                    }
                }
                return None;
            }
            RegexAtom::Conjunction(_) => {
                // Every branch must match the SAME span; the compiled engine
                // decides that, so this position-only form runs the
                // conjunction as a one-token pattern rather than keeping a
                // second definition (it used to take the longest branch end,
                // so `"ab cd".comb(/ \w+ & <[a..c]>+ /)` found `cd`).
                let pattern = super::regex_casefold::one_atom_pattern(atom.clone(), ignore_case);
                return self.regex_match_end_from_in_pkg(&pattern, chars, pos, pkg);
            }
            RegexAtom::ZeroWidth => {
                return Some(pos);
            }
            RegexAtom::LeftWordBoundary => {
                let before_is_word = pos > 0 && is_word_char(chars[pos - 1]);
                let at_is_word = pos < chars.len() && is_word_char(chars[pos]);
                return if !before_is_word && at_is_word {
                    Some(pos)
                } else {
                    None
                };
            }
            RegexAtom::RightWordBoundary => {
                let before_is_word = pos > 0 && is_word_char(chars[pos - 1]);
                let at_is_word = pos < chars.len() && is_word_char(chars[pos]);
                return if before_is_word && !at_is_word {
                    Some(pos)
                } else {
                    None
                };
            }
            RegexAtom::WordBoundary { negated } => {
                // `<?wb>` / `<!wb>`: a boundary is a transition between a word char
                // and a non-word char (either direction) — i.e. `<<` or `>>`.
                let before_is_word = pos > 0 && is_word_char(chars[pos - 1]);
                let at_is_word = pos < chars.len() && is_word_char(chars[pos]);
                let is_boundary = before_is_word != at_is_word;
                return if is_boundary != *negated {
                    Some(pos)
                } else {
                    None
                };
            }
            RegexAtom::WithinWord { negated } => {
                // `<?ww>` / `<!ww>`: the position is *within* a word, i.e. it has
                // a word character on both sides. A position at either end of the
                // subject is never within a word, so this is NOT the negation of
                // `<?wb>` — both are false between two non-word characters.
                let before_is_word = pos > 0 && is_word_char(chars[pos - 1]);
                let at_is_word = pos < chars.len() && is_word_char(chars[pos]);
                let within = before_is_word && at_is_word;
                return if within != *negated { Some(pos) } else { None };
            }
            RegexAtom::StartOfLine => {
                // The char immediately before `pos`. `chars` is always the whole
                // subject (ADR-0016 P1 — subrules are matched in place, not
                // against a re-slice), so `pos == 0` really is the start of the
                // parse text.
                let prev = if pos > 0 { Some(chars[pos - 1]) } else { None };
                let Some(prev) = prev else {
                    // True start of the parse text — a line start.
                    return Some(pos);
                };
                // After \n: match unless at end-of-string (trailing newline)
                // or \n was part of \r\n (match after complete \r\n, not between \r and \n)
                if prev == '\n' {
                    // Don't match at end-of-string after trailing \n
                    if pos == chars.len() {
                        return None;
                    }
                    return Some(pos);
                }
                // After \r not followed by \n: standalone \r is a line ending
                if prev == '\r' {
                    // \r followed by \n is NOT a standalone line ending;
                    // don't match between \r and \n
                    if pos < chars.len() && chars[pos] == '\n' {
                        return None;
                    }
                    // Don't match at end-of-string after trailing \r
                    if pos == chars.len() {
                        return None;
                    }
                    return Some(pos);
                }
                return None;
            }
            RegexAtom::StartOfString => {
                return if pos == 0 { Some(pos) } else { None };
            }
            RegexAtom::EndOfString => {
                // Raku's `$` is end-of-STRING, unlike `$$` below.
                return if pos == chars.len() { Some(pos) } else { None };
            }
            RegexAtom::EndOfLine => {
                if pos == chars.len() {
                    // At end-of-string: only match if not preceded by a newline char
                    if pos > 0 && (chars[pos - 1] == '\n' || chars[pos - 1] == '\r') {
                        return None;
                    }
                    return Some(pos);
                }
                if chars[pos] == '\n' {
                    // Before \n: don't match if preceded by \r (the \r already serves as EOL)
                    if pos > 0 && chars[pos - 1] == '\r' {
                        return None;
                    }
                    return Some(pos);
                }
                if chars[pos] == '\r' {
                    // Before \r: always EOL (whether standalone or part of \r\n)
                    return Some(pos);
                }
                return None;
            }
            RegexAtom::WsRule => {
                if let Some(result) = self.try_wrapped_token_end(chars, pos, pkg, "ws") {
                    return result;
                }
                if let Some(result) = self.user_sigspace_ws_end(chars, pos, pkg) {
                    return result;
                }
                return super::regex_helpers::ws_rule_end(chars, pos);
            }
            RegexAtom::CodeAssertion { .. } => {
                return Some(pos);
            }
            RegexAtom::CaptureStartMarker | RegexAtom::CaptureEndMarker => {
                return Some(pos);
            }
            RegexAtom::Backref(_) | RegexAtom::NamedBackref(_) | RegexAtom::VarInterp(_) | RegexAtom::VarInterpMarkless(_)
            | RegexAtom::VarAssertion(_) => {
                return None;
            }
            RegexAtom::QqInterp { key, fallback } => {
                return match self.match_qq_interp_result(*key, chars, pos, ignore_case, None) {
                    Some(end) => end,
                    None => self.regex_match_end_from_in_pkg(fallback, chars, pos, pkg),
                };
            }
            RegexAtom::CodeInterp {
                code,
                list,
                as_regex,
                markless,
            } => {
                return self
                    .regex_code_interp_ends_unrecorded(
                        code,
                        *list,
                        *as_regex,
                        chars,
                        pos,
                        &RegexCaptures::default(),
                        pkg,
                        super::regex_alias_var_call::InterpCallCase {
                            ignore_case,
                            ignore_mark: *markless,
                        },
                    )
                    .pop()
                    .map(|(end, _)| end);
            }
            RegexAtom::Lookaround {
                pattern,
                negated,
                is_behind,
            } => {
                let matched = if *is_behind {
                    let mut found = false;
                    // A start earlier than `pos` minus the most the pattern can
                    // consume cannot end at `pos`, so the search begins there
                    // rather than at 0 — what made one look-behind O(pos) and a
                    // per-line look-behind O(n^2) (#7576).
                    let floor = self.lookbehind_start_floor_in(pattern, chars, pos, pkg);
                    if let Some(matched) =
                        self.lookbehind_flipped(pattern, chars, pos, floor, false, pkg)
                    {
                        let pass = if *negated { !matched } else { matched };
                        return if pass { Some(pos) } else { None };
                    }
                    for start in floor..=pos {
                        if self
                            .regex_match_end_from_caps_in_pkg(pattern, chars, start, pkg)
                            .is_some_and(|(end, _)| end == pos)
                        {
                            found = true;
                            break;
                        }
                    }
                    found
                } else {
                    self.regex_match_end_from_caps_in_pkg(pattern, chars, pos, pkg)
                        .is_some()
                };
                let pass = if *negated { !matched } else { matched };
                return if pass { Some(pos) } else { None };
            }
            RegexAtom::UnicodePropAssert { name, negated } => {
                // `<?:Prop>` / `<!:Prop>` are zero-width, but they still test a
                // character: Rakudo's character-class matcher bounds-checks
                // *before* it applies the negation, so BOTH polarities fail when
                // there is no character left. (`'333' ~~ /^^ \d+ <!:L>/` is
                // `｢33｣`, not `｢333｣` — the greedy `\d+` has to give a character
                // back so the assertion has something to look at.)
                if pos >= chars.len() {
                    return None;
                }
                let c = chars[pos];
                let prop_match = self.unicode_property_holds(name, None, c);
                let result = if *negated { !prop_match } else { prop_match };
                return if result { Some(pos) } else { None };
            }
            RegexAtom::SameAssertion { negated } => {
                // <?same> succeeds when chars[pos-1] == chars[pos]
                // <!same> succeeds when chars[pos-1] != chars[pos]
                if pos == 0 || pos >= chars.len() {
                    return if *negated { Some(pos) } else { None };
                }
                let same = chars[pos - 1] == chars[pos];
                let pass = if *negated { !same } else { same };
                return if pass { Some(pos) } else { None };
            }
            RegexAtom::AtPosition(target, negated) => {
                // <at(N)> succeeds when current position == N
                return if (pos == *target) != *negated {
                    Some(pos)
                } else {
                    None
                };
            }
            RegexAtom::RecurseSelf(source) => {
                return self.regex_match_recurse_self(source, chars, pos, pkg);
            }
            _ => {}
        }
        if let RegexAtom::Named(name) = atom {
            let spec = name.spec();
            let default_caps = RegexCaptures::default();
            let arg_values = if spec.arg_exprs.is_empty() {
                Vec::new()
            } else {
                let values = self.eval_regex_arg_list(&spec.arg_exprs, &default_caps)?;
                self.mark_rw_regex_args(spec, pkg, values)
            };
            let arg_values = self
                .rule_args_with_defaults(spec, pkg, &arg_values, (chars, pos))
                .unwrap_or(arg_values);
            // Establish the subrule's `$*`-twigil parameters for the whole
            // resolve-and-match (see `regex_dynparams`); the wrapper restores.
            *dyn_saved = self.install_subrule_dynamic_params(spec, pkg, &arg_values);
            let candidates = self.resolve_named_regex_candidates_in_pkg(spec, pkg, &arg_values);
            if !candidates.is_empty() {
                let remaining: String = chars[pos..].iter().collect();
                let mut best_len: Option<usize> = None;
                // The candidates run on `remaining`, so their fates are
                // relative to `pos` (`regex_ltm_fate`).
                let enclosing_fate = ltm_fate_frame_open();
                for (sub_pat, sub_pkg, owner_pkg, sym_key) in candidates {
                    // A proto candidate's own `:my $*x` run only while it does
                    // (#20742); the call above entered the proto body's.
                    let candidate_frame = if LTM_DECLARATIVE_MODE.with(std::cell::Cell::get) {
                        None
                    } else {
                        self.enter_grammar_candidate_dynvars(
                            &spec.lookup_name,
                            sym_key.as_deref(),
                            RuleEntry::cursor((chars, pos, pkg)),
                        )
                    };
                    let matched =
                        self.regex_match_len_at_start_in_pkg(&sub_pat, &remaining, sub_pkg, owner_pkg);
                    if let Some(frame) = candidate_frame {
                        let _ = self.exit_grammar_rule_dynvars(frame);
                    }
                    if let Some(len) = matched {
                        let better = best_len.map(|current| len > current).unwrap_or(true);
                        if better {
                            best_len = Some(len);
                        }
                    }
                }
                ltm_fate_frame_close_into(enclosing_fate, |fate| pos + fate);
                return best_len.map(|len| pos + len);
            }
            if matches!(spec.lookup_name.as_str(), "wb" | "ww" | "ws") && !spec.token_lookup {
                return super::regex_builtin_rule::builtin_rule_end(&spec.lookup_name, chars, pos)
                    .flatten();
            }
            // Fallback: check if lookup_name is a builtin character class
            let is_builtin_class = matches!(
                spec.lookup_name.as_str(),
                "alpha"
                    | "upper"
                    | "lower"
                    | "digit"
                    | "xdigit"
                    | "space"
                    | "alnum"
                    | "blank"
                    | "cntrl"
                    | "punct"
                    | "graph"
                    | "print"
            );
            if is_builtin_class {
                if pos < chars.len() && matches_named_builtin(&spec.lookup_name, chars[pos]) {
                    return Some(pos + 1);
                }
                return None; // builtin class doesn't match — no error
            }
            // Unicode property fallback: :Letter, :!Letter, -:Letter
            let (uni_prop, uni_negated) = if let Some(prop) = spec.lookup_name.strip_prefix(":!") {
                (Some(prop), true)
            } else if let Some(prop) = spec.lookup_name.strip_prefix("-:") {
                (Some(prop), true)
            } else if let Some(prop) = spec.lookup_name.strip_prefix(':') {
                (Some(prop), false)
            } else {
                (None, false)
            };
            if let Some(prop_name) = uni_prop {
                if pos < chars.len() {
                    let matches = self.unicode_property_holds(prop_name, None, chars[pos]);
                    let matches = if uni_negated { !matches } else { matches };
                    if matches {
                        return Some(pos + 1);
                    }
                }
                return None;
            }
            // Named rule not found — report error for valid identifier names.
            // Skip error for names containing special chars (likely parser
            // artifacts from character class syntax like `<[...]>`).
            if super::super::regex_parse::PENDING_REGEX_ERROR.with(|error| error.borrow().is_some())
            {
                return None;
            }
            // A `<&name>` call reads a code value, whose own failure (a binding
            // type error) reports itself; only a method-style call is a lookup
            // that dies here when nothing answers it (#21750).
            if !(spec.silent && spec.token_lookup)
                && !spec.lookup_name.is_empty()
                && !self.has_proto_token_in_pkg(&spec.lookup_name, pkg)
                && spec
                    .lookup_name
                    .chars()
                    .all(|c| c.is_alphanumeric() || c == '-' || c == '_' || c == ':')
            {
                // Measuring an LTM prefix (ADR-0125): Rakudo's NFA finds no
                // method by that name and puts a fate there, so the branch
                // ranks with what precedes it (ASN::Grammar's `<value:sym<
                // number>> | <binary-value> | <id-string>` tries `<id-string>`
                // first on "maxInt"). Only a real match reports the error.
                if LTM_DECLARATIVE_MODE.with(std::cell::Cell::get) {
                    super::regex_ltm_fate::ltm_record_fate(pos);
                    return None;
                }
                let error = self.no_such_subrule(&spec.lookup_name, pkg);
                super::super::regex_parse::PENDING_REGEX_ERROR
                    .with(|e| *e.borrow_mut() = Some(error));
                return None;
            }
        }
        self.match_consuming_atom(atom, chars, pos, pkg, ignore_case)
    }

    /// The one-grapheme (or `\r\n`) atoms: literals, `.`, classes, `\n`/`\N`,
    /// Unicode properties, and the literal fallback of an unresolved `<name>`.
    /// Shared by the prober above and the LTM NFA's leaves (ADR-0125), which
    /// call it directly: none of these atoms needs a subrule frame or a
    /// measurement-mode check.
    // Cost: O(g), g = the length of the grapheme at `pos` (plus the class's
    // item count for a character class).
    pub(super) fn match_consuming_atom(
        &mut self,
        atom: &RegexAtom,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
        ignore_case: bool,
    ) -> Option<usize> {
        if pos >= chars.len() {
            self.call_class_rules_at_end(atom, pkg, pos);
            return None;
        }
        let c = chars[pos];
        // Newline needs special handling: \r\n is a single logical newline (2 chars)
        match atom {
            RegexAtom::Newline => {
                if c == '\r' && pos + 1 < chars.len() && chars[pos + 1] == '\n' {
                    return Some(pos + 2); // CR/LF
                }
                if crate::builtins::cclass::is_newline(c) {
                    return Some(pos + 1);
                }
                return None;
            }
            RegexAtom::NotNewline => {
                if crate::builtins::cclass::is_newline(c) {
                    return None;
                }
                return Some(grapheme_end(chars, pos));
            }
            _ => {}
        }
        let matched = match atom {
            RegexAtom::Literal(ch) => {
                // A literal atom is a whole grapheme. It must therefore not
                // match the base of a synthetic one (`/a/` does not match
                // `"a\x[5B4]b"`, whose first grapheme is `a\x[5B4]`), and it
                // must not start inside a cluster either (`"a\x[094D]b" ~~
                // /\x[094D]/` and `"क्ष" ~~ /ष/` are both `False` in Rakudo).
                if grapheme_end(chars, pos) > pos + 1 || !is_grapheme_boundary(chars, pos) {
                    false
                } else if ignore_case {
                    casefold_eq([*ch], [c])
                } else {
                    *ch == c
                }
            }
            // Under `:i` the text may be shorter or longer than its spelling
            // here (`ß` for `ss`), and several characters long.
            RegexAtom::LiteralGrapheme(text) if ignore_case => {
                return is_grapheme_boundary(chars, pos)
                    .then(|| casefold_text_end(chars, pos, text))
                    .flatten()
                    .filter(|&end| is_grapheme_boundary(chars, end));
            }
            RegexAtom::LiteralGrapheme(g) => {
                let len = g.chars().count();
                if pos + len > chars.len()
                    || grapheme_end(chars, pos) != pos + len
                    || !is_grapheme_boundary(chars, pos)
                {
                    false
                } else {
                    g.chars().eq(chars[pos..pos + len].iter().copied())
                }
            }
            RegexAtom::Named(name) => {
                let spec = name.spec();
                if spec.token_lookup || !spec.arg_exprs.is_empty() {
                    return None;
                }
                let literal = spec.lookup_name.clone();
                let name_chars: Vec<char> = literal.chars().collect();
                if pos + name_chars.len() > chars.len() {
                    false
                } else {
                    let slice = &chars[pos..pos + name_chars.len()];
                    if ignore_case {
                        casefold_eq(name_chars.iter().copied(), slice.iter().copied())
                    } else {
                        *slice == name_chars[..]
                    }
                }
            }
            RegexAtom::Any => true,
            RegexAtom::CharClass(class) => {
                // \r\n is a single grapheme cluster in Raku. Only the logical
                // newline class `\n` consumes it; raw characters and ranges
                // cannot match one codepoint of the pair.
                if c == '\r' && pos + 1 < chars.len() && chars[pos + 1] == '\n' {
                    return class_matches_crlf(class, ignore_case).then_some(pos + 2);
                }
                // In Raku, enumerated char classes like <[Dd]> match whole graphemes.
                // If the grapheme has combining marks, exact Char/Range items should
                // NOT match (e.g., "D + combining marks" is not the same as "D").
                // However, negated classes should still match (the grapheme is clearly
                // NOT one of the excluded characters).
                // A class matches a whole grapheme, so it can no more start
                // inside a cluster than a literal atom can: `"a\x[094D]b" ~~
                // /<[\x[094D]]>/` is `False` in rakudo because the mark is not
                // a position any atom may start at.
                if !is_grapheme_boundary(chars, pos) {
                    return None;
                }
                let ge = grapheme_end(chars, pos);
                // A `Grapheme` entry is the only item that can match a cluster,
                // and it matches the WHOLE of it, so it is compared here rather
                // than in the per-`char` evaluator. `<[क्ष]>` consumes the
                // three codepoints of that one grapheme.
                // Both sides are compared in NFC: the entry was normalised when
                // it was parsed, so the subject has to be too or `<[क्ष]>` would
                // miss the very text it was written from.
                // Only a `Grapheme` item can consume that string, so a class
                // without one -- `\w`, `\d`, `<[a..z]>`, every ordinary
                // enumerated class -- must not pay for building it. It used to
                // be built unconditionally, which put a `malloc`, an NFC pass
                // and a `free` on *every* character tested against *any* class:
                // ~12% of the instructions of a failing `/ \w+ 'QQQ' /` scan
                // went into a string nothing then looked at (#8450).
                let grapheme_hit = class
                    .items
                    .iter()
                    .any(|item| matches!(item, ClassItem::Grapheme(_)))
                    && {
                        let subject: String = {
                            use unicode_normalization::UnicodeNormalization;
                            chars[pos..ge].iter().copied().nfc().collect()
                        };
                        class.items.iter().any(|item| match item {
                            ClassItem::Grapheme(g) => {
                                if ignore_case {
                                    g.to_lowercase() == subject.to_lowercase()
                                } else {
                                    **g == *subject
                                }
                            }
                            _ => false,
                        })
                    };
                if grapheme_hit {
                    if class.negated {
                        false
                    } else {
                        return Some(ge);
                    }
                } else if ge > pos + 1 {
                    class_matches_cluster_base(class, c, ignore_case)
                } else {
                    self.regex_match_class_ignorecase(class, c, ignore_case)
                }
            }
            RegexAtom::UnicodeProp {
                name,
                negated,
                args,
            } => {
                // Same rule as the class arm: a property tests the grapheme, so
                // it may not start on a combining mark inside one
                // (`"a\x[094D]b" ~~ /<:Mn>/` is `False`).
                if !is_grapheme_boundary(chars, pos) {
                    return None;
                }
                let prop_match = self.unicode_property_holds(name, args.as_deref(), c);
                if *negated { !prop_match } else { prop_match }
            }
            RegexAtom::CompositeClass { positive, negative } => {
                // \r\n is a single grapheme cluster in Raku; treat it as matching \n
                let effective_c = if c == '\r' && pos + 1 < chars.len() && chars[pos + 1] == '\n' {
                    '\n'
                } else {
                    c
                };
                let check_char = if ignore_case {
                    effective_c.to_lowercase().next().unwrap_or(effective_c)
                } else {
                    effective_c
                };
                let chars_to_check: Vec<char> = composite_probe_chars(effective_c, ignore_case);
                // A grapheme of several codepoints equals no enumerated
                // character or range; the other items test its base (see
                // `class_matches_cluster_base`). This includes CRLF, whose
                // effective base is newline but whose raw codepoints are not
                // available as independent class matches.
                let in_cluster = grapheme_end(chars, pos) > pos + 1;
                // `mut`: resolving a class item can dispatch a grammar token, which
                // now takes `&mut self`, making this an `FnMut`.
                let mut match_class_item = |item: &ClassItem, chars_to_check: &[char]| -> bool {
                    if in_cluster
                        && matches!(
                            item,
                            ClassItem::Char(_) | ClassItem::Range(..) | ClassItem::Grapheme(_)
                        )
                    {
                        return false;
                    }
                    // A named item is a call to the rule of that name, so a
                    // token the grammar defines replaces the built-in class
                    // (`token alpha { 'Z' }` makes `<+alpha>` match only `Z`);
                    // the built-in is what applies when nothing overrides it.
                    // The character half of that built-in test is shared with
                    // the ADR-0099 Stage 1 prefilter, which must not hold a
                    // second definition of it (constraint 1).
                    // A `<+:name(/.../)>` item runs its regex on this engine;
                    // like every property it tests the subject's own char.
                    if let ClassItem::UnicodePropItem { name, negated } = item
                        && super::super::unicode_name_prop::is_name_regex_test(name, None)
                    {
                        return chars_to_check.first().is_some_and(|&c| {
                            self.unicode_property_holds(name, None, c) != *negated
                        });
                    }
                    let ClassItem::NamedBuiltin(n) = item else {
                        return composite_item_matches(item, chars_to_check);
                    };
                    // This runs once per character checked against the class, so use the
                    // cheap STATIC resolver (pattern extracted straight from the token def)
                    // rather than the heavy `with_args` path. Match against the remaining
                    // input, not a one-character scratch string: a token excluded from a
                    // class may itself consume multiple characters.
                    // A non-literal token body is not statically extractable, so fall back to
                    // evaluating it (empty args) only when the static resolver finds nothing.
                    let mut candidates = Vec::new();
                    if !pkg.is_empty() {
                        // An item is a method call on the cursor, which no
                        // lexical `my token` answers.
                        let _hidden = crate::runtime::lexical_tokens::hide_lexical_tokens(true);
                        candidates = self.resolve_token_patterns_static_in_pkg(n, pkg);
                        if candidates.is_empty() {
                            candidates = self.resolve_token_patterns_with_args_in_pkg(n, pkg, &[]);
                        }
                    }
                    if candidates.is_empty() {
                        if !crate::regex_syntax::parse::regex_parser::RegexParser::is_builtin_char_class_name(n) {
                            self.note_no_such_class_rule(n, pkg, pos);
                            return false;
                        }
                        return composite_item_matches(item, chars_to_check);
                    }
                    let measuring = LTM_DECLARATIVE_MODE.with(std::cell::Cell::get);
                    for (sub_pat, sub_pkg, _owner_pkg, _sym_key) in &candidates {
                        let Some(pattern) =
                            self.parse_regex_uncached(sub_pat, RegexParseMode::Match)
                        else {
                            continue;
                        };
                        // Measuring an LTM prefix (ADR-0125), the token is
                        // measured by its own NFA, whose fate is this class's.
                        let matches = if measuring {
                            let nfa = self.ltm_nfa_for(&pattern, *sub_pkg, false);
                            let run = nfa.run(self, chars, pos, &[], *sub_pkg);
                            if let Some(fate) = run.fate {
                                ltm_record_fate(fate);
                            }
                            !run.ends.is_empty()
                        } else {
                            self.regex_match_end_from_caps_in_pkg(&pattern, chars, pos, *sub_pkg)
                                .is_some()
                        };
                        if matches {
                            return true;
                        }
                    }
                    false
                };
                // An empty `positive` means "any character" (a purely-negated
                // enumerated class like `<-restricted +subrule>` after the
                // positive user-subrule is desugared into an alternation branch):
                // the class matches any char that is not in `negative`.
                let pos_match = positive.is_empty()
                    || positive
                        .iter()
                        .any(|item| match_class_item(item, &chars_to_check));
                let neg_match = negative
                    .iter()
                    .any(|item| match_class_item(item, &chars_to_check));
                let _ = check_char;
                pos_match && !neg_match
            }
            RegexAtom::Group(_)
            | RegexAtom::CaptureGroup(_)
            | RegexAtom::CaptureIsolatedGroup(_)
            | RegexAtom::CaptureIsolatedGroupScoped(_, _)
            | RegexAtom::Alternation(_)
            | RegexAtom::SequentialAlternation(_)
            | RegexAtom::Conjunction(_)
            | RegexAtom::GoalMatch { .. }
            | RegexAtom::Newline
            | RegexAtom::NotNewline
            | RegexAtom::ZeroWidth
            | RegexAtom::CodeAssertion { .. }
            | RegexAtom::UnicodePropAssert { .. }
            | RegexAtom::Lookaround { .. }
            | RegexAtom::CaptureStartMarker
            | RegexAtom::CaptureEndMarker
            | RegexAtom::Backref(_)
            | RegexAtom::NamedBackref(_)
            | RegexAtom::VarInterp(_)
            | RegexAtom::VarInterpMarkless(_)
            | RegexAtom::VarAssertion(_)
            | RegexAtom::QqInterp { .. }
            | RegexAtom::VarDecl { .. }
            | RegexAtom::ClosureInterpolation { .. }
            | RegexAtom::CodeInterp { .. }
            | RegexAtom::LeftWordBoundary
            | RegexAtom::RightWordBoundary
            | RegexAtom::WordBoundary { .. }
            | RegexAtom::WithinWord { .. }
            | RegexAtom::StartOfLine
            | RegexAtom::TildeMarker
            | RegexAtom::EndOfLine
            | RegexAtom::EndOfString
            | RegexAtom::StartOfString
            | RegexAtom::WsRule
            | RegexAtom::SameAssertion { .. }
            | RegexAtom::RecurseSelf(_)
            | RegexAtom::AtPosition(..) => unreachable!(),
        };
        if matched {
            match atom {
                RegexAtom::Named(name) => {
                    let spec = name.spec();
                    Some(pos + spec.lookup_name.chars().count())
                }
                // A literal atom is one grapheme, and the arms above only
                // report a match when the subject's grapheme at `pos` is
                // exactly it — so advancing by its own length advances by a
                // whole grapheme. A pattern that spells a cluster out
                // codepoint by codepoint (`abc \x[5B4] def`) is re-joined into
                // one `LiteralGrapheme` at parse time, so the marks are part
                // of the atom rather than atoms of their own.
                RegexAtom::Literal(_) => Some(pos + 1),
                RegexAtom::LiteralGrapheme(g) => Some(pos + g.chars().count()),
                // Character classes (\d, \w, .), Unicode properties, and
                // composite classes match a full grapheme: the base codepoint
                // plus any trailing combining marks.
                _ => Some(grapheme_end(chars, pos)),
            }
        } else {
            None
        }
    }

    /// The rules that the class `atom` calls at the end of the text, where no
    /// character is left to test: one that nothing declares dies there too.
    // Cost: O(1) for any other atom; O(k) token-table probes for a class of k
    // items that names a rule.
    fn call_class_rules_at_end(&mut self, atom: &RegexAtom, pkg: Symbol, pos: usize) {
        let RegexAtom::CompositeClass { positive, negative } = atom else {
            return;
        };
        for item in positive.iter().chain(negative) {
            if let ClassItem::NamedBuiltin(name) = item
                && self.no_such_class_item(name, pkg)
            {
                self.note_no_such_class_rule(name, pkg, pos);
                return;
            }
        }
    }

    /// Whether `name` in a character class is neither a built-in class nor a
    /// rule of `pkg`.
    // Cost: O(1) for a built-in name; one token-table probe otherwise.
    pub(super) fn no_such_class_item(&mut self, name: &str, pkg: Symbol) -> bool {
        if crate::regex_syntax::parse::regex_parser::RegexParser::is_builtin_char_class_name(name) {
            return false;
        }
        if pkg.is_empty() {
            return true;
        }
        let _hidden = crate::runtime::lexical_tokens::hide_lexical_tokens(true);
        self.resolve_token_patterns_static_in_pkg(name, pkg).is_empty()
            && self.resolve_token_defs_in_pkg(name, pkg).is_empty()
            && !self.has_proto_token_in_pkg(name, pkg)
    }

    /// A character class at `pos` called the rule `name` (`<-name>`), which
    /// the cursor of `pkg` does not have: park the error for the match driver.
    /// Measuring an LTM prefix only puts a fate there, as for a `<name>` call.
    // Cost: `no_such_subrule`'s on the error path; O(t) token-table probes otherwise.
    fn note_no_such_class_rule(&mut self, name: &str, pkg: Symbol, pos: usize) {
        if self.has_proto_token_in_pkg(name, pkg) {
            return;
        }
        if LTM_DECLARATIVE_MODE.with(std::cell::Cell::get) {
            super::regex_ltm_fate::ltm_record_fate(pos);
            return;
        }
        if super::super::regex_parse::PENDING_REGEX_ERROR.with(|e| e.borrow().is_some()) {
            return;
        }
        let error = self.no_such_subrule(name, pkg);
        super::super::regex_parse::PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = Some(error));
    }

    /// What a call of the rule `name` dies with when nothing answers it. The
    /// cursor it is looked up on is a grammar's own, or a `Match`.
    // Cost: O(t) for the `t` declared rules; see `did_you_mean::method_not_found_with`.
    pub(super) fn no_such_subrule(&mut self, name: &str, pkg: Symbol) -> RuntimeError {
        let grammar = pkg.resolve();
        if self.class_is_grammar(&grammar) {
            let mut extra = self.user_method_names_for_suggestions(&grammar);
            let owners = self.types.class_mro(&grammar);
            // `G::item`, or `G::item:sym<x>` for a candidate of a proto.
            for key in self.types.routines().token_defs.keys() {
                let Some((owner, rule)) = crate::qualified::split_qualified(*key) else {
                    continue;
                };
                let rule = rule.as_str();
                let rule = rule.split_once(':').map_or(rule, |(rule, _)| rule);
                if owners.contains(&owner)
                    && !extra.iter().any(|name| name == rule)
                {
                    extra.push(rule.to_string());
                }
            }
            let shown = crate::value::user_facing_type_name(&grammar);
            return crate::runtime::did_you_mean::method_not_found_with(name, &shown, &extra);
        }
        crate::runtime::did_you_mean::method_not_found(name, "Match")
    }
}
