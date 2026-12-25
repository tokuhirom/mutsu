use super::regex_parse::*;
use super::regex_parse_grapheme::merge_grapheme_literal_tokens;
use super::regex_parser::RegexParser;
use super::*;
use crate::regex_syntax::code_interp::{code_interp_close, dq_code_interp_atom};

pub use crate::regex_syntax::assertion_scan::scan_angle_assertion_consumed;
use crate::regex_syntax::assertion_scan::{AngleBodyScan, scan_angle_assertion_body};

use crate::regex_syntax::assertion_scan::{read_code_block_body, scan_code_assertion_body};

/// True when `s` (the text after the `?`/`!` prefix of a `<?…>` / `<!…>`
/// assertion) names a subrule that a general zero-width lookahead can wrap: an
/// identifier-led rule name, optionally prefixed with `.` for a non-capturing
/// call (`<?.foo>`). Excludes the special forms already handled elsewhere —
/// char classes (`[`), code blocks (`{`), Unicode props (`:`), variables
/// (`$`/`@`), and empty bodies — so those never fall through to a subrule call.
fn is_subrule_lookahead_name(s: &str) -> bool {
    let s = s.strip_prefix('.').unwrap_or(s);
    s.chars()
        .next()
        .is_some_and(|c| c.is_alphabetic() || c == '_')
}

/// Extract the scalar variable names introduced by an in-regex declaration such
/// as `my $x = ''`, `my $new-indent`, or `my ($a, $b)`. Returns the bare names
/// without the `$` sigil (`x`, `new-indent`, `a`, `b`). Only `$`-sigil names are
/// collected — `@`/`%` interpolations are not handled as literal backreferences.
/// The scalar names a pattern introduces with an in-regex `:my` / `:let`
/// declaration. Their values only exist *while matching* (a `{ … }` block
/// commonly computes them), so any pre-pass that would bake a value into the
/// pattern text has to leave references to them alone.
pub fn declared_regex_var_names(pattern: &str) -> std::collections::HashSet<String> {
    let mut names = std::collections::HashSet::new();
    let bytes: Vec<char> = pattern.chars().collect();
    let mut i = 0usize;
    while i < bytes.len() {
        if bytes[i] == ':' {
            let rest: String = bytes[i + 1..].iter().collect();
            if matches!(
                mutsu_syntax::regex_source_scan::regex_declarator(&rest),
                Some("my" | "let")
            ) {
                let start = i;
                i = crate::regex_code_nested::decl_clause_end(&bytes, i);
                let decl: String = bytes[start..i.min(bytes.len())].iter().collect();
                names.extend(scalar_names_in_decl(&decl));
                continue;
            }
        }
        i += 1;
    }
    names
}

pub use crate::regex_source_scan::lookaround_keyword;

/// [`lookaround_keyword`]'s head length alone, for callers that only need to
/// split the keyword off the body.
pub fn lookaround_keyword_len(inner: &str) -> Option<usize> {
    lookaround_keyword(inner).map(|(_, _, head)| head)
}

pub fn scalar_names_in_decl(code: &str) -> Vec<String> {
    let chars: Vec<char> = code.chars().collect();
    let mut names = Vec::new();
    let mut i = 0;
    while i < chars.len() {
        if chars[i] == '$' {
            let mut j = i + 1;
            let start = j;
            // `$*dyn`: the twigil is part of the recorded name.
            if chars.get(j) == Some(&'*') {
                j += 1;
            }
            let name_start = j;
            while j < chars.len() {
                let ch = chars[j];
                let kebab = ch == '-'
                    && chars
                        .get(j + 1)
                        .is_some_and(|n| n.is_alphabetic() || *n == '_');
                if ch.is_alphanumeric() || ch == '_' || kebab {
                    j += 1;
                } else {
                    break;
                }
            }
            if j > name_start {
                names.push(chars[start..j].iter().collect());
            }
            i = j;
        } else {
            i += 1;
        }
    }
    names
}

/// What [`RegexParser::consume_repeat_separator`] found after a repeating
/// quantifier.
#[derive(Default)]
struct SeparatorParse {
    /// The `%` / `%%` separator, if one follows.
    separator: Option<Box<RegexSeparatorSpec>>,
    /// Under `:sigspace`, whitespace separated the quantifier from its `%`:
    /// a `<.ws>` follows the whole separated quantifier.
    ws_after_quant: bool,
}

/// A `<...>` whose body starts with one of these holds a nested REGEX, where a
/// quote is a string delimiter (`<!before '>' | '~'>`). Every other non-class
/// `<...>` treats it as an ordinary character.
/// Ends the capture name of the `$<sym>=[...]` a proto-token candidate's
/// `<sym>` expands to (`Interpreter::instantiate_token_pattern`), so the parsed
/// token is told apart from a written `$<sym>=[...]` alias: only the former
/// keeps LTM `litlen` credit (#20876). A NUL cannot appear in a written
/// capture name.
pub const SYM_LITERAL_CAPTURE_MARK: char = '\0';

pub const LOOKAROUND_PREFIXES: [&str; 10] = [
    "before ",
    "?before ",
    "!before ",
    "?!before ",
    ".before ",
    "after ",
    "?after ",
    "!after ",
    "?!after ",
    ".after ",
];

impl RegexParser<'_> {
    /// Whether a sequence term under `:sigspace` is followed by significant
    /// whitespace (and not by a `%` separator), which leaves it backtrackable
    /// even in a ratcheted regex -- see the `token_ratchet` computation.
    ///
    /// Rakudo ratchets each term of a sequence on its outermost compiled
    /// node. A term that significant whitespace follows compiles to
    /// `concat(term, <.ws>)`, and the ratchet lands on that concat, which
    /// ignores it, so the term itself (a quantifier, a subrule call, an
    /// alternation, a group) can still give its match back. Only terms that
    /// can backtrack at all are marked; for the rest the flag is moot.
    // Cost: O(w), w = whitespace characters after the term.
    fn sigspace_term_backtracks(
        atom: &RegexAtom,
        quant: &RegexQuant,
        sigspace: bool,
        chars: &std::iter::Peekable<std::str::Chars>,
    ) -> bool {
        if !sigspace || (matches!(quant, RegexQuant::One) && !atom_may_backtrack(atom)) {
            return false;
        }
        let mut lookahead = chars.clone();
        if !lookahead.peek().is_some_and(|c| c.is_whitespace()) {
            return false;
        }
        while lookahead.next_if(|c| c.is_whitespace()).is_some() {}
        lookahead.peek().is_some_and(|c| *c != '%')
    }
}

/// A `[ … ]` group around a single term compiles to that term in rakudo, so
/// a backtrack decision made for the group (`[<x>]:!`, or significant
/// whitespace after it) is made for the term: un-ratchet it too.
// Cost: O(d), d = depth of directly nested single-term groups.
fn unratchet_transparent_group(atom: &mut RegexAtom) {
    if let RegexAtom::Group(inner) = atom
        && let [only] = inner.tokens.as_mut_slice()
    {
        only.ratchet = false;
        unratchet_transparent_group(&mut only.atom);
    }
}

/// The converse for a written `:`: `[a*]:` is `a*:`, and commits the term
/// unless that has a mark of its own (`[a*!]:`). A group with an adverb
/// (`[:i a*]`) or of several terms is no single term.
// Cost: O(d), d = depth of directly nested single-term groups.
fn ratchet_transparent_group(atom: &mut RegexAtom, ignore_case: bool, ignore_mark: bool) {
    if let RegexAtom::Group(inner) = atom
        && (inner.ignore_case, inner.ignore_mark) == (ignore_case, ignore_mark)
        && let [only] = inner.tokens.as_mut_slice()
        && !only.keeps_backtracking
    {
        only.ratchet = true;
        ratchet_transparent_group(&mut only.atom, ignore_case, ignore_mark);
    }
}

/// Whether an unquantified atom can yield more than one end, so that its
/// ratchet flag changes what a later failure may backtrack into.
// Cost: O(1).
fn atom_may_backtrack(atom: &RegexAtom) -> bool {
    matches!(
        atom,
        RegexAtom::Named(_)
            | RegexAtom::Group(_)
            | RegexAtom::CaptureGroup(_)
            | RegexAtom::CaptureIsolatedGroup(_)
            | RegexAtom::CaptureIsolatedGroupScoped(..)
            | RegexAtom::Alternation(_)
            | RegexAtom::SequentialAlternation(_)
            | RegexAtom::Conjunction(_)
            | RegexAtom::ClosureInterpolation { .. }
    )
}

/// The `<.ws>` token `:sigspace` inserts for significant whitespace.
fn sigspace_ws_token(ratchet: bool) -> RegexToken {
    RegexToken {
        atom: RegexAtom::WsRule,
        quant: RegexQuant::One,
        named_capture: None,
        hash_capture: None,
        secondary_named_capture: None,
        force_list_capture: false,
        ratchet,
        frugal: false,
        separator: None,
        from_runtime_interpolation: false,
        subrule_call_capture: false,
        sym_literal_capture: false,
        keeps_backtracking: false,
    }
}

/// Make a quantified token repeat `[atom <.ws>]` instead of `atom`: under
/// `:sigspace`, whitespace between an atom and its quantifier is matched after
/// the atom in every iteration. The token's captures stay on the inner atom,
/// so they are still collected once per iteration.
// Cost: O(1).
fn append_per_item_ws(token: &mut RegexToken, ignore_case: bool, ignore_mark: bool) {
    if matches!(token.quant, RegexQuant::One) {
        return;
    }
    let ratchet = token.ratchet;
    let placeholder = RegexToken {
        atom: RegexAtom::Group(RegexPattern::from_syntax(RegexPatternSyntax {
            tokens: Vec::new(),
            anchor_start: false,
            anchor_end: false,
            ignore_case,
            ignore_mark,
            exact_mark: false,
        })),
        quant: RegexQuant::One,
        named_capture: None,
        hash_capture: None,
        secondary_named_capture: None,
        force_list_capture: false,
        ratchet,
        frugal: false,
        separator: None,
        from_runtime_interpolation: false,
        subrule_call_capture: false,
        sym_literal_capture: false,
        keeps_backtracking: false,
    };
    let mut item = std::mem::replace(token, placeholder);
    token.quant = std::mem::replace(&mut item.quant, RegexQuant::One);
    token.frugal = std::mem::take(&mut item.frugal);
    token.separator = item.separator.take();
    if let RegexAtom::Group(group) = &mut token.atom {
        group.tokens = vec![item, sigspace_ws_token(ratchet)];
    }
}

/// Whether the `$` just read starts a variable (`$name`, `$(...)`, `$*dyn`,
/// `$.attr`) rather than being the end-of-string anchor (`$*`, `$ .`).
// Cost: O(1).
fn dollar_starts_variable(chars: &std::iter::Peekable<std::str::Chars>) -> bool {
    let mut ahead = chars.clone();
    let names = |ch: char| ch.is_alphabetic() || ch == '_';
    match ahead.next() {
        Some('(') => true,
        Some('*' | '?' | '^' | '.') => ahead.next().is_some_and(names),
        Some(ch) => names(ch),
        None => false,
    }
}

/// Whether the assertion `content` calls the rule `sym`, under any prefix,
/// alias or argument list: `<sym>`, `<?.sym>`, `<x=.sym>`, `<sym("a")>`.
// Cost: O(n), n = length of the assertion.
fn calls_sym(content: &str) -> bool {
    let call = content.split(['(', ':']).next().unwrap_or(content);
    let call = call.trim_start_matches(['?', '!']);
    let target = match call.split_once('=') {
        Some((alias, target))
            if alias
                .chars()
                .all(|ch| ch.is_alphanumeric() || matches!(ch, '_' | '-' | '\'')) =>
        {
            target
        }
        _ => call,
    };
    target.strip_prefix('.').unwrap_or(target).trim_end() == "sym"
}

/// Whether, past blanks, a `%` / `%%` separator follows. A `%` that begins a
/// hash-alias capture of the next atom (`%<name>=...`, `%name=...`) does not.
// Cost: O(n), n = length of the blanks and of the alias name.
fn separator_follows(chars: &std::iter::Peekable<std::str::Chars>) -> bool {
    let mut ahead = chars.clone();
    while ahead.peek().is_some_and(|c| c.is_whitespace()) {
        ahead.next();
    }
    if ahead.next() != Some('%') {
        return false;
    }
    let is_hash_alias = match ahead.peek() {
        Some('<') => {
            ahead.by_ref().find(|c| *c == '>');
            ahead.peek() == Some(&'=')
        }
        Some(c) if c.is_alphabetic() || *c == '_' => {
            while ahead
                .peek()
                .is_some_and(|c| c.is_alphanumeric() || *c == '_')
            {
                ahead.next();
            }
            ahead.peek() == Some(&'=')
        }
        _ => false,
    };
    !is_hash_alias
}

/// The error rakudo reports for the count written after `**`: none at all
/// (`a ** b`), or a range with no value in it (`a ** 9..8`).
// Cost: O(n), n = length of the count.
fn quantifier_count_error(count: &str) -> Option<RuntimeError> {
    if !count.starts_with(|ch: char| ch.is_ascii_digit() || ch == '^') {
        return Some(make_solitary_quantifier_error());
    }
    let number = |text: &str| text.replace('_', "").parse::<u64>().ok();
    let (min, max) = match count.split_once("..") {
        Some((min, max)) => (number(min.trim_end_matches('^'))?, max),
        None if count.starts_with('^') => (0, count),
        None => return None,
    };
    let empty = match max.strip_prefix('^') {
        Some(max) => number(max)? <= min,
        None => number(max)? < min,
    };
    empty.then(make_empty_quantifier_range_error)
}

/// Try to consume a trailing quantifier (`*`, `+`, `?`, `**N..M`, `**{code}`,
/// plus a frugal `?` or committing `:` modifier) from `chars`, the same shapes
/// the main atom loop accepts after an ordinary atom. The answer holds the
/// quantifier, whether it is frugal, and whether it was told to commit (`:`,
/// `Some(true)`) or to backtrack (`!`, `Some(false)`). Returns `None` (leaving `chars`
/// unconsumed) when no quantifier follows. Used by the
/// `NON_DECLARATIVE_INTERP_MARK` span closer to let a quantifier bind to an
/// entire interpolated `$var` span instead of only its last spliced char —
/// see `todo/tickets/quantified-scalar-regex-interpolation-broken.md`.
fn try_consume_quantifier(
    chars: &mut std::iter::Peekable<std::str::Chars>,
) -> Option<(RegexQuant, bool, Option<bool>)> {
    let mut lookahead = chars.clone();
    while lookahead.peek().is_some_and(|ch| ch.is_whitespace()) {
        lookahead.next();
    }
    if !lookahead
        .peek()
        .is_some_and(|ch| matches!(ch, '*' | '+' | '?'))
    {
        return None;
    }
    *chars = lookahead;
    let mut starstar_frugal = false;
    let mut commits = None;
    let quant = match chars.next().unwrap() {
        '*' => {
            if chars.peek() == Some(&'*') {
                chars.next();
                // `** :? 3`: blanks, and a colon spelling (`**:!2..4`), may
                // come before the backtracking modifier.
                while chars.peek().is_some_and(|ch| ch.is_whitespace()) {
                    chars.next();
                }
                let mut ahead = chars.clone();
                if ahead.next() == Some(':') {
                    chars.next();
                    commits = (!matches!(ahead.peek(), Some('?' | '!'))).then_some(true);
                }
                starstar_frugal = match chars.peek() {
                    Some(&'?') => {
                        chars.next();
                        true
                    }
                    Some(&'!') => {
                        chars.next();
                        commits = Some(false);
                        false
                    }
                    _ => false,
                };
                while chars.peek().is_some_and(|ch| ch.is_whitespace()) {
                    chars.next();
                }
                if chars.peek() == Some(&'{') {
                    chars.next();
                    let code = read_code_block_body(chars.by_ref());
                    crate::regex_syntax::parse_state::note_regex_code_lowered();
                    RegexQuant::RepeatCode(code)
                } else {
                    let mut count_str = String::new();
                    while chars.peek().is_some_and(|ch| {
                        ch.is_ascii_digit() || matches!(ch, '.' | '*' | '^' | '_')
                    }) {
                        count_str.push(chars.next().unwrap());
                    }
                    let (min, max) = RegexParser::parse_quantifier_range(&count_str);
                    RegexQuant::Repeat(min, max)
                }
            } else {
                RegexQuant::ZeroOrMore
            }
        }
        '+' => RegexQuant::OneOrMore,
        '?' => RegexQuant::ZeroOrOne,
        _ => unreachable!(),
    };
    let frugal = if starstar_frugal {
        true
    } else if !matches!(quant, RegexQuant::One) && chars.peek() == Some(&'?') {
        chars.next();
        true
    } else {
        false
    };
    // `$x*: b`: the quantifier's own `:`, unless it begins a modifier.
    if !frugal && matches!(chars.peek(), Some(':')) {
        let mut ahead = chars.clone();
        ahead.next();
        if ahead.peek().is_none_or(|ch| ch.is_whitespace()) {
            chars.next();
            commits = Some(true);
        }
    }
    Some((quant, frugal, commits))
}

/// The quantifier an aliased atom carries: its own, or — for the whole-span
/// wrapper a sigil alias puts around a quantified atom (`$<x>=\w+`) — the
/// wrapped inner token's.
// Cost: O(1).
fn quant_of_alias_token(token: Option<&RegexToken>) -> RegexQuant {
    let Some(token) = token else {
        return RegexQuant::One;
    };
    match (&token.atom, &token.quant) {
        (RegexAtom::Group(inner), RegexQuant::One) if inner.tokens.len() == 1 => {
            inner.tokens[0].quant.clone()
        }
        (_, quant) => quant.clone(),
    }
}

/// Split an inner `!` negation off a Unicode-property assertion body:
/// `<?:!Letter>` is the positive assertion of the *negated* property, and
/// `<!:!Letter>` negates that again ("there is a character here and it IS a
/// letter"). Returns the bare property name and whether the inner `!` was present.
/// One branch of a top-level `|` / `||` / `&` / `&&`, with the inline adverbs
/// in effect for the whole regex (`:i`, `:s`, `:ratchet`) put back in front of
/// it, ready to be parsed on its own.
///
/// Each branch is parsed as a pattern of its own, so an adverb the enclosing
/// regex consumed before the split is gone unless it is re-applied here:
/// `/ :s a b & a b /` would otherwise match its second branch without the
/// whitespace matchers sigspace adds, and `/ :r \w+ & xy /` would let `\w+`
/// backtrack to `xy` instead of taking `xyz` possessively. Alternation and
/// conjunction share this so the two cannot drift.
// Cost: O(b), b = length of the branch.
fn branch_with_inline_adverbs(
    branch: &str,
    ignore_case: bool,
    sigspace: bool,
    ratchet: bool,
) -> String {
    let mut pattern = branch.to_string();
    if ignore_case && !branch.starts_with(":i") {
        pattern = format!(":i {}", pattern);
    }
    if sigspace {
        pattern = format!(":s {}", pattern);
    }
    if ratchet {
        // `:ratchet` is scoped to the whole regex, so it must reach every
        // top-level branch -- `token TOP { 'z' | \d+ \d }` is as possessive as
        // `token TOP { \d+ \d }`. Losing it here also let an ordered
        // alternation inside such a branch backtrack into its later branches.
        pattern = format!(":ratchet {}", pattern);
    }
    pattern
}

fn strip_inner_prop_negation(prop: &str) -> (&str, bool) {
    match prop.strip_prefix('!') {
        Some(rest) => (rest, true),
        None => (prop, false),
    }
}

impl RegexParser<'_> {
    /// Whether `name` resolves to a user-defined token/rule/regex in the current
    /// package. A grammar that defines its own `token same { … }` shadows the
    /// builtin assertion of the same name, exactly as it shadows `<alpha>`.
    fn regex_name_is_grammar_token(&self, name: &str) -> bool {
        self.grammar_defines_token(name)
    }

    /// Raise [`PARSE_CONSULTED_AMBIENT_STATE`]
    /// for the parse in progress. Call this from any point in the structural
    /// parse that reads interpreter or ambient state, so
    /// [`RegexParser::parse_regex_uncached`] does not memoize a tree that is
    /// not a function of its key.
    pub fn note_regex_parse_ambient_read() {
        crate::regex_syntax::parse::regex_parse::PARSE_CONSULTED_AMBIENT_STATE
            .with(|f| f.set(true));
        crate::regex_syntax::value_keyed::note_unkeyed_read();
        // The parameterized-subrule memo stores PARSED candidates, so a parse
        // that is not a function of its own key makes that entry impure too.
        crate::regex_syntax::arg_purity::note_opaque_read();
    }

    /// [`Self::note_regex_parse_ambient_read`] for a `<$var>` read whose whole
    /// effect on the tree is a function of the value's identity
    /// (`regex_value_keyed_parse::is_keyable_read`): the text-keyed memos still
    /// refuse the parse, but the value-keyed one may store it (#10716).
    pub fn note_regex_parse_value_read(var_name: &str, value: &Value) {
        crate::regex_syntax::parse::regex_parse::PARSE_CONSULTED_AMBIENT_STATE
            .with(|f| f.set(true));
        crate::regex_syntax::value_keyed::note_value_read(var_name, value);
        crate::regex_syntax::arg_purity::note_opaque_read();
    }

    /// The call spelling a sigil alias on `<$var>` (`$<a>=<$var>`,
    /// `@<a>=<$var>`, `$0=<$var>`) becomes, else `None`.
    ///
    /// Rakudo's `subrule_alias` renames a subrule call under any sigil alias,
    /// so the alias names the called regex's own Match, with its nested
    /// captures. The plain `<$var>` path wraps the parsed regex in a
    /// capture-isolated group, which discards those captures and leaves the
    /// alias only the matched span. So:
    ///
    /// - a Regex-valued variable becomes the non-capturing call `<&$var>`, and
    ///   the alias stays on the token, which keeps its sigil (a forced List,
    ///   a positional slot) and is filed by both engines alike;
    /// - a Str-valued variable under a scalar named alias becomes `<a=$var>`,
    ///   whose match-time lookup compiles the string as a pattern
    ///   (`lookup_lexical_regex`). `<&$var>` cannot serve it: rakudo refuses
    ///   to call a Str there.
    ///
    /// The returned flag says whether the alias moved into the call (`true`,
    /// the `<a=$var>` form) or stays on the token.
    // Cost: O(1) env lookup; the call spelling is not rescanned.
    fn sigil_aliased_regex_call(
        &self,
        alias: &str,
        alias_is_array: bool,
        call: &str,
    ) -> Option<(String, bool)> {
        let call = call.trim();
        let var_name = call.strip_prefix('$')?;
        if !crate::regex_named_lookup::is_interpolated_alias_target(call) {
            return None;
        }
        // Reads the variable's VALUE at parse time, like the `<$var>` arm.
        Self::note_regex_parse_ambient_read();
        let rt = self.rt()?;
        let value = rt
            .env_var(var_name)
            .or_else(|| rt.env_var(&format!("${var_name}")))?
            .into_deref()
            .without_regex_roles();
        match value.view() {
            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) => {
                Some((format!("&{call}"), false))
            }
            ValueView::Str(_)
                if !alias_is_array
                    && alias
                        .chars()
                        .next()
                        .is_some_and(|c| c.is_alphabetic() || c == '_')
                    && alias
                        .chars()
                        .all(|c| c.is_alphanumeric() || c == '_' || c == '-' || c == '\'') =>
            {
                Some((format!("{alias}={call}"), true))
            }
            _ => None,
        }
    }

    /// Build the alternation atom for a `<@var>` array-variable subrule: look up
    /// the array variable named by `env_key` (including its `@` sigil) and
    /// compile each element as a regex pattern, collapsing to a character class
    /// when possible. An empty array never matches (`<!>`). Shared by `<@var>` and its `<?@var>` / `<!@var>`
    /// lookahead forms.
    fn array_var_alternation_atom(&self, env_key: &str, mode: RegexParseMode) -> RegexAtom {
        // Reads the array's VALUE at parse time; the tree is not a function of
        // the pattern text alone. `.deref_container()` mirrors the `<$var>`
        // form's `.into_deref()` a few match arms below: a lexical the
        // compiler boxed into a shared `ContainerRef` cell because it is
        // reassigned later in the same scope must be dereferenced before its
        // elements are read, or the whole cell falls through to the `_` arm
        // below as a single element (issue #8040).
        Self::note_regex_parse_ambient_read();
        let value = self
            .rt()
            .and_then(|rt| {
                rt.env_var(env_key)
                    .or_else(|| rt.regex_package_chain_var_fallback(env_key))
                    .or_else(|| rt.get_env_with_main_alias(env_key))
            })
            .unwrap_or(Value::NIL)
            .deref_container();
        let elements = match value.view() {
            ValueView::Array(arr, _) => arr.as_ref().clone(),
            ValueView::Seq(items) => ArrayData::new(items.to_vec()),
            ValueView::Slip(items) => ArrayData::new(items.to_vec()),
            _ => ArrayData::new(vec![value.clone()]),
        };
        let mut alt_patterns = Vec::new();
        for elt in &elements {
            // A named regex or one with roles is the regex it stands for.
            let elt = match self.rt() {
                Some(rt) => rt.regex_routine_as_regex_value(elt.clone()),
                None => elt.clone(),
            };
            let pat_str = match elt.view() {
                ValueView::Regex(pat) => pat.to_string(),
                ValueView::RegexWithAdverbs(a) => a.pattern.to_string(),
                _ => elt.to_string_value(),
            };
            if let Some(parsed) = self.parse_regex_with_mode(&pat_str, mode) {
                // Same capture isolation as `<$var>` (see
                // `CaptureIsolatedGroup`'s doc comment): `<@var>` alternation
                // elements get their own discarded Match object, so a
                // Regex-valued element's positional and named captures must
                // not leak into the outer match — while an internal
                // backreference within that element's own pattern still
                // works, since `parsed` itself is untouched, just wrapped.
                let parsed = if matches!(
                    elt.view(),
                    ValueView::Regex(_) | ValueView::RegexWithAdverbs(_)
                ) {
                    // A Regex-valued element that is itself a closure (its
                    // pattern embeds `@(...)`/`$(...)`/`{...}` code) needs
                    // its own defining scope installed at match time, same
                    // as the `<$var>` form — see issue #8951.
                    match elt.regex_closure_scope() {
                        Some(scope) => {
                            crate::regex_syntax::build::wrap_capture_isolated_scoped(parsed, scope)
                        }
                        None => crate::regex_syntax::build::wrap_capture_isolated(parsed),
                    }
                } else {
                    parsed
                };
                alt_patterns.push(parsed);
            }
        }
        // An empty array is an alternation with no branches: it never
        // matches, like Rakudo's (#13152): the `<!>` always-fail atom.
        if alt_patterns.is_empty() {
            return RegexAtom::Named("!".into());
        }
        try_collapse_alternation_to_charclass(&alt_patterns)
            .unwrap_or(RegexAtom::Alternation(alt_patterns))
    }

    /// Build a zero-width lookahead assertion wrapping a *named subrule* call:
    /// `<?subrule>` / `<!subrule>`. The `subrule` string is the bare name (with
    /// any args and an optional leading `.` for a non-capturing call) after the
    /// `?`/`!` prefix has been stripped. This is the general twin of the special
    /// `<?before ...>` / `<?[...]>` / `<?alpha>` forms: any other `<?name>` /
    /// `<!name>` where `name` names a subrule is a zero-width assertion that the
    /// subrule matches (or, negated, fails) at the current position. YAMLish's
    /// grammar relies on it (`'-' <?break>` in `list-entry`).
    fn subrule_lookaround_atom(
        &self,
        subrule: &str,
        negated: bool,
        ignore_case: bool,
        ignore_mark: bool,
    ) -> RegexAtom {
        let inner_pattern = RegexPattern::from_syntax(RegexPatternSyntax {
            tokens: vec![RegexToken {
                atom: RegexAtom::Named(subrule.to_string().into()),
                quant: RegexQuant::One,
                named_capture: None,
                hash_capture: None,
                secondary_named_capture: None,
                force_list_capture: false,
                ratchet: false,
                frugal: false,
                separator: None,
                from_runtime_interpolation: false,
                subrule_call_capture: false,
                sym_literal_capture: false,
                keeps_backtracking: false,
            }],
            anchor_start: false,
            anchor_end: false,
            ignore_case,
            ignore_mark,
            exact_mark: false,
        });
        RegexAtom::Lookaround {
            pattern: inner_pattern,
            negated,
            is_behind: false,
        }
    }

    /// Owned-`RegexPattern` parse used by the parser's own recursion (sub-pattern
    /// parsing while building the token tree) and by non-`Match` (`Validate`)
    /// callers. Sub-patterns live inside their parent's tree, so they are not
    /// top-level cached here; the parent as a whole is cached by `parse_regex`.
    pub fn parse_regex_with_mode(
        &self,
        pattern: &str,
        mode: RegexParseMode,
    ) -> Option<RegexPattern> {
        self.parse_regex_uncached(pattern, mode)
    }

    /// Consume (and validate) a `%` / `%%` separator modifier that follows a
    /// repeating quantifier on an interpolation placeholder or backreference in
    /// `Validate` mode (`@oct ** 4 % \.`). The normal atom path handles this
    /// inline while building the token's `separator`, but placeholder/backref
    /// atoms `continue` before reaching it, so their trailing separator would
    /// otherwise be mis-parsed as a stray `%`. Returns `Some(())` when there is
    /// no separator or a valid one was consumed, and `None` (with the pending
    /// regex error already set by the recursive parse) when the separator
    /// sub-pattern is itself invalid.
    fn consume_placeholder_quantifier_separator(
        &self,
        chars: &mut std::iter::Peekable<std::str::Chars>,
        mode: RegexParseMode,
    ) -> Option<()> {
        if !separator_follows(chars) {
            return Some(());
        }
        // Commit: consume whitespace + `%` / `%%`.
        while chars.peek().is_some_and(|c| c.is_whitespace()) {
            chars.next();
        }
        chars.next(); // first '%'
        if chars.peek() == Some(&'%') {
            chars.next(); // `%%` allows an optional trailing separator
        }
        while chars.peek().is_some_and(|c| c.is_whitespace()) {
            chars.next();
        }
        // Consume and validate the single separator atom.
        let remaining: String = chars.clone().collect();
        let sep_atom_str = RegexParser::split_separator_atom(&remaining);
        for _ in 0..sep_atom_str.chars().count() {
            chars.next();
        }
        self.parse_regex_with_mode(sep_atom_str.trim(), mode)?;
        Some(())
    }

    /// Consume a trailing `%` / `%%` separator quantifier modifier
    /// (`<thing>+ % ','`, `<thing>**N %% '.'`) for an already-computed
    /// repeating `quant`, building the real `RegexSeparatorSpec` to attach to
    /// the token. `None` for a non-repeating quant or when no separator
    /// follows.
    ///
    /// Factored out of the main per-atom loop so the interpolation-span
    /// quantifier-wrap path (the `NON_DECLARATIVE_INTERP_MARK` closing arm,
    /// ADR-0046 Slice 1) can share it: that path `continue`s straight back to
    /// the top of the outer loop without reaching the main token-push code
    /// below, so before this factoring it silently dropped any separator on
    /// a quantified interpolated array (`@oct ** 4 % \.` mis-parsed the `%`
    /// as a stray hash sigil instead of a separator — regression pinned by
    /// `t/regex-anchored-separated-repeat.t`).
    ///
    /// Under `:sigspace` the whitespace around the separator is significant,
    /// as in Rakudo: whitespace after the separator atom is a `<.ws>` that
    /// belongs to the separator (`a+ % "," ` matches `","<.ws>` between
    /// items), and whitespace between the quantifier and the `%` is a `<.ws>`
    /// after the whole separated quantifier, reported through
    /// `SeparatorParse::ws_after_quant` for the caller to push once the
    /// quantified token itself is in place.
    fn consume_repeat_separator(
        &self,
        chars: &mut std::iter::Peekable<std::str::Chars>,
        quant: &RegexQuant,
        mode: RegexParseMode,
        sigspace: bool,
        ratchet: bool,
    ) -> SeparatorParse {
        let mut result = SeparatorParse::default();
        if matches!(quant, RegexQuant::One | RegexQuant::ZeroOrOne) {
            return result;
        }
        if !separator_follows(chars) {
            return result;
        }
        // Commit: consume up to and including the `%`/`%%`.
        result.ws_after_quant = sigspace && chars.peek().is_some_and(|c| c.is_whitespace());
        while chars.peek().is_some_and(|c| c.is_whitespace()) {
            chars.next();
        }
        chars.next(); // first '%'
        let allow_trailing = if chars.peek() == Some(&'%') {
            chars.next();
            true
        } else {
            false
        };
        // Skip whitespace before the separator atom.
        while chars.peek().is_some_and(|c| c.is_whitespace()) {
            chars.next();
        }
        // Collect the separator atom text (a single atom, which may carry a
        // `$<name>=` / `%<name>=` / `@<name>=` alias prefix and/or a trailing
        // quantifier).
        let remaining: String = chars.clone().collect();
        let sep_atom_str = RegexParser::split_separator_atom(&remaining);
        // Advance the main iterator past the separator atom.
        for _ in 0..sep_atom_str.chars().count() {
            chars.next();
        }
        let sep_source = sep_atom_str.trim();
        if !sigspace {
            result.separator = self.parse_regex_with_mode(sep_source, mode).map(|pattern| {
                Box::new(RegexSeparatorSpec {
                    pattern,
                    allow_trailing,
                })
            });
            return result;
        }
        // The separator atom is itself parsed under sigspace (`% [ "," ]`
        // keeps the `<.ws>` inside the group), and whitespace after it is the
        // separator's own trailing `<.ws>`.
        let ws_after_sep = chars.peek().is_some_and(|c| c.is_whitespace());
        while chars.peek().is_some_and(|c| c.is_whitespace()) {
            chars.next();
        }
        result.separator = self
            .parse_regex_with_mode(&format!(":s {sep_source}"), mode)
            .map(|mut pattern| {
                if ws_after_sep {
                    pattern.tokens.push(sigspace_ws_token(ratchet));
                }
                Box::new(RegexSeparatorSpec {
                    pattern,
                    allow_trailing,
                })
            });
        result
    }

    /// Parse `pattern`, memoizing the structural parse in
    /// [`REGEX_SUBPATTERN_PARSE_CACHE`].
    ///
    /// This wraps EVERY entry into the recursive-descent parser, not just the
    /// outermost one [`REGEX_PARSE_CACHE`]
    /// covers: the parser re-enters itself through
    /// [`RegexParser::parse_regex_with_mode`] for groups, lookaround bodies,
    /// alternation branches, conjunction parts and `%`-separator atoms, and
    /// that path had no memo of its own, so the inside of a cached outer
    /// pattern was re-parsed on every outer parse.
    ///
    /// The memo key is the **interpolated** text, not the source pattern,
    /// because that is where purity mostly begins: `Match` mode substitutes
    /// `$`/`@`/`%` variable values into the pattern first, and what follows is
    /// a function of the resulting string plus the grammar-token registry
    /// (pinned by `TOKEN_DEFS_GEN`). Keying on the source text instead would
    /// have to refuse every pattern `regex_pattern_is_static` calls dynamic.
    /// Measured: source-keyed -2.7%, interpolated-keyed -9.0% (before #8265,
    /// when that predicate still conservatively -- and wrongly -- counted
    /// every `$<name>` *capture* form (`$<value> = [ … ]`) as interpolation,
    /// which was most of the repeated patterns on the profiled document; a
    /// `$<name>` occurrence is resolved from its literal name text alone and
    /// is not runtime interpolation at all, per `regex_pattern_is_static`'s
    /// own doc comment).
    ///
    /// "Mostly", because a few parse steps read state the key does not carry —
    /// the `<$var>` / `<@var>` assertion forms take the variable's value at
    /// parse time, and `<~~>` reads the enclosing regex's source. Those raise
    /// [`PARSE_CONSULTED_AMBIENT_STATE`]
    /// at the read itself and their parse is not stored; the flag propagates
    /// outward, so an enclosing pattern is not stored either.
    ///
    /// A hit clones the stored tree rather than handing out the `Arc`, because
    /// every caller moves the `RegexPattern` into a `RegexAtom`. The clone is a
    /// memory copy of one sub-tree; the parse it replaces re-scans the source,
    /// re-resolves grammar tokens against the registry, and re-runs LTM
    /// expansion over it.
    pub fn parse_regex_uncached(
        &self,
        pattern: &str,
        mode: RegexParseMode,
    ) -> Option<RegexPattern> {
        // `Match` mode interpolates `$`/`@`/`%` variable values into the pattern
        // before structural parsing. `Validate` mode (parse-time dry run) has no
        // variable values available, so it skips interpolation and treats sigil
        // references as opaque atoms further down.
        // Plain scalars are read where the cursor reaches them (#14510): a
        // pattern reached here directly (a `<$var>` source, a Regex value's
        // own text, a sub-pattern) hoists them like `parse_regex` does.
        // A `Match` parse always carries the runtime (`Interpreter`'s wrappers
        // build it so); a `Validate` parse has none to interpolate from.
        let match_rt = match mode {
            RegexParseMode::Match => self.rt_for_interpolation(),
            RegexParseMode::Validate => None,
        };
        let hoisted;
        let pattern = if let Some(rt) = match_rt {
            hoisted = rt.with_match_time_scalars(pattern, Vec::new());
            &*hoisted
        } else {
            pattern
        };
        let interpolated = if let Some(rt) = match_rt {
            match rt.interpolate_regex_scalars(pattern) {
                Ok(s) => {
                    // A sub-pattern (a lookaround body, above all) is
                    // interpolated here, a step below its enclosing pattern,
                    // whose own interpolation copies a `<...>` assertion
                    // through verbatim. A substitution made here is then
                    // invisible in the enclosing pattern's memo key, so the
                    // enclosing tree is no function of its text: a later
                    // value of the variable would reuse this one (#13928).
                    // This parse is still memoized under its own,
                    // interpolated, text.
                    if s != pattern {
                        Self::note_regex_parse_ambient_read();
                    }
                    s
                }
                Err(e) => {
                    PENDING_REGEX_ERROR.with(|err| {
                        *err.borrow_mut() = Some(e);
                    });
                    return None;
                }
            }
        } else {
            pattern.to_string()
        };
        self.parse_regex_uncached_interpolated(&interpolated, mode)
    }

    /// Parse a pattern whose runtime interpolation has already been performed.
    /// This is used by the top-level interpolated-pattern cache so a cache miss
    /// does not interpolate the same source twice before the structural parse.
    ///
    /// An outermost parse holds whole capture levels, so it is where the
    /// static numbering of numbered aliases runs (#10895); the trees this
    /// memoizes stay unnumbered, since the same text can also be a
    /// sub-pattern of a level numbered around it.
    pub fn parse_regex_uncached_interpolated(
        &self,
        interpolated: &str,
        mode: RegexParseMode,
    ) -> Option<RegexPattern> {
        let scope = super::regex_parse_numbering::NumberingParseScope::enter();
        let mut parsed = self.parse_regex_uncached_interpolated_unnumbered(interpolated, mode)?;
        if scope.outermost() {
            super::regex_parse_numbering::number_positional_captures(&mut parsed);
        }
        Some(parsed)
    }

    fn parse_regex_uncached_interpolated_unnumbered(
        &self,
        interpolated: &str,
        mode: RegexParseMode,
    ) -> Option<RegexPattern> {
        // `Validate` mode is not memoized: a structurally-questionable pattern
        // pushes non-fatal diagnostics onto `REGEX_SORROWS` on its way to a
        // successful parse, and `validate_regex_structurally` drains them — a
        // cache hit would report none the second time. It also has nothing to
        // gain: validation runs once per regex literal at compile time (20
        // times over the whole profiled document, against 10,958 match-mode
        // parses).
        // A qq atom's fallback reads the atom as text: not this text's tree
        // (`in_regex_qq_fallback_parse`), so it is neither looked up nor kept.
        if mode != RegexParseMode::Match
            || crate::regex_syntax::qq_scan::in_regex_qq_fallback_parse()
        {
            return self.parse_regex_structural(interpolated, mode);
        }
        let tok_gen = crate::regex_syntax::parse::regex_parse::TOKEN_DEFS_GEN
            .load(std::sync::atomic::Ordering::Relaxed);
        let bucket = (self.package_sym(), mode);
        if let Some(hit) = crate::regex_syntax::parse::regex_parse::REGEX_SUBPATTERN_PARSE_CACHE
            .with(|c| {
                c.borrow()
                    .get(&bucket)
                    .and_then(|m| m.get(interpolated))
                    .filter(|(entry_gen, _)| *entry_gen == tok_gen)
                    .map(|(_, p)| std::sync::Arc::clone(p))
            })
        {
            crate::regex_syntax::plan_inputs::merge(hit.derived.plan_inputs.get().map(|p| &**p));
            return Some((*hit).clone());
        }
        // Run the parse with a cleared ambient-read flag so it reports only its
        // OWN reads, then restore the enclosing parse's flag — OR-ing this
        // parse's result in, since a pattern containing an impure sub-pattern is
        // itself impure. The borrow above is dropped first: the parse recurses
        // back into this function for its own sub-patterns.
        let ambient = &crate::regex_syntax::parse::regex_parse::PARSE_CONSULTED_AMBIENT_STATE;
        let outer_read = ambient.with(|f| f.replace(false));
        let recording = crate::regex_syntax::plan_inputs::RecordScope::enter();
        let parsed = self.parse_regex_structural(interpolated, mode);
        if parsed.is_some() && ambient.with(|f| f.get()) {
            crate::regex_syntax::plan_inputs::mark_uncacheable();
        }
        let inputs = recording.finish();
        let this_read = ambient.with(|f| f.replace(outer_read || f.get()));
        let stored = std::sync::Arc::new(parsed?);
        let _ = stored.derived.plan_inputs.set(inputs);
        if !this_read {
            crate::regex_syntax::parse::regex_parse::REGEX_SUBPATTERN_PARSE_CACHE.with(|c| {
                let mut cache = c.borrow_mut();
                let bucket_map = cache.entry(bucket).or_default();
                // Interpolated text is unbounded in a way source text is not: a
                // pattern that splices a loop counter produces a fresh key every
                // iteration. Keep the memo bounded rather than let it grow with
                // the program's data; dropping it only costs re-parses.
                if bucket_map.len()
                    >= crate::regex_syntax::parse::regex_parse::SUBPATTERN_PARSE_CACHE_MAX
                {
                    bucket_map.clear();
                }
                bucket_map.insert(
                    interpolated.to_owned(),
                    (tok_gen, std::sync::Arc::clone(&stored)),
                );
            });
        }
        Some((*stored).clone())
    }

    /// The structural parse proper: everything after variable interpolation.
    /// Pure in `interpolated` given the grammar-token registry and (for a
    /// `<~~>`-bearing pattern) `PARSING_TOP_LEVEL_SOURCE` — which is what lets
    /// [`RegexParser::parse_regex_uncached`] memoize around it.
    /// Scan the body of a regex GROUP that has just had its opening `open_ch`
    /// consumed, up to and including the matching `close_ch`, and return
    /// `(body, remaining_depth)` — a non-zero depth means the group was never
    /// closed.
    ///
    /// `(...)` and `[...]` differ only in which bracket nests; everything else
    /// about how a group body reads is shared, and getting any of it wrong ends
    /// the group early, so the ENCLOSING construct is what fails to parse:
    ///
    /// - A backslash escape never affects anything (`[<?[\]]>||$]`, Cro::Uri).
    /// - `#` outside any `<...>` starts a line comment.
    /// - A `<...>` is one stack entry, and the three kinds read their contents by
    ///   DIFFERENT rules, so one flag could never cover them:
    ///   - a **character class** (`<[...]>`, `<-[...]>`, `<+[...]>`, `<:Letter>`)
    ///     holds literal members, so neither a quote (`<-['"]>`) nor a group
    ///     bracket (`<[.)]>`) means anything there — and its own `[`/`]` are
    ///     counted so that a `>` written as a member (`<-[>]>`, the shape
    ///     `Ident`'s `verpart` token uses) does not close the class;
    ///   - a **lookaround** (`<before …>`, `<?after …>`, …) holds a nested regex,
    ///     so the quote in `<!before '>}}'>` really does open a string and the
    ///     `>` inside it does not close the assertion (Blogin);
    ///   - anything else — a word-list alternation (`< ! ' # >`), a named rule, a
    ///     code assertion (`<!{ … }>`) — has no string syntax at all, so a quote
    ///     in it is an ordinary character.
    /// - Outside every `<...>`, a quoted string's content is literal, so `']'`
    ///   does not close a `[...]` and `')'` does not close a `(...)`.
    fn scan_regex_group_body(
        chars: &mut std::iter::Peekable<std::str::Chars<'_>>,
        open_ch: char,
        close_ch: char,
    ) -> (String, u32) {
        /// One open `<...>`: whether it is a character class, how deep inside
        /// that class's own `[...]` we are, and where its body starts in `body`
        /// (so a lookaround keyword can be recognised when a quote turns up).
        struct AngleFrame {
            char_class: bool,
            class_bracket_depth: u32,
            body_start: usize,
        }

        let mut body = String::new();
        let mut depth = 1u32;
        let mut angles: Vec<AngleFrame> = Vec::new();
        while let Some(ch) = chars.next() {
            if ch == '\\' {
                body.push(ch);
                if let Some(next) = chars.next() {
                    body.push(next);
                }
                continue;
            }
            let in_char_class = angles.last().is_some_and(|f| f.char_class);
            // `<(` is the capture-start token: neither an assertion that a `>`
            // closes nor a group that a `)` closes. Its partner `)>` is
            // matched below (#11570).
            if ch == '<' && !in_char_class && chars.peek() == Some(&'(') {
                body.push(ch);
                body.push('(');
                chars.next();
                continue;
            }
            // A `<` between the brackets of a character class (`<[<]>`,
            // `<-[<>]>`) is a member, not the start of another assertion.
            let literal_class_member = angles
                .last()
                .is_some_and(|f| f.char_class && f.class_bracket_depth > 0);
            if ch == '<' && !literal_class_member {
                let char_class = matches!(chars.peek(), Some('[' | '-' | '+' | ':'));
                body.push(ch);
                angles.push(AngleFrame {
                    char_class,
                    class_bracket_depth: 0,
                    body_start: body.len(),
                });
                continue;
            }
            if ch == '>'
                && let Some(frame) = angles.last()
                && frame.class_bracket_depth == 0
            {
                angles.pop();
                body.push(ch);
                continue;
            }
            if in_char_class && (ch == '[' || ch == ']') {
                // The class's own brackets, counted so a `>` member cannot end
                // the class early and so neither bracket reaches the group depth.
                if let Some(frame) = angles.last_mut() {
                    // Character-class brackets do not nest: inside `[...]` a
                    // `[` is an ordinary member (`<-[,.#:[\ )>~+]>`, DOM::Tiny's
                    // CSS `name` token), and the first `]` closes the class.
                    if ch == '[' {
                        frame.class_bracket_depth = 1;
                    } else {
                        frame.class_bracket_depth = frame.class_bracket_depth.saturating_sub(1);
                    }
                }
                body.push(ch);
                continue;
            }
            // A comment, line or bracketed, is copied through whole: a bracket
            // or quote inside it is not structure.
            if ch == '#'
                && angles.is_empty()
                && super::regex_parse::consume_regex_comment(ch, chars, &mut body)
            {
                continue;
            }
            if ch == '\'' || ch == '"' {
                let opens_string = match angles.last() {
                    None => true,
                    Some(frame) if frame.char_class => false,
                    Some(frame) => LOOKAROUND_PREFIXES
                        .iter()
                        .any(|kw| body[frame.body_start..].starts_with(kw)),
                };
                body.push(ch);
                if opens_string {
                    let mut escaped = false;
                    for q in chars.by_ref() {
                        body.push(q);
                        if escaped {
                            escaped = false;
                        } else if q == '\\' {
                            escaped = true;
                        } else if q == ch {
                            break;
                        }
                    }
                }
                continue;
            }
            // A code block (`{ ... }`, `<?{ ... }>`) is main-slang code: a bracket or
            // quote in it (`<?{ $<open> eq '[' }>`, EEL's `eel-group`) is not regex
            // structure. Copied through to its matching brace, past quotes
            // (`q["]`) and nested regexes.
            if ch == '{' && !in_char_class {
                body.push(ch);
                body.push_str(&read_code_block_body(chars));
                body.push('}');
                continue;
            }
            // `)>` is the capture-end token wherever it appears, never a group
            // close followed by a stray `>` (`/(a )> b)/` captures `ab`, #11570).
            if ch == ')' && close_ch == ')' && !in_char_class && chars.peek() == Some(&'>') {
                body.push(ch);
                body.push('>');
                chars.next();
                continue;
            }
            if ch == open_ch && !in_char_class {
                depth += 1;
            } else if ch == close_ch && !in_char_class {
                depth -= 1;
                if depth == 0 {
                    break;
                }
            }
            body.push(ch);
        }
        (body, depth)
    }

    fn parse_regex_structural(
        &self,
        interpolated: &str,
        mode: RegexParseMode,
    ) -> Option<RegexPattern> {
        fn token_is_ws_like(token: &RegexToken) -> bool {
            match &token.atom {
                RegexAtom::CharClass(class) => {
                    !class.negated
                        && class.items.len() == 1
                        && class
                            .items
                            .first()
                            .is_some_and(|item| matches!(item, ClassItem::Space))
                }
                RegexAtom::Named(name) => crate::regex_syntax::build::named_lookup_is_ws(name),
                RegexAtom::WsRule => true,
                _ => false,
            }
        }

        // Remember what `<~~>` would recurse into. The text recorded is the
        // *interpolated* one (leading `:i`/`:s`/… adverb prefixes included), so
        // re-parsing it at match time reproduces exactly this tree. Only the
        // OUTERMOST parse installs a value; sub-pattern parses (groups,
        // lookaround bodies, alternation branches) re-enter here and inherit it.
        let _top_level_source =
            crate::regex_syntax::parse::regex_parse::TopLevelSourceScope::enter(interpolated);
        // A rule body's runtime-parameter declaration block
        // (`regex_rule_params`), declared below like a `:my` lexical.
        // They are declared before anything below parses a sub-pattern (the
        // top-level alternation split comes first), and stay declared for the
        // whole parse.
        let (_rule_params_guard, unmarked) =
            match crate::regex_syntax::rule_params::split_rule_params(interpolated) {
                Some((names, rest)) => {
                    let (guard, _) =
                        crate::regex_syntax::parse_state::EnclosingRegexVarsGuard::enter();
                    for name in names {
                        crate::regex_syntax::parse_state::declare_enclosing_regex_var(name);
                    }
                    (Some(guard), rest)
                }
                None => (None, interpolated),
            };
        let mut source = unmarked.trim_start();
        let mut ignore_case = false;
        let mut ignore_mark = false;
        let mut sigspace = false;
        let mut ratchet = false;
        // Leading modifiers (`:i`, `:!s`, `:i(0)`, `:1i`) set the whole
        // pattern's mode; they are read by the same routine as a modifier
        // written later in the pattern, so the two spellings cannot drift.
        while let Some(after_colon) = source.strip_prefix(':')
            && let Some(rest) = RegexParser::try_parse_inline_modifier(
                after_colon,
                &mut ratchet,
                &mut ignore_case,
                &mut ignore_mark,
                &mut sigspace,
            )
        {
            source = rest.trim_start();
        }
        let had_modifier = source.len() != unmarked.trim_start().len();
        let ends_blank = source.ends_with(char::is_whitespace);
        source = if sigspace {
            source.trim_start()
        } else {
            source.trim()
        };
        // A regex whose entire body (or a recursed branch/group body) is empty
        // or whitespace-only is a null regex; Raku rejects these at parse time
        // with X::Syntax::Regex::NullRegex (e.g. `/ /`, `s//b/`, an empty
        // `regex foo { }` body, or an empty `()`/`[]` group).
        if source.trim().is_empty() {
            // A body made only of internal modifiers (`/ :i /`) is not null:
            // the modifiers are an atom-less construct that matches the empty
            // string.
            if had_modifier {
                return Some(RegexPattern::from_syntax(RegexPatternSyntax {
                    tokens: Vec::new(),
                    anchor_start: false,
                    anchor_end: false,
                    ignore_case,
                    ignore_mark,
                    exact_mark: false,
                }));
            }
            PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = Some(make_null_regex_error()));
            return None;
        }
        // Handle top-level alternation (| or ||)
        let (top_alts, is_sequential) = RegexParser::split_top_level_alternation(source);
        if top_alts.len() > 1 {
            // A trailing or interior empty branch (`/ a | /`, `/ | /`) is a null
            // regex. A single leading empty branch is allowed for alignment
            // (`/ | a /`, `/ || a /`).
            // A `|` branch that opens with `&&` (`/ a |&& b /`) has an empty
            // first conjunct, which only `||` lets it leave out.
            let empty_conjunct = !is_sequential
                && top_alts
                    .iter()
                    .any(|alt| alt.trim_start().starts_with("&&"));
            if let Some(err) = null_regex_if_empty_branch(&top_alts, true)
                .or_else(|| empty_conjunct.then(make_null_regex_error))
            {
                PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = Some(err));
                return None;
            }
            let mut alt_patterns = Vec::new();
            for alt in &top_alts {
                let alt_src = alt.trim();
                if regex_branch_is_blank(alt_src) {
                    continue;
                }
                // Re-apply inline adverbs for each alternative. Both `:i`
                // (ignore-case) and `:s` (sigspace) must propagate to the
                // re-parsed sub-pattern, otherwise an alternative like `(a) (b)`
                // loses its sigspace whitespace matchers and fails to match.
                let mut alt_pat =
                    branch_with_inline_adverbs(alt_src, ignore_case, sigspace, ratchet);
                // What a misplaced `:` is called depends on the blank after it.
                if mode == RegexParseMode::Validate && ends_blank {
                    alt_pat.push(' ');
                }
                if let Some(p) = self.parse_regex_with_mode(&alt_pat, mode) {
                    alt_patterns.push(p);
                }
            }
            if alt_patterns.len() > 1 {
                let atom = if is_sequential {
                    RegexAtom::SequentialAlternation(alt_patterns)
                } else {
                    try_collapse_alternation_to_charclass(&alt_patterns)
                        .unwrap_or(RegexAtom::Alternation(alt_patterns))
                };
                return Some(RegexPattern::from_syntax(RegexPatternSyntax {
                    tokens: vec![RegexToken {
                        atom,
                        quant: RegexQuant::One,
                        named_capture: None,
                        hash_capture: None,
                        secondary_named_capture: None,
                        force_list_capture: false,
                        // A whole-pattern alternation in a ratcheted regex is
                        // itself ratcheted: `token TOP { || "a" || { die } }`
                        // commits to `"a"` and never enters the die arm.
                        ratchet,
                        frugal: false,
                        separator: None,
                        from_runtime_interpolation: false,
                        subrule_call_capture: false,
                        sym_literal_capture: false,
                        keeps_backtracking: false,
                    }],
                    anchor_start: false,
                    anchor_end: false,
                    ignore_case,
                    ignore_mark,
                    exact_mark: false,
                }));
            } else if alt_patterns.len() == 1 {
                return alt_patterns.into_iter().next();
            }
        }

        // Check for conjunction (`&` or `&&`) at the top level.
        // Conjunction has higher precedence than alternation, so this runs
        // after alternation splitting found no `|`.
        let conj_parts = RegexParser::split_top_level_conjunction(source);
        if conj_parts.len() > 1 {
            // As with alternation, a trailing/interior empty conjunct (`/ a & /`)
            // is null; a single leading empty conjunct is allowed (`/ & a /`).
            if let Some(err) = null_regex_if_empty_branch(&conj_parts, true) {
                PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = Some(err));
                return None;
            }
            let mut conj_patterns = Vec::new();
            for part in &conj_parts {
                let part_src = part.trim();
                if regex_branch_is_blank(part_src) {
                    continue;
                }
                let part_pat = branch_with_inline_adverbs(part_src, ignore_case, sigspace, ratchet);
                if let Some(p) = self.parse_regex_with_mode(&part_pat, mode) {
                    conj_patterns.push(p);
                }
            }
            if conj_patterns.len() > 1 {
                return Some(RegexPattern::from_syntax(RegexPatternSyntax {
                    tokens: vec![RegexToken {
                        atom: RegexAtom::Conjunction(conj_patterns),
                        quant: RegexQuant::One,
                        named_capture: None,
                        hash_capture: None,
                        secondary_named_capture: None,
                        force_list_capture: false,
                        // As for a whole-pattern alternation, a conjunction in a
                        // ratcheted regex is itself ratcheted.
                        ratchet,
                        frugal: false,
                        separator: None,
                        from_runtime_interpolation: false,
                        subrule_call_capture: false,
                        sym_literal_capture: false,
                        keeps_backtracking: false,
                    }],
                    anchor_start: false,
                    anchor_end: false,
                    ignore_case,
                    ignore_mark,
                    exact_mark: false,
                }));
            } else if conj_patterns.len() == 1 {
                return conj_patterns.into_iter().next();
            }
        }

        let mut chars = source.chars().peekable();
        let mut tokens = Vec::new();
        // Token counts at which insignificant whitespace was skipped.
        let mut ws_barriers: Vec<usize> = Vec::new();
        let mut anchor_start = false;
        let mut anchor_end = false;
        let mut fold_modes =
            super::regex_parse_fold_modes::FoldModes::new(ignore_case, ignore_mark);
        let mut pending_named_capture: Option<String> = None;
        // Set when `pending_named_capture` came from an angle-bracket alias of a
        // char class / Unicode property (`<foo=[bao]>`, `<bar=:Letter>`) rather
        // than a sigil-prefix alias (`$<foo>=...`). The angle form quantifies
        // per-iteration (Raku yields a List of Matches for `<foo=[bao]>+`), like
        // a builtin subrule; the sigil form captures the whole quantified span.
        let mut pending_named_capture_is_angle_alias = false;
        // Set when `pending_named_capture` came from an array-sigil alias
        // (`@<name>=...`). The `@` sigil forces the named capture into list
        // context, so even a single non-quantified match becomes a one-element
        // List rather than a bare Match.
        let mut pending_named_capture_is_array = false;
        let mut pending_builtin_named_capture: Option<String> = None;
        let mut pending_hash_capture: Option<String> = None;
        // Scalar names declared by an in-regex `:my $v …` / `:let $v …`. A bare
        // `$v` later in the same pattern is then a *match-time* interpolation of
        // that lexical (read from `caps.regex_vars`), NOT a pre-substituted
        // outer variable — the `:my` value is only known while matching. Tracked
        // left-to-right; a `:my` always precedes its uses (Raku scoping).
        // Seeded from the enclosing pattern(s) still being parsed: this call may
        // be a nested parse of one of their sub-patterns (see
        // `ENCLOSING_REGEX_VARS`). The guard restores that set on the way out.
        let (_enclosing_vars_guard, mut declared_regex_vars) =
            crate::regex_syntax::parse_state::EnclosingRegexVarsGuard::enter();
        // ADR-0022 Slice 5: `interpolate_regex_scalars` wraps a span
        // substituted from a non-constant runtime variable in a pair of
        // `NON_DECLARATIVE_INTERP_MARK` sentinels. Toggled (not
        // stack-pushed) because these marks always nest one pair deep —
        // `interpolate_regex_scalars` never recurses into its own output —
        // and consumed here without ever producing an atom, so it cannot
        // leak into a matched literal. Every `RegexToken` this loop pushes
        // while the flag is set is marked `from_runtime_interpolation`.
        let mut in_non_declarative_interp = false;
        // Index into `tokens` where the current interpolation span started
        // (set when the opening mark is seen). Used at the closing mark to
        // check for a trailing quantifier and, if one follows, wrap the
        // span's tokens into a single `Group` atom so the quantifier binds
        // to the whole interpolated value instead of just its last spliced
        // char — see `try_consume_quantifier`'s doc comment.
        let mut interp_span_start: Option<usize> = None;
        let mut prev_was_ws = false;
        // `tokens.len()` once the atom before it took its `:` (backtrack control).
        // The `:` controls the last term took of those it may take
        // (`loose_controls`), and the term, as its index plus one.
        let mut controls_taken: (usize, usize) = (0, 0);
        // The last term bound by a sigil alias (`$<x>=…`), as its index plus one,
        // and whether its token wraps the quantified atom the alias spans.
        let mut sigil_aliased: Option<(usize, bool)> = None;
        'atoms: while let Some(c) = chars.next() {
            let was_ws = std::mem::replace(&mut prev_was_ws, c.is_whitespace());
            let prev_was_ws = was_ws;
            if c == RegexParser::NON_DECLARATIVE_INTERP_MARK {
                in_non_declarative_interp = !in_non_declarative_interp;
                if in_non_declarative_interp {
                    interp_span_start = Some(tokens.len());
                } else if let Some(start) = interp_span_start.take()
                    && let Some((quant, frugal, commits)) = try_consume_quantifier(&mut chars)
                {
                    // ADR-0046 Slice 1 fix: a trailing `%`/`%%` separator
                    // (`@arr ** 4 % \.`) must be consumed and attached here
                    // too, same as the main per-atom loop does for a
                    // directly-written quantified atom — this arm
                    // `continue`s straight back to the outer loop without
                    // ever reaching that code, so before this call it
                    // silently dropped the separator (mis-parsed as a stray
                    // `%`). See `consume_repeat_separator`'s doc comment.
                    let SeparatorParse {
                        separator,
                        ws_after_quant,
                    } = self.consume_repeat_separator(&mut chars, &quant, mode, sigspace, ratchet);
                    let mut span_tokens: Vec<RegexToken> = tokens.split_off(start);
                    if span_tokens.len() == 1 {
                        // A single-char interpolated value: quantify that one
                        // token directly instead of wrapping it in a Group,
                        // same as before -- a separator attaches directly to
                        // the token too, mirroring the main per-atom loop's
                        // ordinary (non-interpolated) `<atom>+ % sep` case.
                        let mut token = span_tokens.pop().unwrap();
                        token.quant = quant;
                        token.frugal = frugal;
                        token.ratchet = commits.unwrap_or(token.ratchet);
                        token.separator = separator;
                        tokens.push(token);
                    } else if !span_tokens.is_empty() {
                        tokens.push(RegexToken {
                            atom: RegexAtom::Group(RegexPattern::from_syntax(RegexPatternSyntax {
                                tokens: span_tokens,
                                anchor_start: false,
                                anchor_end: false,
                                ignore_case,
                                ignore_mark,
                                exact_mark: false,
                            })),
                            quant,
                            named_capture: None,
                            hash_capture: None,
                            secondary_named_capture: None,
                            force_list_capture: false,
                            ratchet: commits.unwrap_or(ratchet),
                            frugal,
                            separator,
                            from_runtime_interpolation: true,
                            subrule_call_capture: false,
                            sym_literal_capture: false,
                            keeps_backtracking: false,
                        });
                    }
                    if ws_after_quant {
                        tokens.push(sigspace_ws_token(ratchet));
                    }
                }
                continue;
            }
            // In Raku, unescaped whitespace in regex is insignificant
            if c.is_whitespace() {
                if !sigspace {
                    ws_barriers.push(tokens.len());
                }
                if sigspace {
                    while chars.peek().is_some_and(|next| next.is_whitespace()) {
                        chars.next();
                    }
                    if tokens.is_empty() {
                        if anchor_start {
                            tokens.push(RegexToken {
                                atom: RegexAtom::CharClass(CharClass {
                                    negated: false,
                                    items: vec![ClassItem::Space],
                                }),
                                quant: RegexQuant::ZeroOrMore,
                                named_capture: None,
                                hash_capture: None,
                                secondary_named_capture: None,
                                force_list_capture: false,
                                ratchet,
                                frugal: false,
                                separator: None,
                                from_runtime_interpolation: false,
                                subrule_call_capture: false,
                                sym_literal_capture: false,
                                keeps_backtracking: false,
                            });
                        }
                    } else {
                        if tokens.last().is_some_and(token_is_ws_like) {
                            continue;
                        }
                        let next_is_anchor_end = {
                            let mut lookahead = chars.clone();
                            while lookahead.next_if(|ch| ch.is_whitespace()).is_some() {}
                            lookahead.peek().is_some_and(|ch| *ch == '$')
                                && lookahead.clone().skip(1).all(|ch| ch.is_whitespace())
                        };
                        // Use WsRule atom which implements <.ws> semantics:
                        // requires \s+ between word characters, \s* otherwise.
                        tokens.push(RegexToken {
                            atom: RegexAtom::WsRule,
                            quant: if next_is_anchor_end {
                                RegexQuant::ZeroOrMore
                            } else {
                                RegexQuant::One
                            },
                            named_capture: None,
                            hash_capture: None,
                            secondary_named_capture: None,
                            force_list_capture: false,
                            ratchet,
                            frugal: false,
                            separator: None,
                            from_runtime_interpolation: false,
                            subrule_call_capture: false,
                            sym_literal_capture: false,
                            keeps_backtracking: false,
                        });
                    }
                }
                continue;
            }
            // '#' starts a comment in Raku regex. `#`«...»` / `#`[...]` is a
            // bracket-delimited embedded comment (may sit mid-line with pattern
            // after it); a plain `#` is a line comment (until end of line).
            if c == '#' {
                let mut comment = String::new();
                consume_regex_comment(c, &mut chars, &mut comment);
                continue;
            }
            if c == '^' {
                if chars.peek() == Some(&'^') {
                    // ^^ — start of line anchor (zero-width assertion)
                    chars.next();
                    tokens.push(RegexToken {
                        atom: RegexAtom::StartOfLine,
                        quant: RegexQuant::One,
                        named_capture: None,
                        hash_capture: None,
                        secondary_named_capture: None,
                        force_list_capture: false,
                        ratchet,
                        frugal: false,
                        separator: None,
                        from_runtime_interpolation: false,
                        subrule_call_capture: false,
                        sym_literal_capture: false,
                        keeps_backtracking: false,
                    });
                    continue;
                } else if tokens.is_empty() {
                    anchor_start = true;
                    continue;
                } else {
                    // `^` after another atom: start-of-string assertion.
                    tokens.push(RegexToken {
                        atom: RegexAtom::StartOfString,
                        quant: RegexQuant::One,
                        named_capture: None,
                        hash_capture: None,
                        secondary_named_capture: None,
                        force_list_capture: false,
                        ratchet,
                        frugal: false,
                        separator: None,
                        from_runtime_interpolation: false,
                        subrule_call_capture: false,
                        sym_literal_capture: false,
                        keeps_backtracking: false,
                    });
                    continue;
                }
            }
            if c == '$' && chars.peek() == Some(&'$') {
                // $$ — end of line anchor (zero-width assertion)
                chars.next();
                tokens.push(RegexToken {
                    atom: RegexAtom::EndOfLine,
                    quant: RegexQuant::One,
                    named_capture: None,
                    hash_capture: None,
                    secondary_named_capture: None,
                    force_list_capture: false,
                    ratchet,
                    frugal: false,
                    separator: None,
                    from_runtime_interpolation: false,
                    subrule_call_capture: false,
                    sym_literal_capture: false,
                    keeps_backtracking: false,
                });
                continue;
            }
            if c == '$' && chars.clone().all(|ch| ch.is_whitespace()) {
                anchor_end = true;
                break;
            }
            // A backreference (`$0`, `$<name>`) parsed below; it skips the other
            // `$`-led forms and goes straight to the common atom path, which
            // reads its quantifier.
            let mut backref_atom: Option<RegexAtom> = None;
            // Set when `backref_atom` is an aliased `$var` lowered to a call
            // of its value (`regex_alias_var_call`): the alias renames it.
            let mut alias_var_call = false;
            // $0, $1, ... — either a numbered scalar capture alias (`$0=(...)`)
            // or a backreference to a positional capture group (`$0`).
            // The digits may be any decimal script's: `$٠` is `$0`, as in rakudo.
            if c == '$'
                && chars.peek().is_some_and(|ch| {
                    crate::ucd::numeric::unicode_decimal_digit_ascii(*ch).is_some()
                })
            {
                let mut digits = String::new();
                while let Some(digit) = chars
                    .peek()
                    .and_then(|ch| crate::ucd::numeric::unicode_decimal_digit_ascii(*ch))
                {
                    chars.next();
                    digits.push(digit);
                }
                // A trailing `=` (after optional whitespace) makes this a numbered
                // capture alias: `$N=<atom>` stores the atom's capture at index N
                // and continues auto-numbering from N+1. It travels as an
                // all-digit capture name; the outermost parse numbers the whole
                // capture level around it statically
                // (`regex_parse_numbering`), and a finished level moves the
                // digit-named captures into its positional axis.
                let mut lookahead = chars.clone();
                while lookahead.peek().is_some_and(|ch| ch.is_whitespace()) {
                    lookahead.next();
                }
                if lookahead.peek() == Some(&'=') {
                    chars = lookahead;
                    chars.next(); // consume '='
                    while chars.peek().is_some_and(|ch| ch.is_whitespace()) {
                        chars.next();
                    }
                    pending_named_capture = Some(digits);
                    continue;
                }
                if let Ok(idx) = digits.parse::<usize>() {
                    crate::regex_syntax::parse_state::note_regex_backref_lowered();
                    // Matched by the common atom path below, so a quantifier
                    // after it (`$0*`, `$0 ** 2`, `$0+ % ','`) applies to it.
                    backref_atom = Some(RegexAtom::Backref(idx));
                }
            }
            if backref_atom.is_none() && c == '$' && chars.peek() == Some(&'<') {
                chars.next();
                let mut capture_name = String::new();
                for ch in chars.by_ref() {
                    if ch == '>' {
                        break;
                    }
                    capture_name.push(ch);
                }
                if !capture_name.is_empty() {
                    while chars.peek().is_some_and(|ch| ch.is_whitespace()) {
                        chars.next();
                    }
                    if chars.peek() == Some(&'=') {
                        chars.next();
                        while chars.peek().is_some_and(|ch| ch.is_whitespace()) {
                            chars.next();
                        }
                        pending_named_capture = Some(capture_name);
                        continue;
                    }
                }
                // $<name> without `=` is a backreference to a named capture
                crate::regex_syntax::parse_state::note_regex_backref_lowered();
                backref_atom = Some(RegexAtom::NamedBackref(capture_name));
            }
            'pre_atom: {
                if backref_atom.is_some() {
                    break 'pre_atom;
                }
                // Bare `$name` interpolating an in-regex `:my $name …` lexical: a
                // match-time interpolation of that variable's string value as a
                // literal (Raku semantics). Pre-substitution from `env`
                // (`interpolate_bound_regex_scalars`) can't do this — the value is
                // only set while matching (often by a code block), so it is read from
                // `caps.regex_vars` at match time via the `VarInterp` atom. Only fires
                // for names this pattern declared with `:my`/`:let` (tracked above);
                // outer-scope `$var` still goes through pre-substitution.
                if mode == RegexParseMode::Match && c == '$' && {
                    let mut look = chars.clone();
                    let first = look.next();
                    first.is_some_and(|ch| ch.is_alphabetic() || ch == '_')
                        || (matches!(first, Some('*' | '^'))
                            && look.next().is_some_and(|n| n.is_alphabetic() || n == '_'))
                } {
                    let mut probe = chars.clone();
                    let mut var_name = String::new();
                    // `$*dyn`, `$^a`: the twigil is part of the name.
                    if let Some(&twigil @ ('*' | '^')) = probe.peek() {
                        var_name.push(twigil);
                        probe.next();
                    }
                    while let Some(&ch) = probe.peek() {
                        let kebab = ch == '-' && {
                            let mut after = probe.clone();
                            after.next();
                            after.peek().is_some_and(|n| n.is_alphabetic() || *n == '_')
                        };
                        // `$Pkg::v`: a package-qualified scalar.
                        let qualified = ch == ':' && {
                            let mut after = probe.clone();
                            after.next();
                            after.next() == Some(':')
                                && after.peek().is_some_and(|n| n.is_alphabetic() || *n == '_')
                        };
                        if qualified {
                            var_name.push_str("::");
                            probe.next();
                            probe.next();
                        } else if ch.is_alphanumeric() || ch == '_' || kebab {
                            var_name.push(ch);
                            probe.next();
                        } else {
                            break;
                        }
                    }
                    // A dynamic variable is read where the atom matches, whichever
                    // rule or block bound it: its value is not the one visible now.
                    if declared_regex_vars.contains(&var_name) || var_name.starts_with('*') {
                        chars = probe;
                        // Under a sigil alias (`$<a>=$var`) the alias names the
                        // interpolated pattern's own Match, as rakudo's
                        // `subrule_alias` renames the interpolation node: a
                        // call of the variable's value. An in-regex `:my`
                        // keeps its value in the match's `regex_vars`, which
                        // a call does not read, so it stays a `VarInterp`.
                        if pending_named_capture.is_some()
                            && !pending_named_capture_is_angle_alias
                            && !crate::regex_syntax::parse_state::is_enclosing_regex_my_var(
                                &var_name,
                            )
                        {
                            alias_var_call = true;
                            backref_atom = Some(RegexAtom::Named(
                                crate::regex_named_lookup::interp_call_text(
                                    &var_name,
                                    crate::regex_named_lookup::InterpCallCase {
                                        ignore_case,
                                        ignore_mark,
                                    },
                                )
                                .into(),
                            ));
                            break 'pre_atom;
                        }
                        // Through the common atom tail, so a quantifier
                        // (`$q+`, `$r ** 2`) applies to the interpolation.
                        backref_atom = Some(RegexAtom::VarInterp(var_name));
                        break 'pre_atom;
                    }
                }
                // `@<name>=(...)` — array capture alias. Behaves like the scalar
                // `$<name>=` alias (routes the following atom's capture to `name`),
                // but the `@` sigil is the list-context form: applied to a capturing
                // group (`@<foo>=(.(.))+`) it yields a List of the group's Matches,
                // one per iteration. This is recognized only when a trailing `=`
                // follows `<name>`; a bare `@var` is array interpolation (handled
                // below / during interpolation).
                if c == '@' && chars.peek() == Some(&'<') {
                    let mut probe = chars.clone();
                    probe.next(); // consume '<'
                    let mut capture_name = String::new();
                    let mut closed = false;
                    for ch in probe.by_ref() {
                        if ch == '>' {
                            closed = true;
                            break;
                        }
                        capture_name.push(ch);
                    }
                    if closed && !capture_name.is_empty() {
                        while probe.peek().is_some_and(|ch| ch.is_whitespace()) {
                            probe.next();
                        }
                        if probe.peek() == Some(&'=') {
                            probe.next(); // consume '='
                            while probe.peek().is_some_and(|ch| ch.is_whitespace()) {
                                probe.next();
                            }
                            chars = probe;
                            pending_named_capture = Some(capture_name);
                            pending_named_capture_is_array = true;
                            continue 'atoms;
                        }
                    }
                    // Not an alias — fall through to generic `@` handling below.
                }
                // A bare `$` end-of-string anchor is not an interpolation, so Match
                // mode's interpolation pass never substitutes it and it reaches the
                // parser here (`$$`, `$0`, `$<name>` and a trailing `$` were handled
                // above). Give it the same EndOfLine treatment the Validate branch
                // below does; without this it fell through to a literal `$`, so a `$`
                // followed by any further atom (`… $ { code }`, `… $ <?{…}>`) demanded
                // a literal `$` in the input and never matched (YAMLish `Schema::Core`
                // `token plain { ^ .* $ { make … } }`; t/regex-end-anchor-then-atom.t).
                if mode == RegexParseMode::Match && c == '$' {
                    let next = chars.peek().copied();
                    // `${` is Perl 5 syntax, not a Raku variable: `$` glued to a
                    // code block is the anchor followed by the block (#21408).
                    let is_interp = dollar_starts_variable(&chars);
                    if !is_interp {
                        if matches!(next, Some('*' | '+' | '?')) {
                            PENDING_REGEX_ERROR
                                .with(|e| *e.borrow_mut() = Some(make_non_quantifiable_error()));
                            return None;
                        }
                        tokens.push(RegexToken {
                            atom: RegexAtom::EndOfString,
                            quant: RegexQuant::One,
                            named_capture: None,
                            hash_capture: None,
                            secondary_named_capture: None,
                            force_list_capture: false,
                            ratchet,
                            frugal: false,
                            separator: None,
                            from_runtime_interpolation: false,
                            subrule_call_capture: false,
                            sym_literal_capture: false,
                            keeps_backtracking: false,
                        });
                        continue 'atoms;
                    }
                    // A surviving `$`-interpolation falls through to the existing
                    // literal handling below (unchanged prior behavior).
                }
                // Validate mode handling of `$` / `@` that was NOT recognized as an
                // anchor (`$$`, trailing `$`) or backreference (`$0`, `$<name>`)
                // above. In `Match` mode interpolation already substituted these, so
                // they only reach here at parse time.
                if mode == RegexParseMode::Validate && (c == '$' || c == '@') {
                    let next = chars.peek().copied();
                    let placeholder = |toks: &mut Vec<RegexToken>| {
                        toks.push(RegexToken {
                            atom: RegexAtom::ZeroWidth,
                            quant: RegexQuant::One,
                            named_capture: None,
                            hash_capture: None,
                            secondary_named_capture: None,
                            force_list_capture: false,
                            ratchet,
                            frugal: false,
                            separator: None,
                            from_runtime_interpolation: false,
                            subrule_call_capture: false,
                            sym_literal_capture: false,
                            keeps_backtracking: false,
                        });
                    };
                    // `$!attr` / `@!attr` — interpolating an attribute into a
                    // regex is prohibited (rakudo: X::Attribute::Regex, since a
                    // regex is a method on the Cursor, not on the class).
                    if next == Some('!') {
                        let suffix: Vec<char> = chars
                            .clone()
                            .skip(1)
                            .take_while(|ch| ch.is_alphanumeric() || *ch == '_' || *ch == '-')
                            .collect();
                        let mut candidate = Vec::with_capacity(suffix.len() + 2);
                        candidate.push(c);
                        candidate.push('!');
                        candidate.extend(suffix);
                        if let Some(symbol) =
                            crate::regex_source_scan::regex_attribute_symbol(&candidate, 0)
                        {
                            PENDING_REGEX_ERROR.with(|e| {
                                *e.borrow_mut() = Some(make_attribute_regex_error(&symbol));
                            });
                            return None;
                        }
                    }
                    if c == '$' {
                        // `$` followed by a variable-introducing char is interpolation
                        // (`$name`, `$(...)`, `$*dyn`, `$.attr`, ...; not `${`, #21408). `$$`,
                        // `$<name>`, `$0`, and trailing `$` were handled above; what
                        // remains that is NOT interpolation is the end-of-string anchor.
                        if dollar_starts_variable(&chars) {
                            skip_opaque_var_ref(&mut chars);
                            placeholder(&mut tokens);
                            continue 'atoms;
                        }
                        // Bare `$` end-of-string anchor; quantifying it is NonQuantifiable.
                        if matches!(next, Some('*' | '+' | '?')) {
                            PENDING_REGEX_ERROR
                                .with(|e| *e.borrow_mut() = Some(make_non_quantifiable_error()));
                            return None;
                        }
                        tokens.push(RegexToken {
                            atom: RegexAtom::EndOfString,
                            quant: RegexQuant::One,
                            named_capture: None,
                            hash_capture: None,
                            secondary_named_capture: None,
                            force_list_capture: false,
                            ratchet,
                            frugal: false,
                            separator: None,
                            from_runtime_interpolation: false,
                            subrule_call_capture: false,
                            sym_literal_capture: false,
                            keeps_backtracking: false,
                        });
                        continue 'atoms;
                    }
                    // An `@` that starts no variable (`/a @ b/`) is no metacharacter.
                    if next.is_none_or(|ch| ch.is_whitespace() || matches!(ch, ')' | ']')) {
                        PENDING_REGEX_ERROR.with(|e| {
                            *e.borrow_mut() = Some(make_unrecognized_metachar_error('@'));
                        });
                        return None;
                    }
                    // `@...` is always an array interpolation (e.g. `@var`, `@$aref`,
                    // `@var[0]`). Consume the reference opaquely and leave any trailing
                    // construct (like `[0]` / `$aref`) for subsequent iterations.
                    skip_opaque_var_ref(&mut chars);
                    placeholder(&mut tokens);
                    continue 'atoms;
                }
                // Handle %<name>= and %ident= hash aliasing in regex
                if c == '%' {
                    if chars.peek() == Some(&'<') {
                        chars.next();
                        let mut hash_name = String::new();
                        for ch in chars.by_ref() {
                            if ch == '>' {
                                break;
                            }
                            hash_name.push(ch);
                        }
                        if !hash_name.is_empty() {
                            while chars.peek().is_some_and(|ch| ch.is_whitespace()) {
                                chars.next();
                            }
                            if chars.peek() == Some(&'=') {
                                chars.next();
                                while chars.peek().is_some_and(|ch| ch.is_whitespace()) {
                                    chars.next();
                                }
                                pending_hash_capture = Some(hash_name);
                                continue 'atoms;
                            }
                        }
                        // `%<name>` without `=` is a bare hash variable — reserved.
                        if mode == RegexParseMode::Validate {
                            PENDING_REGEX_ERROR.with(|e| {
                                *e.borrow_mut() =
                                    Some(misplaced_hash_error(tokens.is_empty() && !anchor_start))
                            });
                            return None;
                        }
                        continue 'atoms;
                    } else if chars
                        .peek()
                        .is_some_and(|ch| ch.is_alphabetic() || *ch == '_')
                    {
                        let mut hash_name = String::new();
                        while chars
                            .peek()
                            .is_some_and(|ch| ch.is_alphanumeric() || *ch == '_' || *ch == '-')
                        {
                            hash_name.push(chars.next().unwrap());
                        }
                        if !hash_name.is_empty() {
                            while chars.peek().is_some_and(|ch| ch.is_whitespace()) {
                                chars.next();
                            }
                            if chars.peek() == Some(&'=') {
                                chars.next();
                                while chars.peek().is_some_and(|ch| ch.is_whitespace()) {
                                    chars.next();
                                }
                                pending_hash_capture = Some(hash_name);
                                continue 'atoms;
                            }
                        }
                        // Bare `%var` (no `=` aliasing) is a reserved hash interpolation.
                        if mode == RegexParseMode::Validate {
                            PENDING_REGEX_ERROR.with(|e| {
                                *e.borrow_mut() =
                                    Some(misplaced_hash_error(tokens.is_empty() && !anchor_start))
                            });
                            return None;
                        }
                        continue 'atoms;
                    } else if mode == RegexParseMode::Validate
                        && tokens.is_empty()
                        && matches!(chars.peek(), Some('$' | ':' | '*'))
                        && !anchor_start
                    {
                        // `%$x` and `%:x` name a hash too.
                        PENDING_REGEX_ERROR
                            .with(|e| *e.borrow_mut() = Some(make_hash_reserved_error()));
                        return None;
                    }
                }
                // Handle :my, :our, :constant, :let, and :temp variable declarations
                // in regex.  The structural parser is also used for nested rule
                // bodies, where match-time dynamic declarations must remain atoms
                // instead of being mistaken for ordinary pattern text.
                if c == ':' {
                    let remaining: String = chars.clone().collect();
                    let declares =
                        match mutsu_syntax::regex_source_scan::regex_declarator(&remaining) {
                            Some("my" | "our" | "constant" | "let") => true,
                            // The matcher runs these two before the pattern is
                            // parsed; a validation meets them here.
                            Some(declarator) => {
                                mode == RegexParseMode::Validate
                                    || (declarator == "temp"
                                        && remaining[declarator.len()..]
                                            .trim_start()
                                            .chars()
                                            .nth(1)
                                            == Some('*'))
                            }
                            None => false,
                        };
                    if declares {
                        // Collect everything up to and including the semicolon
                        let rest: Vec<char> = remaining.chars().collect();
                        let len = crate::regex_code_nested::decl_clause_len(&rest);
                        let mut decl_code = String::new();
                        for (at, ch) in chars.by_ref().enumerate() {
                            match len {
                                Some(len) if at + 1 == len => {
                                    if ch != ';' {
                                        decl_code.push(ch);
                                    }
                                    break;
                                }
                                None if ch == ';' => break,
                                _ => decl_code.push(ch),
                            }
                        }
                        // Record each scalar name this declaration introduces so a
                        // later bare `$name` becomes a match-time interpolation of the
                        // regex-local lexical rather than an outer-scope substitution.
                        for name in scalar_names_in_decl(&decl_code) {
                            crate::regex_syntax::parse_state::declare_enclosing_regex_my_var(&name);
                            declared_regex_vars.insert(name);
                        }
                        crate::regex_syntax::parse_state::note_regex_code_lowered();
                        tokens.push(RegexToken {
                            atom: RegexAtom::VarDecl { code: decl_code },
                            quant: RegexQuant::One,
                            named_capture: pending_named_capture.take(),
                            hash_capture: None,
                            secondary_named_capture: None,
                            force_list_capture: false,
                            ratchet,
                            frugal: false,
                            separator: None,
                            from_runtime_interpolation: false,
                            subrule_call_capture: false,
                            sym_literal_capture: false,
                            keeps_backtracking: false,
                        });
                        continue 'atoms;
                    }
                    // Handle inline scope modifiers: :ratchet, :!ratchet, :r, :!r,
                    // :ignorecase, :!ignorecase, :i, :!i, :sigspace, :!sigspace, :s, :!s,
                    // :ignoremark, :!ignoremark, :m, :!m
                    if let Some(modifier_rest) = RegexParser::try_parse_inline_modifier(
                        &remaining,
                        &mut ratchet,
                        &mut ignore_case,
                        &mut ignore_mark,
                        &mut sigspace,
                    ) {
                        fold_modes.switch_at(tokens.len(), ignore_case, ignore_mark);
                        // Advance chars by the number of characters consumed
                        let consumed = remaining.len() - modifier_rest.len();
                        for _ in 0..consumed {
                            chars.next();
                        }
                        continue 'atoms;
                    }
                    // `:dba('name')` names the group for error messages only;
                    // matching ignores it (#22962).
                    if remaining.starts_with("dba(") {
                        for _ in 0.."dba(".len() {
                            chars.next();
                        }
                        let mut depth = 1u32;
                        for ch in chars.by_ref() {
                            if ch == '(' {
                                depth += 1;
                            } else if ch == ')' {
                                depth -= 1;
                                if depth == 0 {
                                    break;
                                }
                            }
                        }
                        continue 'atoms;
                    }
                    if mode == RegexParseMode::Validate && remaining.starts_with(':') {
                        let control = match remaining.starts_with("::") {
                            true => ":::",
                            false => "::",
                        };
                        PENDING_REGEX_ERROR.with(|e| {
                            *e.borrow_mut() = Some(make_backtrack_control_nyi_error(control))
                        });
                        return None;
                    }
                    // Standalone backtrack control `:` — "commit to the atom just
                    // matched, never backtrack into it" (`token key { <.plainfirst> :
                    // <-[\:\#]>* }`). It is not a modifier and not a `:my` decl: it
                    // ratchets the token already emitted, which is exactly what the
                    // per-token `ratchet` flag means. `::` / `:::` are *different*
                    // controls and are left alone here. With no preceding atom the
                    // construct is an error, which the validator below reports.
                    if chars.peek() != Some(&':')
                        && chars.peek().is_none_or(|ch| {
                            !ch.is_alphanumeric() && !matches!(ch, '_' | '!' | '(')
                        })
                    {
                        // An atom takes one after whitespace, a quantifier has
                        // its `:` right beside it, and the binding of a sigil
                        // alias takes one more: `$<x>=(a)? : b`.
                        let last = tokens
                            .iter()
                            .rposition(|token| !matches!(token.atom, RegexAtom::WsRule));
                        let term = last.map_or(0, |at| at + 1);
                        let alias = sigil_aliased.filter(|(at, _)| *at == term);
                        let wraps = alias.is_some_and(|(_, wraps)| wraps);
                        let loose_controls = match last.map(|at| &tokens[at]) {
                            Some(last) => {
                                let atom = match &last.atom {
                                    RegexAtom::Group(inner) if wraps => &inner.tokens[0],
                                    _ => last,
                                };
                                usize::from(
                                    matches!(atom.quant, RegexQuant::One)
                                        || atom.separator.is_some(),
                                ) + usize::from(alias.is_some())
                            }
                            None => usize::from(anchor_start),
                        };
                        let taken = match controls_taken {
                            (at, taken) if at == term => taken,
                            _ => 0,
                        };
                        let controls = taken < loose_controls;
                        if mode == RegexParseMode::Validate && !controls {
                            let err = if chars.peek().map_or(ends_blank, |ch| ch.is_whitespace()) {
                                make_solitary_backtrack_control_error()
                            } else {
                                make_unrecognized_metachar_error(':')
                            };
                            PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = Some(err));
                            return None;
                        }
                        if controls || !tokens.is_empty() {
                            controls_taken = (term, taken + 1);
                            // The binding of a whole span commits nothing: the
                            // quantifier inside still gives back.
                            let binding = wraps && taken + 1 == loose_controls;
                            if let Some(last) = tokens.last_mut().filter(|_| !binding) {
                                last.ratchet = true;
                                ratchet_transparent_group(&mut last.atom, ignore_case, ignore_mark);
                            }
                            continue 'atoms;
                        }
                    }
                    // Validate mode: the `:my`/inline-modifier forms above were not
                    // matched. Reproduce the validator's remaining `:` checks —
                    // solitary backtrack control and unrecognized modifiers.
                    if mode == RegexParseMode::Validate {
                        let negated = chars.next_if_eq(&'!').is_some();
                        let mut take_while = |wanted: fn(char) -> bool| {
                            let mut taken = String::new();
                            while let Some(ch) = chars.next_if(|ch| wanted(*ch)) {
                                taken.push(ch);
                            }
                            taken
                        };
                        // `:2i`, `:!i`, `:i(1)`; a number needs a name after it.
                        let digits = take_while(|ch| ch.is_ascii_digit());
                        let name = take_while(|ch| ch.is_alphanumeric() || ch == '_');
                        let unknown = if name.is_empty() {
                            (!digits.is_empty()).then_some(digits)
                        } else {
                            (!is_known_regex_adverb(&name)).then_some(name.clone())
                        };
                        if let Some(modifier) = unknown {
                            PENDING_REGEX_ERROR.with(|e| {
                                *e.borrow_mut() = Some(make_unrecognized_modifier_error(&modifier));
                            });
                            return None;
                        }
                        if !name.is_empty() && chars.next_if_eq(&'(').is_some() {
                            // The argument, up to its closing parenthesis.
                            let mut depth = 1u32;
                            for ch in chars.by_ref() {
                                match ch {
                                    '(' => depth += 1,
                                    ')' => depth -= 1,
                                    _ => {}
                                }
                                if depth == 0 {
                                    break;
                                }
                            }
                        }
                        if negated || !name.is_empty() {
                            continue 'atoms;
                        }
                    }
                }
                if matches!(c, '*' | '+' | '?') {
                    // A zero-width anchor (`^^`, `$$`, `$`) followed by whitespace and
                    // then a quantifier takes it (`^^ ** 2 a`), as in rakudo; only an
                    // adjacent quantifier (`^^+`) is NonQuantifiable.
                    if prev_was_ws
                        && matches!(
                            tokens.last().map(|t| (&t.atom, &t.quant)),
                            Some((
                                RegexAtom::StartOfLine
                                    | RegexAtom::EndOfLine
                                    | RegexAtom::EndOfString
                                    | RegexAtom::StartOfString,
                                RegexQuant::One
                            ))
                        )
                    {
                        let rest: String = std::iter::once(c).chain(chars.clone()).collect();
                        let mut probe = rest.chars().peekable();
                        if let Some((quant, frugal, commits)) = try_consume_quantifier(&mut probe) {
                            let consumed = rest.chars().count() - probe.count() - 1;
                            for _ in 0..consumed {
                                chars.next();
                            }
                            if let Some(last) = tokens.last_mut() {
                                last.quant = quant;
                                last.frugal = frugal;
                                last.ratchet = commits.unwrap_or(last.ratchet);
                            }
                            continue 'atoms;
                        }
                    }
                    // A leading `^` pushes no token (it sets `anchor_start`), so the
                    // same whitespace-separated quantifier has no token to attach to
                    // (`^ ** 2 a`, #12039). It repeats a zero-width assertion, so a
                    // minimum of 1 or more is still start-of-string, and a minimum of
                    // 0 (`^ ?`, `^ ** 0..2`) makes the assertion optional.
                    if prev_was_ws && tokens.is_empty() && anchor_start {
                        let rest: String = std::iter::once(c).chain(chars.clone()).collect();
                        let mut probe = rest.chars().peekable();
                        if let Some((quant, _frugal, _commits)) = try_consume_quantifier(&mut probe)
                        {
                            let optional = match quant {
                                RegexQuant::ZeroOrMore
                                | RegexQuant::ZeroOrOne
                                | RegexQuant::Repeat(0, _) => Some(true),
                                RegexQuant::OneOrMore | RegexQuant::Repeat(..) => Some(false),
                                // A runtime count is neither: leave it NonQuantifiable.
                                RegexQuant::One | RegexQuant::RepeatCode(_) => None,
                            };
                            if let Some(optional) = optional {
                                let consumed = rest.chars().count() - probe.count() - 1;
                                for _ in 0..consumed {
                                    chars.next();
                                }
                                if optional {
                                    anchor_start = false;
                                }
                                continue 'atoms;
                            }
                        }
                    }
                }
                // Validate mode: a quantifier metacharacter (`*`, `+`, `?`) reaching
                // atom position usually has nothing valid to quantify — any quantifier
                // that legitimately follows a normal atom is consumed by the quantifier
                // peek below. Reproduces the former validator's solitary/non-quantifiable
                // checks (e.g. `/ * /`, `/ a+ + /`, `/ ^+ /`, `/ ~? /`).
                if mode == RegexParseMode::Validate && matches!(c, '*' | '+' | '?') {
                    // Backreferences and interpolation placeholders are pushed WITHOUT
                    // a quantifier peek (they `continue` immediately), so a quantifier
                    // here is a valid first quantifier on that atom (e.g. `$0*`,
                    // `@var+`). Consume it (and any `**`-range / frugal marker) instead
                    // of treating it as solitary.
                    if matches!(
                        tokens.last().map(|t| &t.atom),
                        Some(RegexAtom::Backref(_))
                            | Some(RegexAtom::NamedBackref(_))
                            | Some(RegexAtom::ZeroWidth)
                    ) {
                        if c == '*' && chars.peek() == Some(&'*') {
                            chars.next();
                            // The greediness: `**!2`, `**:!2`, `** ? 2`.
                            while chars.next_if_eq(&' ').is_some() {}
                            chars.next_if_eq(&':');
                            chars.next_if(|ch| matches!(ch, '?' | '!'));
                            while chars.peek().is_some_and(|ch| {
                                ch.is_ascii_digit() || matches!(ch, '.' | '*' | '^' | '_' | ' ')
                            }) {
                                chars.next();
                            }
                        }
                        if chars.peek() == Some(&'?') {
                            chars.next();
                        }
                        // A repeating quantifier on an interpolation placeholder /
                        // backref may carry a `%` / `%%` separator modifier
                        // (`@oct ** 4 % \.`, `$0+ % ','`). The normal atom path
                        // consumes this below, but placeholders `continue` early, so
                        // consume (and validate) it here too; otherwise the `%` is
                        // mis-parsed as a stray hash sigil and the whole regex fails
                        // to compile. `?` (ZeroOrOne) is non-repeating and takes none.
                        if matches!(c, '*' | '+') {
                            self.consume_placeholder_quantifier_separator(&mut chars, mode)?;
                        }
                        continue 'atoms;
                    }
                    let err = quantifier_context_error(&tokens, anchor_start);
                    PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = Some(err));
                    return None;
                }
            }
            // ADR-0046 Slice 1 (Decision 2 item 3): set when this atom came
            // from `array_var_alternation_atom` (the `<@var>` / `<?@var>` /
            // `<!@var>` forms) or the `<$var>` regex-value reroute below.
            // Unlike `interpolate_regex_scalars`'s text-splice sites, there
            // is no substituted span here to wrap in
            // `NON_DECLARATIVE_INTERP_MARK` -- the atom is built directly --
            // so this flag threads the same provenance to the eventual
            // `RegexToken` push further down, mirroring `in_non_declarative_interp`.
            let mut runtime_value_atom = false;
            // Set when a sigil alias (`$<a>=`) sits on a *negated* subrule
            // assertion (`<!foo>`, `<!before y>`); see the `'<'` arm below.
            let mut aliased_negated_subrule = false;
            // Set when a sigil alias (`$<a>=`) sits on a *subrule call*
            // (`<foo>`, `<.foo>`, `<alpha>`, `<?foo>`), as opposed to a char
            // class or property (`<[a..z]>`, `<:L>`). Rakudo's `subrule_alias`
            // renames the call itself, so a quantifier after it repeats a
            // capturing call and the alias is a List of per-iteration Matches;
            // see `wrap_named_quant` below.
            let mut aliased_subrule_call = alias_var_call;
            let atom = if let Some(atom) = backref_atom {
                atom
            } else {
                match c {
                    '.' => RegexAtom::Any,
                    '$' | '@'
                        if mode == RegexParseMode::Match
                            && chars.peek() == Some(&'(')
                            && code_interp_close(&chars.clone().collect::<Vec<char>>(), 0)
                                .is_some() =>
                    {
                        // `$( code )` / `@( code )`: the interpolation pre-pass
                        // leaves the code in the text; it runs when the atom is
                        // matched, on the running interpreter (#10157).
                        let rest: Vec<char> = chars.clone().collect();
                        let close = code_interp_close(&rest, 0)?;
                        let code: String = rest[1..close].iter().collect();
                        for _ in 0..=close {
                            chars.next();
                        }
                        runtime_value_atom = true;
                        crate::regex_syntax::parse_state::note_regex_code_lowered();
                        RegexAtom::CodeInterp {
                            code: code.into(),
                            list: c == '@',
                            as_regex: false,
                        }
                    }
                    '\\' => {
                        let esc = chars.next()?;
                        match esc {
                            'd' => RegexAtom::CharClass(CharClass {
                                negated: false,
                                items: vec![ClassItem::Digit],
                            }),
                            'D' => RegexAtom::CharClass(CharClass {
                                negated: true,
                                items: vec![ClassItem::Digit],
                            }),
                            'w' => RegexAtom::CharClass(CharClass {
                                negated: false,
                                items: vec![ClassItem::Word],
                            }),
                            'W' => RegexAtom::CharClass(CharClass {
                                negated: true,
                                items: vec![ClassItem::Word],
                            }),
                            's' => RegexAtom::CharClass(CharClass {
                                negated: false,
                                items: vec![ClassItem::Space],
                            }),
                            'S' => RegexAtom::CharClass(CharClass {
                                negated: true,
                                items: vec![ClassItem::Space],
                            }),
                            'h' => RegexAtom::CharClass(CharClass {
                                negated: false,
                                items: vec![ClassItem::HorizSpace],
                            }),
                            'H' => RegexAtom::CharClass(CharClass {
                                negated: true,
                                items: vec![ClassItem::HorizSpace],
                            }),
                            'v' => RegexAtom::CharClass(CharClass {
                                negated: false,
                                items: vec![ClassItem::VertSpace],
                            }),
                            'V' => RegexAtom::CharClass(CharClass {
                                negated: true,
                                items: vec![ClassItem::VertSpace],
                            }),
                            'n' => RegexAtom::Newline,
                            'N' => RegexAtom::NotNewline,
                            't' => RegexAtom::Literal('\t'),
                            'T' => RegexAtom::CharClass(CharClass {
                                negated: true,
                                items: vec![ClassItem::Char('\t')],
                            }),
                            'r' => RegexAtom::Literal('\r'),
                            // Every backslash class letter negates by its upper
                            // case: `\R` is "not a carriage return" (not Perl 5's
                            // any-newline), `\E` "not ESC" (#11444).
                            'R' => RegexAtom::CharClass(CharClass {
                                negated: true,
                                items: vec![ClassItem::Char('\r')],
                            }),
                            // `\0` is NUL (a following digit is a literal:
                            // `/\00/` matches NUL then `0`), as in a char class.
                            '0' => RegexAtom::Literal('\0'),
                            'e' => RegexAtom::Literal('\u{001B}'), // escape (ESC)
                            'E' => RegexAtom::CharClass(CharClass {
                                negated: true,
                                items: vec![ClassItem::Char('\u{001B}')],
                            }),
                            'f' => RegexAtom::Literal('\u{000C}'), // form feed
                            'F' => RegexAtom::CharClass(CharClass {
                                negated: true,
                                items: vec![ClassItem::Char('\u{000C}')],
                            }),
                            'x' => {
                                // \x[HEX] or \xHH hex escape in regex
                                if chars.peek() == Some(&'[') {
                                    // `\x[21,21]`: a comma-separated list is a run
                                    // of codepoints, one atom as a quoted string is.
                                    let Some(codepoints) =
                                        super::regex_parse_escape::bracketed_codepoints(
                                            &mut chars, 16,
                                        )
                                    else {
                                        continue;
                                    };
                                    super::regex_parse_escape::codepoint_escape_atom(
                                        super::regex_parse::regex_single_quote_atom(
                                            codepoints.into_iter().collect(),
                                            ignore_case,
                                        ),
                                        ignore_case,
                                        ignore_mark,
                                    )
                                } else if chars.peek().is_some_and(|c| c.is_ascii_hexdigit()) {
                                    // \x followed by hex digits without brackets
                                    let mut hex = String::new();
                                    while chars.peek().is_some_and(|c| c.is_ascii_hexdigit()) {
                                        hex.push(chars.next().unwrap());
                                    }
                                    if let Some(c) =
                                        u32::from_str_radix(&hex, 16).ok().and_then(char::from_u32)
                                    {
                                        super::regex_parse_escape::codepoint_escape_atom(
                                            RegexAtom::Literal(c),
                                            ignore_case,
                                            ignore_mark,
                                        )
                                    } else {
                                        continue;
                                    }
                                } else {
                                    RegexAtom::Literal('x')
                                }
                            }
                            'o' => {
                                // \o[OCT] or \o### octal escape in regex
                                if chars.peek() == Some(&'[') {
                                    // `\o[41,41]`: a comma-separated list is a run
                                    // of codepoints, one atom as a quoted string is.
                                    let Some(codepoints) =
                                        super::regex_parse_escape::bracketed_codepoints(
                                            &mut chars, 8,
                                        )
                                    else {
                                        continue;
                                    };
                                    super::regex_parse_escape::codepoint_escape_atom(
                                        super::regex_parse::regex_single_quote_atom(
                                            codepoints.into_iter().collect(),
                                            ignore_case,
                                        ),
                                        ignore_case,
                                        ignore_mark,
                                    )
                                } else if chars.peek().is_some_and(|c| ('0'..='7').contains(c)) {
                                    // \o followed by octal digits without brackets
                                    let mut oct = String::new();
                                    while chars.peek().is_some_and(|c| ('0'..='7').contains(c)) {
                                        oct.push(chars.next().unwrap());
                                    }
                                    if let Some(c) =
                                        u32::from_str_radix(&oct, 8).ok().and_then(char::from_u32)
                                    {
                                        super::regex_parse_escape::codepoint_escape_atom(
                                            RegexAtom::Literal(c),
                                            ignore_case,
                                            ignore_mark,
                                        )
                                    } else {
                                        continue;
                                    }
                                } else {
                                    RegexAtom::Literal('o')
                                }
                            }
                            'O' => {
                                // \O[OCT] or \O### matches any char NOT the given octal char
                                if chars.peek() == Some(&'[') {
                                    chars.next(); // skip '['
                                    let mut oct = String::new();
                                    while let Some(&ch) = chars.peek() {
                                        if ch == ']' {
                                            chars.next();
                                            break;
                                        }
                                        oct.push(ch);
                                        chars.next();
                                    }
                                    if let Some(c) =
                                        u32::from_str_radix(&oct, 8).ok().and_then(char::from_u32)
                                    {
                                        super::regex_parse_escape::codepoint_escape_atom(
                                            RegexAtom::CharClass(CharClass {
                                                negated: true,
                                                items: vec![ClassItem::Char(c)],
                                            }),
                                            ignore_case,
                                            ignore_mark,
                                        )
                                    } else {
                                        continue;
                                    }
                                } else if chars.peek().is_some_and(|c| ('0'..='7').contains(c)) {
                                    let mut oct = String::new();
                                    while chars.peek().is_some_and(|c| ('0'..='7').contains(c)) {
                                        oct.push(chars.next().unwrap());
                                    }
                                    if let Some(c) =
                                        u32::from_str_radix(&oct, 8).ok().and_then(char::from_u32)
                                    {
                                        super::regex_parse_escape::codepoint_escape_atom(
                                            RegexAtom::CharClass(CharClass {
                                                negated: true,
                                                items: vec![ClassItem::Char(c)],
                                            }),
                                            ignore_case,
                                            ignore_mark,
                                        )
                                    } else {
                                        continue;
                                    }
                                } else {
                                    RegexAtom::Literal('O')
                                }
                            }
                            'c' => {
                                // \c[NAME] or \c[NAME1, NAME2] named character escape in regex
                                if chars.peek() == Some(&'[') {
                                    chars.next(); // skip '['
                                    let mut name = String::new();
                                    while let Some(&ch) = chars.peek() {
                                        if ch == ']' {
                                            chars.next();
                                            break;
                                        }
                                        name.push(ch);
                                        chars.next();
                                    }
                                    // Handle comma-separated names
                                    let parts: Vec<&str> =
                                        name.split(',').map(|s| s.trim()).collect();
                                    let mut resolved: Vec<char> = Vec::new();
                                    for part in &parts {
                                        if let Some(c) = Self::class_c_name_char(part) {
                                            resolved.push(c);
                                        }
                                    }
                                    if resolved.is_empty() {
                                        continue;
                                    }
                                    // A comma-separated list is a run of
                                    // codepoints, one atom as `\x[…]` is.
                                    super::regex_parse_escape::codepoint_escape_atom(
                                        super::regex_parse::regex_single_quote_atom(
                                            resolved.into_iter().collect(),
                                            ignore_case,
                                        ),
                                        ignore_case,
                                        ignore_mark,
                                    )
                                } else if chars.peek().is_some_and(char::is_ascii_digit) {
                                    // `\c65`: a decimal codepoint without brackets.
                                    let mut digits = String::new();
                                    while let Some(digit) = chars.next_if(char::is_ascii_digit) {
                                        digits.push(digit);
                                    }
                                    let Some(c) = Self::class_c_name_char(&digits) else {
                                        continue;
                                    };
                                    super::regex_parse_escape::codepoint_escape_atom(
                                        RegexAtom::Literal(c),
                                        ignore_case,
                                        ignore_mark,
                                    )
                                } else {
                                    RegexAtom::Literal('c')
                                }
                            }
                            'C' => {
                                // \C[NAME] matches any char that is NOT the named char
                                if chars.peek() == Some(&'[') {
                                    chars.next();
                                    let mut name = String::new();
                                    while let Some(&ch) = chars.peek() {
                                        if ch == ']' {
                                            chars.next();
                                            break;
                                        }
                                        name.push(ch);
                                        chars.next();
                                    }
                                    if let Some(c) = Self::class_c_name_char(name.trim()) {
                                        super::regex_parse_escape::codepoint_escape_atom(
                                            RegexAtom::CharClass(CharClass {
                                                negated: true,
                                                items: vec![ClassItem::Char(c)],
                                            }),
                                            ignore_case,
                                            ignore_mark,
                                        )
                                    } else {
                                        continue;
                                    }
                                } else if chars.peek().is_some_and(char::is_ascii_digit) {
                                    // `\C65`: a decimal codepoint without brackets.
                                    let mut digits = String::new();
                                    while let Some(digit) = chars.next_if(char::is_ascii_digit) {
                                        digits.push(digit);
                                    }
                                    let Some(c) = Self::class_c_name_char(&digits) else {
                                        continue;
                                    };
                                    super::regex_parse_escape::codepoint_escape_atom(
                                        RegexAtom::CharClass(CharClass {
                                            negated: true,
                                            items: vec![ClassItem::Char(c)],
                                        }),
                                        ignore_case,
                                        ignore_mark,
                                    )
                                } else {
                                    RegexAtom::Literal('C')
                                }
                            }
                            'X' => {
                                // \X[HEX] or \XHH matches any char that is NOT the given hex char
                                if chars.peek() == Some(&'[') {
                                    chars.next();
                                    let mut hex = String::new();
                                    while let Some(&ch) = chars.peek() {
                                        if ch == ']' {
                                            chars.next();
                                            break;
                                        }
                                        hex.push(ch);
                                        chars.next();
                                    }
                                    if let Some(c) =
                                        u32::from_str_radix(&hex, 16).ok().and_then(char::from_u32)
                                    {
                                        super::regex_parse_escape::codepoint_escape_atom(
                                            RegexAtom::CharClass(CharClass {
                                                negated: true,
                                                items: vec![ClassItem::Char(c)],
                                            }),
                                            ignore_case,
                                            ignore_mark,
                                        )
                                    } else {
                                        continue;
                                    }
                                } else if chars.peek().is_some_and(|c| c.is_ascii_hexdigit()) {
                                    let mut hex = String::new();
                                    while chars.peek().is_some_and(|c| c.is_ascii_hexdigit()) {
                                        hex.push(chars.next().unwrap());
                                    }
                                    if let Some(c) =
                                        u32::from_str_radix(&hex, 16).ok().and_then(char::from_u32)
                                    {
                                        super::regex_parse_escape::codepoint_escape_atom(
                                            RegexAtom::CharClass(CharClass {
                                                negated: true,
                                                items: vec![ClassItem::Char(c)],
                                            }),
                                            ignore_case,
                                            ignore_mark,
                                        )
                                    } else {
                                        continue;
                                    }
                                } else {
                                    RegexAtom::Literal('X')
                                }
                            }
                            'Q' => {
                                // Perl 5's `\Q…\E` quotemeta — X::Obsolete, as rakudo
                                // reports it.
                                PENDING_REGEX_ERROR.with(|e| {
                                    *e.borrow_mut() = Some(RuntimeError::obsolete(
                                        "\\Q as quotemeta",
                                        "quotes or literal variable match",
                                    ));
                                });
                                return None;
                            }
                            'b' => {
                                // Bare \b is obsolete Perl 5 syntax — reject with X::Obsolete
                                PENDING_REGEX_ERROR.with(|e| {
                                    *e.borrow_mut() = Some(RuntimeError::obsolete(
                                        "\\b",
                                        "<|w> for word boundary (or « and » for left/right \
                                         boundaries). If you meant the backspace character, quote \
                                         it (\"\\b\") or use it as inside a character class (<[\\b]>)",
                                    ));
                                });
                                return None;
                            }
                            'B' => {
                                // Bare \B is obsolete Perl 5 syntax — reject with X::Obsolete
                                PENDING_REGEX_ERROR.with(|e| {
                                    *e.borrow_mut() = Some(RuntimeError::obsolete(
                                        "\\B",
                                        "<!|w> for negated word boundary. If you meant a negated \
                                         backspace character, use it in a negated character class \
                                         (<-[\\b]>).",
                                    ));
                                });
                                return None;
                            }
                            // Obsolete Perl 5 anchors — reject at parse time (Validate).
                            'A' if mode == RegexParseMode::Validate => {
                                PENDING_REGEX_ERROR.with(|e| {
                                    *e.borrow_mut() = Some(RuntimeError::obsolete(
                                        "\\A as beginning-of-string matcher",
                                        "^",
                                    ));
                                });
                                return None;
                            }
                            'Z' if mode == RegexParseMode::Validate => {
                                PENDING_REGEX_ERROR.with(|e| {
                                    *e.borrow_mut() = Some(RuntimeError::obsolete(
                                        "\\Z as end-of-string matcher",
                                        "\\n?$",
                                    ));
                                });
                                return None;
                            }
                            'z' if mode == RegexParseMode::Validate => {
                                PENDING_REGEX_ERROR.with(|e| {
                                    *e.borrow_mut() = Some(RuntimeError::obsolete(
                                        "\\z as end-of-string matcher",
                                        "$",
                                    ));
                                });
                                return None;
                            }
                            // `\ ` (backslash + whitespace) is an "unspace", a main-slang
                            // construct not allowed in a regex -> X::Syntax::Regex::Unspace.
                            ws if ws.is_whitespace() => {
                                if mode == RegexParseMode::Validate {
                                    PENDING_REGEX_ERROR
                                        .with(|e| *e.borrow_mut() = Some(make_unspace_error(ws)));
                                    return None;
                                }
                                RegexAtom::Literal(ws)
                            }
                            other => {
                                // Validate mode: an unknown *alphabetic* backslash escape
                                // is invalid metasyntax (e.g. `\a`, `\q`). Non-alphabetic
                                // escapes are always valid (escaping a metacharacter).
                                if mode == RegexParseMode::Validate && other.is_ascii_alphabetic() {
                                    PENDING_REGEX_ERROR.with(|e| {
                                        *e.borrow_mut() =
                                            Some(make_backslash_unrecognized_error(other));
                                    });
                                    return None;
                                }
                                RegexAtom::Literal(other)
                            }
                        }
                    }
                    '\'' | '\u{2018}' | '\u{201A}' | '\u{2019}' | '\u{FF62}' => {
                        // Quoted literal string in Raku regex: 'foo-bar' matches literally
                        // In single-quoted regex strings, \\ matches a literal backslash
                        // and \' matches a literal single quote. A corner-bracket
                        // `｢...｣` is the raw form (Q): it has no escapes at all, so
                        // `｢\\｣` matches two backslashes.
                        let raw = c == '\u{FF62}';
                        let mut literal = String::new();
                        loop {
                            match chars.next() {
                                Some('\\') if !raw => match chars.peek() {
                                    Some(&next_ch)
                                        if next_ch == '\\'
                                            || regex_single_quote_closes(c, next_ch) =>
                                    {
                                        literal.push(next_ch);
                                        chars.next();
                                    }
                                    _ => literal.push('\\'),
                                },
                                Some(ch) if regex_single_quote_closes(c, ch) => break,
                                Some(ch) => literal.push(ch),
                                None => break,
                            }
                        }
                        regex_single_quote_atom(literal, ignore_case)
                    }
                    '"' | '\u{201C}' | '\u{201E}' | '\u{201D}'
                        if mode == RegexParseMode::Match
                            && crate::regex_syntax::qq_scan::regex_qq_interp_body(c, &chars)
                                .is_some() =>
                    {
                        // A `"..."` atom whose qq thunk result was not spliced in
                        // (`splice_regex_qq_thunk_result`): read it at match time.
                        let (body, span) =
                            crate::regex_syntax::qq_scan::regex_qq_interp_body(c, &chars)?;
                        for _ in 0..span {
                            chars.next();
                        }
                        runtime_value_atom = true;
                        self.rt()?.regex_qq_interp_atom(c, &body, ignore_case)?
                    }
                    '"' | '\u{201C}' | '\u{201E}' | '\u{201D}' => {
                        // Double-quoted literal string in Raku regex: "foo" matches literally
                        // Interpolation was done before this parse: by the
                        // pre-pass for a bare `$name`, or by splicing a compiled qq
                        // thunk's result (`crate::regex_qq_atoms`); the arm above
                        // takes an atom whose result is read at match time.
                        let close = match c {
                            '"' => '"',
                            '\u{201C}' | '\u{201E}' | '\u{201D}' => '\u{201D}',
                            _ => unreachable!(),
                        };
                        let mut literal = String::new();
                        let mut saw_interp_mark = false;
                        // Literal runs, each followed by an embedded `$( code )`
                        // the pre-pass left for match time (#10157).
                        let mut code_segments: Vec<(String, String)> = Vec::new();
                        loop {
                            match chars.next() {
                                Some('$')
                                    if mode == RegexParseMode::Match
                                        && chars.peek() == Some(&'(')
                                        && let Some(close_at) = code_interp_close(
                                            &chars.clone().collect::<Vec<char>>(),
                                            0,
                                        ) =>
                                {
                                    let code: String =
                                        chars.by_ref().take(close_at + 1).skip(1).collect();
                                    let code = code[..code.len() - 1].to_string();
                                    code_segments.push((std::mem::take(&mut literal), code));
                                }
                                // `"$0"`, `"$/"`, `"$<a>"`: inside the pattern these
                                // name the regex's own `$/`, which is still Nil while
                                // it matches (rakudo: `'abxab' ~~ /(ab)x"$0"/` is
                                // `abx`, with a "Use of Nil in string context"
                                // warning). Read it at match time as that Nil, so
                                // the atom contributes the empty string and warns.
                                Some('$')
                                    if mode == RegexParseMode::Match
                                        && chars.peek().is_some_and(|ch| {
                                            ch.is_ascii_digit() || matches!(ch, '/' | '<')
                                        }) =>
                                {
                                    match chars.next() {
                                        Some('<') => {
                                            for ch in chars.by_ref() {
                                                if ch == '>' {
                                                    break;
                                                }
                                            }
                                        }
                                        Some(d) if d.is_ascii_digit() => {
                                            while chars.peek().is_some_and(char::is_ascii_digit) {
                                                chars.next();
                                            }
                                        }
                                        _ => {}
                                    }
                                    code_segments.push((
                                        std::mem::take(&mut literal),
                                        "Nil.Str".to_string(),
                                    ));
                                }
                                Some('\\') => {
                                    match chars.next() {
                                        Some('n') => literal.push('\n'),
                                        Some('t') => literal.push('\t'),
                                        Some('r') => literal.push('\r'),
                                        Some('f') => literal.push('\u{000C}'),
                                        Some('b') => literal.push('\u{0008}'), // backspace
                                        Some('a') => literal.push('\u{0007}'), // bell
                                        Some('e') => literal.push('\u{001B}'), // escape (ESC)
                                        Some('0') => literal.push('\0'),
                                        Some('c') | Some('C') => {
                                            // \c[NAME] or \c[NAME1, NAME2] inside double-quoted regex string
                                            if chars.peek() == Some(&'[') {
                                                chars.next(); // skip '['
                                                let mut name = String::new();
                                                while let Some(&ch) = chars.peek() {
                                                    if ch == ']' {
                                                        chars.next();
                                                        break;
                                                    }
                                                    name.push(ch);
                                                    chars.next();
                                                }
                                                let parts: Vec<&str> =
                                                    name.split(',').map(|s| s.trim()).collect();
                                                for part in &parts {
                                                    if let Some(resolved_char) =
                                                        Self::class_c_name_char(part)
                                                    {
                                                        literal.push(resolved_char);
                                                    }
                                                }
                                            } else {
                                                literal.push('c');
                                            }
                                        }
                                        Some('x') => {
                                            // \x[HEX] or bracketless \xHH inside a double-quoted
                                            // regex string (e.g. `token SP { "\x20" }`).
                                            if chars.peek() == Some(&'[') {
                                                chars.next(); // skip '['
                                                let mut hex = String::new();
                                                while let Some(&ch) = chars.peek() {
                                                    if ch == ']' {
                                                        chars.next();
                                                        break;
                                                    }
                                                    hex.push(ch);
                                                    chars.next();
                                                }
                                                if let Ok(cp) = u32::from_str_radix(hex.trim(), 16)
                                                    && let Some(ch) = char::from_u32(cp)
                                                {
                                                    literal.push(ch);
                                                }
                                            } else if chars
                                                .peek()
                                                .is_some_and(|c| c.is_ascii_hexdigit())
                                            {
                                                let mut hex = String::new();
                                                while chars
                                                    .peek()
                                                    .is_some_and(|c| c.is_ascii_hexdigit())
                                                {
                                                    hex.push(chars.next().unwrap());
                                                }
                                                if let Ok(cp) = u32::from_str_radix(&hex, 16)
                                                    && let Some(ch) = char::from_u32(cp)
                                                {
                                                    literal.push(ch);
                                                }
                                            } else {
                                                literal.push('x');
                                            }
                                        }
                                        Some(other) => literal.push(other),
                                        None => break,
                                    }
                                }
                                // `„a“` may close with `“` too (#22962).
                                Some(ch)
                                    if ch == close || (c == '\u{201E}' && ch == '\u{201C}') =>
                                {
                                    break;
                                }
                                // A runtime-interpolated span: the whole literal
                                // becomes one non-declarative atom (ADR-0022 §5).
                                Some(RegexParser::NON_DECLARATIVE_INTERP_MARK) => {
                                    saw_interp_mark = true
                                }
                                Some(ch) => literal.push(ch),
                                None => break,
                            }
                        }
                        if saw_interp_mark {
                            runtime_value_atom = true;
                        }
                        if code_segments.is_empty() {
                            regex_single_quote_atom(literal, ignore_case)
                        } else {
                            runtime_value_atom = true;
                            dq_code_interp_atom(code_segments, literal, ignore_case)
                        }
                    }
                    '\u{00AB}' => {
                        // « — left word boundary
                        RegexAtom::LeftWordBoundary
                    }
                    '\u{00BB}' => {
                        // » — right word boundary
                        RegexAtom::RightWordBoundary
                    }
                    '<' if chars.peek() == Some(&'<') => {
                        // << — left word boundary
                        chars.next();
                        RegexAtom::LeftWordBoundary
                    }
                    '>' if chars.peek() == Some(&'>') => {
                        // >> — right word boundary
                        chars.next();
                        RegexAtom::RightWordBoundary
                    }
                    '<' => {
                        // `<.[b]>`, `<.:Lu>`, `<.+:N>`: a leading `.` before a
                        // character-class form is the implicit positive half
                        // of the class (rakudo gives the same tree as without
                        // it), not a non-capturing subrule call.
                        if chars.peek() == Some(&'.') && {
                            let mut la = chars.clone();
                            la.next();
                            match la.next() {
                                Some('[' | '+' | '-') => true,
                                Some(':') => la.next() != Some(':'),
                                _ => false,
                            }
                        } {
                            chars.next();
                        }
                        if chars.peek() == Some(&'(') {
                            chars.next();
                            RegexAtom::CaptureStartMarker
                        } else {
                            // `<x=?before a>`, `<x=?{ 1 }>`, `<x=y=alpha>`: an alias
                            // over an assertion that is no plain call is the sigil
                            // alias `$<x>=<…>` (rakudo builds the same tree, #22962).
                            if pending_named_capture.is_none()
                                && let Some(alias_len) = angle_alias_over_assertion(&chars)
                            {
                                let alias: String = chars.by_ref().take(alias_len).collect();
                                chars.next(); // '='
                                pending_named_capture = Some(alias);
                            }
                            // A sigil alias on a `<?name …>` / `<!name …>` *subrule*
                            // assertion (`$<a>=<?foo>`, `$<a>=<?before x>`,
                            // `$<a>=<!foo>`) does not keep the assertion's zero
                            // width: Rakudo's `metachar:sym<var>` action runs
                            // `subrule_alias` on any subrule-typed atom, which renames
                            // it `a=foo` and resets its subtype to `capture`,
                            // overwriting the `zerowidth` the `?`/`!` prefix set. So
                            // `$<a>=<?foo>` is exactly `$<a>=<foo>` (it consumes and
                            // captures both `a` and `foo`), and `$<a>=<?before x>` is
                            // `$<a>=<before x>` (`before` is itself zero-width, so both
                            // keys hold an empty match). Drop the `?` and parse the
                            // capturing call. A negated one keeps its `negate` flag but
                            // is now a capturing call: when the subrule fails, the
                            // cursor moves to the failed match's (negative) position,
                            // so the match can never succeed -- see the atom override
                            // below. Non-subrule assertions (`<?[x]>`, `<?{…}>`,
                            // `<?:L>`, `<?@a>`) become an ordinary subcapture and stay
                            // zero-width, so they are left alone.
                            if pending_named_capture.is_some()
                                && !pending_named_capture_is_angle_alias
                                && let Some(&polarity @ ('?' | '!')) = chars.peek()
                                && {
                                    let mut la = chars.clone();
                                    la.next();
                                    is_subrule_lookahead_name(&la.take(2).collect::<String>())
                                }
                            {
                                if polarity == '?' {
                                    chars.next();
                                } else {
                                    aliased_negated_subrule = true;
                                }
                            }
                            // A symbolic call (`$<v>=<::($name)>`) is a subrule
                            // call too: the alias names its Match, nested
                            // captures included.
                            if pending_named_capture.is_some()
                                && !pending_named_capture_is_angle_alias
                                && (is_subrule_lookahead_name(
                                    &chars.clone().take(2).collect::<String>(),
                                ) || chars.clone().take(3).eq("::(".chars()))
                            {
                                aliased_subrule_call = true;
                            }
                            // Check for lookaround assertions: <?before ...>, <!before ...>,
                            // <?after ...>, <!after ...>
                            let peek_str: String = chars.clone().collect();
                            if peek_str.starts_with("?[")
                                || peek_str.starts_with("![")
                                || peek_str.starts_with("?-[")
                                || peek_str.starts_with("!-[")
                            {
                                // <?[a]> or <![a]> — zero-width character class assertion
                                let negated = peek_str.starts_with('!');
                                // Skip '?' or '!'
                                chars.next();
                                // Read content between current position and closing '>'
                                let mut cc_content = String::new();
                                let mut angle_depth = 1usize;
                                for ch in chars.by_ref() {
                                    if ch == '<' {
                                        angle_depth += 1;
                                        cc_content.push(ch);
                                    } else if ch == '>' {
                                        angle_depth -= 1;
                                        if angle_depth == 0 {
                                            break;
                                        }
                                        cc_content.push(ch);
                                    } else {
                                        cc_content.push(ch);
                                    }
                                }
                                // Parse the character class content (e.g., [a], -[a], [\n]).
                                // Compound bracket classes must stay as CompositeClass atoms:
                                // stripping only the outer brackets would turn `[a] - [b]` into
                                // ordinary class text and lose the set subtraction before the
                                // Lookaround matcher can apply its outer negation.
                                let cc_trimmed = cc_content.trim();
                                let inner_atom = if (cc_trimmed.starts_with('[')
                                    || cc_trimmed.starts_with("-[")
                                    || cc_trimmed.starts_with("+["))
                                    && cc_trimmed.ends_with(']')
                                    && Self::bracket_class_parts_all_bracketed(cc_trimmed)
                                {
                                    self.parse_bracket_char_class(cc_trimmed)
                                } else if cc_trimmed.starts_with('[')
                                    || cc_trimmed.starts_with("-[")
                                    || cc_trimmed.starts_with("+[")
                                {
                                    self.parse_combined_class(cc_trimmed, mode)
                                } else {
                                    let (cc_negated, cc_inner) =
                                        if let Some(rest) = cc_trimmed.strip_prefix("-[") {
                                            (true, rest.strip_suffix(']').unwrap_or(rest))
                                        } else if let Some(rest) = cc_trimmed.strip_prefix('[') {
                                            (false, rest.strip_suffix(']').unwrap_or(rest))
                                        } else {
                                            (false, cc_trimmed)
                                        };
                                    self.parse_raku_char_class(cc_inner, cc_negated)
                                        .map(RegexAtom::CharClass)
                                };
                                // The outer `?`/`!` negation is carried by the
                                // Lookaround's `negated` flag below; the inner atom
                                // only reflects an explicitly negated class form.
                                if let Some(inner_atom) = inner_atom {
                                    // Build a lookahead with the char class as the inner pattern
                                    let inner_pattern =
                                        RegexPattern::from_syntax(RegexPatternSyntax {
                                            tokens: vec![RegexToken {
                                                atom: inner_atom,
                                                quant: RegexQuant::One,
                                                named_capture: None,
                                                hash_capture: None,
                                                secondary_named_capture: None,
                                                force_list_capture: false,
                                                ratchet: false,
                                                frugal: false,
                                                separator: None,
                                                from_runtime_interpolation: false,
                                                subrule_call_capture: false,
                                                sym_literal_capture: false,
                                                keeps_backtracking: false,
                                            }],
                                            anchor_start: false,
                                            anchor_end: false,
                                            ignore_case,
                                            ignore_mark,
                                            exact_mark: false,
                                        });
                                    RegexAtom::Lookaround {
                                        pattern: inner_pattern,
                                        negated,
                                        is_behind: false,
                                    }
                                } else {
                                    continue;
                                }
                            } else if let Some((negated, is_behind, head_len)) =
                                lookaround_keyword(&peek_str)
                            {
                                // The bare `<before …>` / `<after …>` spelling is a
                                // subrule call like any other, so it publishes a
                                // (zero-width) `before`/`after` capture; the `?`, `!`
                                // and `.` spellings do not.
                                if !peek_str.starts_with(['?', '!', '.']) {
                                    pending_builtin_named_capture = Some(
                                        if is_behind { "after" } else { "before" }.to_string(),
                                    );
                                }
                                // Skip the optional `?`/`!`/`.`, the keyword and the
                                // whitespace that separates it from the body.
                                for _ in 0..peek_str[..head_len].chars().count() {
                                    chars.next();
                                }
                                // Read the inner pattern up to the closing '>'.
                                let mut inner = String::new();
                                let mut angle_depth = 1usize;
                                // A quoted literal inside the assertion may contain
                                // the angle brackets themselves (`<!before '%>' >`,
                                // `<!before '<%' >`), so its content must not move
                                // the angle-depth count. `regex_quote_closer`
                                // recognizes the Unicode quote pairs as well as
                                // `'`/`"` -- `<!before ‘<%’>` is how
                                // `Template::Classic` writes exactly this -- and it
                                // answers the CLOSER, which differs from the opener
                                // for every Unicode pair.
                                let mut quote: Option<char> = None;
                                while let Some(ch) = chars.next() {
                                    if ch == '\\' {
                                        // Keep an escaped char (and its backslash)
                                        // literally so an escaped delimiter (`\>`,
                                        // `\<`) inside the assertion — e.g.
                                        // `<!before \>>` — does not prematurely close
                                        // it or shift the angle-depth count.
                                        inner.push(ch);
                                        if let Some(next) = chars.next() {
                                            inner.push(next);
                                        }
                                        continue;
                                    }
                                    if let Some(q) = quote {
                                        if ch == q {
                                            quote = None;
                                        }
                                        inner.push(ch);
                                        continue;
                                    }
                                    if let Some(closer) = super::regex_parse::regex_quote_closer(ch)
                                    {
                                        quote = Some(closer);
                                        inner.push(ch);
                                    } else if ch == '<' && {
                                        let mut la = chars.clone();
                                        match la.next() {
                                            Some('[') => true,
                                            Some('-' | '+' | '!') => la.next() == Some('['),
                                            _ => false,
                                        }
                                    } {
                                        // A character class inside the assertion
                                        // (`<!before '"' <-["]>*? >`): copy its
                                        // content verbatim — a quote or bracket char
                                        // in it must not move the quote/angle state.
                                        // Only `\]` escapes `]` inside `[...]`.
                                        inner.push(ch);
                                        for c2 in chars.by_ref() {
                                            inner.push(c2);
                                            if c2 == '[' {
                                                break;
                                            }
                                        }
                                        'char_class: loop {
                                            loop {
                                                match chars.next() {
                                                    Some('\\') => {
                                                        inner.push('\\');
                                                        if let Some(n) = chars.next() {
                                                            inner.push(n);
                                                            // `\x[22]` / `\c[NAME]`: the
                                                            // escape's own brackets do not
                                                            // close the class.
                                                            if matches!(
                                                                n,
                                                                'x' | 'X' | 'c' | 'C' | 'o' | 'O'
                                                            ) && chars.peek() == Some(&'[')
                                                            {
                                                                for c3 in chars.by_ref() {
                                                                    inner.push(c3);
                                                                    if c3 == ']' {
                                                                        break;
                                                                    }
                                                                }
                                                            }
                                                        }
                                                    }
                                                    Some(']') => {
                                                        inner.push(']');
                                                        break;
                                                    }
                                                    Some(c2) => inner.push(c2),
                                                    None => break 'char_class,
                                                }
                                            }
                                            // After ']': '>' closes the class;
                                            // `+[` / `-[` / `[` continue a compound
                                            // class. Anything else falls back to the
                                            // outer loop.
                                            // Whitespace between the parts
                                            // (`<[0..9] + [x]>`) is insignificant.
                                            let mut la = chars.clone();
                                            let mut skip = 0usize;
                                            let mut next = la.next();
                                            while next.is_some_and(char::is_whitespace) {
                                                skip += 1;
                                                next = la.next();
                                            }
                                            let mut op_skip = 0usize;
                                            let mut after_op = la.next();
                                            while after_op.is_some_and(char::is_whitespace) {
                                                op_skip += 1;
                                                after_op = la.next();
                                            }
                                            let continues = match next {
                                                Some('>') => {
                                                    for _ in 0..=skip {
                                                        chars.next();
                                                    }
                                                    inner.push('>');
                                                    break 'char_class;
                                                }
                                                Some('+' | '-') => after_op == Some('['),
                                                Some('[') => true,
                                                _ => false,
                                            };
                                            if !continues {
                                                break 'char_class;
                                            }
                                            for _ in 0..skip {
                                                chars.next();
                                            }
                                            inner.push(' ');
                                            if let Some(p @ ('+' | '-')) = next {
                                                chars.next();
                                                for _ in 0..op_skip {
                                                    chars.next();
                                                }
                                                inner.push(p);
                                            }
                                            chars.next();
                                            inner.push('[');
                                            continue 'char_class;
                                        }
                                    } else if ch == '<' {
                                        angle_depth += 1;
                                        inner.push(ch);
                                    } else if ch == '>' {
                                        angle_depth -= 1;
                                        if angle_depth == 0 {
                                            break;
                                        }
                                        inner.push(ch);
                                    } else {
                                        inner.push(ch);
                                    }
                                }
                                // Parse the inner pattern as a regex. In `Match` mode
                                // the body has already been interpolated, so an empty
                                // one means a bound variable interpolated to "" —
                                // a zero-width, always-true assertion, NOT the
                                // null-regex *syntax* error (which `Validate` mode
                                // still reports against the uninterpolated source).
                                let inner_pattern =
                                    if mode == RegexParseMode::Match && inner.trim().is_empty() {
                                        RegexPattern::from_syntax(RegexPatternSyntax {
                                            tokens: Vec::new(),
                                            anchor_start: false,
                                            anchor_end: false,
                                            ignore_case,
                                            ignore_mark,
                                            exact_mark: false,
                                        })
                                    } else {
                                        // The body is a nested nibbler: `:ratchet`
                                        // in force here holds inside it too, as in
                                        // rakudo (`rx:r/<?after ^^ \s*>/` does not
                                        // backtrack into the `\s*`).
                                        let body = if ratchet {
                                            std::borrow::Cow::Owned(format!(":ratchet {inner}"))
                                        } else {
                                            std::borrow::Cow::Borrowed(inner.as_str())
                                        };
                                        let Some(parsed) = self.parse_regex_with_mode(&body, mode)
                                        else {
                                            continue;
                                        };
                                        parsed
                                    };
                                RegexAtom::Lookaround {
                                    pattern: inner_pattern,
                                    negated,
                                    is_behind,
                                }
                            } else if peek_str.starts_with("?{")
                                || peek_str.starts_with("!{")
                                || peek_str.starts_with('{')
                            {
                                // Check for code assertion: <?{...}> or <!{...}>
                                // These need special handling because code may contain < and >
                                let is_closure_interp = peek_str.starts_with('{');
                                let negated = !is_closure_interp && peek_str.starts_with('!');
                                if !is_closure_interp {
                                    // Skip '?' or '!'
                                    chars.next();
                                }
                                // Skip '{'
                                chars.next();
                                let rest: Vec<char> = chars.clone().collect();
                                let (code, consumed) = scan_code_assertion_body(&rest)?;
                                for _ in 0..consumed {
                                    chars.next();
                                }
                                // Consume the closing '>'
                                if chars.peek() == Some(&'>') {
                                    chars.next();
                                }
                                if is_closure_interp {
                                    crate::regex_syntax::parse_state::note_regex_code_lowered();
                                    RegexAtom::ClosureInterpolation { code, body: None }
                                } else {
                                    crate::regex_syntax::parse_state::note_regex_code_lowered();
                                    RegexAtom::CodeAssertion {
                                        code,
                                        negated,
                                        is_assertion: true,
                                        body: None,
                                        code_cache_id: 0,
                                    }
                                }
                            } else {
                                // Read content between < and >, handling nested <...>.
                                // Also balance parens/brackets/braces and skip quoted
                                // strings so `<.foo(a => 1)>` and `<.foo(|[3,4,5])>`
                                // are not terminated by the inner `>` or by close
                                // brackets that match opens inside the args list.
                                // Scan honouring quotes first. A quote that never closes
                                // means the `'`/`"` was not a quote opener at all but a
                                // literal word of a `< ... >` alternation (Raku takes a
                                // lone `'` there as the one-character word `'`, e.g. the
                                // HTTP tchar set `< ! # $ % & ' * + - . ^ _ \` | ~ >`).
                                // Honouring it swallowed the closing `>` and everything
                                // after it, silently dropping the assertion's quantifier
                                // — `< ! ' # >+` matched exactly once. Re-scan with quote
                                // tracking off in that case; a properly closed quote keeps
                                // the original behaviour.
                                let rest: Vec<char> = chars.clone().collect();
                                let scanned = match scan_angle_assertion_body(&rest, true) {
                                    scan @ AngleBodyScan { closed: true, .. } => scan,
                                    _ => scan_angle_assertion_body(&rest, false),
                                };
                                for _ in 0..scanned.consumed {
                                    chars.next();
                                }
                                let mut name = scanned.name;
                                // `<::alpha>`: a name with an empty leading part
                                // calls `alpha` (#22962).
                                if let Some(rest) = name.strip_prefix("::")
                                    && rest.starts_with(|c: char| c.is_alphabetic() || c == '_')
                                    && !rest.contains('=')
                                {
                                    name = rest.to_string();
                                }
                                // Check for word alternation: < word1 word2 ... >
                                // In Raku, when the first character after `<` is
                                // whitespace (space or tab), the contents are treated
                                // as a list of quoted alternatives rather than a method
                                // call. (`<a aa>` with no leading whitespace is a call.)
                                if name.starts_with(|c: char| c.is_whitespace()) {
                                    let words: Vec<&str> = name.split_whitespace().collect();
                                    if !words.is_empty() {
                                        let alternatives: Vec<RegexPattern> = words
                                            .iter()
                                            .map(|w| {
                                                // Unescape backslash sequences: \< → <, \> → >, etc.
                                                let mut word_chars: Vec<char> = Vec::new();
                                                let mut wchars = w.chars().peekable();
                                                while let Some(wch) = wchars.next() {
                                                    if wch == '\\' {
                                                        if let Some(&next) = wchars.peek() {
                                                            word_chars.push(next);
                                                            wchars.next();
                                                        } else {
                                                            word_chars.push(wch);
                                                        }
                                                    } else {
                                                        word_chars.push(wch);
                                                    }
                                                }
                                                let toks: Vec<RegexToken> = word_chars
                                                    .iter()
                                                    .map(|&ch| RegexToken {
                                                        atom: RegexAtom::Literal(ch),
                                                        quant: RegexQuant::One,
                                                        named_capture: None,
                                                        hash_capture: None,
                                                        secondary_named_capture: None,
                                                        force_list_capture: false,
                                                        ratchet: false,
                                                        frugal: false,
                                                        separator: None,
                                                        from_runtime_interpolation: false,
                                                        subrule_call_capture: false,
                                                        sym_literal_capture: false,
                                                        keeps_backtracking: false,
                                                    })
                                                    .collect();
                                                RegexPattern::from_syntax(RegexPatternSyntax {
                                                    tokens: toks,
                                                    anchor_start: false,
                                                    anchor_end: false,
                                                    ignore_case,
                                                    ignore_mark,
                                                    exact_mark: false,
                                                })
                                            })
                                            .collect();
                                        RegexAtom::Alternation(alternatives)
                                    } else {
                                        RegexAtom::ZeroWidth
                                    }
                                } else {
                                    // Handle aliasing of a char-class / Unicode-property
                                    // assertion to a named capture, e.g. `<foo=[bao]>`,
                                    // `<bar=-[bao]>`, `<foo=:Letter>`, `<bar=:!Letter>`,
                                    // `<baz=-:Letter>`. The general `<name=subrule>` aliasing
                                    // (for named rules) is resolved at match time via
                                    // parse_named_regex_lookup_spec, but char classes and
                                    // Unicode properties are parsed into dedicated atoms here,
                                    // so we strip the `ident=` prefix and record the alias as
                                    // the pending named capture before dispatching on the RHS.
                                    {
                                        let t = name.trim();
                                        if let Some(eq_pos) = t.find('=') {
                                            let lhs = t[..eq_pos].trim();
                                            let rhs = t[eq_pos + 1..].trim();
                                            let lhs_is_ident = !lhs.is_empty()
                                                && lhs
                                                    .chars()
                                                    .next()
                                                    .is_some_and(|c| c.is_alphabetic() || c == '_')
                                                && lhs.chars().all(|c| {
                                                    c.is_alphanumeric()
                                                        || c == '_'
                                                        || c == '-'
                                                        || c == '\''
                                                });
                                            let rhs_is_class_or_prop = rhs.starts_with('[')
                                                || rhs.starts_with("-[")
                                                || rhs.starts_with("+[")
                                                || rhs.starts_with(':')
                                                || rhs.starts_with("-:")
                                                || rhs.starts_with(":!")
                                                || rhs.starts_with("!:")
                                                // `<x=.at(1)>`
                                                || at_position(rhs).is_some()
                                                // `<x=@w>`: an array-variable
                                                // alternation under an alias
                                                // (`@(…)` is code: it runs at
                                                // match time, see
                                                // `contextualizer_alias_code`).
                                                || (rhs.starts_with('@')
                                                    && !rhs.starts_with("@("));
                                            if lhs_is_ident && rhs_is_class_or_prop {
                                                pending_named_capture = Some(lhs.to_string());
                                                pending_named_capture_is_angle_alias = true;
                                                name = rhs.to_string();
                                            }
                                        }
                                    }
                                    // A sigil alias on a call of a variable (`$<a>=<$re>`,
                                    // `@<a>=<$re>`, `$0=<$re>`) names the called regex's
                                    // Match: see `sigil_aliased_regex_call`.
                                    if mode != RegexParseMode::Validate
                                        && !pending_named_capture_is_angle_alias
                                        && let Some(alias) = pending_named_capture.as_deref()
                                        && let Some((call, alias_moved)) = self
                                            .sigil_aliased_regex_call(
                                                alias,
                                                pending_named_capture_is_array,
                                                &name,
                                            )
                                    {
                                        name = call;
                                        if alias_moved {
                                            pending_named_capture = None;
                                        } else {
                                            // The alias renames the call, so a
                                            // quantifier repeats it per iteration
                                            // and `@<a>=` lists it, as for `$<a>=<rule>`.
                                            aliased_subrule_call = true;
                                        }
                                    }
                                    // Check for Raku character class: <[...]>, <-[...]>, <+[...]>
                                    // Also handles composite: <[a..z]-[aeiou]>, <+[a..z]-[aeiou]-[y]>
                                    let trimmed = name.trim();
                                    // `<?!x>` is the zero-width negative form spelled
                                    // with both prefixes; it means exactly `<!x>`
                                    // (CSS::Minifier writes `<?!alpha>`).
                                    let trimmed = if trimmed.starts_with("?!") {
                                        &trimmed[1..]
                                    } else {
                                        trimmed
                                    };

                                    if mode == RegexParseMode::Validate && calls_sym(trimmed) {
                                        PENDING_REGEX_ERROR.with(|e| {
                                            *e.borrow_mut() = Some(make_sym_outside_proto_error());
                                        });
                                        return None;
                                    }
                                    // Validate mode: reject a compound character class
                                    // assertion that is missing a `+`/`-` operator
                                    // between its parts (e.g. `<[abc] [def]>`,
                                    // `<:Kata :Hira>`).
                                    if mode == RegexParseMode::Validate
                                        && let Err(err) = check_missing_class_operator(trimmed)
                                    {
                                        PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = Some(err));
                                        return None;
                                    }
                                    // Validate mode: a long name (`::`) used as a regex
                                    // alias (`<Name::Path=alias>`, `<::IO::File=bar>`) is
                                    // illegal. Exclude embedded code (`<{...}>`,
                                    // `<?{...}>`, `<!{...}>`) which may contain `::`/`=`.
                                    if mode == RegexParseMode::Validate
                                        && !trimmed.starts_with('{')
                                        && !trimmed.starts_with("?{")
                                        && !trimmed.starts_with("!{")
                                        && RegexParser::contains_longname_alias(trimmed)
                                    {
                                        PENDING_REGEX_ERROR.with(|e| {
                                            *e.borrow_mut() =
                                                Some(RegexParser::make_longname_alias_error());
                                        });
                                        return None;
                                    }
                                    if (trimmed.starts_with('[')
                                        || trimmed.starts_with("-[")
                                        || trimmed.starts_with("+["))
                                        && trimmed.ends_with(']')
                                        && Self::bracket_class_parts_all_bracketed(trimmed)
                                    {
                                        if let Some(atom) = self.parse_bracket_char_class(trimmed) {
                                            atom
                                        } else {
                                            continue;
                                        }
                                    } else if trimmed.starts_with('[')
                                        && Self::bracket_class_has_combination_tail(trimmed)
                                    {
                                        // A bracket class combined with named classes:
                                        // `[a..z] +digit`, `[\-._~] +alpha +digit`. The
                                        // leading bracket is an implicit positive item.
                                        if let Some(atom) = self.parse_combined_class(trimmed, mode)
                                        {
                                            atom
                                        } else {
                                            continue;
                                        }
                                    } else if let Some((code, list)) =
                                        crate::regex_syntax::code_interp::assertion_code_interp(
                                            trimmed,
                                        )
                                    {
                                        // `<$( code )>` / `<@( code )>`: the value of
                                        // `code`, read when the atom is matched, as an
                                        // indirect subrule (`<$x>` / `<@x>` semantics).
                                        if mode == RegexParseMode::Validate {
                                            RegexAtom::Named(name.clone().into())
                                        } else {
                                            runtime_value_atom = true;
                                            crate::regex_syntax::parse_state::note_regex_code_lowered();
                                            RegexAtom::CodeInterp {
                                                code: code.into(),
                                                list,
                                                as_regex: true,
                                            }
                                        }
                                    } else if trimmed == "?" {
                                        // <?>  null assertion: matches zero-width at any position
                                        RegexAtom::ZeroWidth
                                    } else if let Some(prop_name) = trimmed.strip_prefix("!:") {
                                        // <!:PropName> — zero-width negative Unicode property assertion
                                        let (name, inner_neg) =
                                            strip_inner_prop_negation(prop_name);
                                        self.property_expression_assertion(name, !inner_neg, mode)
                                            .unwrap_or_else(|| RegexAtom::UnicodePropAssert {
                                                name: name.to_string(),
                                                negated: !inner_neg,
                                            })
                                    } else if (trimmed.starts_with("?@")
                                        || trimmed.starts_with("!@"))
                                        && mode == RegexParseMode::Validate
                                    {
                                        // <?@var> / <!@var> lookahead — opaque at parse time.
                                        RegexAtom::Named(name.clone().into())
                                    } else if trimmed.starts_with("?@") || trimmed.starts_with("!@")
                                    {
                                        // <?@var> / <!@var> — zero-width lookahead asserting the
                                        // position matches (or, negated, does not match) any
                                        // element of the array variable: a lookahead wrapping
                                        // `<@var>`. Placed before the generic `<!...>` handler so
                                        // `!@` is not mistaken for a negated named-class assertion.
                                        let negated = trimmed.starts_with('!');
                                        let env_key = &trimmed[1..]; // drop '?'/'!', keep '@var'
                                        let inner_atom =
                                            self.array_var_alternation_atom(env_key, mode);
                                        // ADR-0046 Slice 1: array interpolation
                                        // terminates the declarative LTM prefix
                                        // unconditionally (ADR §2.1) -- mark the
                                        // inner token so a measurement of this
                                        // lookahead's own pattern (`ltm_atom_mode`'s
                                        // `TerminateAfter` inlining) sees it as
                                        // non-declarative too.
                                        let inner_pattern =
                                            RegexPattern::from_syntax(RegexPatternSyntax {
                                                tokens: vec![RegexToken {
                                                    atom: inner_atom,
                                                    quant: RegexQuant::One,
                                                    named_capture: None,
                                                    hash_capture: None,
                                                    secondary_named_capture: None,
                                                    force_list_capture: false,
                                                    ratchet: false,
                                                    frugal: false,
                                                    separator: None,
                                                    from_runtime_interpolation: true,
                                                    subrule_call_capture: false,
                                                    sym_literal_capture: false,
                                                    keeps_backtracking: false,
                                                }],
                                                anchor_start: false,
                                                anchor_end: false,
                                                ignore_case,
                                                ignore_mark,
                                                exact_mark: false,
                                            });
                                        RegexAtom::Lookaround {
                                            pattern: inner_pattern,
                                            negated,
                                            is_behind: false,
                                        }
                                    } else if let Some(negated_name) = trimmed.strip_prefix('!') {
                                        if negated_name.is_empty() {
                                            // <!> — always-fail (handled as Named("!") downstream)
                                            RegexAtom::Named(name.into())
                                        } else if let Some(pos) = at_position(negated_name) {
                                            // <!at(N)> — not at position N
                                            RegexAtom::AtPosition(pos, true)
                                        } else if (negated_name == "same"
                                            || negated_name == ".same")
                                            && !self.regex_name_is_grammar_token("same")
                                        {
                                            // <!same> — zero-width assertion: next two chars are different
                                            RegexAtom::SameAssertion { negated: true }
                                        } else if negated_name == "|w"
                                            || (matches!(negated_name, "wb" | ".wb")
                                                && !self.regex_name_is_grammar_token("wb"))
                                        {
                                            // <!wb> / <!|w> — zero-width assertion: NOT at a word
                                            // boundary
                                            RegexAtom::WordBoundary { negated: true }
                                        } else if matches!(negated_name, "|b" | "|c" | "|g") {
                                            // Every position is such a boundary, so the
                                            // negation never holds: the `<!>` always-fail.
                                            RegexAtom::Named("!".into())
                                        } else if (negated_name == "ww" || negated_name == ".ww")
                                            && !self.regex_name_is_grammar_token("ww")
                                        {
                                            // <!ww> — zero-width assertion: NOT within a word
                                            RegexAtom::WithinWord { negated: true }
                                        } else if negated_name.starts_with('+')
                                            || negated_name.starts_with('-')
                                        {
                                            // `<!+alpha>`, `<!-alpha>`, `<!+[a..z] -[q]>` — a
                                            // zero-width negative lookahead over an *enumerated*
                                            // class expression. Like `<![a]>` (and unlike the
                                            // `<!:Prop>` character-property form) this is a plain
                                            // lookaround, so it succeeds at end of string.
                                            let Some(inner_atom) =
                                                self.parse_combined_class(negated_name, mode)
                                            else {
                                                continue;
                                            };
                                            RegexAtom::Lookaround {
                                                pattern: RegexPattern::from_syntax(
                                                    RegexPatternSyntax {
                                                        tokens: vec![RegexToken {
                                                            atom: inner_atom,
                                                            quant: RegexQuant::One,
                                                            named_capture: None,
                                                            hash_capture: None,
                                                            secondary_named_capture: None,
                                                            force_list_capture: false,
                                                            ratchet: false,
                                                            frugal: false,
                                                            separator: None,
                                                            from_runtime_interpolation: false,
                                                            subrule_call_capture: false,
                                                            sym_literal_capture: false,
                                                            keeps_backtracking: false,
                                                        }],
                                                        anchor_start: false,
                                                        anchor_end: false,
                                                        ignore_case,
                                                        ignore_mark,
                                                        exact_mark: false,
                                                    },
                                                ),
                                                negated: true,
                                                is_behind: false,
                                            }
                                        } else {
                                            // <!alpha>, <!digit>, etc. — zero-width negative assertion for named class
                                            let clean_name = negated_name
                                                .strip_prefix('.')
                                                .unwrap_or(negated_name);
                                            let is_known = matches!(
                                                clean_name,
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
                                                    | "ws"
                                                    | "ident"
                                            );
                                            if !is_known && is_subrule_lookahead_name(negated_name)
                                            {
                                                // <!subrule> — general zero-width *negative*
                                                // lookahead of a named subrule (the twin of the
                                                // positive `<?subrule>` below): assert the subrule
                                                // does NOT match at the current position.
                                                self.subrule_lookaround_atom(
                                                    negated_name,
                                                    true,
                                                    ignore_case,
                                                    ignore_mark,
                                                )
                                            } else if is_known {
                                                let inner_atom =
                                                    if clean_name == "ident" {
                                                        RegexAtom::Group(RegexPattern::from_syntax(
                                                            RegexPatternSyntax {
                                                                tokens: vec![
                                                            RegexToken {
                                                                atom: RegexAtom::CharClass(
                                                                    CharClass {
                                                                        items: vec![
                                                                            ClassItem::NamedBuiltin(
                                                                                "alpha".to_string(),
                                                                            ),
                                                                        ],
                                                                        negated: false,
                                                                    },
                                                                ),
                                                                quant: RegexQuant::One,
                                                                named_capture: None,
                                                                hash_capture: None,
                                                                secondary_named_capture: None,
                                                                force_list_capture: false,
                                                                ratchet: false,
                                                                frugal: false,
                                                                separator: None,
                                                                from_runtime_interpolation: false,
                                                                subrule_call_capture: false,
                                                                sym_literal_capture: false,
                                                                keeps_backtracking: false,
                                                            },
                                                            RegexToken {
                                                                atom: RegexAtom::CharClass(
                                                                    CharClass {
                                                                        items: vec![
                                                                            ClassItem::NamedBuiltin(
                                                                                "alnum".to_string(),
                                                                            ),
                                                                        ],
                                                                        negated: false,
                                                                    },
                                                                ),
                                                                quant: RegexQuant::ZeroOrMore,
                                                                named_capture: None,
                                                                hash_capture: None,
                                                                secondary_named_capture: None,
                                                                force_list_capture: false,
                                                                ratchet: false,
                                                                frugal: false,
                                                                separator: None,
                                                                from_runtime_interpolation: false,
                                                                subrule_call_capture: false,
                                                                sym_literal_capture: false,
                                                                keeps_backtracking: false,
                                                            },
                                                        ],
                                                                anchor_start: false,
                                                                anchor_end: false,
                                                                ignore_case,
                                                                ignore_mark,
                                                                exact_mark: false,
                                                            },
                                                        ))
                                                    } else {
                                                        RegexAtom::CharClass(CharClass {
                                                            items: vec![ClassItem::NamedBuiltin(
                                                                clean_name.to_string(),
                                                            )],
                                                            negated: false,
                                                        })
                                                    };
                                                let inner_pattern =
                                                    RegexPattern::from_syntax(RegexPatternSyntax {
                                                        tokens: vec![RegexToken {
                                                            atom: inner_atom,
                                                            quant: RegexQuant::One,
                                                            named_capture: None,
                                                            hash_capture: None,
                                                            secondary_named_capture: None,
                                                            force_list_capture: false,
                                                            ratchet: false,
                                                            frugal: false,
                                                            separator: None,
                                                            from_runtime_interpolation: false,
                                                            subrule_call_capture: false,
                                                            sym_literal_capture: false,
                                                            keeps_backtracking: false,
                                                        }],
                                                        anchor_start: false,
                                                        anchor_end: false,
                                                        ignore_case,
                                                        ignore_mark,
                                                        exact_mark: false,
                                                    });
                                                RegexAtom::Lookaround {
                                                    pattern: inner_pattern,
                                                    negated: true,
                                                    is_behind: false,
                                                }
                                            } else {
                                                // Not a known builtin — pass through as Named
                                                RegexAtom::Named(name.into())
                                            }
                                        } // close else (non-empty negated_name)
                                    } else if crate::qualified::is_type_capture(trimmed) {
                                        // <::($expr)> — symbolic indirect subrule. The
                                        // double colon distinguishes it from a `<:PropName>`
                                        // Unicode-property assertion; keep it as a Named atom
                                        // so the dynamic name is resolved at match time.
                                        RegexAtom::Named(name.into())
                                    } else if trimmed.starts_with(":!") || trimmed.starts_with("-:")
                                    {
                                        // <:!PropName> or <-:PropName> — negated Unicode property
                                        let prop_name = &trimmed[2..];
                                        if has_top_level_combine_op(prop_name) {
                                            // `<-:C-[:;,"]>` / `<-:Cc +[\t]>` — a negated
                                            // property followed by top-level set operators. The
                                            // whole class starts from the full character set
                                            // (leading `-`), so route it to the combined-class
                                            // parser as a leading *negative* item: subtractions
                                            // fold into a single negated char class, and a `+`
                                            // union joins the complement (`union_with_negated_lead`).
                                            // Both `:!P` and `-:P` normalise to the `-:P` form.
                                            if let Some(atom) = self.parse_combined_class(
                                                &format!("-:{prop_name}"),
                                                mode,
                                            ) {
                                                atom
                                            } else {
                                                continue;
                                            }
                                        } else {
                                            if let Some(pattern) = self
                                                .property_expression_pattern(prop_name, true, mode)
                                            {
                                                RegexAtom::Group(pattern)
                                            } else {
                                                let (pname, pargs) = split_prop_args(prop_name);
                                                RegexAtom::UnicodeProp {
                                                    name: pname.to_string(),
                                                    negated: true,
                                                    args: pargs.map(|s| s.to_string()),
                                                }
                                            }
                                        }
                                    } else if let Some(prop_name) = trimmed.strip_prefix(':') {
                                        // `<:Ll+:N>` / `<:Ll-:Lu>` — a compact combined
                                        // class joins property (and named-class) atoms
                                        // with top-level `+`/`-` set operators. Route it
                                        // to the combined-class parser (which also handles
                                        // the spaced `<+:Ll +:N>` form) by treating the
                                        // leading atom as an implicit positive item.
                                        if has_top_level_combine_op(prop_name) {
                                            if let Some(atom) = self
                                                .parse_combined_class(&format!("+{trimmed}"), mode)
                                            {
                                                atom
                                            } else {
                                                continue;
                                            }
                                        } else {
                                            // <:PropName> — single Unicode property assertion
                                            if let Some(pattern) = self
                                                .property_expression_pattern(prop_name, false, mode)
                                            {
                                                RegexAtom::Group(pattern)
                                            } else {
                                                let (pname, pargs) = split_prop_args(prop_name);
                                                RegexAtom::UnicodeProp {
                                                    name: pname.to_string(),
                                                    negated: false,
                                                    args: pargs.map(|s| s.to_string()),
                                                }
                                            }
                                        }
                                    } else if trimmed.starts_with('+') || trimmed.starts_with('-') {
                                        // Combined character class: <+ xdigit - lower>
                                        if let Some(atom) = self.parse_combined_class(trimmed, mode)
                                        {
                                            atom
                                        } else {
                                            continue;
                                        }
                                    } else if trimmed
                                        .strip_prefix('.')
                                        .is_some_and(|r| r.starts_with('-') || r.starts_with('+'))
                                    {
                                        // `<.-[a]-[b]>` / `<.-:letter-:digit>` — the `.`
                                        // any-character base followed by a chain of set
                                        // `+`/`-` parts. This is ordinary class arithmetic
                                        // with a universe seed, so it belongs to the same
                                        // accumulator as `<+alpha -[aeiou]>`. (A single
                                        // subtraction used to reach the right answer only by
                                        // accident, via the match-time `Named` fallback that
                                        // re-reads `-:letter` as a negated property; a chain
                                        // of two or more parts had no path at all.)
                                        if let Some(atom) = self.parse_combined_class(trimmed, mode)
                                        {
                                            atom
                                        } else {
                                            continue;
                                        }
                                    } else if mode == RegexParseMode::Validate
                                        && is_hash_assertion(trimmed)
                                    {
                                        PENDING_REGEX_ERROR.with(|e| {
                                            *e.borrow_mut() = Some(make_reserved_error(
                                                "The use of a hash as a regex assertion is reserved",
                                            ))
                                        });
                                        return None;
                                    } else if trimmed.starts_with('$')
                                        && mode == RegexParseMode::Validate
                                    {
                                        // <$!attr> — attribute interpolation is prohibited.
                                        if let Some(rest) = trimmed.strip_prefix("$!") {
                                            let symbol =
                                                format!("$!{}", rest.trim_end_matches('>'));
                                            PENDING_REGEX_ERROR.with(|e| {
                                                *e.borrow_mut() =
                                                    Some(make_attribute_regex_error(&symbol));
                                            });
                                            return None;
                                        }
                                        // <$var> interpolation — opaque at parse time (the variable's
                                        // value is unavailable). Accept it as a syntactically-valid
                                        // assertion; the runtime `Match` path below resolves it.
                                        RegexAtom::Named(name.clone().into())
                                    } else if let Some(var_name) = trimmed.strip_prefix('$')
                                        && declared_regex_vars.contains(var_name)
                                    {
                                        // <$var> of a lexical this pattern declared (an
                                        // in-regex `:my`, a hoisted leading `:my`, a
                                        // rule's runtime parameter): it has no value
                                        // yet, so it is read when the atom is matched
                                        // (#13029). Like any `<$var>`, it terminates
                                        // the declarative prefix.
                                        runtime_value_atom = true;
                                        RegexAtom::VarAssertion(var_name.to_string())
                                    } else if let Some(var_name) = trimmed.strip_prefix('$')
                                        && var_name.starts_with('*')
                                    {
                                        // <$*dyn>: a dynamic variable is read where the atom
                                        // matches, not when the pattern is parsed, so an
                                        // alternative that is never reached (`<?{
                                        // $*dyn.defined }> <$*dyn>`) must not die for an
                                        // unbound or still undefined one.
                                        Self::note_regex_parse_ambient_read();
                                        runtime_value_atom = true;
                                        RegexAtom::VarAssertion(var_name.to_string())
                                    } else if let Some(var_name) = trimmed.strip_prefix('$') {
                                        // <$var> — look up scalar variable and compile as regex.
                                        // The `${name}` fallback and `.into_deref()` mirror the
                                        // bare-`$name` interpolation path above: a defining-scope
                                        // capture (`LoadRegexClosure`) may have boxed a mutated
                                        // scalar into a shared `ContainerRef` cell (bug 1 of
                                        // `todo/tickets/stored-regex-loses-its-defining-scope-lexicals.md`),
                                        // which must be dereferenced before it is stringified.
                                        // Reads the scalar's VALUE at parse time (and
                                        // recompiles it as a regex), so the tree is not a
                                        // function of the pattern text alone.
                                        // The read is noted below, once the value's
                                        // pattern text tells whether it is keyable.
                                        let value = match self.rt()?.regex_value_var(var_name) {
                                            Some(v) => v,
                                            None => {
                                                Self::note_regex_parse_ambient_read();
                                                // Variable not declared — X::Undeclared
                                                let symbol = format!("${var_name}");
                                                let msg =
                                                    format!("Variable '{symbol}' is not declared");
                                                let mut attrs = std::collections::HashMap::new();
                                                attrs.insert(
                                                    "symbol".to_string(),
                                                    Value::str(symbol),
                                                );
                                                attrs.insert(
                                                    "message".to_string(),
                                                    Value::str(msg.clone()),
                                                );
                                                let ex = Value::make_instance(
                                                    crate::sym!("X::Undeclared"),
                                                    attrs,
                                                );
                                                let mut err = RuntimeError::new(msg.to_string());
                                                err.exception = Some(Box::new(ex));
                                                PENDING_REGEX_ERROR.with(|e| {
                                                    *e.borrow_mut() = Some(err);
                                                });
                                                return None;
                                            }
                                        };
                                        // A named regex/token held in the variable
                                        // (`my $p = &protocol; /<$p>/`) is a Regex too:
                                        // interpolate its source, not its name.
                                        let value = self.rt()?.regex_routine_as_regex_value(value);
                                        // An undefined value has no `INTERPOLATE_ASSERTION`
                                        // candidate in rakudo: the match dies (#13042).
                                        if let Some(err) =
                                            self.rt()?.interpolate_assertion_undefined_error(&value)
                                        {
                                            Self::note_regex_parse_ambient_read();
                                            PENDING_REGEX_ERROR.with(|e| {
                                                *e.borrow_mut() = Some(err);
                                            });
                                            return None;
                                        }
                                        // A genuine `Regex`/`RegexWithAdverbs` value can only
                                        // have been built by actual regex literal syntax
                                        // (rx//, m//, token/rule/regex) — its embedded
                                        // `@(...)`/`$(...)`/`{...}` code was written by that
                                        // trusted source, not smuggled in through runtime
                                        // string concatenation. The security check below
                                        // exists for the OTHER case: a plain `Str` whose
                                        // *contents* happen to look like dangerous regex
                                        // syntax (`roast/S05-interpolation/regex-in-variable.t`
                                        // uses `my $x = '...'` throughout, never a `Regex`
                                        // value) — so it must not fire on a value that is
                                        // already a compiled regex (issue #8951).
                                        let is_regex_value = matches!(
                                            value.view(),
                                            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_)
                                        );
                                        let closure_scope = value.regex_closure_scope();
                                        let pat_str = match value.view() {
                                            ValueView::Regex(pat) => pat.to_string(),
                                            ValueView::RegexWithAdverbs(a) => a.pattern.to_string(),
                                            _ => value.to_string_value(),
                                        };
                                        if crate::regex_syntax::value_keyed::is_keyable_read(
                                            &value, &pat_str,
                                        ) {
                                            Self::note_regex_parse_value_read(var_name, &value);
                                        } else {
                                            Self::note_regex_parse_ambient_read();
                                        }
                                        // Check for longname alias first
                                        if RegexParser::contains_longname_alias(&pat_str) {
                                            PENDING_REGEX_ERROR.with(|e| {
                                                *e.borrow_mut() =
                                                    Some(RegexParser::make_longname_alias_error());
                                            });
                                            return None;
                                        }
                                        // Security check: reject dangerous patterns (skipped
                                        // for a genuine Regex value — see above)
                                        if !is_regex_value
                                            && !self.rt()?.monkey_see_no_eval()
                                            && RegexParser::contains_dangerous_regex_code(&pat_str)
                                        {
                                            PENDING_REGEX_ERROR.with(|e| {
                                                *e.borrow_mut() =
                                                    Some(RegexParser::make_security_policy_error());
                                            });
                                            return None;
                                        }
                                        // `$re`'s own defining scope, active for the rest of
                                        // this arm: re-resolving/re-parsing its pattern text
                                        // must see the lexicals it closed over, not this call's
                                        // ambient env (issue #8951) — see
                                        // `RegexInterpClosureScopeGuard`.
                                        let _closure_scope_guard = closure_scope.clone().map(
                                        crate::regex_syntax::parse_state::RegexInterpClosureScopeGuard::activate,
                                    );
                                        // Check for undeclared variables in the resolved string
                                        if let Some(err) =
                                            self.rt()?.check_undeclared_vars_in_pattern(
                                                &pat_str,
                                                !is_regex_value,
                                            )
                                        {
                                            PENDING_REGEX_ERROR.with(|e| {
                                                *e.borrow_mut() = Some(err);
                                            });
                                            return None;
                                        }
                                        // Parse as regex, propagating outer modifiers (:i, :m)
                                        // A Regex OBJECT keeps its own adverbs: the enclosing
                                        // literal's `:i` / `:m` do not reach into it (its own
                                        // `:i`, recorded on a `RegexWithAdverbs`, does). A
                                        // string is compiled in the enclosing scope, so it
                                        // inherits them.
                                        let (ignore_case, ignore_mark) = if is_regex_value {
                                            let own_i = matches!(
                                                value.view(),
                                                ValueView::RegexWithAdverbs(a) if a.ignore_case
                                            );
                                            (own_i, false)
                                        } else {
                                            (ignore_case, ignore_mark)
                                        };
                                        let scoped_pat = if is_regex_value && !ignore_case {
                                            // Off explicitly: the enclosing literal's `:i`
                                            // also reaches a nested parse at match time.
                                            format!(":!i {pat_str}")
                                        } else if ignore_case || ignore_mark {
                                            let mut s = String::new();
                                            if ignore_case {
                                                s.push_str(":i ");
                                            }
                                            if ignore_mark {
                                                s.push_str(":m ");
                                            }
                                            s.push_str(&pat_str);
                                            s
                                        } else {
                                            pat_str
                                        };
                                        if let Some(parsed) =
                                            self.parse_regex_with_mode(&scoped_pat, mode)
                                        {
                                            // A `<$var>` call gets its own discarded Match
                                            // object in Raku — no positional or named
                                            // captures escape into the outer match's
                                            // numbering, though a backreference to a
                                            // capture WITHIN `parsed` itself (e.g. Cro's
                                            // MIME boundary pattern `$<b>=[...] ... $<b>`)
                                            // must keep working — verified against real
                                            // `raku`. `CaptureIsolatedGroup` matches
                                            // `parsed` exactly like `Group` (so its own
                                            // captures resolve normally for such internal
                                            // backreferences) but never publishes them to
                                            // the caller (see its doc comment and
                                            // `todo/tickets/
                                            // stored-regex-loses-its-defining-scope-lexicals.md`
                                            // bug 2).
                                            //
                                            // When `value` is itself a `RegexCaptured` (a
                                            // regex that closed over its defining scope —
                                            // issue #8951), `CaptureIsolatedGroupScoped`
                                            // additionally installs that scope for the
                                            // duration of `parsed`'s own MATCH (this
                                            // arm's guard above only covers its PARSE).
                                            // ADR-0046 Slice 1 / ADR §2.1 probe S:
                                            // the `<$var>` regex-value reroute
                                            // terminates the declarative LTM
                                            // prefix unconditionally, same as the
                                            // array forms below and regardless of
                                            // `constant`-ness -- verified against
                                            // `raku` for `constant $rx = rx/.../`
                                            // too, unlike the plain `$`-scalar
                                            // textual-splice case. That covers a
                                            // genuine Regex-typed value only
                                            // (`is_regex_value`): its own AST is
                                            // opaque to the NFA build the way a
                                            // called routine's body is. A `$var`
                                            // holding a plain Str is different —
                                            // `parsed` above IS this arm's own
                                            // freshly-parsed AST, exactly as
                                            // knowable as if the source had been
                                            // written literally, so it measures
                                            // normally (issue #9692: `<$ops>`
                                            // holding `"['+'|'-']"` must rank
                                            // identically to a hand-written
                                            // `['+'|'-']` in the same spot).
                                            runtime_value_atom = is_regex_value;
                                            match closure_scope {
                                                Some(scope) => {
                                                    RegexAtom::CaptureIsolatedGroupScoped(
                                                        parsed, scope,
                                                    )
                                                }
                                                None => RegexAtom::CaptureIsolatedGroup(parsed),
                                            }
                                        } else {
                                            continue;
                                        }
                                    } else if trimmed.starts_with('@')
                                        && mode == RegexParseMode::Validate
                                    {
                                        // <@var> interpolation — opaque at parse time.
                                        RegexAtom::Named(name.clone().into())
                                    } else if trimmed.starts_with('@') {
                                        // <@var> — look up array variable and compile
                                        // each element as a regex pattern (alternation).
                                        // ADR-0046 Slice 1 / ADR §2.1 probe K: array
                                        // interpolation terminates the declarative LTM
                                        // prefix unconditionally, so mark the resulting
                                        // token as runtime-interpolated (propagated to
                                        // the token push below via `runtime_value_atom`).
                                        runtime_value_atom = true;
                                        self.array_var_alternation_atom(trimmed, mode)
                                    } else if let Some(prop_name) = trimmed.strip_prefix("?:") {
                                        // <?:PropName> — zero-width positive Unicode property assertion
                                        // (the positive twin of `<!:PropName>` above).
                                        let (name, inner_neg) =
                                            strip_inner_prop_negation(prop_name);
                                        self.property_expression_assertion(name, inner_neg, mode)
                                            .unwrap_or_else(|| RegexAtom::UnicodePropAssert {
                                                name: name.to_string(),
                                                negated: inner_neg,
                                            })
                                    } else if trimmed
                                        .strip_prefix('?')
                                        .map(|n| n.strip_prefix('.').unwrap_or(n))
                                        .is_some_and(|n| {
                                            matches!(
                                                n,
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
                                                    | "ws"
                                                    | "ident"
                                            )
                                        })
                                    {
                                        // <?alpha>, <?digit>, <?alnum>, ... — zero-width positive
                                        // assertion for a named class (the positive twin of `<!alpha>`).
                                        let pos_name = trimmed.strip_prefix('?').unwrap();
                                        let clean_name =
                                            pos_name.strip_prefix('.').unwrap_or(pos_name);
                                        let inner_atom = if clean_name == "ident" {
                                            RegexAtom::Group(RegexPattern::from_syntax(
                                                RegexPatternSyntax {
                                                    tokens: vec![
                                                        RegexToken {
                                                            atom: RegexAtom::CharClass(CharClass {
                                                                items: vec![
                                                                    ClassItem::NamedBuiltin(
                                                                        "alpha".to_string(),
                                                                    ),
                                                                ],
                                                                negated: false,
                                                            }),
                                                            quant: RegexQuant::One,
                                                            named_capture: None,
                                                            hash_capture: None,
                                                            secondary_named_capture: None,
                                                            force_list_capture: false,
                                                            ratchet: false,
                                                            frugal: false,
                                                            separator: None,
                                                            from_runtime_interpolation: false,
                                                            subrule_call_capture: false,
                                                            sym_literal_capture: false,
                                                            keeps_backtracking: false,
                                                        },
                                                        RegexToken {
                                                            atom: RegexAtom::CharClass(CharClass {
                                                                items: vec![
                                                                    ClassItem::NamedBuiltin(
                                                                        "alnum".to_string(),
                                                                    ),
                                                                ],
                                                                negated: false,
                                                            }),
                                                            quant: RegexQuant::ZeroOrMore,
                                                            named_capture: None,
                                                            hash_capture: None,
                                                            secondary_named_capture: None,
                                                            force_list_capture: false,
                                                            ratchet: false,
                                                            frugal: false,
                                                            separator: None,
                                                            from_runtime_interpolation: false,
                                                            subrule_call_capture: false,
                                                            sym_literal_capture: false,
                                                            keeps_backtracking: false,
                                                        },
                                                    ],
                                                    anchor_start: false,
                                                    anchor_end: false,
                                                    ignore_case,
                                                    ignore_mark,
                                                    exact_mark: false,
                                                },
                                            ))
                                        } else {
                                            RegexAtom::CharClass(CharClass {
                                                items: vec![ClassItem::NamedBuiltin(
                                                    clean_name.to_string(),
                                                )],
                                                negated: false,
                                            })
                                        };
                                        RegexAtom::Lookaround {
                                            pattern: RegexPattern::from_syntax(
                                                RegexPatternSyntax {
                                                    tokens: vec![RegexToken {
                                                        atom: inner_atom,
                                                        quant: RegexQuant::One,
                                                        named_capture: None,
                                                        hash_capture: None,
                                                        secondary_named_capture: None,
                                                        force_list_capture: false,
                                                        ratchet: false,
                                                        frugal: false,
                                                        separator: None,
                                                        from_runtime_interpolation: false,
                                                        subrule_call_capture: false,
                                                        sym_literal_capture: false,
                                                        keeps_backtracking: false,
                                                    }],
                                                    anchor_start: false,
                                                    anchor_end: false,
                                                    ignore_case,
                                                    ignore_mark,
                                                    exact_mark: false,
                                                },
                                            ),
                                            negated: false,
                                            is_behind: false,
                                        }
                                    } else if (trimmed == "?same" || trimmed == "?.same")
                                        && !self.regex_name_is_grammar_token("same")
                                    {
                                        // <?same> — zero-width assertion: next two chars are the same
                                        RegexAtom::SameAssertion { negated: false }
                                    } else if (trimmed == "?wb" || trimmed == "?.wb")
                                        && !self.regex_name_is_grammar_token("wb")
                                    {
                                        // <?wb> — zero-width assertion: at a word boundary
                                        RegexAtom::WordBoundary { negated: false }
                                    } else if (trimmed == "?ww" || trimmed == "?.ww")
                                        && !self.regex_name_is_grammar_token("ww")
                                    {
                                        // <?ww> — zero-width assertion: within a word
                                        RegexAtom::WithinWord { negated: false }
                                    } else if matches!(
                                        trimmed,
                                        "same" | ".same" | "wb" | ".wb" | "ww" | ".ww"
                                    ) && !self.regex_name_is_grammar_token(
                                        trimmed.trim_start_matches('.'),
                                    ) {
                                        // Bare `<same>` / `<wb>` / `<ww>` are the same
                                        // zero-width assertions as their `<?...>` spellings,
                                        // except that — like every other bare subrule call —
                                        // they also publish a (zero-width) named capture:
                                        // `'aa' ~~ m/ . <same> /` yields `same => ｢｣`.
                                        // The `<.name>` spelling suppresses that capture.
                                        let is_dot_call = trimmed.starts_with('.');
                                        let bare = trimmed.trim_start_matches('.');
                                        if !is_dot_call {
                                            pending_builtin_named_capture = Some(bare.to_string());
                                        }
                                        match bare {
                                            "same" => RegexAtom::SameAssertion { negated: false },
                                            "wb" => RegexAtom::WordBoundary { negated: false },
                                            _ => RegexAtom::WithinWord { negated: false },
                                        }
                                    } else if trimmed == "~~" {
                                        // `<~~>` — recurse into the enclosing regex (or,
                                        // inside a grammar token/rule, that rule's body).
                                        // The enclosing source is captured now; matching
                                        // re-parses it through the (memoized) pattern cache.
                                        // `<~~N>` — recursing into a numbered capture — is
                                        // "not yet implemented" in Rakudo too, so it keeps
                                        // falling through to the generic subrule path.
                                        // Reads the ENCLOSING regex's source, which the
                                        // memo key (this pattern's own text) does not carry.
                                        Self::note_regex_parse_ambient_read();
                                        match crate::regex_syntax::parse::regex_parse::TopLevelSourceScope::current(
                                    ) {
                                        Some(src) => RegexAtom::RecurseSelf(Box::from(&*src)),
                                        None => RegexAtom::Named(name.into()),
                                    }
                                    } else if trimmed == "|w" {
                                        // <|w> — zero-width assertion at a boundary of the
                                        // word (`\w`) character class, i.e. `\b`. (YAMLish's
                                        // `Schema::JSON` uses it to terminate a numeric token.)
                                        RegexAtom::WordBoundary { negated: false }
                                    } else if matches!(trimmed, "|b" | "|c" | "|g") {
                                        // <|b> / <|c> / <|g> — at a (byte / codepoint /
                                        // grapheme) boundary, which every match
                                        // position is (Badger's `<.qualified-name> <|b>`).
                                        RegexAtom::ZeroWidth
                                    } else if let Some(pos) = at_position(trimmed) {
                                        // <at(N)> / <.at(N)> / <?at(N)> — zero-width
                                        // assertion: match at position N. Bare, it
                                        // captures as every subrule call does.
                                        if trimmed.starts_with("at(") {
                                            pending_builtin_named_capture = Some("at".to_string());
                                        }
                                        RegexAtom::AtPosition(pos, false)
                                    } else if let Some(sub) = trimmed
                                        .strip_prefix('?')
                                        .filter(|s| is_subrule_lookahead_name(s))
                                    {
                                        // <?subrule> — general zero-width positive lookahead of a
                                        // named subrule (the twin of `<?before …>`/`<?alpha>` for
                                        // any other rule name, e.g. YAMLish's `<?break>`).
                                        self.subrule_lookaround_atom(
                                            sub,
                                            false,
                                            ignore_case,
                                            ignore_mark,
                                        )
                                    } else {
                                        // Strip dot prefix for non-capturing named calls
                                        // <.alpha> is the same as <alpha> but without named capture
                                        let (class_name, is_dot_call) =
                                            if let Some(stripped) = trimmed.strip_prefix('.') {
                                                (stripped, true)
                                            } else {
                                                (trimmed, false)
                                            };
                                        // If this name matches a builtin char class but
                                        // the current grammar defines a token with the
                                        // same name, the grammar token takes precedence.
                                        let is_builtin_name = matches!(
                                            class_name,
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
                                                | "ident"
                                        );
                                        let grammar_overrides_builtin = is_builtin_name
                                            && self.grammar_defines_token(class_name);
                                        if grammar_overrides_builtin {
                                            RegexAtom::Named(name.into())
                                        } else {
                                            // Check for named character classes
                                            match class_name {
                                                "alpha" | "upper" | "lower" | "digit"
                                                | "xdigit" | "space" | "alnum" | "blank"
                                                | "cntrl" | "punct" | "graph" | "print" => {
                                                    // Set builtin named capture so $<alpha>, $<digit>, etc. work
                                                    // (only for non-dot calls)
                                                    if !is_dot_call {
                                                        pending_builtin_named_capture =
                                                            Some(class_name.to_string());
                                                    }
                                                    RegexAtom::CharClass(CharClass {
                                                        items: vec![ClassItem::NamedBuiltin(
                                                            class_name.to_string(),
                                                        )],
                                                        negated: false,
                                                    })
                                                }
                                                "ident" => {
                                                    // <ident> = <alpha> <alnum>*
                                                    if !is_dot_call {
                                                        pending_builtin_named_capture =
                                                            Some("ident".to_string());
                                                    }
                                                    RegexAtom::Group(RegexPattern::from_syntax(
                                                        RegexPatternSyntax {
                                                            tokens: vec![
                                                                RegexToken {
                                                                    atom: RegexAtom::CharClass(
                                                                        CharClass {
                                                                            items: vec![
                                                                            ClassItem::NamedBuiltin(
                                                                                "alpha".to_string(),
                                                                            ),
                                                                        ],
                                                                            negated: false,
                                                                        },
                                                                    ),
                                                                    quant: RegexQuant::One,
                                                                    named_capture: None,
                                                                    hash_capture: None,
                                                                    secondary_named_capture: None,
                                                                    force_list_capture: false,
                                                                    ratchet: false,
                                                                    frugal: false,
                                                                    separator: None,
                                                                    from_runtime_interpolation:
                                                                        false,
                                                                    subrule_call_capture: false,
                                                                    sym_literal_capture: false,
                                                                    keeps_backtracking: false,
                                                                },
                                                                RegexToken {
                                                                    atom: RegexAtom::CharClass(
                                                                        CharClass {
                                                                            items: vec![
                                                                            ClassItem::NamedBuiltin(
                                                                                "alnum".to_string(),
                                                                            ),
                                                                        ],
                                                                            negated: false,
                                                                        },
                                                                    ),
                                                                    quant: RegexQuant::ZeroOrMore,
                                                                    named_capture: None,
                                                                    hash_capture: None,
                                                                    secondary_named_capture: None,
                                                                    force_list_capture: false,
                                                                    ratchet: false,
                                                                    frugal: false,
                                                                    separator: None,
                                                                    from_runtime_interpolation:
                                                                        false,
                                                                    subrule_call_capture: false,
                                                                    sym_literal_capture: false,
                                                                    keeps_backtracking: false,
                                                                },
                                                            ],
                                                            anchor_start: false,
                                                            anchor_end: false,
                                                            ignore_case,
                                                            ignore_mark,
                                                            exact_mark: false,
                                                        },
                                                    ))
                                                }
                                                _ => {
                                                    // <sym> / <.sym> can only be used in a proto regex
                                                    // with :sym<> adverb — it should have been replaced
                                                    // by instantiate_token_pattern before reaching here
                                                    if class_name == "sym" {
                                                        PENDING_REGEX_ERROR.with(|e| {
                                                            *e.borrow_mut() = Some(
                                                                make_sym_outside_proto_error(),
                                                            );
                                                        });
                                                        return None;
                                                    }
                                                    // Check for longname aliases
                                                    if RegexParser::contains_longname_alias(trimmed)
                                                    {
                                                        PENDING_REGEX_ERROR.with(|e| {
                                                            *e.borrow_mut() = Some(
                                                                RegexParser::make_longname_alias_error(),
                                                            );
                                                        });
                                                        return None;
                                                    }
                                                    // No other characters are allowed after the
                                                    // initial identifier of a subrule assertion
                                                    // (S05). e.g. `<test*>`, `<test|>`, `<test&>`
                                                    // are malformed and must be rejected at compile
                                                    // time. Validate that the leading identifier is
                                                    // followed only by an allowed continuation
                                                    // (whitespace, `=`, `:`, `(`) or end of name.
                                                    if let Some(err) =
                                                        RegexParser::check_subrule_name_tail(
                                                            class_name,
                                                        )
                                                    {
                                                        PENDING_REGEX_ERROR.with(|e| {
                                                            *e.borrow_mut() = Some(err);
                                                        });
                                                        return None;
                                                    }
                                                    RegexAtom::Named(name.into())
                                                }
                                            }
                                        } // close else of grammar_overrides_builtin
                                    }
                                } // close word-alternation else
                            } // close else for code assertion special case
                        }
                    }
                    ')' if chars.peek() == Some(&'>') => {
                        chars.next();
                        RegexAtom::CaptureEndMarker
                    }
                    '(' => {
                        // Capture group: (...)
                        let (group_pattern, depth) =
                            Self::scan_regex_group_body(&mut chars, '(', ')');
                        // If depth > 0, the group was never closed — parse error
                        if depth > 0 {
                            PENDING_REGEX_ERROR.with(|e| {
                                *e.borrow_mut() = Some(make_unclosed_group_error('(', ')'));
                            });
                            return None;
                        }
                        // An empty capture group `()` is a null regex.
                        if group_pattern.trim().is_empty() {
                            PENDING_REGEX_ERROR
                                .with(|e| *e.borrow_mut() = Some(make_null_regex_error()));
                            return None;
                        }
                        let (alternatives, cap_is_sequential) =
                            RegexParser::split_top_level_alternation(&group_pattern);
                        // A trailing/interior empty branch inside the group (`(a|)`)
                        // is null; a leading empty branch is allowed (`(|a)`).
                        if alternatives.len() > 1
                            && let Some(err) = null_regex_if_empty_branch(&alternatives, true)
                        {
                            PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = Some(err));
                            return None;
                        }
                        let needs_capture_scope = ignore_case || sigspace || ratchet || ignore_mark;
                        // `(:!m …)` inside `:m`: a mark-exact level (#18847).
                        let mark_exact =
                            ignore_mark && RegexParser::group_opens_mark_exact(&group_pattern);
                        if alternatives.len() > 1 {
                            let mut alt_patterns = Vec::new();
                            for (alt_idx, alt) in alternatives.iter().enumerate() {
                                // A leading null alternative is ignored in Raku: `( || X )`
                                // and `( | X )` behave like `( X )`. Skip a whitespace/comment-only
                                // first alternative so it does not contribute a spurious
                                // empty-matching (and, under ratchet, empty-winning) branch.
                                if alt_idx == 0 && regex_branch_is_blank(alt) {
                                    continue;
                                }
                                let parsed_alt = if needs_capture_scope {
                                    let mut scoped = String::new();
                                    if ignore_case {
                                        scoped.push_str(":i ");
                                    }
                                    if sigspace {
                                        scoped.push_str(":s ");
                                    }
                                    if ratchet {
                                        scoped.push_str(":ratchet ");
                                    }
                                    if ignore_mark && !mark_exact {
                                        scoped.push_str(":m ");
                                    }
                                    if sigspace {
                                        scoped.push_str(alt);
                                    } else {
                                        scoped.push_str(alt.trim_end());
                                    }
                                    self.parse_regex_with_mode(&scoped, mode)
                                } else {
                                    self.parse_regex_with_mode(alt, mode)
                                };
                                if let Some(p) = parsed_alt {
                                    alt_patterns.push(if mark_exact {
                                        super::regex_parse_escape::mark_exact_level(p)
                                    } else {
                                        p
                                    });
                                }
                            }
                            if alt_patterns.len() == 1 {
                                // Only one real alternative remained after dropping the
                                // leading null: treat it as a plain (capturing) group.
                                RegexAtom::CaptureGroup(alt_patterns.into_iter().next().unwrap())
                            } else {
                                let group_atom = if cap_is_sequential {
                                    RegexAtom::SequentialAlternation(alt_patterns)
                                } else {
                                    try_collapse_alternation_to_charclass(&alt_patterns)
                                        .unwrap_or(RegexAtom::Alternation(alt_patterns))
                                };
                                let group_pat = RegexPattern::from_syntax(RegexPatternSyntax {
                                    tokens: vec![RegexToken {
                                        atom: group_atom,
                                        quant: RegexQuant::One,
                                        named_capture: None,
                                        hash_capture: None,
                                        secondary_named_capture: None,
                                        force_list_capture: false,
                                        ratchet: false,
                                        frugal: false,
                                        separator: None,
                                        from_runtime_interpolation: false,
                                        subrule_call_capture: false,
                                        sym_literal_capture: false,
                                        keeps_backtracking: false,
                                    }],
                                    anchor_start: false,
                                    anchor_end: false,
                                    ignore_case,
                                    ignore_mark: ignore_mark && !mark_exact,
                                    exact_mark: false,
                                });
                                RegexAtom::CaptureGroup(group_pat)
                            }
                        } else {
                            let parsed_group = if needs_capture_scope {
                                let mut scoped = String::new();
                                if ignore_case {
                                    scoped.push_str(":i ");
                                }
                                if sigspace {
                                    scoped.push_str(":s ");
                                }
                                if ratchet {
                                    scoped.push_str(":ratchet ");
                                }
                                if ignore_mark {
                                    scoped.push_str(":m ");
                                }
                                if sigspace {
                                    scoped.push_str(&group_pattern);
                                } else {
                                    scoped.push_str(group_pattern.trim_end());
                                }
                                self.parse_regex_with_mode(&scoped, mode)
                            } else {
                                self.parse_regex_with_mode(&group_pattern, mode)
                            };
                            if let Some(p) = parsed_group {
                                RegexAtom::CaptureGroup(if mark_exact {
                                    super::regex_parse_escape::mark_exact_level(p)
                                } else {
                                    p
                                })
                            } else {
                                continue;
                            }
                        }
                    }
                    '[' => {
                        // In Raku regex, [...] is a non-capturing group (alternation)
                        // Parse as alternation: [a|b|c]. It reads its body by exactly
                        // the rules `( ... )` does, so it uses the same scanner: a
                        // quoted `]` is a literal (`[[ ']' x ]]`), and so is one
                        // inside a character class (`[<[.)]>]`). Scanning brackets
                        // raw made a quoted `]` close the group one level down,
                        // which is why `Code::Coverable` (and `Code::Coverage` /
                        // `Test::Coverage` through it) failed at the `while` FAR
                        // above the regex that actually broke (#7954).
                        let (group_pattern, depth) =
                            Self::scan_regex_group_body(&mut chars, '[', ']');
                        if depth > 0 {
                            PENDING_REGEX_ERROR.with(|e| {
                                *e.borrow_mut() = Some(make_unclosed_group_error('[', ']'));
                            });
                            return None;
                        }
                        // An empty non-capturing group `[]` is a null regex.
                        if group_pattern.trim().is_empty() {
                            PENDING_REGEX_ERROR
                                .with(|e| *e.borrow_mut() = Some(make_null_regex_error()));
                            return None;
                        }
                        // Parse the group as top-level alternation, including `||`.
                        let (alternatives, bracket_is_sequential) =
                            RegexParser::split_top_level_alternation(&group_pattern);
                        // Raku keeps a leading inline `:i` modifier active for the
                        // whole bracketed alternation (`[:i'first-'[...]|before|after]`),
                        // not only for the first branch.  Each branch is parsed as
                        // a separate pattern below, so carry that leading scope into
                        // the other branches explicitly.
                        let bracket_ignore_case = {
                            let body = group_pattern.trim_start();
                            body.strip_prefix(":ignorecase")
                                .or_else(|| body.strip_prefix(":i"))
                                .is_some_and(|rest| {
                                    rest.is_empty()
                                        || rest.starts_with(|c: char| {
                                            !c.is_ascii_alphanumeric() && c != '_'
                                        })
                                })
                        };
                        // A trailing/interior empty branch inside the group (`[a|]`)
                        // is null; a leading empty branch is allowed (`[|a]`).
                        if alternatives.len() > 1
                            && let Some(err) = null_regex_if_empty_branch(&alternatives, true)
                        {
                            PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = Some(err));
                            return None;
                        }
                        let needs_scope = ignore_case
                            || bracket_ignore_case
                            || sigspace
                            || ratchet
                            || ignore_mark;
                        // `[:!m …]` inside `:m`: a mark-exact level, all of
                        // whose branches compare marks (#18847).
                        let mark_exact =
                            ignore_mark && RegexParser::group_opens_mark_exact(&group_pattern);
                        if alternatives.len() > 1 {
                            let mut alt_patterns = Vec::new();
                            for (alt_idx, alt) in alternatives.iter().enumerate() {
                                // A leading null alternative is ignored in Raku: `[ || X ]`
                                // and `[ | X ]` behave like `[ X ]`. Skip a whitespace/comment-only
                                // first alternative so it does not contribute a spurious
                                // empty-matching (and, under ratchet, empty-winning) branch.
                                if alt_idx == 0 && regex_branch_is_blank(alt) {
                                    continue;
                                }
                                let parsed_alt = if needs_scope {
                                    let mut scoped = String::new();
                                    if ignore_case || bracket_ignore_case {
                                        scoped.push_str(":i ");
                                    }
                                    if sigspace {
                                        scoped.push_str(":s ");
                                    }
                                    if ratchet {
                                        scoped.push_str(":ratchet ");
                                    }
                                    if ignore_mark && !mark_exact {
                                        scoped.push_str(":m ");
                                    }
                                    // In sigspace mode, preserve trailing whitespace so it
                                    // becomes \s* — needed for quantified groups.
                                    if sigspace {
                                        scoped.push_str(alt);
                                    } else {
                                        scoped.push_str(alt.trim_end());
                                    }
                                    self.parse_regex_with_mode(&scoped, mode)
                                } else {
                                    self.parse_regex_with_mode(alt, mode)
                                };
                                if let Some(p) = parsed_alt {
                                    alt_patterns.push(if mark_exact {
                                        super::regex_parse_escape::mark_exact_level(p)
                                    } else {
                                        p
                                    });
                                }
                            }
                            if alt_patterns.len() == 1 {
                                // Only one real alternative remained after dropping the
                                // leading null: treat it as a plain non-capturing group.
                                RegexAtom::Group(alt_patterns.into_iter().next().unwrap())
                            } else {
                                let atom = if bracket_is_sequential {
                                    RegexAtom::SequentialAlternation(alt_patterns)
                                } else {
                                    try_collapse_alternation_to_charclass(&alt_patterns)
                                        .unwrap_or(RegexAtom::Alternation(alt_patterns))
                                };
                                if mark_exact {
                                    // One exact level around the whole choice, which
                                    // a collapse into a character class keeps.
                                    let mut group = RegexPattern::single_token(atom);
                                    group.ignore_case = ignore_case || bracket_ignore_case;
                                    RegexAtom::Group(super::regex_parse_escape::mark_exact_level(
                                        group,
                                    ))
                                } else {
                                    atom
                                }
                            }
                        } else {
                            let parsed_group = if needs_scope {
                                let mut scoped = String::new();
                                if ignore_case {
                                    scoped.push_str(":i ");
                                }
                                if sigspace {
                                    scoped.push_str(":s ");
                                }
                                if ratchet {
                                    scoped.push_str(":ratchet ");
                                }
                                if ignore_mark {
                                    scoped.push_str(":m ");
                                }
                                if sigspace {
                                    scoped.push_str(&group_pattern);
                                } else {
                                    scoped.push_str(group_pattern.trim_end());
                                }
                                self.parse_regex_with_mode(&scoped, mode)
                            } else {
                                self.parse_regex_with_mode(&group_pattern, mode)
                            };
                            if let Some(p) = parsed_group {
                                RegexAtom::Group(if mark_exact {
                                    super::regex_parse_escape::mark_exact_level(p)
                                } else {
                                    p
                                })
                            } else {
                                continue;
                            }
                        }
                    }
                    '{' => {
                        // Code block in regex: { ... }
                        let code = read_code_block_body(chars.by_ref());
                        // Validate mode: an embedded code block may not have a
                        // statement that is a bare attribute (`{ $!attr }`,
                        // `{ 1; $!attr }`); using one in a larger expression
                        // (`{ say $!attr }`) is fine, as in rakudo.
                        if mode == RegexParseMode::Validate
                            && let Some(symbol) = find_bare_attribute_statement(&code)
                        {
                            PENDING_REGEX_ERROR.with(|e| {
                                *e.borrow_mut() = Some(make_attribute_regex_error(&symbol))
                            });
                            return None;
                        }
                        // Detect P5-style {N,M} or {N,} quantifiers
                        let trimmed_code = code.trim();
                        if !trimmed_code.is_empty() {
                            let is_p5_quant =
                                if let Some((left, right)) = trimmed_code.split_once(',') {
                                    left.trim().chars().all(|c| c.is_ascii_digit())
                                        && !left.trim().is_empty()
                                        && (right.is_empty()
                                            || right.trim().chars().all(|c| c.is_ascii_digit()))
                                } else {
                                    false
                                };
                            if is_p5_quant {
                                PENDING_REGEX_ERROR.with(|e| {
                                    *e.borrow_mut() = Some(RuntimeError::obsolete(
                                        "{N,M} as general quantifier",
                                        "** N..M (or ** N..*)",
                                    ));
                                });
                                return None;
                            }
                        }
                        crate::regex_syntax::parse_state::note_regex_code_lowered();
                        RegexAtom::CodeAssertion {
                            code,
                            negated: false,
                            is_assertion: false,
                            body: None,
                            code_cache_id: 0,
                        }
                    }
                    '~' => RegexAtom::TildeMarker,
                    other => {
                        // Validate mode: an unhandled non-identifier glyph here is an
                        // unrecognized regex metacharacter (e.g. `-`, `!`, `;`). The
                        // validator accepts `=`, `,`, `|`, `&` as bare metacharacters
                        // (residual alternation/conjunction markers); `.`, `~`, `«`,
                        // `»` are handled in their own arms above. Reproduces the
                        // former validator's UnrecognizedMetachar check.
                        // A combining mark is never an atom of its own in
                        // Rakudo's grapheme-level grammar — it is part of the
                        // literal grapheme its base character starts — so it is
                        // not a metacharacter either. `merge_grapheme_literal_tokens`
                        // re-joins it with that base below.
                        if mode == RegexParseMode::Validate
                            && !other.is_alphanumeric()
                            && other != '_'
                            && !unicode_normalization::char::is_combining_mark(other)
                            && !matches!(other, '=' | ',' | '|' | '&')
                        {
                            // If an earlier sorrow was already recorded for this
                            // pattern (e.g. a malformed `**` range), this metachar is
                            // a follow-on sorrow rather than the top-level error: the
                            // fatal panic becomes "couldn't find final '/'", and both
                            // sorrows are bundled into the resulting X::Comp::Group.
                            let has_sorrows = REGEX_SORROWS.with(|s| !s.borrow().is_empty());
                            if other == '%' && !has_sorrows {
                                let separator = if chars.peek() == Some(&'%') {
                                    "%%"
                                } else {
                                    "%"
                                };
                                PENDING_REGEX_ERROR.with(|e| {
                                    *e.borrow_mut() =
                                        Some(make_missing_quantifier_error(separator));
                                });
                            } else if has_sorrows {
                                push_regex_sorrow(unrecognized_metachar_exception(other));
                                let mut panic_err = RuntimeError::new(
                                    "Unable to parse regex; couldn't find final '/'",
                                );
                                panic_err.exception =
                                    Some(Box::new(regex_unparseable_panic_value()));
                                PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = Some(panic_err));
                            } else {
                                PENDING_REGEX_ERROR.with(|e| {
                                    *e.borrow_mut() = Some(make_unrecognized_metachar_error(other));
                                });
                            }
                            return None;
                        }
                        RegexAtom::Literal(other)
                    }
                }
            };
            let mut quant = RegexQuant::One;
            // In Raku regex, whitespace between an atom and its quantifier is
            // insignificant -- except under `:sigspace`, where it is a `<.ws>`
            // matched after the atom in every iteration (`<alpha> +% \,`
            // repeats `<alpha><.ws>`; Rakudo's `sigmaybe`).
            let mut ws_before_quant = false;
            let blank_before_quant = chars.peek().is_some_and(|ch| ch.is_whitespace());
            {
                let mut lookahead = chars.clone();
                while lookahead.peek().is_some_and(|ch| ch.is_whitespace()) {
                    lookahead.next();
                }
                if lookahead
                    .peek()
                    .is_some_and(|ch| *ch == '*' || *ch == '+' || *ch == '?')
                {
                    // Consume the whitespace before the quantifier
                    ws_before_quant = sigspace && chars.peek().is_some_and(|ch| ch.is_whitespace());
                    while chars.peek().is_some_and(|ch| ch.is_whitespace()) {
                        chars.next();
                    }
                }
            }
            // `<<*`: a word boundary matches no text to repeat. A quantifier
            // set off by whitespace is accepted, as for the other anchors.
            if mode == RegexParseMode::Validate
                && matches!(
                    atom,
                    RegexAtom::LeftWordBoundary | RegexAtom::RightWordBoundary
                )
                && !blank_before_quant
                && matches!(chars.peek(), Some('*' | '+' | '?'))
            {
                PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = Some(make_non_quantifiable_error()));
                return None;
            }
            let mut starstar_frugal = false;
            let mut starstar_ratchet = false;
            let mut starstar_greedy = false;
            if let Some(q) = chars.peek().copied() {
                quant = match q {
                    '*' => {
                        chars.next();
                        if chars.peek() == Some(&'*') {
                            // `**` quantifier: parse count or range
                            chars.next();
                            // Handle the greediness modifier: `**?` is frugal
                            // (non-greedy); `**!` is the explicit greedy marker
                            // (the same as a bare `**`, but written out).
                            // `**:?` / `**:!` spell the same modifiers
                            // with a colon, and blanks may come before it
                            // (`** :? 3`).
                            while chars.peek().is_some_and(|ch| ch.is_whitespace()) {
                                chars.next();
                            }
                            let mut colon = chars.clone();
                            if colon.next() == Some(':') {
                                // `**:` alone commits to the repetitions.
                                starstar_ratchet = !matches!(colon.peek(), Some('?' | '!'));
                                chars = colon;
                            }
                            starstar_frugal = match chars.peek() {
                                Some(&'?') => {
                                    chars.next();
                                    true
                                }
                                Some(&'!') => {
                                    chars.next();
                                    starstar_greedy = true;
                                    false
                                }
                                _ => false,
                            };
                            // Skip whitespace after ** or **?
                            while chars.peek().is_some_and(|ch| ch.is_whitespace()) {
                                chars.next();
                            }
                            if chars.peek() == Some(&'{') {
                                // `** {code}` — code block quantifier
                                chars.next(); // skip '{'
                                let code = read_code_block_body(chars.by_ref());
                                crate::regex_syntax::parse_state::note_regex_code_lowered();
                                RegexQuant::RepeatCode(code)
                            } else {
                                // Parse the count/range: N, N..M, N..*, with
                                // optional exclusion markers (^) and underscore
                                // separators in numeric literals.
                                // The digits may be any decimal script's
                                // (`a**۳` is `a**3`, as in rakudo).
                                let mut count_str = String::new();
                                while let Some(ch) = chars.peek().and_then(|ch| {
                                    crate::ucd::numeric::unicode_decimal_digit_ascii(*ch).or_else(
                                        || matches!(ch, '.' | '*' | '^' | '_').then_some(*ch),
                                    )
                                }) {
                                    chars.next();
                                    count_str.push(ch);
                                }
                                // A `** N..M` range whose upper endpoint is not a
                                // digit / `*` / `^` (e.g. a negative literal
                                // `1..-1`) is malformed. Record a `MalformedRange`
                                // sorrow and let parsing continue so the trailing
                                // metachar (`-`) and the unterminated regex panic
                                // are accumulated into one `X::Comp::Group`.
                                if mode == RegexParseMode::Validate
                                    && count_str.ends_with("..")
                                    && chars.peek().is_some_and(|ch| {
                                        !ch.is_ascii_digit() && *ch != '*' && *ch != '^'
                                    })
                                {
                                    push_regex_sorrow(malformed_range_exception());
                                }
                                if mode == RegexParseMode::Validate
                                    && let Some(err) = quantifier_count_error(&count_str)
                                {
                                    PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = Some(err));
                                    return None;
                                }
                                let (min, max) = RegexParser::parse_quantifier_range(&count_str);
                                RegexQuant::Repeat(min, max)
                            }
                        } else {
                            RegexQuant::ZeroOrMore
                        }
                    }
                    '+' => {
                        chars.next();
                        RegexQuant::OneOrMore
                    }
                    '?' => {
                        chars.next();
                        RegexQuant::ZeroOrOne
                    }
                    _ => RegexQuant::One,
                };
            }
            // Validate mode: a code block / code assertion / variable declaration
            // produces no match and cannot be quantified (e.g. `/ {}* /`,
            // `/ <?{1}>? /`). Reproduces the validator's NonQuantifiable check.
            if mode == RegexParseMode::Validate
                && !matches!(quant, RegexQuant::One)
                && matches!(
                    atom,
                    RegexAtom::CodeAssertion { .. } | RegexAtom::VarDecl { .. }
                )
            {
                PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = Some(make_non_quantifiable_error()));
                return None;
            }
            // Handle frugal (non-greedy) modifier: `*?`, `+?`, `??`
            let mut token_frugal = if starstar_frugal {
                true
            } else if !matches!(quant, RegexQuant::One) && chars.peek() == Some(&'?') {
                chars.next();
                true
            } else {
                false
            };
            // `*!`, `+!`, `?!`, `**!2`: explicit greedy marker, which also allows
            // backtracking into this quantifier even under `:ratchet`.
            let explicit_greedy = starstar_greedy
                || !token_frugal
                    && !matches!(quant, RegexQuant::One)
                    && chars.peek() == Some(&'!')
                    && {
                        chars.next();
                        true
                    };
            // Handle per-token backtracking control. `:` commits to this
            // token; `:!` allows backtracking and `:?` makes it frugal.
            // In Validate mode a `:` immediately followed by an identifier/digit
            // is a (possibly unrecognized) modifier such as `:11` — not a ratchet
            // control — so leave it for the `:` handler at the loop top to report
            // (reproduces the validator's `/00:11:22/` -> UnrecognizedModifier).
            // In any mode, a recognized inline modifier written right after
            // an atom (`/x:i<[ab]>/`) is that modifier, as in rakudo.
            let colon_is_modifier = chars.peek() == Some(&':') && {
                let mut la = chars.clone();
                la.next();
                if mode == RegexParseMode::Validate {
                    la.peek()
                        .is_some_and(|ch| ch.is_alphanumeric() || *ch == '_')
                } else {
                    let rest: String = la.collect();
                    let (mut r, mut i, mut m, mut s) =
                        (ratchet, ignore_case, ignore_mark, sigspace);
                    rest.starts_with(|ch: char| ch.is_alphanumeric() || ch == '!')
                        && RegexParser::try_parse_inline_modifier(
                            &rest, &mut r, &mut i, &mut m, &mut s,
                        )
                        .is_some()
                }
            };
            // Only a plain `*`, `+` or `?` takes a `:` beside it: `**` has its
            // own before the count (`**: 2`), and `+?:` / `+!:` have decided.
            let quant_takes_colon = mode != RegexParseMode::Validate
                || matches!(quant, RegexQuant::One)
                || (!token_frugal
                    && !explicit_greedy
                    && matches!(
                        quant,
                        RegexQuant::ZeroOrMore | RegexQuant::OneOrMore | RegexQuant::ZeroOrOne
                    ));
            let has_sigil_alias =
                pending_named_capture.is_some() && !pending_named_capture_is_angle_alias;
            let mut colon_mark = None;
            let token_ratchet =
                if !colon_is_modifier && quant_takes_colon && chars.peek() == Some(&':') {
                    controls_taken = (
                        tokens.len() + 1,
                        usize::from(matches!(quant, RegexQuant::One)),
                    );
                    chars.next();
                    let commits = match chars.peek() {
                        Some('!') => {
                            chars.next();
                            false
                        }
                        Some('?') => {
                            chars.next();
                            token_frugal = true;
                            false
                        }
                        _ => true,
                    };
                    colon_mark = Some(commits);
                    commits
                } else if explicit_greedy {
                    false
                } else if starstar_ratchet {
                    true
                } else {
                    // Inherit the pattern-level :ratchet flag -- except for a
                    // term that significant whitespace follows under :sigspace.
                    // Rakudo wraps such a term with the `<.ws>` and ratchets that
                    // wrapper, not the term, so `rule { 'D' <id>? <v> }`
                    // backtracks out of `<id>` to let `<v>` match (ASN::Grammar's
                    // `'DEFAULT' <id-string>? <value>`), and `:s '(' [ <x>? ||
                    // <y> ] ')'` reaches `<y>` (#11162). An explicit `:` still
                    // commits (`<id>?: <v>` fails), and a sigil alias
                    // (`$<x>=<id>?`) ratchets the atom it binds itself.
                    ratchet
                        && (has_sigil_alias
                            || !Self::sigspace_term_backtracks(&atom, &quant, sigspace, &chars))
                };
            // `a? % ','` is `a ** 0..1 % ','`.
            if matches!(quant, RegexQuant::ZeroOrOne) && separator_follows(&chars) {
                quant = RegexQuant::Repeat(0, Some(1));
            }
            // Handle `%` / `%%` separator quantifier modifier, e.g.
            // `<thing>+ % ','`. Only meaningful for repeating quantifiers. The
            // separator is a single atom (the next atom in the stream); the rest
            // of the line is matched after the quantified group. `%%` permits an
            // optional trailing separator.
            let SeparatorParse {
                separator: token_separator,
                ws_after_quant,
            } = self.consume_repeat_separator(&mut chars, &quant, mode, sigspace, ratchet);
            // When both a user alias ($<name>=) and a builtin class name are pending,
            // the alias becomes the primary capture and the builtin name becomes secondary.
            // See the `'<'` arm: an aliased negated subrule assertion can never
            // produce a successful match in Rakudo.
            // A sigil alias on a spliced interpolation (`$<a>=$s`, the value
            // bracketed by the pre-pass) renames the interpolation, as for a
            // call: `@<a>=` lists it and a quantifier repeats it.
            let aliased_subrule_call = aliased_subrule_call
                || (in_non_declarative_interp
                    && pending_named_capture.is_some()
                    && !pending_named_capture_is_angle_alias
                    && matches!(atom, RegexAtom::Group(_)));
            let mut atom = if aliased_negated_subrule {
                RegexAtom::Named("!".into())
            } else {
                atom
            };
            if colon_mark == Some(true) {
                ratchet_transparent_group(&mut atom, ignore_case, ignore_mark);
            } else if !token_ratchet && ratchet {
                unratchet_transparent_group(&mut atom);
            }
            let keeps_backtracking = explicit_greedy || token_frugal || colon_mark == Some(false);
            // An alias spelled like the rule it names (`$<b>=<b>`) is that
            // rule's own capture, not a second one beside it.
            let user_alias = pending_named_capture.take().filter(|alias| {
                !(aliased_subrule_call
                    && matches!(&atom, RegexAtom::Named(n) if n.spec().lookup_name == *alias))
            });
            let user_alias_is_angle = pending_named_capture_is_angle_alias;
            pending_named_capture_is_angle_alias = false;
            let user_alias_is_array = pending_named_capture_is_array;
            pending_named_capture_is_array = false;
            let primary_is_user_alias = user_alias.is_some();
            let secondary_named = if primary_is_user_alias {
                // Alias takes precedence; builtin name (if any) becomes secondary capture.
                pending_builtin_named_capture.take()
            } else {
                None
            };
            // The name records a builtin subrule CALL (`<alpha>`, `<after x>`),
            // bare or under a sigil alias (`$<a>=<alpha>`, where the builtin
            // name is the secondary capture) -- see `subrule_call_capture`.
            let subrule_call_capture = secondary_named.is_some()
                || (!primary_is_user_alias && pending_builtin_named_capture.is_some());
            let primary_named = user_alias.or_else(|| pending_builtin_named_capture.take());
            // A proto-token candidate's `<sym>` expansion marks its capture
            // name (`SYM_LITERAL_CAPTURE_MARK`); a written alias cannot.
            let (primary_named, sym_literal_capture) = match primary_named {
                Some(name) => match name.strip_suffix(SYM_LITERAL_CAPTURE_MARK) {
                    Some(bare) => (Some(bare.to_string()), true),
                    None => (Some(name), false),
                },
                None => (None, false),
            };
            let hash_capture = pending_hash_capture.take();
            // A USER alias on a *quantified* atom (`$<x>=<[a..z]>*`, `$<x>=\w+`)
            // captures the WHOLE quantified span as a single Match (e.g. "abc"),
            // and a zero-width match still produces an (empty) capture — matching
            // Raku. mutsu's quantifier loop otherwise applies the named capture
            // per-iteration (yielding `[a, b, c]`) and drops the zero-match case.
            // Wrap the quantified atom in a non-capturing group so the named
            // capture sits on a `quant: One` token spanning the entire run.
            //
            // A *builtin subrule* (`<alpha>+`, `<digit>**3`) is the opposite: Raku
            // quantifies the subrule itself, producing a LIST with one Match per
            // repetition. So only wrap when the primary name is a user alias; a
            // bare builtin keeps its per-iteration captures via the quantifier loop.
            //
            // An *angle-bracket* alias of a char class / property (`<foo=[bao]>+`,
            // `<bar=:Letter>+`) is the builtin case, not the sigil case: Raku
            // quantifies the class per-iteration and yields a List, so it must NOT
            // be wrapped (only the sigil-prefix alias `$<foo>=...` wraps).
            //
            // A sigil alias on a *capturing group* (`$<x>=(\w)+`, `@<x>=(.(.))+`)
            // is ALSO the per-iteration-list case: Raku quantifies the group and
            // aliases each iteration's Match, so `$<x>` is a List of group Matches
            // (`[«a» «b» «c»]`), each preserving the group's inner captures. Only a
            // sigil alias on a non-grouping quantified atom (`$<x>=\w+`,
            // `$<x>=[\w]+`) wraps to capture the whole span as one Match.
            //
            // A sigil alias on a *subrule call* (`$<a>=<foo>+`, `$<a>=<.alpha>+`)
            // is the per-iteration case too: Rakudo's `subrule_alias` renames the
            // call (`a=foo`), so the quantifier repeats a capturing call and
            // `$<a>` is a List with one Match per iteration, like `$<foo>`.
            let wrap_named_quant = primary_is_user_alias
                && !user_alias_is_angle
                && !aliased_subrule_call
                && !matches!(atom, RegexAtom::CaptureGroup(_))
                && hash_capture.is_none()
                && matches!(
                    quant,
                    RegexQuant::ZeroOrMore
                        | RegexQuant::OneOrMore
                        | RegexQuant::Repeat(..)
                        | RegexQuant::RepeatCode(_)
                );
            // An `@<name>=` array-sigil alias only produces a List when the
            // aliased atom is itself a *capturing* construct — a capture group
            // (`@<x>=(\w)`) or a subrule call (`@<x>=<alpha>`, `@<x>=<myrule>`),
            // quantified or not. Aliasing a plain atom (metachar `@<x>=\w+`,
            // non-capturing group `@<x>=[\w]+`, or char class `@<x>=<[a..z]>`)
            // matches once and yields a single Match, exactly like the scalar
            // `$<name>=` form. `user_alias_is_array` alone (set for every
            // `@<name>=`) wrongly forced a List for these non-capturing atoms.
            // Decide here, from the original `atom` before it may be moved into a
            // wrapping group below. Builtin subrules like `<alpha>`/`<digit>`
            // parse as a `CharClass` atom but set a `secondary_named` capture, so
            // that presence is what distinguishes them from a raw `<[a..z]>`.
            let force_list_capture = user_alias_is_array
                && (matches!(atom, RegexAtom::CaptureGroup(_) | RegexAtom::Named(_))
                    || secondary_named.is_some()
                    || aliased_subrule_call);
            if has_sigil_alias {
                sigil_aliased = Some((tokens.len() + 1, wrap_named_quant));
            }
            if wrap_named_quant {
                let inner = RegexToken {
                    atom,
                    quant,
                    named_capture: None,
                    hash_capture: None,
                    secondary_named_capture: None,
                    force_list_capture: false,
                    ratchet: token_ratchet,
                    frugal: token_frugal,
                    // The alias names the whole separated span, so the
                    // separator stays on the quantified inner token.
                    separator: token_separator,
                    // ADR-0046 Slice 1: `runtime_value_atom` marks an atom
                    // built directly by `array_var_alternation_atom` (the
                    // `<@var>` form) or the `<$var>` regex-value reroute --
                    // neither has a text splice to wrap in
                    // `NON_DECLARATIVE_INTERP_MARK`, so they set this flag
                    // instead -- see the atom-building match above).
                    from_runtime_interpolation: in_non_declarative_interp || runtime_value_atom,
                    subrule_call_capture: false,
                    sym_literal_capture: false,
                    keeps_backtracking,
                };
                tokens.push(RegexToken {
                    atom: RegexAtom::Group(RegexPattern::from_syntax(RegexPatternSyntax {
                        tokens: vec![inner],
                        anchor_start: false,
                        anchor_end: false,
                        ignore_case,
                        ignore_mark,
                        exact_mark: false,
                    })),
                    quant: RegexQuant::One,
                    named_capture: primary_named,
                    hash_capture: None,
                    secondary_named_capture: secondary_named,
                    force_list_capture,
                    // The inner token already enforces ratchet semantics while the
                    // group is matched standalone: a greedy inner commits to its
                    // longest run (one candidate), while a FRUGAL inner must expose
                    // every admissible length so the following pattern can drive its
                    // growth (`$<to>=\S+? ','` inside a `token` grows to "perl6").
                    // Keeping the outer `One` wrapper ratcheted would drain those
                    // frugal candidates down to just the shortest and break growth,
                    // so relax the wrapper's ratchet for the frugal case.
                    ratchet: token_ratchet && !token_frugal,
                    frugal: token_frugal,
                    separator: None,
                    // The wrapping Group atom is structural, not itself a
                    // literal born from interpolation; the inner token above
                    // carries the real flag.
                    from_runtime_interpolation: false,
                    subrule_call_capture: false,
                    sym_literal_capture: false,
                    keeps_backtracking,
                });
            } else {
                tokens.push(RegexToken {
                    atom,
                    quant,
                    named_capture: primary_named,
                    hash_capture,
                    secondary_named_capture: secondary_named,
                    force_list_capture,
                    ratchet: token_ratchet,
                    frugal: token_frugal,
                    separator: token_separator,
                    // ADR-0046 Slice 1: `runtime_value_atom` marks an atom
                    // built directly by `array_var_alternation_atom` (the
                    // `<@var>` form) or the `<$var>` regex-value reroute --
                    // neither has a text splice to wrap in
                    // `NON_DECLARATIVE_INTERP_MARK`, so they set this flag
                    // instead -- see the atom-building match above).
                    from_runtime_interpolation: in_non_declarative_interp || runtime_value_atom,
                    subrule_call_capture,
                    sym_literal_capture,
                    keeps_backtracking,
                });
            }
            if ws_before_quant && let Some(last) = tokens.last_mut() {
                // A whole-span alias wraps the quantified token in a group;
                // the per-item `<.ws>` belongs to that inner quantified token.
                let target = match &mut last.atom {
                    RegexAtom::Group(inner)
                        if matches!(last.quant, RegexQuant::One) && inner.tokens.len() == 1 =>
                    {
                        &mut inner.tokens[0]
                    }
                    _ => last,
                };
                append_per_item_ws(target, ignore_case, ignore_mark);
            }
            if ws_after_quant {
                tokens.push(sigspace_ws_token(ratchet));
            }
            // A sigil alias binds one *quantified* atom (Rakudo's
            // `$<name>=<quantified_atom>`), so a second quantifier after an
            // already-quantified aliased atom quantifies the whole alias:
            // `$<w>=.*? +%% X` is `[$<w>=.*?]+ %% X`, and `$<w>` is a List
            // with one Match per iteration (CSS::Writer's README splitter).
            if primary_is_user_alias
                && !user_alias_is_angle
                && !matches!(quant_of_alias_token(tokens.last()), RegexQuant::One)
                && let Some((outer_quant, outer_frugal, outer_commits)) =
                    try_consume_quantifier(&mut chars)
            {
                let SeparatorParse {
                    separator,
                    ws_after_quant,
                } = self.consume_repeat_separator(
                    &mut chars,
                    &outer_quant,
                    mode,
                    sigspace,
                    ratchet,
                );
                let aliased = tokens.pop().expect("aliased token was just pushed");
                tokens.push(RegexToken {
                    atom: RegexAtom::Group(RegexPattern::from_syntax(RegexPatternSyntax {
                        tokens: vec![aliased],
                        anchor_start: false,
                        anchor_end: false,
                        ignore_case,
                        ignore_mark,
                        exact_mark: false,
                    })),
                    quant: outer_quant,
                    named_capture: None,
                    hash_capture: None,
                    secondary_named_capture: None,
                    force_list_capture: false,
                    ratchet: outer_commits.unwrap_or(ratchet),
                    frugal: outer_frugal,
                    separator,
                    from_runtime_interpolation: false,
                    subrule_call_capture: false,
                    sym_literal_capture: false,
                    keeps_backtracking: false,
                });
                if ws_after_quant {
                    tokens.push(sigspace_ws_token(ratchet));
                }
            }
        }
        let (tokens, ws_barriers) =
            fold_modes.scope_tokens(tokens, ws_barriers, &mut ignore_case, &mut ignore_mark);
        let tokens = merge_grapheme_literal_tokens(tokens, &ws_barriers);
        let tokens = match rewrite_tilde_tokens(tokens, ignore_case, ignore_mark) {
            Ok(tokens) => tokens,
            Err(err) => {
                PENDING_REGEX_ERROR.with(|e| {
                    *e.borrow_mut() = Some(err);
                });
                return None;
            }
        };
        Some(RegexPattern::from_syntax(RegexPatternSyntax {
            tokens,
            anchor_start,
            anchor_end,
            ignore_case,
            ignore_mark,
            exact_mark: false,
        }))
    }
}

/// The position of a literal `<at(N)>` assertion body (`at(N)`, `.at(N)`,
/// `?at(N)`, `?.at(N)`), or `None` for any other assertion.
// Cost: O(n), n = length of the assertion body.
fn at_position(body: &str) -> Option<usize> {
    let body = body.strip_prefix('?').unwrap_or(body);
    let body = body.strip_prefix('.').unwrap_or(body);
    body.strip_prefix("at(")?
        .strip_suffix(')')?
        .trim()
        .parse::<usize>()
        .ok()
}

/// The length of `IDENT` when the angle assertion at `chars` (just past its
/// `<`) reads `IDENT=` followed by an assertion that is no plain call: a
/// `?`/`!` assertion or another alias (`<x=?before a>`, `<x=y=alpha>`).
// Cost: O(n), n = the length of the alias name.
fn angle_alias_over_assertion(chars: &std::iter::Peekable<std::str::Chars>) -> Option<usize> {
    let mut la = chars.clone();
    let first = la.next()?;
    if !(first.is_alphabetic() || first == '_') {
        return None;
    }
    let mut len = 1;
    loop {
        match la.next()? {
            '=' => break,
            ch if ch.is_alphanumeric() || matches!(ch, '_' | '-' | '\'') => len += 1,
            _ => return None,
        }
    }
    let next = la.next()?;
    if matches!(next, '?' | '!') && la.peek() != Some(&'[') && la.peek() != Some(&':') {
        return Some(len);
    }
    if next.is_alphabetic() || next == '_' {
        for ch in la {
            match ch {
                '=' => return Some(len),
                ch if ch.is_alphanumeric() || matches!(ch, '_' | '-') => {}
                _ => return None,
            }
        }
    }
    None
}
