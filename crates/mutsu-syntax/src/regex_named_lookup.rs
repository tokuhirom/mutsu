//! Runtime-free syntax facts for a named regex atom.
//!
//! The structural regex parser and the matcher share these parsed names.
//! Neither the parsed spec nor its memo consults an Interpreter.

/// The capture-name prefix of a silent action marker: a `<.name>` subrule
/// whose grammar action method (and its descendants') must still fire. The
/// prefix is a control character that can never appear in a real capture
/// name, so marker entries never collide with user captures.
pub const SILENT_ACTION_MARKER_PREFIX: &str = "\u{1}silent\u{1}";
use std::cell::RefCell;
use std::sync::Arc;

thread_local! {
    static NAMED_LOOKUP_SPEC_CACHE: RefCell<rustc_hash::FxHashMap<String, Arc<NamedRegexLookupSpec>>> =
        RefCell::new(rustc_hash::FxHashMap::default());
}

pub const INTERP_CALL_MARK: char = '\u{4}';

/// The start of the name a regex of an interpolated list is called by.
pub const LISTED_REGEX: &str = "__mutsu_listed_regex_";

const INTERP_CASE_PLAIN: char = '-';
const INTERP_CASE_I: char = 'i';
const INTERP_CASE_M: char = 'm';
const INTERP_CASE_IM: char = 'b';

/// How a non-`Regex` value of an interpolation call matches: the enclosing
/// pattern's `:i` / `:m` at the atom, which a literal splice would have
/// inherited.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct InterpCallCase {
    pub ignore_case: bool,
    pub ignore_mark: bool,
}

impl InterpCallCase {
    // Cost: O(1).
    fn flag(self) -> char {
        match (self.ignore_case, self.ignore_mark) {
            (false, false) => INTERP_CASE_PLAIN,
            (true, false) => INTERP_CASE_I,
            (false, true) => INTERP_CASE_M,
            (true, true) => INTERP_CASE_IM,
        }
    }
}

/// The call atom text for `$name` under an alias (see the module doc).
// Cost: O(n), n = the name's length.
pub fn interp_call_text(name: &str, case: InterpCallCase) -> String {
    let mut text = String::with_capacity(name.len() + 3);
    text.push(INTERP_CALL_MARK);
    text.push(case.flag());
    text.push('$');
    text.push_str(name);
    text
}

/// The atom text of the call `name` of an interpolated value
/// (`NamedRegexLookupSpec::alias_case`) under `:ignoremark` as well.
// Cost: O(n), n = the length of the text.
pub fn markless_alias_text(name: &str) -> String {
    let Some((lhs, rhs)) = name.split_once('=') else {
        return name.to_string();
    };
    let (case, rhs) = split_alias_case(rhs.trim());
    let case = InterpCallCase {
        ignore_mark: true,
        ..case
    };
    format!("{lhs}={INTERP_CALL_MARK}{}{rhs}", case.flag())
}

/// An alias target without its case mark ([`markless_alias_text`]).
// Cost: O(1).
fn split_alias_case(rhs: &str) -> (InterpCallCase, &str) {
    let marked = rhs.strip_prefix(INTERP_CALL_MARK).and_then(|marked| {
        let mut chars = marked.chars();
        Some((case_of_flag(chars.next()?)?, chars.as_str()))
    });
    marked.unwrap_or((InterpCallCase::default(), rhs))
}

// Cost: O(1).
fn case_of_flag(flag: char) -> Option<InterpCallCase> {
    let (ignore_case, ignore_mark) = match flag {
        INTERP_CASE_PLAIN => (false, false),
        INTERP_CASE_I => (true, false),
        INTERP_CASE_M => (false, true),
        INTERP_CASE_IM => (true, true),
        _ => return None,
    };
    Some(InterpCallCase {
        ignore_case,
        ignore_mark,
    })
}

/// Split an interpolation call's atom text into its case flags and the
/// variable's sigiled name (`$name`); `None` for any other call text.
// Cost: O(1).
pub fn parse_interp_call_text(text: &str) -> Option<(InterpCallCase, &str)> {
    let rest = text.strip_prefix(INTERP_CALL_MARK)?;
    let mut chars = rest.chars();
    let case = case_of_flag(chars.next()?)?;
    let name = chars.as_str();
    name.starts_with('$').then_some((case, name))
}

#[derive(Clone)]
pub struct NamedRegexLookupSpec {
    pub silent: bool,
    pub token_lookup: bool,
    pub lookup_name: String,
    /// [`Self::lookup_name`] interned. The spec itself is memoized per atom
    /// text, so this interns once per distinct `<subrule>` atom in the program
    /// rather than once per call — the left-recursion key is built from it on
    /// every subrule call at every position
    /// ([#7576](https://github.com/tokuhirom/mutsu/issues/7576)).
    pub lookup_sym: crate::symbol::Symbol,
    /// The name grammar actions are dispatched under: the called rule's own
    /// name, without the package a qualified call (`<.Pkg::rule>`) names it
    /// through.
    pub action_sym: crate::symbol::Symbol,
    /// The hidden capture key a silent call (`<.rule>`) files its node under
    /// (`SILENT_ACTION_MARKER_PREFIX` + [`Self::lookup_name`]), interned with
    /// the spec so no subrule call has to `format!` and re-intern it
    /// ([#9286](https://github.com/tokuhirom/mutsu/issues/9286)).
    pub silent_marker_sym: crate::symbol::Symbol,
    pub capture_name: Option<String>,
    /// [`Self::capture_name`] interned, `None` when the atom carries no alias.
    /// Interned with the spec (once per distinct `<subrule>` atom) rather than
    /// per candidate: `build_named_candidates_from_inner` files every matched
    /// subrule under this name, so interning it there re-hashed the same string
    /// once per capture -- 37,012 interns on a 60-row YAML parse
    /// ([#7576](https://github.com/tokuhirom/mutsu/issues/7576)).
    pub capture_sym: Option<crate::symbol::Symbol>,
    pub arg_exprs: Vec<String>,
    /// When true, the alias replaces the original capture name (dot-call alias).
    /// `<foo=.alpha>` sets this to true; `<foo=alpha>` leaves it false.
    pub alias_replaces_original: bool,
    /// An aliased match-time `$var` atom (`$<a>=$var`) lowered to a call of
    /// the variable's value, with the case flags its literal matches under
    /// (see `regex_alias_var_call`); `None` for every written call.
    pub interp_call: Option<InterpCallCase>,
    /// For a call of an interpolated value under an alias (`<name=$var>`,
    /// `<name={ code }>` and the contextualizers), what its text says of the
    /// `:i` / `:m` around it ([`markless_alias_text`]); `None` for any other
    /// call.
    pub alias_case: Option<InterpCallCase>,
    /// A call that stands for a regex of an interpolated list
    /// ([`LISTED_REGEX`]): its captures are the list's own.
    pub splices_captures: bool,
}

impl NamedRegexLookupSpec {
    /// Whether the call is a method of the cursor: `<.name>` or
    /// `<alias=.name>`. rakudo never looks for a lexical regex then.
    // Cost: O(1).
    pub fn is_method_call(&self) -> bool {
        !self.token_lookup && (self.silent || self.alias_replaces_original)
    }
}

/// The rule name an action is dispatched under for a call spelled
/// `lookup_name`: `Pkg::rule` reduces as `rule`, since the action belongs to the
/// rule, not to the package the call reached it through.
// Cost: O(n), n = the length of the name.
pub fn action_rule_symbol(lookup_name: &str) -> crate::symbol::Symbol {
    let sym = crate::symbol::Symbol::intern(lookup_name);
    // A `:sym<..>` suffix may itself hold `::`, which is not a package split.
    if lookup_name.contains('<') {
        sym
    } else {
        let rule = crate::qualified::unqualified_part(sym);
        // A bound body-lexical call (`Pkg::&name`, see
        // `lexical_tokens::bind_lexical_subrule_refs`) reduces as `name`.
        match rule.as_str().strip_prefix('&') {
            Some(bare) if rule != sym => crate::symbol::Symbol::intern(bare),
            _ => rule,
        }
    }
}

pub fn split_regex_arg_list(args: &str) -> Vec<String> {
    let mut parts = Vec::new();
    let mut start = 0usize;
    let mut paren_depth = 0usize;
    let mut bracket_depth = 0usize;
    let mut brace_depth = 0usize;
    let mut quote: Option<char> = None;
    let mut escaped = false;
    for (i, ch) in args.char_indices() {
        if let Some(q) = quote {
            if escaped {
                escaped = false;
            } else if ch == '\\' {
                escaped = true;
            } else if ch == q {
                quote = None;
            }
            continue;
        }
        match ch {
            '\'' | '"' => quote = Some(ch),
            '(' => paren_depth += 1,
            ')' => paren_depth = paren_depth.saturating_sub(1),
            '[' => bracket_depth += 1,
            ']' => bracket_depth = bracket_depth.saturating_sub(1),
            '{' => brace_depth += 1,
            '}' => brace_depth = brace_depth.saturating_sub(1),
            ',' if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 => {
                let part = args[start..i].trim();
                if !part.is_empty() {
                    parts.push(part.to_string());
                }
                start = i + 1;
            }
            _ => {}
        }
    }
    let tail = args[start..].trim();
    if !tail.is_empty() {
        parts.push(tail.to_string());
    }
    parts
}

/// Whether the `:` at byte `i` of a subrule target begins the bare `:ident`
/// colonpairs that end the rule's own name, rather than an argument list. Raku's `deflongname` takes
/// `name:ident` (no space either side, as in `<statement:if>` naming a proto
/// candidate) as one name; only `<name: args>` with the colon set off from
/// what follows passes arguments.
// Cost: O(n), n = length of the text after the colon.
pub fn colon_extends_name(text: &str, i: usize) -> bool {
    let prev_is_name_char = text[..i]
        .chars()
        .next_back()
        .is_some_and(|c| c.is_alphanumeric() || c == '_');
    // Only bare `:ident` parts up to the end: `<value:sym<number>>` keeps its
    // own `:sym<…>` handling, and `<name:a, b>` is not a name.
    let tail_is_bare_colonpairs = text[i + 1..].split(':').all(|part| {
        let mut chars = part.chars();
        chars.next().is_some_and(|c| c.is_alphabetic() || c == '_')
            && chars.all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
    });
    prev_is_name_char && tail_is_bare_colonpairs
}

pub fn find_top_level_call_colon(text: &str) -> Option<usize> {
    let mut paren_depth = 0usize;
    let mut bracket_depth = 0usize;
    let mut brace_depth = 0usize;
    let mut quote: Option<char> = None;
    let mut escaped = false;
    for (i, ch) in text.char_indices() {
        if let Some(q) = quote {
            if escaped {
                escaped = false;
            } else if ch == '\\' {
                escaped = true;
            } else if ch == q {
                quote = None;
            }
            continue;
        }
        match ch {
            '\'' | '"' => quote = Some(ch),
            '(' => paren_depth += 1,
            ')' => paren_depth = paren_depth.saturating_sub(1),
            '[' => bracket_depth += 1,
            ']' => bracket_depth = bracket_depth.saturating_sub(1),
            '{' => brace_depth += 1,
            '}' => brace_depth = brace_depth.saturating_sub(1),
            ':' if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 => {
                let prev_is_colon = i > 0 && text[..i].ends_with(':');
                let next_is_colon = text[i + 1..].starts_with(':');
                if !prev_is_colon && !next_is_colon && !colon_extends_name(text, i) {
                    return Some(i);
                }
            }
            _ => {}
        }
    }
    None
}

pub fn parse_regex_lookup_target(text: &str) -> (String, Vec<String>) {
    let trimmed = text.trim();
    // `<value:sym<number>>` names one candidate of a proto rule: the
    // `:sym<…>` is part of the rule's long name, not a `<name: args>`
    // argument colon.
    if let Some((name, rest)) = split_long_name(trimmed) {
        if rest.is_empty() {
            return (name, Vec::new());
        }
        if let Some(args) = long_name_args(rest) {
            return (name, split_regex_arg_list(args));
        }
    }
    if let Some(open) = trimmed.find('(')
        && trimmed.ends_with(')')
        && open < trimmed.len() - 1
    {
        let name = trimmed[..open].trim().to_string();
        let args = split_regex_arg_list(&trimmed[open + 1..trimmed.len() - 1]);
        return (name, args);
    }
    // `<name regex>`: the rest after the whitespace is a regex, passed as
    // the rule's one argument (`<r a>` is `<r(/a/)>`; #22991).
    if let Some((name, arg)) = regex_arg_call(trimmed) {
        return (name.to_string(), vec![arg]);
    }
    if let Some(colon_idx) = find_top_level_call_colon(trimmed) {
        // Don't split on colon that's part of a Unicode property prefix
        // (e.g., ":Letter", ":!Letter", "-:Letter"), not a method call colon.
        let is_unicode_prop_colon = colon_idx == 0
            || (colon_idx == 1 && trimmed.starts_with('-'))
            || (colon_idx == 1 && trimmed.starts_with('!'));
        if !is_unicode_prop_colon {
            let name = trimmed[..colon_idx].trim().to_string();
            let arg_src = trimmed[colon_idx + 1..].trim();
            let args = split_regex_arg_list(arg_src);
            return (name, args);
        }
    }
    (trimmed.to_string(), Vec::new())
}

/// The source of the arguments behind a long name: `("a")` and `: "a"`.
// Cost: O(1).
pub fn long_name_args(rest: &str) -> Option<&str> {
    match rest.strip_prefix(':') {
        Some(args) => args.starts_with(char::is_whitespace).then_some(args.trim()),
        None => rest.strip_prefix('(')?.strip_suffix(')'),
    }
}

/// `name regex` (`<r a>`): the rule's name and its argument as `rx`
/// source text, or `None` for any other shape. `before`/`after` keep their
/// own lookaround handling.
// Cost: O(n), n = length of the text.
fn regex_arg_call(text: &str) -> Option<(&str, String)> {
    let split = text.find(char::is_whitespace)?;
    let (name, rest) = (&text[..split], text[split..].trim());
    let mut chars = name.chars();
    let plain = chars.next().is_some_and(|c| c.is_alphabetic() || c == '_')
        && chars.all(|c| c.is_alphanumeric() || matches!(c, '_' | '-'));
    if !plain || rest.is_empty() || matches!(name, "before" | "after") {
        return None;
    }
    let delims = [('/', '/'), ('{', '}'), ('[', ']'), ('!', '!'), ('|', '|')];
    let (open, close) = delims
        .into_iter()
        .find(|(open, close)| !rest.contains(*open) && !rest.contains(*close))?;
    Some((name, format!("rx{open}{rest}{close}")))
}

pub fn is_interpolated_alias_target(rhs: &str) -> bool {
    (rhs.starts_with('{') && rhs.ends_with('}'))
        || rhs.strip_prefix('$').is_some_and(|rest| {
            rest.strip_prefix(['*', '?'])
                .unwrap_or(rest)
                .chars()
                .next()
                .is_some_and(|c| c.is_alphabetic() || c == '_')
                && !rest.contains(['(', ':', ' '])
        })
}

/// The code-block spelling of a `<name=$(EXPR)>` / `<name=@(EXPR)>`
/// alias target: the contextualizer's expression, run at match time like
/// `<name={ EXPR }>`.
// Cost: O(n), n = target length.
pub fn contextualizer_alias_code(rhs: &str) -> Option<String> {
    let inner = rhs
        .strip_prefix(['$', '@'])?
        .strip_prefix('(')?
        .strip_suffix(')')?;
    // The `@` form reads the value as a list, so a lazy `.grep` / `.map`
    // result is an alternation of its elements, not an unreified Seq.
    Some(if rhs.starts_with('@') {
        format!("{{(do {{ {inner} }}).list}}")
    } else {
        format!("{{$({inner})}}")
    })
}

/// The content of a `:sym<...>` (or `«...»` / `<<...>>`) adverb is word-quoted,
/// so surrounding whitespace is insignificant: `:sym<foo >` names the same
/// candidate as `:sym<foo>`. Trim it so a grammar token candidate whose sym
/// carries stray whitespace still matches its action method's `:sym<foo>`
/// (e.g. POFile's `token comment:sym<format-directive >` vs
/// `method comment:sym<format-directive>`). A whitespace-only symbol is left
/// verbatim so null-operator detection (`infix:< >`) still sees the spacing.
pub fn sym_adverb_inner(inner: &str) -> &str {
    let trimmed = inner.trim();
    if trimmed.is_empty() { inner } else { trimmed }
}

/// The value of a colon pair in a name, in its quotes. All three ways to quote
/// it give one name, as in rakudo: `x:sym«a»` and `x:sym<<a>>` name `x:sym<a>`,
/// and only a value with an angle bracket in it is written `«>»` (#24695).
// Cost: O(n), n = length of the value.
pub fn quoted_sym_adverb(inner: &str) -> String {
    let value = sym_adverb_inner(inner);
    if value.contains(['<', '>']) {
        format!("\u{ab}{value}\u{bb}")
    } else {
        format!("<{value}>")
    }
}

/// The name of the proto candidate that `text` calls (`value:sym<number>`,
/// `value:sym«number»`, `value:<number>`), as its declaration spells it; `None`
/// when `text` is no such name.
// Cost: O(n), n = length of the text.
pub fn sym_long_name(text: &str) -> Option<String> {
    let (name, rest) = split_long_name(text)?;
    rest.is_empty().then_some(name)
}

/// The name with a quoted colon pair (`value:sym<number>`) that `text` starts
/// with, as its declaration spells it, and what follows the name: nothing, or
/// the arguments of the call (`value:sym<number>("a")`).
// Cost: O(n), n = length of the text, besides the parse of a value in
// parentheses or brackets.
pub fn split_long_name(text: &str) -> Option<(String, &str)> {
    let word_end = |text: &str, colons: bool| {
        text.find(|c: char| {
            !(c.is_alphanumeric() || matches!(c, '_' | '-' | '\'') || (colons && c == ':'))
        })
        .unwrap_or(text.len())
    };
    // The head may be qualified (`G::value`) or hold a bare colon pair itself.
    let (head, mut rest) = text.split_at(word_end(text, true));
    let (first, key) = head.rsplit_once(':')?;
    if first.is_empty() || first.ends_with(':') {
        return None;
    }
    let mut name = head.to_string();
    let mut key = key;
    loop {
        let (value, after) = split_colonpair_value(rest, key)?;
        name.push_str(&quoted_sym_adverb(&value));
        rest = after;
        // `x:a<1>:b<2>`: one more colon pair with a value.
        let Some(next) = rest.strip_prefix(':') else {
            return Some((name, rest));
        };
        let (word, after) = next.split_at(word_end(next, false));
        if word.is_empty() || split_colonpair_value(after, word).is_none() {
            return Some((name, rest));
        }
        name.push(':');
        name.push_str(word);
        key = word;
        rest = after;
    }
}

/// A rule's name with its colon pairs taken apart: `statement:if` and
/// `x:sym<a>:b<2>`, the latter as [`sym_long_name`] spells it. `None` for a
/// name without one.
// Cost: O(n), n = length of the name.
pub fn split_name_colonpairs(name: &str) -> Option<(&str, Vec<NameColonpair<'_>>)> {
    let single = |at: &usize| !name[..*at].ends_with(':') && !name[at + 1..].starts_with(':');
    let colon = name
        .match_indices(':')
        .map(|(at, _)| at)
        .find(single)
        .filter(|at| *at > 0)?;
    let mut pairs = Vec::new();
    let mut rest = &name[colon..];
    while !rest.is_empty() {
        let pair = rest.strip_prefix(':')?;
        let end = pair
            .find(|c: char| !(c.is_alphanumeric() || matches!(c, '_' | '-' | '\'')))
            .unwrap_or(pair.len());
        let (key, after) = pair.split_at(end);
        let quoted = [('<', '>'), ('\u{ab}', '\u{bb}')]
            .into_iter()
            .find_map(|(open, close)| after.strip_prefix(open)?.split_once(close));
        if key.is_empty() && quoted.is_none() {
            return None;
        }
        pairs.push(NameColonpair {
            key,
            value: quoted.map(|(value, _)| value),
        });
        rest = quoted.map_or(after, |(_, rest)| rest);
    }
    Some((&name[..colon], pairs))
}

/// One colon pair of a rule's name.
pub struct NameColonpair<'a> {
    pub key: &'a str,
    /// The text in the quotes, `None` for a bare `:key`.
    pub value: Option<&'a str>,
}

impl NameColonpair<'_> {
    /// Whether this is a `:sym<word>`, which a regex tree keeps as the argument
    /// `sym<word>` of the call when it is the only pair of the name.
    // Cost: O(n), n = length of the value.
    pub fn is_sym_word(&self) -> bool {
        self.key == "sym"
            && self.value.is_some_and(|value| {
                !value.is_empty()
                    && !value.contains(|c: char| c.is_whitespace() || matches!(c, '<' | '>'))
            })
    }
}

/// Whether `name` is a rule's name that ends in `:key`, so that a quote after
/// it opens the value of a colon pair.
// Cost: O(n), n = length of the name.
pub fn ends_in_colonpair_key(name: &str) -> bool {
    let Some((head, key)) = name.rsplit_once(':') else {
        return false;
    };
    key.starts_with(|c: char| c.is_alphabetic() || c == '_')
        && head.ends_with(|c: char| c.is_alphanumeric() || matches!(c, '_' | '>' | '\u{bb}'))
        && !name.contains(|c: char| c.is_whitespace() || "()[]{}+\"$@".contains(c))
        && key
            .chars()
            .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
}

/// The length of the quoted value at the start of `rest`, quotes included, when
/// `name` before it is a rule's name that ends in `:key`.
// Cost: O(n), n = length of the name and of the value.
pub fn name_colonpair_value_len(name: &str, rest: &[char]) -> Option<usize> {
    if !ends_in_colonpair_key(name) {
        return None;
    }
    let close: &[char] = match rest {
        ['<', '<', ..] => &['>', '>'],
        ['<', ..] => &['>'],
        _ => &['\u{bb}'],
    };
    let from = close.len();
    let at = rest[from..].windows(from).position(|text| text == close)?;
    Some(from + at + from)
}

/// The quoted value of the colon pair `key` at the start of `text`, and what
/// follows it.
// Cost: O(n), n = length of the value, besides the parse of a value in
// parentheses or brackets.
fn split_colonpair_value<'a>(text: &'a str, key: &str) -> Option<(String, &'a str)> {
    for (open, close) in [("<<", ">>"), ("<", ">"), ("\u{ab}", "\u{bb}")] {
        if let Some(inner) = text.strip_prefix(open) {
            let (value, rest) = inner.split_once(close)?;
            return Some((value.to_string(), rest));
        }
    }
    if key.is_empty() || !text.starts_with(['(', '[']) {
        return None;
    }
    crate::parser::name_colonpair_value(text).map(|(rest, value)| (value, rest))
}

fn parse_named_regex_lookup_spec_uncached(name: &str) -> NamedRegexLookupSpec {
    // An aliased match-time `$var` (`regex_alias_var_call`): a silent call
    // of the variable's value, renamed by the alias on its token.
    if let Some((case, var)) = parse_interp_call_text(name) {
        let lookup_name = var.to_string();
        let lookup_sym = crate::symbol::Symbol::intern(&lookup_name);
        return NamedRegexLookupSpec {
            silent: true,
            token_lookup: true,
            silent_marker_sym: crate::symbol::Symbol::intern(&format!(
                "{}{}",
                SILENT_ACTION_MARKER_PREFIX, lookup_name
            )),
            action_sym: lookup_sym,
            lookup_sym,
            lookup_name,
            capture_sym: None,
            capture_name: None,
            arg_exprs: Vec::new(),
            alias_replaces_original: false,
            interp_call: Some(case),
            alias_case: None,
            splices_captures: false,
        };
    }
    let mut raw = name.trim();
    let mut silent = false;
    if let Some(stripped) = raw.strip_prefix('.') {
        silent = true;
        raw = stripped.trim();
    }
    let mut token_lookup = false;
    let mut capture_name = None;
    let mut alias_replaces_original = false;

    // Look for alias syntax <name=.subrule>, <name=&subrule>, <name=subrule>.
    // Only match `=` that is NOT part of `=>` (fat-arrow pair syntax in args)
    // and where the LHS is a simple identifier (no parens, which would indicate
    // we're inside an argument list like `<.foo(a => 1)>`).
    if let Some(eq_pos) = raw.find('=')
        && !raw[eq_pos + 1..].starts_with('>')
    {
        let lhs = raw[..eq_pos].trim();
        let (alias_case, rhs) = split_alias_case(raw[eq_pos + 1..].trim());
        // LHS must be a simple identifier (no parens, commas, colons, etc.)
        if !lhs.is_empty() && !lhs.contains('(') && !lhs.contains(',') && !lhs.contains(':') {
            if let Some(stripped) = rhs.strip_prefix('&') {
                // <name=&subrule> — call &subrule, capture under name
                capture_name = Some(lhs.to_string());
                raw = stripped.trim();
                token_lookup = true;
                silent = false;
                alias_replaces_original = true;
            } else if let Some(lookup_name) = Some(rhs)
                .filter(|r| is_interpolated_alias_target(r))
                .map(str::to_string)
                .or_else(|| contextualizer_alias_code(rhs))
                && lhs
                    .chars()
                    .all(|c| c.is_alphanumeric() || c == '_' || c == '-' || c == '\'')
            {
                // <name=$var> / <name={ code }> / <name=$(code)> /
                // <name=@(code)> — match the Regex the variable holds (or
                // the code returns) as an anonymous subrule and file it
                // under `name` only: there is no rule name for a second
                // slot. The target is kept whole (a code block may
                // contain `(`/`:`), so it bypasses
                // `parse_regex_lookup_target` below.
                let lookup_sym = crate::symbol::Symbol::intern(&lookup_name);
                return NamedRegexLookupSpec {
                    silent: false,
                    token_lookup: false,
                    silent_marker_sym: crate::symbol::Symbol::intern(&format!(
                        "{}{}",
                        SILENT_ACTION_MARKER_PREFIX, lookup_name
                    )),
                    lookup_name,
                    action_sym: lookup_sym,
                    lookup_sym,
                    capture_sym: Some(crate::symbol::Symbol::intern(lhs)),
                    capture_name: Some(lhs.to_string()),
                    arg_exprs: Vec::new(),
                    alias_replaces_original: true,
                    interp_call: None,
                    alias_case: Some(alias_case),
                    splices_captures: false,
                };
            } else if let Some(stripped) = rhs.strip_prefix('.') {
                // <name=.subrule> — call .subrule (non-capturing), capture under name
                capture_name = Some(lhs.to_string());
                raw = stripped.trim();
                silent = false;
                alias_replaces_original = true;
            } else {
                // <name=subrule> — call subrule, capture under name AND original
                capture_name = Some(lhs.to_string());
                raw = rhs;
                silent = false;
                alias_replaces_original = false;
            }
        }
    }
    if !token_lookup && let Some(stripped) = raw.strip_prefix('&') {
        raw = stripped.trim();
        token_lookup = true;
        silent = true;
    }

    let (lookup_name, arg_exprs) = parse_regex_lookup_target(raw);
    let splices_captures = lookup_name.starts_with(LISTED_REGEX);
    let lookup_sym = crate::symbol::Symbol::intern(&lookup_name);
    let silent_marker_sym =
        crate::symbol::Symbol::intern(&format!("{}{}", SILENT_ACTION_MARKER_PREFIX, lookup_name));
    NamedRegexLookupSpec {
        silent,
        token_lookup,
        action_sym: action_rule_symbol(&lookup_name),
        lookup_name,
        lookup_sym,
        silent_marker_sym,
        capture_sym: capture_name.as_deref().map(crate::symbol::Symbol::intern),
        capture_name,
        arg_exprs,
        alias_replaces_original,
        interp_call: None,
        alias_case: None,
        splices_captures,
    }
}

/// Parse a named atom once per distinct spelling, shared by every matching path.
// Cost: O(n) on the first spelling, n = atom text length; O(1) expected on a hit.
pub fn parse_named_regex_lookup_spec(name: &str) -> Arc<NamedRegexLookupSpec> {
    if let Some(hit) = NAMED_LOOKUP_SPEC_CACHE.with(|c| c.borrow().get(name).cloned()) {
        return hit;
    }
    let spec = Arc::new(parse_named_regex_lookup_spec_uncached(name));
    NAMED_LOOKUP_SPEC_CACHE.with(|c| {
        c.borrow_mut().insert(name.to_owned(), spec.clone());
    });
    spec
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn named_atom_syntax_keeps_capture_and_argument_shapes() {
        let plain = parse_named_regex_lookup_spec("word");
        assert_eq!(plain.lookup_name, "word");
        assert!(!plain.silent);
        assert!(plain.capture_name.is_none());

        let alias = parse_named_regex_lookup_spec("short=.Pkg::word");
        assert_eq!(alias.lookup_name, "Pkg::word");
        assert_eq!(alias.capture_name.as_deref(), Some("short"));
        assert!(alias.alias_replaces_original);
        assert_eq!(alias.action_sym.as_str(), "word");

        let args = parse_named_regex_lookup_spec("word('a,b', [1,2])");
        assert_eq!(args.lookup_name, "word");
        assert_eq!(args.arg_exprs, ["'a,b'", "[1,2]"]);

        let long = parse_named_regex_lookup_spec("value:sym<number>");
        assert_eq!(long.lookup_name, "value:sym<number>");
        for text in ["value:sym\u{ab}number\u{bb}", "value:sym<<number>>"] {
            assert_eq!(
                parse_named_regex_lookup_spec(text).lookup_name,
                "value:sym<number>"
            );
        }
        assert!(long.arg_exprs.is_empty());
    }

    #[test]
    fn interpolation_case_and_spec_cache_are_shared() {
        let text = interp_call_text(
            "rx",
            InterpCallCase {
                ignore_case: true,
                ignore_mark: true,
            },
        );
        let spec = parse_named_regex_lookup_spec(&text);
        assert_eq!(spec.lookup_name, "$rx");
        assert!(spec.interp_call.unwrap().ignore_case);
        assert!(spec.interp_call.unwrap().ignore_mark);
        assert!(Arc::ptr_eq(&spec, &parse_named_regex_lookup_spec(&text)));
    }
}
