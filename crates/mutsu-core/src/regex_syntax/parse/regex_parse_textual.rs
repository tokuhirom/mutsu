//! The regex parser's textual checks on a pattern's source: inline
//! modifiers (`:i`, `:!m`, ...), the security and long-name-alias checks on
//! an interpolated pattern, and the subrule-name tail check.
//!
//! Pure functions of the text, kept on [`RegexParser`] rather than on
//! `Interpreter` so the parser names no runtime (#20250).

use super::regex_parser::RegexParser;
use super::*;

impl RegexParser<'_> {
    /// Whether the adverbs at the start of `source` leave it ratcheted, as the
    /// `:ratchet` of a `token` or `rule` does unless its body begins with
    /// `:!ratchet`. Such a pattern hands out one match.
    // Cost: O(a), a = length of the adverbs (and the parameter block).
    pub fn is_ratcheted(source: &str) -> bool {
        let mut rest = match crate::regex_syntax::rule_params::split_rule_params(source) {
            Some((_, body)) => body,
            None => source,
        }
        .trim_start();
        let (mut ratchet, mut case, mut mark, mut sigspace) = (false, false, false, false);
        while let Some(after_colon) = rest.strip_prefix(':')
            && let Some(behind) = Self::try_parse_inline_modifier(
                after_colon,
                &mut ratchet,
                &mut case,
                &mut mark,
                &mut sigspace,
            )
        {
            rest = behind.trim_start();
        }
        ratchet
    }

    /// Try to parse an inline scope modifier from the remaining source after ':'.
    /// Returns `Some(remaining)` if a modifier was recognized (and flags updated),
    /// or `None` if no modifier matched.
    pub fn try_parse_inline_modifier<'a>(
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
                .or_else(|| {
                    rest.strip_prefix(short)
                        .filter(|after| is_word_boundary(after))
                })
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
            // A modifier takes the `:` of backtrack control, which does
            // nothing there (`:i: a`).
            let control = after
                .trim_start()
                .strip_prefix(':')
                .filter(|rest| rest.is_empty() || rest.starts_with(char::is_whitespace));
            return Some(control.unwrap_or(after));
        }
        None
    }

    /// Whether a group `body` written inside a `:m` scope opens by switching
    /// `:m` off (`[:!m á]`, `[:m(0) á]`): its leading modifiers, read by
    /// [`Self::try_parse_inline_modifier`], leave ignoremark off. Such a group
    /// is a mark-exact level for its whole body, every `|` branch included
    /// (#18847).
    // Cost: O(m), m = the length of the body's leading modifiers.
    pub fn group_opens_mark_exact(body: &str) -> bool {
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
    pub const NON_DECLARATIVE_INTERP_MARK: char = '\u{1}';

    /// Whether `s` has a `{` or `}` that is regex code (or the end of an
    /// injected code block) rather than a literal character. Tracks single quotes, double quotes, backslash escapes and
    /// `<[...]>` character classes; a quote or class left unterminated is
    /// answered conservatively (any `{` counts), so a malformed pattern can
    /// never hide a code block behind a stray quote.
    // Cost: O(n), n = pattern length.
    pub fn has_code_brace(s: &str) -> bool {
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
    pub fn contains_dangerous_regex_code(pattern: &str) -> bool {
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
        if crate::regex_syntax::named_rule_call::contains_named_rule_call_with_args(s) {
            return true;
        }
        // Check for :my variable declaration
        if mutsu_syntax::regex_source_scan::mentions_regex_declaration(s) {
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
    pub fn contains_longname_alias(pattern: &str) -> bool {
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
    pub fn check_subrule_name_tail(name: &str) -> Option<RuntimeError> {
        let proto_variant = crate::regex_named_lookup::split_long_name(name)
            .is_some_and(|(_, rest)| rest.is_empty() || rest.starts_with(['(', ':']));
        let mut chars = name.chars().peekable();
        // The leading identifier must start with an alphabetic char or `_`.
        match chars.peek() {
            Some(c) if c.is_alphabetic() || *c == '_' => {}
            Some('~') if name.starts_with("~~") => {
                return (name.len() > 2)
                    .then(crate::regex_diagnostics::make_capture_recursion_nyi_error);
            }
            Some('~') => return Some(unterminated_error()),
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
            Some('<' | '\u{ab}' | '[') if proto_variant => None,
            Some(_) => Some(unterminated_error()),
        }
    }

    /// Create an X::Syntax::Regex::Alias::LongName error.
    pub fn make_longname_alias_error() -> RuntimeError {
        let msg = "Can't use a long name as a regex alias";
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("message".to_string(), Value::str(msg.to_string()));
        let ex = Value::make_instance(crate::sym!("X::Syntax::Regex::Alias::LongName"), attrs);
        let mut err = RuntimeError::new(msg);
        err.exception = Some(Box::new(ex));
        err
    }

    /// The `X::SecurityPolicy::Eval` a prohibited regex interpolation throws,
    /// with rakudo's payload; its message is the class's own.
    pub fn make_security_policy_error() -> RuntimeError {
        let mut attrs = std::collections::HashMap::new();
        attrs.insert(
            "payload".to_string(),
            Value::str("Prohibited regex interpolation".to_string()),
        );
        let ex = Value::make_instance(crate::sym!("X::SecurityPolicy::Eval"), attrs);
        let message = match ex.view() {
            ValueView::Instance { attributes, .. } => {
                crate::value::exception_message::format_exception_message(
                    "X::SecurityPolicy::Eval",
                    &attributes.as_map(),
                )
            }
            _ => None,
        };
        let mut err = RuntimeError::from_exception_value(ex);
        if let Some(message) = message {
            err.message = message.into();
        }
        err
    }
}

/// The regex stops before its end; the parser of the unit says where.
// Cost: O(1).
fn unterminated_error() -> RuntimeError {
    let msg = "Unable to parse regex; couldn't find delimiter";
    let attrs =
        std::collections::HashMap::from([("message".to_string(), Value::str(msg.to_string()))]);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Syntax::Regex::Unterminated"),
        attrs,
    )));
    err
}
