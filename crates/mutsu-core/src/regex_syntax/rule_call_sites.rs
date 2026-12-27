//! Finding the plain rule calls of a regex's text: `<name ...>`, `<?name>` and
//! `<!name>`, and no other `<name>`. The text of a code block, a quoted string
//! or a declaration can spell `<name>` too (`{ say $<name> }`, `'<name>'`,
//! `:my $x = %h<name>;`), and `$<name>` in the pattern is a capture.

/// One plain rule call, `<name>`, `<::name>` or `<alias=name>`.
struct RuleCall {
    /// Byte range of the rule's name.
    name: std::ops::Range<usize>,
    /// Where the callee starts: at the name, or at the `::` of `<::name>`.
    from: usize,
    /// `<?name>` or `<!name>`, which captures nothing.
    assertion: bool,
}

/// Whether `pattern` calls the rule `name` plainly.
// Cost: O(n), n = the pattern's length.
pub fn calls_rule(pattern: &str, name: &str) -> bool {
    pattern.contains(name)
        && plain_rule_calls(pattern)
            .iter()
            .any(|call| &pattern[call.name.clone()] == name)
}

/// `pattern` with each plain call of a rule that `target` answers for bound to
/// the qualified rule it names: `<name ...>` becomes `<name=.Target ...>`, and
/// `<?name>` becomes `<?Target>`. `None` when nothing is bound. A bound call
/// is no plain one, so binding twice changes nothing.
// Cost: O(n) plus one `target` call per plain rule call, n = the pattern's
// length.
pub fn bind_rule_calls(
    pattern: &str,
    mut target: impl FnMut(&str) -> Option<String>,
) -> Option<String> {
    let mut out = String::new();
    let mut copied = 0;
    for call in plain_rule_calls(pattern) {
        let name = &pattern[call.name.clone()];
        let Some(target) = target(name) else {
            continue;
        };
        out.push_str(&pattern[copied..call.from]);
        if !call.assertion {
            out.push_str(name);
            out.push_str("=.");
        }
        out.push_str(&target);
        copied = call.name.end;
    }
    if copied == 0 {
        return None;
    }
    out.push_str(&pattern[copied..]);
    Some(out)
}

// Cost: O(n), n = the pattern's length.
fn plain_rule_calls(pattern: &str) -> Vec<RuleCall> {
    let mut calls = Vec::new();
    if !pattern.contains('<') {
        return calls;
    }
    let at: Vec<(usize, char)> = pattern.char_indices().collect();
    let chars: Vec<char> = at.iter().map(|&(_, c)| c).collect();
    let byte = |i: usize| at.get(i).map_or(pattern.len(), |&(b, _)| b);
    let mut i = 0;
    while i < chars.len() {
        match chars[i] {
            '\\' => i += 2,
            '#' => i = skip_comment(&chars, i),
            '{' => i = skip_code(&chars, i + 1),
            '\'' => i = skip_quoted(&chars, i + 1, '\''),
            '"' => i = skip_quoted(&chars, i + 1, '"'),
            '‘' => i = skip_quoted(&chars, i + 1, '’'),
            '“' => i = skip_quoted(&chars, i + 1, '”'),
            '｢' => i = skip_quoted(&chars, i + 1, '｣'),
            // `$(...)` is code, `$<name>` a capture.
            '$' | '@' | '%' if chars.get(i + 1) == Some(&'(') => {
                i = skip_to(&chars, i + 2, ')');
            }
            '$' | '@' | '%' if chars.get(i + 1) == Some(&'<') => i += 2,
            ':' if starts_declaration(&chars[i + 1..]) => i = skip_to(&chars, i + 1, ';'),
            '<' => {
                let mut j = i + 1;
                match chars.get(j) {
                    // A word list or a character class.
                    Some(c) if c.is_whitespace() || matches!(c, '[' | '+' | '-') => {
                        i = skip_angle(&chars, j);
                        continue;
                    }
                    _ => {}
                }
                let assertion = matches!(chars.get(j), Some('?' | '!'));
                j += usize::from(assertion);
                let dotted = matches!(chars.get(j), Some('.' | '&'));
                j += usize::from(dotted);
                // `<alias=name>` calls `name`.
                while !dotted
                    && let end = name_end(&chars, j)
                    && end > j
                    && chars.get(end) == Some(&'=')
                    && chars
                        .get(end + 1)
                        .is_some_and(|c| c.is_alphabetic() || matches!(c, '_' | ':'))
                {
                    j = end + 1;
                }
                let from = j;
                if !dotted && chars.get(j) == Some(&':') && chars.get(j + 1) == Some(&':') {
                    j += 2;
                }
                let end = name_end(&chars, j);
                if end == j {
                    i += 1;
                    continue;
                }
                let args = match chars.get(end) {
                    Some('(') => true,
                    Some(':') => !matches!(chars.get(end + 1), Some(':' | 's')),
                    _ => false,
                };
                let plain = args
                    || chars
                        .get(end)
                        .is_some_and(|c| *c == '>' || c.is_whitespace());
                if plain && !dotted {
                    calls.push(RuleCall {
                        name: byte(j)..byte(end),
                        from: byte(from),
                        assertion,
                    });
                }
                // Arguments are code; the rest of `<?before ...>` is a regex.
                i = if args { skip_angle(&chars, end) } else { end };
            }
            _ => i += 1,
        }
    }
    calls
}

/// The end of the identifier at `from`; `from` when there is none.
// Cost: O(n), n = the identifier's length.
fn name_end(chars: &[char], from: usize) -> usize {
    let starts = |i: usize| chars.get(i).is_some_and(|c| c.is_alphabetic() || *c == '_');
    if !starts(from) {
        return from;
    }
    let mut i = from;
    while let Some(c) = chars.get(i) {
        let joiner = matches!(c, '-' | '\'') && starts(i + 1);
        if !(c.is_alphanumeric() || *c == '_' || joiner) {
            break;
        }
        i += 1;
    }
    i
}

/// Whether the text after a `:` declares (`:my $x = 1;`).
// Cost: O(1).
pub(super) fn starts_declaration(rest: &[char]) -> bool {
    ["my", "our", "state", "let", "temp", "constant"]
        .iter()
        .any(|word| {
            rest.len() > word.len()
                && word.chars().eq(rest[..word.len()].iter().copied())
                && rest[word.len()].is_whitespace()
        })
}

/// Past a `#` comment: its line, or an embedded `` #`( ... ) ``.
// Cost: O(n), n = the comment's length.
pub(super) fn skip_comment(chars: &[char], from: usize) -> usize {
    let close = match (chars.get(from + 1), chars.get(from + 2)) {
        (Some('`'), Some('(')) => Some(')'),
        (Some('`'), Some('[')) => Some(']'),
        (Some('`'), Some('{')) => Some('}'),
        (Some('`'), Some('<')) => Some('>'),
        (Some('`'), Some('«')) => Some('»'),
        _ => None,
    };
    let close = close.unwrap_or('\n');
    let rest = &chars[from..];
    from + rest.iter().position(|c| *c == close).unwrap_or(rest.len()) + 1
}

/// Past the `}` that closes the code block whose text starts at `from`.
// Cost: O(n), n = the block's length.
pub(super) fn skip_code(chars: &[char], from: usize) -> usize {
    let rest = &chars[from.min(chars.len())..];
    from + crate::regex_code_nested::code_block_body_len(rest).unwrap_or(rest.len()) + 1
}

/// Past the quoted string whose text starts at `from`.
// Cost: O(n), n = the string's length.
pub(super) fn skip_quoted(chars: &[char], from: usize, close: char) -> usize {
    let mut i = from;
    while let Some(c) = chars.get(i) {
        match c {
            '\\' => i += 1,
            c if *c == close => return i + 1,
            _ => {}
        }
        i += 1;
    }
    i
}

/// Past the `close` that ends the code starting at `from`, over the quoted
/// strings and brackets in it.
// Cost: O(n), n = the code's length.
pub(super) fn skip_to(chars: &[char], from: usize, close: char) -> usize {
    let mut i = from;
    while let Some(&c) = chars.get(i) {
        i = match c {
            c if c == close => return i + 1,
            '\\' => i + 2,
            '\'' | '"' => skip_quoted(chars, i + 1, c),
            '(' => skip_to(chars, i + 1, ')'),
            '{' => skip_code(chars, i + 1),
            _ => i + 1,
        };
    }
    i
}

/// Past the `>` that closes the assertion whose text starts at `from`.
// Cost: O(n), n = the assertion's length.
pub(super) fn skip_angle(chars: &[char], from: usize) -> usize {
    from + super::assertion_scan::scan_angle_assertion_consumed(&chars[from..]).max(1)
}

#[cfg(test)]
mod tests {
    use super::{bind_rule_calls, calls_rule};

    fn bound(pattern: &str) -> String {
        bind_rule_calls(pattern, |name| (name == "c").then(|| "P::&c".to_string()))
            .unwrap_or_else(|| "-".to_string())
    }

    #[test]
    fn binds_every_plain_call() {
        assert_eq!(bound("<c>"), "<c=.P::&c>");
        assert_eq!(
            bound("a<c>+ [ <c> | (<c>) ]"),
            "a<c=.P::&c>+ [ <c=.P::&c> | (<c=.P::&c>) ]"
        );
        assert_eq!(bound("<?c><!c>"), "<?P::&c><!P::&c>");
        assert_eq!(bound("<?before <c>>"), "<?before <c=.P::&c>>");
        assert_eq!(bound("<c(1)><c: 2>"), "<c=.P::&c(1)><c=.P::&c: 2>");
        assert_eq!(bound("$<x>=<c>"), "$<x>=<c=.P::&c>");
        assert_eq!(bound("# it's\n<c>"), "# it's\n<c=.P::&c>");
        assert_eq!(bound("<x=c>"), "<x=c=.P::&c>");
        assert_eq!(bound("<::c><x=::c>"), "<c=.P::&c><x=c=.P::&c>");
        assert_eq!(bound("é<c>"), "é<c=.P::&c>");
    }

    #[test]
    fn leaves_other_spellings_alone() {
        for pattern in [
            "<.c>",
            "<&c>",
            "<x=.c>",
            "<x=&c>",
            "<c=.P::&c>",
            "<cc>",
            "<c-d>",
            "< c >",
            "<[<c>]>",
            "<-[<c>]>",
            "'<c>'",
            "\"<c>\"",
            "$<c>",
            "$<c>=[a]",
            "{ $<c> }",
            "<?{ $/<c> }>",
            ":my $x = %h<c>;",
            "$( %h<c> )",
            "<d(%h<c>)>",
            "\\<c>",
            "# <c>",
            "<c::d>",
            "｢<c>｣",
        ] {
            assert_eq!(bound(pattern), "-", "{pattern}");
        }
    }

    #[test]
    fn finds_a_call_by_name() {
        assert!(calls_rule("a <c> b", "c"));
        assert!(!calls_rule("a { $<c> } b", "c"));
        assert!(!calls_rule("a <cc> b", "c"));
    }
}
