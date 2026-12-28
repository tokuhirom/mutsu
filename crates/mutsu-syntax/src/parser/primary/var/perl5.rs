/// Perl 5 compatibility detection for variable names.
///
/// These functions detect Perl 5 special variables that are not valid in Raku
/// and emit structured `X::Syntax::Perl5Var` error messages.
use crate::parser::helpers::{is_raku_identifier_continue, is_raku_identifier_start};
use crate::parser::parse_result::PError;

/// Does `$sigil{...}` spell a Raku contextualizer rather than a Perl 5 deref?
///
/// `${...}` is ambiguous: it is the Perl 5 scalar dereference (diagnosed with
/// `X::Obsolete`), but it is also Raku's contextualizer applied to the `{...}`
/// circumfix — `${a => 1}` is an itemized hash, and rakudo's
/// `special_variable:sym<${ }>` is guarded so the diagnosis never swallows it:
///
/// ```text
/// <!{ $<text> ~~ / '=>' || ':'<:alpha> || '|%' / }>
/// <!{ $<text> ~~ / ^ \s* $ / }>
/// ```
///
/// `text` is the source between the brace and the *first* `}`, exactly as
/// rakudo's non-greedy `$<text>=[.*?] '}'` captures it. When any of those
/// patterns hits, the braces hold a hash composer (or a block) and the
/// construct is Raku, not a P5ism.
pub fn is_brace_contextualizer(text: &str) -> bool {
    if text.trim().is_empty() {
        return true;
    }
    if text.contains("=>") || text.contains("|%") {
        return true;
    }
    let mut chars = text.chars();
    while let Some(c) = chars.next() {
        if c == ':' && chars.clone().next().is_some_and(char::is_alphabetic) {
            return true;
        }
    }
    false
}

/// The `text` [`is_brace_contextualizer`] wants, given a source slice that
/// starts at the opening `{`: everything up to the first `}` (or, when the
/// brace is unterminated, the rest of the input).
pub fn brace_deref_text(at_brace: &str) -> &str {
    let inner = at_brace.strip_prefix('{').unwrap_or(at_brace);
    match inner.find('}') {
        Some(end) => &inner[..end],
        None => inner,
    }
}

/// The length of the identifier `text` starts with, hyphens and apostrophes
/// between its words included.
// Cost: O(l), l = length of the identifier.
fn name_len(text: &str) -> usize {
    let mut chars = text.char_indices().peekable();
    while let Some((at, c)) = chars.next() {
        let joins = matches!(c, '-' | '\'')
            && at > 0
            && chars
                .peek()
                .is_some_and(|&(_, next)| is_raku_identifier_start(next));
        if !joins && !is_raku_identifier_continue(c) {
            return at;
        }
    }
    text.len()
}

/// What rakudo offers for the variable `name`, sigil and mark together.
// Cost: O(1).
fn replacement(name: &str) -> Option<&'static str> {
    Some(match name {
        "$\"" | "$," => ".join() method",
        "$$" => "$*PID",
        "$;" => "real multidimensional hashes",
        "$&" => "$<>",
        "$`" => "$/.prematch",
        "$'" => "$/.postmatch",
        "$." => "the .kv method on e.g. .lines",
        "$/" => "the filehandle's .nl-in attribute",
        "$\\" => "the filehandle's .nl-out attribute",
        "$|" => "the filehandle's .out-buffer attribute",
        "$?" => "$! for handling child errors also",
        "$@" => "$!",
        "$^C" => "COMPILING namespace",
        "$^H" => "$?FOO variables",
        "$^N" => "$/[*-1]",
        "$^O" => "VM.osname",
        "$^R" => "an explicit result variable",
        "$^S" => "context function",
        "$^T" => "$*INIT-INSTANT",
        "$^V" => "$*RAKU.version or $*RAKU.compiler.version",
        "$^X" => "$*EXECUTABLE-NAME",
        "@-" | "%-" => ".from method",
        "@+" | "%+" => ".to method",
        _ => return None,
    })
}

/// The refusal of the Perl 5 variable `name`, with the parser in front of
/// `after`.
// Cost: O(1).
fn refusal(name: &str, after: &str) -> PError {
    let message = match replacement(name) {
        Some(use_this) => format!("{name} variable; in Raku please use {use_this}"),
        None => format!("{name} variable"),
    };
    PError::fatal_at(
        format!("X::Syntax::Perl5Var: Unsupported use of {message}"),
        after,
    )
}

/// `text` without its first `count` characters.
// Cost: O(count).
fn skip_chars(text: &str, count: usize) -> &str {
    let mut chars = text.chars();
    for _ in 0..count {
        chars.next();
    }
    chars.as_str()
}

/// The error for `$^W` and its like, which rakudo shows in front of the
/// variable. Raku's own placeholders start with a small letter.
// Cost: O(1).
fn caret_error(input: &str) -> Option<PError> {
    let letter = input.strip_prefix('^')?.chars().next()?;
    if !letter.is_ascii_uppercase() {
        return None;
    }
    let mut error = refusal(&format!("$^{letter}"), input);
    error.remaining_len = Some(input.len() + 1);
    Some(error)
}

/// Whether `c` behind a Perl 5 variable ends it: a blank, a comma or a closer.
// Cost: O(1).
fn ends_variable(c: char) -> bool {
    c.is_whitespace() || ",;)]}".contains(c)
}

/// The refusal of the Perl 5 variable that `sigil` starts with `input` behind
/// it, or `None` for a variable of Raku. Each arm is one `special-variable`
/// token of rakudo's grammar; what follows the mark tells the variable from an
/// operator behind an anonymous `$`, `@` or `%` (`$ + 1`).
// Cost: O(l), l = length of a `$#name` or of the blanks behind the mark.
pub fn perl5_var_error(sigil: char, input: &str) -> Option<PError> {
    let mark = input.chars().next()?;
    let after = &input[mark.len_utf8()..];
    let next = after.chars().next();
    let detached = next.is_some_and(ends_variable);
    let on_line = |text: &'_ str| text.len() - text.trim_start_matches([' ', '\t']).len();
    let value = after[on_line(after)..].strip_prefix('=');
    let found = |read: &str| Some(refusal(&format!("{sigil}{mark}"), read));
    match (sigil, mark) {
        ('$', '^') => caret_error(input),
        ('$', '#') if next.is_some_and(is_raku_identifier_start) => {
            let (name, after) = after.split_at(name_len(after));
            Some(PError::fatal_at(
                format!(
                    "X::Syntax::Perl5Var: Unsupported use of $#{name} variable; \
                     in Raku please use @{name}.end"
                ),
                after,
            ))
        }
        // `$$x`, `$$<a>`, `$$(1)` and `$$::x` dereference or name a variable.
        ('$', '$')
            if !next.is_some_and(|c| {
                "(<[{:$@%&_".contains(c)
                    || (c.is_alphanumeric() && !crate::parser::sink_warn::is_superscript(c))
            }) =>
        {
            let read = skip_chars(after, 1);
            // At the end of a line the position stays on that line.
            let ends_line = read.lines().next().is_none_or(|l| l.trim().is_empty());
            found(if ends_line { after } else { read })
        }
        // Rakudo has read two characters behind it.
        ('$', '@')
            if next.is_some_and(|c| c.is_whitespace() || ";,)".contains(c))
                && after.chars().nth(1).is_some() =>
        {
            found(skip_chars(after, 2))
        }
        ('$', '`' | '&' | '\'') if detached => found(after),
        ('$', '\\') if detached || next == Some('=') => found(after),
        ('$', '|' | ';' | '"' | ',') if value.is_some() => found(after),
        ('$', '.')
            if !next.is_some_and(|c| is_raku_identifier_continue(c) || "(:^&!".contains(c)) =>
        {
            found(after)
        }
        ('$', '?') if !next.is_some_and(|c| is_raku_identifier_continue(c) || c == '(') => {
            found(after)
        }
        ('$', '/') if value.is_some_and(|v| v[on_line(v)..].starts_with(['"', '\''])) => {
            found(after)
        }
        ('$', '-' | '+') if next == Some('[') => Some(refusal(&format!("@{mark}"), &after[1..])),
        ('@', '-' | '+') if next == Some('[') => found(&after[1..]),
        ('@', '-' | '+') if next == Some('{') => Some(refusal(&format!("%{mark}"), &after[1..])),
        ('@' | '%', '-' | '+') if detached => found(after),
        ('%', '!') if !next.is_some_and(is_raku_identifier_start) => found(after),
        _ => None,
    }
}

/// The refusal of the Perl 5 variable that `rest`, text of an interpolating
/// string, starts with (`"$#a"`, `"$& and"`, `"100%- yes"`).
// Cost: as [`perl5_var_error`].
pub fn perl5_var_in_string(rest: &str) -> Option<PError> {
    let sigil = rest.chars().next().filter(|c| "$@%".contains(*c))?;
    let input = &rest[1..];
    let mark = input.chars().next()?;
    let next = input[mark.len_utf8()..].chars().next();
    let counts = match (sigil, mark) {
        ('$', '#' | '?' | '&' | '`' | '\'' | '\\' | '@' | '.') | ('%', '!') => true,
        ('@' | '%', '-' | '+') => next.is_some_and(ends_variable),
        _ => false,
    };
    counts.then(|| perl5_var_error(sigil, input)).flatten()
}
