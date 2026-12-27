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

/// The refusal `message` of the Perl 5 variable at `input` (after its sigil).
/// Rakudo has read the character after a `$$` when it refuses it, and the `=`
/// after a `$@`; it stands before a `$^W`.
// Cost: O(l), l = length of the line.
pub fn perl5_scalar_var_error(message: String, input: &str) -> PError {
    // `$#x`: behind the name.
    if let Some(name) = input.strip_prefix('#') {
        return PError::fatal_at(message, &name[name_len(name)..]);
    }
    if input.starts_with('^') {
        let mut error = PError::fatal_at(message, input);
        error.remaining_len = Some(input.len() + 1);
        return error;
    }
    if let Some(after) = input.strip_prefix('@') {
        let after = after.trim_start();
        return PError::fatal_at(message, after.strip_prefix('=').unwrap_or(after));
    }
    let Some(after) = input.strip_prefix('$') else {
        let mut after = input.chars();
        after.next();
        return PError::fatal_at(message, after.as_str());
    };
    let mut next = after.chars();
    next.next();
    let next = next.as_str();
    // At the end of a line the position stays on that line.
    let ends_line = next.lines().next().is_none_or(|l| l.trim().is_empty());
    PError::fatal_at(message, if ends_line { after } else { next })
}

/// Detect Perl 5 special variables that are unsupported in Raku.
/// Returns `Some(error_message)` if the input starts with a Perl 5 variable pattern,
/// or `None` if it is a valid Raku variable.
pub fn detect_perl5_scalar_var(input: &str) -> Option<String> {
    // $^A through $^Z (uppercase) are Perl 5 variables.
    // Raku placeholder parameters use lowercase: $^a through $^z.
    if input.starts_with('^') && input.len() >= 2 {
        let next = input.as_bytes()[1];
        if next.is_ascii_uppercase() {
            let var_char = next as char;
            return Some(format!(
                "X::Syntax::Perl5Var: Unsupported use of $^{} variable",
                var_char
            ));
        }
    }
    // $" — Perl 5 list separator; in Raku use .join()
    if input.starts_with('"') {
        // Check that this is bare $" not inside a string interpolation context.
        // $" followed by something that looks like assignment or end of statement.
        // We need to be careful: in `"$foo"`, the `$` starts interpolation, not $".
        // This check is called from scalar_var which is called in expression context,
        // so $" at the start means the Perl 5 variable.
        return Some(
            "X::Syntax::Perl5Var: Unsupported use of $\" variable; in Raku please use .join() method"
                .to_string(),
        );
    }
    // $$ — Perl 5 PID; in Raku use $*PID
    // `$$x`, `$$<a>`, `$$(1)` and `$$::x` dereference or name a variable;
    // before anything else `$$` is Perl 5's PID variable.
    if let Some(after) = input.strip_prefix('$') {
        let is_perl5_pid = !after.starts_with(|c: char| {
            matches!(c, '(' | '<' | '[' | '{' | ':' | '$' | '@' | '%' | '&' | '_')
                || (c.is_alphanumeric() && !crate::parser::sink_warn::is_superscript(c))
        });
        if is_perl5_pid {
            return Some(
                "X::Syntax::Perl5Var: Unsupported use of $$ variable; in Raku please use $*PID"
                    .to_string(),
            );
        }
    }
    // $' — Perl 5 postmatch; in Raku use $/.postmatch
    // Only flag when followed by a space/operator, not when starting a string literal.
    if let Some(after) = input.strip_prefix('\'') {
        let looks_like_var = after.is_empty()
            || after.starts_with(' ')
            || after.starts_with('=')
            || after.starts_with(';')
            || after.starts_with('\n')
            || after.starts_with(')')
            || after.starts_with(',');
        if looks_like_var {
            return Some(
                "X::Syntax::Perl5Var: Unsupported use of $' variable; in Raku please use $/.postmatch"
                    .to_string(),
            );
        }
    }
    // $\ — Perl 5 output record separator; in Raku use .nl-out attribute
    // Only flag when followed by whitespace+assignment, to avoid false positives
    // in other contexts (e.g., `say $\` which should give "Confused").
    if let Some(after) = input.strip_prefix('\\') {
        let after_trimmed = after.trim_start();
        let is_perl5_assignment = !after_trimmed.is_empty()
            && after_trimmed.starts_with('=')
            && !after_trimmed.starts_with("==")
            && !after_trimmed.starts_with("=>");
        if is_perl5_assignment {
            return Some(
                "X::Syntax::Perl5Var: Unsupported use of $\\ variable; in Raku please use the filehandle's .nl-out attribute"
                    .to_string(),
            );
        }
    }
    // $& — Perl 5 match variable; in Raku use $/ or $<>.
    // `$&foo` is a code-object deref (handled later), so only flag when the
    // `&` is not the start of a routine name.
    if let Some(after) = input.strip_prefix('&')
        && !after.chars().next().is_some_and(is_raku_identifier_start)
    {
        return Some(
            "X::Syntax::Perl5Var: Unsupported use of $& variable; in Raku please use $<>"
                .to_string(),
        );
    }
    // $` — Perl 5 prematch; in Raku use $/.prematch. A backtick never starts a
    // valid Raku variable.
    if input.starts_with('`') {
        return Some(
            "X::Syntax::Perl5Var: Unsupported use of $` variable; in Raku please use $/.prematch"
                .to_string(),
        );
    }
    // $| — Perl 5 autoflush; in Raku use the filehandle's .out-buffer attribute.
    if input.starts_with('|') {
        return Some(
            "X::Syntax::Perl5Var: Unsupported use of $| variable; in Raku please use the filehandle's .out-buffer attribute"
                .to_string(),
        );
    }
    // $? — Perl 5 child error. `$?FILE`/`$?LINE`/`$?PACKAGE` etc. are valid Raku
    // compile-time variables (a `?`-twigil before an identifier), so only flag a
    // bare `$?`.
    if let Some(after) = input.strip_prefix('?')
        && !after.chars().next().is_some_and(is_raku_identifier_start)
    {
        return Some(
            "X::Syntax::Perl5Var: Unsupported use of $? variable; in Raku please use $! for handling child errors also"
                .to_string(),
        );
    }
    // $@ — Perl 5 error variable; in Raku use $!. Only flag assignment position
    // (`$@ = ...`): bare `$@` is allowed, and `$@!attr` is an item-context deref
    // of a private array attribute.
    if let Some(after) = input.strip_prefix('@') {
        let trimmed = after.trim_start();
        if trimmed.starts_with('=')
            && !trimmed.starts_with("==")
            && !trimmed.starts_with("=>")
            && !trimmed.starts_with("=:=")
        {
            return Some(
                "X::Syntax::Perl5Var: Unsupported use of $@ variable; in Raku please use $!"
                    .to_string(),
            );
        }
    }
    // $; $, $. — Perl 5 separator/format variables. These characters are
    // normally operators/separators (and `$.foo` is Raku attribute access), so
    // only flag them in assignment position (`$; = ...`), which is how Perl 5
    // code uses them and what distinguishes them from valid Raku constructs.
    for (ch, suggestion) in [
        (';', "real multidimensional hashes"),
        (',', ".join() method"),
        ('.', "the .kv method on e.g. .lines"),
    ] {
        if let Some(after) = input.strip_prefix(ch) {
            let trimmed = after.trim_start();
            let is_assignment = trimmed.starts_with('=')
                && !trimmed.starts_with("==")
                && !trimmed.starts_with("=>")
                && !trimmed.starts_with("=:=");
            if is_assignment {
                return Some(format!(
                    "X::Syntax::Perl5Var: Unsupported use of ${} variable; in Raku please use {}",
                    ch, suggestion
                ));
            }
        }
    }
    // $# followed by identifier — Perl 5 last index; in Raku use @array.end
    if let Some(after) = input.strip_prefix('#')
        && !after.is_empty()
        && after.chars().next().is_some_and(is_raku_identifier_start)
    {
        let name = &after[..name_len(after)];
        return Some(format!(
            "X::Syntax::Perl5Var: Unsupported use of $#{} variable; in Raku please use @{}.end",
            name, name
        ));
    }
    None
}

/// Detect Perl 5 special array/hash variables (`@-`, `@+`, `%-`, `%+`, `%!`)
/// unsupported in Raku. `input` is the text after the sigil. Because `-`/`+`
/// are operators and `%!foo`/`@!foo` are private attributes, these are only
/// flagged in assignment position (`@- = ...`), matching how Perl 5 uses them.
pub fn detect_perl5_sigil_var(sigil: char, input: &str) -> Option<String> {
    let assignment_after = |after: &str| -> bool {
        let trimmed = after.trim_start();
        trimmed.starts_with('=')
            && !trimmed.starts_with("==")
            && !trimmed.starts_with("=>")
            && !trimmed.starts_with("=:=")
    };
    // @-/@+/%-/%+ : match-position arrays/hashes; suggest .from / .to.
    for (ch, suggestion) in [('-', ".from method"), ('+', ".to method")] {
        if let Some(after) = input.strip_prefix(ch)
            && assignment_after(after)
        {
            return Some(format!(
                "X::Syntax::Perl5Var: Unsupported use of {}{} variable; in Raku please use {}",
                sigil, ch, suggestion
            ));
        }
    }
    // %! : Perl 5 error hash. `%!foo` is a private attribute, so only flag the
    // standalone variable in assignment position.
    if sigil == '%'
        && let Some(after) = input.strip_prefix('!')
        && assignment_after(after)
    {
        return Some("X::Syntax::Perl5Var: Unsupported use of %! variable".to_string());
    }
    None
}

/// The refusal of the Perl 5 variable that `rest`, text of an interpolating
/// string, starts with (`"$#a"`, `"$& and"`, `"100%- yes"`). Most of them count
/// only before white space, a comma or a closer, as rakudo reads them.
// Cost: O(l), l = length of a `$#name`, O(1) for anything else.
pub fn perl5_var_in_string(rest: &str) -> Option<PError> {
    let sigil = rest.chars().next()?;
    let input = rest.strip_prefix(['$', '@', '%'])?;
    let mark = input.chars().next()?;
    let after = &input[mark.len_utf8()..];
    let detached = || {
        after.starts_with(|c: char| c.is_whitespace() || matches!(c, ',' | ';' | ')' | ']' | '}'))
    };
    let named = || after.starts_with(is_raku_identifier_continue);
    // The form that is refused outside a string too.
    let assigned = || format!("{mark} =");
    match (sigil, mark) {
        ('$', '#') => {
            let message = detect_perl5_scalar_var(input)?;
            Some(perl5_scalar_var_error(message, input))
        }
        ('$', '&' | '`' | '\'' | '\\') if detached() => Some(PError::fatal_at(
            detect_perl5_scalar_var(&assigned())?,
            after,
        )),
        ('$', '?') if !named() => Some(PError::fatal_at(
            detect_perl5_scalar_var(&assigned())?,
            after,
        )),
        ('$', '.') if !named() && !after.starts_with(['(', ':', '^', '!', '&']) => Some(
            PError::fatal_at(detect_perl5_scalar_var(&assigned())?, after),
        ),
        // Rakudo has read the character behind the blanks.
        ('$', '@') if after.starts_with(char::is_whitespace) => {
            let mut behind = after.trim_start().chars();
            behind.next();
            Some(PError::fatal_at(
                detect_perl5_scalar_var(&assigned())?,
                behind.as_str(),
            ))
        }
        ('@' | '%', '-' | '+') if detached() => Some(PError::fatal_at(
            detect_perl5_sigil_var(sigil, &assigned())?,
            after,
        )),
        ('%', '!') if !named() => Some(PError::fatal_at(
            detect_perl5_sigil_var(sigil, &assigned())?,
            after,
        )),
        _ => None,
    }
}
