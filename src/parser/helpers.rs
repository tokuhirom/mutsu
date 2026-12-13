use super::parse_result::{PError, PResult, take_while_opt, take_while1};
pub(crate) use crate::source_comments::matching_bracket;
use unicode_normalization::UnicodeNormalization;

/// Skip whitespace, line comments (`#` to end of line), and Pod blocks.
pub(super) fn ws(input: &str) -> PResult<'_, ()> {
    ws_inner_with_bol(input, false)
}

/// Like `ws()`, but assumes the input starts at the beginning of a line.
/// Use this in contexts where we know we are at a line start (e.g. the top
/// of `stmt_list`, after consuming a semicolon or closing brace).
pub(super) fn ws_bol(input: &str) -> PResult<'_, ()> {
    ws_inner_with_bol(input, true)
}

/// The length of the whitespace (`char::is_whitespace`) `s` starts with, and
/// the offset of the last `\n` in it.
///
/// One byte pass: the ASCII blanks are tested as bytes, and only a non-ASCII
/// character is decoded. It replaces a `char`-predicate `take_while` and two
/// further scans of the run for `\n` (`contains`, `rsplit`), which together
/// were about a tenth of a script's parse (#19807).
// Cost: O(n), n = length of the whitespace.
fn leading_whitespace(s: &str) -> (usize, Option<usize>) {
    let bytes = s.as_bytes();
    let mut i = 0;
    let mut last_newline = None;
    while let Some(&b) = bytes.get(i) {
        if b.is_ascii() {
            // `char::is_whitespace` on ASCII: U+0009..=U+000D and the space.
            if b == b' ' || (b'\t'..=b'\r').contains(&b) {
                if b == b'\n' {
                    last_newline = Some(i);
                }
                i += 1;
                continue;
            }
            break;
        }
        match s[i..].chars().next() {
            Some(c) if c.is_whitespace() => i += c.len_utf8(),
            _ => break,
        }
    }
    (i, last_newline)
}

// Cost: O(n), n = length of the whitespace, comments and Pod consumed.
fn ws_inner_with_bol(input: &str, bol: bool) -> PResult<'_, ()> {
    // Most calls stand on a token (every precedence level asks for the blanks
    // after its operand): an ASCII byte that starts no whitespace, comment or
    // unspace, mid-line, consumes nothing, exactly as the loop below would.
    if !bol
        && let Some(&first) = input.as_bytes().first()
        && first.is_ascii()
        && !first.is_ascii_whitespace()
        && first != b'#'
        && first != b'\\'
        && first != 0x0b
    {
        return Ok((input, ()));
    }
    let mut rest = input;
    // Pod directives (`=word ...`) are only valid at the start of a line.
    // Default to false so that `ws()` called right after a token in the
    // middle of a line (e.g. `my $x=map ...`) does not accidentally consume
    // `=map` as a Pod block.  The flag becomes true once we consume
    // whitespace that contains a newline, or when the caller explicitly
    // indicates we are at a line start via `ws_bol`.
    let mut at_line_start = bol;
    // A `#|` comment documents the declaration at the token this call stops
    // at; tell the declarator-doc table where that is once it is known.
    let mut saw_leading_doc = false;
    // Whether a comment or Pod was consumed, for the statement-end lookup.
    let mut saw_comment = false;
    // The blanks before the current line's first token: the margin of a Pod
    // block that starts there.
    let mut margin = "";
    loop {
        // Try whitespace
        let (len, last_newline) = leading_whitespace(rest);
        if len > 0 {
            let matched = &rest[..len];
            // Blanks before the first token of the input are still at the
            // start of a line.
            let was_bol = at_line_start;
            at_line_start = last_newline.is_some() || was_bol;
            margin = match last_newline {
                Some(at) => &matched[at + 1..],
                None if was_bol => matched,
                None => "",
            };
            rest = &rest[len..];
            continue;
        }
        let r = rest;
        // Try declarator doc comments (#|{...} / #={...}), embedded comments,
        // or plain line comments.
        if r.starts_with('#') {
            saw_comment = true;
            if let Some(after) = skip_declarator_doc_comment(r) {
                saw_leading_doc |= super::decl_doc::note_comment(r, after, true);
                let consumed = &r[..r.len() - after.len()];
                rest = after;
                at_line_start = consumed.contains('\n');
                continue;
            }
            if let Some(after) = skip_embedded_comment(r) {
                rest = after;
                at_line_start = false;
                continue;
            }
            // #` MUST be followed immediately by an opening bracket, and the
            // bracket must close. `skip_embedded_comment` answers `None` for
            // both, so tell them apart — an unterminated comment swallows the
            // rest of the file, and the only useful thing to say about it is
            // where it opened (rakudo names that line too).
            if r.starts_with("#`") {
                if embedded_comment_opener(r).is_some() {
                    // "opened on line N", not "at line N": the renderer strips
                    // the latter as an internal location detail
                    // (`error_render::strip_internal_location`).
                    let at = match crate::parser::primary::source_line_at(r) {
                        Some(line) => format!(" (opened on line {})", line),
                        None => String::new(),
                    };
                    return Err(PError::fatal_at(
                        format!("Couldn't find terminator for #` comment{}", at),
                        r,
                    ));
                }
                // `#\`` not immediately followed by an opening bracket is
                // always invalid in Raku (`X::Syntax::Comment::Embedded`,
                // whose `.message` has no dynamic content — see
                // `old-design-docs/S32-setting-library/Exception.pod`), never
                // a construct another alternative could still match, so this
                // is fatal like the "no terminator" case above.
                return Err(PError::fatal_at(
                    "X::Syntax::Comment::Embedded: Opening bracket required for #` comment"
                        .to_string(),
                    r,
                ));
            }
            let end = r.find('\n').unwrap_or(r.len());
            if r.starts_with("#|") || r.starts_with("#=") {
                saw_leading_doc |= super::decl_doc::note_comment(r, &r[end..], false);
            } else {
                super::comment_log::note(r, &r[end..]);
            }
            rest = &r[end..];
            at_line_start = true;
            continue;
        }
        // Unspace: `\` followed by whitespace or `#` (embedded comment).
        // Collapses into nothing, allowing the loop to continue consuming
        // whitespace and comments.  Only consume `\` when there is
        // meaningful content after (skip whitespace to check) — a bare `\`
        // at the end of input or before end-of-line with no following
        // content is NOT unspace.
        if let Some(after_bs) = r.strip_prefix('\\') {
            let next = after_bs.chars().next();
            if next.is_some_and(|c| c.is_whitespace()) {
                // Peek ahead: skip whitespace and check for non-empty content
                let peek = after_bs.trim_start();
                if !peek.is_empty() {
                    rest = after_bs;
                    at_line_start = false;
                    continue;
                }
            }
            // `\#` is only valid unspace when `#` starts an embedded comment
            // (e.g. `\#`(...)`). A plain `\#` followed by non-backtick is NOT
            // unspace — the `#` would start a line comment eating the rest.
            if next == Some('#') && skip_embedded_comment(after_bs).is_some() {
                rest = after_bs;
                at_line_start = false;
                continue;
            }
        }
        // Pod blocks only appear at the start of a line
        if at_line_start {
            match pod_block(r, margin) {
                Ok((r, _)) => {
                    rest = r;
                    at_line_start = true;
                    saw_comment = true;
                    continue;
                }
                // A fatal Pod error (e.g. `=begin` without an identifier) must
                // propagate, not be silently treated as "not a Pod block".
                Err(e) if e.is_fatal() => return Err(e),
                Err(_) => {}
            }
        }
        break;
    }
    if saw_leading_doc {
        super::decl_doc::note_next_token(rest);
    }
    if saw_comment {
        super::primary::trivia_runs::note(input, rest);
    }
    Ok((rest, ()))
}

/// Skip a bracketed comment — ``#`{ ... }`` or a declarator block `#|{ ... }`
/// / `#={ ... }` — returning the input after it, or `None` when `input` does
/// not start with one that closes. Rakudo's regex whitespace is the main
/// language's `ws`, so the regex scanners skip comments with this too.
// Cost: O(n), n = length of the comment.
pub(crate) fn skip_bracketed_comment(input: &str) -> Option<&str> {
    skip_embedded_comment(input).or_else(|| skip_declarator_doc_comment(input))
}

/// Skip a declarator documentation comment.
///
/// Supports block forms such as `#|{ ... }` and `#={ ... }`, including multiline
/// content and nested delimiters.
pub(super) fn skip_declarator_doc_comment(input: &str) -> Option<&str> {
    if !input.starts_with("#|") && !input.starts_with("#=") {
        return None;
    }
    let span = crate::source_comments::bracketed_comment_len(input.chars())?;
    input.get(span.bytes..)
}

/// `X::Syntax::Pod::BeginWithoutIdentifier` — a `=begin` with no block name.
///
/// `construct` is the unconsumed tail of the *original* top-level source
/// starting at this `=begin` construct's own `=` (a suffix slice, not a
/// copy): `PError::remaining_len` needs it to let
/// `parser::parse_program`'s fatal-error branch compute the line the same
/// way every other fatal diagnosis does (`e.consumed_from(source.len())`).
/// Without it the exception carried no `remaining_len` at all, so
/// `parse_program` never reached the branch that calls `err.set_line` --
/// `$!.line` on this exception was simply never populated, and
/// `$!.filename` had no method to read it with (see the `.filename` 0-arg
/// accessor added alongside `.line`/`.file`).
///
/// Deliberately anchored at the construct's OWN start rather than at the
/// (empty, or all-trailing-whitespace) remainder *after* it: rakudo reports
/// this diagnosis on the line `=begin` itself sits on (verified: `EVAL
/// "=begin\nfoo\n=end\n"` still answers `.line == 1`, not the line of
/// `foo`), but `parse_program`'s shared position math always skips forward
/// over any *trailing* whitespace looking for "the next real token" --
/// which, when the remainder is pure whitespace up to the next real content
/// (or end of input), walks straight across the newline that ends this
/// line and lands one line too far down. Anchoring at `=` instead makes the
/// skip-forward a no-op (a `=` is never whitespace), so the reported line
/// is always this construct's own, regardless of what follows.
fn pod_begin_without_identifier_error(construct: &str) -> PError {
    let msg =
        "=begin must be followed by an identifier; (did you mean \"=begin pod\"?)".to_string();
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), crate::value::Value::str(msg.clone()));
    let ex = crate::value::Value::make_instance(
        crate::symbol::Symbol::intern("X::Syntax::Pod::BeginWithoutIdentifier"),
        attrs,
    );
    let mut err = PError::fatal_with_exception(msg, Box::new(ex));
    err.remaining_len = Some(construct.len());
    err
}

/// `=begin finish` / `=for end` ...: `X::Syntax::Pod::BeginWithDirective`.
// Cost: O(1).
fn pod_begin_with_directive_error(construct: &str, keyword: &str, directive: &str) -> PError {
    let msg = format!("={keyword} may not be followed by directive '{directive}'");
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), crate::value::Value::str(msg.clone()));
    let ex = crate::value::Value::make_instance(
        crate::symbol::Symbol::intern("X::Syntax::Pod::BeginWithDirective"),
        attrs,
    );
    let mut err = PError::fatal_with_exception(msg, Box::new(ex));
    err.remaining_len = Some(construct.len());
    err
}

/// Parse and skip a Pod block.
/// Handles `=begin ... =end`, `=for ...`, `=head ...`, `=item ...`, `=comment ...`, etc.
fn pod_block<'a>(input: &'a str, margin: &str) -> PResult<'a, &'a str> {
    // Must start with `=`
    let rest = input
        .strip_prefix('=')
        .ok_or_else(|| PError::expected("="))?;

    // Pod keywords must start with a letter
    if rest.is_empty() || !rest.as_bytes()[0].is_ascii_alphabetic() {
        return Err(PError::expected("pod directive"));
    }

    // Read the directive keyword
    let (rest, keyword) = take_while1(rest, |c: char| {
        c.is_ascii_alphanumeric() || c == '-' || c == '_'
    })?;
    if let Some(ch) = rest.chars().next() {
        if !ch.is_whitespace() {
            return Err(PError::expected("pod directive"));
        }
    } else if keyword == "begin" {
        // `=begin` as the very last thing in the source has no identifier
        // either, so it is the same compile error as `=begin\n`. This arm
        // exists because EVAL trims its argument: `EVAL "=begin\n"` reaches the
        // parser as a bare `=begin` and used to fall out as a generic parse
        // failure rather than X::Syntax::Pod::BeginWithoutIdentifier.
        //
        // raku distinguishes the two — with no trailing newline it does not read
        // `=begin` as a Pod directive at all and reports an infix `=` in term
        // position — but mutsu cannot, because the trim has already erased the
        // difference by the time the parser runs. Matching the newline form is
        // the useful half: it is the one real source ever contains.
        return Err(pod_begin_without_identifier_error(input));
    } else {
        return Err(PError::expected("pod directive"));
    }

    if keyword == "begin" || keyword == "for" {
        // `=begin finish`, `=for end`, ...: a Pod directive is no block name.
        let named = rest.trim_start_matches([' ', '\t']);
        let word_end = named
            .find(|c: char| c.is_whitespace())
            .unwrap_or(named.len());
        let word = &named[..word_end];
        if matches!(
            word,
            "begin" | "end" | "for" | "config" | "alias" | "finish"
        ) {
            return Err(pod_begin_with_directive_error(input, keyword, word));
        }
    }

    // An `=end` no `=begin` opened (#18369).
    if keyword == "end"
        && let Some(target) = rest
            .lines()
            .next()
            .and_then(|l| l.split_whitespace().next())
    {
        return Err(super::pod_delimited::orphan_end_error(input, target));
    }
    if keyword == "begin" {
        // =begin IDENTIFIER ... =end IDENTIFIER
        // Match the identifier and ignore nested matching begin/end blocks.
        let begin_line_end = rest.find('\n').unwrap_or(rest.len());
        let begin_line = &rest[..begin_line_end];
        let target = begin_line.split_whitespace().next().unwrap_or("");
        // `=begin` must be followed by an identifier (the block name).
        if target.is_empty() {
            return Err(pod_begin_without_identifier_error(input));
        }
        let body = rest.get(begin_line_end + 1..).unwrap_or_default();
        super::pod_delimited::skip_body(body, target, margin)
    } else {
        // An abbreviated `=formula` holds one line only (the rest of its own
        // line, else the next non-blank line); what follows is code.
        if keyword == "formula" {
            let end = rest.find('\n').unwrap_or(rest.len());
            let mut after = &rest[end..];
            if rest[..end].trim().is_empty() {
                let mut text = after;
                while let Some(next) = text.strip_prefix('\n') {
                    let line_end = next.find('\n').unwrap_or(next.len());
                    after = &next[line_end..];
                    if !next[..line_end].trim().is_empty() {
                        break;
                    }
                    text = after;
                }
            }
            return Ok((after, ""));
        }
        // =for, =head1, =item, =comment, etc. — skip to end of paragraph (blank line)
        let is_table = keyword == "table";
        let end = rest.find('\n').unwrap_or(rest.len());
        let mut rest = &rest[end..];
        let mut content_lines: Vec<&str> = Vec::new();
        loop {
            if rest.is_empty() {
                break;
            }
            // Consume newline
            if rest.starts_with('\n') {
                rest = &rest[1..];
            } else {
                break;
            }
            // If blank line or another Pod directive, stop. A directive is `=`
            // followed by an identifier; any other `=` line is paragraph text
            // -- above all a table's `====|====` header separator (#9329).
            let line = &rest[..rest.find('\n').unwrap_or(rest.len())];
            // An indented block also ends at a line that is not indented as
            // far as its directive was.
            if rest.is_empty()
                || rest.starts_with('\n')
                || parse_pod_directive_line(line).is_some()
                || (!margin.is_empty() && !line.starts_with(margin))
            {
                break;
            }
            // Collect and skip continuation line
            if let Some(nl) = rest.find('\n') {
                content_lines.push(&rest[..nl]);
                rest = &rest[nl..];
            } else {
                content_lines.push(rest);
                rest = "";
                break;
            }
        }
        if is_table {
            validate_pod_table(&content_lines)?;
        }
        Ok((rest, ""))
    }
}

/// Check that a Pod table has at least some data lines (not all blank).
pub(super) fn validate_pod_table_not_empty(lines: &[&str]) -> PResult<'static, ()> {
    let has_data = lines.iter().any(|l| !l.trim().is_empty());
    if !has_data {
        return Err(PError::expected("Pod table has no data"));
    }
    Ok(("", ()))
}

/// Validate Pod table content lines for =table (paragraph form).
/// Checks for: empty tables, consecutive row separators, mixed column separator types.
fn validate_pod_table(lines: &[&str]) -> PResult<'static, ()> {
    // Filter out blank lines
    let data_lines: Vec<&str> = lines
        .iter()
        .copied()
        .filter(|l| !l.trim().is_empty())
        .collect();

    if data_lines.is_empty() {
        return Err(PError::expected("Pod table has no data"));
    }

    // Check for consecutive row separators and mixed column separator types
    let mut prev_was_separator = false;
    let mut has_visible_sep = false;
    let mut has_ws_sep = false;

    for line in &data_lines {
        let trimmed = line.trim();
        // A row separator is a line of only `=`, `-`, `_`, `+`, `|`, or whitespace
        // that contains at least one separator character
        let is_sep = !trimmed.is_empty()
            && trimmed
                .chars()
                .all(|c| c == '=' || c == '-' || c == '_' || c == '+' || c == ' ');

        if is_sep {
            if prev_was_separator {
                return Err(PError::expected(
                    "Pod table has multiple interior row separator lines",
                ));
            }
            prev_was_separator = true;
        } else {
            prev_was_separator = false;
            // Check column separator type: visible (`|` or `+`) vs whitespace-only
            if trimmed.contains('|') || trimmed.contains('+') {
                has_visible_sep = true;
            } else if trimmed.contains("  ") {
                // Two or more consecutive spaces indicate whitespace column separator
                has_ws_sep = true;
            }
        }
    }

    if has_visible_sep && has_ws_sep {
        return Err(PError::expected(
            "Pod table has a mixture of visible and invisible column-separator types",
        ));
    }

    Ok(("", ()))
}

pub(super) fn parse_pod_directive_line(line: &str) -> Option<(&str, &str)> {
    let trimmed = line.trim_start();
    let rest = trimmed.strip_prefix('=')?;
    if rest.is_empty() || !rest.as_bytes()[0].is_ascii_alphabetic() {
        return None;
    }

    let mut end = 0usize;
    for (idx, ch) in rest.char_indices() {
        if ch.is_ascii_alphanumeric() || ch == '-' || ch == '_' {
            end = idx + ch.len_utf8();
        } else {
            break;
        }
    }
    if end == 0 {
        return None;
    }
    let directive = &rest[..end];
    let after = &rest[end..];
    if let Some(ch) = after.chars().next()
        && !ch.is_whitespace()
    {
        return None;
    }

    let target = after.split_whitespace().next().unwrap_or("");
    Some((directive, target))
}

/// Skip an embedded comment `#<bracket>...<close>`.
/// Returns the remaining input after the comment, or None if not an embedded comment.
/// The opening bracket a `#`` ` comment uses, if it has one at all. Separates
/// "no opening bracket" from "opening bracket that never closes" for the
/// diagnostic in `ws_impl`.
fn embedded_comment_opener(input: &str) -> Option<char> {
    let after = input.strip_prefix("#`")?;
    let open = after.chars().next()?;
    matching_bracket(open).map(|_| open)
}

pub(super) fn skip_embedded_comment(input: &str) -> Option<&str> {
    if !input.starts_with("#\x60") {
        return None;
    }
    let span = crate::source_comments::bracketed_comment_len(input.chars())?;
    input.get(span.bytes..)
}

/// Check if a byte is a valid identifier continuation character.
pub(super) fn is_ident_char(b: Option<u8>) -> bool {
    match b {
        Some(c) => c.is_ascii_alphanumeric() || c == b'_' || c == b'-',
        None => false,
    }
}

/// Check whether the text immediately after a sigil could start a variable
/// name. Unlike `is_ident_char`, a digit returns false because variable names
/// cannot start with one (`%7` is modulo-7, not a hash var).
///
/// A twigil only counts when a NAME actually follows it: rakudo reads
/// `1 %^1` as `1 % ^1` and `1 %.5` as `1 % .5`, not as a variable called
/// `%^1` / `%.5`. Accepting the bare twigil character was what made mutsu
/// refuse `1%^^1` (rakudo's `X::Syntax::DuplicatedPrefix` case in
/// `roast/S03-operators/misc.t`) as an undeclared `%^^1` instead.
pub(super) fn could_start_var_name(after_sigil: &str) -> bool {
    let ident_start = |b: u8| b.is_ascii_alphabetic() || b == b'_' || b >= 0x80;
    let mut bytes = after_sigil.bytes();
    let Some(c) = bytes.next() else {
        return false;
    };
    if ident_start(c) {
        return true;
    }
    match c {
        // Twigils: `%*ENV`, `%?LANG`, `%!attr`, `%.accessor`, `%^placeholder`.
        b'!' | b'*' | b'?' | b'.' | b'^' => bytes.next().is_some_and(ident_start),
        // `%::Foo::bar` (package-qualified) and `%::('name')` (indirect name).
        b':' => bytes
            .next()
            .is_some_and(|b| ident_start(b) || b == b':' || b == b'('),
        // NOT twigils -- these guard the compound-assignment spellings `%=`
        // and `%~...`, which the assignment parser has to see whole.
        b'=' | b'~' => true,
        _ => false,
    }
}

/// Whether `name` may be the label argument of `next`/`last`/`redo`.
///
/// A Raku loop label is an ordinary identifier, with no restriction on case or
/// hyphens — `raku-doc/doc/Type/Label.rakudoc` uses `MY-LABEL:` in its own
/// canonical example, and a lowercase `my-label:` is legal too. So the primary
/// test is whether the name was actually *declared* as a label earlier in the
/// enclosing lexical scope (labels always precede the body that references
/// them), which `is_declared_loop_label` answers exactly.
///
/// The all-caps shape test is kept as a fallback for labels the declaration-site
/// registry never saw — a label crossing an `EVAL`/module boundary, or one
/// attached to a form `labeled_loop_stmt` does not register. It is only ever
/// consulted for names that are *not* registered, so it can add label
/// recognition but never take it away.
pub(super) fn is_loop_label_name(name: &str) -> bool {
    if crate::parser::stmt::simple::is_declared_loop_label(name) {
        return true;
    }
    let mut chars = name.chars();
    let Some(first) = chars.next() else {
        return false;
    };
    if !first.is_ascii_uppercase() && first != '_' {
        return false;
    }
    chars.all(|c| c.is_ascii_uppercase() || c.is_ascii_digit() || c == '_')
}

/// Raku identifier start: underscore or Unicode alphabetic character.
pub(super) fn is_raku_identifier_start(c: char) -> bool {
    c == '_' || (c.is_alphabetic() && !c.is_numeric())
}

/// Raku identifier continuation: start chars, numeric chars (excluding superscript
/// digits which are used as postfix exponentiation operators), and combining marks.
pub(super) fn is_raku_identifier_continue(c: char) -> bool {
    is_raku_identifier_start(c)
        || (c.is_numeric() && !is_superscript_digit(c))
        || unicode_normalization::char::is_combining_mark(c)
}

/// Check if a character is a superscript digit (used for postfix exponentiation).
/// These must NOT be treated as identifier continuation characters so that
/// `$x²` parses as `$x ** 2` rather than variable `$x²`.
fn is_superscript_digit(c: char) -> bool {
    matches!(
        c,
        '\u{2070}'          // ⁰
        | '\u{00B9}'        // ¹
        | '\u{00B2}'        // ²
        | '\u{00B3}'        // ³
        | '\u{2074}'
            ..='\u{2079}'  // ⁴⁵⁶⁷⁸⁹
        | '\u{207A}'        // ⁺
        | '\u{207B}' // ⁻
    )
}

/// Normalize an identifier using canonical composition only (NFC).
///
/// ASCII text is its own NFC (no ASCII character decomposes or composes), so
/// an ASCII name -- nearly every identifier -- is copied as it is, without
/// running the decomposition and recomposition iterators over it (#19807).
// Cost: O(n), n = name length; the NFC iterators only for a non-ASCII name.
pub(super) fn normalize_raku_identifier(name: &str) -> String {
    if name.is_ascii() {
        return name.to_owned();
    }
    name.nfc().collect()
}

/// Skip balanced parentheses starting from an opening `(`.
/// Returns the remaining input after the closing `)`, or the original input if it
/// doesn't start with `(`.
pub(super) fn skip_balanced_parens(input: &str) -> &str {
    if let Some(inner) = input.strip_prefix('(') {
        let mut depth = 1u32;
        let mut rr = inner;
        while depth > 0 && !rr.is_empty() {
            if rr.starts_with('(') {
                depth += 1;
            } else if rr.starts_with(')') {
                depth -= 1;
                if depth == 0 {
                    break;
                }
            }
            rr = &rr[rr.chars().next().unwrap().len_utf8()..];
        }
        rr.strip_prefix(')').unwrap_or(inner)
    } else {
        input
    }
}

/// The argument expression of a custom trait written with angle brackets
/// (`is handling<map grep>`): like `<map grep>` anywhere, several words are a
/// list of strings, one word is that string.
// Cost: O(w), w = words in the argument.
pub(super) fn trait_angle_arg_expr(arg: &str) -> crate::ast::Expr {
    let words = split_angle_words(arg);
    if words.len() <= 1 {
        return crate::ast::Expr::Literal(crate::ast::Literal::from(crate::value::Value::str(
            arg.to_string(),
        )));
    }
    crate::ast::Expr::ArrayLiteral(
        words
            .into_iter()
            .map(|w| {
                crate::ast::Expr::Literal(crate::ast::Literal::from(crate::value::Value::str(
                    w.to_string(),
                )))
            })
            .collect(),
    )
}

/// Parse a `<...>` trait argument (e.g. `is repr<CStruct>`, `is ctype<long>`),
/// depth-tracking nested `<...>` and `\`-escapes. Returns the trimmed content
/// and the input past the closing `>`.
pub(super) fn parse_trait_angle_arg(input: &str) -> PResult<'_, String> {
    let after_open = input
        .strip_prefix('<')
        .ok_or_else(|| PError::expected("trait angle argument"))?;
    let mut depth = 1u32;
    let mut chars = after_open.char_indices();
    while let Some((i, c)) = chars.next() {
        match c {
            '>' => {
                depth -= 1;
                if depth == 0 {
                    let arg = after_open[..i].trim().to_string();
                    let after_close = &after_open[i + 1..];
                    return Ok((after_close, arg));
                }
            }
            '<' => depth += 1,
            '\\' => {
                chars.next();
            }
            _ => {}
        }
    }
    Err(PError::expected("closing '>' in trait argument"))
}

/// Require at least one whitespace character (or comment).
pub(super) fn ws1(input: &str) -> PResult<'_, ()> {
    let (rest, _) = ws(input)?;
    if rest.len() == input.len() {
        return Err(PError::expected("whitespace"));
    }
    Ok((rest, ()))
}

/// Consume unspace: backslash followed by optional whitespace/comments collapses to nothing.
///
/// This handles:
///   - `\ ` — standard unspace with whitespace
///   - `\.` — degenerate unspace (no whitespace, directly followed by operator)
///   - `\#\`(comment)` — unspace with embedded bracketed comment
///   - `\ # end-of-line comment\n` — unspace with line comment
///
/// Returns the remaining input after any unspace, or the original input if no unspace.
pub(super) fn consume_unspace(input: &str) -> &str {
    let Some(after_bs) = input.strip_prefix('\\') else {
        return input;
    };

    // Check what follows the backslash
    let Some(c) = after_bs.chars().next() else {
        return input;
    };

    // Degenerate unspace: backslash directly before a postfix operator
    // (no whitespace at all)
    if c == '.' || c == '(' || c == '[' || c == '{' || c == '<' || c == ',' || c == ':' || c == '>'
    {
        return after_bs;
    }
    // Handle `\++` and `\--` degenerate unspace
    if (c == '+' && after_bs.starts_with("++")) || (c == '-' && after_bs.starts_with("--")) {
        return after_bs;
    }

    // Embedded comment after backslash: `\#`(...)`
    if c == '#' {
        // Check for `\#`(...)` — embedded bracketed comment
        if let Some(after_comment) = skip_embedded_comment(after_bs) {
            return consume_unspace_content(after_comment);
        }
        // `\#` alone without a bracket is NOT unspace
        return input;
    }

    // Standard unspace: backslash + whitespace
    if c.is_whitespace() {
        return consume_unspace_content(after_bs);
    }

    input
}

/// Consume whitespace and embedded comments inside an unspace context.
/// Called after the initial `\` has been consumed.
fn consume_unspace_content(input: &str) -> &str {
    let mut scan = input;
    loop {
        // Skip whitespace
        while let Some(c) = scan.chars().next() {
            if c.is_whitespace() {
                scan = &scan[c.len_utf8()..];
            } else {
                break;
            }
        }
        // Check for embedded comment `#`(...)`
        if (scan.starts_with("#`")
            || scan.starts_with("#\u{300C}")
            || scan.starts_with("#\u{300E}"))
            && let Some(after_comment) = skip_embedded_comment(scan)
        {
            scan = after_comment;
            continue;
        }
        // End-of-line comment: `# comment\n`
        if scan.starts_with('#') {
            if let Some(newline_pos) = scan.find('\n') {
                scan = &scan[newline_pos + 1..];
                continue;
            }
            // Comment extends to end of input
            break;
        }
        // Check for pod comment (=begin/=end, =for, =comment) at start of line
        if (scan.starts_with("=begin ") || scan.starts_with("=begin\t"))
            && let Some(after_pod) = skip_pod_begin_end(scan)
        {
            scan = after_pod;
            continue;
        }
        if (scan.starts_with("=for ") || scan.starts_with("=for\t"))
            && let Some(after_pod) = skip_pod_for(scan)
        {
            scan = after_pod;
            continue;
        }
        if (scan.starts_with("=comment ") || scan.starts_with("=comment\t"))
            && let Some(after_pod) = skip_pod_comment(scan)
        {
            scan = after_pod;
            continue;
        }
        // Check for recursive unspace: `\ \` (unspace inside unspace)
        if scan.starts_with('\\') {
            let inner = consume_unspace(scan);
            if !std::ptr::eq(inner, scan) {
                scan = inner;
                continue;
            }
        }
        break;
    }
    scan
}

/// Skip a pod `=begin TYPE ... =end TYPE` block.
/// Returns the remaining input after the `=end TYPE\n`, or None.
fn skip_pod_begin_end(input: &str) -> Option<&str> {
    // Parse `=begin <type>`
    let rest = input.strip_prefix("=begin")?;
    let rest = rest.strip_prefix(|c: char| c == ' ' || c == '\t')?;
    // Get the type name
    let type_end = rest.find(['\n', '\r']).unwrap_or(rest.len());
    let type_name = rest[..type_end].trim();
    let end_marker = format!("=end {type_name}");
    // Find `=end <type>` at start of a line
    if let Some(pos) = rest.find(&end_marker) {
        let after_end = &rest[pos + end_marker.len()..];
        // Skip to end of line
        if let Some(nl) = after_end.find('\n') {
            return Some(&after_end[nl + 1..]);
        }
        return Some(after_end);
    }
    None
}

/// Skip a pod `=for TYPE ...` block (terminated by blank line).
/// Returns the remaining input after the blank line.
fn skip_pod_for(input: &str) -> Option<&str> {
    let rest = input.strip_prefix("=for")?;
    let rest = rest.strip_prefix(|c: char| c == ' ' || c == '\t')?;
    // Skip until blank line (two consecutive newlines)
    let mut scan = rest;
    loop {
        if let Some(pos) = scan.find('\n') {
            let after_nl = &scan[pos + 1..];
            // Check if next line is blank
            if let Some(rest) = after_nl.strip_prefix('\n') {
                return Some(rest);
            }
            if let Some(rest) = after_nl.strip_prefix("\r\n") {
                return Some(rest);
            }
            scan = after_nl;
        } else {
            return Some("");
        }
    }
}

/// Skip a pod `=comment ...` (single line pod comment, terminated by newline).
/// Returns the remaining input after the newline.
fn skip_pod_comment(input: &str) -> Option<&str> {
    let rest = input.strip_prefix("=comment")?;
    let rest = rest.strip_prefix(|c: char| c == ' ' || c == '\t')?;
    if let Some(pos) = rest.find('\n') {
        Some(&rest[pos + 1..])
    } else {
        Some("")
    }
}

/// Returns true for non-breaking space characters that should not split words in `<...>`.
pub(super) fn is_non_breaking_space(c: char) -> bool {
    matches!(c, '\u{00A0}' | '\u{2007}' | '\u{202F}' | '\u{FEFF}')
}

/// Split angle-list content into words, using breaking whitespace only.
///
/// In Raku `<...>` list quotes, non-breaking spaces are not separators.
pub(super) fn split_angle_words(content: &str) -> Vec<&str> {
    let mut words = Vec::new();
    let mut rest = content;
    loop {
        let (r, _) = take_while_opt(rest, |c: char| {
            c.is_whitespace() && !is_non_breaking_space(c)
        });
        rest = r;
        if rest.is_empty() {
            break;
        }
        let Ok((r, word)) = take_while1(rest, |c: char| {
            !c.is_whitespace() || is_non_breaking_space(c)
        }) else {
            break;
        };
        words.push(word);
        rest = r;
    }
    words
}

/// Whether `spec` (the text starting at a quoting construct's would-be opening
/// delimiter) is really the tail of an *identifier*, not a delimiter.
///
/// A raku identifier may contain `-` and `'` when the next character is
/// alphabetic or `_`, and the quoting constructs lose to that rule: `m-meta-ok`
/// is a call to the routine `m-meta-ok` (raku), never `m` with a `-` delimiter,
/// while `m-1-` IS a match (a digit cannot continue an identifier). Same for
/// `q-a-b`, `tr-a-b-c`, `s'x'y'`, ...
pub(crate) fn delim_is_identifier_continuation(spec: &str) -> bool {
    let mut chars = spec.chars();
    let Some(open) = chars.next() else {
        return false;
    };
    if open != '-' && open != '\'' {
        return false;
    }
    chars.next().is_some_and(|c| c.is_alphabetic() || c == '_')
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn normalize_raku_identifier_matches_nfc() {
        use unicode_normalization::UnicodeNormalization;
        for name in [
            "foo",
            "a-b_c'd",
            "",
            "e\u{301}",
            "\u{e9}t\u{e9}",
            "\u{212b}ngstr\u{f6}m",
            "\u{1100}\u{1161}",
        ] {
            assert_eq!(
                normalize_raku_identifier(name),
                name.nfc().collect::<String>(),
                "{name:?}"
            );
        }
    }

    #[test]
    fn leading_whitespace_agrees_with_char_scan() {
        for s in [
            "",
            "x",
            " x",
            "\t\n x",
            "\n\n  y",
            " \r\n\u{b}\u{c}z",
            "\u{a0}\u{2028} \n\u{3000}q",
            "\u{85}a",
            "é",
            "   ",
            "\n",
        ] {
            let end = s.find(|c: char| !c.is_whitespace()).unwrap_or(s.len());
            let last_newline = s[..end].rfind('\n');
            assert_eq!(leading_whitespace(s), (end, last_newline), "{s:?}");
        }
    }

    #[test]
    fn test_ws_comment() {
        let (rest, _) = ws("  # comment\nhello").unwrap();
        assert_eq!(rest, "hello");
    }

    #[test]
    fn test_pod_begin_end() {
        let input = "=begin pod\nsome docs\n=end pod\ncode";
        let (rest, _) = ws_bol(input).unwrap();
        assert_eq!(rest, "code");
    }

    #[test]
    fn test_pod_begin_end_ignores_inner_end_with_different_target() {
        let input = "=begin pod\n=begin item\nfoo\n=end item\nbar\n=end pod\ncode";
        let (rest, _) = ws_bol(input).unwrap();
        assert_eq!(rest, "code");
    }

    #[test]
    fn test_pod_begin_end_supports_nested_same_target() {
        let input = "=begin pod\n=begin pod\ninner\n=end pod\nouter\n=end pod\ncode";
        let (rest, _) = ws_bol(input).unwrap();
        assert_eq!(rest, "code");
    }

    #[test]
    fn test_pod_for() {
        let input = "=for comment\nsome comment\n\ncode";
        let (rest, _) = ws_bol(input).unwrap();
        assert_eq!(rest, "code");
    }

    #[test]
    fn test_ws_does_not_consume_eq_as_pod() {
        // `=map` after a variable name must NOT be consumed as a Pod block
        let input = "=map 42";
        let (rest, _) = ws(input).unwrap();
        assert_eq!(rest, "=map 42");
    }

    #[test]
    fn test_ws_declarator_doc_block_comment_multiline() {
        let input = "#|{\nalpha\n}\nclass C {}";
        let (rest, _) = ws(input).unwrap();
        assert_eq!(rest, "class C {}");
    }

    #[test]
    fn test_ws_declarator_doc_block_comment_inline() {
        let input = "#|{alpha}class C {}";
        let (rest, _) = ws(input).unwrap();
        assert_eq!(rest, "class C {}");
    }

    #[test]
    fn split_angle_words_splits_breaking_whitespace() {
        let words = split_angle_words("a\tb c\nd");
        assert_eq!(words, vec!["a", "b", "c", "d"]);
    }

    #[test]
    fn split_angle_words_keeps_non_breaking_space_inside_word() {
        let words = split_angle_words("a\u{00A0}b");
        assert_eq!(words, vec!["a\u{00A0}b"]);
    }
}
