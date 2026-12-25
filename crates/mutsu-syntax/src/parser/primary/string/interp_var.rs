use super::*;
use crate::ast::{Expr, Stmt};
use crate::parser::expr::expression;
use crate::parser::primary::var::parse_var_name_from_str;
use crate::symbol::Symbol;

use super::helpers::literal_str;

#[path = "interp_var_index.rs"]
pub(super) mod index;
/// Split a subscript's content on commas that are at the top nesting level
/// (outside `[]`/`{}`/`()`/`<>` and string quotes), so `"@a[1,2]"` /
/// `"%h{$x, $y}"` interpolation builds a slice rather than parsing only the
/// first index. Returns the original string as a single part when there is no
/// top-level comma.
pub fn split_top_level_commas(content: &str) -> Vec<&str> {
    let mut parts = Vec::new();
    let mut depth = 0i32;
    let mut start = 0usize;
    let mut in_s = false;
    let mut in_d = false;
    let bytes = content.as_bytes();
    let mut i = 0;
    while i < bytes.len() {
        let c = bytes[i] as char;
        match c {
            '\'' if !in_d => in_s = !in_s,
            '"' if !in_s => in_d = !in_d,
            '\\' if in_s || in_d => i += 1,
            _ if in_s || in_d => {}
            '[' | '{' | '(' | '<' => depth += 1,
            ']' | '}' | ')' | '>' => depth -= 1,
            ',' if depth == 0 => {
                parts.push(&content[start..i]);
                start = i + 1;
            }
            _ => {}
        }
        i += 1;
    }
    parts.push(&content[start..]);
    parts
}

/// After an `@`/`%` sigil, split off the variable name, allowing an optional
/// attribute twigil (`!` or `.`) or dynamic twigil (`*`) which is kept as a
/// name prefix — matching the non-interpolated parse where `@!attr`/`@.attr`/
/// `@*ARGS` become `ArrayVar("!attr")` / `ArrayVar(".attr")` /
/// `ArrayVar("*ARGS")`. Returns `(twigil_prefixed_name, rest_after_name)`, or
/// `None` when what follows the sigil is not a (possibly twigilled) identifier.
///
/// Without this, `"@!pre.join(".")"` failed to interpolate the private-attribute
/// array (and, with a nested `"..."` method argument, the un-recognized
/// interpolation let the inner quote close the outer string, crashing the parse).
fn split_interp_var_name(var_rest: &str) -> Option<(&str, &str)> {
    let twigil_len = if matches!(
        var_rest.as_bytes().first(),
        Some(b'!') | Some(b'.') | Some(b'*')
    ) && var_rest[1..].starts_with(|c: char| c.is_alphabetic() || c == '_')
    {
        1
    } else if var_rest.starts_with(|c: char| c.is_alphabetic() || c == '_') {
        0
    } else {
        return None;
    };
    let body = &var_rest[twigil_len..];
    // An identifier may contain `-` or `'` only between two word parts
    // (`$foo-bar`, `$don't`, #18326): `"%PDF-{$v}"` is the literal `%PDF-`
    // followed by a block, not a hash named `PDF-`, `"$x-1"` is `$x` then
    // `-1`, and `"'$src' is"` ends the name at the quote.
    let mut end = 0;
    let mut chars = body.char_indices().peekable();
    while let Some((i, c)) = chars.next() {
        if c.is_alphanumeric() || c == '_' {
            end = i + c.len_utf8();
        } else if (c == '-' || c == '\'')
            && chars
                .peek()
                .is_some_and(|&(_, n)| n.is_alphabetic() || n == '_')
        {
            continue;
        } else {
            break;
        }
    }
    // `"@MY::x[0]"`, `"%Foo::h<k>"`: a package-qualified name.
    while let Some(after) = body[end..].strip_prefix("::")
        && after.starts_with(crate::parser::helpers::is_raku_identifier_start)
        && let Some((part, _)) = split_interp_var_name(after)
    {
        end += 2 + part.len();
    }
    let total = twigil_len + end;
    Some((&var_rest[..total], &var_rest[total..]))
}

/// Build the `die X::Obsolete` node for a Perl 5 dereference block written
/// inside an interpolating string (`"${$x}"` / `"@{$x}"`).
///
/// rakudo rejects these while *parsing* the string, but mutsu's interpolation
/// pipeline (`interpolate_string_content` and friends) returns a bare `Expr`
/// with no error channel, so the diagnosis is carried as an expression that
/// throws when the string is built. What matters either way is that a REAL
/// `X::Obsolete` instance reaches `$!`: spelling it as `die "X::Obsolete: ..."`
/// produced an `X::AdHoc` whose class only survived through the native
/// `throws-like`'s message sniffing, so the exception is constructed here with
/// its `.old`/`.replacement` attributes and embedded as a literal.
fn obsolete_p5_deref_throw(sigil: char, inner: &str) -> Expr {
    let error = crate::ast::compile_error::CompileError::obsolete_p5_deref(sigil, inner);
    let payload = match crate::parse_hooks::compile_error_value(&error) {
        Some(payload) => crate::ast::Expr::Host(payload),
        // A tool that only parses throws the message.
        None => Expr::Literal(crate::ast::Literal::str(error.message())),
    };
    Expr::Call {
        name: Symbol::intern("die"),
        args: vec![payload],
        listop: false,
    }
}

/// `"$(EXPR)"` with no postfix: the segment `rakuast` renders as the item
/// contextualizer (`DoStmt(EXPR)`, see `contextualizer::view_segment`). A
/// segment is stringified, so itemizing its value changes nothing.
// Cost: O(1).
fn item_segment(expr: Expr) -> Expr {
    match expr {
        Expr::Grouped(contents) => Expr::DoStmt(Box::new(Stmt::Expr(*contents))),
        Expr::Contextualizer {
            kind: crate::ast::ContextKind::Item,
            inner,
        } => match *inner {
            Expr::Grouped(contents) => Expr::DoStmt(Box::new(Stmt::Expr(*contents))),
            inner => Expr::Contextualizer {
                kind: crate::ast::ContextKind::Item,
                inner: Box::new(inner),
            },
        },
        other => other,
    }
}

/// Try to interpolate a `$var` or `@var` at the current position.
/// Returns `Some(remaining_input)` if interpolation was performed, `None` otherwise.
pub fn try_interpolate_var<'a>(
    rest: &'a str,
    parts: &mut Vec<Expr>,
    current: &mut String,
) -> Option<&'a str> {
    use index::parse_postcircumfix_index;
    if rest.starts_with('$') && rest.len() > 1 {
        let next = rest[1..].chars().next()?;
        // Special variable $/ (match variable)
        if next == '/' {
            if !current.is_empty() {
                parts.push(Expr::Literal(literal_str(std::mem::take(current))));
            }
            let var_expr = Expr::Var("/".to_string());
            let (expr, var_rest) = parse_postcircumfix_index(&rest[2..], var_expr);
            let (expr, var_rest) = try_parse_interp_method_call(var_rest, expr);
            parts.push(expr);
            return Some(var_rest);
        }
        // $<key> is sugar for $/<key> (named capture shorthand)
        if next == '<'
            && let Some(after_lt) = rest.strip_prefix("$<")
            && let Some(end) = after_lt.find('>')
        {
            if !current.is_empty() {
                parts.push(Expr::Literal(literal_str(std::mem::take(current))));
            }
            let key = &after_lt[..end];
            let var_expr = Expr::Var("/".to_string());
            let var_rest = &after_lt[end + 1..];
            let (expr, var_rest) = if key.is_empty() {
                // `$<>` is the zen slice of `$/` (the Match itself), so a
                // following subscript indexes the Match: `"$<>[0]"`.
                parse_postcircumfix_index(var_rest, var_expr)
            } else {
                // The same capture-variable read a bare `$<key>` compiles to,
                // so it also works where `$/` is not a Match yet — a
                // subrule's argument list (`<.panic: "dup $<name>">`) is
                // evaluated against the in-progress captures.
                (Expr::CaptureVar(key.to_string()), var_rest)
            };
            let (expr, var_rest) = try_parse_interp_method_call(var_rest, expr);
            parts.push(expr);
            return Some(var_rest);
        }
        // Numeric capture variables: $0, $1, $2, ... in any script's digits.
        let ascii_digit = crate::ucd::numeric::unicode_decimal_digit_ascii;
        if ascii_digit(next).is_some() {
            if !current.is_empty() {
                parts.push(Expr::Literal(literal_str(std::mem::take(current))));
            }
            let var_rest = &rest[1..];
            let end = var_rest
                .find(|c: char| ascii_digit(c).is_none())
                .unwrap_or(var_rest.len());
            let digits: String = var_rest[..end].chars().filter_map(ascii_digit).collect();
            // $0, $1 etc. are positional captures — Index into $/
            let index_val: i64 = digits.parse().unwrap_or(0);
            let expr = Expr::Index {
                target: Box::new(Expr::Var("/".to_string())),
                index: Box::new(Expr::Literal(crate::ast::Literal::int(index_val))),
                is_positional: true,
                spelling: Default::default(),
            };
            // A numbered capture is a Match, so a trailing subscript accesses its
            // nested captures: `$0[0]` (positional sub-capture) / `$0<name>` /
            // `$0{...}`. Without this the `[0]` was left as a literal fragment.
            let (expr, var_rest) = parse_postcircumfix_index(&var_rest[end..], expr);
            let (expr, var_rest) = try_parse_interp_method_call(var_rest, expr);
            parts.push(expr);
            return Some(var_rest);
        }
        // `$(...)` is the item contextualizer it is outside a string.
        if next == '('
            && let Ok((after, expr)) = crate::parser::primary::var::scalar_var(rest)
        {
            if !current.is_empty() {
                parts.push(Expr::Literal(literal_str(std::mem::take(current))));
            }
            // A postfix chain continues the interpolation, as after a
            // `$name`: `"$(1, 2)[0]"`, `"$(@a).elems()"`.
            let (expr, after) = parse_postcircumfix_index(after, expr);
            let (expr, after) = try_parse_interp_call(after, expr);
            let (expr, after) = try_parse_interp_method_call(after, expr);
            parts.push(item_segment(expr));
            return Some(after);
        }
        // Contents the term parser declines.
        if next == '(' {
            let after_dollar = &rest[1..];
            // Find matching closing paren
            let mut depth = 0usize;
            let mut paren_end = None;
            for (idx, ch) in after_dollar.char_indices() {
                if ch == '(' {
                    depth += 1;
                } else if ch == ')' {
                    depth -= 1;
                    if depth == 0 {
                        paren_end = Some(idx);
                        break;
                    }
                }
            }
            if let Some(pe) = paren_end {
                let inner = &after_dollar[1..pe];
                let remainder = &after_dollar[pe + 1..];
                // Try parsing as statement list first (supports if/for modifiers)
                let parsed = if let Ok((leftover, stmts)) =
                    crate::parser::stmt::stmt_list_pub(inner.trim())
                    && leftover.trim().is_empty()
                    && !stmts.is_empty()
                {
                    // When there's a single statement, use DoStmt so that
                    // For/If/etc. get expression-level compilation that
                    // collects results (e.g. list comprehensions).
                    if stmts.len() == 1 {
                        Some(Expr::DoStmt(Box::new(stmts.into_iter().next().unwrap())))
                    } else {
                        Some(Expr::desugar_block(stmts))
                    }
                } else if let Ok((leftover, expr)) = expression(inner.trim()) {
                    interp_error::refuse_second_term(leftover);
                    leftover.trim().is_empty().then_some(expr)
                } else {
                    None
                };
                if let Some(expr) = parsed {
                    if !current.is_empty() {
                        parts.push(Expr::Literal(literal_str(std::mem::take(current))));
                    }
                    // A postfix chain continues the interpolation, as after
                    // a `$name`: `"$(1, 2)[0]"`, `"$(@a).elems()"`.
                    let (expr, remainder) = parse_postcircumfix_index(remainder, expr);
                    let (expr, remainder) = try_parse_interp_call(remainder, expr);
                    let (expr, remainder) = try_parse_interp_method_call(remainder, expr);
                    parts.push(expr);
                    return Some(remainder);
                }
            }
        }
        // An itemizer (`"$()"`, `"$[1, 2]"`), a RakuDoc variable (`"$=pod"`)
        // and a slang's (`"$~MAIN"`): the terms they are outside a string.
        let after_twigil = &rest[1 + next.len_utf8()..];
        if (next == '['
            || (next == '='
                && ["pod", "finish", "data"]
                    .iter()
                    .any(|v| after_twigil.starts_with(v)))
            || (next == '~' && after_twigil.starts_with(|c: char| c.is_ascii_uppercase())))
            && let Ok((after, expr)) = crate::parser::primary::var::scalar_var(rest)
        {
            if !current.is_empty() {
                parts.push(Expr::Literal(literal_str(std::mem::take(current))));
            }
            let (expr, after) = parse_postcircumfix_index(after, expr);
            let (expr, after) = try_parse_interp_method_call(after, expr);
            parts.push(expr);
            return Some(after);
        }
        // `${...}` is either Raku's item contextualizer over the `{...}`
        // circumfix (`"${:a}"` interpolates the one-pair hash) or the Perl 5
        // scalar dereference, which is X::Obsolete. rakudo's guard decides —
        // see `is_brace_contextualizer`.
        if next == '{' {
            if let Ok((remainder, expr)) =
                crate::parser::primary::container::itemized_brace_expr(rest)
            {
                if !current.is_empty() {
                    parts.push(Expr::Literal(literal_str(std::mem::take(current))));
                }
                parts.push(expr);
                return Some(remainder);
            }
            if !current.is_empty() {
                parts.push(Expr::Literal(literal_str(std::mem::take(current))));
            }
            let after_brace = &rest[2..];
            let end = after_brace.find('}').unwrap_or(after_brace.len());
            parts.push(obsolete_p5_deref_throw('$', &after_brace[..end]));
            return Some(if end < after_brace.len() {
                &after_brace[end + 1..]
            } else {
                after_brace
            });
        }
        if next.is_alphabetic()
            || next == '_'
            || next == '*'
            || next == '?'
            || next == '!'
            || next == '^'
            || (next == ':'
                && rest[2..]
                    .chars()
                    .next()
                    .is_some_and(crate::parser::helpers::is_raku_identifier_start))
        {
            if !current.is_empty() {
                parts.push(Expr::Literal(literal_str(std::mem::take(current))));
            }
            let var_rest = &rest[1..];
            let (var_rest, var_name) = parse_var_name_from_str(var_rest);
            // `$?LINE`/`$?TABSTOP` are compile-time constants substituted at their
            // source position, exactly as the non-interpolated scalar-var parser
            // does. Without this the interpolation produced a runtime `Var("?LINE")`
            // that resolves to the empty string (`"line $?LINE"` -> `"line "`).
            if var_name == "?LINE" {
                let line = crate::parser::primary::current_line_number(rest);
                parts.push(crate::parser::primary::var::compiler_var(
                    Expr::Literal(crate::ast::Literal::int(line)),
                    "$?LINE",
                ));
                return Some(var_rest);
            }
            if var_name == "?TABSTOP" {
                parts.push(crate::parser::primary::var::compiler_var(
                    Expr::Literal(crate::ast::Literal::int(8)),
                    "$?TABSTOP",
                ));
                return Some(var_rest);
            }
            if var_name == "?FILE"
                && let Some(file) = crate::parser::stmt::simple::parser_source_file()
            {
                parts.push(crate::parser::primary::var::compiler_var(
                    Expr::Literal(literal_str(crate::module_display_files::display_owned(
                        file,
                    ))),
                    "$?FILE",
                ));
                return Some(var_rest);
            }
            // An interpolated `$self` is the user lexical, not the `self` term —
            // it takes the reserved key like every other `$`-sigiled `self`
            // (ADR-0061).
            let (expr, var_rest) = parse_postcircumfix_index(
                var_rest,
                Expr::source_identifier(crate::ast::scalar_var_expr(var_name), rest),
            );
            // Handle postcircumfix call interpolation: "$var()" / "$var(args)"
            let (expr, var_rest) = try_parse_interp_call(var_rest, expr);
            // Handle method call interpolation: "$var.method()" or "$var.method"
            let (expr, var_rest) = try_parse_interp_method_call(var_rest, expr);
            parts.push(expr);
            return Some(var_rest);
        }
        if next == '.' {
            let after_dot = &rest[2..];
            if !after_dot.is_empty() {
                let first = after_dot.as_bytes()[0];
                if first.is_ascii_alphabetic() || first == b'_' {
                    if !current.is_empty() {
                        parts.push(Expr::Literal(literal_str(std::mem::take(current))));
                    }
                    let end = after_dot
                        .find(|c: char| !c.is_alphanumeric() && c != '_' && c != '-')
                        .unwrap_or(after_dot.len());
                    let attr_name = &after_dot[..end];
                    let var_name = format!(".{}", attr_name);
                    let after_name = &after_dot[end..];
                    // `$.name()` / `$.name(args)`: the accessor called with explicit parens.
                    // Rebuild as `self.name(args)` (matching the non-interpolated parse) instead
                    // of leaving the `()` as a literal string fragment.
                    let (expr, after_name) =
                        match try_parse_interp_self_accessor_call(after_name, attr_name) {
                            Some((e, r)) => (e, r),
                            None => (Expr::Var(var_name), after_name),
                        };
                    let (expr, remainder) = parse_postcircumfix_index(after_name, expr);
                    let (expr, remainder) = try_parse_interp_method_call(remainder, expr);
                    parts.push(expr);
                    return Some(remainder);
                }
            }
        }
        // Double-sigil interpolation: $$name, $@name, $%name, $&name
        if let Some(result) =
            try_double_sigil_interp(rest, parts, current, parse_postcircumfix_index)
        {
            return Some(result);
        }
    }
    if rest.starts_with('@') && rest.len() > 1 {
        let next = rest.as_bytes()[1] as char;
        // Double-sigil interpolation: @$name, @@name, @%name, @&name
        if matches!(next, '$' | '@' | '%' | '&')
            && let Some(result) =
                try_double_sigil_interp(rest, parts, current, parse_postcircumfix_index)
        {
            return Some(result);
        }
        // `@{...}` is the Perl 5 array dereference — X::Obsolete — unless
        // rakudo's guard exempts the braces (see `is_brace_contextualizer`).
        // When it does, the `@` is *not* an interpolation trigger at all:
        // rakudo leaves it as a literal `@` and interpolates `{...}` as an
        // ordinary block, so `"@{:a}"` is `@` followed by the hash. Falling
        // through here reproduces that.
        if next == '{'
            && !crate::parser::primary::var::is_brace_contextualizer(
                crate::parser::primary::var::brace_deref_text(&rest[1..]),
            )
        {
            if !current.is_empty() {
                parts.push(Expr::Literal(literal_str(std::mem::take(current))));
            }
            let after_brace = &rest[2..];
            let end = after_brace.find('}').unwrap_or(after_brace.len());
            parts.push(obsolete_p5_deref_throw('@', &after_brace[..end]));
            return Some(if end < after_brace.len() {
                &after_brace[end + 1..]
            } else {
                after_brace
            });
        }
        if next == '('
            && let Some(result) = super::interp_contextualizer::try_contextualizer_interp(
                rest,
                parts,
                current,
                parse_postcircumfix_index,
            )
        {
            return Some(result);
        }
        if let Some((name, after_name)) = split_interp_var_name(&rest[1..]) {
            let expr = Expr::source_identifier(Expr::ArrayVar(name.to_string()), rest);
            let mut remainder = after_name;
            // Zen-slice interpolation: "@arr[]" and "@arr.[]" should interpolate the array value
            let mut consumed = false;
            let mut expr = expr;
            if let Some(r) = remainder.strip_prefix(".[]") {
                remainder = r;
                consumed = true;
                expr = Expr::ZenSlice(Box::new(expr));
            } else if let Some(r) = remainder.strip_prefix("[]") {
                remainder = r;
                consumed = true;
                expr = Expr::ZenSlice(Box::new(expr));
            }
            let (expr, remainder) = parse_postcircumfix_index(remainder, expr);
            // `"%h<a>(1)"`: a call of the element.
            let (expr, remainder) = if remainder.len() < after_name.len() {
                try_parse_interp_call(remainder, expr)
            } else {
                (expr, remainder)
            };
            // Try method call interpolation: "@arr.method()" or "@arr.join(' ')"
            let (expr, remainder) = try_parse_interp_method_call(remainder, expr);
            if !consumed && remainder.len() == after_name.len() {
                // @array without postcircumfix ([], [n], <key>) or .method() is literal
                return None;
            }
            if !current.is_empty() {
                parts.push(Expr::Literal(literal_str(std::mem::take(current))));
            }
            parts.push(expr);
            return Some(remainder);
        }
    }
    if rest.starts_with('%') && rest.len() > 1 {
        let next = rest.as_bytes()[1] as char;
        // Double-sigil interpolation: %$name, %@name, %%name, %&name
        if matches!(next, '$' | '@' | '%' | '&')
            && let Some(result) =
                try_double_sigil_interp(rest, parts, current, parse_postcircumfix_index)
        {
            return Some(result);
        }
        if next == '('
            && let Some(result) = super::interp_contextualizer::try_contextualizer_interp(
                rest,
                parts,
                current,
                parse_postcircumfix_index,
            )
        {
            return Some(result);
        }
        if let Some((name, tail)) = split_interp_var_name(&rest[1..]) {
            let expr = Expr::source_identifier(Expr::HashVar(name.to_string()), rest);
            // Zen-slice: %hash{} should stringify the whole hash
            if let Some(r) = tail.strip_prefix("{}") {
                if !current.is_empty() {
                    parts.push(Expr::Literal(literal_str(std::mem::take(current))));
                }
                parts.push(Expr::ZenSlice(Box::new(expr)));
                return Some(r);
            }
            // Zen-slice: %hash<> should stringify the whole hash
            if let Some(after_zen) = tail.strip_prefix("<>") {
                if !current.is_empty() {
                    parts.push(Expr::Literal(literal_str(std::mem::take(current))));
                }
                parts.push(expr);
                return Some(after_zen);
            }
            // Zen-slice: %hash[] should stringify the whole hash
            if let Some(r) = tail.strip_prefix("[]") {
                if !current.is_empty() {
                    parts.push(Expr::Literal(literal_str(std::mem::take(current))));
                }
                parts.push(expr);
                return Some(r);
            }
            let (expr, remainder) = parse_postcircumfix_index(tail, expr);
            // `"%h<a>(1)"`: a call of the element.
            let (expr, remainder) = if remainder.len() < tail.len() {
                try_parse_interp_call(remainder, expr)
            } else {
                (expr, remainder)
            };
            // Also allow a trailing method call: `%hash.keys()` (mirrors the
            // `@array.method()` branch above). `try_parse_interp_method_call`
            // only commits when the chain ends in parens, matching Raku.
            let (expr, remainder) = try_parse_interp_method_call(remainder, expr);
            // In qq-like strings, `%hash` without a postcircumfix or method call
            // remains literal. Only interpolate for explicit access forms like
            // `%hash<key>` / `%hash{...}` / `%hash.method()`.
            if remainder.len() == tail.len() {
                return None;
            }
            if !current.is_empty() {
                parts.push(Expr::Literal(literal_str(std::mem::take(current))));
            }
            parts.push(expr);
            return Some(remainder);
        }
    }
    // &func() interpolation — only with parentheses
    if rest.starts_with('&') && rest.len() > 1 {
        let next = rest.as_bytes()[1] as char;
        // Double-sigil interpolation: &$name, &@name, &%name
        if matches!(next, '$' | '@' | '%')
            && let Some(result) =
                try_double_sigil_interp(rest, parts, current, parse_postcircumfix_index)
        {
            return Some(result);
        }
        if next == '('
            && let Some(result) = super::interp_contextualizer::try_contextualizer_interp(
                rest,
                parts,
                current,
                parse_postcircumfix_index,
            )
        {
            return Some(result);
        }
        if (next.is_alphabetic() || next == '_')
            && let Some(result) = super::interp_code_call::try_code_call_interp(
                rest,
                parts,
                current,
                parse_postcircumfix_index,
            )
        {
            return Some(result);
        }
    }
    None
}
