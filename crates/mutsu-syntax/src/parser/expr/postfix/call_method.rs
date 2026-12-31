use crate::ast::Expr;
use crate::parser::expr::precedence::brace_goal::with_comma_goal;
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PResult, parse_char};
use crate::symbol::Symbol;

pub fn auto_invoke_bareword_method_target(expr: Expr) -> Expr {
    let Expr::BareWord(name) = expr else {
        return expr;
    };
    // `self` is a term of the grammar, whatever routine has the name.
    if name == "self" {
        return Expr::BareWord(name);
    }
    // When a name is declared as a type (class/role/grammar/enum) in scope, a
    // bareword-dot like `foo.new` is a method call on the type object, NOT a
    // call to a same-named sub. The type shadows the sub for this syntax — e.g.
    // a file-scope `sub foo` plus an inner `my class foo` (S06-advanced/wrap.t).
    // A declared enum value of the same name is a term and shadows the sub
    // the same way (`enum U <mins>; sub mins($n) {...}; mins.value`).
    if crate::parser::stmt::simple::is_user_declared_type(&name)
        || crate::parser::stmt::simple::is_user_declared_enum_value(&name)
    {
        return Expr::BareWord(name);
    }
    // A sigilless parameter or `my \name` in an inner scope (`sub f(|c) { c.hash }`)
    // is the term, whatever routine of that name an outer scope declares.
    if crate::parser::stmt::simple::match_user_declared_term_symbol(&name)
        .is_some_and(|(_, consumed, callable)| !callable && consumed == name.len())
    {
        return Expr::BareWord(name);
    }
    if crate::parser::stmt::simple::is_user_declared_sub(&name)
        || crate::parser::stmt::simple::is_imported_function(&name)
    {
        // Written without parentheses (`make-seq.tail`): RakuAST's
        // `Call::Name::WithoutParentheses`, deparsed `(make-seq).tail`.
        let call = Expr::Call {
            name: Symbol::intern(&name),
            args: Vec::new(),
            listop: true,
        };
        return crate::parser::primary::ident::export_term_or_call(&name, call);
    }
    Expr::BareWord(name)
}

pub fn append_call_arg(expr: &mut Expr, arg: Expr) -> bool {
    // A call remembered as spelled in a particular way (the dotty infix call
    // of `$x\n.meth(...)`) still takes the adverb.
    let mut expr = expr;
    while let Expr::Spelled(spelled) = expr {
        expr = &mut spelled.expr;
    }
    match expr {
        Expr::Call { args, .. } | Expr::UserRoutineCall { args, .. } => {
            // The call-site marker of `f()` stays last, where the light call
            // paths look for it.
            let marked = args
                .last()
                .is_some_and(crate::parser::sink_describe::is_callsite_line_marker);
            args.insert(args.len() - usize::from(marked), arg);
            true
        }
        Expr::MethodCall { args, .. } => {
            args.push(arg);
            true
        }
        Expr::CallOn { args, .. } => {
            args.push(arg);
            true
        }
        Expr::HyperMethodCall { args, .. } => {
            args.push(arg);
            true
        }
        Expr::HyperMethodCallDynamic { args, .. } => {
            args.push(arg);
            true
        }
        _ => false,
    }
}

/// Result of parsing bracket indices — either a single-dimension index or
/// a multi-dimensional (semicolon-separated) index.
pub enum ParsedBracketIndex {
    /// Normal single-dimension index (possibly comma-separated list).
    Single(Expr),
    /// Multi-dimensional index: dimensions separated by semicolons.
    /// Each dimension can itself be a comma-separated list.
    MultiDim(Vec<Expr>),
}

pub fn parse_bracket_indices_inner(input: &str) -> PResult<'_, ParsedBracketIndex> {
    // A subscript holds a `semilist`, whose statements are numbered for `use trace`.
    let semilist = crate::parser::stmt::trace::semilist_open(input);
    let result = crate::parser::unclosed::inside(crate::parser::unclosed::SUBSCRIPT, input, || {
        with_comma_goal(false, || parse_bracket_indices_body(input))
    });
    match (&result, semilist) {
        (Ok((rest, _)), Some(list)) => list.close_at(ws(rest).map_or(rest, |(r, _)| r)),
        (Err(_), Some(list)) => list.abandon(),
        _ => {}
    }
    result
}

/// Whether `expr` is a sequence (`a ... b`, `a ...^ b`) without parentheses.
// Cost: O(1).
fn is_sequence(expr: &Expr) -> bool {
    use crate::token_kind::TokenKind;
    matches!(
        expr,
        Expr::Binary {
            op: TokenKind::DotDotDot | TokenKind::DotDotDotCaret,
            ..
        }
    )
}

/// The sequence `sequence` holds, seeded with the items of `seed` before its own.
// Cost: O(n), n = items.
fn seed_sequence(mut seed: Vec<Expr>, mut sequence: Vec<Expr>) -> Expr {
    match sequence.pop() {
        Some(Expr::Binary {
            left,
            op,
            right,
            form,
        }) => {
            seed.push(*left);
            Expr::Binary {
                left: Box::new(Expr::ArrayLiteral(seed)),
                op,
                right,
                form,
            }
        }
        other => {
            seed.extend(other);
            Expr::ArrayLiteral(seed)
        }
    }
}

/// One dimension of a subscript from its comma-separated `items`. A list infix
/// is looser than the comma, as in parentheses: `@a[0, 1 X+ 2]` is
/// `@a[(0, 1) X+ 2]`.
// Cost: O(n), n = items.
fn subscript_dimension(mut items: Vec<Expr>, trailing_comma: bool) -> Expr {
    match items.len() {
        1 if !trailing_comma => items.remove(0),
        0 | 1 => crate::parser::list_or_feed(items),
        _ => crate::rakuast::list_infix::finalize_paren_list(items),
    }
}

fn parse_bracket_indices_body(input: &str) -> PResult<'_, ParsedBracketIndex> {
    // Allow phaser-only blocks (e.g. `%h{ CATCH { } }`) inside subscripts.
    // In Raku this evaluates the block which returns Nil and then indexes
    // the hash with Nil; we represent it as a Whatever placeholder to keep
    // parsing alive (the evaluation will produce a Nil result at runtime).
    {
        let probe = input.trim_start();
        if probe.starts_with("CATCH") || probe.starts_with("CONTROL") {
            let kw_len = if probe.starts_with("CATCH") { 5 } else { 7 };
            let after_kw = &probe[kw_len..];
            if after_kw.is_empty()
                || after_kw.starts_with(' ')
                || after_kw.starts_with('\t')
                || after_kw.starts_with('{')
            {
                // Skip whitespace, then parse the phaser body block and discard.
                let (r, _) = ws(after_kw)?;
                if r.starts_with('{') {
                    // Skip a balanced brace block.
                    let bytes = r.as_bytes();
                    let mut depth = 0i32;
                    let mut i = 0;
                    while i < bytes.len() {
                        match bytes[i] {
                            b'{' => depth += 1,
                            b'}' => {
                                depth -= 1;
                                if depth == 0 {
                                    i += 1;
                                    break;
                                }
                            }
                            _ => {}
                        }
                        i += 1;
                    }
                    let after_block = &r[i..];
                    let (after_block, _) = ws(after_block)?;
                    return Ok((after_block, ParsedBracketIndex::Single(Expr::Whatever)));
                }
            }
        }
    }
    let (r, first) = crate::parser::expr::expression_no_feed(input)?;
    // A bracket subscript is a semilist, so its first expression can carry an
    // inline statement modifier just like an array or parenthesized composer:
    // `%h{S/b/c/ with $key}`. The ordinary expression parser deliberately
    // leaves statement modifiers to statement/composer callers; without this
    // handoff the modifier's keyword is reported as an unexpected second term.
    let (r, first) = {
        let (after_ws, _) = ws(r)?;
        match crate::parser::primary::container::try_inline_modifier(after_ws, || first.clone()) {
            Some(result) => result?,
            None => (r, first),
        }
    };
    let mut current_dim = vec![first];
    let mut dimensions: Vec<Expr> = Vec::new();
    let mut has_semicolons = false;
    let mut has_trailing_comma = false;
    let mut r = r;
    loop {
        let (r2, _) = ws(r)?;
        if r2.starts_with(',') {
            let (r3, _) = parse_char(r2, ',')?;
            let (r3, _) = ws(r3)?;
            // Handle trailing comma before ']', '}' (`%h{"a",}`) or ';'
            if r3.starts_with([']', '}', ';']) {
                has_trailing_comma = true;
                crate::parser::expr::precedence::end_with_comma(&mut current_dim);
                r = r3;
                continue;
            }
            let (r3, next) = crate::parser::expr::expression_no_feed(r3)?;
            // `@a[0, 2 ... *]` — the sequence operator's seed is the WHOLE
            // preceding comma list, not just its immediate left operand
            // (raku parses this as `(0, 2) ... *`). When a comma item turns out
            // to be a sequence, fold the items gathered so far into its seed.
            if is_sequence(crate::parser::expr::precedence::first_loose_operand(&next)) {
                let seed = std::mem::take(&mut current_dim);
                current_dim = vec![crate::parser::expr::precedence::join_inside_loose(
                    seed,
                    vec![next],
                    seed_sequence,
                )];
            } else {
                current_dim.push(next);
            }
            r = r3;
            continue;
        }
        if crate::parser::expr::starts_with_feed(r2) {
            // `@a[0, 1 ==> f()]`: the dimension so far is the feed's source.
            let source = subscript_dimension(std::mem::take(&mut current_dim), has_trailing_comma);
            let (r3, feed) = crate::parser::expr::feed_tail(r2, source)?;
            current_dim = vec![feed];
            has_trailing_comma = false;
            r = r3;
            continue;
        }
        if r2.starts_with(';') {
            has_semicolons = true;
            // Finish current dimension
            let dim_expr =
                subscript_dimension(std::mem::take(&mut current_dim), has_trailing_comma);
            has_trailing_comma = false;
            dimensions.push(dim_expr);
            current_dim = Vec::new();
            let (r3, _) = parse_char(r2, ';')?;
            let (mut r3, _) = ws(r3)?;
            // `@a[1;;0]`: each further `;` ends an empty statement, a `Nil` dimension.
            while let Some(after) = r3.strip_prefix(';') {
                dimensions.push(Expr::Literal(crate::ast::Literal::NIL));
                r3 = ws(after)?.0;
            }
            // A subscript holds a *semilist*, so the `;` may be a terminator
            // rather than a dimension separator: `@!kept[ $i ?? $a !! $b; ] = ...`
            // (Data::RandomKeep) is the one-dimensional `@!kept[...]`, not a
            // two-dimensional index whose second dimension is missing. Only the
            // subscript's own closer can follow, so peeking at it is enough.
            if r3.starts_with(']') || r3.starts_with('}') {
                return Ok((
                    r3,
                    if dimensions.len() == 1 {
                        ParsedBracketIndex::Single(dimensions.remove(0))
                    } else {
                        ParsedBracketIndex::MultiDim(dimensions)
                    },
                ));
            }
            let (r3, next) = crate::parser::expr::expression_no_feed(r3)?;
            current_dim.push(next);
            r = r3;
            continue;
        }
        if has_semicolons {
            // Finish last dimension
            let dim_expr = subscript_dimension(current_dim, has_trailing_comma);
            dimensions.push(dim_expr);
            return Ok((r2, ParsedBracketIndex::MultiDim(dimensions)));
        }
        return Ok((
            r2,
            ParsedBracketIndex::Single(subscript_dimension(current_dim, has_trailing_comma)),
        ));
    }
}

/// Result of parsing a quoted method name.
pub enum QuotedMethodName {
    /// Static method name (single-quoted or double-quoted without interpolation)
    Static(String),
    /// Dynamic method name (double-quoted with interpolation)
    Dynamic(Expr),
}

/// [`parse_quoted_method_name`] where a call must follow: rakudo stops the
/// parse on a quoted name with no parenthesized arguments (`$s.'uc'`).
// Cost: O(n), n = length of the quoted name.
pub fn parse_called_quoted_method_name(
    input: &str,
) -> Result<Option<(&str, QuotedMethodName)>, crate::parser::PError> {
    match parse_quoted_method_name(input) {
        Some((rest, _)) if !quoted_method_call_follows(rest) => {
            Err(quoted_method_needs_arguments().or_at(rest))
        }
        parsed => Ok(parsed),
    }
}

/// Whether `rest`, the text after a quoted method name, may start its call.
// Cost: O(1).
pub fn quoted_method_call_follows(rest: &str) -> bool {
    rest.starts_with(['(', '\\']) || rest.starts_with(".(")
}

/// rakudo's refusal of a quoted method name without arguments.
pub fn quoted_method_needs_arguments() -> crate::parser::PError {
    const COMPLAINT: &str = "Quoted method name requires parenthesized arguments. \
         If you meant to concatenate two strings, use '~'.";
    let text = || crate::ast::compile_error::ErrAttr::str(COMPLAINT.to_string());
    let error = crate::ast::compile_error::CompileError::make_exception(
        "X::Comp::AdHoc",
        &[("message", text()), ("payload", text())],
    );
    crate::parser::PError::fatal_with_exception(COMPLAINT.to_string(), Box::new(error))
}

pub fn parse_quoted_method_name(input: &str) -> Option<(&str, QuotedMethodName)> {
    if input.starts_with('\'') {
        // Single-quoted: no interpolation
        let start = 1;
        let mut end = None;
        for (i, c) in input[start..].char_indices() {
            if c == '\'' {
                end = Some(i);
                break;
            }
        }
        let end = end?;
        let content = &input[start..start + end];
        let rest = &input[start + end + 1..];
        return Some((rest, QuotedMethodName::Static(content.to_string())));
    }
    if input.starts_with('"') {
        // Double-quoted: may have interpolation. A `{ … }` interpolation block can
        // itself contain `"`-delimited string literals (`."{$c++; "new"}"`), so the
        // closing quote of the method name is only the `"` seen at brace-depth 0
        // and outside any inner string literal.
        let start = 1;
        let mut escaped = false;
        let mut brace_depth = 0i32;
        let mut in_inner_str = false;
        let mut end = None;
        for (i, c) in input[start..].char_indices() {
            if escaped {
                escaped = false;
                continue;
            }
            if c == '\\' {
                escaped = true;
                continue;
            }
            if in_inner_str {
                // Inside a `"…"` literal nested in a `{ … }` block: only its own
                // closing quote matters; braces here are string content.
                if c == '"' {
                    in_inner_str = false;
                }
                continue;
            }
            match c {
                '{' => brace_depth += 1,
                '}' => brace_depth = (brace_depth - 1).max(0),
                '"' if brace_depth == 0 => {
                    end = Some(i);
                    break;
                }
                '"' => in_inner_str = true,
                _ => {}
            }
        }
        let end = end?;
        let content = &input[start..start + end];
        let rest = &input[start + end + 1..];
        // Check if content has interpolation
        if content.contains('$') || content.contains('@') || content.contains('{') {
            use crate::parser::primary::string::interpolate_string_content_with_modes;
            let name_expr = interpolate_string_content_with_modes(content, true, true).ok()?;
            return Some((rest, QuotedMethodName::Dynamic(name_expr)));
        }
        return Some((rest, QuotedMethodName::Static(content.to_string())));
    }
    None
}

pub fn parse_private_method_name(input: &str) -> Option<(&str, String)> {
    let mut rest = input;
    let mut name = String::new();
    let mut first = true;
    loop {
        // Private method names follow standard Raku identifier rules, which
        // allow hyphens and apostrophes between word segments (e.g.
        // `rotate-left'right`). Use the canonical identifier parser rather than
        // a crude char class so those separators are handled correctly.
        let (r, part) = crate::parser::stmt::parse_raku_ident(rest).ok()?;
        if !first {
            name.push_str("::");
        }
        name.push_str(part);
        first = false;
        rest = r;
        if let Some(r2) = rest.strip_prefix("::") {
            rest = r2;
            continue;
        }
        break;
    }
    Some((rest, name))
}

/// Parse the operator name from a prefix-as-postfix construct like `<->`, `«~»`, `<<~>>`, `["~"]`.
/// Input starts after the `:` in `.:<->`.
pub fn parse_prefix_as_postfix(input: &str) -> Option<(&str, String)> {
    // <<op>> (must be checked before <op>)
    if let Some(rest) = input.strip_prefix("<<") {
        // Handle both <<op>> and <<'op'>>
        let end = rest.find(">>")?;
        let mut op = &rest[..end];
        // Strip quotes if present: <<'op'>>
        if let Some(inner) = op.strip_prefix('\'').and_then(|s| s.strip_suffix('\'')) {
            op = inner;
        }
        if op.is_empty() {
            return None;
        }
        return Some((&rest[end + 2..], op.to_string()));
    }
    // <op>
    if let Some(rest) = input.strip_prefix('<') {
        let end = rest.find('>')?;
        let op = &rest[..end];
        if op.is_empty() {
            return None;
        }
        return Some((&rest[end + 1..], op.to_string()));
    }
    // «op» (U+00AB / U+00BB)
    if let Some(rest) = input.strip_prefix('\u{00AB}') {
        let end = rest.find('\u{00BB}')?;
        let op = &rest[..end];
        if op.is_empty() {
            return None;
        }
        return Some((&rest[end + '\u{00BB}'.len_utf8()..], op.to_string()));
    }
    // ["op"] / ['op']
    if let Some(rest) = input.strip_prefix('[')
        && let Some(quote) = rest.chars().next().filter(|c| matches!(c, '"' | '\''))
        && let Some(rest) = rest.strip_prefix(quote)
    {
        let end = rest.find(quote)?;
        let op = &rest[..end];
        let rest = &rest[end + 1..];
        let rest = rest.strip_prefix(']')?;
        if op.is_empty() {
            return None;
        }
        return Some((rest, op.to_string()));
    }
    None
}

pub fn is_postfix_operator_char(c: char) -> bool {
    if c.is_whitespace() || c.is_alphanumeric() || c == '_' {
        return false;
    }
    // Exclude characters that are infix operators or special symbols
    // U+2026 HORIZONTAL ELLIPSIS (…) is the sequence infix operator
    // U+221E INFINITY (∞) is a numeric literal, not an operator char
    if c == '\u{2026}' || c == '\u{221E}' {
        return false;
    }
    !matches!(
        c,
        '.' | ','
            | ';'
            | ':'
            | '('
            | ')'
            | '['
            | ']'
            | '{'
            | '}'
            | '"'
            | '\''
            | '\\'
            | '$'
            | '@'
            | '%'
            | '&'
            | '#'
    )
}

pub fn is_postfix_operator_boundary(rest: &str) -> bool {
    rest.is_empty()
        || rest.starts_with(|c: char| {
            c.is_whitespace() || matches!(c, '.' | ')' | '}' | ']' | ',' | ';' | ':')
        })
}

pub fn has_ternary_else_after(input: &str) -> bool {
    let mut rest = input;
    while let Ok((next, _)) = ws(rest) {
        if next.len() == rest.len() {
            break;
        }
        rest = next;
    }
    rest.starts_with("!!")
}

pub fn parse_custom_postfix_operator(input: &str) -> Option<(String, usize)> {
    // Don't consume characters that are closing delimiters of circumfix operators
    if crate::parser::stmt::simple::is_circumfix_close_delimiter(input) {
        return None;
    }

    if input.starts_with('!') {
        return Some(("!".to_string(), '!'.len_utf8()));
    }

    let mut chars = input.chars();
    let first = chars.next()?;
    if first.is_ascii() || !is_postfix_operator_char(first) {
        return None;
    }

    let mut len = first.len_utf8();
    for c in chars {
        if c.is_ascii() || !is_postfix_operator_char(c) {
            break;
        }
        len += c.len_utf8();
    }
    Some((input[..len].to_string(), len))
}
