use super::*;
use crate::ast::Expr;
use crate::parser::expr::expression_no_word_logical;
use crate::parser::helpers::{skip_balanced_parens, ws};
use crate::parser::parse_result::{PError, PResult, parse_char};
use crate::parser::primary::parse_call_arg_list;
use crate::parser::primary::var::parse_ident_with_hyphens;

/// Known reduction operators (must be listed to distinguish from array literals).
const REDUCTION_OPS: &[&str] = &[
    "+",
    "-",
    "*",
    "/",
    "%",
    "~",
    "||",
    "&&",
    "//",
    "%%",
    "**",
    "^^",
    "+&",
    "+|",
    "+^",
    "+<",
    "+>",
    "~&",
    "~|",
    "~^",
    "~<",
    "~>",
    "?&",
    "?|",
    "?^",
    "==",
    "!=",
    "<",
    ">",
    "<=",
    ">=",
    "<=>",
    "===",
    "=:=",
    "!=:=",
    "=>",
    "⇒",
    "=",
    "eqv",
    "eq",
    "ne",
    "lt",
    "gt",
    "le",
    "ge",
    "leg",
    "cmp",
    "coll",
    "unicmp",
    "~~",
    "min",
    "max",
    "gcd",
    "lcm",
    "and",
    "or",
    "not",
    "andthen",
    "orelse",
    "notandthen",
    "xor",
    ",",
    "after",
    "before",
    "X",
    "Z",
    "x",
    "xx",
    "&",
    "|",
    "^",
    "o",
    "∘",
    "⊍",
    "div",
    "mod",
    "minmax",
    // The sequence operator reduces too: `[...] 1, 3` is `1 ... 3`.
    "...",
    "...^",
    "…",
    "…^",
    // Unicode operator aliases (each an alias of a listed ASCII op that mutsu
    // folds identically in reduction form): × (*), ÷ (/), − (U+2212, -),
    // ≤ (<=), ≥ (>=), ≠ (!=), ∪ (set union), ∩ (set intersection).
    "×",
    "÷",
    "−",
    "≤",
    "≥",
    "≠",
    "∪",
    "∩",
];

/// Find the matching `]` for a `[` at position 0, respecting nesting.
fn find_matching_bracket(input: &str) -> Option<usize> {
    let mut depth = 0;
    for (i, c) in input.char_indices() {
        match c {
            '[' => depth += 1,
            ']' => {
                depth -= 1;
                if depth == 0 {
                    return Some(i);
                }
            }
            _ => {}
        }
    }
    None
}

/// Flatten nested bracket operator notation into a simple string.
/// e.g., "+" → "+", "R-" → "R-", "R[+]" → "R+", "[+]" → "+", "R[R[R-]]" → "RRR-"
fn flatten_bracket_op(s: &str) -> String {
    if s.is_empty() {
        return String::new();
    }
    let first = s.as_bytes()[0];
    // Scan marker: `\[op]` → `\` + flatten(`[op]`), so `[\[+]]` reaches the
    // same `\+` the un-bracketed `[\+]` produces and `[\[&f]]` reaches `\&f`.
    // Without this the marker hid the inner bracket from the flattener and
    // every bracketed scan spelling (`[\[+]]`, `[\R[+]]`, `[\[&f]]`) was
    // rejected as an unknown reduction operator.
    if first == b'\\' {
        return format!("\\{}", flatten_bracket_op(&s[1..]));
    }
    // Handle plain bracket: [op] → flatten(op)
    if first == b'['
        && let Some(end) = find_matching_bracket(s)
        // `[[+] 1, 2]` is an array of one reduction, not the operator `[+]`.
        && end + 1 == s.len()
    {
        let inner = &s[1..end];
        return flatten_bracket_op(inner);
    }
    // Handle meta + bracket: R[op] → R + flatten(op)
    if matches!(first, b'R' | b'Z' | b'X' | b'S')
        && s.len() > 1
        && s.as_bytes()[1] == b'['
        && let Some(end) = find_matching_bracket(&s[1..])
    {
        let inner = &s[2..1 + end];
        let flattened_inner = flatten_bracket_op(inner);
        let rest = &s[1 + end + 1..];
        return format!("{}{}{}", first as char, flattened_inner, rest);
    }
    s.to_string()
}

/// Check if the given op (after flattening) is a valid reduction operator.
/// Handles R/Z/X meta-prefix chains by stripping them to find the base op.
fn is_valid_reduction_op(op: &str) -> bool {
    // A user-declared infix matches as a whole BEFORE meta-prefix stripping —
    // the greedy R/Z/X strip below would mangle a declared op that happens to
    // start with a meta letter (`infix:<Xyz>` must not become meta X + "yz").
    if let Some((_, len)) = crate::parser::stmt::simple::match_user_declared_infix_symbol_op(op)
        && len == op.len()
    {
        return true;
    }
    let mut s = op;
    // Strip meta prefixes while keeping bare operators like `X` intact.
    while s.len() > 1 {
        if let Some(rest) = s.strip_prefix('R') {
            s = rest;
        } else if let Some(rest) = s.strip_prefix('Z') {
            s = rest;
        } else if let Some(rest) = s.strip_prefix('X') {
            s = rest;
        } else {
            break;
        }
    }
    // Also support scan form (\op) and negated operators (!after),
    // while keeping operators that genuinely start with '!' (e.g. '!=').
    if let Some(after_scan) = s.strip_prefix('\\') {
        return is_valid_reduction_op(after_scan);
    }
    let s = if s == "∘" { "o" } else { s };
    if REDUCTION_OPS.contains(&s)
        || crate::core_infix_names::longest_core_symbolic_infix(s)
            .is_some_and(|core| core.len() == s.len())
    {
        return true;
    }
    // Rakudo reads a reduction with a flip-flop, but has no routine to run it.
    if crate::rakuast::is_reducible_flip_flop(s) {
        return true;
    }
    // Set operators in parenthesized and unicode form
    if matches!(
        s,
        "(-)"
            | "(|)"
            | "(&)"
            | "(.)"
            | "(+)"
            | "(^)"
            | "(elem)"
            | "(cont)"
            | "∪"
            | "∩"
            | "⊍"
            | "⊎"
            | "∖"
            | "⊖"
            | "∈"
            | "∋"
            | "(<=)"
            | "(>=)"
            | "(<)"
            | "(>)"
            | "⊆"
            | "⊇"
            | "⊂"
            | "⊃"
            | "⊄"
            | "⊅"
            | "⊈"
            | "⊉"
            | "∉"
            | "∌"
            | "(==)"
            | "≡"
            | "≢"
    ) {
        return true;
    }
    if let Some(stripped) = s.strip_prefix('!')
        && (REDUCTION_OPS.contains(&stripped)
            || (stripped.starts_with('R') && is_valid_reduction_op(stripped))
            || (stripped.starts_with(['(', '∈', '∋', '⊆', '⊇', '⊂', '⊃', '≡'])
                && is_valid_reduction_op(stripped)))
    {
        return true;
    }
    // Hyper operator forms: >>op<<, >>op>>, <<op<<, <<op>>, and Unicode variants
    if let Some(inner) = crate::op_names::strip_hyper_delimiters(s) {
        return is_valid_reduction_op(inner);
    }
    is_custom_reduction_op(s)
}

fn is_custom_reduction_op(op: &str) -> bool {
    if let Some(name) = op.strip_prefix('&') {
        return is_callable_reduction_name(name);
    }
    // Check if it's a user-declared infix symbol operator (e.g. T+, ⋅)
    if let Some((symbol, len)) =
        crate::parser::stmt::simple::match_user_declared_infix_symbol_op(op)
    {
        if len == op.len() {
            return true;
        }
        // Also accept the symbol as a prefix of op (shouldn't happen for reduction, but be safe)
        let _ = symbol;
    }
    // A bareword that is NOT a declared infix operator is not a reduction op:
    // `[red]` / `[Any]` are one-element array literals (raku only reduces with
    // infix operators). Accepting any identifier here turned `say [red].raku`
    // into a reduction over the unknown op "red", which evaluated to Nil.
    // Word-form built-in infixes (`min`, `max`, `lcm`, ...) are listed in
    // `REDUCTION_OPS`; user-declared infixes (word or symbol, any case) are
    // matched by `match_user_declared_infix_symbol_op` above.
    false
}

fn is_callable_reduction_name(name: &str) -> bool {
    if name.is_empty() {
        return false;
    }
    if (name.starts_with("infix:<")
        || name.starts_with("prefix:<")
        || name.starts_with("postfix:<")
        || name.starts_with("term:<"))
        && name.ends_with('>')
    {
        return true;
    }
    if let Ok((rest, _)) = parse_ident_with_hyphens(name) {
        return rest.is_empty();
    }
    false
}

/// The routine name `infix:<&&>` when `op` is one of the short-circuiting
/// infixes and a user sub in scope declares it. A metaoperator takes that
/// routine, although the plain infix `1 && 2` never does.
// Cost: O(s), s = enclosing scopes, for a short-circuiting operator; else O(1).
pub fn user_short_circuit_infix(op: &str) -> Option<String> {
    let thunky = matches!(
        op,
        "&&" | "||" | "and" | "or" | "//" | "^^" | "xor" | "andthen" | "orelse" | "notandthen"
    );
    let name = thunky.then(|| format!("infix:<{op}>"))?;
    crate::parser::stmt::simple::is_user_declared_sub(&name).then_some(name)
}

/// `op` without its `S` (sequential) metaoperators: a reduction applies its
/// steps in order anyway, so `[S+]` folds as `[+]` does. `None` when there is
/// none, or when what is left is no infix (`[Some]`, `[S]`).
// Cost: O(m), m = bytes of `op`.
fn without_sequential_meta(op: &str) -> Option<String> {
    let at = op.find(|c| !matches!(c, '\\' | 'R' | 'X' | 'Z'))?;
    let rest = op[at..].strip_prefix('S')?;
    if rest.is_empty() {
        return None;
    }
    let inner = format!("{}{rest}", &op[..at]);
    let inner = without_sequential_meta(&inner).unwrap_or(inner);
    is_valid_reduction_op(&inner).then_some(inner)
}

/// The operator between a reduction's brackets: nested brackets are flattened
/// (`[+]` is `+`, `R[+]` is `R+`), and a user's own short-circuiting infix is
/// named as the callable it is (`&infix:<&&>`).
// Cost: O(m), m = bytes of `inner`.
fn reduction_op_spelling(inner: &str) -> String {
    let op = flatten_bracket_op(inner);
    let op = match crate::parser::stmt::simple::match_user_declared_infix_symbol_op(&op) {
        Some((_, len)) if len == op.len() => op,
        _ => without_sequential_meta(&op).unwrap_or(op),
    };
    if op == "∘" {
        return "o".to_string();
    }
    let (scan, base) = match op.strip_prefix('\\') {
        Some(base) => ("\\", base),
        None => ("", op.as_str()),
    };
    // `[!R%%]` negates the reversed operator, as `[R!%%]` reverses the negated
    // one: one answer, kept under the second spelling.
    if let Some(inner) = base.strip_prefix("!R").filter(|inner| !inner.is_empty()) {
        return format!("{scan}R!{inner}");
    }
    match user_short_circuit_infix(base) {
        Some(name) => format!("{scan}&{name}"),
        None => op,
    }
}

/// Why the infix `op` has no reduction, as rakudo words it: a range or mixin
/// infix is structural (diffy, and not a chain), and a binding is an assignment.
// Cost: O(1).
fn irreducible_infix(op: &str) -> Option<&'static str> {
    match op {
        ".." | "..^" | "^.." | "^..^" | "but" | "does" => {
            Some("structural operators are diffy and not chaining")
        }
        ":=" => Some(ASSIGNS_A_LIST),
        _ => None,
    }
}

/// The operator in the brackets of a reduction, and the routine under its
/// metaoperators where that is a term and not a name: `[[&($f)]]`, `[\R[&($f)]]`.
/// Such an operator is spelled up to the `&` that the routine's name follows.
// Cost: O(n), n = length of `inner`.
fn reduction_operator(inner: &str) -> (String, Option<Expr>) {
    let trimmed = inner.trim();
    let (scan, infix) = match trimmed.strip_prefix('\\') {
        Some(infix) => ("\\", infix),
        None => ("", trimmed),
    };
    if let Some(op) = crate::parser::expr::precedence_meta_ops::parse_infix_term_op(infix)
        && op.len == infix.len()
        && !op.assigns
        && !matches!(op.callable, Expr::CodeVar(_))
    {
        return (format!("{scan}{}&", op.metas), Some(op.callable));
    }
    (reduction_op_spelling(inner), None)
}

/// The reduction of `expr` with the operator [`reduction_operator`] read.
// Cost: O(n), n = size of the list of an assignment; else O(1).
fn reduction_node(op: String, routine: Option<Expr>, expr: Expr) -> Result<Expr, PError> {
    match routine {
        Some(routine) => {
            let (name, expr) = crate::rakuast::function_meta::named_routine(routine, expr);
            Ok(Expr::Reduction {
                op: op + &name,
                expr: Box::new(expr),
            })
        }
        None => crate::rakuast::assign_reduction::build(&op, expr),
    }
}

/// The operator of `[op]` where `op` is an assignment (`+=`, `R-=`, `min=`,
/// `\+=`), its infix named as the compound assignment names it. An assignment
/// that takes a list on its right (`,=`, `or=`, `Z+=`) has no reduction, which
/// is an error; `None` when `op` is no assignment.
// Cost: O(n), n = length of `op`, plus the user's infixes in scope.
fn assign_operator(op: &str, input: &str) -> Result<Option<String>, PError> {
    use crate::parser::stmt::assign;
    if !op.ends_with('=') {
        return Ok(None);
    }
    let (scan, infix) = match op.strip_prefix('\\') {
        Some(infix) => ("\\", infix),
        None => ("", op),
    };
    let (reverse, infix) = match infix.strip_prefix('R') {
        Some(infix) => ("R", infix),
        None => ("", infix),
    };
    // `[[+]=]`: the brackets around the infix change nothing.
    let unbracketed = infix
        .strip_suffix('=')
        .filter(|base| base.starts_with('[') && base.ends_with(']'))
        .map(|base| format!("{}=", flatten_bracket_op(base)));
    let infix = unbracketed.as_deref().unwrap_or(infix);
    let base = if let Some(("", compound)) = assign::parse_compound_assign_op(infix) {
        compound.symbol().trim_end_matches('=').to_string()
    } else if let Some(("", set)) = assign::parse_set_compound_assign_op(infix) {
        set.to_string()
    } else if let Some(("", name)) = assign::parse_custom_compound_assign_op(infix) {
        name
    } else if let Some(("", ..)) = assign::parse_meta_compound_assign_op(infix) {
        return Err(cannot_reduce("=", ASSIGNS_A_LIST, input));
    } else {
        return Ok(None);
    };
    if crate::parser::expr::precedence_meta_ops::is_looser_than_assignment(&base) {
        return Err(cannot_reduce("=", ASSIGNS_A_LIST, input));
    }
    Ok(Some(format!("{scan}{reverse}{base}=")))
}

/// Why rakudo reduces with no list assignment.
const ASSIGNS_A_LIST: &str = "list assignment operators are fiddly";

/// `X::Syntax::CannotMeta` for the reduction at `input`.
// Cost: O(1).
fn cannot_reduce(op: &str, reason: &str, input: &str) -> PError {
    PError::fatal_at(
        format!("X::Syntax::CannotMeta: Cannot reduce {op} because {reason}"),
        input,
    )
}

/// Parse a reduction operator: `[+]`, `[*]`, `[~]`, `[min]`, `[[+]]`, `[R[+]]`, etc.
pub fn reduction_op(input: &str) -> PResult<'_, Expr> {
    if !input.starts_with('[') {
        return Err(PError::expected("reduction operator"));
    }
    // Use bracket-matching to find the closing ] (supports nesting)
    let end =
        find_matching_bracket(input).ok_or_else(|| PError::expected("']' closing reduction"))?;
    let inner = &input[1..end];
    if inner.is_empty() {
        return Err(PError::expected("operator in reduction"));
    }
    let (mut op, routine) = reduction_operator(inner);
    // A `&callable` reduction operator requires the double-bracket form
    // `[[&foo]]` (the inner `[&foo]` is itself the bracketed infix). A single
    // `[&foo]` is an array literal containing the sub, NOT a reduction — in
    // Raku `[&foo]` alone is a term (array literal), `2 [&foo] 3` is an infix,
    // and only `[[&foo]] @a` is the reduction. Both forms flatten to op
    // `&foo`, so distinguish by whether the raw inner was itself bracketed.
    let meta = |c: char| c == 'R' || c == 'Z' || c == 'X' || c == '\\';
    let is_callable_amp = |s: &str| {
        s.strip_prefix('&')
            .and_then(|rest| rest.chars().next())
            .is_some_and(|c| c.is_alphabetic() || c == '_')
    };
    if is_callable_amp(op.trim_start_matches(meta))
        && is_callable_amp(inner.trim_start().trim_start_matches(meta))
    {
        return Err(PError::expected(
            "callable reduction requires double-bracket form [[&op]]",
        ));
    }
    if let Some(reason) = irreducible_infix(op.strip_prefix('\\').unwrap_or(op.as_str())) {
        return Err(cannot_reduce(op.trim_start_matches('\\'), reason, input));
    }
    // Only accept known operators (after flattening) to avoid confusion with array literals.
    if routine.is_none() && !is_valid_reduction_op(&op) {
        op = assign_operator(&op, input)?
            .ok_or_else(|| PError::expected("known reduction operator"))?;
    }
    // Non-associative "structural" infix operators cannot be used in reduction form.
    // They return Order, not Bool, and are diffy (not chaining).
    let base_for_check = op.strip_prefix('\\').unwrap_or(op.as_str());
    let base_for_check = base_for_check
        .strip_prefix('R')
        .filter(|s| !s.is_empty())
        .unwrap_or(base_for_check);
    if matches!(base_for_check, "leg" | "<=>" | "cmp" | "coll" | "unicmp") {
        return Err(cannot_reduce(
            base_for_check,
            "structural operators are diffy and not chaining",
            input,
        ));
    }
    let r = &input[end + 1..];
    let call_style_operand = r.starts_with('(');
    // Zero-argument reduction: [op] with no operands → identity element
    // Also accept comma-separated context when the operator is clearly a symbolic op
    // (not an identifier that could be an array element like [Exception]).
    let is_symbol_op = !op
        .chars()
        .next()
        .is_some_and(|c| c.is_alphabetic() || c == '_');
    // The terminator may be separated from the `]` by horizontal whitespace:
    // `try { [myop] }` and `say ([myop] )` are zero-operand reductions too, and
    // without this they fell through to the array-literal reading (`[myop]`).
    // Newlines are deliberately NOT skipped here -- the listop path below reads
    // an operand across a line break, so consuming one would change which
    // construct a following line belongs to.
    let r_term = r.trim_start_matches([' ', '\t']);
    if r_term.trim_end().is_empty()
        || r_term.starts_with(';')
        || r_term.starts_with('}')
        || r_term.starts_with(')')
        || (is_symbol_op && (r.starts_with(',') || r_term.starts_with(']')))
        // `[+].^name`: a method-call postfix directly after the `]` applies to the
        // zero-operand reduction (a `..` range operator does not).
        || (is_symbol_op && r.starts_with('.') && !r.starts_with(".."))
        // `[+]<1 2>`: a subscript directly after the `]` applies to the
        // zero-operand reduction too.
        || (is_symbol_op && r.starts_with(['<', '«']))
    {
        return Ok((
            if r.starts_with([',', '.', '<', '«']) {
                r
            } else {
                r_term
            },
            reduction_node(op, routine, Expr::ArrayLiteral(vec![]))?,
        ));
    }
    // Call-style: [op](args) — use parse_call_arg_list to handle semicolons
    if call_style_operand {
        let (r, _) = parse_char(r, '(')?;
        let (r, _) = ws(r)?;
        let (r, args) = crate::parser::primary::regex::parse_call_arg_list(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        let expr = if args.len() == 1 {
            args.into_iter().next().unwrap()
        } else {
            Expr::ArrayLiteral(args)
        };
        return Ok((r, reduction_node(op, routine, expr)?));
    }
    // Listop-style reduction (`[+] @a`) requires whitespace between `]`
    // and the operand for symbolic operators. `[+]@a` would be two terms
    // in a row. Alphabetic operators like `[min]` are ambiguous with array
    // literals like `[Exception]` and are not enforced here.
    if is_symbol_op
        && !(r.starts_with(' ')
            || r.starts_with('\t')
            || r.starts_with('\n')
            || r.starts_with('\r')
            || r.starts_with('#'))
    {
        return Err(PError::fatal_at(
            "X::Syntax::Confused: Two terms in a row".to_string(),
            r,
        ));
    }
    let (r, _) = ws(r)?;
    // Parse comma-separated list as the operand
    let (r, first) = parse_reduction_operand(r)?;
    let mut items = vec![first];
    let mut rest = r;
    if true {
        loop {
            let (r, _) = ws_inner(rest);
            if !r.starts_with(',') {
                break;
            }
            let r = &r[1..];
            let (r, _) = ws_inner(r);
            // Stop at end-of-input, semicolon, closing brackets, or statement modifiers
            if r.is_empty()
                || r.starts_with(';')
                || r.starts_with('}')
                || r.starts_with(')')
                || r.starts_with(']')
            {
                rest = r;
                break;
            }
            let (r, next) = parse_reduction_operand(r).map_err(|error| {
                if error.is_fatal() {
                    error
                } else {
                    PError::expected_at("expression after ',' in reduction list", r)
                }
            })?;
            items.push(next);
            rest = r;
        }
    }
    let mut items = merge_list_infix_seeds(items);
    items = merge_sequence_seeds(items);
    let expr = if items.len() == 1 {
        items.remove(0)
    } else {
        Expr::ArrayLiteral(items)
    };
    Ok((rest, reduction_node(op, routine, expr)?))
}

/// One argument of a listop reduction (`[+] 1, 2`), which ends before the loose
/// word logicals and the feed operators like any listop's.
// Cost: O(n), n = length of the operand.
fn parse_reduction_operand(input: &str) -> PResult<'_, Expr> {
    let (r, _) = ws(input)?;
    if let Some(r) = r.strip_prefix('|') {
        let (r, _) = ws(r)?;
        let (r, expr) = expression_no_word_logical(r)?;
        // The prefix `|`, which the compiler emits as one `MakeSlip`; a
        // `slip(...)` call here ran the general function dispatch per
        // reduction (~15k instructions).
        return Ok((
            r,
            Expr::Unary {
                op: crate::token_kind::TokenKind::Pipe,
                expr: Box::new(expr),
                word: false,
            },
        ));
    }
    expression_no_word_logical(r)
}

fn merge_sequence_seeds(items: Vec<Expr>) -> Vec<Expr> {
    if items.len() < 2 {
        return items;
    }
    let last = items.last().unwrap();
    if let Expr::Binary {
        left, op, right, ..
    } = last
        && matches!(
            op,
            crate::token_kind::TokenKind::DotDotDot | crate::token_kind::TokenKind::DotDotDotCaret
        )
    {
        let mut seeds: Vec<Expr> = items[..items.len() - 1].to_vec();
        seeds.push(*left.clone());
        let merged = Expr::Binary {
            left: Box::new(Expr::ArrayLiteral(seeds)),
            op: op.clone(),
            right: right.clone(),
            form: Default::default(),
        };
        vec![merged]
    } else {
        items
    }
}

fn merge_list_infix_seeds(items: Vec<Expr>) -> Vec<Expr> {
    if items.len() < 2 {
        return items;
    }
    let last = items.last().unwrap();
    if let Expr::MetaOp {
        meta,
        op,
        left,
        right,
    } = last
        && (meta == "X" || meta == "Z")
    {
        let mut seeds: Vec<Expr> = items[..items.len() - 1].to_vec();
        seeds.push(*left.clone());
        let merged = Expr::MetaOp {
            meta: meta.clone(),
            op: op.clone(),
            left: Box::new(Expr::ArrayLiteral(seeds)),
            right: right.clone(),
        };
        return vec![merged];
    }
    items
}

pub fn reduction_call_style_expr(input: &str) -> PResult<'_, Expr> {
    if !input.starts_with('[') {
        return Err(PError::expected("reduction operator"));
    }
    let end =
        find_matching_bracket(input).ok_or_else(|| PError::expected("']' closing reduction"))?;
    let inner = &input[1..end];
    if inner.is_empty() {
        return Err(PError::expected("operator in reduction"));
    }
    let (mut op, routine) = reduction_operator(inner);
    if routine.is_none() && !is_valid_reduction_op(&op) {
        op = assign_operator(&op, input)?
            .ok_or_else(|| PError::expected("known reduction operator"))?;
    }
    let r = &input[end + 1..];
    // Call-style reduction requires `(` immediately after `]` (no whitespace).
    // `[Z+](args)` is call-style; `[Z+] (a, b), (c, d)` is listop-style
    // and should be handled by `reduction_op` instead.
    if !r.starts_with('(') {
        return Err(PError::expected("call-style reduction operand"));
    }
    let rest_after_operand = skip_balanced_parens(r);
    if rest_after_operand == r {
        return Err(PError::expected("')' closing reduction argument"));
    }
    let close_pos = r.len() - rest_after_operand.len();
    if close_pos <= 1 {
        return Err(PError::expected("expression in call-style reduction"));
    }
    let inner = &r[1..close_pos - 1];
    let (inner_rest, args) = parse_call_arg_list(inner)?;
    let (inner_rest, _) = ws(inner_rest)?;
    if !inner_rest.is_empty() {
        return Err(PError::expected("')' in call-style reduction"));
    }
    if args.is_empty() {
        return Err(PError::expected("expression in call-style reduction"));
    }
    let inner_expr = if args.len() == 1 {
        args.into_iter().next().unwrap()
    } else {
        Expr::ArrayLiteral(args)
    };
    Ok((rest_after_operand, reduction_node(op, routine, inner_expr)?))
}
