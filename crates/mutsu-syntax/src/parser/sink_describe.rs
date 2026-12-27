//! The names `sink_warn` gives sunk literals and type objects in rakudo's
//! "Useless use of X in sink context" worry, and the operators it treats as
//! pure.

use crate::ast::Expr;
use crate::token_kind::TokenKind;

/// How rakudo's worry introduces a sunk literal, before its source text;
/// `None` for one it never reports.
// Cost: O(1).
fn literal_kind(v: &crate::ast::Literal) -> Option<&'static str> {
    use crate::ast::LitView;
    match v.view() {
        LitView::Int(_) | LitView::BigInt(_) => Some("constant integer "),
        LitView::Num(_) => Some("constant floating-point number "),
        // Rakudo stays silent on an empty string.
        LitView::Str("") => None,
        LitView::Str(_) | LitView::Allomorph { .. } => Some("constant string "),
        LitView::Rat(..) | LitView::FatRat | LitView::BigRat => Some("constant value "),
        LitView::Package(_) | LitView::Pair(_) => Some(""),
        LitView::Other if v.is_version() => Some("constant value "),
        _ => None,
    }
}

/// The description of a sunk literal whose source text is not at hand: its
/// value is spelled the plain way.
// Cost: O(l), l = length of the literal.
pub(super) fn describe_literal(v: &crate::ast::Literal) -> Option<String> {
    use crate::ast::LitView;
    let kind = literal_kind(v)?;
    let text = match v.view() {
        LitView::Str(s) => format!("\"{s}\""),
        LitView::Allomorph { text } => format!("<{text}>"),
        LitView::Rat(n, d) => format!("{}", n as f64 / d as f64),
        LitView::Package(name) => name.resolve().to_string(),
        LitView::Int(n) => n.to_string(),
        LitView::BigInt(n) => n.to_string(),
        LitView::Num(_) => v.to_string_value(),
        _ => return None,
    };
    Some(format!("{kind}{text}"))
}

/// [`describe_literal`] with the literal's source text `src`: rakudo quotes
/// what was written, so the radix, the quotes and the escapes stay.
// Cost: O(l), l = length of `src`.
pub(super) fn describe_literal_with_src(v: &crate::ast::Literal, src: &str) -> Option<String> {
    // A term with a name of its own (`pi`, `$?LINE`) is not a constant the
    // source wrote: the numbers are never reported, a `$?` variable by name.
    if src.starts_with("$?") {
        return Some(src.to_string());
    }
    if matches!(
        src,
        "pi" | "e" | "tau" | "\u{3c0}" | "\u{3c4}" | "\u{1d452}"
    ) {
        return None;
    }
    Some(format!("{}{src}", literal_kind(v)?))
}

/// The pure infix operators spelled with a word or kept by their spelling.
const PURE_INFIX_NAMES: &[&str] = &[
    "x", "gcd", "lcm", "div", "mod", "eq", "ne", "lt", "le", "gt", "ge", "leg", "cmp", "unicmp",
    "eqv", "=:=", "!=:=", "but", "min", "max", "minmax", "before", "after", "~&", "~|", "~^", "~<",
    "~>", "?&", "?|", "?^", "\u{222a}", "\u{2229}", "\u{2216}", "\u{2296}", "\u{228e}", "\u{228d}",
    "\u{2284}", "\u{2285}", "\u{2261}", "\u{2262}",
];

/// The spelling of an infix operator that only computes a value. Operators not
/// listed here are treated as potentially effectful and never flagged.
// Cost: O(1), a fixed list.
pub(super) fn pure_op_symbol(op: &TokenKind) -> Option<&'static str> {
    Some(match op {
        TokenKind::Plus => "+",
        TokenKind::Minus => "-",
        TokenKind::Star => "*",
        TokenKind::StarStar => "**",
        TokenKind::Slash => "/",
        TokenKind::Percent => "%",
        TokenKind::PercentPercent => "%%",
        TokenKind::BangPercentPercent => "!%%",
        TokenKind::Tilde => "~",
        TokenKind::EqEq => "==",
        TokenKind::BangEq => "!=",
        TokenKind::EqEqEq => "===",
        TokenKind::BangEqEqEq => "!===",
        TokenKind::Lt => "<",
        TokenKind::Lte => "<=",
        TokenKind::Gt => ">",
        TokenKind::Gte => ">=",
        TokenKind::LtEqGt => "<=>",
        TokenKind::FatArrow => "=>",
        TokenKind::DotDot => "..",
        TokenKind::DotDotCaret => "..^",
        TokenKind::CaretDotDot => "^..",
        TokenKind::CaretDotDotCaret => "^..^",
        TokenKind::Ampersand => "&",
        TokenKind::Pipe => "|",
        TokenKind::Caret => "^",
        TokenKind::BitAnd => "+&",
        TokenKind::BitOr => "+|",
        TokenKind::BitXor => "+^",
        TokenKind::BitShiftLeft => "+<",
        TokenKind::BitShiftRight => "+>",
        TokenKind::StrBitAnd => "~&",
        TokenKind::StrBitOr => "~|",
        TokenKind::StrBitXor => "~^",
        TokenKind::StrShiftLeft => "~<",
        TokenKind::StrShiftRight => "~>",
        TokenKind::BoolBitAnd => "?&",
        TokenKind::BoolBitOr => "?|",
        TokenKind::BoolBitXor => "?^",
        TokenKind::SetUnion => "(|)",
        TokenKind::SetAddition => "(+)",
        TokenKind::SetIntersect => "(&)",
        TokenKind::SetMultiply => "(.)",
        TokenKind::SetDiff => "(-)",
        TokenKind::SetSymDiff => "(^)",
        TokenKind::SetElem => "(elem)",
        TokenKind::SetCont => "(cont)",
        TokenKind::SetSubset => "(<=)",
        TokenKind::SetSuperset => "(>=)",
        TokenKind::SetStrictSubset => "(<)",
        TokenKind::SetStrictSuperset => "(>)",
        TokenKind::Ident(name) => return pure_infix_name(name),
        _ => return None,
    })
}

/// [`PURE_INFIX_NAMES`]' entry for `name`.
// Cost: O(1), a fixed list.
fn pure_infix_name(name: &str) -> Option<&'static str> {
    PURE_INFIX_NAMES.iter().find(|n| **n == name).copied()
}

/// Whether the operator spelled `op` only computes a value: the base of a
/// metaoperator.
// Cost: O(1), a fixed list.
fn is_pure_spelling(op: &str) -> bool {
    pure_infix_name(op).is_some()
        || matches!(
            op,
            "" | ","
                | "+"
                | "-"
                | "*"
                | "**"
                | "/"
                | "%"
                | "%%"
                | "~"
                | "=="
                | "!="
                | "==="
                | "<"
                | "<="
                | ">"
                | ">="
                | "<=>"
                | "=>"
                | ".."
                | "..^"
                | "^.."
                | "^..^"
                | "&"
                | "|"
                | "^"
                | "+&"
                | "+|"
                | "+^"
                | "+<"
                | "+>"
        )
}

/// Pure prefix operators that produce a value with no side effect. Operators
/// not listed here are treated as potentially effectful and never flagged.
pub(super) fn pure_prefix_symbol(op: &TokenKind) -> Option<&'static str> {
    Some(match op {
        TokenKind::Plus => "+",
        TokenKind::Minus => "-",
        TokenKind::Tilde => "~",
        TokenKind::Bang => "!",
        TokenKind::Question => "?",
        TokenKind::IntBitNeg => "+^",
        TokenKind::BoolBitNeg => "?^",
        TokenKind::StrBitNeg => "~^",
        _ => return None,
    })
}

/// Whether the bare word `s` names a type, which is useless in sink context
/// (`Mu`, `Int:D`, `IO::Path`, a class the unit declared).
// Cost: O(l), l = length of `s`.
pub(super) fn is_type_name(s: &str) -> bool {
    let base = [":D", ":U", ":_"]
        .iter()
        .find_map(|smiley| s.strip_suffix(smiley))
        .unwrap_or(s);
    crate::known_types::is_known_type_constraint(base)
        || crate::known_compound_types::is_known_compound_type(base)
        || (!base.contains("::") && crate::parser::stmt::simple::is_user_declared_type(base))
}

/// The operand a short-circuit operator yields: with the result sunk, only
/// that one is useless, the left decides.
// Cost: O(1).
pub(super) fn short_circuit_value(expr: &Expr) -> Option<&Expr> {
    match expr {
        Expr::Binary {
            op:
                TokenKind::AndAnd
                | TokenKind::OrOr
                | TokenKind::SlashSlash
                | TokenKind::AndWord
                | TokenKind::OrWord
                | TokenKind::AndThen
                | TokenKind::OrElse
                | TokenKind::NotAndThen,
            right,
            ..
        } => Some(right),
        _ => None,
    }
}

/// The operands of a loose `xor` chain after the first, which are all useless
/// when its result is (`1 xor 2 xor 3`). `^^` drops none.
// Cost: O(k), k = operands of the chain.
pub(super) fn loose_xor_operands(mut expr: &Expr) -> Option<Vec<&Expr>> {
    let mut operands = Vec::new();
    while let Expr::Binary {
        left,
        op: TokenKind::XorXor,
        right,
        form: crate::ast::BinaryForm::LooseXor,
    } = expr
    {
        operands.push(right.as_ref());
        expr = left;
    }
    operands.reverse();
    (!operands.is_empty()).then_some(operands)
}

/// A variable rakudo never reports: an attribute, a dynamic or a slang
/// variable, one looked up in a package, and the implicit `@_` / `%_`.
// Cost: O(l), l = length of the name.
pub(super) fn is_unreported_var(expr: &Expr) -> bool {
    match expr {
        Expr::ArrayVar(n) | Expr::HashVar(n) if n == "_" => true,
        Expr::Var(n) | Expr::ArrayVar(n) | Expr::HashVar(n) => {
            (n.len() > 1 && n.starts_with(['!', '*', '~'])) || n.contains("::")
        }
        _ => false,
    }
}

/// A term the worry names by its source text alone: a type with a smiley or
/// adverbs, a code object, a named capture, a contextualizer.
// Cost: O(l), l = length of `text`.
pub(super) fn is_term_named_by_text(expr: &Expr, text: &str) -> bool {
    match expr {
        Expr::BareWord(name) => is_type_name(name),
        Expr::CodeVar(name) => {
            name != "?BLOCK" && !name.starts_with(['*', '^', ':']) && !name.contains("::")
        }
        Expr::CaptureVar(_) | Expr::Contextualizer { .. } => true,
        Expr::Hash(..) => text.starts_with("%("),
        // `@$a`, `%%$a`, `$@$a`.
        Expr::MethodCall { sugar: true, .. } | Expr::Itemize(_) => {
            text.starts_with(['$', '@', '%']) && text[1..].starts_with(['$', '@', '%'])
        }
        _ => false,
    }
}

/// Whether `text` is one word-quoting term, `<a b>` or `«a b»`.
// Cost: O(l), l = length of `text`.
pub(super) fn is_word_quote(text: &str) -> bool {
    [('<', '>'), ('\u{ab}', '\u{bb}')]
        .iter()
        .any(|(open, close)| {
            text.strip_prefix(*open)
                .and_then(|t| t.strip_suffix(*close))
                .is_some_and(|inner| !inner.contains(*close))
        })
}

/// Whether `expr` hands its sink on rather than being one useless value: a
/// list, a parenthesized expression, a spelled term, a `do` block, a conditional,
/// a block nobody calls, or the block of a call such as `start`.
// Cost: O(1).
pub(super) fn distributes_sink(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::ArrayLiteral(_)
            | Expr::Grouped(_)
            | Expr::Spelled(_)
            | Expr::DoBlock { .. }
            | Expr::DoStmt(_)
            | Expr::Ternary { .. }
            | Expr::Call { .. }
            | Expr::Lambda { .. }
            | Expr::AnonSubParams { .. }
            | Expr::AnonSub { is_block: true, .. }
    ) || short_circuit_value(expr).is_some()
        || loose_xor_operands(expr).is_some()
}

/// Whether `expr` is an operator application, which a worry names by its text.
// Cost: O(1).
pub(super) fn is_operator_expr(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::Binary { .. }
            | Expr::Unary { .. }
            | Expr::ChainedCompare { .. }
            | Expr::MetaOp { .. }
            | Expr::HyperOp { .. }
            | Expr::InfixFunc { .. }
            | Expr::PositionalPair(_)
    )
}

/// Whether `expr` is a compound assignment an operand primes (`$x += *`,
/// `$x R//= *`): it makes a routine and assigns nothing.
// Cost: O(n), n = nodes of the operands.
pub(super) fn is_curried_assign(expr: &Expr) -> bool {
    use crate::ast::parsed::{CompoundMeta, ParsedExpr};
    use crate::parser::{compound_source_primes, contains_whatever};
    let Expr::Ast(node) = expr else {
        return false;
    };
    let ParsedExpr::CompoundAssign(assign) = node.as_ref() else {
        return false;
    };
    match assign.meta {
        CompoundMeta::Reverse => {
            contains_whatever(&assign.target) || contains_whatever(&assign.source)
        }
        CompoundMeta::Dotty | CompoundMeta::TopicDotty => false,
        _ => compound_source_primes(&assign.op, &assign.source),
    }
}

/// Whether `arg` is the call-site marker the parser stamps onto a call
/// (`crate::parser::callsite_line_arg`), which the source never wrote.
// Cost: O(1).
pub(super) fn is_callsite_line_marker(arg: &Expr) -> bool {
    matches!(arg, Expr::Binary { left, .. }
        if matches!(left.as_ref(), Expr::Literal(v)
            if v.to_string_value() == crate::parser::TEST_CALLSITE_LINE_KEY))
}

/// Whether `expr` applies a pure operator (one whose value a sink discards,
/// whatever its operands do: #18973).
// Cost: O(1).
pub(super) fn is_pure_operator_expr(expr: &Expr) -> bool {
    match expr {
        Expr::Binary { op, .. } => pure_op_symbol(op).is_some(),
        Expr::Unary { op, .. } => pure_prefix_symbol(op).is_some(),
        Expr::ChainedCompare { .. } | Expr::PositionalPair(_) => true,
        Expr::MetaOp { meta, op, .. } => {
            matches!(meta.as_str(), "R" | "Z" | "X") && is_pure_spelling(op)
        }
        Expr::HyperOp { op, .. } => is_pure_spelling(op),
        Expr::InfixFunc { name, .. } => {
            matches!(name.as_str(), "ff" | "fff" | "X" | "Z") || is_pure_spelling(name)
        }
        _ => false,
    }
}

/// Whether `expr` applies a list-associative infix (`1 | 2`, `1 X 2`), whose
/// worry points at its last operator.
// Cost: O(log n), n = built-in operators.
pub(super) fn is_list_infix_expr(expr: &Expr) -> bool {
    use super::expr::precedence_meta_ops::is_list_associative;
    match expr {
        Expr::Binary { op, .. } => is_list_associative(&crate::op_names::token_kind_to_op_name(op)),
        Expr::MetaOp { meta, op, .. } => {
            matches!(meta.as_str(), "X" | "Z") || is_list_associative(op)
        }
        Expr::InfixFunc { name, .. } => {
            matches!(name.as_str(), "minmax" | "X" | "Z") || is_list_associative(name)
        }
        _ => false,
    }
}
