use crate::ast::Expr;

pub(super) fn starts_with_term_token(input: &str) -> bool {
    let Some(ch) = input.chars().next() else {
        return false;
    };
    ch.is_ascii_digit()
        || ch.is_alphabetic()
        || matches!(
            ch,
            '$' | '@'
                | '%'
                | '&'
                | '\''
                | '"'
                | '\u{2018}'
                | '\u{2019}'
                | '\u{201A}'
                | '\u{201C}'
                | '\u{201D}'
                | '\u{201E}'
                | '('
                | '['
                | '{'
                | ':'
        )
}

/// Returns true if the input starts with a token that is unambiguously a new
/// term after a postfix `++`/`--`: a sigilled variable (`$`, `@`, `%`), a digit,
/// or a string literal. These can never begin an infix operator, so flagging
/// them avoids false positives with word infixes (`and`, `or`, `xx`, ...).
pub(super) fn starts_with_postfix_ambiguous_term(input: &str) -> bool {
    let Some(ch) = input.chars().next() else {
        return false;
    };
    ch.is_ascii_digit()
        || matches!(
            ch,
            '$' | '@'
                | '%'
                | '\''
                | '"'
                | '\u{2018}'
                | '\u{2019}'
                | '\u{201A}'
                | '\u{201C}'
                | '\u{201D}'
                | '\u{201E}'
        )
}

/// Returns `true` if the expression is a literal value (number, string, etc.)
/// that cannot appear as the left-hand side of a bind operator (`:=`).
pub(super) fn is_literal_expr(expr: &Expr) -> bool {
    matches!(expr, Expr::Literal(_) | Expr::LiteralSrc(..))
}

/// Whether `expr` is an element read with an adverb (`%h<x>:v`,
/// `@a[0]:exists`, `%h<x>:delete`). Rakudo takes one as the left side of `:=`.
// Cost: O(1).
pub(super) fn is_adverbed_element(expr: &Expr) -> bool {
    matches!(expr.peel_spelled(), Expr::Ast(node)
        if matches!(node.as_ref(), crate::ast::parsed::ParsedExpr::SubscriptAdverbs(_)))
}

/// True when the LHS of an indexed `:=` bind targets an immutable container:
/// a literal scalar (`10[0] := 1`, `"Hi"[0] := 1`) or an all-literal list
/// (`(1,2)[0] := 3`). Binding into such a target is illegal → X::Bind.
pub fn index_bind_target_is_immutable(target: &Expr) -> bool {
    // A *parenthesized* bareword is a type object used as a term (`(List)[0] :=
    // 1`), which has no element slot to bind. An unparenthesized one is a
    // sigilless binding (`\v`), whose container the bind can legitimately reach.
    if matches!(target, Expr::Grouped(_)) && matches!(target.peel_parens(), Expr::BareWord(_)) {
        return true;
    }
    // `(1, 2)[0] := 3` — the parser records the parentheses, and what they hold
    // is the immutable thing.
    match target.peel_parens() {
        Expr::Literal(v) => matches!(
            v.view(),
            crate::ast::LitView::Int(_)
                | crate::ast::LitView::Str(_)
                | crate::ast::LitView::Num(_)
                | crate::ast::LitView::Rat(..)
                | crate::ast::LitView::Bool(_)
        ),
        Expr::ArrayLiteral(elems) => {
            !elems.is_empty()
                && elems
                    .iter()
                    .all(|e| matches!(e.peel_parens(), Expr::Literal(_)))
        }
        _ => false,
    }
}

/// True for the Raku pseudo-package names (lexical/dynamic scope pseudo-stashes).
/// Binding to one of these (`OUTER := 5`) is illegal → X::Bind.
pub(super) fn is_pseudo_package(name: &str) -> bool {
    matches!(
        name,
        "MY" | "OUR"
            | "CORE"
            | "GLOBAL"
            | "PROCESS"
            | "UNIT"
            | "SETTING"
            | "OUTER"
            | "CALLER"
            | "CALLERS"
            | "DYNAMIC"
            | "COMPILING"
            | "CLIENT"
            | "LEXICAL"
    )
}
