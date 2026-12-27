//! A prefix `++` or `--` on a term that a non-associative postfix ends:
//! `++$x++`, `++$x²`, `++@a[0]--`.

use super::meta_bracket::find_matching_bracket;
use crate::ast::Expr;
use crate::parser::primary::primary;
use crate::parser::sink_warn::is_superscript;
use crate::parser::stmt::parse_raku_ident;
use crate::token_kind::TokenKind;

/// The operator rakudo names next to the prefix when it refuses the operand
/// `written`, parsed as `operand`: the first postfix behind the term. `None`
/// when the operand is allowed.
// Cost: O(w) for an operand such a postfix ends, w = its length, and that of
// parsing its term again; else O(1).
pub(super) fn refused_postfix<'a>(written: &'a str, operand: &Expr) -> Option<&'a str> {
    let written = written.trim_end();
    let updates = matches!(
        operand,
        Expr::PostfixOp {
            op: TokenKind::PlusPlus | TokenKind::MinusMinus,
            ..
        }
    );
    let ends_so =
        written.ends_with("++") || written.ends_with("--") || written.ends_with(is_superscript);
    if !updates && !ends_so {
        return None;
    }
    let postfixes = match primary(written) {
        Ok((behind, _)) => behind,
        Err(_) if updates => &written[written.len() - 2..],
        Err(_) => return None,
    };
    // An operator behind white space can belong to an argument
    // (`++$x.f: $y++`).
    if !updates && (postfixes.is_empty() || postfixes.contains(char::is_whitespace)) {
        return None;
    }
    let length = first_postfix(postfixes);
    Some(&postfixes[..length])
}

/// The length of the first of the operators `postfixes` starts with; all of it
/// when that is no method call and no `[...]`.
// Cost: O(w), w = length of `postfixes`.
fn first_postfix(postfixes: &str) -> usize {
    let dot = usize::from(postfixes.starts_with('.'));
    let behind_dot = &postfixes[dot..];
    if behind_dot.starts_with('[') {
        return find_matching_bracket(behind_dot).map_or(postfixes.len(), |at| dot + at + 1);
    }
    if dot == 1
        && let Ok((rest, _)) = parse_raku_ident(behind_dot)
    {
        let arguments = crate::parser::helpers::skip_balanced_parens(rest);
        return postfixes.len() - arguments.len();
    }
    let superscripts = postfixes.len() - postfixes.trim_start_matches(is_superscript).len();
    match superscripts {
        0 => postfixes.len(),
        length => length,
    }
}
