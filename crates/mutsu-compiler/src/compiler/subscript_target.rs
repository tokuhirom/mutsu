//! What the target of a positional subscript is: a value of its own, or
//! something a container may hold (#23190).

use super::*;
use crate::opcode::subscript_target_sites::SubscriptTarget;
use crate::token_kind::TokenKind;

/// The methods whose result can be an element's own container.
const ELEMENT_METHODS: &[&str] = &[
    "head",
    "tail",
    "first",
    "pop",
    "shift",
    "min",
    "max",
    "pick",
    "roll",
    "AT-POS",
    "AT-KEY",
    "value",
    "return-rw",
    "item",
    "VAR",
    "cache",
    "sink",
];

impl Compiler {
    /// What to record for a subscript on `target`, whose code was emitted at
    /// `read_at` and is the last one in the chunk. `None` when its value is
    /// always read out of a container, or cannot be told here.
    // Cost: O(n), n = nodes of `target` looked through.
    pub(super) fn subscript_target_kind(
        &self,
        target: &Expr,
        read_at: usize,
    ) -> Option<SubscriptTarget> {
        if self.is_value_expr(target) {
            return Some(SubscriptTarget::Value);
        }
        let target = target.peel_parens();
        let one_read = self.code.ops.len() == read_at + 1;
        match target {
            Expr::Var(_) | Expr::BareWord(_) if one_read => Some(SubscriptTarget::ReadBy(read_at)),
            // An element: the subscript op that ends its code reads it.
            Expr::Index { target: list, .. }
                if matches!(
                    **list,
                    Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::BareWord(_)
                ) =>
            {
                Some(SubscriptTarget::ReadBy(self.code.ops.len() - 1))
            }
            _ => None,
        }
    }

    /// Whether `expr` evaluates to a value of its own, whatever that is.
    // Cost: O(n), n = nodes of `expr` looked through.
    fn is_value_expr(&self, expr: &Expr) -> bool {
        // Every expression whose value `expr` may answer with.
        let mut answers = vec![expr];
        while let Some(answer) = answers.pop() {
            match answer.peel_parens() {
                Expr::Literal(_) | Expr::ShadowableTermKeyword { .. } => {}
                Expr::Call { .. } | Expr::CallOn { .. } | Expr::IndirectTypeLookup(_) => {}
                // A `$` parameter that takes a value, and a topic nothing
                // holds (`given Int`).
                Expr::Var(name) if name.starts_with('^') => {}
                param @ Expr::Var(_) if self.is_readonly_param_operand(param) => {}
                // `do { Int }`: what the block's last statement answers.
                Expr::DoBlock { body, .. } | Expr::Try { body, .. } => match body.last() {
                    Some(Stmt::Expr(last)) => answers.push(last),
                    _ => return false,
                },
                // `do if ... { Int }`, `do given ... { Int }`
                Expr::DoStmt(stmt) => match &**stmt {
                    Stmt::If {
                        then_branch,
                        else_branch,
                        ..
                    } => {
                        for branch in [then_branch, else_branch] {
                            match branch.last() {
                                Some(Stmt::Expr(last)) => answers.push(last),
                                None => {}
                                _ => return false,
                            }
                        }
                    }
                    Stmt::Given { body, .. } => match body.last() {
                        Some(Stmt::Expr(last)) => answers.push(last),
                        _ => return false,
                    },
                    _ => return false,
                },
                // `(a => Int).value`
                Expr::MethodCall {
                    target, name, args, ..
                } if name.as_str() == "value" && args.is_empty() => {
                    let pair = match target.peel_parens() {
                        Expr::PositionalPair(pair) => pair.peel_parens(),
                        pair => pair,
                    };
                    match pair {
                        Expr::Binary {
                            op: TokenKind::FatArrow,
                            right,
                            ..
                        } => answers.push(right),
                        _ => return false,
                    }
                }
                // A sigilless term may be bound to a variable.
                term @ Expr::BareWord(_) if self.bareword_names_type(term) => {}
                // `(Int, Str).head`
                Expr::MethodCall { target, name, .. }
                    if ELEMENT_METHODS.contains(&name.as_str()) =>
                {
                    match target.peel_parens() {
                        Expr::ArrayLiteral(items)
                            if matches!(name.as_str(), "head" | "tail" | "first") =>
                        {
                            answers.extend(items)
                        }
                        _ => return false,
                    }
                }
                Expr::MethodCall { .. } => {}
                Expr::Ternary {
                    then_expr,
                    else_expr,
                    ..
                } => answers.extend([&**then_expr, &**else_expr]),
                // `Array[Int][0]`
                Expr::Index {
                    target,
                    is_positional: true,
                    ..
                } if self.bareword_names_type(target) => {}
                // `(Int, Str)[1][0]`
                Expr::Index { target, .. } => match target.peel_parens() {
                    Expr::ArrayLiteral(items) => answers.extend(items),
                    _ => return false,
                },
                _ => return false,
            }
        }
        true
    }
}
