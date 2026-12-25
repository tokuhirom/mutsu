//! Named arguments of a reduction (`[+] 1, 2, k => 3`).

use super::Compiler;
use crate::ast::{ContextKind, Expr};
use crate::opcode::OpCode;
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// The value of a `k => v` / `:k` written as a named argument; a parenthesized
/// pair or one with a quoted key is a positional value.
// Cost: O(1).
fn named_value(arg: &Expr) -> Option<&Expr> {
    match arg {
        Expr::Binary {
            op: TokenKind::FatArrow,
            right,
            ..
        } => Some(right),
        _ => None,
    }
}

/// The call that stands for leaving out the named arguments a slipped value
/// holds; it compiles to `OpCode::SlipPositionals`.
pub(super) const SLIP_POSITIONALS: &str = "__mutsu_slip_positionals";

/// `|x` with the named arguments of `x` (a hash, a pair, a capture's) left out,
/// or `None` where `arg` is no slip or its operand can hold none: the pairs of
/// a list are its elements.
// Cost: O(1), plus the copy of the operand.
fn slip_without_nameds(arg: &Expr) -> Option<Expr> {
    let Expr::Unary {
        op: TokenKind::Pipe,
        expr,
        word,
    } = arg
    else {
        return None;
    };
    let operand = match expr.as_ref() {
        Expr::ArrayVar(_) | Expr::ArrayLiteral(_) | Expr::BracketArray(..) => return None,
        Expr::Grouped(inner) if matches!(**inner, Expr::ArrayLiteral(_)) => return None,
        Expr::Call { name, .. } if name.with_str(|n| n == SLIP_POSITIONALS) => return None,
        // `|:a` is itself the operand, not an argument of the helper.
        pair if named_value(pair).is_some() => Expr::PositionalPair(expr.clone()),
        other => other.clone(),
    };
    Some(Expr::Unary {
        op: TokenKind::Pipe,
        expr: Box::new(Expr::Call {
            name: Symbol::intern(SLIP_POSITIONALS),
            args: vec![operand],
            listop: false,
        }),
        word: *word,
    })
}

impl Compiler {
    /// Compile the reduction `[op] expr` when its argument list has named
    /// arguments, and return true. A reduction is a call of a routine that
    /// ignores them, so `[+] 1, 2, k => 3` is 3 (#23455, #23456); their values
    /// are still computed. So are the named arguments a slip passes
    /// (`[+] 1, |%h`, #23470). Emits nothing and returns false otherwise.
    // Cost: O(n), n = size of `expr`.
    pub(super) fn reduction_without_nameds(&mut self, op: &str, expr: &Expr) -> bool {
        let args = match expr {
            Expr::ArrayLiteral(items) => items.as_slice(),
            single => std::slice::from_ref(single),
        };
        if args.iter().any(|arg| slip_without_nameds(arg).is_some()) {
            let mut args: Vec<Expr> = args
                .iter()
                .map(|arg| slip_without_nameds(arg).unwrap_or_else(|| arg.clone()))
                .collect();
            let expr = match args.len() {
                1 => args.remove(0),
                _ => Expr::ArrayLiteral(args),
            };
            self.compile_expr(&Expr::Reduction {
                op: op.to_string(),
                expr: Box::new(expr),
            });
            return true;
        }
        if !args.iter().any(|arg| named_value(arg).is_some()) {
            return false;
        }
        let mut positionals = Vec::with_capacity(args.len());
        for arg in args {
            match named_value(arg) {
                Some(Expr::Literal(_)) => {}
                Some(value) => {
                    self.compile_expr(value);
                    self.code.emit(OpCode::Pop);
                }
                None => positionals.push(arg.clone()),
            }
        }
        // One positional left beside the named ones is one item of the argument
        // list, not the list to reduce: `[+] (4, 5), k => 3` is 2.
        if positionals.len() == 1 && !Self::expr_may_produce_slip(&positionals[0]) {
            if op == "," {
                self.compile_expr(&Expr::ArrayLiteral(positionals));
                return true;
            }
            positionals = vec![Expr::Contextualizer {
                kind: ContextKind::Item,
                inner: Box::new(positionals.remove(0)),
            }];
        }
        self.compile_expr(&Expr::Reduction {
            op: op.to_string(),
            expr: Box::new(Expr::ArrayLiteral(positionals)),
        });
        true
    }
}
