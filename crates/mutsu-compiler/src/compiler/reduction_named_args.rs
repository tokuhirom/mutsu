//! Named arguments of a reduction (`[+] 1, 2, k => 3`).

use super::Compiler;
use crate::ast::{ContextKind, Expr};
use crate::opcode::OpCode;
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

impl Compiler {
    /// Compile the reduction `[op] expr` when its argument list has named
    /// arguments, and return true. A reduction is a call of a routine that
    /// ignores them, so `[+] 1, 2, k => 3` is 3 (#23455, #23456); their values
    /// are still computed. Emits nothing and returns false otherwise.
    // Cost: O(n), n = size of `expr`.
    pub(super) fn reduction_without_nameds(&mut self, op: &str, expr: &Expr) -> bool {
        let args = match expr {
            Expr::ArrayLiteral(items) => items.as_slice(),
            single => std::slice::from_ref(single),
        };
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
