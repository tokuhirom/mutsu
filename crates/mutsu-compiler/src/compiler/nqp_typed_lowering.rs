//! ADR-9291 D1 and D2: nqp-shaped code compiled to the opcodes the equivalent
//! Raku compiles to, so that loop kernels, TRIR and the JIT see one shape.
//!
//! - D1: a native-int `nqp::` comparison in a condition position, and a
//!   native-int `add_i` / `sub_i` / `mul_i`, become the Raku infix on the same
//!   operands when every operand is a signed native-int variable or a 32-bit
//!   integer literal (the operands for which the Raku infix is the wrapping
//!   machine operation, `native_int_operand_signedness`); `bitand_i` /
//!   `bitor_i` / `bitxor_i` likewise. A comparison answers
//!   an `int` 0/1 where the infix answers a `Bool`, so it is only rewritten
//!   where nothing but its truth is observed. `MUTSU_NQP_TYPED_OPS=off` keeps
//!   every op a generic `nqp::` call.
//! - D2: a sunk `nqp::while` / `nqp::until` whose operands declare nothing
//!   compiles to the `while` statement (`OpCode::WhileLoop`), which loop
//!   kernels enter. `MUTSU_NQP_WHILE_LOOP=off` keeps the jump loop.
//!
//! Both switches are part of `compile_inputs::environment_fingerprint`.

use crate::ast::{AssignOp, Expr, Stmt};
use crate::token_kind::TokenKind;

/// Whether D1 is on (`MUTSU_NQP_TYPED_OPS=off` says no).
fn typed_ops_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_NQP_TYPED_OPS").as_deref() != Ok("off"))
}

/// Whether D2 is on (`MUTSU_NQP_WHILE_LOOP=off` says no).
fn while_loop_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_NQP_WHILE_LOOP").as_deref() != Ok("off"))
}

/// The Raku infix for a native-int `nqp::` comparison.
// Cost: O(1).
fn comparison_infix(name: &str) -> Option<TokenKind> {
    Some(match name {
        "nqp::islt_i" => TokenKind::Lt,
        "nqp::isle_i" => TokenKind::Lte,
        "nqp::isgt_i" => TokenKind::Gt,
        "nqp::isge_i" => TokenKind::Gte,
        "nqp::iseq_i" => TokenKind::EqEq,
        "nqp::isne_i" => TokenKind::BangEq,
        _ => return None,
    })
}

/// The Raku infix for a wrapping native-int `nqp::` arithmetic or bitwise op.
// Cost: O(1).
fn arithmetic_infix(op: &str) -> Option<TokenKind> {
    Some(match op {
        "add_i" => TokenKind::Plus,
        "sub_i" => TokenKind::Minus,
        "mul_i" => TokenKind::Star,
        // Two's-complement bitwise ops: the same 64-bit answer either way.
        "bitand_i" => TokenKind::BitAnd,
        "bitor_i" => TokenKind::BitOr,
        "bitxor_i" => TokenKind::BitXor,
        _ => return None,
    })
}

impl super::Compiler {
    /// Whether `e` is a signed native-int variable or a 32-bit integer
    /// literal: an operand on which the Raku infix is the machine operation
    /// the `_i` op is.
    // Cost: O(1).
    fn is_signed_native_operand(&self, e: &Expr) -> bool {
        self.native_int_operand_signedness(e) == Some(true)
    }

    /// Both operands qualify, and at least one is a variable (two literals
    /// are an `Int` constant expression, which does not wrap).
    // Cost: O(1).
    fn typed_operands(&self, args: &[Expr]) -> Option<(Expr, Expr)> {
        let [a, b] = args else {
            return None;
        };
        let has_var = matches!(a.peel_parens(), Expr::Var(_))
            || matches!(b.peel_parens(), Expr::Var(_));
        (has_var && self.is_signed_native_operand(a) && self.is_signed_native_operand(b))
            .then(|| (a.clone(), b.clone()))
    }

    /// A comparison operand as the Raku expression with the same native-int
    /// value: a qualifying variable or literal as written, or a D1
    /// arithmetic op on such operands as its infix (which wraps as the op
    /// does, because its own operands qualify).
    // Cost: O(1).
    fn typed_comparison_operand(&self, e: &Expr) -> Option<Expr> {
        if self.is_signed_native_operand(e) {
            return Some(e.clone());
        }
        let Expr::Call { name, args, .. } = e.peel_parens() else {
            return None;
        };
        let infix = arithmetic_infix(name.as_str().strip_prefix("nqp::")?)?;
        let (left, right) = self.typed_operands(args)?;
        Some(Expr::Binary {
            left: Box::new(left),
            op: infix,
            right: Box::new(right),
            form: crate::ast::BinaryForm::Infix,
        })
    }

    /// D1 for a condition: `cond` rewritten to the Raku comparison, or `None`
    /// to compile it as written. Only the condition's truth may be observed
    /// by the caller.
    // Cost: O(1).
    pub(super) fn nqp_typed_condition(&self, cond: &Expr) -> Option<Expr> {
        if !typed_ops_enabled() {
            return None;
        }
        let Expr::Call { name, args, .. } = cond.peel_parens() else {
            return None;
        };
        let op = comparison_infix(name.as_str())?;
        let [a, b] = args.as_slice() else {
            return None;
        };
        let left = self.typed_comparison_operand(a)?;
        let right = self.typed_comparison_operand(b)?;
        // Two literals are an `Int` constant comparison: leave it as written.
        if !matches!(left.peel_parens(), Expr::Var(_) | Expr::Binary { .. })
            && !matches!(right.peel_parens(), Expr::Var(_) | Expr::Binary { .. })
        {
            return None;
        }
        Some(Expr::Binary {
            left: Box::new(left),
            op,
            right: Box::new(right),
            form: crate::ast::BinaryForm::Infix,
        })
    }

    /// D1 for arithmetic: compile `nqp::<op>(a, b)` as the Raku infix and
    /// answer true, or answer false and emit nothing.
    // Cost: O(1).
    pub(super) fn try_compile_nqp_typed_arith(&mut self, op: &str, args: &[Expr]) -> bool {
        if !typed_ops_enabled() {
            return false;
        }
        let Some(infix) = arithmetic_infix(op) else {
            return false;
        };
        let Some((left, right)) = self.typed_operands(args) else {
            return false;
        };
        self.compile_expr(&Expr::Binary {
            left: Box::new(left),
            op: infix,
            right: Box::new(right),
            form: crate::ast::BinaryForm::Infix,
        });
        true
    }

    /// D2: whether a sunk, non-repeat `nqp::` loop compiles to the `while`
    /// statement. Its operands must declare nothing: a `my` inside an
    /// `nqp::` form belongs to the enclosing scope, which a `while` body would
    /// make per-iteration.
    // Cost: O(n), n = size of the loop's operands.
    pub(super) fn nqp_loop_as_while(cond: &Expr, body: &Expr, repeat: bool) -> bool {
        !repeat
            && while_loop_enabled()
            && !super::body_scans::declares_block_local(&[
                Stmt::Expr(cond.clone()),
                Stmt::Expr(body.clone()),
            ])
    }

    /// D2: a sunk `nqp::while` / `nqp::until` as the `while` statement, its
    /// body in statement form (`sunk_body_stmts`), so that it has the shape
    /// the Raku statement compiles to. Yields Nil, as the jump loop does.
    // Cost: O(1) per iteration (the registered-loop opcodes).
    pub(super) fn compile_nqp_while_stmt(&mut self, cond: &Expr, body: &Expr, is_until: bool) {
        let cond = self.nqp_typed_condition(cond).unwrap_or_else(|| cond.clone());
        // `is_until` on the statement is only a marker: the condition is
        // negated here, as the parser does for a source `until`.
        let cond = if is_until {
            Expr::Unary {
                op: TokenKind::Bang,
                expr: Box::new(cond),
                word: false,
            }
        } else {
            cond
        };
        let mut stmts = Vec::new();
        self.sunk_body_stmts(body, &mut stmts);
        let stmt = Stmt::While {
            cond,
            body: stmts,
            label: None,
            is_statement_modifier: false,
            is_until,
            is_bare_term: false,
        };
        self.with_stmt_root(|c| c.compile_stmt(&stmt));
        let nil_idx = self.code.add_constant(crate::value::Value::NIL);
        self.code.emit(crate::opcode::OpCode::LoadConst(nil_idx));
    }

    /// The statements a sunk `nqp::` operand runs, in the form the same Raku
    /// statements parse to: `nqp::stmts` is its operands in order, a
    /// parenthesized `$x = e` is an assignment statement, and `nqp::if` /
    /// `nqp::unless` is an `if` statement (its value is dropped, so only the
    /// condition's truth is observed). Anything else is an expression
    /// statement, compiled as before.
    // Cost: O(n), n = size of the operand.
    fn sunk_body_stmts(&self, e: &Expr, out: &mut Vec<Stmt>) {
        match e {
            Expr::Grouped(inner) => self.sunk_body_stmts(inner, out),
            Expr::AssignExpr {
                name,
                expr,
                is_bind: false,
            } => out.push(Stmt::Assign {
                name: name.clone(),
                expr: expr.as_ref().clone(),
                op: AssignOp::Assign,
                target_is_sigilless: false,
            }),
            Expr::Call { name, args, .. } if name.as_str() == "nqp::stmts" => {
                for arg in args {
                    self.sunk_body_stmts(arg, out);
                }
            }
            Expr::Call { name, args, .. }
                if matches!(name.as_str(), "nqp::if" | "nqp::unless")
                    && matches!(args.len(), 2 | 3) =>
            {
                let is_unless = name.as_str() == "nqp::unless";
                let cond = self
                    .nqp_typed_condition(&args[0])
                    .unwrap_or_else(|| args[0].clone());
                let cond = if is_unless {
                    Expr::Unary {
                        op: TokenKind::Bang,
                        expr: Box::new(cond),
                        word: false,
                    }
                } else {
                    cond
                };
                let mut then_branch = Vec::new();
                self.sunk_body_stmts(&args[1], &mut then_branch);
                let mut else_branch = Vec::new();
                if let Some(e) = args.get(2) {
                    self.sunk_body_stmts(e, &mut else_branch);
                }
                out.push(Stmt::If {
                    cond,
                    then_branch,
                    else_branch,
                    binding_var: None,
                    is_statement_modifier: false,
                    is_unless: false,
                    with_kind: None,
                });
            }
            _ => out.push(Stmt::Expr(e.clone())),
        }
    }
}
