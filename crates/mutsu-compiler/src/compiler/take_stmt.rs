//! `take`, `take-rw` and the value a loop used as an expression collects.

use super::*;

impl Compiler {
    /// Compile a [`Stmt::Take`]; with `value` the taken value stays on the
    /// stack (`take` answers it, so a block that ends in one has it).
    // Cost: as compiling the operand.
    pub(super) fn compile_take(&mut self, expr: &Expr, kind: crate::ast::TakeKind, value: bool) {
        let is_rw = kind == crate::ast::TakeKind::Rw;
        // `take |EXPR` is a call with a flattened argument list, not
        // `take` of a runtime Slip. Route this spelling through the
        // ordinary call path so multiple positional arguments are
        // bundled by the `take` builtin into one List item. The direct
        // Take opcode must remain for `take EXPR`, where a Slip is
        // intentionally flattened into the gather.
        if kind == crate::ast::TakeKind::Take
            && matches!(
                expr,
                Expr::Unary {
                    op: crate::token_kind::TokenKind::Pipe,
                    ..
                }
            )
        {
            let call = Expr::Call {
                name: Symbol::intern("take"),
                args: vec![expr.clone()],
                listop: false,
            };
            self.compile_expr(&call);
            if !value {
                self.code.emit(OpCode::Pop);
            }
            return;
        }
        if is_rw {
            // `take-rw <lvalue>`: capture the source container (a shared
            // `ContainerRef` cell), not a snapshot, so the gathered value
            // keeps container identity with the original (`=:=`). Compile
            // the operand exactly like a `:=` bind RHS: `scalar_bind_autovivify`
            // makes an element subscript (`@a[i][j]`) yield the promoted
            // cell; `bind_terminal` marks the leaf so a scalar element is
            // boxed. A leading `// next` guard preserves the cell because
            // `//` returns its (peeked) left operand unchanged when defined.
            // A variable or sigilless `\v` binding has no Index to promote:
            // the VM retains (or installs) its scalar cell instead.
            if let Some(ref name) = match expr {
                Expr::Var(name) => Some(name.to_string()),
                _ => self.sigilless_local_container_name(expr),
            } {
                let local_idx = self.local_map.get(name).copied();
                let resolved_name = if local_idx.is_some() {
                    name.to_string()
                } else {
                    self.qualify_variable_name(name)
                };
                let name_idx = self.code.add_constant(Value::str(resolved_name));
                self.code.emit(OpCode::GetScalarContainer {
                    name_idx,
                    local_idx,
                });
            } else if let Expr::DoStmt(decl_stmt) = expr
                && let Stmt::VarDecl {
                    name: decl_name, ..
                } = decl_stmt.as_ref()
            {
                // An inline scalar declaration (`take-rw my $ = 1`) has
                // no pre-existing container for the `scalar_bind_autovivify`/
                // `bind_terminal` promotion above to act on -- those flags
                // are consulted only by subscript/index compilation
                // (`expr_data.rs`), never by an inline `my` declaration's
                // own compilation, so they were a no-op here and the
                // gathered element decontainerized to a bare `Scalar`,
                // indistinguishable from a plain (non-rw) `take`'s
                // explicit itemization. Declare the variable first, then
                // retain ITS freshly-created scalar cell exactly like the
                // bare-`Expr::Var` arm above (#8521).
                let decl_name = decl_name.clone();
                self.compile_stmt(decl_stmt);
                let name = &decl_name;
                let local_idx = self.local_map.get(name).copied();
                let resolved_name = if local_idx.is_some() {
                    name.to_string()
                } else {
                    self.qualify_variable_name(name)
                };
                let name_idx = self.code.add_constant(Value::str(resolved_name));
                self.code.emit(OpCode::GetScalarContainer {
                    name_idx,
                    local_idx,
                });
            } else {
                let saved_av = self.scalar_bind_autovivify;
                let saved_term = self.bind_terminal;
                self.scalar_bind_autovivify = true;
                self.bind_terminal = true;
                self.compile_expr(expr);
                self.scalar_bind_autovivify = saved_av;
                self.bind_terminal = saved_term;
            }
        } else if kind == crate::ast::TakeKind::LoopValue
            && let Expr::DoStmt(body) = expr
            && let Stmt::SyntheticBlock(body) = body.as_ref()
            && Self::body_has_toplevel_when(body)
        {
            // A loop body with a `when`: the clause that matches ends the
            // iteration, and its value is the iteration's (#23983).
            self.with_succeed_barrier(body, true, |c| c.compile_synthetic_block_inline(body));
        } else {
            self.compile_expr(expr);
        }
        if value {
            self.code.emit(OpCode::Dup);
        }
        self.code.emit(if kind == crate::ast::TakeKind::LoopValue {
            OpCode::TakeLoopValue
        } else {
            OpCode::Take
        });
    }
}
