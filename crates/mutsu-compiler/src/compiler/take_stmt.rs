//! `take`, `take-rw` and the value a loop used as an expression collects.

use super::*;

impl Compiler {
    /// The arguments of the call `take EXPR` is, when they are more than one
    /// positional: a flattened list, or a list with a pair written as a named
    /// argument (`take 1, a => 2`).
    // Cost: O(a), a = arguments.
    fn take_call_args(expr: &Expr, is_rw: bool) -> Option<Vec<Expr>> {
        let named = |arg: &Expr| {
            matches!(
                arg.peel_spelled(),
                Expr::Binary {
                    op: crate::token_kind::TokenKind::FatArrow,
                    left,
                    ..
                } if matches!(left.as_ref(), Expr::Literal(key) if key.as_str().is_some())
            )
        };
        match expr.peel_spelled() {
            Expr::ArrayLiteral(items) if items.iter().any(named) => Some(items.clone()),
            Expr::Unary {
                op: crate::token_kind::TokenKind::Pipe,
                ..
            } if !is_rw => Some(vec![expr.clone()]),
            single if named(single) => Some(vec![expr.clone()]),
            _ => None,
        }
    }

    /// The value `expr` of one turn of a loop, as `wrap_loop_body_last_in_take`
    /// made it.
    // ast-walkers: allow -- it emits code, and takes one wrapper off the value.
    // Cost: O(n), n = size of `expr`.
    fn compile_loop_value(&mut self, expr: &Expr) {
        let body = match expr {
            Expr::DoStmt(stmt) => match stmt.as_ref() {
                Stmt::SyntheticBlock(body) => body,
                _ => return self.compile_expr(expr),
            },
            _ => return self.compile_expr(expr),
        };
        let spec = crate::ast::block_return::declared(body);
        if spec.is_some()
            && let Some(Stmt::Expr(value)) = body.last()
        {
            self.compile_loop_value(value);
            self.emit_block_return_check(spec);
        } else if Self::body_has_toplevel_when(body) {
            // A loop body with a `when`: the clause that matches ends the
            // iteration, and its value is the iteration's (#23983).
            self.with_succeed_barrier(body, true, |c| c.compile_synthetic_block_inline(body));
        } else {
            self.compile_expr(expr);
        }
    }

    /// Whether `expr`, the operand of `take-rw`, is an attribute, an accessor
    /// (`$o.x`), a conditional or a block, whose container is compiled as an
    /// `is rw` routine's last value is.
    // Cost: O(a), a = arms of the conditional.
    fn answers_container_by_shape(&self, expr: &Expr) -> bool {
        match expr {
            Expr::Var(name) => {
                Self::rw_tail_attribute_name(name).is_some() || Self::is_dot_twigil_scalar(name)
            }
            Expr::MethodCall { .. } => Self::is_accessor_shaped_arg(expr),
            Expr::Try { .. } | Expr::DoBlock { label: None, .. } => true,
            _ => self.is_container_choice(expr),
        }
    }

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
        // intentionally flattened into the gather. So is `take a => 1`, whose
        // pair is a named argument `take` drops.
        if kind != crate::ast::TakeKind::LoopValue
            && let Some(args) = Self::take_call_args(expr, is_rw)
        {
            let call = Expr::Call {
                name: Symbol::intern(if is_rw { "take-rw" } else { "take" }),
                args,
                listop: false,
            };
            self.compile_expr(&call);
            if !value {
                self.code.emit(OpCode::Pop);
            }
            return;
        }
        // `take-rw ($v)` is `take-rw $v`.
        let expr = if is_rw { expr.peel_parens() } else { expr };
        if is_rw && self.answers_container_by_shape(expr) {
            // The tail of the `gather` block has narrower rules, which are not
            // `take-rw`'s.
            let block = std::mem::replace(&mut self.rw_tail_block, false);
            let elems = std::mem::replace(&mut self.rw_tail_elems_only, false);
            self.compile_block_topic(expr);
            self.rw_tail_block = block;
            self.rw_tail_elems_only = elems;
        } else if is_rw {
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
                let name_idx = self.variable_name_constant(&resolved_name);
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
                let name_idx = self.variable_name_constant(&resolved_name);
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
        } else if kind == crate::ast::TakeKind::LoopValue {
            self.compile_loop_value(expr);
        } else {
            self.compile_expr(expr);
        }
        if value {
            self.code.emit(OpCode::Dup);
        }
        // A scalar passed to take is copied into the routine's readonly
        // parameter. Only the gathered item gets that cell. A literal or
        // containerless binding is already the value to hand over.
        if kind == crate::ast::TakeKind::Take
            && let Expr::Var(name) = expr.peel_parens()
            && name != "_"
            && self.scalar_var_is_item_container(name)
            && !self.is_readonly_loop_param_var(expr)
        {
            self.code.emit(OpCode::ReadonlyParamCell);
        }
        self.code.emit(if kind == crate::ast::TakeKind::LoopValue {
            OpCode::TakeLoopValue
        } else {
            OpCode::Take
        });
    }
}
