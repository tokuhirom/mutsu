//! Binding through a conditional: `my $x := $c ?? @a[$i] !! @a[$j]`, and
//! through a parenthesized or block-valued source (`my $x := (%h<k>)`,
//! `my $x := do { ...; %h<k> }`).
//!
//! A ternary yields the *container* of the branch it selects, so binding to it
//! aliases that branch's element, exactly as `my $x := @a[$i]` would
//! (Crypt::RC4's `my $sy := $!y < 0 ?? @!state[*+$!y] !! @!state[$!y]`). The
//! condition is compiled as an ordinary expression; each branch goes through
//! the bind-target argument path, so only the selected one is evaluated and
//! bound.

use super::*;

impl Compiler {
    /// Compile a conditional that is the direct source of a scalar bind. Returns
    /// false (emitting nothing) when `arg` is none.
    ///
    /// `suppress_multidim_bind_ref` is the caller's already-consumed one-shot
    /// flag, handed on to each branch.
    // Cost: O(1) per selector level (compile time).
    pub(super) fn compile_bind_through_ternary(
        &mut self,
        arg: &Expr,
        escaping: bool,
        suppress_multidim_bind_ref: bool,
    ) -> bool {
        let Expr::Ternary {
            cond,
            then_expr,
            else_expr,
        } = arg
        else {
            // `$k // 3`: the operand it answers.
            return self.compile_container_choice(arg, |c, branch| {
                c.compile_bind_branch(branch, escaping, suppress_multidim_bind_ref);
            });
        };
        // The bind flags describe the bound source, not the condition: an
        // index in the condition must stay an ordinary read.
        let saved = (
            self.scalar_bind_autovivify,
            self.bind_terminal,
            self.raw_list_elem_terminal,
        );
        self.scalar_bind_autovivify = false;
        self.bind_terminal = false;
        self.raw_list_elem_terminal = false;
        self.compile_expr(cond);
        (
            self.scalar_bind_autovivify,
            self.bind_terminal,
            self.raw_list_elem_terminal,
        ) = saved;
        let jump_else = self.code.emit(OpCode::JumpIfFalse(0));
        self.compile_bind_branch(then_expr, escaping, suppress_multidim_bind_ref);
        let jump_end = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(jump_else);
        self.compile_bind_branch(else_expr, escaping, suppress_multidim_bind_ref);
        self.code.patch_jump(jump_end);
        true
    }

    /// Compile `my $ = v`, the source of a bind, as the anonymous Scalar
    /// itself: it has no name to alias, so its cell is what the target binds.
    /// Returns false (emitting nothing) when `arg` is anything else.
    // Cost: O(n), n = nodes of the initializer compiled.
    pub(super) fn compile_bind_to_anon_scalar(&mut self, arg: &Expr) -> bool {
        let Expr::DoStmt(stmt) = arg else {
            return false;
        };
        if !matches!(
            stmt.as_ref(),
            Stmt::VarDecl {
                anonymous: true,
                is_state: false,
                is_our: false,
                type_constraint: None,
                constant: None,
                bind: None,
                name,
                ..
            } if !name.starts_with(['@', '%', '&'])
        ) {
            return false;
        }
        self.anon_scalar_as_cell = true;
        self.compile_expr(arg);
        self.anon_scalar_as_cell = false;
        true
    }

    // Cost: O(n), n = nodes of the branch compiled.
    fn compile_bind_branch(&mut self, branch: &Expr, escaping: bool, suppress: bool) {
        // The topic has no slot: its own container is what the target binds.
        if matches!(branch.peel_parens(), Expr::Var(name) if name == "_") {
            self.compile_return_rw_arg(branch);
            return;
        }
        self.bind_target_direct = true;
        self.suppress_multidim_bind_ref_arg = suppress;
        // A closure or a call in an arm that names no container is stored, as
        // the right-hand side of an assignment is.
        let stored = !matches!(
            branch.peel_parens(),
            Expr::Var(_) | Expr::Index { .. } | Expr::MultiDimIndex { .. }
        );
        self.compile_call_arg_with_escape(branch, escaping || stored);
    }

    /// Whether `arg`, the source of a scalar bind, is a parenthesized or a
    /// block-valued expression whose tail may denote an element's container
    /// (`(%h<k>)`, `do { ...; %h<k> }`, `do if C { %h<a> } else { %h<b> }`,
    /// `do with $x { %h<k> }`).
    // Cost: O(1).
    pub(super) fn is_bind_container_block(arg: &Expr) -> bool {
        match arg {
            Expr::Grouped(_)
            | Expr::DoBlock { .. }
            | Expr::Try { .. }
            | Expr::PhaserExpr {
                kind:
                    crate::ast::PhaserKind::Begin
                    | crate::ast::PhaserKind::Check
                    | crate::ast::PhaserKind::Init
                    | crate::ast::PhaserKind::Enter,
                ..
            } => true,
            // `my $a := my $b` is an inline declaration bound as a whole
            // (the `VarDecl` arm of the bind path), not a block's tail.
            Expr::DoStmt(stmt) => !matches!(
                stmt.as_ref(),
                Stmt::VarDecl { .. } | Stmt::DeclCompoundGroup(_)
            ),
            _ => Self::quiet_operand(arg).is_some() || Self::quiet_block(arg).is_some(),
        }
    }

    /// The operand of `quietly EXPR`, which runs in place and answers what
    /// `EXPR` does. `quietly { ... }` is not one, but see
    /// [`Self::quiet_block`].
    // Cost: O(1).
    pub(super) fn quiet_operand(expr: &Expr) -> Option<&Expr> {
        match expr {
            Expr::Call { name, args, .. } if *name == crate::sym!("quietly") => {
                match args.as_slice() {
                    [Expr::AnonSub { .. } | Expr::AnonSubParams { .. }] => None,
                    [operand] => Some(operand),
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// The body of `quietly { ... }`, which runs in place as a `do` block.
    // Cost: O(1).
    pub(super) fn quiet_block(expr: &Expr) -> Option<&[Stmt]> {
        match expr {
            Expr::Call { name, args, .. } if *name == crate::sym!("quietly") => {
                match args.as_slice() {
                    [Expr::AnonSub { body, .. } | Expr::AnonSubParams { body, .. }] => Some(body),
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// Whether `expr` is a statement in expression position (`do $x`,
    /// `($x if $c)`, `do given $c { $x }`) or `quietly EXPR`: it answers what
    /// the statement or the operand does, the container included.
    // Cost: O(1).
    pub(super) fn answers_through_statement(expr: &Expr) -> bool {
        match expr {
            Expr::DoStmt(stmt) => matches!(
                stmt.as_ref(),
                Stmt::Expr(_) | Stmt::If { .. } | Stmt::Given { .. }
            ),
            _ => Self::quiet_operand(expr).is_some() || Self::quiet_block(expr).is_some(),
        }
    }

    /// Whether `arg` is a block run in place, or `do STATEMENT`, whose value is
    /// what its last statement answers.
    // Cost: O(1).
    pub(super) fn is_block_argument(arg: &Expr) -> bool {
        Self::is_bind_container_block(arg)
            && !matches!(arg, Expr::Grouped(_) | Expr::PhaserExpr { .. })
            && !matches!(
                arg,
                Expr::DoBlock {
                    origin: crate::ast::DoBlockOrigin::Desugar,
                    ..
                }
            )
            && !matches!(arg, Expr::DoStmt(stmt) if !matches!(
                stmt.as_ref(),
                Stmt::Expr(_) | Stmt::Assign { .. } | Stmt::If { .. } | Stmt::Given { .. }
            ))
    }

    /// Compile `arg` (see [`Self::is_bind_container_block`]) as the source of
    /// a scalar bind. A `do`/`if`/`with` block yields the *container* of its
    /// tail expression, exactly as an `is raw` routine's tail does, so the
    /// tail takes the same container-mode compile (`rw_tail_branch`,
    /// `compile_return_rw_arg`); a parenthesized source is that source.
    ///
    /// Returns false (emitting nothing) when `arg` is neither.
    // Cost: O(n), n = nodes of the source compiled.
    pub(super) fn compile_bind_through_block(
        &mut self,
        arg: &Expr,
        escaping: bool,
        suppress_multidim_bind_ref: bool,
    ) -> bool {
        // A bind or an argument in the body of a `.map` block is not the value
        // the block answers.
        let elems_only = std::mem::take(&mut self.rw_tail_elems_only);
        let compiled = self.bind_through_block(arg, escaping, suppress_multidim_bind_ref);
        self.rw_tail_elems_only = elems_only;
        compiled
    }

    // Cost: as `compile_bind_through_block`.
    fn bind_through_block(
        &mut self,
        arg: &Expr,
        escaping: bool,
        suppress_multidim_bind_ref: bool,
    ) -> bool {
        // `($x with 1)`: a statement whose value is a statement's.
        let mut arg = arg;
        while let Expr::DoStmt(stmt) = arg
            && let Stmt::Expr(inner) = stmt.as_ref()
            && Self::is_block_argument(inner.peel_parens())
        {
            arg = inner.peel_parens();
        }
        if let Some(operand) = Self::quiet_operand(arg) {
            self.code.emit(OpCode::WarnSuppressPush);
            self.compile_return_rw_arg(operand);
            self.code.emit(OpCode::WarnSuppressPop);
            return true;
        }
        if let Some(body) = Self::quiet_block(arg) {
            self.code.emit(OpCode::WarnSuppressPush);
            let block = Expr::DoBlock {
                body: body.to_vec(),
                label: None,
                origin: crate::ast::DoBlockOrigin::SourceBlock,
            };
            let saved = std::mem::replace(&mut self.rw_tail_branch, true);
            self.compile_expr(&block);
            self.rw_tail_branch = saved;
            self.code.emit(OpCode::WarnSuppressPop);
            return true;
        }
        match arg {
            Expr::Grouped(inner) if matches!(inner.peel_parens(), Expr::Var(n) if n == "_") => {
                self.compile_return_rw_arg(inner);
                true
            }
            Expr::Grouped(inner) => {
                self.bind_target_direct = true;
                self.suppress_multidim_bind_ref_arg = suppress_multidim_bind_ref;
                self.compile_call_arg_with_escape(inner, escaping);
                true
            }
            // `do $z`, `do $z = 3`: the statement's own container.
            Expr::DoStmt(stmt)
                if matches!(
                    stmt.as_ref(),
                    Stmt::Assign {
                        op: AssignOp::Assign,
                        ..
                    }
                ) || matches!(stmt.as_ref(), Stmt::Expr(e) if self.names_tail_container(e)) =>
            {
                self.rw_tail_branch = true;
                self.compile_tail_stmt_value(stmt);
                self.rw_tail_branch = false;
                true
            }
            Expr::DoBlock { .. } | Expr::DoStmt(_) | Expr::Try { .. } | Expr::PhaserExpr { .. } => {
                let saved = std::mem::replace(&mut self.rw_tail_branch, true);
                self.compile_expr(arg);
                self.rw_tail_branch = saved;
                true
            }
            _ => false,
        }
    }
}
