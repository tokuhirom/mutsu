use super::*;
use crate::opcode::GatherMode;

impl Compiler {
    /// Compile a bare block in value position (`do { ... }`, a block used as a
    /// term). A thin wrapper over the shared lowering in `control_block.rs`;
    /// the only difference from the statement form is
    /// [`BlockPosition::Value`](crate::compiler::control_block::BlockPosition).
    ///
    /// `origin` says whether the node is a Raku block at all: `Expr::DoBlock` is
    /// also the generic "run these statements, yield a value" vehicle of some
    /// forty desugars, and only a real one owns a `let`/`temp` save frame.
    pub(super) fn compile_do_block_expr(
        &mut self,
        body: &[Stmt],
        label: &Option<String>,
        origin: crate::ast::DoBlockOrigin,
    ) {
        self.compile_block_construct(
            body,
            label,
            crate::compiler::control_block::BlockPosition::Value {
                isolate: false,
                origin,
                node_in_enclosing_scope: false,
            },
        );
    }

    /// [`Compiler::compile_do_block_expr`] for an `Expr::DoBlock` node the
    /// parser built: a desugar node (`$( ... )`, a parenthesised statement
    /// group) opens no scope, so a `sub` it declares stays visible in the
    /// enclosing scope (#17087).
    pub(super) fn compile_do_block_node(
        &mut self,
        body: &[Stmt],
        label: &Option<String>,
        origin: crate::ast::DoBlockOrigin,
    ) {
        self.compile_block_construct(
            body,
            label,
            crate::compiler::control_block::BlockPosition::Value {
                isolate: false,
                origin,
                node_in_enclosing_scope: true,
            },
        );
    }

    /// [`Compiler::compile_do_block_expr`] with `OpCode::DoBlockExpr`'s
    /// `scope_isolate` on: the block's own scalar/array `my`/`state`
    /// declarations revert on exit while mutations of outer variables persist.
    pub(super) fn compile_do_block_expr_scoped(
        &mut self,
        body: &[Stmt],
        label: &Option<String>,
        origin: crate::ast::DoBlockOrigin,
    ) {
        self.compile_block_construct(
            body,
            label,
            crate::compiler::control_block::BlockPosition::Value {
                isolate: true,
                origin,
                node_in_enclosing_scope: false,
            },
        );
    }

    /// Compile an `if`/`elsif` chain in value (expression) position.
    ///
    /// A thin wrapper over the shared lowering in `control_if.rs`; the only
    /// difference from the statement form is
    /// [`IfPosition::Value`](crate::compiler::control_if::IfPosition::Value).
    pub(super) fn compile_do_if_expr_bound(
        &mut self,
        cond: &Expr,
        then_branch: &[Stmt],
        else_branch: &[Stmt],
        binding_var: &Option<String>,
        is_statement_modifier: bool,
    ) {
        self.compile_if_construct(
            cond,
            then_branch,
            else_branch,
            binding_var,
            is_statement_modifier,
            crate::compiler::control_if::IfPosition::Value,
        );
    }

    /// Compile a `for` in expression position.
    ///
    /// Identical to the statement form apart from `collect`: the shared
    /// lowering in `control_for.rs` gathers each iteration's value and leaves
    /// the resulting list on the stack.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn compile_do_for_expr(
        &mut self,
        iterable: &Expr,
        param: &Option<String>,
        param_def: &Option<crate::ast::ParamDef>,
        params: &[String],
        params_def: &[crate::ast::ParamDef],
        rw_block: bool,
        explicit_zero_params: bool,
        body: &[Stmt],
        label: &Option<String>,
        is_statement_modifier: bool,
        mode: crate::ast::ForMode,
        uses_block_magic: bool,
    ) {
        // Parser currently lowers labeled `do { ... }` / labeled bare blocks into
        // a dummy single-iteration `for Nil` with a label. Preserve block semantics
        // here so control flow like `LABEL.leave(...)` returns the block value.
        // A real `for Nil -> { ... }` is NOT one of those: its explicit empty
        // signature makes it an ordinary (and immediately failing) loop.
        if param.is_none()
            && params.is_empty()
            && !explicit_zero_params
            && matches!(
                iterable,
                Expr::ArrayLiteral(items)
                    if items.len() == 1
                        && matches!(&items[0], Expr::Literal(lit) if lit.is_nil())
            )
        {
            // Behaviour-preserving: this dummy `for Nil` shape has no producer
            // left in the parser (a labelled block lowers straight to a
            // labelled `Expr::DoBlock`), so keep it off the block path rather
            // than granting it `let` resolution this cannot exercise.
            self.compile_do_block_expr(body, label, crate::ast::DoBlockOrigin::Desugar);
            return;
        }
        self.compile_for_construct(crate::compiler::control_for::ForParts {
            iterable,
            param,
            param_def,
            params,
            params_def,
            body,
            label,
            mode,
            rw_block,
            explicit_zero_params,
            is_statement_modifier,
            uses_block_magic,
            collect: true,
        });
    }

    /// Compile `lazy for` expression: lower to `gather { for @items -> $param { take do { body } } }`.
    /// This defers execution of the body until the resulting Seq is consumed.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn compile_lazy_for_expr(
        &mut self,
        iterable: &Expr,
        param: &Option<String>,
        param_def: &Option<crate::ast::ParamDef>,
        params: &[String],
        params_def: &[crate::ast::ParamDef],
        rw_block: bool,
        explicit_zero_params: bool,
        body: &[Stmt],
        label: &Option<String>,
    ) {
        use crate::ast::Stmt as AStmt;
        // Build `take <last_expr>` body: replace the last expression with `take <expr>`
        // and wrap the body in a for loop inside a gather block.
        let take_body = Self::wrap_loop_body_last_in_take(body);
        // Build inner for loop with the take body
        let inner_for = AStmt::For {
            iterable: iterable.clone(),
            param: param.clone(),
            param_def: Box::new(param_def.clone()),
            params: params.to_vec(),
            params_def: params_def.to_vec(),
            body: take_body,
            label: label.clone(),
            mode: crate::ast::ForMode::Normal,
            rw_block,
            explicit_zero_params,
            // Placeholders were already resolved on the source `lazy for` node;
            // this synthesized loop wraps an ordinary block body.
            is_statement_modifier: false,
            uses_block_magic: false,
        };
        // Marked `.lazy`, so an assignment does not run the body either (S04
        // for.t "Lazy for loop does not execute until asked").
        self.compile_loop_sequence(inner_for, GatherMode::Loop);
        let name_idx = self.code.add_constant(Value::str_from("lazy"));
        self.code.emit(OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        });
    }

    /// Whether `stmt`, the last of a loop body, gives the iteration a value
    /// (any other, a nested loop or a phaser, gives `Nil`).
    // Cost: O(1).
    fn has_loop_value(stmt: &Stmt) -> bool {
        matches!(
            stmt,
            Stmt::If { .. }
                | Stmt::Given { .. }
                | Stmt::Take(..)
                | Stmt::Assign { .. }
                | Stmt::Say(_)
                | Stmt::Put(_)
                | Stmt::Print(_)
                | Stmt::Note(_)
                | Stmt::Block(_)
                | Stmt::Call { .. }
                | Stmt::Label { .. }
                | Stmt::VarDecl { .. }
                | Stmt::SubDecl { .. }
                | Stmt::ClassDecl { .. }
                | Stmt::RoleDecl { .. }
                | Stmt::SubsetDecl { .. }
                | Stmt::EnumDecl { .. }
                | Stmt::DeclCompoundGroup(_)
                | crate::ast::sequence!(_)
        )
    }

    /// Rewrite a loop body so its per-iteration value is `take`n: the last
    /// expression statement becomes `take <expr>`; another statement with a
    /// value is taken through `do` (so a false `if`-modifier yields `Empty`,
    /// which `take` slips away); any other shape appends `take Nil`.
    /// The loop's KEEP/UNDO result capture sees through the trailing `Take`
    /// (see `expand_loop_phasers`). Shared by the `lazy for` lowering and the
    /// `while`/`loop` expression forms.
    ///
    /// A v6.e `last VALUE` / `next VALUE` aimed at this loop is marked
    /// `take_value` too, since a gather-lowered loop collects nothing itself.
    pub(super) fn wrap_loop_body_last_in_take(body: &[Stmt]) -> Vec<Stmt> {
        let mut stmts = Self::take_loop_body_value(body);
        // The value that is taken is held to the block's return type.
        if let Some(spec) = crate::ast::block_return::declared(body)
            && let Some(Stmt::Take(value, kind)) = stmts.pop()
        {
            let value = crate::ast::block_return::checked(spec.to_string(), value);
            stmts.push(Stmt::Take(value, kind));
        }
        stmts
    }

    /// [`Self::wrap_loop_body_last_in_take`] without the block's return type.
    // Cost: O(n), n = size of the body.
    fn take_loop_body_value(body: &[Stmt]) -> Vec<Stmt> {
        use crate::ast::{AssignOp, Expr as AExpr, Stmt as AStmt, TakeKind};
        let mut stmts = body.to_vec();
        crate::ast_visit::VisitMut::visit_stmts_mut(&mut TakeLoopControlValues, &mut stmts);
        // Any `when`/`default` may end the iteration with its value, so the
        // body is taken whole (see `compile_take`). What belongs to the loop's
        // block itself, a phaser or a handler, stays directly in it.
        if Self::body_has_toplevel_when(&stmts) {
            let (mut own, value): (Vec<_>, Vec<_>) = stmts.into_iter().partition(|stmt| {
                matches!(
                    stmt,
                    AStmt::Phaser { .. } | AStmt::Catch(_) | AStmt::Control(_)
                )
            });
            let value = AExpr::DoStmt(Box::new(AStmt::SyntheticBlock(value)));
            own.push(AStmt::Take(value, TakeKind::LoopValue));
            return own;
        }
        let last_idx = stmts.iter().rposition(|s| !s.is_marker());
        if let Some(idx) = last_idx {
            match stmts[idx].clone() {
                AStmt::Expr(expr) => stmts[idx] = AStmt::Take(expr, TakeKind::LoopValue),
                // The value is the variable: an array is one item of the list.
                AStmt::Assign {
                    name,
                    op: AssignOp::Assign | AssignOp::Bind,
                    target_is_sigilless: false,
                    ..
                } if name.starts_with(['@', '%']) => {
                    let variable = crate::ast::temporize::variable_expr(&name);
                    stmts.push(AStmt::Take(variable, TakeKind::LoopValue));
                }
                s if Self::has_loop_value(&s) => {
                    stmts[idx] = AStmt::Take(AExpr::DoStmt(Box::new(s)), TakeKind::LoopValue);
                }
                _ => {
                    stmts.push(AStmt::Take(
                        AExpr::Literal(crate::ast::Literal::NIL),
                        TakeKind::LoopValue,
                    ));
                }
            }
        } else {
            stmts.push(AStmt::Take(
                AExpr::Literal(crate::ast::Literal::NIL),
                TakeKind::LoopValue,
            ));
        }
        stmts
    }

    /// Compile the sequence of a loop used as an expression: a coroutine that
    /// runs `inner`, whose body hands over each iteration's value with
    /// `TakeKind::LoopValue`.
    pub(super) fn compile_loop_sequence(&mut self, inner: Stmt, mode: GatherMode) {
        let body = vec![inner];
        if self.emit_block_placeholder_die(&body) {
            return;
        }
        let body = self.compile_gather_body(&body, true);
        self.code.emit(OpCode::MakeGather(body, mode));
    }

    /// Compile `do while` / `do until` (and parenthesized `(while ...)`)
    /// expression: lower to `gather { while COND { take do { body } } }` so
    /// the result is a lazy Seq pulled on demand, matching raku —
    /// `(while $++ < 2 { 42.say; 43 }).map: *.say` interleaves 42/43, and
    /// the whole loop only runs to completion when the Seq is reified.
    pub(super) fn compile_do_while_expr(
        &mut self,
        cond: &Expr,
        body: &[Stmt],
        label: &Option<String>,
        is_until: bool,
        is_statement_modifier: bool,
    ) {
        let inner = self.taking_while(cond, body, label, is_until);
        // `(EXPR while 1)` tests its condition on every turn.
        let mode = match is_statement_modifier {
            true => GatherMode::Loop,
            false => self.value_loop_mode(Some(cond), body, is_until),
        };
        self.compile_loop_sequence(inner, mode);
    }

    /// How the values of a loop without a step are handed out: lazily when its
    /// condition is a literal or a constant that always runs the body, which
    /// does not take it. A loop without a condition is not lazy, nor one whose
    /// condition is an operator, even one computed here (`while 1 + 0`). The
    /// condition of an `until` arrives negated: what it negates counts.
    // Cost: O(c + n), c = size of the condition, n = size of the body.
    fn value_loop_mode(&self, cond: Option<&Expr>, body: &[Stmt], is_until: bool) -> GatherMode {
        let written = |cond: &&Expr| {
            let cond = match cond.peel_parens() {
                Expr::Unary { expr, .. } if is_until => expr.peel_parens(),
                cond => cond,
            };
            matches!(cond, Expr::Literal(_) | Expr::BareWord(_))
        };
        let endless = cond
            .filter(written)
            .and_then(|cond| self.const_condition(cond))
            == Some(true);
        if endless
            && !Self::inlined_body_binds_supplied_value(body)
            && !self.block_takes_own_args(body)
        {
            GatherMode::EndlessLoop
        } else {
            GatherMode::Loop
        }
    }

    /// [`Self::compile_do_while_expr`] and [`Self::compile_do_loop_expr`] for a
    /// loop whose parameter and block `decls` declare around it.
    // Cost: O(n), n = size of the loop.
    pub(super) fn compile_do_pointy_while_expr(&mut self, decls: &[Stmt], stmt: &Stmt) {
        let mut inner = stmt.clone();
        match &mut inner {
            Stmt::While {
                cond,
                body,
                label,
                is_until,
                ..
            } => inner = self.taking_while(cond, body, label, *is_until),
            Stmt::Loop {
                cond,
                body,
                is_bare_term,
                ..
            } => {
                *cond = cond.as_ref().map(|cond| self.value_loop_condition(cond));
                *body = Self::wrap_loop_body_last_in_take(body);
                *is_bare_term = false;
            }
            _ => {}
        }
        let mut stmts = decls.to_vec();
        stmts.push(inner);
        self.compile_loop_sequence(Stmt::Block(stmts), GatherMode::Loop);
    }

    /// The `while` whose body hands over its value with `take`.
    // Cost: O(n), n = size of the loop.
    fn taking_while(
        &self,
        cond: &Expr,
        body: &[Stmt],
        label: &Option<String>,
        is_until: bool,
    ) -> Stmt {
        Stmt::While {
            cond: self.value_loop_condition(cond),
            body: Self::wrap_loop_body_last_in_take(body),
            label: label.clone(),
            is_statement_modifier: false,
            is_until,
            is_bare_term: false,
        }
    }

    /// Compile `do loop (...) { ... }` / `(loop { ... })` expression: lower to
    /// `gather { loop (...) { take do { body } } }` — a lazy Seq, so an
    /// infinite `(loop { 42.say })[2]` pulls exactly three iterations.
    /// The C-style init runs inside the gather, deferred until first pull.
    /// `repeat { ... } while ...` is the same with the test after the body.
    pub(super) fn compile_do_loop_expr(&mut self, stmt: &Stmt) {
        let mut inner = stmt.clone();
        let mut mode = GatherMode::Loop;
        if let Stmt::Loop {
            cond,
            step,
            body,
            repeat,
            init,
            is_bare_term,
            ..
        } = &mut inner
        {
            // The parameter of a `repeat` is declared by its `init`.
            if step.is_none() && !(*repeat && init.is_some()) {
                mode = self.value_loop_mode(cond.as_ref(), body, false);
            }
            *cond = cond.as_ref().map(|cond| self.value_loop_condition(cond));
            *body = Self::wrap_loop_body_last_in_take(body);
            *is_bare_term = false;
        }
        self.compile_loop_sequence(inner, mode);
    }

    /// A gather body is sunk, so a top-level `EXPR xx N` (N possibly `*`, held
    /// in a variable) runs EXPR N times, suspending at each `take` inside it.
    /// The native `xx` adaptor calls EXPR from Rust, which cannot suspend the
    /// gather coroutine; the same sink is a plain `for ^N { EXPR }` here, which
    /// the VM can.
    pub(super) fn lower_sunk_list_repeat(body: &[Stmt]) -> Vec<Stmt> {
        use crate::token_kind::TokenKind;
        body.iter()
            .map(|stmt| match stmt {
                // Only a count that is cheap and side-effect free to name twice (a
                // `*`, a number, a variable): the count is tested for `Whatever`
                // and then used. Any other count keeps the native repeat.
                Stmt::Expr(Expr::Binary {
                    left,
                    op: TokenKind::Ident(name),
                    right,
                    ..
                }) if name == "xx"
                    && matches!(
                        right.peel_parens(),
                        Expr::Whatever | Expr::Literal(_) | Expr::Var(_)
                    ) =>
                {
                    let range = |end: Expr, op: TokenKind| {
                        Expr::Grouped(Box::new(Expr::Binary {
                            left: Box::new(Expr::Literal(crate::ast::Literal::int(0))),
                            op,
                            right: Box::new(end),
                            form: crate::ast::BinaryForm::Infix,
                        }))
                    };
                    // `* xx` and a variable holding `*` repeat without end; `^N`
                    // would numify the Whatever.
                    let iterable = if matches!(right.peel_parens(), Expr::Whatever) {
                        range(Expr::Whatever, TokenKind::DotDot)
                    } else if matches!(right.peel_parens(), Expr::Literal(_)) {
                        range((**right).clone(), TokenKind::DotDotCaret)
                    } else {
                        Expr::Ternary {
                            cond: Box::new(Expr::Grouped(Box::new(Expr::Binary {
                                left: right.clone(),
                                op: TokenKind::SmartMatch,
                                right: Box::new(Expr::BareWord("Whatever".to_string())),
                                form: crate::ast::BinaryForm::Infix,
                            }))),
                            then_expr: Box::new(range(Expr::Whatever, TokenKind::DotDot)),
                            else_expr: Box::new(range((**right).clone(), TokenKind::DotDotCaret)),
                        }
                    };
                    Stmt::For {
                        iterable,
                        param: None,
                        param_def: Box::new(None),
                        params: Vec::new(),
                        params_def: Vec::new(),
                        body: vec![Stmt::Expr((**left).clone())],
                        label: None,
                        mode: crate::ast::ForMode::Normal,
                        rw_block: false,
                        explicit_zero_params: false,
                        is_statement_modifier: false,
                        uses_block_magic: false,
                    }
                }
                other => other.clone(),
            })
            .collect()
    }

    // ast-walkers: allow -- a shape gate over the nesting of `if` branches only
    pub(super) fn do_if_branch_supported(stmts: &[Stmt]) -> bool {
        // A phaser branch compiles as a value-pushing phaser block scope
        // (`compile_if_branch`, #20847), a CATCH/CONTROL beside them included.
        if Self::has_phasers(stmts) && !Self::has_inline_scope_phasers(stmts) {
            return false;
        }
        // A `given` anywhere in the branch is compiled as a statement by
        // `compile_block_inline` (sunk unless final, where it leaves the
        // block value), so it needs no exclusion here (DSL::Shared, #20754).
        for stmt in stmts {
            match stmt {
                Stmt::If {
                    then_branch,
                    else_branch,
                    ..
                } if !Self::do_if_branch_supported(then_branch)
                    || !Self::do_if_branch_supported(else_branch) =>
                {
                    return false;
                }
                _ => {}
            }
        }
        true
    }
}

/// Marks every valued `last` / `next` that ends an iteration of the loop whose
/// body it walks as `take_value` (see [`Expr::ControlFlow`]). It does not
/// descend into a nested loop, whose own iteration such a node ends, nor into
/// a closure, routine or `gather`, which run in a scope of their own.
struct TakeLoopControlValues;

impl crate::ast_visit::VisitMut for TakeLoopControlValues {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if matches!(
            stmt,
            Stmt::For { .. }
                | Stmt::While { .. }
                | Stmt::Loop { .. }
                | Stmt::SubDecl { .. }
                | Stmt::MethodDecl { .. }
        ) {
            return;
        }
        crate::ast_visit::walk_stmt_mut(self, stmt);
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if matches!(
            expr,
            Expr::AnonSub { .. }
                | Expr::AnonSubParams { .. }
                | Expr::Lambda { .. }
                | Expr::WhateverCurry(..)
                | Expr::Gather(_)
        ) {
            return;
        }
        if let Expr::ControlFlow {
            label: None,
            value: Some(_),
            take_value,
            ..
        } = expr
        {
            *take_value = true;
        }
        crate::ast_visit::walk_expr_mut(self, expr);
    }
}
