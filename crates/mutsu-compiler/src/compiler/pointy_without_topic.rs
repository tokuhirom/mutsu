//! `given EXPR -> $x { ... }` (and the `with`/`without` forms) for a plain
//! read-only `$x`.
//!
//! Such a block has no `$_` of its own: `$_` in it is the enclosing topic
//! (#24094). So it needs no topicalizer, only the declaration of `$x` ahead of
//! its statements, as `if EXPR -> $x` makes it. That leaves out the `Given` op's save and restore of the topic state, and the env
//! insert that goes with it (#19613).
//!
//! A block with a `when`, `default`, `succeed` or `proceed` of its own keeps
//! the `Given` op, which is where they end.

use crate::ast::{CallArg, Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::opcode::OpCode;

/// The name of the parameter when `body` starts with the declaration
/// `pointy_topic_bind` makes for an untyped `-> $x`, and has a statement after
/// it.
// Cost: O(1).
fn plain_parameter(body: &[Stmt]) -> Option<&str> {
    let (Stmt::BindGroup(group), true) = (body.first()?, body.len() > 1) else {
        return None;
    };
    let [
        Stmt::VarDecl {
            name,
            expr: Expr::Itemize(value),
            type_constraint: None,
            where_constraint: None,
            marks,
            ..
        },
        Stmt::MarkReadonly(..),
    ] = group.as_slice()
    else {
        return None;
    };
    (marks.pointy_readonly
        && marks.restore_pointy_given_topic
        && matches!(**value, Expr::GivenPointyTopic)
        && name != "_"
        && name.starts_with(|c: char| c.is_alphabetic() || c == '_'))
    .then_some(name.as_str())
}

/// Whether anything in a block ends or resumes the enclosing topicalizer, or
/// stores through its parameter `param`: an undefined read-only `$x` refuses
/// `$x.push(3)` and `$x[0] = 3` by its read-only mark.
struct ClauseScan<'a> {
    param: &'a str,
    found: bool,
}

/// Whether `expr` is the scalar `param`, or an element or a method's answer
/// reached through it.
// Cost: O(d), d = the depth of the chain.
fn roots_at(expr: &Expr, param: &str) -> bool {
    let mut expr = expr.peel_parens();
    while let Expr::Index { target, .. }
    | Expr::MultiDimIndex { target, .. }
    | Expr::MethodCall { target, .. } = expr
    {
        expr = target.peel_parens();
    }
    matches!(expr, Expr::Var(name) if name == param)
}

/// Whether a call of `name` may store through its argument `arg` when `param`
/// is undefined: an element taken as a container, or `push $x, 3`.
// Cost: O(d), as `roots_at`.
fn argument_stores(name: &str, arg: &Expr, param: &str) -> bool {
    match arg {
        Expr::Var(var) => {
            var == param && crate::compile_shared::writes_undefined_receiver_binding(name)
        }
        Expr::Index { .. } | Expr::MultiDimIndex { .. } => roots_at(arg, param),
        _ => false,
    }
}

fn acts_on_topicalizer(name: &str) -> bool {
    matches!(name, "succeed" | "proceed")
}

impl<'ast> Visit<'ast> for ClauseScan<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        self.found |= match stmt {
            Stmt::When { .. } | Stmt::Default(_) | Stmt::Proceed | Stmt::Succeed => true,
            Stmt::Call { name, args, .. } => {
                acts_on_topicalizer(name.as_str())
                    || args.iter().any(|arg| {
                        matches!(arg, CallArg::Positional(arg)
                            if argument_stores(name.as_str(), arg, self.param))
                    })
            }
            _ => false,
        };
        if !self.found {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.found |= match expr {
            Expr::BareWord(name) => acts_on_topicalizer(name),
            Expr::Call { name, args, .. } | Expr::UserRoutineCall { name, args, .. } => {
                acts_on_topicalizer(name.as_str())
                    || args
                        .iter()
                        .any(|arg| argument_stores(name.as_str(), arg, self.param))
            }
            Expr::CallOn { args, .. } => {
                args.iter().any(|arg| argument_stores("", arg, self.param))
            }
            Expr::MethodCall {
                target, name, args, ..
            } => {
                crate::compile_shared::writes_undefined_receiver_binding(name.as_str())
                    && roots_at(target, self.param)
                    || args.iter().any(|arg| argument_stores("", arg, self.param))
            }
            Expr::IndexAssign { target, .. } | Expr::CompoundAssign { target, .. } => {
                roots_at(target, self.param)
            }
            Expr::PostfixOp { expr, .. } | Expr::Unary { expr, .. } => {
                matches!(&**expr, Expr::Index { .. } | Expr::MultiDimIndex { .. })
                    && roots_at(expr, self.param)
            }
            _ => false,
        };
        if !self.found {
            walk_expr(self, expr);
        }
    }
}

// Cost: O(n), n = AST nodes of the body.
fn needs_topicalizer(body: &[Stmt], param: &str) -> bool {
    let mut scan = ClauseScan {
        param,
        found: false,
    };
    for stmt in body {
        scan.visit_stmt(stmt);
    }
    scan.found
}

impl super::Compiler {
    /// Compile the block of a `given` with a plain `-> $x`, leaving the block's
    /// value on the stack as every `given` does. `false`, with nothing emitted,
    /// when the block is another one or needs the topicalizer.
    /// `element_tagged`: as in `compile_topicless_with_block`.
    // Cost: O(n), n = AST nodes of the topic and the body.
    pub(super) fn compile_pointy_block_without_topic(
        &mut self,
        topic: &Expr,
        body: &[Stmt],
        element_tagged: bool,
    ) -> bool {
        let Some(param) = plain_parameter(body) else {
            return false;
        };
        // A declaration from a literal `Nil` is one with no initializer, whose
        // variable is `Any`; the parameter is `Nil`.
        let nil = matches!(topic.peel_parens(), Expr::Literal(value) if value.is_nil());
        // An assignment to the parameter has to be refused.
        if nil
            || crate::ast::scalar_writes::writes_scalar(&body[1..], param)
            || needs_topicalizer(&body[1..], param)
            || self.given_binds_args
            || Self::inlined_body_binds_supplied_value(body)
            || Self::has_let_deep(body)
            || Self::given_body_needs_phaser_scope(body)
            || Self::has_catch_or_control(body)
            || super::body_scans::declares_dynamic_local(body)
        {
            return false;
        }
        // The declaration an `if EXPR -> $x` makes, without its test.
        let param_scope = self.open_if_param_scope(param);
        self.compile_if_binding_decl(param, topic);
        if element_tagged {
            self.code.emit(OpCode::ClearElementSource);
        }
        let own = &body[1..];
        let block_local = self.branch_takes_names_back(own).then(|| {
            self.code.emit(OpCode::BlockLocalScope {
                body_end: 0,
                succeed_boundary: false,
            })
        });
        let state_reset = self.emit_branch_state_reset(own, false);
        self.compile_block_inline(own);
        self.patch_nested_block_state_reset(state_reset);
        if let Some(idx) = block_local {
            self.code.patch_block_local_body_end(idx);
        }
        self.close_if_param_scope(param_scope);
        true
    }
}
