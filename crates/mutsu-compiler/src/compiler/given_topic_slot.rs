//! Whether a `given` / `with` body reads its `$_` only through the compiler's
//! own slot (ADR-19613 D2).
//!
//! A topicalizer's `$_` used to live only in the frame's `Env`: the `Given`
//! op inserted it by name, every `$_` read probed the env by name, and the
//! exit restored the outer binding. In a light call frame that insert is what
//! allocates the env overlay. A body is *slot-closed* when nothing in it can
//! read `$_` by name, so the compiler can give the topic a local slot of its
//! own and the VM can skip the env insert, the save/restore and the by-name
//! writeback.
//!
//! The proof is an allow-list, as `for_topic_alias.rs`'s is. Every statement
//! and expression must be one of the forms below; anything else keeps the env
//! path. The forms are the ones whose `$_` reads compile to the slot and which
//! cannot rebind or reach `$_` by name:
//!
//! - literals, variable reads (not a pseudo-package or qualified name), string
//!   interpolation, grouping, ternaries, subscripts and element stores;
//! - operators other than the ones that topicalize or match against `$_`
//!   (`~~`, `!~~`, `andthen`, `orelse`, `notandthen`) and metaoperators;
//! - a match against a bare type name (`$_ ~~ Int:D`), whose right side reads
//!   no topic;
//! - method calls, code-object calls (`.&g`, `$code($x)`) and named calls
//!   with at least one argument, other than `EVAL` and the routines that act on the enclosing topicalizer
//!   (`succeed`, `proceed`, `callframe`). A callee cannot see the caller's
//!   `$_`: it is not dynamic (`CALLER::<$_>` dies in rakudo);
//! - `say` / `put` / `print` / `note`, `die`, `return`, `take`, `if` /
//!   `unless` without a pointy binding, `next` / `last`, a plain `my $x`;
//! - a nested `given` / `with`, which binds its own slot (its body is held to
//!   the same rules).
//!
//! A write to `$_` itself (`$_ = ...`, `.=`, `++`, `:=`) is refused, and so is
//! a write to its element (`.<a>++`, `.<a><b> = 1`), which finds the container
//! by name. A bare
//! `$_` positional argument of a named call while the topic is read-only
//! passes the slot's content as it stands (`Compiler::readonly_topic_slot`):
//! the source's cell when the topic aliases one, else the value, which an `is
//! rw` parameter refuses without the env name's read-only mark. As a named or
//! a method argument it is still refused.

use crate::ast::{AssignOp, CallArg, Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::token_kind::TokenKind;

/// Whether `body` (a `given`/`with` body) can read its topic from a slot alone.
// Cost: O(n), n = AST nodes of the body.
pub fn topic_slot_closed(body: &[Stmt], topic_readonly: bool) -> bool {
    scan_body(body, topic_readonly, false, false)
}

/// `given EXPR -> $_ { BODY }` as a `given` over the value of `topic`, when the
/// body can read its `$_` from a slot alone: the read-only parameter then needs
/// neither a bind nor an env entry. `None` for any other `given`.
// Cost: O(n), n = AST nodes of the body.
pub(super) fn plain_pointy_topic_in_slot(topic: &Expr, body: &[Stmt]) -> Option<Stmt> {
    let (head, own) = body.split_first()?;
    let applies = !own.is_empty()
        && crate::ast::var_marks::binds_plain_pointy_topic(head)
        && topic_slot_closed(own, true);
    applies.then(|| Stmt::Given {
        topic: Expr::Itemize(Box::new(topic.clone())),
        body: own.to_vec(),
        is_statement_modifier: false,
        with_kind: None,
    })
}

/// Whether `body` holds to the same rules and names no `$_` at all, so a
/// topicalizer around it has nothing to bind.
// Cost: O(n), n = AST nodes of the body.
pub(super) fn topic_unused(body: &[Stmt]) -> bool {
    scan_body(body, true, true, false)
}

// Cost: O(n), n = AST nodes of the body.
fn scan_body(body: &[Stmt], topic_readonly: bool, unused: bool, element: bool) -> bool {
    let mut scan = SlotScan {
        ok: true,
        topic_readonly,
        unused,
        element,
    };
    for stmt in body {
        scan.visit_stmt(stmt);
        if !scan.ok {
            return false;
        }
    }
    true
}

struct SlotScan {
    ok: bool,
    topic_readonly: bool,
    /// The body may not name `$_` (`topic_unused`).
    unused: bool,
    /// The topic is an element written back by name: no argument may be the
    /// bare topic, which would write to the slot alone.
    element: bool,
}

impl SlotScan {
    /// A read-only topic may be a bare positional argument of a named call
    /// (compiled to the slot's content), but not a method or named argument.
    fn method_args_ok(&self, args: &[Expr]) -> bool {
        !(self.topic_readonly || self.element) || !args.iter().any(is_topic)
    }

    fn named_args_ok(&self, args: &[Expr]) -> bool {
        if self.element && args.iter().any(is_topic) {
            return false;
        }
        !(self.topic_readonly || self.element)
            || !args.iter().any(|a| match a {
                Expr::Binary {
                    op: TokenKind::FatArrow,
                    right,
                    ..
                } => is_topic(right),
                Expr::Unary {
                    op: TokenKind::Pipe,
                    expr,
                    ..
                } => is_topic(expr),
                _ => false,
            })
    }

    fn stmt_named_args_ok(&self, args: &[CallArg]) -> bool {
        !(self.topic_readonly || self.element)
            || !args.iter().any(|a| match a {
                CallArg::Positional(e) => self.element && is_topic(e),
                CallArg::Named { value, .. } => value.as_ref().is_some_and(is_topic),
                CallArg::Slip(e) => is_topic(e),
                _ => false,
            })
    }
}

fn is_match_state(name: &str) -> bool {
    name != "!" && crate::symbol::is_routine_scoped_implicit_var(name)
}

// Cost: O(1).
fn is_topic(expr: &Expr) -> bool {
    matches!(expr, Expr::Var(name) if name == "_")
}

/// Whether `expr` is `$_` or an element of it, at any depth. A write to one
/// finds its container by name (`PostIncrementIndex`).
// Cost: O(d), d = nesting depth of the subscripts and parentheses.
fn roots_at_topic(expr: &Expr) -> bool {
    let mut expr = expr.peel_parens();
    while let Expr::Index { target, .. } | Expr::MultiDimIndex { target, .. } = expr {
        expr = target.peel_parens();
    }
    is_topic(expr)
}

/// A bare word spelled as a type name is (`Int`, `Callable:D`).
fn is_type_word(name: &str) -> bool {
    name.starts_with(|c: char| c.is_uppercase())
}

/// A variable name a slot-closed body may read: not a pseudo-package
/// (`CALLER::`, `OUTER::`), not qualified, not a compile-time `?` variable
/// such as `&?BLOCK`.
fn plain_name(name: &str) -> bool {
    !name.contains("::") && !name.starts_with('?') && !name.contains("?BLOCK")
}

/// Calls that act on the enclosing topicalizer or compile code at run time.
fn refused_call(name: &str) -> bool {
    matches!(
        name,
        "EVAL" | "EVALFILE" | "succeed" | "proceed" | "callframe" | "callsame" | "nextsame"
    )
}

fn refused_binary(op: &TokenKind) -> bool {
    matches!(
        op,
        TokenKind::SmartMatch
            | TokenKind::BangTilde
            | TokenKind::AndThen
            | TokenKind::OrElse
            | TokenKind::NotAndThen
    )
}

impl<'ast> Visit<'ast> for SlotScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.ok {
            return;
        }
        let allowed = match stmt {
            Stmt::SetLine(..)
            | Stmt::Expr(_)
            | Stmt::Say(_)
            | Stmt::Put(_)
            | Stmt::Print(_)
            | Stmt::Note(_)
            | Stmt::Die(_)
            | Stmt::Return(_)
            | Stmt::Take(..)
            | Stmt::Next(_)
            | Stmt::Last(_)
            | crate::ast::sequence!(_)
            // A bare block runs at once, and its `$_` is the enclosing one
            // (`"{.uc}"` interpolates through `DoStmt(Block)`).
            | Stmt::Block(_) => true,
            Stmt::Call { name, args, .. } => {
                !args.is_empty() && !refused_call(name.as_str()) && self.stmt_named_args_ok(args)
            }
            Stmt::If {
                binding_var: None, ..
            } => true,
            Stmt::Given { .. } => true,
            Stmt::Assign {
                name,
                op: AssignOp::Assign,
                target_is_sigilless: false,
                ..
            } => name != "_" && plain_name(name),
            Stmt::VarDecl {
                name,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                constant: None,
                bind: None,
                custom_traits,
                ..
            } => {
                name != "_"
                    && plain_name(name)
                    && custom_traits.is_empty()
                    // A compiler-synthesized declaration (`__subsig__` of a
                    // destructuring pointy) feeds a by-name bind; a `with`
                    // temp is an ordinary local.
                    && (!name.starts_with("__") || crate::with_desugar::is_tmp_name(name))
            }
            _ => false,
        };
        if allowed {
            walk_stmt(self, stmt);
        } else {
            self.ok = false;
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.ok {
            return;
        }
        let allowed = match expr {
            Expr::Var(_) if self.unused && is_topic(expr) => false,
            // In 6.e the `$/` of a block starts as its topic.
            Expr::Var(name) if self.unused && is_match_state(name) => false,
            Expr::CaptureVar(..) if self.unused => false,
            // A lower-case word may call a routine that acts on `$_`.
            Expr::BareWord(name) if self.unused && !is_type_word(name) => name == "self",
            Expr::Binary {
                op: TokenKind::SmartMatch | TokenKind::BangTilde,
                right,
                ..
            } => matches!(&**right, Expr::BareWord(name) if is_type_word(name)),
            Expr::Literal(_)
            | Expr::Grouped(_)
            | Expr::StringInterpolation(_)
            | Expr::Ternary { .. }
            | Expr::ChainedCompare { .. }
            | Expr::ArrayLiteral(..)
            | Expr::Index { .. }
            | Expr::Exists { .. }
            | Expr::Itemize(..)
            | Expr::Eager(..)
            | Expr::CaptureVar(..)
            | Expr::DoStmt(_) => true,
            // A type name, or a call of a routine with no arguments.
            Expr::BareWord(name) => !refused_call(name),
            Expr::Var(name) | Expr::ArrayVar(name) | Expr::HashVar(name) | Expr::CodeVar(name) => {
                plain_name(name)
            }
            Expr::IndexAssign { target, .. } => !roots_at_topic(target),
            Expr::Binary { op, .. } => !refused_binary(op),
            Expr::Unary { op, expr, .. } | Expr::PostfixOp { op, expr } => {
                !(matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus) && roots_at_topic(expr))
            }
            Expr::AssignExpr { name, is_bind, .. } => !*is_bind && name != "_" && plain_name(name),
            Expr::CompoundAssign { target, .. } => !roots_at_topic(target),
            // `.EVAL` runs code that reads `$_` by name (a RakuAST
            // `TopicCall`, a string).
            // `given Any { .push(5) }` is refused by the by-name topic's
            // read-only mark, which a slot has none of.
            Expr::MethodCall {
                name, args, target, ..
            } => {
                !refused_call(name.as_str())
                    && self.method_args_ok(args)
                    && !(self.topic_readonly
                        && is_topic(target)
                        && crate::compile_shared::writes_undefined_receiver_binding(name.as_str()))
            }
            Expr::Call { name, args, .. } | Expr::UserRoutineCall { name, args, .. } => {
                !args.is_empty() && !refused_call(name.as_str()) && self.named_args_ok(args)
            }
            // A code-object call (`.&g`, `$x.&g`, `&g($x)`, `$code($x)`): the
            // callee is reached through its target expression, which the walk
            // below holds to the same rules (a plain `&name`/`$name` read).
            // Like a method call, a read-only topic is no argument of it.
            Expr::CallOn { args, .. } => {
                !args.is_empty() && self.method_args_ok(args) && self.named_args_ok(args)
            }
            _ => false,
        };
        if allowed {
            walk_expr(self, expr);
        } else {
            self.ok = false;
        }
    }
}

impl super::Compiler {
    /// Point `$_` at a fresh slot for a slot-closed topicalizer body, or, for
    /// a body that keeps the env-held topic, hide an enclosing topicalizer's
    /// slot so the body's `$_` reads go by name (ADR-19613). Returns what
    /// [`Self::leave_topic_slot_scope`] restores.
    // Cost: O(1).
    pub(super) fn enter_topic_slot_scope(
        &mut self,
        topic_slot: Option<u32>,
        topic_readonly: bool,
        value_topic: bool,
    ) -> TopicSlotScope {
        let saved = self.local_map.get("_").copied();
        let saved_readonly = self.readonly_topic_slot;
        let saved_env = (
            std::mem::replace(
                &mut self.readonly_env_topic,
                topic_slot.is_none() && value_topic,
            ),
            self.bare_for_topic.take(),
        );
        match topic_slot {
            Some(slot) => {
                self.local_map.insert("_".to_string(), slot);
                self.readonly_topic_slot = topic_readonly.then_some(slot);
            }
            None => {
                // A slot-closed `given` or implicit-topic `for` (the two
                // topicalizers that map `$_` to a hidden slot of their own).
                let hides = saved.is_some_and(|s| {
                    self.code
                        .locals
                        .get(s as usize)
                        .is_some_and(|name| crate::symbol::is_topic_slot_name(name))
                });
                if !hides {
                    // Nothing to hide: leave `local_map` as the body's own
                    // declarations make it (a `-> $_ is copy` keeps its slot).
                    return TopicSlotScope(None, saved_readonly, saved_env);
                }
                self.local_map.remove("_");
            }
        }
        TopicSlotScope(Some(saved), saved_readonly, saved_env)
    }

    /// Undo [`Self::enter_topic_slot_scope`].
    // Cost: O(1).
    pub(super) fn leave_topic_slot_scope(&mut self, scope: TopicSlotScope) {
        self.readonly_topic_slot = scope.1;
        (self.readonly_env_topic, self.bare_for_topic) = scope.2;
        match scope.0 {
            None => {}
            Some(Some(slot)) => {
                self.local_map.insert("_".to_string(), slot);
            }
            Some(None) => {
                self.local_map.remove("_");
            }
        }
    }

    /// The name of the hidden slot that holds `$_` here, when `name` is `_`
    /// and the innermost topicalizer gave it one.
    // Cost: O(1).
    pub(super) fn topic_slot_name(&self, name: &str) -> Option<&str> {
        let slot = *self.local_map.get(name).filter(|_| name == "_")?;
        let local = self.code.locals.get(slot as usize)?;
        crate::symbol::is_topic_slot_name(local).then_some(local.as_str())
    }

    /// The fresh `$_` slot of a slot-closed topicalizer body, or `None` when
    /// `body` keeps the env-held topic.
    /// `element_topic`: the topic is a container's element.
    // Cost: O(n), n = AST nodes of the body.
    pub(super) fn alloc_topic_slot(
        &mut self,
        body: &[Stmt],
        topic_readonly: bool,
        element_topic: bool,
    ) -> Option<u32> {
        scan_body(body, topic_readonly, false, element_topic)
            .then(|| self.alloc_fresh_local(crate::symbol::wk::given_topic().as_str()))
    }
}

/// The `$_` mapping an enclosing scope had, restored on leaving a body
/// (`None` when entering the body changed nothing), and the enclosing
/// `Compiler::readonly_topic_slot`, `Compiler::readonly_env_topic` and
/// `Compiler::bare_for_topic`.
pub(super) struct TopicSlotScope(
    Option<Option<u32>>,
    Option<u32>,
    (bool, Option<Option<u32>>),
);

#[cfg(test)]
mod tests {
    use crate::compiler::Compiler;
    use crate::opcode::OpCode;

    #[test]
    fn when_free_slot_body_uses_inline_ops() {
        let src = "sub f($x) { given $x { $_ + 1 } }; sub g($x) { given $x { when Int { 1 }; 2 } }";
        let (stmts, _) = crate::parse_dispatch::parse_source(src).expect("source parses");
        let (code, fns) = Compiler::new().compile(&stmts);
        let function = |name: &str| {
            let plan = code
                .sub_decl_plans
                .iter()
                .find(|plan| plan.name.as_str() == name)
                .expect("sub declaration");
            fns.get(&plan.compiled_routine_keys[0])
                .expect("sub compiled")
        };
        let f = function("f");
        assert!(
            f.code
                .ops
                .iter()
                .any(|op| matches!(op, OpCode::GivenEnter { .. }))
        );
        assert!(f.code.ops.iter().any(|op| matches!(op, OpCode::GivenLeave)));
        let g = function("g");
        assert!(
            g.code
                .ops
                .iter()
                .any(|op| matches!(op, OpCode::Given { .. }))
        );
    }

    /// A `with` condition temp and a slot-closed topicalizer's topic slot are
    /// fresh locals: a call opens them empty instead of looking each one up
    /// in the caller's env by name (#8673).
    #[test]
    fn with_temp_and_topic_slots_are_fresh() {
        let src = "sub j(\\obj) {\n    with obj {\n        if $_ > 1 { j($_ - 1) }\n        \
                   given $_ * 2 { say $_ }\n    }\n}\nj(3);\n";
        let (stmts, _) = crate::parse_dispatch::parse_source(src).expect("source parses");
        let (_, fns) = Compiler::new().compile(&stmts);
        let cf = fns
            .values()
            .find(|cf| cf.code.locals.iter().any(|l| l.starts_with("__with_tmp_")))
            .expect("`j` declares a with temp");
        let temps: Vec<(String, bool)> = cf
            .code
            .locals
            .iter()
            .enumerate()
            .filter(|(_, name)| {
                name.starts_with("__with_tmp_") || crate::symbol::is_topic_slot_name(name)
            })
            .map(|(i, name)| (name.clone(), cf.code.is_fresh_local(i)))
            .collect();
        assert!(
            temps
                .iter()
                .any(|(n, _)| crate::symbol::is_topic_slot_name(n)),
            "the bodies are slot-closed: {temps:?}"
        );
        assert!(
            temps.iter().all(|(_, fresh)| *fresh),
            "every temp is fresh: {temps:?}"
        );
    }
}
