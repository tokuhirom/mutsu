//! Whether a `for` body can tell an aliased `$_` from a copy of the element (#14495).
//!
//! `for @a { ... }` binds `$_` to the element's own container (ADR-0045), which
//! mutsu implements by promoting every element to a `ContainerRef` cell: an
//! allocation, a GC object and a later drop per element. Rakudo pays none of it
//! because array slots are `Scalar`s to begin with. The alias is observable
//! only through the topic itself or through another path to the element, so a
//! body that provably does neither can bind the plain value and skip the
//! promotion.
//!
//! The proof is an allow-list: every statement and expression of the body must
//! be one of the forms below, otherwise the loop keeps its alias. The forms are
//! the ones that cannot write `$_`, bind or capture it, call user code, or
//! reach the source array by another name:
//!
//! - scalar reads (including `$_`), literals, string interpolation;
//! - the arithmetic, comparison, string and boolean operators;
//! - plain `=` / compound assignment to, and `++`/`--` of, a scalar other than
//!   `$_`, and `my $x = ...` of an untyped, non-`state` scalar;
//! - `say` / `put` / `print` / `note`, `if` / `unless` / ternary, `next` / `last`;
//! - an associative store into a `%` variable, `%h{$k} = $v`: a hash element
//!   is never an array element, so the store cannot reach the source array,
//!   and the stored value is a copy of what the operands evaluate to.
//! - a read of a `%` variable's element, `%h{$k}`, and `++`/`--` of one
//!   (`%h{$w}++`), for the same reason;
//! - a test for one, `%h{$k}:exists`, which answers a Bool.
//!
//! Accepted limits, all of which need the loop to mutate the very array it
//! iterates and to read `$_` afterwards in the same iteration: an operator
//! overloaded by user code, a tied (`Proxy`) scalar, a `.gist`/`.Str` that
//! mutates the source, a scalar bound to one of the source's elements, and a
//! `%` variable bound to a user class whose `ASSIGN-KEY` or `EXISTS-KEY`
//! mutates the source.

use crate::ast::{AssignOp, DeleteAdverb, ExistsAdverb, Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::token_kind::TokenKind;

/// Whether `body` (the statements of a `for` block) cannot observe whether its
/// implicit topic is the element's container or a copy of its value.
// Cost: O(n), n = AST nodes of the body.
pub fn topic_alias_unobservable(body: &[Stmt]) -> bool {
    let mut scan = AliasScan {
        ok: true,
        index_target: std::ptr::null(),
        element_stores: false,
        calls_for: None,
        named_args: Vec::new(),
        tail: std::ptr::null(),
        list_items: false,
        topic_args: false,
        state_decls: false,
    };
    for stmt in body {
        scan.visit_stmt(stmt);
        if !scan.ok {
            return false;
        }
    }
    true
}

/// Whether `body`, a block called with one argument, cannot observe whether its
/// implicit topic is that argument's container or a copy of its value, but for
/// what the methods it calls do: the allow-list above plus the method calls a
/// named loop parameter admits, and no call of a routine. Whoever runs the
/// body has to rule out a method that binds its invocant raw, and a read of
/// the topic after a method that may have written the argument's variable.
// Cost: O(n), n = AST nodes of the body.
pub fn topic_methods_unobservable(body: &[Stmt]) -> bool {
    methods_unobservable(body, false)
}

/// [`topic_methods_unobservable`], but the topic may also be an element of a
/// list literal (`($_, 1)`), which holds its container: whoever runs the body
/// has to hand that over.
// Cost: O(n), n = AST nodes of the body.
pub fn topic_lists_unobservable(body: &[Stmt]) -> bool {
    methods_unobservable(body, true)
}

/// [`topic_methods_unobservable`], but the body may also call routines, and
/// hand the bare topic to a call as a positional argument (`g($_)`,
/// `@a.push($_)`): whoever runs the body has to rule out a callee that binds
/// the argument's variable, and a read of the topic after a call that may have
/// written it.
// Cost: O(n), n = AST nodes of the body.
pub fn topic_calls_unobservable(body: &[Stmt]) -> bool {
    let mut scan = AliasScan {
        ok: true,
        index_target: std::ptr::null(),
        element_stores: false,
        calls_for: Some("_"),
        named_args: Vec::new(),
        tail: std::ptr::null(),
        list_items: false,
        topic_args: true,
        state_decls: true,
    };
    for stmt in body {
        scan.visit_stmt(stmt);
        if !scan.ok {
            return false;
        }
    }
    true
}

// Cost: O(n), n = AST nodes of the body.
fn methods_unobservable(body: &[Stmt], list_items: bool) -> bool {
    struct Calls(bool);
    impl<'ast> Visit<'ast> for Calls {
        fn visit_expr(&mut self, expr: &'ast Expr) {
            self.0 |= matches!(expr, Expr::Call { .. });
            walk_expr(self, expr);
        }
    }
    let mut scan = AliasScan {
        ok: true,
        index_target: std::ptr::null(),
        element_stores: false,
        calls_for: Some("_"),
        named_args: Vec::new(),
        tail: std::ptr::null(),
        list_items,
        topic_args: false,
        state_decls: true,
    };
    let mut calls = Calls(false);
    for stmt in body {
        scan.visit_stmt(stmt);
        calls.visit_stmt(stmt);
        if !scan.ok || calls.0 {
            return false;
        }
    }
    true
}

/// Whether `body` cannot observe whether its implicit topic is a container or
/// a copy of its value, when whoever runs it copies the results and runs no
/// user code from it: the allow-list above plus every call, of methods and of
/// routines with the bare topic as an argument.
// Cost: O(n), n = AST nodes of the body.
pub fn copied_topic_unobservable(body: &[Stmt]) -> bool {
    let mut scan = AliasScan {
        ok: true,
        index_target: std::ptr::null(),
        element_stores: false,
        // No parameter has this name: any argument is admitted.
        calls_for: Some(""),
        named_args: Vec::new(),
        tail: std::ptr::null(),
        list_items: false,
        topic_args: false,
        state_decls: false,
    };
    for stmt in body {
        scan.visit_stmt(stmt);
        if !scan.ok {
            return false;
        }
    }
    true
}

/// Whether `body`, a `.map` callback that ends in a Pair (`{ $_[0] => $_ }`)
/// whose value the reader copies and which it then drops
/// (`MapGrepPlanSlot::pair_values_copied`), cannot observe whether its implicit
/// topic is the element's container or a copy of its value: the allow-list
/// above, plus that Pair and reads of the topic's own elements (`$_[0]`). An
/// element read writes nothing; an `AT-POS` of a user class that changes the
/// source is one of the accepted limits above.
// Cost: O(n), n = AST nodes of the body.
pub fn copied_pair_topic_unobservable(body: &[Stmt]) -> bool {
    let Some(tail) = crate::ast::last_value_stmt_index(body, crate::ast::TailSkip::Markers) else {
        return false;
    };
    let Stmt::Expr(value) = &body[tail] else {
        return false;
    };
    // The parser marks a Pair in a block's value position (`PositionalPair`).
    let pair = match value {
        Expr::PositionalPair(inner) => &**inner,
        other => other,
    };
    if !matches!(
        pair,
        Expr::Binary {
            op: TokenKind::FatArrow,
            ..
        }
    ) {
        return false;
    }
    let mut scan = AliasScan {
        ok: true,
        index_target: std::ptr::null(),
        element_stores: false,
        calls_for: None,
        named_args: Vec::new(),
        tail: pair,
        list_items: false,
        topic_args: false,
        state_decls: false,
    };
    for stmt in body {
        scan.visit_stmt(stmt);
        if !scan.ok {
            return false;
        }
    }
    true
}

/// Whether `body`, a callback that ends in a subscript of its topic
/// (`{ $_[0] }`, `{ $_<key> }`), cannot observe whether a list or hash topic
/// is the element's container or a copy of its value: the copy shares the
/// elements, so the subscript hands back the same element container. Any
/// other topic is its own `$_[0]`, which tells the two apart: the caller keeps
/// those out.
// Cost: O(n), n = AST nodes of the body.
pub fn element_tail_topic_unobservable(body: &[Stmt]) -> bool {
    let Some(tail) = crate::ast::last_value_stmt_index(body, crate::ast::TailSkip::Markers) else {
        return false;
    };
    let Stmt::Expr(value) = &body[tail] else {
        return false;
    };
    let subscripts_topic = matches!(
        value,
        Expr::Index { target, .. } if matches!(&**target, Expr::Var(name) if name == "_")
    );
    if !subscripts_topic {
        return false;
    }
    let mut scan = AliasScan {
        ok: true,
        index_target: std::ptr::null(),
        element_stores: false,
        calls_for: None,
        named_args: Vec::new(),
        tail: value,
        list_items: false,
        topic_args: false,
        state_decls: false,
    };
    for stmt in body {
        scan.visit_stmt(stmt);
        if !scan.ok {
            return false;
        }
    }
    true
}

/// Whether `body` names the hash variable `%name` anywhere, as a whole or
/// through an element.
// Cost: O(n), n = AST nodes of the body.
pub fn body_names_hash(body: &[Stmt], name: &str) -> bool {
    struct Names<'a> {
        name: &'a str,
        found: bool,
    }
    impl<'ast> Visit<'ast> for Names<'_> {
        fn visit_expr(&mut self, expr: &'ast Expr) {
            if let Expr::HashVar(n) = expr
                && n == self.name
            {
                self.found = true;
                return;
            }
            walk_expr(self, expr);
        }
    }
    let mut names = Names { name, found: false };
    for stmt in body {
        names.visit_stmt(stmt);
        if names.found {
            return true;
        }
    }
    false
}

/// Whether `body`, the statements of a `for ... -> $param` block, cannot
/// observe how its parameter `$param` (`param` without its sigil) is bound:
/// the topic's allow-list, and no write to the parameter itself (which is
/// readonly, so the write would have to raise). The VM may then bind only the
/// parameter's slot per item (`ForLoopSpec::param_slot_only`).
// Cost: O(n), n = AST nodes of the body.
pub fn param_alias_unobservable(body: &[Stmt], param: &str) -> bool {
    let mut scan = AliasScan {
        ok: true,
        index_target: std::ptr::null(),
        element_stores: true,
        calls_for: Some(param),
        named_args: Vec::new(),
        tail: std::ptr::null(),
        list_items: false,
        topic_args: false,
        state_decls: false,
    };
    let mut writes = ParamWrites {
        param,
        found: false,
    };
    for stmt in body {
        scan.visit_stmt(stmt);
        writes.visit_stmt(stmt);
        if !scan.ok || writes.found {
            return false;
        }
    }
    true
}

/// Whether `body` binds the scalar name `param` (`$param := ...`, as a
/// statement or an expression) anywhere, nested closures included. A loop
/// parameter that is never rebound keeps one binding for its iteration, which
/// is what lets a closure created in that iteration capture its value
/// (`CompiledCode::readonly_loop_params`).
// Cost: O(n), n = AST nodes of the body.
pub fn param_rebound(body: &[Stmt], param: &str) -> bool {
    let mut scan = ParamBinds {
        param,
        found: false,
    };
    for stmt in body {
        scan.visit_stmt(stmt);
        if scan.found {
            return true;
        }
    }
    false
}

struct ParamBinds<'p> {
    param: &'p str,
    found: bool,
}

impl<'ast> Visit<'ast> for ParamBinds<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::Assign {
                name,
                op: AssignOp::Bind,
                ..
            } if name == self.param => self.found = true,
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::AssignExpr {
                name,
                is_bind: true,
                ..
            } if name == self.param => self.found = true,
            _ => walk_expr(self, expr),
        }
    }
}

/// Finds a write to one scalar name among the forms the allow-list admits:
/// `=`, a compound assignment, `++`/`--`, or a `my` of the same name (which
/// would shadow it with a slot of its own).
struct ParamWrites<'p> {
    param: &'p str,
    found: bool,
}

impl<'ast> Visit<'ast> for ParamWrites<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::Assign { name, .. } | Stmt::VarDecl { name, .. } if name == self.param => {
                self.found = true;
            }
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        let target_is_param = |e: &Expr| matches!(e, Expr::Var(n) if n == self.param);
        match expr {
            Expr::AssignExpr { name, .. } if name == self.param => self.found = true,
            Expr::CompoundAssign { target, .. } if target_is_param(target) => self.found = true,
            Expr::Unary { op, expr: e, .. } | Expr::PostfixOp { op, expr: e }
                if matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus)
                    && target_is_param(e) =>
            {
                self.found = true
            }
            _ => walk_expr(self, expr),
        }
    }
}

struct AliasScan<'p> {
    ok: bool,
    /// The `@a` of the `@a[...]` read being walked: that one `ArrayVar` is
    /// admitted, as the element read's target. Compared by address only.
    index_target: *const Expr,
    /// Whether `@a[$i] = $v` is admitted. Only for a named parameter: a
    /// topic aliases the source's element, which a store through another
    /// name of the source would change (the reason `@o[$_]++` is refused),
    /// whereas binding a named parameter in its slot only skips the env
    /// binding and the readonly mark, which an element store cannot see.
    element_stores: bool,
    /// The named parameter whose loop admits method and sub calls (#19625),
    /// `None` for a topic. A call cannot observe how the parameter is bound:
    /// a callee reaches the caller's lexicals only through `CALLER::` /
    /// `callframe`, where rakudo shows no loop parameter either, and a method
    /// call on the parameter itself takes a value receiver
    /// (`BindingFlags::readonly_loop_param`). What stays refused is what
    /// could reach the binding: `.VAR`, `EVAL`, a dynamic or `&`-routine
    /// method name, and the bare parameter as an argument (an `is rw`
    /// callee parameter would bind its container). A topic keeps refusing
    /// every call: it aliases the source's element, which a callee can
    /// reach through the source.
    calls_for: Option<&'p str>,
    /// The `key => value` call arguments `admit_call_args` admitted, by
    /// address.
    named_args: Vec<*const Expr>,
    /// The expression the body ends with, where the caller has admitted it: a
    /// Pair whose reader copies its value ([`copied_pair_topic_unobservable`])
    /// or a subscript of the topic ([`element_tail_topic_unobservable`]). By
    /// address; null otherwise. Such a body may also read the topic's
    /// elements, `$_[0]`.
    tail: *const Expr,
    /// Whether a list literal may hold the topic ([`topic_lists_unobservable`]).
    list_items: bool,
    /// Whether a call's positional argument may be the bare topic
    /// ([`topic_calls_unobservable`]).
    topic_args: bool,
    /// Whether a plain `state $x`, `state @x` or `state %x` is admitted. Only for
    /// a body that is called, on a frame that loads what the variable kept.
    state_decls: bool,
}

/// A method or routine name a call on the loop's parameter, or with it in
/// the arguments, may not use: each can see or reach the binding itself.
pub(super) fn binding_observing_name(name: &str) -> bool {
    matches!(
        name,
        "VAR" | "EVAL" | "EVALFILE" | "callframe" | "callsame" | "nextsame" | "samewith"
    ) || name.contains("::")
        || name.starts_with(['^', '!', '&'])
}

/// A plain scalar variable name that is not the topic: the only assignment
/// target the proof admits.
fn is_plain_scalar(name: &str) -> bool {
    name != "_"
        && name
            .chars()
            .next()
            .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
        && !name.contains("::")
}

fn is_plain_scalar_var(expr: &Expr) -> bool {
    matches!(expr, Expr::Var(name) if is_plain_scalar(name))
}

/// `%h{$k}`: an element of a `%` variable. Incrementing one (`%h{$w}++`)
/// writes a hash element, which is never an element of the source array --
/// the same reasoning that admits `%h{$k} = $v`.
fn is_hash_element(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::Index {
            target,
            is_positional: false,
            ..
        } if matches!(**target, Expr::HashVar(_))
    )
}

pub(super) fn safe_binary(op: &TokenKind) -> bool {
    // The comparisons and integer operations that are words. (`min`, `max` and
    // `x` are not here: they can answer with an operand itself.)
    if let TokenKind::Ident(word) = op {
        return matches!(
            word.as_str(),
            "eq" | "ne" | "lt" | "le" | "gt" | "ge" | "leg" | "div" | "mod" | "gcd" | "lcm"
        );
    }
    matches!(
        op,
        TokenKind::Plus
            | TokenKind::Minus
            | TokenKind::Star
            | TokenKind::StarStar
            | TokenKind::Percent
            | TokenKind::PercentPercent
            | TokenKind::BangPercentPercent
            | TokenKind::Slash
            | TokenKind::Tilde
            | TokenKind::EqEq
            | TokenKind::BangEq
            | TokenKind::Lt
            | TokenKind::Lte
            | TokenKind::Gt
            | TokenKind::Gte
            | TokenKind::AndAnd
            | TokenKind::OrOr
            | TokenKind::SlashSlash
            | TokenKind::BitAnd
            | TokenKind::BitOr
            | TokenKind::BitXor
    )
}

pub(super) fn safe_unary(op: &TokenKind) -> bool {
    matches!(
        op,
        TokenKind::Minus
            | TokenKind::Plus
            | TokenKind::Bang
            | TokenKind::Question
            | TokenKind::Tilde
            | TokenKind::MetaAssignIdentity(_)
    )
}

impl AliasScan<'_> {
    /// Whether `arg` passes the bare parameter itself, positionally or as a
    /// named argument's value (`k => $p`, `:$p`).
    fn passes_param(&self, arg: &Expr) -> bool {
        let Some(param) = self.calls_for else {
            return false;
        };
        let mut arg = arg;
        loop {
            match arg {
                Expr::Grouped(inner) => arg = inner,
                Expr::Binary {
                    op: TokenKind::FatArrow,
                    right,
                    ..
                } => arg = right,
                Expr::Var(n) => return n == param,
                _ => return false,
            }
        }
    }

    /// `push @a, $_` is the method call on `@a`, which may name its receiver.
    // Cost: O(1).
    fn admit_pushed_array(&mut self, name: &str, first: Option<&Expr>) {
        if self.topic_args
            && matches!(name, "push" | "append" | "unshift" | "prepend")
            && let Some(target @ Expr::ArrayVar(_)) = first
        {
            self.index_target = target;
        }
    }

    /// Whether a call's arguments are admissible: none passes the bare
    /// parameter. Each `key => value` argument is recorded so the walk
    /// admits its pair node (its key is a literal; its value is walked).
    fn admit_call_args(&mut self, args: &[Expr]) -> bool {
        for arg in args {
            if self.passes_param(arg) && !(self.topic_args && matches!(arg, Expr::Var(_))) {
                return false;
            }
            if let Expr::Binary {
                left,
                op: TokenKind::FatArrow,
                ..
            } = arg
                && matches!(**left, Expr::Literal(_))
            {
                self.named_args.push(arg as *const Expr);
            }
        }
        true
    }
}

impl<'ast> Visit<'ast> for AliasScan<'_> {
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
            | Stmt::Next(_)
            | Stmt::Last(_)
            | Stmt::Block(_)
            | crate::ast::sequence!(_) => true,
            Stmt::Assign {
                name,
                op: AssignOp::Assign,
                target_is_sigilless: false,
                ..
            } => is_plain_scalar(name),
            Stmt::If {
                binding_var: None, ..
            } => true,
            // `g $_`, `push @a, $_`: a call written without parentheses.
            Stmt::Call { name, args, .. }
                if self.topic_args
                    && !binding_observing_name(name.as_str())
                    && args
                        .iter()
                        .all(|arg| matches!(arg, crate::ast::CallArg::Positional(_))) =>
            {
                if let Some(crate::ast::CallArg::Positional(first)) = args.first() {
                    self.admit_pushed_array(name.as_str(), Some(first));
                }
                true
            }
            Stmt::VarDecl {
                name,
                is_state,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                type_constraint: None,
                where_constraint: None,
                custom_traits,
                constant: None,
                bind: None,
                marks,
                ..
            } => {
                let plain = if *is_state {
                    self.state_decls && is_plain_scalar(name.trim_start_matches(['@', '%']))
                } else {
                    is_plain_scalar(name)
                };
                plain && custom_traits.is_empty() && marks.is_plain()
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
            Expr::Literal(_)
            | Expr::Var(_)
            | Expr::HashVar(_)
            | Expr::Grouped(_)
            | Expr::StringInterpolation(_) => true,
            Expr::IndexAssign {
                target,
                is_positional: false,
                ..
            } => matches!(**target, Expr::HashVar(_)),
            // `@a[$i] = $v` under a named parameter: like `%h{$k} = $v`, the
            // store hands on the operands' values and writes an element, never
            // the parameter's binding. Only its own `@a` target is admitted.
            Expr::IndexAssign {
                target,
                is_positional: true,
                ..
            } if self.element_stores && matches!(**target, Expr::ArrayVar(_)) => {
                self.index_target = &**target;
                true
            }
            Expr::Ternary { .. } => true,
            Expr::ArrayLiteral(_) | Expr::BracketArray(..) => self.list_items,
            Expr::Unary {
                op: TokenKind::Pipe,
                expr,
                ..
            } if self.list_items => matches!(expr.peel_parens(), Expr::ArrayLiteral(_)),
            // Reading `%h{$k}` (and the element a `%h{$k}++` writes): a hash
            // element is never an element of the source array.
            expr if is_hash_element(expr) => true,
            // Testing for an element admitted above or below: a Bool.
            Expr::Exists {
                target,
                delete: DeleteAdverb::Absent,
                arg: None,
                adverb: ExistsAdverb::None,
                ..
            } => {
                is_hash_element(target)
                    || matches!(&**target, Expr::Index { target, is_positional: true, .. }
                        if matches!(**target, Expr::ArrayVar(_)))
            }
            // Reading `@a[$i]`: an rvalue element read hands the subscript's
            // value to the subscript, never the parameter's binding, and
            // writes nothing (an `@a[$i] = v` or `@a[$i]++` is a different
            // node, still refused). The `@a` target is a name the scan does
            // not otherwise admit, so only this node's own target is.
            Expr::Index {
                target,
                is_positional: true,
                ..
            } if matches!(**target, Expr::ArrayVar(_)) => {
                self.index_target = &**target;
                true
            }
            Expr::ArrayVar(_) => std::ptr::eq(expr, self.index_target),
            // A method call (#19625, named parameter only): its target is
            // walked like any operand (an `@a`/`%h` or type-name receiver is
            // admitted as this node's own target), and its arguments, once
            // `admit_call_args` accepts them, like any operand.
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false,
                ..
            } if self.calls_for.is_some()
                && !binding_observing_name(name.as_str())
                && !(self.passes_param(target)
                    && crate::compile_shared::writes_undefined_receiver_binding(name.as_str())) =>
            {
                if matches!(**target, Expr::ArrayVar(_) | Expr::BareWord(_)) {
                    self.index_target = &**target;
                }
                self.admit_call_args(args)
            }
            Expr::Call { name, args, .. }
                if self.calls_for.is_some() && !binding_observing_name(name.as_str()) =>
            {
                self.admit_pushed_array(name.as_str(), args.first());
                self.admit_call_args(args)
            }
            // A call's `key => value` argument (`admit_call_args`).
            Expr::Binary {
                op: TokenKind::FatArrow,
                ..
            } if self.named_args.contains(&(expr as *const Expr)) => true,
            Expr::BareWord(_) => std::ptr::eq(expr, self.index_target),
            expr if !self.tail.is_null() && std::ptr::eq(expr, self.tail) => true,
            Expr::PositionalPair(inner) if !self.tail.is_null() => {
                std::ptr::eq(&**inner, self.tail)
            }
            // `$_[0]`: reads an element of the topic's value.
            Expr::Index {
                target,
                is_positional: true,
                ..
            } if !self.tail.is_null() => matches!(&**target, Expr::Var(n) if n == "_"),
            Expr::Binary { op, .. } => safe_binary(op),
            Expr::Unary { op, expr, .. } => {
                safe_unary(op)
                    || (matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus)
                        && (is_plain_scalar_var(expr) || is_hash_element(expr)))
            }
            Expr::PostfixOp { op, expr } => {
                matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus)
                    && (is_plain_scalar_var(expr) || is_hash_element(expr))
            }
            Expr::AssignExpr { name, is_bind, .. } => !*is_bind && is_plain_scalar(name),
            Expr::CompoundAssign { target, op, .. } => {
                is_plain_scalar_var(target)
                    && matches!(
                        op.as_str(),
                        "+=" | "-=" | "*=" | "/=" | "%=" | "**=" | "~=" | "//=" | "||=" | "&&="
                    )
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

#[cfg(test)]
mod tests {
    use super::*;

    fn body_of(src: &str) -> Vec<Stmt> {
        let stmts = crate::parser::parse_program(src).expect("parse").0;
        for stmt in stmts {
            if let Stmt::For { body, .. } = stmt {
                return body;
            }
        }
        panic!("no for loop in {src}");
    }

    fn unobservable(src: &str) -> bool {
        topic_alias_unobservable(&body_of(src))
    }

    #[test]
    fn a_copied_tail_pair_hides_the_topic() {
        let copied = |src: &str| copied_pair_topic_unobservable(&body_of(src));
        assert!(copied("for @a { $_[0] => $_ }"));
        assert!(copied("for @a { my $k = $_ ~ 'x'; $k => $_[1] }"));
        // Not the Pair the reader gets.
        assert!(!copied("for @a { $_[0] }"));
        assert!(!copied("for @a { my $p = (a => $_); b => $_ }"));
        assert!(!copied("for @a { a => (b => $_) }"));
        assert!(!copied("for @a { $_++; a => $_ }"));
        assert!(!copied("for @a { f($_) => $_ }"));
        assert!(!unobservable("for @a { $_[0] => $_ }"));
    }

    #[test]
    fn a_method_on_the_topic_is_admitted_for_a_call() {
        let methods = |src: &str| topic_methods_unobservable(&body_of(src));
        assert!(methods("for @a { .chars }"));
        assert!(methods("for @a { $_.add($k, 1) + 1 }"));
        assert!(methods("for @a { $_ + 1 }"));
        assert!(!methods("for @a { .VAR }"));
        assert!(!methods("for @a { .push(1) }"));
        assert!(!methods("for @a { $o.add($_) }"));
        assert!(!methods("for @a { f(.chars) }"));
        assert!(!methods("for @a { $_ = 1; .chars }"));
        assert!(!unobservable("for @a { .chars }"));
    }

    #[test]
    fn the_topic_as_an_argument_is_admitted_on_request() {
        let calls = |src: &str| topic_calls_unobservable(&body_of(src));
        assert!(calls("for @a { f($_) }"));
        assert!(calls("for @a { @o.push($_) }"));
        assert!(calls("for @a { push @o, $_ }"));
        assert!(calls("for @a { f $_ }"));
        assert!(!calls("for @a { f(@o, $_) }"));
        assert!(!calls("for @a { f @o, $_ }"));
        assert!(!calls("for @a { f k => $_ }"));
        assert!(calls("for @a { $n += $o.add($_, 1) }"));
        assert!(!calls("for @a { f(k => $_) }"));
        assert!(!calls("for @a { f(|$_) }"));
        assert!(!calls("for @a { EVAL($_) }"));
        assert!(!calls("for @a { $_ = 1; f($_) }"));
        assert!(!topic_methods_unobservable(&body_of("for @a { f($_) }")));
    }

    #[test]
    fn a_list_of_the_topic_is_admitted_on_request() {
        let lists = |src: &str| topic_lists_unobservable(&body_of(src));
        assert!(lists("for @a { ($_, $k) }"));
        assert!(lists("for @a { |($_, .chars, [$_, 1]) }"));
        assert!(!lists("for @a { ($_, f($_)) }"));
        assert!(!lists("for @a { $_ = 1; ($_, 1) }"));
        assert!(!lists("for @a { |$_ }"));
        assert!(!topic_methods_unobservable(&body_of("for @a { ($_, 1) }")));
    }

    #[test]
    fn pure_scalar_bodies_are_unobservable() {
        assert!(unobservable("my $n = 0; for @a { $n += $_ }"));
        assert!(unobservable(
            "my $n = 0; for @a { $n = $n + $_ * 2 if $_ > 1 }"
        ));
        assert!(unobservable("for @a { my $y = $_ + 1; say $y }"));
        assert!(unobservable("my $c = 0; for @a { $c++ }"));
        assert!(unobservable("my %h; for @a { %h{$_} = 1 }"));
        assert!(unobservable("my %h; for @a { %h{$_ ~ 'x'} = $_ + 1 }"));
        assert!(unobservable("my $n = 0; for @a { $n++ if $_ %% 3 }"));
        assert!(unobservable("my $n = 0; for @a { $n++ if $_ !%% 3 }"));
        assert!(unobservable("my $n = 0; for @a { $n++ if $_ eq 'x' }"));
        assert!(unobservable("my $n = 0; for @a { $n += $_ div 2 }"));
        assert!(!unobservable("my $n = 0; for @a { $n = $_ min 2 }"));
    }

    #[test]
    fn hash_element_increments_are_unobservable() {
        assert!(unobservable("my %h; for @a { %h{$_}++ }"));
        assert!(unobservable("my %h; for @a { --%h{$_} }"));
        assert!(unobservable("my %h; my $n = 0; for @a { $n += %h{$_} }"));
        assert!(!unobservable("my @o; for @a { @o[$_]++ }"));
    }

    #[test]
    fn element_tests_are_unobservable() {
        assert!(unobservable("my $n; for @a { $n++ if %h{$_}:exists }"));
        assert!(unobservable("my $n; for @a { $n++ if %h{$_}:!exists }"));
        assert!(unobservable("my $n; for @a { $n++ if @o[$_]:exists }"));
        assert!(!unobservable("my $n; for @a { $n++ if $_<k>:exists }"));
        assert!(!unobservable(
            "my $n; for @a { $n++ if %h{$_}:exists:delete }"
        ));
        assert!(!unobservable("my $n; for @a { $n++ if %h{f($_)}:exists }"));
        assert!(!unobservable("my $n; for @a { $n = %h{$_}:exists:p }"));
    }

    #[test]
    fn param_rebinds_are_found() {
        // The parser refuses `:=` to a read-only parameter.
        assert!(param_rebound(
            &body_of("for ^3 -> $t is copy { $t := 5 }"),
            "t"
        ));
        assert!(param_rebound(
            &body_of("for ^3 -> $t is copy { my $f = { $t := 5 } }"),
            "t"
        ));
        assert!(!param_rebound(
            &body_of("for ^3 -> $t { my $x := $t }"),
            "t"
        ));
        assert!(!param_rebound(&body_of("for ^3 -> $t { say $t }"), "t"));
    }

    #[test]
    fn a_tail_subscript_of_the_topic_is_unobservable() {
        let ok = |src: &str| element_tail_topic_unobservable(&body_of(src));
        assert!(ok("for @a { $_[0] }"));
        assert!(ok("for @a { $_<k> }"));
        assert!(ok("for @a { $_[$i + 1] }"));
        assert!(!ok("for @a { $_ }"));
        assert!(!ok("for @a { $b[0] }"));
        assert!(!ok("for @a { $_ = 1; $_[0] }"));
        assert!(!ok("for @a { $_[f($_)] }"));
        // The body as a whole still tells an alias from a copy.
        assert!(!unobservable("for @a { $_[0] }"));
    }

    #[test]
    fn positional_element_reads_are_unobservable() {
        assert!(unobservable("my $n = 0; for @a { $n += @b[$_ % 4] }"));
        assert!(param_unobservable(
            "my $s = 0; for ^9 -> $i { $s += @a[$i +& 255] + $r }",
            "i"
        ));
        assert!(param_unobservable("for ^9 -> $i { @a[$i] = 1 }", "i"));
        assert!(param_unobservable(
            "for ^9 -> $i { @s[$i +& 15] = $t * 1000 + $i }",
            "i"
        ));
        assert!(!unobservable("my @o; for @a { @o[$_] = 1 }"));
        assert!(!param_unobservable("for ^9 -> $i { @a[$i] = f($i) }", "i"));
        assert!(!param_unobservable("for ^9 -> $i { $a[$i] = 1 }", "i"));
        assert!(!param_unobservable("for ^9 -> $i { @a[$i]++ }", "i"));
        assert!(!param_unobservable("for ^9 -> $i { $s += @a[f($i)] }", "i"));
        assert!(!param_unobservable("for ^9 -> $i { $s += $a[$i] }", "i"));
    }

    fn param_unobservable(src: &str, param: &str) -> bool {
        param_alias_unobservable(&body_of(src), param)
    }

    #[test]
    fn named_param_bodies() {
        assert!(param_unobservable("my %c; for @a -> $w { %c{$w}++ }", "w"));
        assert!(param_unobservable(
            "my $n = 0; for @a -> $w { $n += $w }",
            "w"
        ));
        assert!(!param_unobservable("for @a -> $w { $w = 1 }", "w"));
        assert!(!param_unobservable("for @a -> $w { $w++ }", "w"));
        assert!(!param_unobservable("for @a -> $w { my $w = 1 }", "w"));
        assert!(!param_unobservable("for @a -> $w { foo($w) }", "w"));
        assert!(!param_unobservable("for @a -> $w { foo(k => $w) }", "w"));
        assert!(!param_unobservable("for @a -> $w { my $f = { $w } }", "w"));
    }

    #[test]
    fn named_param_calls() {
        assert!(param_unobservable(
            "my $c = 0; for @a -> $w { $c += $w.describe().chars }",
            "w"
        ));
        assert!(param_unobservable(
            "for ^9 -> $i { my $d = Dog.new(name => 'x', n => $i + 1); $c += $d.bark.chars }",
            "i"
        ));
        assert!(param_unobservable(
            "for ^9 -> $i { @o.push(Animal.new(n => 4)) }",
            "i"
        ));
        assert!(param_unobservable("for @a -> $w { say f($w.uc) }", "w"));
        assert!(!param_unobservable("for @a -> $w { $o.m($w) }", "w"));
        assert!(!param_unobservable("for @a -> $w { $o.m(k => $w) }", "w"));
        assert!(!param_unobservable("for @a -> $w { $o.m(:$w) }", "w"));
        assert!(!param_unobservable("for @a -> $w { say $w.VAR.name }", "w"));
        assert!(!param_unobservable("for @a -> $w { $w.EVAL }", "w"));
        assert!(!param_unobservable("for @a -> $w { EVAL($w ~ '') }", "w"));
        assert!(!param_unobservable("for @a -> $w { $w.\"$m\"() }", "w"));
        assert!(!param_unobservable("for @a -> $w { $w.&f }", "w"));
        assert!(!param_unobservable("for @a -> $w { $w.?m }", "w"));
        // `Any`'s binding-vivifying rows (an undefined receiver) need the
        // by-name binding's readonly refusal.
        assert!(!param_unobservable("for @a -> $w { $w.push(1) }", "w"));
        assert!(!param_unobservable(
            "for @a -> $w { $w.ASSIGN-KEY('k', 1) }",
            "w"
        ));
        assert!(param_unobservable("for @a -> $w { @o.push($w.uc) }", "w"));
        assert!(!param_unobservable("for @a -> $w { $o.m({ $w }) }", "w"));
        // A topic keeps refusing every call.
        assert!(!unobservable("my $c = 0; for @a { $c += .chars }"));
        assert!(!unobservable("my $c = 0; for @a { $c += f(1) }"));
    }

    #[test]
    fn topic_writes_and_escapes_keep_the_alias() {
        assert!(!unobservable("for @a { $_ = 5 }"));
        assert!(!unobservable("for @a { $_ += 1 }"));
        assert!(!unobservable("for @a { $_++ }"));
        assert!(!unobservable("my $x; for @a { $x := $_ }"));
        assert!(!unobservable("for @a { foo($_) }"));
        assert!(!unobservable("for @a { .foo }"));
        assert!(!unobservable("for @a { @a[0] = $_ }"));
        assert!(!unobservable("my @o; for @a { @o.push($_) }"));
        assert!(!unobservable("for @a { my $f = { $_ } }"));
        assert!(!unobservable("for @a { s/a/b/ }"));
        assert!(!unobservable("my %h; for @a { %h{$_} = 1; $_ = 5 }"));
        assert!(!unobservable("my %h; for @a { %h{$_} = foo($_) }"));
        assert!(!unobservable("my %h; for @a { %h{$_}[0] = 1 }"));
        assert!(!unobservable("my %h; for @a { %h{$_} := $_ }"));
        assert!(!unobservable("my @o; for @a { @o[0] = $_ }"));
    }
}
