//! A scope variable with a static cell and no initializer takes the cell's
//! value when the scope first touches it, not when the scope is entered
//! (ADR-21236).
//!
//! The scope's head still starts the variable from its cell, and declares a
//! flag beside it, false on each entry. Before every statement that mentions
//! the variable itself (in its own expressions, not only in a nested body),
//! at any depth of the scope, a refresh runs: while the flag is false it
//! assigns the cell's current value to the variable and sets the flag. So a
//! BEGIN-time closure that writes the cell between the entry and the first
//! touch is seen, and one that writes it after is not.
//!
//! When every mention in a statement is a plain value read (an operand of an
//! arithmetic, comparison or string operator, a `?? !!` condition, a part of
//! an interpolation), the refresh runs at each read instead, so a BEGIN-time
//! closure the same statement calls first is seen (#21772). Any other mention
//! may need the container itself, and keeps the refresh before the statement.
//!
//! A run-time closure's body is a statement list of the scope too, so its
//! own access refreshes (J, P of the ADR). A statement that runs an `EVAL` or
//! reads a pseudo-stash counts as mentioning every refreshed variable, since
//! either can reach the variable by name.
//!
//! The refresh assigns rather than binds: the variable keeps its own
//! container, with its declared type, default and descriptor, which an
//! `@`/`%` assignment fills with a shallow copy of the cell's elements.

use super::cell_ast::read_var;
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, VisitMut, walk_expr, walk_expr_mut, walk_stmt};

/// A variable the scope refreshes from its cell: its name, its cell's name
/// and the name of its flag (all in `VarDecl` naming).
pub(super) struct LazyVar {
    pub(super) name: String,
    pub(super) cell: String,
    pub(super) flag: String,
}

/// Whether the variable `name` with the static half `static_decl` takes the
/// cell's value at its first touch: one with no initializer. `static_decl` is
/// the static half `split_var_decl` split off: an initializer is the separate
/// assignment (`has_no_assign` says there is none), and a `:D` one is marked
/// `begin_static_definite`. A `state` one copies once per clone of its block
/// instead. An `@`/`%` qualifies only without a trait: one with user traits
/// clones its cell on every entry (#21607); at its first touch a lazy one
/// binds the cell once the cell holds an element (ADR-21236 amendment 2).
// Cost: O(t), t = the declaration's traits.
pub(super) fn is_lazy(name: &str, static_decl: &Stmt, has_no_assign: bool) -> bool {
    let aggregate = matches!(super::cell_ast::sigil_of(name), "@" | "%");
    (aggregate || super::cell_ast::sigil_of(name).is_empty())
        && has_no_assign
        && matches!(static_decl, Stmt::VarDecl { marks, bind: None, is_state: false, custom_traits, .. }
            if !marks.begin_static_definite
                && !(aggregate && custom_traits.iter().any(|(t, _)| !t.starts_with("__"))))
}

/// The flag's declaration in the scope's head: false on each entry. With
/// `seeded` (a variable whose user trait's replayed ENTER queue may have
/// stored into it through `Variable.var`), it is whether the variable no
/// longer holds the cell's value: such a store is a touch, which a refresh
/// must not overwrite. When the stored value happens to be the cell's, the
/// refresh assigns that same value again.
pub(super) fn flag_decl(flag: &str, seeded: Option<(&str, &str)>) -> Stmt {
    let mut decl = super::cell_ast::static_scalar(flag);
    if let Stmt::VarDecl {
        expr,
        has_initializer,
        ..
    } = &mut decl
    {
        *expr = match seeded {
            Some((name, cell)) => Expr::Unary {
                op: crate::token_kind::TokenKind::Bang,
                expr: Box::new(Expr::Binary {
                    left: Box::new(read_var(name)),
                    op: crate::token_kind::TokenKind::EqEqEq,
                    right: Box::new(read_var(cell)),
                    form: crate::ast::BinaryForm::Infix,
                }),
                word: false,
            },
            None => Expr::Literal(crate::ast::Literal::FALSE),
        };
        *has_initializer = true;
    }
    decl
}

/// `if $flag { } else { VAR = CELL; $flag = True }`. An `@`/`%` binds its
/// cell instead, and only when the cell holds an element: until something
/// stores into the static container, each entry keeps its own fresh one
/// (ADR-21236 amendment 2).
fn refresh(var: &LazyVar) -> Stmt {
    let take = if matches!(super::cell_ast::sigil_of(&var.name), "@" | "%") {
        Stmt::If {
            cond: holds_elements(&var.cell),
            then_branch: vec![assign(&var.name, read_var(&var.cell), crate::ast::AssignOp::Bind)],
            else_branch: Vec::new(),
            binding_var: None,
            is_statement_modifier: true,
            is_unless: false,
            with_kind: None,
        }
    } else {
        assign(&var.name, read_var(&var.cell), crate::ast::AssignOp::Assign)
    };
    Stmt::If {
        cond: read_var(&var.flag),
        then_branch: Vec::new(),
        else_branch: vec![
            take,
            mark_touched(&var.flag),
        ],
        binding_var: None,
        is_statement_modifier: true,
        is_unless: false,
        with_kind: None,
    }
}

// Cost: O(n), n = length of `name`.
fn assign(name: &str, expr: Expr, op: crate::ast::AssignOp) -> Stmt {
    Stmt::Assign {
        name: name.to_string(),
        expr,
        op,
        target_is_sigilless: false,
    }
}

/// The statement that sets `flag`: its variable no longer takes the cell's
/// value.
// Cost: O(n), n = length of `flag`.
pub(super) fn mark_touched(flag: &str) -> Stmt {
    assign(
        flag,
        Expr::Literal(crate::ast::Literal::TRUE),
        crate::ast::AssignOp::Assign,
    )
}

/// `CELL.is-lazy || ?CELL`: whether the cell holds an element, without
/// reifying a lazy one (a lazy list counts as holding elements).
fn holds_elements(cell: &str) -> Expr {
    Expr::Binary {
        left: Box::new(method_call(read_var(cell), "is-lazy")),
        op: crate::token_kind::TokenKind::OrOr,
        right: Box::new(Expr::Unary {
            op: crate::token_kind::TokenKind::Question,
            expr: Box::new(read_var(cell)),
            word: false,
        }),
        form: crate::ast::BinaryForm::Infix,
    }
}

fn method_call(target: Expr, name: &str) -> Expr {
    Expr::MethodCall {
        target: Box::new(target),
        name: crate::symbol::Symbol::intern(name),
        args: Vec::new(),
        modifier: None,
        quoted: false,
        sugar: false,
    }
}

/// `@w =:= CELL`: whether the variable shares its cell.
fn shares_cell(var: &LazyVar) -> Expr {
    Expr::Binary {
        left: Box::new(read_var(&var.name)),
        op: crate::token_kind::TokenKind::Ident("=:=".to_string()),
        right: Box::new(read_var(&var.cell)),
        form: crate::ast::BinaryForm::Infix,
    }
}

/// The statements that store `rhs` into a fresh container of the cell's type
/// and bind the variable to it: `my @t := CELL.WHAT.new; @t = RHS; @w := @t`.
/// An entry that shares the cell stops sharing on a whole assignment, as an
/// rakudo entry's Array gets its own storage on `STORE` (ADR-21236
/// amendment 2).
fn detach(var: &LazyVar, rhs: Expr) -> Vec<Stmt> {
    let sigil = super::cell_ast::sigil_of(&var.name);
    let tmp = format!("{sigil}{}", super::next_slot("__begin_detached_"));
    let mut decl = super::cell_ast::static_scalar(&tmp);
    if let Stmt::VarDecl { expr, .. } = &mut decl {
        *expr = method_call(method_call(read_var(&var.cell), "WHAT"), "new");
    }
    let assign = |name: &str, expr: Expr, op| Stmt::Assign {
        name: name.to_string(),
        expr,
        op,
        target_is_sigilless: false,
    };
    vec![
        crate::ast::bind_decl::expand(decl),
        assign(&tmp, rhs, crate::ast::AssignOp::Assign),
        assign(&var.name, read_var(&tmp), crate::ast::AssignOp::Bind),
    ]
}

/// Rewrites every whole assignment to an `@`/`%` lazy variable in `stmts`
/// (`@w = RHS`, also inside an expression and as the expansion of `.=`) so it
/// detaches the variable from its cell first when it shares it ([`detach`]).
/// Stores into elements (`push`, `@w[0] = ...`) keep sharing.
// Cost: O(n), n = size of `stmts`.
pub(super) fn detach_assignments(stmts: &mut Vec<Stmt>, vars: &[LazyVar]) {
    for var in vars {
        if matches!(super::cell_ast::sigil_of(&var.name), "@" | "%") {
            Detacher { var }.visit_stmts_mut(stmts);
        }
    }
}

struct Detacher<'a> {
    var: &'a LazyVar,
}

/// Whether `expr` is the `@`/`%` variable `name` (in `VarDecl` naming).
// Cost: O(1).
fn names_var(expr: &Expr, name: &str) -> bool {
    match expr {
        Expr::ArrayVar(bare) => name.strip_prefix('@') == Some(bare.as_str()),
        Expr::HashVar(bare) => name.strip_prefix('%') == Some(bare.as_str()),
        _ => false,
    }
}

impl Detacher<'_> {
    /// Whether `expr` is a list assignment (`($x, @w) = RHS`, an
    /// `ASSIGN_CALLABLE` call with no call arguments) one of whose targets is
    /// the variable.
    fn is_list_assignment_to_var(&self, expr: &Expr) -> bool {
        let Expr::LvalueCall {
            form: crate::lvalue_call::LvalueCallForm::AssignCallable,
            args,
        } = expr
        else {
            return false;
        };
        let [targets, Expr::ArrayLiteral(call_args), _] = args.as_slice() else {
            return false;
        };
        let Expr::ArrayLiteral(targets) = targets.peel_parens() else {
            return false;
        };
        call_args.is_empty()
            && targets
                .iter()
                .any(|target| names_var(target.peel_parens(), &self.var.name))
    }

    /// `@w =:= CELL ?? do { my $t := (RHS); @w := CELL.WHAT.new; (...) = $t<> }
    /// !! (...) = RHS`: the right-hand side is evaluated while the variable
    /// still shares the cell, then the variable detaches and the list
    /// assignment fills its fresh container.
    fn detach_list_assignment(&mut self, expr: &mut Expr) {
        let Expr::LvalueCall { form, args } = &*expr else {
            return;
        };
        let rhs_slot = super::next_slot("__begin_detached_rhs_");
        let mut rhs_decl = super::cell_ast::static_scalar(&rhs_slot);
        if let Stmt::VarDecl { expr: init, .. } = &mut rhs_decl {
            *init = Expr::Grouped(Box::new(args[2].clone()));
        }
        let mut detached_args = args.clone();
        detached_args[2] = super::cell_ast::slot_read(rhs_slot.clone());
        let body = vec![
            crate::ast::bind_decl::expand(rhs_decl),
            Stmt::Assign {
                name: self.var.name.clone(),
                expr: method_call(method_call(read_var(&self.var.cell), "WHAT"), "new"),
                op: crate::ast::AssignOp::Bind,
                target_is_sigilless: false,
            },
            Stmt::Expr(Expr::LvalueCall {
                form: *form,
                args: detached_args,
            }),
        ];
        let plain = expr.clone();
        *expr = Expr::Ternary {
            cond: Box::new(shares_cell(self.var)),
            then_expr: Box::new(Expr::desugar_block(body)),
            else_expr: Box::new(plain),
        };
    }
}

impl VisitMut for Detacher<'_> {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        for stmt in body.iter_mut() {
            // A declaration of the same name shadows the variable for the
            // rest of the list.
            if matches!(&*stmt, Stmt::VarDecl { name, .. } if *name == self.var.name) {
                return;
            }
            self.visit_stmt_mut(stmt);
        }
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        crate::ast_visit::walk_stmt_mut(self, stmt);
        if let Stmt::Assign {
            name,
            expr,
            op: crate::ast::AssignOp::Assign,
            ..
        } = stmt
            && *name == self.var.name
        {
            let rhs = expr.clone();
            let plain = stmt.clone();
            *stmt = Stmt::If {
                cond: shares_cell(self.var),
                then_branch: detach(self.var, rhs),
                else_branch: vec![plain],
                binding_var: None,
                is_statement_modifier: false,
                is_unless: false,
                with_kind: None,
            };
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        walk_expr_mut(self, expr);
        if self.is_list_assignment_to_var(expr) {
            self.detach_list_assignment(expr);
            return;
        }
        if let Expr::AssignExpr {
            name,
            expr: rhs,
            is_bind: false,
        } = expr
            && *name == self.var.name
        {
            let mut body = detach(self.var, (**rhs).clone());
            body.push(Stmt::Expr(read_var(&self.var.name)));
            let plain = expr.clone();
            *expr = Expr::Ternary {
                cond: Box::new(shares_cell(self.var)),
                then_expr: Box::new(Expr::desugar_block(body)),
                else_expr: Box::new(plain),
            };
        }
    }
}

/// Inserts the refreshes of `vars` into `stmts`, the scope's statements after
/// its head.
// Cost: O(v * n * d), v = the variables, n = size of `stmts`, d = its nesting
// depth (each statement's mentions are counted once per enclosing list).
pub(super) fn insert_refreshes(stmts: &mut Vec<Stmt>, vars: &[LazyVar]) {
    for var in vars {
        let mut inserter = Inserter {
            var,
            refresh: refresh(var),
        };
        inserter.visit_stmts_mut(stmts);
    }
}

struct Inserter<'a> {
    var: &'a LazyVar,
    refresh: Stmt,
}

impl VisitMut for Inserter<'_> {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        let old = std::mem::take(body);
        let mut shadowed = false;
        for mut stmt in old {
            if shadowed {
                body.push(stmt);
                continue;
            }
            // A declaration of the same name in a nested list shadows the
            // variable for the rest of that list.
            if matches!(&stmt, Stmt::VarDecl { name, .. } if *name == self.var.name) {
                shadowed = true;
                body.push(stmt);
                continue;
            }
            // The body of a method written here runs as the package's hoisted
            // copy, which has no refresh: the capture it reads is one touch.
            if let Stmt::NestedMethodCapture { .. } = &stmt {
                let mut all = Count {
                    name: &self.var.name,
                    n: 0,
                };
                all.visit_stmt(&stmt);
                if all.n > 0 {
                    body.push(self.refresh.clone());
                }
                body.push(stmt);
                continue;
            }
            let mentions = direct_mentions(&stmt, &self.var.name);
            self.visit_stmt_mut(&mut stmt);
            if mentions > 0 && !refresh_reads_in_place(&mut stmt, self.var, mentions) {
                body.push(self.refresh.clone());
            }
            body.push(stmt);
        }
    }
}

/// Refreshes each of the `mentions` direct mentions of `var` in `stmt` at the
/// read itself, when every one of them is a plain value read
/// ([`ReadRewriter`]), so a BEGIN-time closure the statement calls before the
/// read is seen (#21772). Leaves `stmt` alone and returns false otherwise:
/// the refresh then runs before the whole statement.
// Cost: O(n), n = size of `stmt`.
fn refresh_reads_in_place(stmt: &mut Stmt, var: &LazyVar, mentions: usize) -> bool {
    let mut rewritten = stmt.clone();
    let mut reads = ReadRewriter { var, n: 0 };
    reads.visit_stmt_mut(&mut rewritten);
    if reads.n != mentions {
        return false;
    }
    *stmt = rewritten;
    true
}

/// `$flag || do { VAR = CELL; $flag = True } ?? VAR !! VAR`: the variable's
/// value, refreshed from its cell first while the flag is false.
fn refreshing_read(var: &LazyVar) -> Expr {
    let assign = |name: &str, expr: Expr| Stmt::Assign {
        name: name.to_string(),
        expr,
        op: crate::ast::AssignOp::Assign,
        target_is_sigilless: false,
    };
    let refreshed = Expr::Binary {
        left: Box::new(read_var(&var.flag)),
        op: crate::token_kind::TokenKind::OrOr,
        right: Box::new(Expr::desugar_block(vec![
            assign(&var.name, read_var(&var.cell)),
            assign(&var.flag, Expr::Literal(crate::ast::Literal::TRUE)),
        ])),
        form: crate::ast::BinaryForm::Infix,
    };
    Expr::Ternary {
        cond: Box::new(refreshed),
        then_expr: Box::new(read_var(&var.name)),
        else_expr: Box::new(read_var(&var.name)),
    }
}

/// Rewrites each mention of a variable that only reads its value, in a
/// statement's own expressions, into [`refreshing_read`], counting them. A
/// read is the variable as an operand of an infix or prefix operator that
/// takes values (arithmetic, comparison, string, `//`, `||`, `&&`), the
/// condition of a `?? !!`, or a part of a string interpolation, looked at
/// through parentheses. Any other mention (an assignment, a call argument, a
/// method invocant, a container operator such as `=:=`, `,` or `=>`) may need
/// the container itself, and is left uncounted.
struct ReadRewriter<'a> {
    var: &'a LazyVar,
    n: usize,
}

impl ReadRewriter<'_> {
    /// Rewrites `expr` when it is (in parentheses or not) a read of the
    /// variable.
    fn take_read(&mut self, expr: &mut Expr) {
        let mut target = &mut *expr;
        while let Expr::Grouped(inner) = target {
            target = inner;
        }
        if matches!(target, Expr::Var(name) if *name == self.var.name) {
            *target = refreshing_read(self.var);
            self.n += 1;
        }
    }

    /// Rewrites the children of `expr` that read the variable's value. A
    /// rewritten read holds no further read: its own mentions are the
    /// `?? !!` branches and the nested refresh block.
    fn take_child_reads(&mut self, expr: &mut Expr) {
        use crate::token_kind::TokenKind as T;
        match expr {
            Expr::Binary {
                left, op, right, ..
            } if is_value_infix(op) => {
                self.take_read(left);
                self.take_read(right);
            }
            Expr::Unary {
                op: T::Bang | T::Minus | T::Plus | T::Tilde | T::Question,
                expr,
                ..
            } => self.take_read(expr),
            Expr::Ternary { cond, .. } => self.take_read(cond),
            Expr::StringInterpolation(parts) => {
                for part in parts {
                    self.take_read(part);
                }
            }
            _ => {}
        }
    }
}

/// Whether the infix `op` takes its operands' values only.
// Cost: O(1).
fn is_value_infix(op: &crate::token_kind::TokenKind) -> bool {
    use crate::token_kind::TokenKind as T;
    match op {
        T::Plus
        | T::Minus
        | T::Star
        | T::StarStar
        | T::Percent
        | T::PercentPercent
        | T::Slash
        | T::Tilde
        | T::EqEq
        | T::BangEq
        | T::EqEqEq
        | T::Lt
        | T::Lte
        | T::Gt
        | T::Gte
        | T::AndAnd
        | T::OrOr
        | T::XorXor
        | T::OrWord
        | T::AndWord
        | T::SlashSlash => true,
        T::Ident(name) => matches!(
            name.as_str(),
            "eq" | "ne" | "lt" | "le" | "gt" | "ge" | "cmp" | "leg" | "div" | "mod" | "x"
        ),
        _ => false,
    }
}

impl VisitMut for ReadRewriter<'_> {
    // A nested statement list refreshes on its own.
    fn visit_stmts_mut(&mut self, _body: &mut Vec<Stmt>) {}

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        self.take_child_reads(expr);
        walk_expr_mut(self, expr);
    }
}

/// How often `stmt` mentions `name` in its own expressions, outside the
/// statement lists nested in it.
// Cost: O(n), n = size of `stmt`.
fn direct_mentions(stmt: &Stmt, name: &str) -> usize {
    let mut all = Count { name, n: 0 };
    all.visit_stmt(stmt);
    let mut nested = Nested { name, n: 0 };
    walk_stmt(&mut nested, stmt);
    all.n.saturating_sub(nested.n)
}

/// Every mention of a variable in a subtree.
struct Count<'n> {
    name: &'n str,
    n: usize,
}

impl Count<'_> {
    fn names(&self, sigil: &str, bare: &str) -> bool {
        self.name.strip_prefix(sigil) == Some(bare)
    }
}

impl<'ast> Visit<'ast> for Count<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::Assign { name, .. } = stmt
            && name == self.name
        {
            self.n += 1;
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        let mentions = match expr {
            Expr::Var(var) => var == self.name,
            Expr::AssignExpr { name, .. } => name == self.name,
            Expr::ArrayVar(var) => self.names("@", var),
            Expr::HashVar(var) => self.names("%", var),
            Expr::PseudoStash(_) => true,
            Expr::Call { name, .. } => name.as_str() == "EVAL",
            _ => false,
        };
        if mentions {
            self.n += 1;
        }
        walk_expr(self, expr);
    }
}

/// The mentions inside the statement lists nested in a statement.
struct Nested<'n> {
    name: &'n str,
    n: usize,
}

impl<'ast> Visit<'ast> for Nested<'_> {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        let mut all = Count {
            name: self.name,
            n: 0,
        };
        for stmt in body {
            all.visit_stmt(stmt);
        }
        self.n += all.n;
    }
}
