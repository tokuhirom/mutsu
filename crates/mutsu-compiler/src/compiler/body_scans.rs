//! Compile-time questions about a block body, answered by walking the typed
//! AST visitor (ADR-0137). Each one decides what the compiler emits around a
//! block: a `let`/`temp` save frame, a `state` reset, a succeed barrier, a
//! block-local scope, a per-iteration topic scope.
//!
//! Where a scan stops is part of its answer; [`crate::ast::scope_scan`] holds the
//! boundaries the scans share, and every other stop is an explicit hook arm
//! with the reason next to it.

use crate::ast::scope_scan::{
    is_code_object, is_scope_declaration, opens_own_scope, walk_control_header, walk_stmt_own_scope,
};
use crate::ast::{AssignOp, ControlFlowKind, Expr, PhaserKind, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt, walk_stmts};
use crate::lvalue_call::LvalueCallForm;
use crate::opcode::OpCode;
use crate::regex_tree::RegexNode;
use crate::token_kind::TokenKind;
use crate::value::Value;

/// Finds a `let`/`temp` save whose resolution belongs to the scanned block.
///
/// Nested bare blocks, `if` branches, `given`/`when` bodies, `do {}` and
/// `try {}` are entered: their saves are resolved no later than at this
/// block's own exit, so this block needs the save frame. Without one nothing
/// resolves the save at all and the speculative value becomes permanent
/// (GH-7645).
struct LetScan {
    /// Count only a real `let` (not `temp`): whether the frame needs the
    /// block's value to decide success.
    real_only: bool,
    found: bool,
}

impl<'ast> Visit<'ast> for LetScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        match stmt {
            Stmt::Let { is_temp, .. } if !self.real_only || !*is_temp => self.found = true,
            Stmt::TempMethodAssign { is_let, .. } if !self.real_only || *is_let => {
                self.found = true
            }
            // A loop body owns a save frame per iteration
            // (`Compiler::loop_body_let_frame`); only the loop's header
            // runs in this block.
            // A statement-modifier `for`/`while` opens no block, so its saves
            // resolve at THIS block's exit.
            Stmt::For {
                is_statement_modifier: true,
                ..
            }
            | Stmt::While {
                is_statement_modifier: true,
                ..
            } => walk_stmt(self, stmt),
            Stmt::For { .. } | Stmt::While { .. } | Stmt::Loop { .. } | Stmt::Whenever { .. } => {
                walk_control_header(self, stmt)
            }
            // A routine, package or phaser body resolves its own saves.
            Stmt::Phaser { .. } | Stmt::DocPhaser(_) => {}
            s if is_scope_declaration(s) => {}
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found {
            return;
        }
        match expr {
            // A code object, a lazy `gather` and a once-only or phaser value
            // run their body under a frame of their own.
            e if is_code_object(e) => {}
            Expr::Gather(_) | Expr::Once { .. } | Expr::PhaserExpr { .. } => {}
            // `undefine temp $var`: the compiler expands it to a save plus an
            // assignment, so the block needs the save frame.
            Expr::Call { name, args, .. }
                if !self.real_only
                    && name.as_str() == "undefine"
                    && args.len() == 1
                    && matches!(&args[0], Expr::Call { name: inner, .. } if inner.as_str() == "temp") =>
            {
                self.found = true
            }
            _ => walk_expr(self, expr),
        }
    }

    // A regex code block runs inside the matcher, as a closure of its own.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// Whether `stmts` holds a `let`/`temp` this block's save frame must resolve
/// (`real_only`: a real `let`, not just a `temp`). See [`LetScan`].
// Cost: O(n), n = size of `stmts` up to the first nested code object.
pub(super) fn has_let(stmts: &[Stmt], real_only: bool) -> bool {
    let mut scan = LetScan {
        real_only,
        found: false,
    };
    walk_stmts(&mut scan, stmts);
    scan.found
}

/// Finds a `state` declaration at the scanned block's own level. A `state`
/// in a nested block or closure belongs to that construct's clone and is reset
/// at its entry.
#[derive(Default)]
struct StateScan {
    found: bool,
}

impl<'ast> Visit<'ast> for StateScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        match stmt {
            // One with a site outlives the block (`phaser_state`).
            Stmt::VarDecl {
                is_state: true,
                marks,
                ..
            } if marks.state_site.is_none() => self.found = true,
            // A phaser over a statement makes a thunk, not a scope.
            Stmt::Phaser { body, .. }
                if !matches!(body.first(), None | Some(Stmt::SetLine(..))) =>
            {
                walk_stmts(self, body)
            }
            _ => walk_stmt_own_scope(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found {
            return;
        }
        // A `FIRST` phaser used as a term lowers to a `state` declaration
        // (`first_term_state_decl`), so the block must reset it per entry.
        if let Expr::DoStmt(stmt) = expr
            && matches!(
                stmt.as_ref(),
                Stmt::Phaser {
                    kind: PhaserKind::First,
                    ..
                }
            )
        {
            self.found = true;
            return;
        }
        // A `once` is per clone of the block, as a `state` variable is.
        if matches!(expr, Expr::Once { .. }) || crate::ast::flip_flop::is_flip_flop(expr) {
            self.found = true;
            return;
        }
        // A prefix without a block makes a thunk, not a scope.
        let thunk = match expr {
            Expr::Try { body, .. } | Expr::Gather(body)
                if crate::ast::is_blockless_prefix(expr) =>
            {
                Some(body.as_slice())
            }
            _ => crate::ast::blockless_start_body(expr),
        };
        if let Some(body) = thunk {
            walk_stmts(self, body);
        } else if !opens_own_scope(expr) {
            walk_expr(self, expr);
        }
    }

    // A regex code block is a closure of its own.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// Whether `stmts` declares a `state` variable at its own block level.
// Cost: O(n), n = size of the part of `stmts` in the block's own scope.
pub(super) fn stmts_declare_state(stmts: &[Stmt]) -> bool {
    let mut scan = StateScan::default();
    walk_stmts(&mut scan, stmts);
    scan.found
}

/// Whether `expr` declares a `state` variable at its own block level.
// Cost: O(n), n = size of the part of `expr` in the block's own scope.
pub(super) fn expr_declares_state(expr: &Expr) -> bool {
    let mut scan = StateScan::default();
    scan.visit_expr(expr);
    scan.found
}

/// Finds a `when`/`default` (or `do when`/`do default`) whose succeed unwinds
/// to the scanned block, stopping at anything that introduces its own scope
/// or absorbs a succeed unconditionally (a nested block, a loop or `if` body,
/// a closure, `do {}`, `gather`, `try`).
#[derive(Default)]
struct WhenScan {
    found: bool,
}

impl<'ast> Visit<'ast> for WhenScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        match stmt {
            Stmt::When { .. } | Stmt::Default(_) => self.found = true,
            // A topicalizer absorbs a succeed itself, and a loop body catches
            // one per iteration — statement modifier or not.
            Stmt::Given { .. } | Stmt::While { .. } | Stmt::For { .. } => {
                walk_control_header(self, stmt)
            }
            _ => walk_stmt_own_scope(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.found && !opens_own_scope(expr) {
            walk_expr(self, expr);
        }
    }

    // A regex code block is a closure of its own.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// Whether a `when`/`default` in `stmts` can reach this block's own succeed
/// barrier. See [`WhenScan`].
// Cost: O(n), n = size of the part of `stmts` in the block's own scope.
pub(super) fn reaches_when(stmts: &[Stmt]) -> bool {
    let mut scan = WhenScan::default();
    walk_stmts(&mut scan, stmts);
    scan.found
}

/// Finds a `$_ :=` rebind anywhere in a loop body, nested blocks included,
/// but not inside a closure or routine (which binds its own `$_`).
#[derive(Default)]
struct TopicRebindScan {
    found: bool,
}

impl<'ast> Visit<'ast> for TopicRebindScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        match stmt {
            Stmt::Assign {
                name,
                op: AssignOp::Bind,
                ..
            } if name == "_" => self.found = true,
            // A routine, package or phaser body has a `$_` of its own.
            Stmt::Phaser { .. } | Stmt::DocPhaser(_) => {}
            s if is_scope_declaration(s) => {}
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found {
            return;
        }
        match expr {
            Expr::AssignExpr {
                name,
                is_bind: true,
                ..
            } if name == "_" => self.found = true,
            // A code object and a lazy `gather` bind their own `$_`.
            e if is_code_object(e) => {}
            Expr::Gather(_) => {}
            _ => walk_expr(self, expr),
        }
    }

    // A regex code block is a closure of its own.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// Whether `stmts` rebinds the topic (`$_ := ...`). See [`TopicRebindScan`].
// Cost: O(n), n = size of `stmts` outside nested code objects.
pub(super) fn rebinds_topic(stmts: &[Stmt]) -> bool {
    let mut scan = TopicRebindScan::default();
    walk_stmts(&mut scan, stmts);
    scan.found
}

/// Finds a readonly mark (`my $x := 5`, the parameter of `if EXPR -> $x`)
/// outside nested code objects, inlined branches included.
#[derive(Default)]
struct ReadonlyMarkScan {
    found: bool,
}

impl<'ast> Visit<'ast> for ReadonlyMarkScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            _ if self.found => {}
            Stmt::MarkReadonly(..) => self.found = true,
            Stmt::Phaser { .. } | Stmt::DocPhaser(_) => {}
            s if is_scope_declaration(s) => {}
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.found && !is_code_object(expr) {
            walk_expr(self, expr);
        }
    }

    // A regex code block is a closure of its own.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// Whether `stmts` marks a name readonly. See [`ReadonlyMarkScan`].
// Cost: O(n), n = size of `stmts` outside nested code objects.
pub(super) fn marks_readonly(stmts: &[Stmt]) -> bool {
    let mut scan = ReadonlyMarkScan::default();
    walk_stmts(&mut scan, stmts);
    scan.found
}

/// Finds a plain lexical `my` declared in the scanned branch's own scope — at
/// statement level or inside an expression (`foo(my $x = 5)`) — or a lexically
/// scoped type (`my class`, `my package`, `my role`, `my subset`, `my enum`).
/// An `our $x` counts: the package variable outlives the branch, but its short
/// name is as lexical as a `my` (#23620). An `our &f` does not. `state` and dynamic declarations are not plain lexical shadows.
#[derive(Default)]
struct BlockLocalDeclScan {
    found: bool,
    /// Look for the lexically scoped types only, not the `my` variables.
    types_only: bool,
    /// Look for dynamic `my $*x` declarations only.
    dynamic_only: bool,
}

impl<'ast> Visit<'ast> for BlockLocalDeclScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        match stmt {
            Stmt::VarDecl {
                name,
                is_state: false,
                is_our,
                is_dynamic: false,
                ..
            } if !self.types_only && !self.dynamic_only && !(*is_our && name.starts_with('&')) => {
                self.found = true
            }
            // A member of `my ($*x, $*y)` has the twigil but not the flag.
            Stmt::VarDecl {
                name,
                is_state: false,
                is_our: false,
                is_dynamic,
                ..
            } if self.dynamic_only => self.found = *is_dynamic || has_dynamic_twigil(name),
            // A lexical type name is bound in the declaring scope's env just
            // like a `my` variable, so a branch that declares one owes the same
            // scope exit (#10594).
            Stmt::ClassDecl {
                is_lexical: true, ..
            }
            | Stmt::RoleDecl {
                is_lexical: true, ..
            }
            | Stmt::Package { is_my: true, .. }
            | Stmt::SubsetDecl { is_my: true, .. }
            | Stmt::EnumDecl { is_my: true, .. } => self.found = true,
            _ => walk_stmt_own_scope(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.found && !opens_own_scope(expr) {
            walk_expr(self, expr);
        }
    }

    // A regex code block is a closure of its own.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// Whether a branch body declares a block-local `my` (or a lexically scoped
/// type, see [`BlockLocalDeclScan`]) in its own scope.
// Cost: O(n), n = size of the part of `stmts` in the branch's own scope.
pub(super) fn declares_block_local(stmts: &[Stmt]) -> bool {
    let mut scan = BlockLocalDeclScan::default();
    walk_stmts(&mut scan, stmts);
    scan.found
}

/// Collects the names of the `state` variables and the constants of the scanned
/// body's own scope.
#[derive(Default)]
struct OwnLastingNames<'ast>(Vec<&'ast str>);

impl<'ast> Visit<'ast> for OwnLastingNames<'ast> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::VarDecl {
            name,
            is_state,
            constant,
            ..
        } = stmt
            && (*is_state || constant.is_some())
        {
            self.0.push(name);
        }
        walk_stmt_own_scope(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !opens_own_scope(expr) {
            walk_expr(self, expr);
        }
    }

    // A regex code block is a closure of its own.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// The names of the `state` variables and the constants of `stmts`' own scope.
// Cost: O(n), n = size of the part of `stmts` in the body's own scope.
pub(super) fn own_lasting_names(stmts: &[Stmt]) -> Vec<&str> {
    let mut names = OwnLastingNames::default();
    walk_stmts(&mut names, stmts);
    names.0
}

/// Whether the scanned body declares a routine in an expression of its own
/// scope: `my &k = sub q { }`.
#[derive(Default)]
struct RoutineInExpression(bool);

impl<'ast> Visit<'ast> for RoutineInExpression {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.0 {
            walk_stmt_own_scope(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            _ if self.0 => {}
            Expr::DoStmt(stmt)
                if matches!(&**stmt, Stmt::SubDecl { .. } | Stmt::ProtoDecl { .. }) =>
            {
                self.0 = true;
            }
            _ if opens_own_scope(expr) => {}
            _ => walk_expr(self, expr),
        }
    }

    // A regex code block is a closure of its own.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// Whether an expression of `stmts`' own scope declares a named routine.
// Cost: O(n), n = size of the part of `stmts` in the body's own scope.
pub(super) fn declares_routine_in_expression(stmts: &[Stmt]) -> bool {
    let mut scan = RoutineInExpression::default();
    walk_stmts(&mut scan, stmts);
    scan.0
}

/// Collects the names of the `our` variables declared in the scanned package
/// body, at any block depth. A nested routine or type is a scope whose own
/// compilation decides.
struct NestedOurNames<'a>(&'a mut std::collections::HashSet<String>);

impl<'ast> Visit<'ast> for NestedOurNames<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if is_scope_declaration(stmt) {
            return;
        }
        if let Stmt::VarDecl {
            name, is_our: true, ..
        } = stmt
        {
            self.0.insert(name.clone());
        }
        walk_stmt(self, stmt);
    }

    // A regex code block is a closure of its own.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// Add the `our` names of `body` to `names`. See [`NestedOurNames`].
// Cost: O(n), n = size of `body` outside nested routines and types.
pub(super) fn collect_nested_our_names(
    body: &[Stmt],
    names: &mut std::collections::HashSet<String>,
) {
    walk_stmts(&mut NestedOurNames(names), body);
}

/// Collects the names of the variables declared in the scanned body's own
/// scope, at statement level or inside an expression; then, by themselves,
/// those of its sigilless terms.
#[derive(Default)]
struct OwnDeclNames<'ast>(
    std::collections::HashSet<&'ast str>,
    std::collections::HashSet<&'ast str>,
);

impl<'ast> Visit<'ast> for OwnDeclNames<'ast> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::VarDecl { name, marks, .. } = stmt {
            self.0.insert(name);
            // A list declaration (`my (\e, \f) = ...`) marks its terms so.
            if marks.sigilless_decl || marks.term != crate::ast::var_marks::TermMark::No {
                self.1.insert(name);
            }
        }
        walk_stmt_own_scope(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !opens_own_scope(expr) {
            walk_expr(self, expr);
        }
    }

    // A regex code block is a closure of its own.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

impl super::Compiler {
    /// Whether `body` declares, in its own scope, a variable called like one
    /// that is visible around it. An EVAL does not list the names of the code
    /// that ran it, so there any variable may hide one.
    // Cost: O(n), n = size of the body's own scope.
    pub(super) fn body_hides_enclosing_variable(&self, body: &[Stmt]) -> bool {
        let mut names = OwnDeclNames::default();
        walk_stmts(&mut names, body);
        if self.in_eval_lineage && !names.0.is_empty() {
            return true;
        }
        let visible = |name: &str| {
            self.local_map.contains_key(name) || self.enclosing_scope_may_declare(name)
        };
        names.0.iter().any(|name| visible(name))
            || names
                .1
                .iter()
                .any(|term| visible(&crate::term_names::term_key(term)))
    }
}

/// Finds a mention of one of the names.
struct NameMention<'a, 'ast> {
    names: &'a OwnDeclNames<'ast>,
    found: bool,
}

impl<'ast> Visit<'ast> for NameMention<'_, '_> {
    fn visit_name(&mut self, name: &str, kind: NameKind) {
        let sigil = match kind {
            NameKind::ArrayVar => "@",
            NameKind::HashVar => "%",
            NameKind::CodeVar => "&",
            _ => "",
        };
        // A declaration has the sigil in its name, except a scalar's.
        self.found |= self.names.0.iter().any(|declared| {
            declared
                .strip_prefix(sigil)
                .is_some_and(|bare| bare == name.trim_start_matches(sigil))
        });
    }
}

/// Finds a write to `$_` outside nested code objects.
#[derive(Default)]
struct TopicWriteScan {
    found: bool,
    /// Look into the closures too: a block called without arguments has the
    /// topic around it.
    in_closures: bool,
}

impl<'ast> Visit<'ast> for TopicWriteScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            _ if self.found => {}
            Stmt::Assign { name, .. } if name == "_" => self.found = true,
            // Each gives its block a topic of its own.
            Stmt::Given { .. } | Stmt::For { .. } => {}
            s if is_scope_declaration(s) => {}
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        let closures = self.in_closures;
        let is_topic = |e: &Expr| matches!(e, Expr::Var(name) if name == "_" || closures && name == "OUTER::_");
        match expr {
            _ if self.found => {}
            Expr::AssignExpr { name, .. } if name == "_" => self.found = true,
            Expr::CompoundAssign { target, .. } if is_topic(target) => self.found = true,
            Expr::PostfixOp {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr,
            }
            | Expr::Unary {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr,
                ..
            } if is_topic(expr) => self.found = true,
            // `($_, my $q) = 3, 4`
            Expr::LvalueCall {
                form: LvalueCallForm::AssignCallable,
                args,
                ..
            } if matches!(args.first(), Some(Expr::ArrayLiteral(items))
                    if items.iter().any(|item| is_topic(item.peel_parens()))) =>
            {
                self.found = true;
            }
            Expr::TopicDotAssign(_)
            | Expr::Subst { .. }
            | Expr::Transliterate {
                non_destructive: false,
                ..
            } => self.found = true,
            _ if !closures && is_code_object(expr) => {}
            _ => walk_expr(self, expr),
        }
    }

    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// Finds a change of an element of the array variable `array` by that name.
struct ElementChangeScan<'a> {
    array: &'a str,
    found: bool,
}

impl ElementChangeScan<'_> {
    /// Whether `place` is an element of the array.
    // Cost: O(d), d = nesting of parentheses.
    fn is_element(&self, place: &Expr) -> bool {
        matches!(place.peel_parens(), Expr::Index { target, .. } if self.is_array(target))
    }

    // Cost: O(d), d = nesting of parentheses.
    fn is_array(&self, target: &Expr) -> bool {
        matches!(target.peel_parens(), Expr::ArrayVar(name) if name == self.array)
    }
}

impl<'ast> Visit<'ast> for ElementChangeScan<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.found && !is_scope_declaration(stmt) {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.found |= match expr {
            Expr::IndexAssign { target, .. } => self.is_array(target),
            Expr::CompoundAssign { target, .. } => self.is_element(target),
            Expr::PostfixOp {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr,
            }
            | Expr::Unary {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr,
                ..
            } => self.is_element(expr),
            // The inner block may write its own `$_`.
            Expr::MethodCall { target, name, .. } => {
                matches!(name.as_str(), "map" | "grep") && self.is_array(target)
            }
            _ => false,
        };
        if !self.found {
            walk_expr(self, expr);
        }
    }

    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// Whether the block body `stmts` changes an element of the array variable
/// `array` (spelled without its sigil) by that name, or calls `.map` or
/// `.grep` on it, whose block may.
// Cost: O(n), n = size of `stmts`.
pub(super) fn changes_elements_of(stmts: &[Stmt], array: &str) -> bool {
    let mut scan = ElementChangeScan {
        array,
        found: false,
    };
    walk_stmts(&mut scan, stmts);
    scan.found
}

/// As [`writes_topic`], and also whether a closure in `stmts` writes a `$_`,
/// which is the one of `stmts` when the closure is called without arguments.
// Cost: O(n), n = size of `stmts`.
pub(super) fn may_write_topic(stmts: &[Stmt]) -> bool {
    let mut scan = TopicWriteScan {
        in_closures: true,
        ..TopicWriteScan::default()
    };
    walk_stmts(&mut scan, stmts);
    scan.found
}

/// Whether the block body `stmts` writes the `$_` it was called with. Such a
/// `where` block is called as a block: its argument is a value, so the write
/// dies as rakudo's does, where a body run in place would just set `$_`.
// Cost: O(n), n = size of `stmts` outside nested code objects.
pub fn writes_topic(stmts: &[Stmt]) -> bool {
    let mut scan = TopicWriteScan::default();
    walk_stmts(&mut scan, stmts);
    scan.found
}

/// Whether a handler body names the scalar `variable` (spelled without its
/// sigil).
// Cost: O(h), h = size of the handler.
pub(super) fn handler_names_variable(handler: &[Stmt], variable: &str) -> bool {
    let mut names = OwnDeclNames::default();
    names.0.insert(variable);
    let mut scan = NameMention {
        names: &names,
        found: false,
    };
    for stmt in handler {
        scan.visit_stmt(stmt);
    }
    scan.found
}

/// Whether a loop's `header` (condition and step) names a variable called like
/// one the `body` declares. The header names the enclosing one, so such a body
/// runs as a block of its own.
// Cost: O(b + h * d), b = size of the body's own scope, h = size of the header,
// d = names the body declares.
pub(super) fn header_names_body_decl(header: &[Option<&Expr>], body: &[Stmt]) -> bool {
    let mut names = OwnDeclNames::default();
    walk_stmts(&mut names, body);
    if names.0.is_empty() {
        return false;
    }
    let mut scan = NameMention {
        names: &names,
        found: false,
    };
    for expr in header.iter().copied().flatten() {
        scan.visit_expr(expr);
    }
    scan.found
}

/// Whether the variable `name`, spelled as `VarDecl` keeps it, has the `*`
/// twigil.
// Cost: O(1).
pub(super) fn has_dynamic_twigil(name: &str) -> bool {
    name.strip_prefix(['@', '%', '&'])
        .unwrap_or(name)
        .starts_with('*')
}

/// Whether a branch body declares a dynamic `my $*x` in its own scope.
// Cost: O(n), n = size of the part of `stmts` in the branch's own scope.
pub(super) fn declares_dynamic_local(stmts: &[Stmt]) -> bool {
    let mut scan = BlockLocalDeclScan {
        dynamic_only: true,
        ..Default::default()
    };
    walk_stmts(&mut scan, stmts);
    scan.found
}

/// A branch that declares a dynamic `my $*x` of its own -- or, with
/// `plain_my`, any block-local `my` -- wrapped as a real `do { ... }` block so
/// the declaration ends with the branch; `None` for a branch that declares
/// none.
// Cost: O(n), n = size of the part of `stmts` in the branch's own scope.
pub(super) fn scope_dynamic_branch(stmts: &[Stmt], plain_my: bool) -> Option<Vec<Stmt>> {
    (declares_dynamic_local(stmts) || (plain_my && declares_block_local(stmts))).then(|| {
        vec![Stmt::Expr(Expr::DoBlock {
            body: stmts.to_vec(),
            label: None,
            origin: crate::ast::DoBlockOrigin::SourceBlock,
        })]
    })
}

/// Whether a body declares a lexically scoped type (`my class`, `my package`,
/// `my role`) in its own scope, ignoring `my` variables.
// Cost: O(n), n = size of the part of `stmts` in the body's own scope.
pub(super) fn declares_lexical_type(stmts: &[Stmt]) -> bool {
    let mut scan = BlockLocalDeclScan {
        types_only: true,
        ..Default::default()
    };
    walk_stmts(&mut scan, stmts);
    scan.found
}

/// Collects the `our sub` declarations nested in plain blocks (not at the top
/// level, which `hoist_sub_decls` registers itself).
struct NestedOurSubScan<'ast> {
    depth: usize,
    out: Vec<&'ast Stmt>,
}

impl<'ast> Visit<'ast> for NestedOurSubScan<'ast> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::SubDecl { scope, .. }
                if self.depth > 0 && *scope == crate::ast::SubScope::Our =>
            {
                self.out.push(stmt);
            }
            Stmt::Block(body) | crate::ast::sequence!(body) => {
                self.depth += 1;
                walk_stmts(self, body);
                self.depth -= 1;
            }
            // Only plain block nesting is hoisted: an `our sub` inside a
            // routine, class, loop or branch body closes over that body's
            // frame, so registering it at the unit head would be wrong.
            _ => {}
        }
    }
}

/// The `our sub` declarations nested in plain blocks of `stmts`, for early
/// registration.
// Cost: O(n), n = statements reachable through plain block nesting.
pub(super) fn nested_our_subs(stmts: &[Stmt]) -> Vec<&Stmt> {
    let mut scan = NestedOurSubScan {
        depth: 0,
        out: Vec::new(),
    };
    walk_stmts(&mut scan, stmts);
    scan.out
}

/// Collects the package-scoped `constant` declarations written inside a body
/// (a block, branch, loop or routine) of a unit, outside any package block.
#[derive(Default)]
struct NestedConstantScan<'ast> {
    out: Vec<&'ast Stmt>,
}

impl<'ast> Visit<'ast> for NestedConstantScan<'ast> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::VarDecl {
                is_our: true,
                constant: Some(_),
                ..
            } => self.out.push(stmt),
            // Those belong to the package's own stash.
            Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::Package { .. }
            | Stmt::PackageRuntimeBody { .. }
            | Stmt::AugmentClass { .. } => {}
            _ => walk_stmt(self, stmt),
        }
    }
}

/// The `our`-scoped constants of `stmts` that are not at its top level.
// Cost: O(n), n = size of `stmts`.
pub(super) fn nested_constants(stmts: &[Stmt]) -> Vec<&Stmt> {
    let mut scan = NestedConstantScan::default();
    for stmt in stmts {
        if !matches!(stmt, Stmt::VarDecl { .. }) {
            scan.visit_stmt(stmt);
        }
    }
    scan.out
}

/// The `our`-scoped constants declared at the top level of `stmts`.
// Cost: O(n), n = statements of the list.
pub(super) fn own_constant_names(stmts: &[Stmt]) -> std::collections::HashSet<&str> {
    stmts
        .iter()
        .filter_map(|stmt| match stmt {
            Stmt::VarDecl {
                name,
                is_our: true,
                constant: Some(_),
                ..
            } => Some(name.as_str()),
            _ => None,
        })
        .collect()
}

/// The types declared at the top level of `stmts`.
// Cost: O(n), n = statements of the list.
pub(super) fn declared_type_names(stmts: &[Stmt]) -> std::collections::HashSet<String> {
    stmts
        .iter()
        .filter_map(|stmt| match stmt {
            Stmt::ClassDecl { name, .. }
            | Stmt::RoleDecl { name, .. }
            | Stmt::SubsetDecl { name, .. }
            | Stmt::EnumDecl { name, .. } => Some(name.resolve()),
            _ => None,
        })
        .collect()
}

/// Collects `constant Name = Type` aliases anywhere in the unit.
#[derive(Default)]
struct TypeAliasScan {
    out: Vec<(String, String)>,
    /// Class and role bodies around the statement: their subsets are for them
    /// alone (`Compiler::enter_type_body_native_names`).
    type_bodies: usize,
}

impl<'ast> Visit<'ast> for TypeAliasScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        // A user subset spelled like a native type (`subset int8 of Int ...`)
        // shadows it: recorded as a self-alias, which
        // `native_default_expr_for_constraint` reads as "not native here".
        if let Stmt::SubsetDecl { name, .. } = stmt
            && self.type_bodies == 0
        {
            let n = name.resolve();
            if crate::native_types::is_native_int_type(&n)
                || matches!(n.as_str(), "num" | "num32" | "num64" | "str")
            {
                self.out.push((n.clone(), n));
            }
        }
        // So does a type of that spelling a `use` imports.
        if let Stmt::Use { module, tags, .. } = stmt {
            for name in super::Compiler::imported_native_type_names(module, tags) {
                self.out.push((name.clone(), name));
            }
        }
        if let Stmt::VarDecl {
            name,
            expr: Expr::BareWord(target),
            constant,
            ..
        } = stmt
            && constant.is_some()
            && !name.starts_with(['$', '@', '%', '&'])
        {
            self.out.push((name.clone(), target.clone()));
        }
        // A block, a routine body or a loop body is a scope of its own: an
        // alias declared there is not the enclosing scope's (`{ my constant
        // Int = Str }` leaves a later `sub k(Int $x)` alone, #21605). Such a
        // scope seeds its own aliases when it hoists its routines
        // (`Compiler::hoist_sub_decls`). A package body is walked: its
        // methods see the aliases it declares.
        if matches!(
            stmt,
            Stmt::ClassDecl { .. }
                | Stmt::RoleDecl { .. }
                | Stmt::Package { .. }
                | Stmt::PackageRuntimeBody { .. }
                | Stmt::AugmentClass { .. }
        ) {
            let type_body = !matches!(stmt, Stmt::Package { .. } | Stmt::PackageRuntimeBody { .. });
            self.type_bodies += usize::from(type_body);
            walk_stmt(self, stmt);
            self.type_bodies -= usize::from(type_body);
        } else {
            crate::ast::scope_scan::walk_stmt_own_scope(self, stmt);
        }
    }
}

/// Every sigilless `constant Name = Type` alias declared in `stmts`'s own
/// scope (and in the package bodies it declares).
// Cost: O(n), n = size of `stmts`.
pub(super) fn type_aliases(stmts: &[Stmt]) -> Vec<(String, String)> {
    let mut scan = TypeAliasScan::default();
    walk_stmts(&mut scan, stmts);
    scan.out
}

/// Finds a `my $x := ...` (a bind declaration) anywhere in an expression,
/// outside closures and routines.
#[derive(Default)]
struct BoundDeclScan {
    found: bool,
}

impl<'ast> Visit<'ast> for BoundDeclScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        match stmt {
            Stmt::VarDecl { bind: Some(_), .. } => self.found = true,
            _ => walk_stmt_own_scope(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found {
            return;
        }
        // A block the expression runs in place (`$t := do { my $s := Str; $s }`)
        // stores into the same frame, which would consume the markers too.
        if matches!(
            expr,
            Expr::DoBlock { .. } | Expr::DoStmt(_) | Expr::Try { .. } | Expr::Once { .. }
        ) {
            self.found = true;
            return;
        }
        if !opens_own_scope(expr) {
            walk_expr(self, expr);
        }
    }

    // A regex code block is a closure of its own.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// Whether `expr` contains a bind declaration (`(my $q := $p).succ`), or a
/// block it runs in place (`do { ... }`), whose own stores a surrounding
/// rebind's markers must not precede.
// Cost: O(n), n = size of the part of `expr` in the block's own scope.
pub(super) fn expr_declares_bound_var(expr: &Expr) -> bool {
    let mut scan = BoundDeclScan::default();
    scan.visit_expr(expr);
    scan.found
}

/// Finds what keeps a single `for` parameter from a local slot of its own
/// (`compile_for_construct`): an `our` routine or a proto declared in the body
/// (it is registered to outlive the body, and `RegisterSub` persists the
/// by-name binding it closes over, `escaping_our_env_params`), or a `use`.
/// A same-named `my` in the body shadows the parameter's slot in a slot of
/// its own, and a lexical `sub` captures it like any local.
struct LoopParamSlotHazard {
    found: bool,
}

impl<'ast> Visit<'ast> for LoopParamSlotHazard {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        match stmt {
            Stmt::SubDecl {
                scope: crate::ast::SubScope::Our,
                ..
            }
            | Stmt::ProtoDecl { .. }
            | Stmt::Use { .. } => self.found = true,
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.found {
            walk_expr(self, expr);
        }
    }
}

/// Whether a loop body declares an `our` routine or a proto, or imports, at
/// any depth (see [`LoopParamSlotHazard`]).
// Cost: O(n), n = size of `stmts`.
pub(super) fn loop_param_slot_hazard(stmts: &[Stmt]) -> bool {
    let mut scan = LoopParamSlotHazard { found: false };
    walk_stmts(&mut scan, stmts);
    scan.found
}

/// The name that `stmt` stores a constant or a sigilless variable of its scope
/// under; `None` for another statement, and for a constant that only the package
/// holds.
// Cost: O(|name|).
pub(super) fn lexical_term_storage_name(stmt: &Stmt) -> Option<String> {
    let Stmt::VarDecl {
        is_our,
        constant,
        marks,
        ..
    } = stmt
    else {
        return None;
    };
    if *is_our && !marks.in_package_too {
        return None;
    }
    let storage = crate::term_names::stmt_decl_storage_name(stmt)?;
    (constant.is_some() || storage.starts_with(crate::term_names::TERM_PREFIX)).then_some(storage)
}

/// The names `stmts` declares at its own level, inside expressions too.
// Cost: O(n), n = size of `stmts`.
pub(super) fn own_level_names(stmts: &[Stmt]) -> std::collections::HashSet<String> {
    let mut own = OwnDeclNames::default();
    walk_stmts(&mut own, stmts);
    own.0.into_iter().map(str::to_string).collect()
}

/// Collects the variables declared in the nested scopes of a statement that run
/// in the statement's own chunk: blocks, branches and loop bodies.
#[derive(Default)]
struct NestedDeclNames<'ast> {
    names: std::collections::BTreeSet<&'ast str>,
    /// The constants and sigilless variables among them, as they are stored.
    terms: std::collections::BTreeSet<String>,
}

impl<'ast> Visit<'ast> for NestedDeclNames<'ast> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if is_scope_declaration(stmt) {
            return;
        }
        if let Stmt::VarDecl { name, .. } = stmt {
            self.names.insert(name);
            self.terms.extend(lexical_term_storage_name(stmt));
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !is_code_object(expr) {
            walk_expr(self, expr);
        }
    }

    // A regex code block is a closure of its own.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// Collects the parameters of the loops and branches of a statement that run in
/// the statement's own chunk (`for @a -> $x`, `if $a -> $x`).
#[derive(Default)]
struct BlockParamNames<'ast>(std::collections::BTreeSet<&'ast str>);

impl<'ast> Visit<'ast> for BlockParamNames<'ast> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if is_scope_declaration(stmt) {
            return;
        }
        match stmt {
            Stmt::For { param, params, .. } => {
                self.0
                    .extend(param.iter().chain(params).map(String::as_str));
            }
            Stmt::If { binding_var, .. } => self.0.extend(binding_var.as_deref()),
            _ => {}
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !is_code_object(expr) {
            walk_expr(self, expr);
        }
    }

    // A regex code block is a closure of its own.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// Finds a method hoisted out of a block of a package body, by the marker it
/// leaves there.
struct NestedMethodScan {
    found: bool,
}

impl<'ast> Visit<'ast> for NestedMethodScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            _ if self.found => {}
            Stmt::NestedMethodCapture { .. } => self.found = true,
            _ if is_scope_declaration(stmt) => {}
            _ => walk_stmt(self, stmt),
        }
    }
}

/// The variables that the package body `body` declares itself, for the methods
/// hoisted out of its blocks; empty without such a method.
// Cost: O(s), s = the body's statements, without such a method; else O(n), n =
// size of `body`.
pub(super) fn names_hidden_from_hoisted_methods(body: &[Stmt]) -> std::collections::HashSet<&str> {
    let mut own = OwnDeclNames::default();
    if crate::ast::scope_members(body).any(|stmt| {
        matches!(
            stmt,
            Stmt::MethodDecl { nested_capture_names, .. } if !nested_capture_names.is_empty()
        )
    }) {
        walk_stmts(&mut own, body);
    }
    own.0
}

/// The own level of a package body whose statements are being compiled.
#[derive(Clone, Copy)]
pub struct PackageBodyLevel {
    /// `local_scopes.len()` where the body's own statements are.
    pub(super) scopes: usize,
    /// The index in `local_scopes` of the body's outermost scope.
    from: usize,
    /// Whether a block of the body declares a method, which reads the block's
    /// variables from its capture.
    nested_methods: bool,
}

/// The variables the nested scopes of `stmts` declare and `stmts` itself does
/// not.
// Cost: O(n), n = size of `stmts`.
fn names_nested_scopes_redeclare(stmts: &[Stmt]) -> Vec<&str> {
    let mut nested = NestedDeclNames::default();
    walk_stmts(&mut nested, stmts);
    if nested.names.is_empty() {
        return Vec::new();
    }
    let mut own = OwnDeclNames::default();
    walk_stmts(&mut own, stmts);
    nested
        .names
        .into_iter()
        .filter(|name| !own.0.contains(name))
        .collect()
}

/// [`names_nested_scopes_redeclare`] and the parameters of the loops and
/// branches in `stmts`.
// Cost: O(n), n = size of `stmts`.
fn names_nested_scopes_bind(stmts: &[Stmt]) -> Vec<&str> {
    let mut names = names_nested_scopes_redeclare(stmts);
    let mut params = BlockParamNames::default();
    walk_stmts(&mut params, stmts);
    params.0.retain(|name| !names.contains(name));
    names.extend(params.0);
    names
}

impl super::Compiler {
    /// Give the variables of a split package body that a nested scope of its
    /// run-time part `body` declares again a slot, loaded where the body
    /// starts (`OpCode::SeedPackageBodySlots`). Opens a scope for those slots,
    /// which the caller closes, and says whether it did.
    // Cost: O(n), n = size of `body`.
    pub(super) fn open_split_body_slots(&mut self, body: &[Stmt], lexicals: &[String]) -> bool {
        let names: Vec<&str> = names_nested_scopes_redeclare(body)
            .into_iter()
            .filter(|name| lexicals.iter().any(|lexical| lexical == name))
            .collect();
        if names.is_empty() {
            return false;
        }
        self.push_local_scope();
        let slots: Vec<Value> = names
            .into_iter()
            .map(|name| Value::int(i64::from(self.declare_local(name))))
            .collect();
        let slots_idx = self.code.add_constant(Value::array(slots));
        self.code.emit(OpCode::SeedPackageBodySlots { slots_idx });
        true
    }

    /// Note that the scope open now is the own level of the package body `body`
    /// or, with `in_try`, that the one the region of the body's `CATCH` is about
    /// to open is. Returns the level noted before.
    // Cost: O(n), n = size of `body`.
    pub(super) fn enter_package_body_level(
        &mut self,
        body: &[Stmt],
        in_try: bool,
    ) -> Option<PackageBodyLevel> {
        let scopes = self.local_scopes.len();
        let mut scan = NestedMethodScan { found: false };
        walk_stmts(&mut scan, body);
        self.package_body_level.replace(PackageBodyLevel {
            scopes: scopes + usize::from(in_try),
            from: scopes.saturating_sub(1),
            nested_methods: scan.found,
        })
    }

    /// When `stmt` is a statement of a package body, at its own level, and a
    /// scope inside it declares a variable of the body, or of a scope around it,
    /// again: emit the `OpCode::ShadowedBodySlots` that publishes that. Returns the
    /// slots constant of the op after the statement, which takes them back. A
    /// file's routines capture their variables instead (`vm_register_sub_ops.rs`).
    ///
    /// A variable of a scope around the body stays out of the store when a
    /// block of the body declares a method: a method reads what the store holds
    /// for its class ahead of its capture, and the block may have a variable of
    /// that name (#23667).
    // Cost: O(n), n = size of `stmt`, in a package body; O(1) elsewhere.
    pub(super) fn publish_slots_stmt_shadows(&mut self, stmt: &Stmt) -> Option<u32> {
        let level = self.package_body_level?;
        if level.scopes != self.local_scopes.len()
            || self.current_package == "GLOBAL"
            || is_scope_declaration(stmt)
        {
            return None;
        }
        let mut published = Vec::new();
        let mut withdrawn = Vec::new();
        for name in names_nested_scopes_bind(std::slice::from_ref(stmt)) {
            let declaring = self
                .local_scopes
                .iter()
                .rposition(|scope| scope.declares(name));
            let (Some(declaring), Some(&slot)) = (declaring, self.local_map.get(name)) else {
                continue;
            };
            let own = if self.package_body_split {
                self.package_body_lexicals.contains(name)
            } else {
                declaring >= level.from
            };
            if self.local_scopes[declaring].declares_our(name) || (!own && level.nested_methods) {
                continue;
            }
            let slot = Value::int(i64::from(slot));
            // The store of a split body keeps the body's own variables.
            if !(own && self.package_body_split) {
                withdrawn.push(slot.clone());
            }
            published.push(slot);
        }
        if published.is_empty() {
            return None;
        }
        let slots_idx = self.code.add_constant(Value::array(published));
        self.code.emit(OpCode::ShadowedBodySlots {
            slots_idx,
            publish: true,
        });
        (!withdrawn.is_empty()).then(|| self.code.add_constant(Value::array(withdrawn)))
    }

    /// Give the variables of a class or role body that a nested scope of the
    /// body statement `stmts` declares again a slot in the statement's chunk,
    /// seeded from the env on entry. The nested declaration is then a shadow
    /// with a slot of its own, as it is in one chunk with both declarations;
    /// without it, it took the only slot of the name and the chunk's end wrote
    /// that back over the body's variable (#23622). Returns the slots.
    // Cost: O(n), n = size of `stmts`; nothing outside a body statement unit.
    pub(super) fn seed_shadowed_body_lexicals(&mut self, stmts: &[Stmt]) -> Vec<u32> {
        if !self.body_statement_unit {
            return Vec::new();
        }
        let names: Vec<&str> = names_nested_scopes_bind(stmts)
            .into_iter()
            .filter(|name| {
                self.package_body_lexicals.contains(*name)
                    || self.enclosing_package_ours.contains(*name)
            })
            .collect();
        let mut nested = NestedDeclNames::default();
        if !self.package_body_terms.is_empty() {
            walk_stmts(&mut nested, stmts);
            // The statement's own declaration is the body's.
            for own in crate::ast::scope_members(stmts).filter_map(lexical_term_storage_name) {
                nested.terms.remove(&own);
            }
            nested
                .terms
                .retain(|name| self.package_body_terms.contains(name));
        }
        names
            .into_iter()
            .chain(nested.terms.iter().map(String::as_str))
            .map(|name| self.declare_local(name))
            .collect()
    }
}

/// Finds the loop exits without a label that leave the scanned body.
#[derive(Default)]
struct LoopExitScan {
    next: bool,
    last: bool,
    redo: bool,
}

impl<'ast> Visit<'ast> for LoopExitScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::Next(None) => self.next = true,
            Stmt::Last(None) => self.last = true,
            Stmt::Redo(None) => self.redo = true,
            // The body of a loop takes its own exits.
            Stmt::While { .. } | Stmt::For { .. } | Stmt::Loop { .. } => {
                walk_control_header(self, stmt)
            }
            s if is_scope_declaration(s) => {}
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::ControlFlow {
                kind, label: None, ..
            } => match kind {
                ControlFlowKind::Next => self.next = true,
                ControlFlowKind::Last => self.last = true,
                ControlFlowKind::Redo => self.redo = true,
            },
            e if is_code_object(e) => {}
            _ => walk_expr(self, expr),
        }
    }

    // A regex code block is a closure of its own.
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}
}

/// Whether `stmts` holds a loop exit of the kind `exit` that leaves it, and
/// none of another kind.
// Cost: O(n), n = size of `stmts` outside nested loops and code objects.
pub(super) fn only_exits_by(stmts: &[Stmt], exit: &ControlFlowKind) -> bool {
    let mut scan = LoopExitScan::default();
    walk_stmts(&mut scan, stmts);
    !scan.redo
        && match exit {
            ControlFlowKind::Next => scan.next && !scan.last,
            ControlFlowKind::Last => scan.last && !scan.next,
            _ => false,
        }
}
