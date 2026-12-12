//! The statically named `require` targets of a scope (see
//! `compiler::require_stubs`, which declares their placeholders, and the
//! parse-time unit pad, which models them for a `BEGIN`, ADR-20414 A2).

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::value::ValueView;

/// The statically named `require` targets a scope's own statements make, in
/// source order and without repeats. Only the scope's own statements are
/// searched: a `require` in a nested block, loop body, routine or closure
/// belongs to that scope, which declares its own placeholder on entry.
// Cost: O(n), n = size of the statements' own expression trees (nested
// scopes excluded).
pub(crate) fn static_require_targets(stmts: &[Stmt]) -> Vec<String> {
    let mut scan = ScopeRequires::default();
    for stmt in stmts {
        scan.visit_stmt(stmt);
    }
    scan.targets
}

/// Whether `body` is the body of a statement-prefix `try STMT`. That form
/// carries its one statement and opens no scope: an expression, or the
/// statement a modifier made of it (`try push @x, $_ for @y` is a `Stmt::For`,
/// #19910). A braced `try { ... }` is a block of its own, whose statements
/// start with a line marker.
// Cost: O(1).
pub(crate) fn is_prefix_try_body(body: &[Stmt]) -> bool {
    matches!(body, [stmt] if !matches!(stmt, Stmt::SetLine(..)))
}

/// The walk of [`static_require_targets`] (ADR-0137 visitor).
#[derive(Default)]
struct ScopeRequires {
    targets: Vec<String>,
    /// How many expressions enclose the node being visited. A statement met
    /// inside an expression sits in a nested block, closure or `do`, whose
    /// `require` belongs to that scope.
    expr_depth: usize,
    /// Set by a statement-prefix `try` for the one statement it carries, which
    /// opens no scope.
    prefix_stmt: bool,
}

impl<'ast> Visit<'ast> for ScopeRequires {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        let prefix = std::mem::take(&mut self.prefix_stmt);
        if self.expr_depth > 0 && !prefix {
            return;
        }
        match stmt {
            // The statement kinds that run in the scope itself. Every other
            // kind opens a scope of its own, or is not a place a `require` can
            // sit, and is skipped.
            Stmt::Expr(_)
            | Stmt::VarDecl { .. }
            | Stmt::Assign { .. }
            | Stmt::Return(_)
            | Stmt::Die(_)
            | Stmt::Fail(_)
            | Stmt::Say(_)
            | Stmt::Put(_)
            | Stmt::Print(_)
            | Stmt::Note(_)
            // A parser desugaring that groups statements without a scope.
            | crate::ast::sequence!(_)
            // The lowering of a postfix `if`/`unless`: it opens no block.
            | Stmt::If {
                is_statement_modifier: true,
                ..
            } => walk_stmt(self, stmt),
            _ => {}
        }
    }

    // A parameter default belongs to its closure's scope too.
    fn visit_param(&mut self, _param: &'ast crate::ast::ParamDef) {}

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Expr::Call { name, args, .. } = expr
            && name.resolve() == "require"
            && let Some(Expr::Literal(target)) = args.first()
            && let ValueView::Package(module) = target.view()
        {
            let module = module.resolve();
            if !self.targets.contains(&module) {
                self.targets.push(module);
            }
        }
        self.prefix_stmt = matches!(expr, Expr::Try { body, .. } if is_prefix_try_body(body));
        self.expr_depth += 1;
        walk_expr(self, expr);
        self.expr_depth -= 1;
        self.prefix_stmt = false;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn requires(src: &str) -> Vec<String> {
        let stmts = crate::parser::parse_program(src)
            .map(|(stmts, _)| stmts)
            .unwrap();
        static_require_targets(&stmts)
    }

    #[test]
    fn a_require_anywhere_in_the_statement_expression_is_found() {
        assert_eq!(requires("my $x = (require Foo);"), vec!["Foo"]);
        assert_eq!(requires("my %h = a => (require Foo);"), vec!["Foo"]);
        assert_eq!(requires("f(:x(require Foo));"), vec!["Foo"]);
        assert_eq!(requires("say (try require Foo).defined;"), vec!["Foo"]);
    }

    #[test]
    fn a_statement_prefix_try_and_a_postfix_condition_open_no_scope() {
        assert_eq!(requires("try require Foo;"), vec!["Foo"]);
        assert_eq!(requires("require Foo if $x;"), vec!["Foo"]);
        assert_eq!(requires("say 1 if try require Foo;"), vec!["Foo"]);
    }

    #[test]
    fn a_require_in_a_nested_block_or_closure_belongs_to_that_scope() {
        assert!(requires("my $c = { require Foo };").is_empty());
        assert!(requires("my $c = -> $x = (require Foo) { };").is_empty());
        assert!(requires("my $x = do { require Foo };").is_empty());
        assert!(requires("try { require Foo }").is_empty());
        assert!(requires("{ require Foo }").is_empty());
        assert!(requires("if $x { require Foo }").is_empty());
    }

    #[test]
    fn a_computed_target_or_a_file_path_names_no_stub() {
        assert!(requires("require ::($name);").is_empty());
        assert!(requires("require 'lib/Foo.rakumod';").is_empty());
        assert!(requires("require $path;").is_empty());
    }

    #[test]
    fn a_repeated_target_is_declared_once() {
        assert_eq!(requires("try require Foo; try require Foo;"), vec!["Foo"]);
    }
}
