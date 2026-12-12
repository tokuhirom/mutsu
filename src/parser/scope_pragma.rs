//! How a lexical pragma of an inner scope (`sub f { use fatal; BEGIN ... }`)
//! may be repeated ahead of a `BEGIN` of that scope that runs away from it:
//! lifted into the BEGIN-time prologue (ADR-0134, slice 2; #10472), or run at
//! parse time (#20166). The classification is the runtime's
//! (`runtime::begin_prologue`'s module docs explain each class); it lives
//! here so the parser can tell a repeatable pragma from a prologue effect.

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr};

/// Where a lifted body's block may repeat a pragma.
pub(crate) enum Repeat {
    /// It only affects the code that runs inside the block.
    Anywhere,
    /// It affects the routines and types compiled after it, so no copied one
    /// may precede it in its scope.
    BeforeRoutines,
    /// It affects every declaration compiled after it, so no copied variable,
    /// routine or type may precede it in its scope.
    BeforeDeclarations,
}

/// How a lifted body's block may repeat `stmt`, if it is a pragma that can be
/// repeated at all. `None` for any other statement.
pub(crate) fn repeat_of(stmt: &Stmt) -> Option<Repeat> {
    match stmt {
        // A language version does nothing at run time.
        Stmt::LanguageVersion { .. } => Some(Repeat::Anywhere),
        Stmt::Use {
            module,
            arg,
            condition: None,
            ..
        } if arg.as_ref().is_none_or(is_literal_arg) => match module.as_str() {
            "strict" | "newline" | "soft" | "nqp" | "isms" | "oo" | "class" | "experimental"
            | "customtrait" | "warnings" => Some(Repeat::Anywhere),
            // The parser has already put its `Stmt::Trace` hooks into the lifted
            // body; the pragma statement itself does nothing at run time.
            "trace" => Some(Repeat::Anywhere),
            "fatal" => Some(Repeat::BeforeRoutines),
            "variables" | "dynamic-scope" => Some(Repeat::BeforeDeclarations),
            _ => None,
        },
        // `no` only switches off a mode `use` switched on (`strict`, `fatal`),
        // which the block restores, or is a no-op.
        Stmt::No { module, arg: None } => matches!(
            module.as_str(),
            "strict" | "fatal" | "isms" | "worries" | "precompilation" | "soft" | "trace"
        )
        .then_some(Repeat::Anywhere),
        _ => None,
    }
}

/// A pragma argument the repeat can compile anywhere: it reads no variable
/// (`:crlf`, `:D`, `<$x>`, `6.d`). It is built from literals, pairs and lists.
fn is_literal_arg(arg: &Expr) -> bool {
    let mut check = LiteralArg(true);
    check.visit_expr(arg);
    check.0
}

/// Whether every expression it visits is a literal, a pair or a list of them.
struct LiteralArg(bool);

impl<'ast> Visit<'ast> for LiteralArg {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::Literal(_) | Expr::Binary { .. } | Expr::ArrayLiteral(_) => walk_expr(self, expr),
            _ => self.0 = false,
        }
    }
}
