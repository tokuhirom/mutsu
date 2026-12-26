//! BEGIN-time module preloads for a `use` written inside a nested block.
//!
//! Raku performs `use Foo` at BEGIN time: by the time any of the compunit's
//! mainline runs, every package `Foo` installs is already there. mutsu compiles
//! `use` to the runtime [`OpCode::UseModule`], so a `use` inside a block that
//! has not executed yet is invisible to code that *runs* earlier — even when the
//! `use` appears earlier in file order:
//!
//! ```raku
//! my &later = { use UseTypeFixture; };   # earlier in the file, not run yet
//! say X::Fixture::Marker.^name;          # raku: UseTypeFixture::X::Fixture::Marker
//! ```
//!
//! The gap is filled here without moving the *import*, which Raku genuinely does
//! scope to the block holding the `use`. The unit compile records every module
//! `use`d anywhere inside it ([`UnitUseCtx`]); whatever is left after subtracting
//! the unit's own top-level `use`s is a nested one, and gets a
//! [`OpCode::PreloadModule`] at the head of the unit. That op performs the load
//! half only (`Interpreter::preload_module`), so the module's packages and types
//! are reachable from the whole mainline while its exports still enter scope
//! exactly where the `use` stands.
//!
//! Two details make the prologue safe to run that early:
//!
//! - The unit's literal `use lib` specs are replayed ahead of the preloads, in
//!   source order, because a `use lib` written *later* in the file is also a
//!   BEGIN-time effect that a hoisted load may depend on. Adding a path already
//!   in the chain is a no-op, so the `use lib` at its own position still behaves
//!   as before.
//! - A preload that cannot find its module refuses the unit, as rakudo does,
//!   when the search path is known ahead of the run ([`search_path_is_known`]).
//!   Otherwise code of the unit may still add the place that holds the module:
//!   the failure is discarded, and the in-position `UseModule` reports it if
//!   control reaches it.
//!
//! See GH-8201.

use super::Compiler;
use crate::ast::{Expr, PhaserKind, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt, walk_stmts};
use crate::opcode::OpCode;
use crate::value::Value;
use std::sync::Mutex;

/// Per-compilation-unit record of the modules `use`d anywhere inside it,
/// including inside nested blocks and sub bodies. Shared with every child
/// compiler of the unit through `Compiler::inherit_fold_ctx`, which is why a
/// `use` compiled into a closure body still reaches the unit-level pass.
#[derive(Default)]
pub struct UnitUseCtx {
    modules: Mutex<Vec<String>>,
}

impl UnitUseCtx {
    /// Record a module `use`d while compiling this unit. Called from the general
    /// `Stmt::Use` arm, so it sees exactly the `use`s that compile to a real
    /// [`OpCode::UseModule`] load.
    pub fn note_use(&self, module: &str) {
        if let Ok(mut modules) = self.modules.lock() {
            modules.push(module.to_string());
        }
    }

    /// The modules this unit `use`s from somewhere other than its own top level
    /// — the ones whose load has to be hoisted. Computed as a multiset
    /// difference so a module `use`d both at the top level and inside a block
    /// still contributes the nested occurrence.
    pub fn nested_modules(&self, stmts: &[Stmt]) -> Vec<String> {
        let Ok(modules) = self.modules.lock() else {
            return Vec::new();
        };
        if modules.is_empty() {
            return Vec::new();
        }
        let mut top_level: Vec<&str> = stmts.iter().filter_map(preloadable_module).collect();
        let mut nested = Vec::new();
        for module in modules.iter() {
            if let Some(pos) = top_level.iter().position(|m| *m == module) {
                top_level.swap_remove(pos);
                continue;
            }
            if !nested.contains(module) {
                nested.push(module.clone());
            }
        }
        nested
    }
}

/// The module name a `use` statement contributes to the BEGIN-time preload set,
/// or `None` when it is not a plain module load.
///
/// Mirrors the filter the general `Stmt::Use` compile arm applies, so the
/// top-level subtraction in [`UnitUseCtx::nested_modules`] lines up with what
/// was recorded. Excluded: pragmas (which install no packages), `Test` and its
/// submodules (compiled by their own arm), a `:from<...>` foreign-language
/// compunit, a `use Foo:if(EXPR)` whose load is deliberately conditional on a
/// runtime value, and a `use Foo <args>` whose arguments feed the module's
/// `sub EXPORT` — that argument list is evaluated at the `use`'s own position,
/// so hoisting the load ahead of it would run `EXPORT` against the wrong input.
pub fn preloadable_module(stmt: &Stmt) -> Option<&str> {
    match stmt {
        Stmt::Need { module } => Some(module),
        Stmt::Use {
            module,
            tags,
            condition,
            arg,
            ..
        } => preloadable_module_name(module, tags, condition.as_deref(), arg.as_ref()),
        _ => None,
    }
}

/// The module a top-level `use` loads and imports in position — the shape
/// the general `Stmt::Use` compile arm turns into [`OpCode::UseModule`] — so an
/// `EVAL`'s pre-run runs exactly these ahead of the CHECK-time validation.
/// Excluded, because the compile arm treats them specially: pragmas, `Test`
/// and its submodules, a `:from<...>` foreign compunit, a `use Foo:if(EXPR)`,
/// an empty import list (a load-only `NeedModule`) and a bareword argument,
/// which is `X::Undeclared::Symbols` before the module is even looked up.
pub fn loads_module_in_position(stmt: &Stmt) -> Option<&str> {
    let Stmt::Use {
        module,
        tags,
        condition: None,
        arg,
        ..
    } = stmt
    else {
        return None;
    };
    if tags.iter().any(|t| t == "from")
        || is_pragma_like(module)
        || module == "Test"
        || module.starts_with("Test::")
        || (tags.is_empty() && arg.as_ref().is_some_and(Expr::is_empty_import_list))
    {
        return None;
    }
    if let Some(arg) = arg {
        let mut barewords = HasBareWord(false);
        Visit::visit_expr(&mut barewords, arg);
        if barewords.0 {
            return None;
        }
    }
    Some(module)
}

/// Whether an expression holds a bareword term.
struct HasBareWord(bool);

impl<'ast> Visit<'ast> for HasBareWord {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if matches!(expr, Expr::BareWord(_)) {
            self.0 = true;
        } else {
            walk_expr(self, expr);
        }
    }
}

/// The module a `use` below the unit's top level binds in a lexical import
/// set: every module a `use` loads, `Test` included (a block's `use Test`
/// binds its routines in the block, not in the registry), but no pragma and
/// no foreign-language `:from` import.
// Cost: O(t), t = tags.
pub fn lexically_importable_module_name<'a>(module: &'a str, tags: &[String]) -> Option<&'a str> {
    if tags.iter().any(|t| t == "from") || is_pragma_like(module) {
        return None;
    }
    Some(module)
}

pub fn preloadable_module_name<'a>(
    module: &'a str,
    tags: &[String],
    condition: Option<&Expr>,
    arg: Option<&Expr>,
) -> Option<&'a str> {
    preloadable_use_shape(module, tags, condition.is_some(), arg.is_some())
}

/// [`preloadable_module_name`] from the shape of the `use` alone: whether it
/// has a `:if` condition and a positional argument list. Also what the
/// compile-time loader takes (ADR-17558): the same `use`s load ahead of their
/// position, at parse time instead of in the prologue.
// Cost: O(t), t = tags.
pub fn preloadable_use_shape<'a>(
    module: &'a str,
    tags: &[String],
    has_condition: bool,
    has_arg: bool,
) -> Option<&'a str> {
    if has_condition || has_arg {
        return None;
    }
    if tags.iter().any(|t| t == "from") {
        return None;
    }
    if is_pragma_like(module) || module == "Test" {
        return None;
    }
    Some(module)
}

/// A `use` of something that loads no compunit of its own: the pragmas mutsu
/// applies itself (`crate::compile_shared::is_known_pragma_name`,
/// `lib`) and the handful of uppercase ones built into the VM. Any other
/// lowercase name is an ordinary module that happens to be spelled like a
/// pragma (`use has-word`, `use vars <$x>`): its imports are lexical to the
/// `use`, like any module's, so an `EVAL` in the importing unit's routines
/// still sees them.
fn is_pragma_like(module: &str) -> bool {
    if module.starts_with(|c: char| !c.is_ascii_uppercase()) {
        return module == "lib" || crate::compile_shared::is_known_pragma_name(module);
    }
    matches!(
        module,
        "MONKEY" | "MONKEY-SEE-NO-EVAL" | "MONKEY-TYPING" | "MONKEY-GUTS"
    )
}

/// The compile-time repository specs the unit's `use lib` statements add, in
/// source order (see [`push_literals`]). An expression form that needs the
/// mainline (`use lib $dir`) cannot be replayed ahead of it, and a preload
/// that then fails to resolve is discarded anyway.
///
/// Every position is searched (ADR-0137): `use lib` is a BEGIN-time change to
/// the repository chain wherever it is written — rakudo's chain already holds
/// the path of a `use lib` inside a never-called `sub` — and a nested `use`
/// it serves is recorded from any depth too ([`UnitUseCtx::note_use`]).
// Cost: O(n), n = size of the unit's AST.
pub fn literal_lib_paths(stmts: &[Stmt]) -> Vec<String> {
    let mut scan = LibPaths(Vec::new());
    walk_stmts(&mut scan, stmts);
    scan.0
}

/// Whether nothing the unit runs can change where its modules are searched
/// but the `use lib` specs of [`literal_lib_paths`]: every `use lib` has
/// literal arguments, and there is no `BEGIN`.
// Cost: O(n), n = size of the unit's AST.
pub fn search_path_is_known(stmts: &[Stmt]) -> bool {
    struct Unknown(bool);
    impl<'ast> Visit<'ast> for Unknown {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            match stmt {
                Stmt::Phaser {
                    kind: PhaserKind::Begin,
                    ..
                } => self.0 = true,
                Stmt::Use {
                    module,
                    arg: Some(arg),
                    ..
                } if module == "lib" => {
                    let args = crate::parser::use_lib_args(arg);
                    self.0 |= !args.into_iter().all(|arg| lib_path(arg).is_some());
                }
                _ => {}
            }
            walk_stmt(self, stmt);
        }

        fn visit_expr(&mut self, expr: &'ast Expr) {
            if let Expr::PhaserExpr {
                kind: PhaserKind::Begin,
                ..
            } = expr
            {
                self.0 = true;
            }
            walk_expr(self, expr);
        }
    }
    let mut scan = Unknown(false);
    walk_stmts(&mut scan, stmts);
    !scan.0
}

/// The walk of [`literal_lib_paths`], in source order.
struct LibPaths(Vec<String>);

impl<'ast> Visit<'ast> for LibPaths {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::Use {
            module,
            arg: Some(arg),
            ..
        } = stmt
            && module == "lib"
        {
            push_literals(arg, &mut self.0);
        }
        walk_stmt(self, stmt);
    }
}

/// The repository specs of a `use lib` argument list (`'a'`, `'a', 'b'`,
/// `<a b>`) that are known at compile time: a string literal, or a path chain
/// the parser's own fold resolves (`$?FILE.IO.sibling('lib').Str`, with
/// `$?FILE` already folded to the unit's file). rakudo evaluates `use lib`'s
/// argument at BEGIN time, so such a chain is a path the hoisted preloads must
/// see too (CompUnit::Util's tests, #15371); any other expression is not.
fn push_literals(expr: &Expr, out: &mut Vec<String>) {
    for arg in crate::parser::use_lib_args(expr) {
        if let Some(path) = lib_path(arg)
            && !path.is_empty()
            && !out.contains(&path)
        {
            out.push(path);
        }
    }
}

/// The repository spec one argument of a `use lib` names, if it is known at
/// compile time.
// Cost: O(l), l = length of the spec or path chain.
fn lib_path(arg: &Expr) -> Option<String> {
    match arg {
        Expr::Literal(v) => match v.view() {
            crate::ast::LitView::Str(s) => Some(s.to_string()),
            _ => None,
        },
        other => crate::parser::fold_use_lib_path(other, None, None),
    }
}

impl Compiler {
    /// Emit the unit's BEGIN-time prologue: the replayed `use lib` specs, then
    /// one [`OpCode::PreloadModule`] per nested `use`. Both lists are empty
    /// unless the unit's first compile pass found a nested `use`, so a unit
    /// without one emits nothing at all.
    pub(super) fn emit_begin_preloads(&mut self) {
        if self.begin_preloads.is_empty() {
            return;
        }
        for path in std::mem::take(&mut self.begin_preload_lib_paths) {
            let idx = self.code.add_constant(Value::str(path));
            self.code.emit(OpCode::LoadConst(idx));
            self.code.emit(OpCode::UseLibPath);
        }
        for module in std::mem::take(&mut self.begin_preloads) {
            let idx = self.code.add_constant(Value::str(module));
            self.code.emit(OpCode::PreloadModule {
                name_idx: idx,
                required: self.begin_preloads_required,
            });
        }
    }

    /// Push a `use`'s arguments (`use Foo "a", "b"` / `use Foo <a b c>`) on
    /// the stack for the module's `sub EXPORT`, returning how many were
    /// pushed. A `<a b c>` word list flattens into positional args, matching
    /// `sub EXPORT(*@args) { ... }` seeing three items.
    pub(super) fn compile_use_export_args(&mut self, arg: Option<&Expr>) -> u16 {
        let arg_exprs: Vec<&Expr> = match arg {
            Some(Expr::ArrayLiteral(items)) => items.iter().collect(),
            Some(other) => vec![other],
            None => vec![],
        };
        for e in &arg_exprs {
            self.compile_expr(e);
        }
        arg_exprs.len() as u16
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn use_stmt(module: &str) -> Stmt {
        Stmt::Use {
            module: module.to_string(),
            arg: None,
            tags: Vec::new(),
            condition: None,
            if_imports: Vec::new(),
            imports: Vec::new(),
            site: 0,
        }
    }

    #[test]
    fn pragmas_and_test_are_not_preloaded() {
        for name in ["lib", "strict", "MONKEY-TYPING", "Test"] {
            assert!(
                preloadable_module(&use_stmt(name)).is_none(),
                "{name} should not be preloaded"
            );
        }
        assert_eq!(
            preloadable_module(&use_stmt("JSON::Tiny")),
            Some("JSON::Tiny")
        );
        // NativeCall is the vendored upstream module now, an ordinary load.
        assert_eq!(
            preloadable_module(&use_stmt("NativeCall")),
            Some("NativeCall")
        );
    }

    #[test]
    fn only_the_nested_use_is_hoisted() {
        let ctx = UnitUseCtx::default();
        ctx.note_use("Top::Level");
        ctx.note_use("Nested::One");
        let stmts = vec![use_stmt("Top::Level")];
        assert_eq!(ctx.nested_modules(&stmts), vec!["Nested::One".to_string()]);
    }

    #[test]
    fn a_module_used_both_places_still_hoists_the_nested_copy() {
        let ctx = UnitUseCtx::default();
        ctx.note_use("Both");
        ctx.note_use("Both");
        let stmts = vec![use_stmt("Both")];
        assert_eq!(ctx.nested_modules(&stmts), vec!["Both".to_string()]);
    }
}
