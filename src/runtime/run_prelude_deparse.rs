use super::*;
use crate::ast::Stmt;
use crate::runtime::source_code_text::CodeText;

/// Rakudo's own `RakuAST::Deparse` (ADR-14845), vendored verbatim from the
/// release mutsu's RakuAST tracks (`vendor.lock`, row `rakudo`).
const DEPARSE_CLASS: &str = include_str!("../../vendor/rakudo/src/core.c/RakuAST/Deparse.rakumod");

/// Where the class declares itself in the vendored file. The prelude lifts the
/// declaration into `GLOBAL::` (whatever unit it is injected into), the one
/// textual change; the class body is untouched.
const DEPARSE_CLASS_HEAD: &str = "class RakuAST::Deparse {";

/// `RakuAST::Node.DEPARSE(*@roles)` is this routine (`rakuast_node.rs`):
/// rakudo's `src/Raku/ast/base.rakumod` method, with the role handling it
/// does -- a `Str` names a language (`$core.slang`), a role is mixed in, a
/// class replaces the default deparser.
///
/// Declared as `GLOBAL::MUTSU_DEPARSE`, like the class: the prelude may be
/// evaluated while a module's routine runs (the slang host's first
/// `DEPARSE`), where a bare `module` name is qualified by that package.
const DEPARSE_ENTRY: &str = r#"
module GLOBAL::MUTSU_DEPARSE {
our sub run(Mu \node, *@roles) {
    my $core := GLOBAL::RakuAST::Deparse;
    my $class := $core;
    for @roles {
        if $_ ~~ Str {
            $class := $class.^mixin($core.slang($_));
        }
        elsif $_.HOW.archetypes.composable {
            $class := $class.^mixin($_);
        }
        else {
            $class := $_;
        }
    }
    $class.deparse(node)
}
}
"#;

/// The routine the deparser's fallback candidate uses to report an unhandled
/// node (rakudo's core `NYI`), visible to the vendored class only.
const DEPARSE_NYI: &str = r#"
    my sub NYI(Str:D $feature) { X::NYI.new(:$feature) }
"#;

static INJECTED: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

impl Interpreter {
    /// Prepend the deparser to a program (or module) that mentions `DEPARSE`
    /// or `RakuAST::Deparse`; the class is global, so the first unit to ask
    /// declares it and every later one finds it. A program that never deparses
    /// pays one substring search.
    // Cost: O(n), n = source bytes (one substring search when absent); O(d)
    // to parse the deparser the first time it is wanted, d = its source size.
    pub(super) fn inject_deparse_prelude(source: &CodeText<'_>, stmts: &mut Vec<Stmt>) {
        if !(source.contains("DEPARSE") || source.contains("RakuAST::Deparse"))
            || source.contains(DEPARSE_CLASS_HEAD)
            || INJECTED.load(std::sync::atomic::Ordering::Acquire)
        {
            return;
        }
        Self::prepend_deparse_prelude(stmts);
    }

    /// [`Self::inject_deparse_prelude`] for an `EVAL`'d unit, whose text may
    /// be absent (`EVAL($ast)`): the unit mentions the deparser when it calls
    /// `.DEPARSE` or names `RakuAST::Deparse`.
    // Cost: O(n), n = size of the unit's AST; O(d) to parse the deparser the
    // first time it is wanted, d = its source size.
    pub(super) fn inject_deparse_prelude_for_unit(stmts: &mut Vec<Stmt>) {
        if INJECTED.load(std::sync::atomic::Ordering::Acquire) || !mentions_deparse(stmts) {
            return;
        }
        Self::prepend_deparse_prelude(stmts);
    }

    /// `$node.DEPARSE(|@roles)`: the node and the roles handed to the
    /// deparser routine, declared on first use. The deparser is declared per
    /// interpreter: a unit that mentions `DEPARSE` carries it as a prelude,
    /// but another interpreter (the slang host's, which a production's action
    /// runs in, or a unit that only calls `dd`) has not seen that unit.
    // Cost: O(1) plus the deparser's own cost, linear in the tree it prints.
    pub(crate) fn deparse_node(
        &mut self,
        node: Value,
        roles: &[Value],
    ) -> Result<Value, RuntimeError> {
        if !self.has_function("MUTSU_DEPARSE::run") {
            self.ensure_deparse_class()?;
        }
        let mut args = Vec::with_capacity(roles.len() + 1);
        args.push(node);
        args.extend(roles.iter().cloned());
        self.call_function("MUTSU_DEPARSE::run", args)
    }

    /// Declare the deparser now if no unit has, for a module that asks for it
    /// by `nqp::gethllsym('Raku', 'DEPARSE')` (the unit that loads it does not
    /// mention `DEPARSE` itself, so no prelude was injected).
    // Cost: O(d) to parse and run the deparser the first time, d = its source size.
    pub(crate) fn ensure_deparse_class(&mut self) -> Result<(), RuntimeError> {
        if !self.lexicals.get_hll_sym("Raku", "DEPARSE").is_nil() {
            return Ok(());
        }
        // A unit that mentions the deparser carries the class as a prelude,
        // declared before the unit's compile-time code runs but bound only
        // when the prelude's own statements do: `my constant D =
        // nqp::gethllsym('Raku', 'DEPARSE')` would see nothing.
        if self.types.has_class("RakuAST::Deparse") {
            self.lexicals.set_hll_sym(
                "Raku".to_string(),
                "DEPARSE".to_string(),
                Value::package(Symbol::intern("RakuAST::Deparse")),
            );
            return Ok(());
        }
        let Some(class) = DEPARSE_CLASS
            .contains(DEPARSE_CLASS_HEAD)
            .then(|| DEPARSE_CLASS.replacen(DEPARSE_CLASS_HEAD, "class GLOBAL::RakuAST::Deparse {", 1))
        else {
            return Ok(());
        };
        INJECTED.store(true, std::sync::atomic::Ordering::Release);
        self.eval_code_string(&format!("{{\n{DEPARSE_NYI}\n{class}\n}}\n{DEPARSE_ENTRY}"))?;
        Ok(())
    }

    fn prepend_deparse_prelude(stmts: &mut Vec<Stmt>) {
        let Some(class) = DEPARSE_CLASS
            .contains(DEPARSE_CLASS_HEAD)
            .then(|| DEPARSE_CLASS.replacen(DEPARSE_CLASS_HEAD, "class GLOBAL::RakuAST::Deparse {", 1))
        else {
            return;
        };
        let program = format!("{{\n{DEPARSE_NYI}\n{class}\n}}\n{DEPARSE_ENTRY}");
        let Ok((prelude, _)) = crate::runtime::prelude_source::parse_prelude_source(&program)
        else {
            return;
        };
        INJECTED.store(true, std::sync::atomic::Ordering::Release);
        let mut combined = prelude;
        combined.append(stmts);
        *stmts = combined;
    }
}

/// Whether a unit calls `.DEPARSE` or names `RakuAST::Deparse`.
// Cost: O(n), n = size of the unit's AST.
fn mentions_deparse(stmts: &[Stmt]) -> bool {
    use crate::ast::Expr;
    use crate::ast_visit::{Visit, walk_expr};
    #[derive(Default)]
    struct Mentions(bool);
    impl<'ast> Visit<'ast> for Mentions {
        fn visit_expr(&mut self, expr: &'ast Expr) {
            if let Expr::MethodCall { name, .. } = expr
                && *name == crate::sym!("DEPARSE")
            {
                self.0 = true;
            }
            if !self.0 {
                walk_expr(self, expr);
            }
        }

        fn visit_name(&mut self, name: &str, _kind: crate::ast_visit::NameKind) {
            if name == "RakuAST::Deparse" {
                self.0 = true;
            }
        }
    }
    let mut found = Mentions::default();
    for stmt in stmts {
        found.visit_stmt(stmt);
        if found.0 {
            return true;
        }
    }
    false
}
